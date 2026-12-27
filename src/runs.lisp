(in-package #:repl-backend-cdp)

;;; Runs: evaluations of user code. A run can pause in the V8 debugger, write
;;; output and finish much later than the command that started it. Events
;;; from the runtime (output, pauses, results) are routed here.

(defstruct (run (:constructor make-run (token kind data)))
  token
  (kind :eval :type (member :eval :compile))
  data                                  ; plist of the starter (:filename, :code)
  (status :pending :type (member :pending :raw :done))
  (output (make-string-output-stream))
  outcome                               ; JSON object: text / thrown / failed …
  raw                                   ; reply of a direct Runtime.evaluate
  message-id                            ; its message id
  abort-reason
  stop                                  ; latest debugger stop of this run
  (stop-serial 0))

(defclass cdp-debugger-state (debugger-state)
  ((reason :initarg :reason :reader cdp-debugger-state-reason
           :documentation "CDP pause reason: exception, promiseRejection, other, step, …")
   (call-frames :initarg :call-frames :reader state-call-frames
                :documentation "Raw CDP call frames, as shown (index = frame number).")
   (exception :initarg :exception :initform nil :reader state-exception
              :documentation "RemoteObject of the thrown value, when the stop is an exception.")
   (abort-mode :initarg :abort-mode :initform :terminate :reader state-abort-mode
               :type (member :terminate :propagate :resume)
               :documentation "What the ABORT restart does (see STOP-ABORT-MODE).")
   (run :initarg :run :initform nil :reader state-run))
  (:documentation "A V8 pause. There is one at a time, so the level is always 1."))

(defun exception-stop-p (state)
  (and (member (cdp-debugger-state-reason state) '("exception" "promiseRejection") :test #'equal) t))

;;; Remote values as text

(defun remote-brief (remote)
  "Short text for a RemoteObject (with its preview, when it has one)."
  (let ((type (jget remote "type"))
        (preview (jget remote "preview")))
    (flet ((property-text (p)
             (let ((value (jget p "value")))
               (format nil "~A: ~A" (jget p "name")
                       (if (equal (jget p "type") "string") (js-string (or value "")) (or value (jget p "type")))))))
      (cond ((equal type "undefined") "undefined")
            ((equal type "string") (js-string (or (jget remote "value") "")))
            ((jget remote "unserializableValue"))
            ((equal (jget remote "subtype") "null") "null")
            ((equal type "boolean") (if (jget remote "value") "true" "false"))
            ((and preview (member (jget remote "subtype") '(nil "array") :test #'equal)
                  (equal type "object"))
             (let ((items (mapcar (if (equal (jget remote "subtype") "array")
                                      (lambda (p) (if (equal (jget p "type") "string")
                                                      (js-string (or (jget p "value") ""))
                                                      (or (jget p "value") (jget p "type"))))
                                      #'property-text)
                                  (jlist (jget preview "properties")))))
               (format nil "~A ~:[{~;[~]~{~A~^, ~}~:[~;, …~]~:[}~;]~]"
                       (or (jget remote "description") (jget remote "className") "Object")
                       (equal (jget remote "subtype") "array") items (jget preview "overflow")
                       (equal (jget remote "subtype") "array"))))
            ((jget remote "description"))
            ((jget remote "value") (princ-to-string (jget remote "value")))
            (t (or type "?"))))))

(defun remote-argument (remote)
  "RemoteObject → CallArgument."
  (cond ((jget remote "objectId") (obj "objectId" (jget remote "objectId")))
        ((jget remote "unserializableValue")
         (obj "unserializableValue" (jget remote "unserializableValue")))
        ((nth-value 1 (gethash "value" remote)) (obj "value" (gethash "value" remote)))
        (t (obj))))

(defun value-argument (value)
  (obj "value" value))

(defun exception-details-text (details)
  (or (jget details "exception" "description")
      (and (jget details "exception") (remote-brief (jget details "exception")))
      (jget details "text")
      "exception"))

(defun helper-source ()
  (alexandria:read-file-into-string (asdf:system-relative-pathname "repl-backend-cdp" "js/helper.js")
                                    :external-format :utf-8))

(defun install-helper (conn context-id)
  "Evaluate js/helper.js in a context (NIL: the default one). → the helper's object id."
  (let* ((installer (cdp-call conn "Runtime.evaluate"
                              (obj "expression" (helper-source) "silent" t "objectGroup" *object-group*
                                   "contextId" (or context-id :omit))))
         (helper (progn
                   (when (jget installer "exceptionDetails")
                     (error 'repl-protocol-error
                            :message (format nil "the helper does not load: ~A"
                                             (exception-details-text (jget installer "exceptionDetails")))))
                   (cdp-call conn "Runtime.callFunctionOn"
                             (obj "objectId" (jget installer "result" "objectId")
                                  "functionDeclaration" "function (name) { return this(name); }"
                                  "arguments" (vector (value-argument *binding-name*))
                                  "objectGroup" *object-group*
                                  "silent" t)))))
    (when (jget helper "exceptionDetails")
      (error 'repl-protocol-error
             :message (format nil "the helper does not start: ~A"
                              (exception-details-text (jget helper "exceptionDetails")))))
    (jget helper "result" "objectId")))

(defun helper-for (conn context-id)
  "Object id of the helper in context CONTEXT-ID (NIL: the main one). A value
can only be handed to the helper of its own context, so other contexts get a
helper of their own the first time they are used."
  (let ((main (main-context conn)))
    (if (or (null context-id) (and main (eql context-id (context-id main))))
        (connection-helper conn)
        (or (with-state (conn) (gethash context-id (connection-helpers conn)))
            (let ((id (install-helper conn context-id)))
              (with-state (conn) (setf (gethash context-id (connection-helpers conn)) id))
              id)))))

(defparameter *call-url* "repl-backend-cdp-call"
  "sourceURL of our own calls into the runtime. Not blackboxed: a step that
outlived the stepped code pauses in the next thing that runs, and it has to be
one of these (HANDLE-PAUSED resumes it), not the user's next evaluation.")

(defun own-source (source)
  (format nil "~A~%//# sourceURL=~A" source *call-url*))

(defun helper-call (conn function arguments &key remote await context)
  "Call FUNCTION of the helper (of context id CONTEXT) with ARGUMENTS
(CallArguments). → its value, or its RemoteObject with REMOTE. A throw is a
REPL-REMOTE-ERROR."
  (let ((reply (cdp-call conn "Runtime.callFunctionOn"
                         (obj "objectId" (helper-for conn context)
                              ;; V8 puts the declaration in parentheses: the comment goes inside
                              "functionDeclaration"
                              (format nil "function (name, ...args) { return this[name](...args);~%//# sourceURL=~A~%}"
                                      *call-url*)
                              "arguments" (coerce (cons (value-argument function) arguments) 'vector)
                              "returnByValue" (not remote)
                              "awaitPromise" (and await t)
                              "objectGroup" *object-group*
                              "generatePreview" (and remote t)
                              "silent" t))))
    (when (jget reply "exceptionDetails")
      (error 'repl-remote-error :reason (exception-details-text (jget reply "exceptionDetails"))))
    (if remote
        (jget reply "result")
        (jget reply "result" "value"))))

(defun page-name (conn)
  "The name of a page's own context, which the browser leaves empty: the page's
URL without query, fragment and data, or NIL."
  (let ((url (handler-case (jget (cdp-call conn "Target.getTargetInfo") "targetInfo" "url")
               (repl-remote-error () nil))))
    (and url
         (subseq url 0 (position-if (if (alexandria:starts-with-subseq "data:" url)
                                        (lambda (char) (char= char #\,))
                                        (lambda (char) (find char "?#")))
                                    url)))))

;;; Contexts

(defun resolve-context (conn designator)
  "Execution context id for DESIGNATOR (a name, an id or NIL: the default)."
  (let ((designator (or designator (cdp-connection-default-context conn))))
    (etypecase designator
      (null nil)
      (integer designator)
      (string
       (let ((found (or (with-state (conn)
                          (find-if (lambda (c) (or (equal (context-name c) designator)
                                                   (equal (context-unique-id c) designator)
                                                   (equal (princ-to-string (context-id c)) designator)))
                                   (connection-contexts conn)))
                        ;; what REPL-CONNECTION-INFO calls a page's own context
                        (let ((main (main-context conn)))
                          (and main
                               (context-frame-id main)
                               (equal (page-name conn) designator)
                               main)))))
         (unless found
           (error 'repl-remote-error :reason (format nil "no execution context ~S" designator)))
         (context-id found))))))

(defun main-context (conn)
  "The context calls without :CONTEXT run in. Every frame of a page has a default
one; the page's own is that of the frame its endpoint is named after."
  (with-state (conn)
    (let ((contexts (connection-contexts conn))
          (url (cdp-connection-url conn)))
      (or (find-if (lambda (c)
                     (and (context-default-p c)
                          (context-frame-id c)
                          (alexandria:ends-with-subseq (context-frame-id c) url)))
                   contexts)
          (find-if #'context-default-p contexts)
          (first (last contexts))))))

;;; Starting and finishing runs

(defun start-run (conn expression &key context (kind :eval) data)
  "Evaluate EXPRESSION as user code (REPL mode, top-level await). → RUN.
Node runs it from its event loop (the helper's in-process session), so it can
be interrupted. In other runtimes it is a Runtime.evaluate on the websocket.
While the runtime is paused the event loop and promises stand still: then it
is a plain Runtime.evaluate (no top-level await, no redeclaring)."
  (require-open conn)
  (let* ((context-id (resolve-context conn context))
         (helper (helper-for conn context-id)) ; its context needs one before the run
         (scheduled nil)
         (paused nil)
         (run (with-state (conn)
                (let ((run (make-run (format nil "~A-~D~@[@~D~]" (connection-token-prefix conn)
                                             (incf (connection-next-token conn)) context-id)
                                     kind (list* :context-id context-id data))))
                  (setf paused (and (connection-current-stop conn) t)
                        scheduled (and (connection-scheduled-p conn) (not paused)))
                  (setf (gethash (run-token run) (connection-runs conn)) run
                        (connection-run-order conn) (append (connection-run-order conn) (list run)))
                  run)))
         (params (obj "expression" expression "replMode" (not paused) "awaitPromise" (not paused)
                      "contextId" (or context-id :omit)))
         (started nil))
    (declare (ignore helper))
    (unwind-protect
         (progn
           (if scheduled
               (helper-call conn "run" (list (value-argument (run-token run)) (value-argument params)))
               (progn
                 (setf (gethash "objectGroup" params) *object-group*)
                 (setf (run-message-id run) (cdp-send conn "Runtime.evaluate" params run))))
           (setf started t)
           run)
      (unless started (forget-run conn run)))))

(defun forget-run (conn run)
  "Drop RUN: whatever it still reports is ignored."
  (with-state (conn)
    (remhash (run-token run) (connection-runs conn))
    (when (run-message-id run) (remhash (run-message-id run) (connection-pending conn)))
    (setf (connection-run-order conn) (remove run (connection-run-order conn)))
    (wake conn)))

(defun finish-run (conn run status)
  "Call with the state lock held."
  (setf (run-status run) status)
  (remhash (run-token run) (connection-runs conn))
  (setf (connection-run-order conn) (remove run (connection-run-order conn)))
  (wake conn))

(defun note-direct-reply (conn run message)
  "Reply to RUN's Runtime.evaluate. Call with the state lock held."
  (remhash (run-message-id run) (connection-pending conn))
  (setf (run-raw run) message)
  (finish-run conn run :raw))

(defun note-done (conn payload)
  "The helper finished a scheduled run."
  (with-state (conn)
    (let ((run (gethash (jget payload "token") (connection-runs conn))))
      (when run
        (setf (run-outcome run) payload)
        (finish-run conn run :done)))))

(defun run-final-outcome (conn run)
  "RUN's outcome object; for a direct run this asks the helper to print the value."
  (or (run-outcome run)
      (setf (run-outcome run)
            (let* ((message (run-raw run))
                   (failure (jget message "error")))
              (if failure
                  (obj "failed" (or (jget failure "message") "error"))
                  (let* ((details (jget message "result" "exceptionDetails"))
                         (remote (or (and details (jget details "exception"))
                                     (jget message "result" "result")
                                     (obj)))
                         (outcome (handler-case
                                      (helper-call conn "outcome"
                                                   (list (value-argument (run-token run))
                                                         (remote-argument remote)
                                                         (value-argument (and details t)))
                                                   :context (getf (run-data run) :context-id))
                                    ;; a value of another world: what the inspector says of it
                                    (repl-remote-error ()
                                      (let ((text (or (jget remote "description") (remote-brief remote))))
                                        (obj "text" (if details (format nil "Uncaught ~A" text) text)
                                             "thrown" (and details t)
                                             "message" (first-lines text)))))))
                    (when details
                      (setf (gethash "line" outcome) (jget details "lineNumber")
                            (gethash "column" outcome) (jget details "columnNumber")
                            (gethash "scriptId" outcome) (jget details "scriptId")))
                    outcome))))))

;;; Events

(defun note-runtime-output (conn text)
  "TEXT goes to the oldest pending run, else to the session's output."
  (when (plusp (length text))
    (unless (with-state (conn)
              (let ((run (first (connection-run-order conn))))
                (when run (write-string text (run-output run)) t)))
      (session-note-output conn text))))

(defun script-url (conn script-id)
  (with-state (conn) (gethash script-id (connection-scripts conn))))

(defun internal-url-p (url)
  (and url (or (alexandria:starts-with-subseq "node:" url)
               (equal url *helper-url*)
               (equal url *call-url*))))

(defun frame-url (conn frame)
  (let ((url (script-url conn (jget frame "location" "scriptId"))))
    (if (plusp (length url)) url (jget frame "url"))))

(defun visible-frames (conn frames)
  "FRAMES without the helper's own frames under a scheduled evaluation."
  (let ((cut (position-if (lambda (f) (equal (frame-url conn f) *helper-url*)) frames)))
    (cond ((null cut) frames)
          ((and (plusp cut) (equal (frame-url conn (nth (1- cut) frames)) "node:inspector"))
           (subseq frames 0 (1- cut)))
          (t (subseq frames 0 cut)))))

(defun frame-description (conn frame)
  (let ((name (jget frame "functionName"))
        (url (frame-url conn frame)))
    (format nil "~A (~A:~D:~D)"
            (if (plusp (length name)) name "(anonymous)")
            (if (plusp (length url)) url "<eval>")
            (1+ (or (jget frame "location" "lineNumber") 0))
            (1+ (or (jget frame "location" "columnNumber") 0)))))

(defun first-lines (text)
  "TEXT up to its stack trace."
  (let ((cut (search (format nil "~%    at ") text)))
    (if cut (subseq text 0 cut) text)))

(defun stop-abort-mode (conn frames exceptionp)
  "How ABORT leaves a stop with raw call FRAMES.
:PROPAGATE, an exception stop: resume, the exception ends the evaluation.
Terminating there can crash Node (\"async hook stack has become corrupted\"
after a rejected promise), and nothing in the code was going to catch it.
:RESUME, Node paused in a callback of its own (a timer, an I/O callback) with
no evaluation of ours below it: Runtime.terminateExecution would unwind
through Node's callback scope and crash the process the same way, so the code
is only resumed.
:TERMINATE otherwise: Runtime.terminateExecution, then resume."
  (cond (exceptionp :propagate)
        ((and (connection-stdio-p conn) frames
              (alexandria:starts-with-subseq "node:" (or (frame-url conn (first (last frames))) ""))
              (notany (lambda (frame) (equal (frame-url conn frame) *helper-url*)) frames))
         :resume)
        (t :terminate)))

(defun output-so-far (conn run)
  "What RUN wrote until now; its result still gets all of it."
  (with-state (conn)
    (let ((text (get-output-stream-string (run-output run))))
      (write-string text (run-output run))
      text)))

(defun make-stop (conn params run)
  (let* ((reason (or (jget params "reason") "other"))
         (all (jlist (jget params "callFrames")))
         (frames (or (visible-frames conn all) all))
         (data (jget params "data"))
         (exceptionp (member reason '("exception" "promiseRejection") :test #'equal))
         (abort-mode (stop-abort-mode conn all exceptionp))
         (context (main-context conn)))
    (make-instance
     'cdp-debugger-state
     :thread (if context (context-name context) "main")
     :level 1
     :reason reason
     :run run
     :request-id (and run (run-token run))
     :continuations (if run (list (run-token run)) '())
     :exception (and exceptionp data)
     :abort-mode abort-mode
     :output
     (if run (output-so-far conn run) "")
     :call-frames frames
     :condition (cond ((and exceptionp data)
                       (first-lines (or (jget data "description") (remote-brief data))))
                      ((equal reason "other") "Paused: debugger statement or breakpoint")
                      (t (format nil "Paused: ~A" reason)))
     :condition-type (if (and exceptionp data)
                         (or (jget data "className") (jget data "type"))
                         reason)
     :restarts (list (make-instance 'restart-info
                                    :index 0 :name "ABORT"
                                    :description (ecase abort-mode
                                                   (:terminate "Stop the evaluation.")
                                                   (:propagate "End the evaluation with this exception.")
                                                   (:resume "Resume: code in a Node callback cannot be stopped.")))
                     (make-instance 'restart-info :index 1 :name "CONTINUE"
                                                  :description (if exceptionp
                                                                   "Resume: the exception propagates."
                                                                   "Resume.")))
     :frames (loop for frame in frames
                   for i from 0
                   collect (make-instance 'frame-info
                                          :index i
                                          :description (frame-description conn frame)
                                          :restartable (and (not exceptionp)
                                                            (jget frame "canBeRestarted")
                                                            t))))))

(defun send-ignoring-close (conn method)
  (handler-case (cdp-send conn method)
    (repl-connection-error () nil)))

(defun handle-paused (conn params)
  (let* ((frames (jlist (jget params "callFrames")))
         (reason (jget params "reason")))
    (if (and (not (member reason '("exception" "promiseRejection") :test #'equal))
             (or (null frames) (internal-url-p (frame-url conn (first frames)))))
        ;; a step that left the evaluated code: do not stop in Node's
        ;; internals or in a call of our own
        (send-ignoring-close conn "Debugger.resume")
        (let* ((run (with-state (conn) (first (connection-run-order conn))))
               (state (make-stop conn params run))
               (old (with-state (conn) (connection-current-stop conn))))
          (when old (session-leave-debugger conn old))
          (session-enter-debugger conn state)
          (with-state (conn)
            (setf (connection-current-stop conn) state)
            (incf (connection-pause-serial conn))
            (when run
              (setf (run-stop run) state
                    (run-stop-serial run) (connection-pause-serial conn)))
            (wake conn))))))

(defun handle-resumed (conn)
  (let ((state (with-state (conn)
                 (prog1 (connection-current-stop conn)
                   (setf (connection-current-stop conn) nil)
                   (wake conn)))))
    (when state (session-leave-debugger conn state))))

(defun console-text (params)
  (format nil "~{~A~^ ~}~%"
          (loop for arg in (jlist (jget params "args"))
                collect (if (equal (jget arg "type") "string")
                            (or (jget arg "value") "")
                            (remote-brief arg)))))

(defun handle-binding (conn params)
  (when (equal (jget params "name") *binding-name*)
    ;; evaluated code can call the binding too: ignore what is not ours
    (let* ((payload (handler-case (decode-json (or (jget params "payload") ""))
                      (repl-protocol-error () nil)))
           (kind (jget payload "k")))
      (cond ((equal kind "out") (note-runtime-output conn (or (jget payload "s") "")))
            ((equal kind "trace") (session-note-event conn :trace (or (jget payload "s") "")))
            ((equal kind "done") (note-done conn payload))))))

(defun handle-context-destroyed (conn id)
  (let ((gone (with-state (conn)
                (let ((context (find id (connection-contexts conn) :key #'context-id)))
                  (remhash id (connection-helpers conn))
                  (setf (connection-contexts conn) (remove context (connection-contexts conn)))
                  context))))
    ;; Node is exiting: it keeps its process until the inspector's clients
    ;; have gone, so hang up. (A browser page gets a new context on navigation.)
    (when (and gone (context-default-p gone) (connection-stdio-p conn))
      (mark-closed conn "the runtime exited" :peer t)
      (bt2:make-thread (lambda () (close-websocket conn)) :name "cdp hang up"))))

(defun handle-event (conn method params)
  (alexandria:switch (method :test #'equal)
    ("Runtime.bindingCalled" (handle-binding conn params))
    ("Debugger.paused" (handle-paused conn params))
    ("Debugger.resumed" (handle-resumed conn))
    ("Debugger.scriptParsed"
     (let ((id (jget params "scriptId"))
           (url (or (jget params "url") "")))
       (with-state (conn)
         (setf (gethash id (connection-scripts conn)) url)
         (when (plusp (length url))
           (setf (gethash url (connection-script-ids conn)) id)))))
    ("Runtime.consoleAPICalled"
     (unless (connection-stdio-p conn)
       (note-runtime-output conn (console-text params))))
    ("Runtime.exceptionThrown"
     (unless (connection-stdio-p conn)
       (note-runtime-output
        conn (format nil "Uncaught ~A~%" (exception-details-text (jget params "exceptionDetails"))))))
    ("Runtime.executionContextCreated"
     (let ((c (jget params "context")))
       (with-state (conn)
         ;; a context told twice is still one context
         (setf (connection-contexts conn)
               (cons (make-context (jget c "id") (jget c "name") (and (jget c "auxData" "isDefault") t)
                                   (jget c "uniqueId") (jget c "auxData" "frameId"))
                     (remove (jget c "id") (connection-contexts conn) :key #'context-id))))))
    ("Runtime.executionContextDestroyed" (handle-context-destroyed conn (jget params "executionContextId")))
    ("Runtime.executionContextsCleared"
     (with-state (conn)
       (clrhash (connection-helpers conn))
       (setf (connection-contexts conn) '())))))

;;; Waiting for a run

(defun outcome-location (conn run outcome)
  "SOURCE-LOCATION of a thrown OUTCOME, or NIL."
  (let ((line (jget outcome "line")))
    (when line
      (let* ((url (or (script-url conn (jget outcome "scriptId")) ""))
             (code (getf (run-data run) :code))
             (lines (and code (uiop:split-string code :separator '(#\Newline))))
             (own (or (zerop (length url)) (equal url (getf (run-data run) :filename)))))
        (make-instance 'source-location
                       :file (if (plusp (length url)) url (getf (run-data run) :filename))
                       :line (1+ line)
                       :position (and own lines (< line (length lines))
                                      (+ (reduce #'+ (subseq lines 0 line) :key (lambda (l) (1+ (length l))))
                                         (or (jget outcome "column") 0)))
                       :snippet (and own lines (< line (length lines)) (nth line lines)))))))

(defun run-result (conn run)
  "RUN finished: its EVAL-RESULT or COMPILE-RESULT."
  (let* ((outcome (run-final-outcome conn run))
         (output (get-output-stream-string (run-output run)))
         (failed (jget outcome "failed"))
         (thrown (jget outcome "thrown")))
    (ecase (run-kind run)
      (:eval
       (cond (failed (make-instance 'eval-result :output output :aborted t
                                                 :reason (or (run-abort-reason run) failed)))
             (thrown (make-instance 'eval-result :output output :aborted t
                                                 :id (run-token run)
                                                 :reason (or (run-abort-reason run)
                                                             (jget outcome "text"))))
             (t (make-instance 'eval-result :output output :id (run-token run)
                                            :values (list (or (jget outcome "text") "undefined"))))))
      (:compile
       (note-runtime-output conn output)
       (make-instance 'compile-result
                      :success (not (or failed thrown))
                      :loaded (not (or failed thrown))
                      :notes (when (or failed thrown)
                               (list (make-instance 'compiler-note
                                                    :severity :error
                                                    :message (or (run-abort-reason run) failed
                                                                 (jget outcome "message")
                                                                 (jget outcome "text"))
                                                    :location (outcome-location conn run outcome)))))))))

(defun await-run (conn run &key (timeout *repl-timeout*) (seen 0))
  "Wait for RUN. → its result, or the DEBUGGER-STATE of a stop newer than
pause serial SEEN. No answer within TIMEOUT seconds signals REPL-TIMEOUT with
restarts KEEP-WAITING and INTERRUPT; a caller that unwinds abandons the run."
  (let ((deadline (deadline-after timeout))
        (settled nil))
    (unwind-protect
         (loop
           (multiple-value-bind (status value)
               (with-state (conn)
                 (loop
                   (cond ((not (eq (run-status run) :pending)) (return :done))
                         ((> (run-stop-serial run) seen) (return (values :stop (run-stop run))))
                         ((session-closed-p conn)
                          (return (values :closed (connection-close-reason conn))))
                         ((past-deadline-p deadline) (return :timeout))
                         (t (wait-for-state conn deadline)))))
             (ecase status
               (:done (setf settled t) (return (run-result conn run)))
               (:stop (setf settled t) (return value))
               (:closed (error 'repl-connection-error :message (or value "connection closed")))
               (:timeout
                (restart-case (error 'repl-timeout :seconds timeout :request (run-token run))
                  (keep-waiting ()
                    :report "Keep waiting for the result"
                    (setf deadline (deadline-after timeout)))
                  (interrupt ()
                    :report "Interrupt the evaluation in the runtime"
                    (repl-interrupt conn)
                    (setf deadline (deadline-after timeout))))))))
      (unless settled (forget-run conn run)))))
