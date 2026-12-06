(in-package #:repl-backend-cdp)

;;; The V8 debugger while paused: frames, scopes, restarts, stepping.

(defun stop-frame (conn index)
  "→ (values raw-call-frame state) for frame INDEX of the current stop."
  (let* ((state (session-require-debugger conn))
         (frames (state-call-frames state)))
    (unless (and (integerp index) (< -1 index (length frames)))
      (error 'repl-remote-error
             :reason (format nil "no frame ~A: the stop has ~D frame~:P" index (length frames))))
    (values (nth index frames) state)))

(defmethod repl-backtrace ((conn cdp-connection) &key (start 0) (end 100))
  (let ((frames (debugger-state-frames (session-require-debugger conn))))
    (subseq frames (min start (length frames)) (min end (length frames)))))

(defparameter *variable-scopes* '("local" "block" "catch" "closure" "module" "eval" "with")
  "Scope types whose variables are a frame's locals (script and global scopes are left out).")

(defun frame-variables (conn frame)
  "Variables of raw FRAME, innermost scope first: list of (name . RemoteObject)."
  (loop for scope in (jlist (jget frame "scopeChain"))
        when (member (jget scope "type") *variable-scopes* :test #'equal)
          append (loop for property in (jlist (jget (cdp-call conn "Runtime.getProperties"
                                                              (obj "objectId" (jget scope "object" "objectId")
                                                                   "generatePreview" t))
                                                    "result"))
                       when (jget property "value")
                         collect (cons (jget property "name") (jget property "value")))))

(defmethod repl-frame-locals ((conn cdp-connection) frame)
  (loop for (name . remote) in (frame-variables conn (stop-frame conn frame))
        for id from 0
        collect (make-instance 'frame-local :name name :id id :value (remote-brief remote))))

(defun script-source (conn script-id)
  (or (jget (cdp-call conn "Debugger.getScriptSource" (obj "scriptId" script-id)) "scriptSource") ""))

(defun url-file (url)
  "URL as a file name: a file: URL loses its scheme and query."
  (let* ((path (if (alexandria:starts-with-subseq "file://" url) (subseq url 7) url))
         (query (and (not (eq path url)) (position #\? path))))
    (if query (subseq path 0 query) path)))

(defun script-location (conn script-id line column)
  "SOURCE-LOCATION of 0-based LINE and COLUMN in a script."
  (let* ((url (or (script-url conn script-id) ""))
         (lines (uiop:split-string (script-source conn script-id) :separator '(#\Newline)))
         (known (< -1 line (length lines))))
    (make-instance 'source-location
                   :file (if (plusp (length url)) (url-file url) (format nil "<eval ~A>" script-id))
                   :line (1+ line)
                   :position (and known
                                  (+ (reduce #'+ (subseq lines 0 line) :key (lambda (l) (1+ (length l))))
                                     (or column 0)))
                   :snippet (and known (nth line lines)))))

(defmethod repl-frame-source ((conn cdp-connection) frame)
  (let ((location (jget (stop-frame conn frame) "location")))
    (script-location conn (jget location "scriptId")
                     (or (jget location "lineNumber") 0) (jget location "columnNumber"))))

(defmethod repl-eval-in-frame ((conn cdp-connection) frame string &key package context)
  "Evaluate STRING in FRAME's scope. → the printed value. When STRING throws,
the text of the error is returned (\"Uncaught …\"); the stop stays as it is."
  (declare (ignore package context))
  (let* ((reply (cdp-call conn "Debugger.evaluateOnCallFrame"
                          (obj "callFrameId" (jget (stop-frame conn frame) "callFrameId")
                               "expression" string "objectGroup" *object-group* "silent" t)))
         (details (jget reply "exceptionDetails")))
    (if details
        (format nil "Uncaught ~A" (exception-details-text details))
        (handler-case (helper-call conn "fmt" (list (remote-argument (jget reply "result"))))
          ;; a frame of another context: its values are not the main helper's
          (repl-remote-error () (remote-brief (jget reply "result")))))))

;;; Resuming

(defun await-unowned-stop (conn seen)
  "A stop no evaluation of ours owns was resumed: the next stop, should one
come within half a second, else NIL."
  (let ((deadline (deadline-after 0.5)))
    (with-state (conn)
      (loop
        (cond ((and (> (connection-pause-serial conn) seen) (connection-current-stop conn))
               (return (connection-current-stop conn)))
              ((or (session-closed-p conn) (past-deadline-p deadline)) (return nil))
              (t (wait-for-state conn deadline)))))))

(defun resume-stop (conn state thunk &key aborted)
  "Call THUNK (it resumes the runtime), then wait like the evaluation that
stopped: → the next DEBUGGER-STATE or the result."
  (let ((run (state-run state))
        (seen (with-state (conn) (connection-pause-serial conn))))
    (funcall thunk)
    (if run
        (await-run conn run :seen seen)
        (or (await-unowned-stop conn seen)
            (make-instance 'eval-result :aborted (and aborted t) :reason aborted)))))

(defun absorb-termination (conn)
  "A round trip after Runtime.terminateExecution: what the termination ended
has reported by the time it returns, and a termination that found nothing to
end is used up here, not by the next evaluation."
  (handler-case (cdp-call conn "Runtime.evaluate" (obj "expression" "0" "silent" t))
    (repl-remote-error () nil)))

(defmethod repl-invoke-restart ((conn cdp-connection) restart &key level)
  "Restart 0, ABORT: end the evaluation; its result is aborted. At an exception
stop the exception is let through; at a debugger statement or a step the code
is terminated (see STOP-ABORT-MODE for the one case that is only resumed).
Restart 1, CONTINUE: resume; an exception propagates to the evaluation."
  (declare (ignore level))
  (let* ((state (session-require-debugger conn))
         (run (state-run state))
         (count (length (debugger-state-restarts state))))
    (unless (and (integerp restart) (< -1 restart count))
      (error 'repl-invalid-restart :index restart :count count))
    (if (zerop restart)
        (let ((reason (format nil "Aborted: ~A" (debugger-state-condition state))))
          (when run (setf (run-abort-reason run) reason))
          (resume-stop conn state
                       (if (eq (state-abort-mode state) :terminate)
                           (lambda ()
                             ;; its reply comes only after the resume
                             (cdp-send conn "Runtime.terminateExecution")
                             (cdp-call conn "Debugger.resume")
                             (absorb-termination conn)
                             ;; terminated in a continuation: its promise never settles
                             (when run (give-up-runs conn (list run))))
                           (lambda () (cdp-call conn "Debugger.resume")))
                       :aborted reason))
        (resume-stop conn state (lambda () (cdp-call conn "Debugger.resume"))))))

(defmethod repl-step ((conn cdp-connection) frame &key (mode :into))
  "Step the paused code (FRAME is not used: V8 steps from the top frame)."
  (declare (ignore frame))
  (let* ((state (session-require-debugger conn))
         (method (ecase mode
                   (:into "Debugger.stepInto")
                   (:next "Debugger.stepOver")
                   (:out "Debugger.stepOut")))
         (result (resume-stop conn state (lambda () (cdp-call conn method)))))
    (unless (typep result 'debugger-state)
      ;; the step left the code: use it up here, not in the next evaluation
      (cdp-call conn "Runtime.evaluate" (obj "expression" (own-source "0") "silent" t)))
    result))

(defmethod repl-restart-frame ((conn cdp-connection) frame)
  "Run FRAME's function again from its start. → the stop at its first
statement. Not from an exception stop: V8 (Node 26) hangs when a frame is
restarted while an exception is being thrown."
  (multiple-value-bind (raw state) (stop-frame conn frame)
    (when (exception-stop-p state)
      (error 'repl-remote-error
             :reason "V8 cannot restart a frame while an exception is being thrown; restart frames from a debugger statement or a step"))
    (unless (jget raw "canBeRestarted")
      (error 'repl-remote-error :reason (format nil "frame ~D cannot be restarted" frame)))
    (resume-stop conn state
                 (lambda ()
                   (cdp-call conn "Debugger.restartFrame"
                             (obj "callFrameId" (jget raw "callFrameId") "mode" "StepInto"))))))
