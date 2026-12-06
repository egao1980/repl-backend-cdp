(in-package #:repl-backend-cdp)

;;; Evaluate, interrupt, load, compile.

(defmethod repl-eval ((conn cdp-connection) string &key package context (timeout *repl-timeout*))
  "Evaluate STRING as the Node REPL would: let/const/class can be declared
again, top-level await works. → EVAL-RESULT (one printed value), or the
DEBUGGER-STATE of a V8 pause (uncaught exception, debugger statement)."
  (await-run conn (start-run conn string :context (or package context)) :timeout timeout))

(defun pending-runs (conn)
  (with-state (conn) (copy-list (connection-run-order conn))))

(defun give-up-runs (conn runs)
  "After a termination: those of RUNS that have not finished and are not
paused will get no answer (their promise never settles). They finish here, as
aborted with their abort reason; what they report later is dropped."
  (with-state (conn)
    (unless (connection-current-stop conn)
      (dolist (run runs)
        (when (eq (run-status run) :pending)
          (setf (run-outcome run) (obj "failed" (or (run-abort-reason run) "Interrupted")))
          (when (run-message-id run)
            (remhash (run-message-id run) (connection-pending conn)))
          (finish-run conn run :done))))))

(defmethod repl-interrupt ((conn cdp-connection) &key thread)
  "Stop what runs: Runtime.terminateExecution ends running JavaScript (a busy
loop included) and its evaluation finishes as aborted. An evaluation that
still waits afterwards (an await on something that has not happened) is given
up: it finishes as aborted here, and its promise is left to the runtime.
While the runtime is paused in the debugger nothing is done: use a restart."
  (declare (ignore thread))
  (require-open conn)
  (unless (repl-debugger-state conn)
    (let ((runs (pending-runs conn)))
      (dolist (run runs)
        (unless (run-abort-reason run) (setf (run-abort-reason run) "Interrupted")))
      (cdp-call conn "Runtime.terminateExecution")
      (absorb-termination conn)
      (give-up-runs conn runs)))
  t)

;;; Load

(defun unit-global-name (name)
  "JavaScript identifier for unit NAME: the last path segment without its
extension, camel-cased (\"./my-lib.mjs\" → myLib, \"node:fs\" → fs). A data: or
blob: URL has no name of its own: unit."
  (if (member (url-scheme name) '("data" "blob") :test #'equalp)
      "unit"
      (let* ((leaf (subseq name (1+ (or (position-if (lambda (c) (member c '(#\/ #\\ #\:))) name :from-end t) -1))))
             (dot (position #\. leaf :from-end t))
             (stem (if (and dot (plusp dot)) (subseq leaf 0 dot) leaf))
             (upcase nil)
             (id (with-output-to-string (out)
                   (loop for c across stem
                         do (cond ((or (alphanumericp c) (char= c #\$) (char= c #\_))
                                   (write-char (if upcase (char-upcase c) c) out)
                                   (setf upcase nil))
                                  (t (setf upcase t)))))))
        (cond ((zerop (length id)) "unit")
              ((digit-char-p (char id 0)) (concatenate 'string "_" id))
              (t id)))))

(defun url-scheme (name)
  "The scheme of NAME when it is a URL, else NIL."
  (let ((colon (position #\: name)))
    (and colon (> colon 1)
         (alpha-char-p (char name 0))
         (every (lambda (c) (or (alphanumericp c) (find c "+.-"))) (subseq name 0 colon))
         (subseq name 0 colon))))

(defun unit-file-p (name)
  "True when NAME is a file path: it has a directory or a script extension, and
is not a URL (node:fs, data:…, https://…; one letter before the colon is a
Windows drive)."
  (and (not (url-scheme name))
       (or (find #\/ name) (find #\\ name)
           (member (pathname-type name) '("js" "mjs" "cjs" "json") :test #'equalp))
       t))

(defmethod repl-load-system ((conn cdp-connection) name)
  "Import NAME: a package or built-in module name, or a file path (ES module or
CommonJS). The namespace object is the value, and is bound to a global named
after the unit (UNIT-GLOBAL-NAME). A file is loaded again on every call."
  (let* ((name (string name))
         (file (and (unit-file-p name) t))
         (path (if (and file (probe-file name))
                   (uiop:native-namestring (truename name))
                   name)))
    (await-run conn
               (start-run conn
                          (format nil "globalThis[~A] = await globalThis[Symbol.for('repl-backend-cdp')].load(~A, ~:[false~;true~])"
                                  (js-string (unit-global-name name)) (js-string path) file)))))

;;; Compile

(defun with-source-url (code filename)
  (format nil "~A~%//# sourceURL=~A" code filename))

(defun details-note (details filename code)
  "COMPILER-NOTE from CDP exceptionDetails of a script that does not parse."
  (let* ((line (or (jget details "lineNumber") 0))
         (column (or (jget details "columnNumber") 0))
         (lines (uiop:split-string code :separator '(#\Newline))))
    (make-instance 'compiler-note
                   :severity :error
                   :message (first-lines (exception-details-text details))
                   :location (make-instance
                              'source-location
                              :file filename :line (1+ line)
                              :position (and (< line (length lines))
                                             (+ (reduce #'+ (subseq lines 0 line)
                                                        :key (lambda (l) (1+ (length l))))
                                                column))
                              :snippet (and (< line (length lines)) (nth line lines))))))

(defun await-stop-settled (conn &optional (seconds 2))
  "After a live edit of the paused function V8 restarts its frame: wait until
the runtime is paused again or has nothing left to run."
  (let ((deadline (deadline-after seconds)))
    (with-state (conn)
      (loop until (or (connection-current-stop conn)
                      (null (connection-run-order conn))
                      (session-closed-p conn)
                      (past-deadline-p deadline))
            do (wait-for-state conn deadline)))))

(defun live-edit (conn script-id code filename)
  "Debugger.setScriptSource on a script that is on the stack. → COMPILE-RESULT."
  (let* ((reply (cdp-call conn "Debugger.setScriptSource"
                          (obj "scriptId" script-id "scriptSource" (with-source-url code filename)
                               "allowTopFrameEditing" t)))
         (status (jget reply "status")))
    (cond ((equal status "Ok")
           ;; a round trip, then the restarted frame's new stop
           (cdp-call conn "Runtime.evaluate" (obj "expression" "0" "silent" t))
           (await-stop-settled conn)
           (make-instance 'compile-result :success t :loaded t))
          ((equal status "CompileError")
           (make-instance 'compile-result
                          :success nil
                          :notes (list (details-note (jget reply "exceptionDetails") filename code))))
          (t
           (make-instance 'compile-result
                          :success nil
                          :notes (list (make-instance 'compiler-note
                                                      :severity :error
                                                      :message (format nil "live edit refused: ~A" status))))))))

(defmethod repl-compile-string ((conn cdp-connection) string
                                &key package context filename position (timeout *repl-timeout*))
  "Run STRING as a script named FILENAME (its sourceURL: stack traces and
REPL-FIND-DEFINITIONS point there). → COMPILE-RESULT; code that does not parse
gives a located note. While the runtime is paused and live edit is there, a
FILENAME that is already loaded is patched in place (Debugger.setScriptSource):
its functions change, top-level code does not run again, and V8 restarts the
paused function when it was edited. POSITION is ignored."
  (declare (ignore position))
  (let* ((filename (or filename (format nil "repl-~D.js" (with-state (conn)
                                                           (incf (connection-compile-counter conn))))))
         (loaded (with-state (conn) (gethash filename (connection-script-ids conn)))))
    (if (and loaded (connection-live-edit-p conn) (repl-debugger-state conn))
        (live-edit conn loaded string filename)
        (await-run conn
                   (start-run conn (with-source-url string filename)
                              :context (or package context) :kind :compile
                              :data (list :filename filename :code string))
                   :timeout timeout))))

(defmethod repl-compile-file ((conn cdp-connection) pathname &key load)
  "Check that the script at PATHNAME parses (Runtime.compileScript); with LOAD
run it too, as REPL-COMPILE-STRING with the file as FILENAME. The file is read
by this Lisp."
  (let ((code (alexandria:read-file-into-string pathname :external-format :utf-8))
        (filename (uiop:native-namestring pathname)))
    (if load
        (repl-compile-string conn code :filename filename)
        (let* ((reply (cdp-call conn "Runtime.compileScript"
                                (obj "expression" code "sourceURL" filename "persistScript" nil)))
               (details (jget reply "exceptionDetails")))
          (make-instance 'compile-result
                         :success (not details)
                         :notes (and details (list (details-note details filename code))))))))
