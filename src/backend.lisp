(in-package #:repl-backend-cdp)

;;; Lifecycle: spawn Node with the inspector, or attach to an endpoint.

(defun system-file (name)
  (asdf:system-relative-pathname "repl-backend-cdp" name))

(defun probe-live-edit (conn source)
  "True when Debugger.setScriptSource works here (V8 has it behind
--inspector-live-edit): a dry run on the helper's own script."
  (let ((id (with-state (conn) (gethash *helper-url* (connection-script-ids conn)))))
    (and id
         (handler-case
             (equal (jget (cdp-call conn "Debugger.setScriptSource"
                                    (obj "scriptId" id "scriptSource" source "dryRun" t))
                          "status")
                    "Ok")
           (repl-remote-error () nil)))))

(defun setup-session (conn)
  "Enable the domains, install the helper, pause on uncaught exceptions."
  (cdp-call conn "Runtime.enable")
  (cdp-call conn "Debugger.enable")
  (cdp-call conn "Runtime.addBinding" (obj "name" *binding-name*))
  (setf (connection-helper conn) (install-helper conn nil))
  (let ((flags (jget (cdp-call conn "Runtime.callFunctionOn"
                               (obj "objectId" (connection-helper conn)
                                    "functionDeclaration"
                                    "function () { return { scheduled: this.scheduled, stdio: this.stdio }; }"
                                    "returnByValue" t "silent" t))
                     "result" "value")))
    (setf (connection-scheduled-p conn) (and (jget flags "scheduled") t)
          (connection-stdio-p conn) (and (jget flags "stdio") t)))
  (cdp-call conn "Debugger.setPauseOnExceptions" (obj "state" "uncaught"))
  (cdp-call conn "Debugger.setBlackboxPatterns"
            (obj "patterns" (vector "^node:" "^repl-backend-cdp:")))
  (setf (connection-live-edit-p conn) (probe-live-edit conn (helper-source)))
  ;; a target started with --inspect-brk waits for this
  (cdp-call conn "Runtime.runIfWaitingForDebugger")
  conn)

(defun open-connection (backend url &rest initargs)
  (let ((conn (apply #'make-instance 'cdp-connection :backend backend :url url initargs))
        (ready nil))
    (open-websocket conn)
    (unwind-protect
         (progn (setup-session conn)
                (setf ready t)
                conn)
      (unless ready (close-websocket conn)))))

(defun browser-pages (browser-url)
  "→ (values urls pid) of the browser at BROWSER-URL (its /devtools/browser/ID
endpoint): the websocket URLs of its pages, and the pid of its main process or
NIL. Only this endpoint tells the pid, a page's does not."
  (let ((conn (make-instance 'cdp-connection :url browser-url))
        (base (subseq browser-url 0 (search "/devtools/browser/" browser-url))))
    (open-websocket conn)
    (unwind-protect
         (values
          (loop for target in (jlist (jget (cdp-call conn "Target.getTargets") "targetInfos"))
                when (equal (jget target "type") "page")
                  collect (format nil "~A/devtools/page/~A" base (jget target "targetId")))
          (handler-case
              (jget (find "browser" (jlist (jget (cdp-call conn "SystemInfo.getProcessInfo") "processInfo"))
                          :key (lambda (process) (jget process "type")) :test #'equal)
                    "id")
            (repl-remote-error () nil)))
      (close-websocket conn))))

(defmethod repl-connect ((backend cdp-backend) &key host port url)
  "Attach to a CDP endpoint. URL is ws://HOST:PORT/ID (what `node --inspect`
prints), a page endpoint ws://HOST:PORT/devtools/page/ID, or a browser endpoint
ws://HOST:PORT/devtools/browser/ID: then its first page.
Without URL, the inspector at HOST (default 127.0.0.1) and PORT is asked for its
targets, through HTTP-PROTOCOL:*HTTP-BACKEND*: the first page of a browser, or
the only target of a Node."
  (unless (or url port)
    (error 'repl-connection-error
           :message "give :port (and :host when it is not this machine), or :url, the endpoint's websocket URL"))
  (let ((url (or url (discover-target-url host port))))
    (if (search "/devtools/browser/" url)
        (multiple-value-bind (pages pid) (browser-pages url)
          (unless pages
            (error 'repl-connection-error
                   :message (format nil "the browser at ~A has no page" url)))
          (open-connection backend (first pages) :browser-pid pid))
        (open-connection backend url))))

;;; Spawn

(defun file-text (path)
  (if (and path (probe-file path))
      (handler-case (alexandria:read-file-into-string path :external-format :utf-8)
        (stream-error () ""))
      ""))

(defun text-tail (text &optional (max 4000))
  (subseq text (max 0 (- (length text) max))))

(defun inspector-url (text)
  "The ws:// URL Node printed (the whole line is there), or NIL."
  (let* ((start (search "ws://" text))
         (end (and start (position-if (lambda (c) (member c '(#\Newline #\Return #\Space))) text :start start))))
    (and end (subseq text start end))))

(defun kill-process (process)
  (when process
    (handler-case
        (progn
          (handler-bind ((process-protocol:process-group-error #'continue))
            (process-protocol:kill process :force t :tree t))
          (process-protocol:wait process :timeout 5))
      (process-protocol:process-error () nil))))

(defun launch-node (command live-edit directory env timeout)
  "→ (values websocket-url process log-file)."
  (multiple-value-bind (program found) (find-program (first command))
    (unless found
      (error 'repl-spawn-error :message (format nil "~A is not on PATH" (first command))))
    (let* ((log (merge-pathnames (format nil "repl-cdp-~36R.log" (random (expt 36 8) (make-random-state t)))
                                 (uiop:temporary-directory)))
           (argv (append (list program) (rest command)
                         (list "--inspect=127.0.0.1:0")
                         (when live-edit (list "--inspector-live-edit"))
                         (list (uiop:native-namestring (system-file "js/bootstrap.js")))))
           (process (handler-case
                        (process-protocol:launch
                         argv :output log :error-output :output :directory directory :env env
                         :process-group (and (process-protocol:supports-p :process-group) t))
                      ;; SBCL's RUN-PROGRAM signals a SIMPLE-ERROR for a program it cannot run
                      ((or process-protocol:process-error file-error simple-error) (e)
                        (error 'repl-spawn-error :message (format nil "cannot run ~{~A~^ ~}" argv)
                                                 :cause e))))
           (deadline (deadline-after timeout)))
      (loop
        (let ((url (inspector-url (file-text log))))
          (when url (return (values url process log))))
        (unless (process-protocol:alive-p process)
          (let ((text (file-text log)))
            (uiop:delete-file-if-exists log)
            (error 'repl-spawn-error :message "the runtime exited before its inspector was ready"
                                     :log (text-tail text))))
        (when (past-deadline-p deadline)
          (kill-process process)
          (let ((text (file-text log)))
            (uiop:delete-file-if-exists log)
            (error 'repl-spawn-error :message (format nil "no inspector URL after ~D s" timeout)
                                     :log (text-tail text))))
        (sleep 0.05)))))

(defmethod repl-spawn ((backend cdp-backend) &key command directory env (timeout 30))
  "Start Node with its inspector on a free loopback port, running
js/bootstrap.js, and attach. Needs a process-protocol backend."
  (let ((command (or command (cdp-backend-command backend)))
        (live-edit (cdp-backend-live-edit-p backend)))
    (multiple-value-bind (url process log)
        (handler-bind ((repl-spawn-error
                         (lambda (e)
                           ;; a Node whose V8 does not know the flag: start without it
                           (when (and live-edit
                                      (search "inspector-live-edit" (or (repl-spawn-error-log e) "")))
                             (invoke-restart 'without-live-edit)))))
          (restart-case (launch-node command live-edit directory env timeout)
            (without-live-edit ()
              :report "Start the runtime without --inspector-live-edit"
              (launch-node command nil directory env timeout))))
      (let ((ready nil))
        (unwind-protect
             (let ((conn (open-connection backend url :process process :log-file log)))
               (setf ready t)
               conn)
          (unless ready
            (kill-process process)
            (uiop:delete-file-if-exists log)))))))

(defmethod repl-disconnect ((conn cdp-connection) &key kill)
  (close-websocket conn)
  (when (and kill (connection-process conn))
    (kill-process (connection-process conn))
    (when (connection-log-file conn)
      (uiop:delete-file-if-exists (connection-log-file conn))))
  t)

;;; What the session is

(defun node-connection-p (conn)
  (connection-stdio-p conn))

(defmethod repl-capabilities ((conn cdp-connection))
  (append '(:eval :output :interrupt :eval-context
            :load-unit :compile-string :compile-file :compiler-notes :redefine-function
            :break-on-error :backtrace :frame-locals :frame-source :eval-in-frame :step
            :restart-frame
            :inspect :inspect-frame-var :inspect-condition
            :describe :arglist :completions :apropos :find-definitions
            :trace-function :trace-values :threads)
          ;; vm contexts keep definitions apart; files load again with a fresh cache key
          (when (node-connection-p conn) '(:namespaces :reload-unit))
          (when (connection-live-edit-p conn) '(:patch-live-frame))))

(defmethod repl-connection-info ((conn cdp-connection))
  (let* ((info (helper-call conn "info" '()))
         (browser (and (equal (jget info "implementation") "browser")
                       (handler-case (jget (cdp-call conn "Browser.getVersion") "product")
                         (repl-remote-error () nil))))
         (slash (and browser (position #\/ browser)))
         (context (if (cdp-connection-default-context conn)
                      (princ-to-string (cdp-connection-default-context conn))
                      (let* ((main (main-context conn)) (name (and main (context-name main))))
                        (if (and browser (equal name ""))
                            (page-name conn)
                            name))))
         (process (connection-process conn)))
    (make-instance 'connection-info
                   :language :javascript
                   :implementation (if slash (subseq browser 0 slash) (jget info "implementation"))
                   :version (if slash (subseq browser (1+ slash)) (jget info "version"))
                   :pid (or (jget info "pid")
                            (and process (process-protocol:pid process))
                            (connection-browser-pid conn))
                   :features (append (when (node-connection-p conn) '("NODE"))
                                     (when (connection-live-edit-p conn) '("LIVE-EDIT")))
                   :context context)))
