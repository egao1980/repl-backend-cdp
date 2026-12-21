(in-package #:repl-backend-cdp/tests)

(deftest spawn-errors
  (process-backend-uiop:use-uiop-process-backend)
  (testing "a program that is not there"
    (ok (signals (repl-spawn (make-cdp-backend :command '("no-such-node-for-repl-backend-cdp")))
            'repl-spawn-error)))
  (if (node-available-p)
      (testing "a runtime that exits at once: its output is in the condition"
        (let ((e (handler-case (repl-spawn (make-cdp-backend :command '("node" "--no-such-node-option")))
                   (repl-spawn-error (e) e))))
          (ok (typep e 'repl-spawn-error))
          (ok (search "--no-such-node-option" (repl-spawn-error-log e)))))
      (skip "node is not on PATH"))
  (testing "connect needs the websocket URL"
    (ok (signals (repl-connect (make-cdp-backend) :host "127.0.0.1" :port 9229) 'repl-connection-error))
    (ok (signals (repl-connect (make-cdp-backend) :url "ws://127.0.0.1:1/nothing") 'repl-connection-error))))

(deftest runtime-death
  (with-node (conn)
    (ok (repl-connected-p conn))
    (ok (equal (value-of conn "1") "1"))
    (testing "an evaluation that ends the process"
      (ok (signals (repl-eval conn "process.exit(3)" :timeout 10) 'repl-connection-error)))
    (testing "the connection is closed for good"
      (ok (wait-until (lambda () (not (repl-connected-p conn)))))
      (ok (signals (repl-eval conn "1") 'repl-connection-error))
      (ok (signals (repl-describe conn "process") 'repl-connection-error))
      (ok (signals (repl-interrupt conn) 'repl-connection-error)))))

(deftest runtime-killed
  (with-node (conn)
    (testing "a waiting evaluation learns that the process was killed"
      (let* ((outcome nil)
             (thread (bt2:make-thread
                      (lambda ()
                        (setf outcome (handler-case (repl-eval conn "await new Promise(() => {})" :timeout 20)
                                        (repl-connection-error (e) e))))
                      :name "cdp test doomed eval")))
        (sleep 0.3)
        (process-protocol:kill (connection-process conn) :force t)
        (bt2:join-thread thread)
        (ok (typep outcome 'repl-connection-error))
        (ok (not (repl-connected-p conn)))
        (ok (signals (repl-eval conn "1") 'repl-connection-error))))))

(deftest disconnect
  (if (node-available-p)
      (progn
        (process-backend-uiop:use-uiop-process-backend)
        (let* ((conn (repl-spawn (make-cdp-backend)))
               (process (connection-process conn))
               (log (repl-backend-cdp::connection-log-file conn)))
          (ok (process-protocol:alive-p process))
          (ok (probe-file log))
          (ok (repl-disconnect conn :kill t))
          (testing "kills the process and removes its log"
            (ok (wait-until (lambda () (not (process-protocol:alive-p process)))))
            (ok (not (probe-file log))))
          (ok (not (repl-connected-p conn)))
          (ok (signals (repl-eval conn "1") 'repl-connection-error))
          (ok (repl-disconnect conn :kill t) "again is harmless")))
      (skip "node is not on PATH")))

(defun closed-events (conn)
  "Record CONN's :CLOSED events. → a function giving the reasons, oldest first."
  (let ((lock (bt2:make-lock)) (seen '()))
    (setf (repl-event-listener conn)
          (lambda (kind data)
            (when (eq kind :closed)
              (bt2:with-lock-held (lock) (push data seen)))))
    (lambda () (bt2:with-lock-held (lock) (reverse seen)))))

(deftest closed-event
  ;; 0.2.0: the runtime or its websocket going away reaches the listener as
  ;; :CLOSED, once
  (with-node (conn)
    (testing "the process is killed from outside: one :closed with a reason"
      (let ((seen (closed-events conn)))
        (process-protocol:kill (connection-process conn) :force t)
        (ok (wait-until (lambda () (funcall seen)) 10) ":closed within 10 s")
        (ok (not (repl-connected-p conn)))
        (ok (signals (repl-eval conn "1") 'repl-connection-error))
        (sleep 0.2)
        (ok (= 1 (length (funcall seen))))
        (ok (stringp (first (funcall seen))))
        (repl-disconnect conn :kill t)
        (ok (= 1 (length (funcall seen))) "disconnect after it adds none"))))
  (with-node (conn)
    (testing "the runtime exits by itself"
      (let ((seen (closed-events conn)))
        (ok (signals (repl-eval conn "process.exit(3)" :timeout 10) 'repl-connection-error))
        (ok (wait-until (lambda () (funcall seen)) 10))
        (sleep 0.3)
        (ok (= 1 (length (funcall seen)))))))
  (with-node (conn)
    (testing "a deliberate disconnect sends none"
      (let ((seen (closed-events conn)))
        (repl-disconnect conn)
        (sleep 0.3)
        (ok (null (funcall seen))))))
  (with-node (conn)
    (testing "nor does disconnect :kill"
      (let ((seen (closed-events conn)))
        (repl-disconnect conn :kill t)
        (sleep 0.3)
        (ok (null (funcall seen))))))
  (with-node (conn)
    (testing "a failed send closes the session: one :closed, the call errors (0.2.1)"
      ;; a second websocket to the same runtime, closed, put under the
      ;; session: its sends fail while our close handlers stay quiet
      (let* ((seen (closed-events conn))
             (ours (repl-backend-cdp::connection-websocket conn))
             (dead (ws:connect (cdp-connection-url conn)
                               :backend (ws-backend-websocket-driver:make-websocket-driver-backend)
                               :transport :http/1.1)))
        (unwind-protect
             (progn
               (ws:close dead)
               (setf (repl-backend-cdp::connection-websocket conn) dead)
               (ok (signals (repl-eval conn "1 + 1" :timeout 10) 'repl-connection-error))
               (ok (not (repl-connected-p conn)))
               (sleep 0.2)
               (ok (= 1 (length (funcall seen))))
               (ok (stringp (first (funcall seen))))
               (ok (signals (repl-eval conn "1") 'repl-connection-error) "later calls error too")
               (repl-disconnect conn :kill t)
               (ok (= 1 (length (funcall seen))) "disconnect after it adds none"))
          (ws:close ours)))))
  (if (node-available-p)
      (testing "an attached target goes away: the websocket closes"
        (multiple-value-bind (url process log) (launch-plain-node)
          (unwind-protect
               (let* ((conn (repl-connect (make-cdp-backend) :url url))
                      (seen (closed-events conn)))
                 (process-protocol:kill process :force t)
                 (ok (wait-until (lambda () (funcall seen)) 10))
                 (sleep 0.2)
                 (ok (= 1 (length (funcall seen))))
                 (repl-disconnect conn))
            (ignore-errors (process-protocol:kill process :force t))
            (ignore-errors (process-protocol:wait process :timeout 5))
            (uiop:delete-file-if-exists log))))
      (skip "node is not on PATH")))

(defun launch-plain-node ()
  "A Node with its inspector on, running nothing of ours. → (values url process log)."
  (let* ((log (merge-pathnames (format nil "repl-cdp-test-~36R.log" (random (expt 36 8) (make-random-state t)))
                               (uiop:temporary-directory)))
         (process (process-protocol:launch
                   (list (find-program "node") "--inspect=127.0.0.1:0" "-e"
                         "globalThis.fromTheScript = 'already here'; setInterval(() => {}, 1000);")
                   :output log :error-output :output)))
    (ok (wait-until (lambda () (repl-backend-cdp::inspector-url (repl-backend-cdp::file-text log))) 20))
    (values (repl-backend-cdp::inspector-url (repl-backend-cdp::file-text log)) process log)))

(deftest attach-by-url
  (if (node-available-p)
      (progn
        (process-backend-uiop:use-uiop-process-backend)
        (multiple-value-bind (url process log) (launch-plain-node)
          (unwind-protect
               (let ((conn (repl-connect (make-cdp-backend) :url url)))
                 (unwind-protect
                      (progn
                        (testing "a running node --inspect"
                          (ok (equal (cdp-connection-url conn) url))
                          (ok (null (connection-process conn)))
                          (ok (equal (value-of conn "fromTheScript") "'already here'"))
                          (ok (equal (connection-info-implementation (repl-connection-info conn)) "Node.js")))
                        (testing "live edit is claimed exactly when this V8 does it without the flag"
                          ;; Node 22 edits a script as it is; later ones want --inspector-live-edit
                          (ok (repl-capability-p conn :restart-frame))
                          (repl-compile-string conn (format nil "function attachedLive(x) {~%  debugger;~%  return x + 1;~%}")
                                               :filename "/virtual/attached-live.js")
                          (if (repl-capability-p conn :patch-live-frame)
                              (progn
                                (ok (typep (repl-eval conn "attachedLive(10)") 'debugger-state))
                                (ok (compile-result-success-p
                                     (repl-compile-string conn (format nil "function attachedLive(x) {~%  return x * 100;~%}")
                                                          :filename "/virtual/attached-live.js")))
                                (ok (equal (eval-result-values
                                            (loop repeat 3
                                                  for r = (repl-invoke-restart conn 1)
                                                  unless (typep r 'debugger-state) return r))
                                           '("1000"))))
                              (let ((id (gethash "/virtual/attached-live.js" (repl-backend-cdp::connection-script-ids conn))))
                                (ok (stringp id))
                                (ok (signals (cdp-call conn "Debugger.setScriptSource"
                                                       (repl-backend-cdp::obj "scriptId" id
                                                                              "scriptSource" "function attachedLive(x) { return 0; }"))
                                      'repl-remote-error))
                                (ok (equal (value-of conn "attachedLive.toString().includes('x + 1')") "true")))))
                        (testing "output, the debugger and interrupt work as in a spawned one"
                          (ok (equal (eval-result-output (repl-eval conn "console.log('attached')"))
                                     (format nil "attached~%")))
                          (let ((state (repl-eval conn "null.attached")))
                            (ok (typep state 'debugger-state))
                            (ok (eval-result-aborted-p (repl-invoke-restart conn 0))))
                          (let ((r (handler-bind ((repl-timeout (lambda (c)
                                                                  (declare (ignore c))
                                                                  (invoke-restart 'interrupt))))
                                     (repl-eval conn "for (;;) {}" :timeout 0.3))))
                            (ok (eval-result-aborted-p r)))
                          (ok (equal (value-of conn "1 + 2") "3")))
                        (testing "a file loads without the bootstrap's require"
                          (with-fixture (directory temporary-directory)
                            (let ((file (write-file (merge-pathnames "attached-unit.mjs" directory)
                                                    "export const where = 'attached';")))
                              (repl-load-system conn (uiop:native-namestring file))
                              (ok (equal (value-of conn "attachedUnit.where") "'attached'"))))))
                   (repl-disconnect conn :kill t))
                 (testing "disconnect leaves a runtime we did not start"
                   (sleep 0.3)
                   (ok (process-protocol:alive-p process)))
                 (testing "a second session attaches to the same runtime"
                   (let ((again (repl-connect (make-cdp-backend) :url url)))
                     (unwind-protect
                          (progn
                            (ok (equal (value-of again "typeof attachedUnit") "'object'"))
                            (ok (equal (eval-result-output (repl-eval again "console.log('second')"))
                                       (format nil "second~%"))))
                       (repl-disconnect again)))))
            (process-protocol:kill process :force t)
            (process-protocol:wait process :timeout 5)
            (uiop:delete-file-if-exists log))))
      (skip "node is not on PATH")))
