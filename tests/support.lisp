(in-package #:repl-backend-cdp/tests)

(defun node-available-p ()
  (nth-value 1 (find-program "node")))

(deffixture node ()
  "A freshly spawned Node session."
  (process-backend-uiop:use-uiop-process-backend)
  (let ((conn (repl-spawn (make-cdp-backend))))
    (yield conn)
    (repl-disconnect conn :kill t)))

(defmacro with-node ((conn) &body body)
  "Run BODY with CONN, a freshly spawned Node. Skipped when there is no node."
  `(if (node-available-p)
       (with-fixture (,conn node) ,@body)
       (skip "node is not on PATH")))

(defun value-of (conn code &rest keys)
  "The one printed value of CODE, or the result when it is not a plain value."
  (let ((r (apply #'repl-eval conn code keys)))
    (if (and (typep r 'eval-result) (not (eval-result-aborted-p r)))
        (first (eval-result-values r))
        r)))

(deftest runtime-version
  ;; first in the run: the log says what was tested
  (with-node (conn)
    (let ((info (repl-connection-info conn)))
      (diag (format nil "Node ~A on ~A, live edit: ~:[no~;yes~]"
                    (connection-info-version info) (software-type)
                    (repl-capability-p conn :patch-live-frame)))
      (ok (plusp (length (connection-info-version info)))))))

(defun abort-stops (conn)
  (loop while (repl-debugger-state conn)
        do (handler-case (repl-invoke-restart conn 0)
             (repl-not-in-debugger () (return)))))

(defun frame-line (conn &optional (frame 0))
  (source-location-line (repl-frame-source conn frame)))

(defun make-temporary-directory ()
  (let ((directory (uiop:ensure-directory-pathname
                    (uiop:merge-pathnames*
                     (format nil "repl-cdp-test-~36R/" (random (expt 36 8) (make-random-state t)))
                     (uiop:temporary-directory)))))
    (ensure-directories-exist directory)
    directory))

(deffixture temporary-directory ()
  "A fresh directory, deleted afterwards."
  (let ((directory (make-temporary-directory)))
    (yield directory)
    (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))

(defun write-file (path text)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out))
  path)

(defun wait-until (predicate &optional (seconds 5))
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        thereis (funcall predicate)
        until (> (get-internal-real-time) deadline)
        do (sleep 0.05)))

(defun url-port (url)
  "The port of ws://HOST:PORT/…"
  (parse-integer url :start (1+ (position #\: url :start 5)) :junk-allowed t))

(defun real-http-backend ()
  (setf http-backend-async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend)
  (http-backend-async:make-async-backend))
