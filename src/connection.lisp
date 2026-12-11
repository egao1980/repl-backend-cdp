(in-package #:repl-backend-cdp)

;;; One websocket to a CDP endpoint. The websocket's reader thread dispatches
;;; replies by message id and hands events to HANDLE-EVENT (runs.lisp).

(defvar *call-timeout* 30
  "Seconds a protocol command waits for its reply.")

(defparameter *binding-name* "__replBackendCdpEmit"
  "Global function (Runtime.addBinding) the helper reports through.")

(defparameter *helper-url* "repl-backend-cdp:helper"
  "sourceURL of js/helper.js in the runtime.")

(defparameter *object-group* "repl-backend-cdp"
  "Object group of the RemoteObjects this backend holds.")

(defclass cdp-backend (repl-backend)
  ((command :initarg :command :initform '("node") :accessor cdp-backend-command
            :documentation "Program and leading arguments REPL-SPAWN runs.")
   (live-edit :initarg :live-edit :initform t :accessor cdp-backend-live-edit-p
              :documentation "Start Node with --inspector-live-edit (Debugger.setScriptSource)."))
  (:documentation "The Chrome DevTools Protocol (V8 inspector): Node.js, browser pages."))

(defun make-cdp-backend (&key (command '("node")) (live-edit t))
  (make-instance 'cdp-backend :command command :live-edit live-edit))

(defstruct (context (:constructor make-context (id name default-p unique-id)))
  "An execution context, from Runtime.executionContextCreated."
  id name default-p unique-id)

(defclass cdp-connection (session-connection)
  ((url :initarg :url :reader cdp-connection-url)
   (websocket :initform nil :accessor connection-websocket)
   (send-lock :initform (bt2:make-lock :name "cdp send") :reader connection-send-lock)
   (cv :initform (bt2:make-condition-variable :name "cdp state") :reader connection-cv)
   (next-id :initform 0 :accessor connection-next-id)
   (pending :initform (make-hash-table) :reader connection-pending
            :documentation "Message id → reply cell (STATUS VALUE), or a RUN.")
   (close-reason :initform nil :accessor connection-close-reason)
   ;; runs (runs.lisp)
   (token-prefix :initform (format nil "~36R" (random (expt 36 6) (make-random-state t)))
                 :reader connection-token-prefix)
   (next-token :initform 0 :accessor connection-next-token)
   (runs :initform (make-hash-table :test 'equal) :reader connection-runs
         :documentation "Token → pending RUN.")
   (run-order :initform '() :accessor connection-run-order
              :documentation "Pending runs, oldest first.")
   (pause-serial :initform 0 :accessor connection-pause-serial)
   (current-stop :initform nil :accessor connection-current-stop)
   ;; runtime state
   (contexts :initform '() :accessor connection-contexts)
   (scripts :initform (make-hash-table :test 'equal) :reader connection-scripts
            :documentation "Script id → url.")
   (script-ids :initform (make-hash-table :test 'equal) :reader connection-script-ids
               :documentation "Script url → id of the latest script parsed with it.")
   (helper :initform nil :accessor connection-helper
           :documentation "Object id of the helper (js/helper.js).")
   (helpers :initform (make-hash-table) :reader connection-helpers
            :documentation "Context id → object id of the helper installed in another context.")
   (scheduled :initform nil :accessor connection-scheduled-p
              :documentation "Evaluations go through the helper's in-process session (Node).")
   (stdio :initform nil :accessor connection-stdio-p
          :documentation "The helper reports process.stdout / stderr writes.")
   (live-edit :initform nil :accessor connection-live-edit-p)
   (default-context :initarg :default-context :initform nil
                    :accessor cdp-connection-default-context
                    :documentation "Context (name or id) of calls without :CONTEXT; NIL is the main one.")
   (log-file :initarg :log-file :initform nil :accessor connection-log-file)
   (compile-counter :initform 0 :accessor connection-compile-counter)
   ;; inspector (inspector.lisp)
   (inspector-stack :initform (make-array 8 :adjustable t :fill-pointer 0) :accessor connection-inspector-stack)
   (inspector-index :initform -1 :accessor connection-inspector-index))
  (:documentation "A session with one JavaScript runtime over CDP."))

(defmethod print-object ((conn cdp-connection) stream)
  (print-unreadable-object (conn stream :type t)
    (format stream "~A~:[~; closed~]" (cdp-connection-url conn) (session-closed-p conn))))

(defmacro with-state ((conn) &body body)
  "Run BODY holding CONN's state lock. Not re-entrant."
  `(bt2:with-lock-held ((session-lock ,conn)) ,@body))

(defun wake (conn)
  "Call with the state lock held."
  (bt2:condition-broadcast (connection-cv conn)))

(defun wait-for-state (conn deadline)
  "Call with the state lock held: wait for a change, at most until DEADLINE
(internal real time, or NIL: a second)."
  (bt2:condition-wait (connection-cv conn) (session-lock conn)
                      :timeout (if deadline
                                   (max 0.01 (/ (- deadline (get-internal-real-time))
                                                internal-time-units-per-second))
                                   1)))

(defun deadline-after (seconds)
  (and seconds (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second)))))

(defun past-deadline-p (deadline)
  (and deadline (>= (get-internal-real-time) deadline)))

(defun mark-closed (conn reason &key peer)
  "Mark CONN closed with REASON and wake the waiters. PEER: the other side
ended it (runtime exited, websocket closed or failed); then the listener
gets :CLOSED once (repl-protocol 0.6.0). → true when this call closed it."
  (let ((closed (with-state (conn)
                  (prog1 (unless (session-closed-p conn)
                           (setf (session-closed-p conn) t
                                 (connection-close-reason conn) reason)
                           t)
                    (wake conn)))))
    (when (and closed peer)
      (notify-listener conn :closed reason))
    closed))

(defun require-open (conn)
  (when (session-closed-p conn)
    (error 'repl-connection-error
           :message (or (connection-close-reason conn) "connection is closed"))))

;;; Sending

(defun cdp-send (conn method &optional (params (obj)) cell)
  "Send METHOD with PARAMS. CELL, when given, receives the reply. → message id.
A failed write (or a websocket no longer open) closes CONN as the peer
ending it: the listener gets :CLOSED once (0.2.1), then REPL-CONNECTION-ERROR."
  (require-open conn)
  (let ((id (with-state (conn)
              (let ((id (incf (connection-next-id conn))))
                (when cell (setf (gethash id (connection-pending conn)) cell))
                id))))
    (flet ((fail (problem cause)
             (with-state (conn) (remhash id (connection-pending conn)))
             (mark-closed conn (format nil "cannot send ~A: ~A" method problem) :peer t)
             (error 'repl-connection-error
                    :message (format nil "cannot send ~A: ~A" method problem) :cause cause)))
      (let ((websocket (connection-websocket conn)))
        ;; ws-backend-websocket-driver drops a send on a closed websocket
        ;; without an error: check the state first
        (unless (eq (ws:ready-state websocket) :open)
          (fail (format nil "the websocket is ~(~A~)" (ws:ready-state websocket)) nil))
        (handler-case
            (bt2:with-lock-held ((connection-send-lock conn))
              (ws:send websocket (encode-json (obj "id" id "method" method "params" params))))
          (ws-protocol:ws-error (e)
            (fail e e)))))
    id))

(defun cdp-call (conn method &optional (params (obj)) (timeout *call-timeout*))
  "Send METHOD and wait for its result (a JSON object). An error reply is a
REPL-REMOTE-ERROR, no reply within TIMEOUT seconds a REPL-TIMEOUT."
  (let* ((cell (list :waiting nil))
         (id (cdp-send conn method params cell))
         (deadline (deadline-after timeout)))
    (unwind-protect
         (with-state (conn)
           (loop
             (case (first cell)
               (:ok (return (second cell)))
               (:error (error 'repl-remote-error :reason (format nil "~A: ~A" method (second cell)))))
             (when (session-closed-p conn)
               (error 'repl-connection-error
                      :message (or (connection-close-reason conn) "connection closed")))
             (when (past-deadline-p deadline)
               (error 'repl-timeout :seconds timeout :request method))
             (wait-for-state conn deadline)))
      (with-state (conn) (remhash id (connection-pending conn))))))

;;; Receiving (websocket reader thread)

(defun handle-reply (conn id message)
  (with-state (conn)
    (let ((cell (gethash id (connection-pending conn))))
      (cond ((null cell))               ; abandoned: the late reply is dropped
            ((consp cell)
             (let ((failure (jget message "error")))
               (setf (second cell) (if failure
                                       (or (jget failure "message") "error")
                                       (or (jget message "result") (obj)))
                     (first cell) (if failure :error :ok))))
            (t (note-direct-reply conn cell message)))
      (wake conn))))

(defun handle-message (conn text)
  ;; Thread boundary: a failure here ends the connection and reaches waiters
  ;; through the close reason, as in the Swank reader loop.
  (handler-case
      (let* ((message (decode-json text))
             (id (jget message "id")))
        (if id
            (handle-reply conn id message)
            (handle-event conn (jget message "method") (jget message "params"))))
    (error (e)
      (mark-closed conn (format nil "reader failed: ~A" e) :peer t))))

(defun open-websocket (conn)
  "Connect CONN's websocket and route its messages."
  (let* ((url (cdp-connection-url conn))
         (websocket (handler-case
                        (ws:connect url
                                    :backend (ws-backend-websocket-driver:make-websocket-driver-backend)
                                    :transport :http/1.1)
                      (ws-protocol:ws-error (e)
                        (error 'repl-connection-error
                               :message (format nil "cannot connect to ~A" url) :cause e)))))
    (setf (connection-websocket conn) websocket)
    (ws:on websocket :message
           (lambda (message)
             (when (stringp message) (handle-message conn message))))
    (ws:on websocket :close
           (lambda (&rest args)
             (mark-closed conn (format nil "the websocket closed~@[ (~{~A~^ ~})~]" args) :peer t)))
    (ws:on websocket :error
           (lambda (&rest args)
             (mark-closed conn (format nil "websocket error~{ ~A~}" args) :peer t)))
    conn))

(defun close-websocket (conn)
  (mark-closed conn "closed by client")
  (let ((websocket (connection-websocket conn)))
    (when websocket
      (handler-case (ws:close websocket)
        (ws-protocol:ws-error () nil)))))
