(in-package #:repl-backend-cdp/tests)

;;; Attach by host and port (#5): /json/list names the targets.

(defclass canned-http (http-protocol:http-backend)
  ((status :initarg :status :initform 200 :reader canned-status)
   (body :initarg :body :reader canned-body)
   (urls :initform '() :accessor asked-urls))
  (:documentation "An HTTP backend that gives one answer and keeps the URLs it was asked for."))

(defmethod http-protocol:send ((backend canned-http) client request &key)
  (declare (ignore client))
  (push (http-protocol:http-request-url request) (asked-urls backend))
  (make-instance 'http-protocol:http-response
                 :status (canned-status backend)
                 :headers (make-hash-table :test 'equal)
                 :body (encoding-protocol:encode-to-octets (canned-body backend) :encoding :utf-8)))

(defun target (type url &optional (title "t"))
  (format nil "{\"type\":~S,\"title\":~S~@[,\"webSocketDebuggerUrl\":~S~]}" type title url))

(defun targets (&rest targets)
  (format nil "[~{~A~^,~}]" targets))

(defun discover (body &key (status 200) host (port 9222))
  "→ (values the websocket URL chosen for BODY, the /json/list URL asked)."
  (let* ((backend (make-instance 'canned-http :status status :body body))
         (http-protocol:*http-backend* backend))
    (values (repl-backend-cdp::discover-target-url host port)
            (first (asked-urls backend)))))

(defun refusal (thunk)
  "The message of the REPL-CONNECTION-ERROR THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (repl-connection-error (e) (princ-to-string e))))

(defun count-matches (needle text)
  (loop for start = (search needle text) then (search needle text :start2 (1+ start))
        while start count t))

(deftest discovery-address
  (testing "no host: the loopback address"
    (multiple-value-bind (url asked)
        (discover (targets (target "page" "ws://127.0.0.1:9222/devtools/page/A")))
      (ok (equal asked "http://127.0.0.1:9222/json/list"))
      (ok (equal url "ws://127.0.0.1:9222/devtools/page/A"))))
  (testing "a host the caller names, IPv6 too"
    (multiple-value-bind (url asked)
        (discover (targets (target "node" "ws://[::1]:9229/id")) :host "::1" :port 9229)
      (ok (equal asked "http://[::1]:9229/json/list"))
      (ok (equal url "ws://[::1]:9229/id"))))
  (testing "the answer cannot name another host"
    (ok (equal (discover (targets (target "page" "ws://elsewhere.example:1/devtools/page/A")))
               "ws://127.0.0.1:9222/devtools/page/A"))))

(deftest discovery-choice
  (testing "the first page, not a worker or an extension"
    (ok (equal (discover (targets (target "service_worker" "ws://127.0.0.1:9222/devtools/page/W")
                                  (target "page" "ws://127.0.0.1:9222/devtools/page/A")
                                  (target "page" "ws://127.0.0.1:9222/devtools/page/B")))
               "ws://127.0.0.1:9222/devtools/page/A")))
  (testing "a page without a websocket URL is taken by another client"
    (ok (equal (discover (targets (target "page" nil)
                                  (target "page" "ws://127.0.0.1:9222/devtools/page/B")))
               "ws://127.0.0.1:9222/devtools/page/B")))
  (testing "several Node targets: the caller chooses"
    (let ((message (refusal (lambda ()
                              (discover (targets (target "node" "ws://127.0.0.1:9222/one")
                                                 (target "node" "ws://127.0.0.1:9222/two")))))))
      (ok (search "ws://127.0.0.1:9222/one" message))
      (ok (search "ws://127.0.0.1:9222/two" message)))))

(deftest discovery-refusals
  (testing "nothing to attach to"
    (ok (refusal (lambda () (discover "[]"))))
    (ok (refusal (lambda () (discover (targets (target "service_worker" "ws://127.0.0.1:9222/x")))))))
  (testing "an answer that is not a target list"
    (ok (refusal (lambda () (discover "<html>"))))
    (ok (refusal (lambda () (discover "{}"))))
    (ok (search "404" (refusal (lambda () (discover "[]" :status 404))))))
  (testing "a target URL with a line break or without a path"
    (ok (refusal (lambda () (discover "[{\"type\":\"page\",\"webSocketDebuggerUrl\":\"ws://h/a\\r\\nX: y\"}]"))))
    (ok (refusal (lambda () (discover (targets (target "page" "ws://h")))))))
  (testing "no port"
    (ok (search ":port" (refusal (lambda () (repl-connect (make-cdp-backend) :host "127.0.0.1"))))))
  (testing "no HTTP backend"
    (let ((http-protocol:*http-backend* nil))
      (ok (search "*http-backend*" (refusal (lambda () (repl-connect (make-cdp-backend) :port 9222)))))))
  (testing "nobody listens"
    (let ((http-protocol:*http-backend* (real-http-backend)))
      (let ((condition (handler-case (repl-connect (make-cdp-backend) :port 1)
                         (repl-connection-error (e) e))))
        (ok (typep condition 'repl-connection-error))
        (ok (= 1 (count-matches (princ-to-string (repl-connection-error-cause condition))
                                (princ-to-string condition)))
            "the cause is told once")))))

(deftest attach-by-port
  (if (node-available-p)
      (progn
        (process-backend-uiop:use-uiop-process-backend)
        (multiple-value-bind (url process log) (launch-plain-node)
          (unwind-protect
               (let* ((http-protocol:*http-backend* (real-http-backend))
                      (conn (repl-connect (make-cdp-backend) :port (url-port url))))
                 (unwind-protect
                      (progn
                        (ok (equal (cdp-connection-url conn) url))
                        (ok (equal (value-of conn "fromTheScript") "'already here'")))
                   (repl-disconnect conn)))
            (process-protocol:kill process :force t)
            (process-protocol:wait process :timeout 5)
            (uiop:delete-file-if-exists log))))
      (skip "node is not on PATH")))
