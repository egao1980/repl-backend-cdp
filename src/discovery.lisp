(in-package #:repl-backend-cdp)

;;; From host and port to a websocket URL: the inspector lists its targets at
;;; http://HOST:PORT/json/list (Node and browsers).

(defparameter *discovery-host* "127.0.0.1"
  "Host asked when the caller names none.")

(defun refuse-connection (cause control &rest arguments)
  (error 'repl-connection-error :message (apply #'format nil control arguments) :cause cause))

(defun fetch-target-list (address)
  "→ the target objects the inspector at ADDRESS (HOST:PORT) lists. The request goes
straight there: no proxy, no redirect."
  (unless http-protocol:*http-backend*
    (refuse-connection nil "finding the target at ~A takes an HTTP request, and http-protocol:*http-backend* is not set: set it (http-backend-async, http-backend-dexador, …) or give :url" address))
  (let ((url (format nil "http://~A/json/list" address)))
    (handler-case
        (http:with-client (client :max-redirects 0 :http-version :http/1.1 :timeout 10
                                  :proxy (http-protocol:make-http-proxy-config
                                          :proxy nil :no-proxy nil :use-system-proxy nil :system nil)
                                  :defaults (list :max-response-body-octets (* 16 1024 1024)))
          (let ((response (http:get url :client client)))
            (unless (eql (http:response-status response) 200)
              (refuse-connection nil "~A answered with status ~A" url (http:response-status response)))
            (let ((targets (decode-json (http:response-data response :text))))
              (unless (and (vectorp targets) (not (stringp targets)))
                (refuse-connection nil "~A did not answer with a list of targets" url))
              (jlist targets))))
      ((or http-protocol:http-error http-protocol:http-protocol-error repl-protocol-error) (e)
        (refuse-connection e "cannot list the targets at ~A: ~A" address e)))))

(defun target-url (target address)
  "The websocket URL of TARGET at ADDRESS, or NIL when it has none (another client
holds it). Only the path is the inspector's word: the host and port stay the caller's."
  (let* ((url (jget target "webSocketDebuggerUrl"))
         (scheme (and (stringp url) (search "://" url)))
         (path (and scheme (position #\/ url :start (+ scheme 3)))))
    (when (and path (every (lambda (char) (char< #\Space char #\Rubout)) url))
      (format nil "ws://~A~A" address (subseq url path)))))

(defun discover-target-url (host port)
  "→ the websocket URL of the target to attach to at HOST (NIL: loopback) and PORT:
the first page of a browser, or the only target of a Node."
  (check-type port (integer 1 65535))
  (let ((address (http-protocol:format-host-port (or host *discovery-host*) port)))
    (flet ((urls (targets type)
             (loop for target in targets
                   for url = (and (equal (jget target "type") type) (target-url target address))
                   when url collect url)))
      (let* ((targets (fetch-target-list address))
             (nodes (urls targets "node")))
        (cond ((first (urls targets "page")))
              ((null nodes)
               (refuse-connection nil "~A has no page or Node target to attach to" address))
              ((rest nodes)
               (refuse-connection nil "~A has several Node targets, give one as :url: ~{~A~^, ~}"
                                  address nodes))
              (t (first nodes)))))))
