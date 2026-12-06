(defpackage #:repl-backend-cdp
  (:use #:cl #:repl-protocol)
  (:export #:cdp-backend
           #:make-cdp-backend
           #:cdp-backend-command
           #:cdp-backend-live-edit-p
           #:cdp-connection
           #:cdp-connection-url
           #:cdp-connection-default-context
           #:cdp-debugger-state
           #:cdp-debugger-state-reason
           #:cdp-call
           #:*call-timeout*))
