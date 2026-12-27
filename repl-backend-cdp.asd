(defsystem "repl-backend-cdp"
  :version "0.3.0"
  :description "Chrome DevTools Protocol backend for repl-protocol: a live JavaScript runtime (Node.js, a browser page) as a REPL session with the V8 debugger"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "repl-protocol" "0.11.1")
               "process-protocol"
               "ws-protocol"
               (:version "ws-backend-websocket-driver" "0.9.0")
               (:version "json-protocol" "0.22.0")
               (:version "http-protocol" "0.16.0")
               "alexandria"
               "bordeaux-threads")
  :serial t
  :components ((:module "js"
                :components ((:static-file "bootstrap.js")
                             (:static-file "helper.js")))
               (:module "src"
                :serial t
                :components ((:file "package")
                             (:file "json")
                             (:file "connection")
                             (:file "runs")
                             (:file "discovery")
                             (:file "backend")
                             (:file "eval")
                             (:file "debugger")
                             (:file "inspector")
                             (:file "lookup"))))
  :in-order-to ((test-op (test-op "repl-backend-cdp/tests"))))

(defsystem "repl-backend-cdp/tests"
  :depends-on ("repl-backend-cdp" "repl-protocol/conformance"
               (:version "process-backend-uiop" "0.3.9")
               "http-backend-async"
               "event-backend-libuv"
               "encoding-protocol"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "conformance-test")
               (:file "eval-test")
               (:file "debugger-test")
               (:file "lookup-test")
               (:file "lifecycle-test")
               (:file "discovery-test")
               (:file "browser-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
