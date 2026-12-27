(in-package #:repl-backend-cdp/tests)

;;; A browser page: Chrome, Chromium or Edge, when one is installed.

(defun find-browser ()
  (let ((env (uiop:getenv "CHROME_PATH")))
    (or (and env (plusp (length env)) (probe-file env) env)
        (find-if #'probe-file
                 '("/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
                   "/Applications/Chromium.app/Contents/MacOS/Chromium"
                   "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge"))
        (some (lambda (name)
                (multiple-value-bind (path found) (find-program name)
                  (and found path)))
              '("google-chrome" "google-chrome-stable" "chromium" "chromium-browser" "microsoft-edge")))))

(defun browser-endpoint (profile)
  "ws:// URL of the browser whose profile directory is PROFILE, once it is up."
  (let* ((file (merge-pathnames "DevToolsActivePort" profile))
         (lines (and (probe-file file)
                     (handler-case (uiop:read-file-lines file)
                       (file-error () nil))))
         (port (and (>= (length lines) 2) (parse-integer (first lines) :junk-allowed t))))
    (and port (plusp (length (second lines)))
         (format nil "ws://127.0.0.1:~D~A" port (second lines)))))

(defparameter *quiet-browser-flags*
  '("--use-mock-keychain" "--password-store=basic"
    "--no-first-run" "--no-default-browser-check"
    "--disable-background-networking" "--disable-component-update" "--disable-sync"
    "--disable-default-apps" "--disable-extensions")
  "Keep a test browser to itself: no login keychain (Chrome Safe Storage), no
updater, no first-run work.")

(defun remove-directory (directory &optional (seconds 10))
  "Delete DIRECTORY and what is in it. A helper process of the browser may
write there a moment longer, so retry for SECONDS. → true when gone"
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        do (handler-case (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)
             (file-error () nil))
           (unless (probe-file directory) (return t))
           (when (> (get-internal-real-time) deadline) (return nil))
           (sleep 0.2)))

(deffixture browser (temporary-directory)
  "A headless test browser: (process profile-directory). Nothing runs between
the launch and the yield, so the browser is stopped however its users fail (#17)."
  (process-backend-uiop:use-uiop-process-backend)
  (let* ((profile (uiop:ensure-directory-pathname (merge-pathnames "profile" temporary-directory)))
         (process (process-protocol:launch
                   (append (list (find-browser) "--headless=new" "--remote-debugging-port=0"
                                 (format nil "--user-data-dir=~A" (uiop:native-namestring profile)))
                           *quiet-browser-flags*
                           (list "about:blank"))
                   :output (merge-pathnames "browser.log" temporary-directory) :error-output :output
                   :process-group (and (process-protocol:supports-p :process-group) t))))
    (yield (list process profile))
    ;; the whole group: the browser and its helper processes
    (handler-bind ((process-protocol:process-group-error #'continue))
      (process-protocol:kill process :force t :tree t))
    (process-protocol:wait process :timeout 10)
    (ok (not (process-protocol:alive-p process)) "the browser is gone")
    (ok (remove-directory temporary-directory) "its profile is gone")))

(deffixture browser-page (browser)
  "A connection to a fresh page of a test browser."
  (let ((profile (second browser)))
    (ok (wait-until (lambda () (browser-endpoint profile)) 30) "the browser started")
    (let ((conn (repl-connect (make-cdp-backend) :url (browser-endpoint profile))))
      (yield conn)
      (repl-disconnect conn))))

(defmacro with-browser-page ((conn) &body body)
  `(if (find-browser)
       (with-fixture (,conn browser-page) ,@body)
       (skip "no Chrome, Chromium or Edge (set CHROME_PATH)")))

(defvar *failed-browser* nil "The browser process BROKEN-PAGE saw.")

(deffixture broken-page (browser)
  "A page whose connect fails."
  (setf *failed-browser* (first browser))
  (yield (repl-connect (make-cdp-backend) :url "ws://127.0.0.1:1/nothing")))

(deftest browser-gone-after-a-failed-connect
  (if (find-browser)
      (let ((*failed-browser* nil))
        (ok (signals (with-fixture (conn broken-page) conn) 'repl-connection-error))
        (ok *failed-browser* "the browser was launched")
        (ok (not (process-protocol:alive-p *failed-browser*)) "and is stopped (#17)"))
      (skip "no Chrome, Chromium or Edge (set CHROME_PATH)")))

(defparameter *browser-phrases*
  (list :value '("1+2" "3")
        :output '("console.log('hi'); 42" "hi")
        :state '("globalThis.conformanceS = 41" "conformanceS + 1" "42")
        :error '("function conformanceBoom(n) { throw new Error('boom ' + n) }; conformanceBoom(1)" "boom 1")
        :long "for (;;) {}"
        :load-unit (lambda (conn directory)
                     (declare (ignore conn directory))
                     (list "data:text/javascript,export function conformanceUnitF() { return 'unit-loaded'; }"
                           "unit.conformanceUnitF()" "unit-loaded" "unit.conformanceUnitF"))
        :redefine '("function conformanceR(a, b) { return 'one'; }"
                    "function conformanceR(a, b) { return 'two'; }"
                    "conformanceR(1, 2)" "one" "two")
        :bad-code "function conformanceB( { return 1 +; }"
        :frame-eval '("40 + 2" "42")
        :step "function conformanceStep(x) { debugger; let y = x + 1; return y * 2; }; conformanceStep(1)"
        :inspect '("[1, 2, 3]" "Array")
        :describe '("document" "HTMLDocument")
        :arglist '("conformanceR" "(a, b)")
        :completions '("docu" "document")
        :apropos '("timeout" "setTimeout")
        :trace '("conformanceR" "conformanceR(1, 2)" "conformanceR(1, 2)"))
  "Phrases for a browser page.")

(deftest browser-page
  (with-browser-page (conn)
    (testing "the capabilities of an attached page"
      (ok (null (set-exclusive-or
                 '(:eval :output :interrupt :eval-context
                   :load-unit
                   :compile-string :compile-file :compiler-notes :redefine-function
                   :break-on-error :backtrace :frame-locals :frame-source :eval-in-frame :step
                   :restart-frame
                   :inspect :inspect-frame-var :inspect-condition
                   :describe :arglist :completions :apropos :find-definitions
                   :trace-function :trace-values :threads)
                 (remove :patch-live-frame (repl-capabilities conn))))))
    (testing "what the session is"
      (let ((info (repl-connection-info conn)))
        (ok (eq (connection-info-language info) :javascript))
        (ok (search "Chrome" (connection-info-implementation info)))
        (ok (plusp (length (connection-info-version info))))
        (ok (typep (connection-info-pid info) '(integer 1)) "the browser's pid")
        (ok (equal (connection-info-context info) "about:blank"))
        (ok (equal (eval-result-values (repl-eval conn "6 * 7" :context (connection-info-context info)))
                   '("42"))
            "the context it names is one to evaluate in")
        (ok (signals (repl-eval conn "1" :context "about:other") 'repl-remote-error))
        (ok (null (connection-process conn)))
        (ok (search "/devtools/page/" (cdp-connection-url conn)))
        (let ((page (repl-connect (make-cdp-backend) :url (cdp-connection-url conn))))
          (unwind-protect
               (ok (null (connection-info-pid (repl-connection-info page)))
                   "a page's endpoint does not tell the pid")
            (repl-disconnect page)))))
    (testing "the browser's port alone gives its page"
      (let* ((http-protocol:*http-backend* (real-http-backend))
             (page (repl-connect (make-cdp-backend) :port (url-port (cdp-connection-url conn)))))
        (unwind-protect
             (ok (equal (cdp-connection-url page) (cdp-connection-url conn)))
          (repl-disconnect page))))
    (repl-protocol/conformance:run-capability-conformance conn *browser-phrases*)
    (testing "the page"
      (ok (equal (value-of conn "document.body.tagName") "'BODY'"))
      (ok (equal (value-of conn "document.title = 'from lisp'; document.title") "'from lisp'")))
    (testing "values print without Node's util.inspect"
      (ok (equal (value-of conn "({ a: 1, b: ['x', null], c: { d: undefined } })")
                 "{ a: 1, b: [ 'x', null ], c: { d: undefined } }"))
      (ok (equal (value-of conn "undefined") "undefined")))
    (testing "top-level await and declaring again"
      (ok (equal (value-of conn "await new Promise(r => setTimeout(() => r(42), 50))") "42"))
      (ok (equal (value-of conn "let pageLet = 1; pageLet") "1"))
      (ok (equal (value-of conn "let pageLet = 2; pageLet") "2")))
    (testing "console output, during and between evaluations"
      (ok (equal (eval-result-output (repl-eval conn "console.log('a', 1, { b: 2 })"))
                 (format nil "a 1 Object {b: 2}~%")))
      (repl-output conn :clear t)
      (repl-eval conn "setTimeout(() => console.warn('page-later'), 100); 0")
      (ok (wait-until (lambda () (search "page-later" (repl-output conn))))))
    (testing "an exception stops with frames; restart frame from a debugger statement"
      (repl-compile-string conn (format nil "function pageInner(x) {~%  const y = x * 2;~%  throw new RangeError('page ' + y);~%}")
                           :filename "page-test.js")
      (let ((state (repl-eval conn "pageInner(21)")))
        (ok (typep state 'debugger-state))
        (ok (equal (debugger-state-condition state) "RangeError: page 42"))
        (ok (equal (frame-info-description (first (repl-backtrace conn))) "pageInner (page-test.js:3:3)"))
        (ok (equal (mapcar #'frame-local-value (repl-frame-locals conn 0)) '("21" "42")))
        (ok (= (frame-line conn) 3))
        (ok (search "page 42" (eval-result-reason (repl-invoke-restart conn 1)))))
      (repl-eval conn "globalThis.pageCount = 0; function pageAgain() { pageCount++; debugger; return pageCount; }; 0")
      (ok (typep (repl-eval conn "pageAgain()") 'debugger-state))
      (ok (typep (repl-restart-frame conn 0) 'debugger-state))
      (ok (typep (repl-invoke-restart conn 1) 'debugger-state))
      (ok (equal (eval-result-values (repl-invoke-restart conn 1)) '("2"))))
    (testing "a pending await is interrupted"
      (let ((r (handler-bind ((repl-timeout (lambda (c)
                                              (declare (ignore c))
                                              (invoke-restart 'interrupt))))
                 (repl-eval conn "await new Promise(() => {})" :timeout 0.3))))
        (ok (eval-result-aborted-p r)))
      (ok (equal (value-of conn "1 + 2") "3")))
    (testing "with a frame in the page, the context is still the page's"
      (repl-eval conn "document.body.appendChild(document.createElement('iframe')); 0")
      (ok (wait-until (lambda () (< 1 (length (repl-list-threads conn))))) "the frame has a context")
      (ok (equal (connection-info-context (repl-connection-info conn)) "about:blank"))
      (ok (equal (eval-result-values (repl-eval conn "window === window.top" :context "about:blank"))
                 '("true"))))
    (testing "the context's name leaves out what follows ? or #"
      (repl-eval conn "location.hash = 'secret'; 0")
      (ok (equal (value-of conn "location.href") "'about:blank#secret'"))
      (ok (equal (connection-info-context (repl-connection-info conn)) "about:blank")))))
