(in-package #:repl-backend-cdp/tests)

(deftest eval-values
  (with-node (conn)
    (testing "printed like the Node REPL"
      (ok (equal (value-of conn "undefined") "undefined"))
      (ok (equal (value-of conn "'a' + 'b'") "'ab'"))
      (ok (equal (value-of conn "({ a: 1, b: [1, 2] })") "{ a: 1, b: [ 1, 2 ] }"))
      (ok (equal (value-of conn "null") "null"))
      (ok (equal (value-of conn "-0") "-0"))
      (ok (equal (value-of conn "10n ** 20n") "100000000000000000000n")))
    (testing "top-level await"
      (ok (equal (value-of conn "await Promise.resolve(41) + 1") "42"))
      (ok (equal (value-of conn "await new Promise(r => setTimeout(() => r('later'), 50))") "'later'")))
    (testing "let, const and class can be declared again"
      (ok (equal (value-of conn "let again = 1; again") "1"))
      (ok (equal (value-of conn "let again = 2; again") "2"))
      (ok (equal (value-of conn "const fixed = 'x'; fixed") "'x'"))
      (ok (equal (value-of conn "const fixed = 'y'; fixed") "'y'"))
      (ok (equal (value-of conn "class Again { v() { return 1 } }; new Again().v()") "1"))
      (ok (equal (value-of conn "class Again { v() { return 2 } }; new Again().v()") "2")))
    (testing "code that does not parse is an aborted result"
      (let ((r (repl-eval conn "let = = 1")))
        (ok (typep r 'eval-result))
        (ok (eval-result-aborted-p r))
        (ok (search "SyntaxError" (eval-result-reason r)))))
    (testing "require is there"
      (ok (equal (value-of conn "typeof require('node:os').platform()") "'string'")))))

(deftest eval-output
  (with-node (conn)
    (testing "console and process.stdout during the evaluation"
      (let ((r (repl-eval conn "console.log('a', { b: 1 }); process.stdout.write('raw\\n'); console.error('err'); 7")))
        (ok (equal (eval-result-values r) '("7")))
        (ok (equal (eval-result-output r) (format nil "a { b: 1 }~%raw~%err~%")))))
    (testing "a timer writes between evaluations"
      (repl-output conn :clear t)
      (let ((seen '()))
        (setf (repl-event-listener conn)
              (lambda (kind data) (when (eq kind :output) (push data seen))))
        (ok (equal (value-of conn "setTimeout(() => console.log('later-tick'), 100); 0") "0"))
        (ok (wait-until (lambda () (search "later-tick" (repl-output conn)))))
        (ok (some (lambda (text) (search "later-tick" text)) seen))
        (setf (repl-event-listener conn) nil)
        (ok (search "later-tick" (repl-output conn :clear t)))
        (ok (equal (repl-output conn) ""))))
    (testing "large output"
      (let ((r (repl-eval conn "console.log('x'.repeat(2000000)); process.stdout.write('end'); 1")))
        (ok (equal (eval-result-values r) '("1")))
        (ok (= (length (eval-result-output r)) (+ 2000000 1 3)))))
    (testing "a long string value is cut as the Node REPL cuts it"
      (ok (search "... 290000 more characters" (value-of conn "'y'.repeat(300000)")))
      (ok (equal (value-of conn "'y'.repeat(300000).length") "300000")))))

(deftest eval-concurrency
  (with-node (conn)
    (testing "two Lisp threads evaluate at once"
      (let* ((results (make-array 2 :initial-element nil))
             (threads (loop for i below 2
                            collect (let ((i i))
                                      (bt2:make-thread
                                       (lambda ()
                                         (setf (aref results i)
                                               (loop for n below 25
                                                     collect (value-of conn (format nil "~D * 1000 + ~D" i n)))))
                                       :name "cdp test eval")))))
        (mapc #'bt2:join-thread threads)
        (dotimes (i 2)
          (ok (equal (aref results i)
                     (loop for n below 25 collect (princ-to-string (+ (* i 1000) n))))))))
    (testing "calls take turns: an evaluation that waits finishes before the next (repl-protocol#60)"
      ;; CDP output and pauses carry no request id, so repl-protocol 0.11 gives
      ;; this backend's calls one at a time
      (ok (not (repl-concurrent-p conn)))
      (let* ((slow nil)
             (thread (bt2:make-thread
                      (lambda ()
                        (setf slow (value-of conn "await new Promise(r => setTimeout(() => r('slow'), 500))")))
                      :name "cdp test slow eval")))
        (sleep 0.1)
        (ok (equal (value-of conn "1 + 1") "2"))
        (bt2:join-thread thread)
        (ok (equal slow "'slow'"))))))

(deftest eval-interrupt-and-timeout
  (with-node (conn)
    (testing "a busy loop is interrupted"
      (let* ((result nil)
             (thread (bt2:make-thread (lambda () (setf result (repl-eval conn "while (true) {}" :timeout 30)))
                                      :name "cdp test busy eval")))
        (sleep 0.5)
        (ok (repl-interrupt conn))
        (bt2:join-thread thread)
        (ok (typep result 'eval-result))
        (ok (eval-result-aborted-p result))
        (ok (equal (eval-result-reason result) "Interrupted"))
        (ok (equal (value-of conn "1 + 2") "3"))))
    (testing "a pending await is interrupted"
      (let* ((result nil)
             (thread (bt2:make-thread
                      (lambda ()
                        (setf result (repl-eval conn "await new Promise(r => setTimeout(r, 60000))" :timeout 30)))
                      :name "cdp test waiting eval")))
        (sleep 0.5)
        (repl-interrupt conn)
        (bt2:join-thread thread)
        (ok (and (typep result 'eval-result) (eval-result-aborted-p result)))
        (ok (equal (value-of conn "1 + 2") "3"))))
    (testing "the INTERRUPT restart of a timeout"
      (let ((r (handler-bind ((repl-timeout (lambda (c)
                                              (ok (= (repl-timeout-seconds c) 0.3))
                                              (invoke-restart 'interrupt))))
                 (repl-eval conn "for (;;) {}" :timeout 0.3))))
        (ok (and (typep r 'eval-result) (eval-result-aborted-p r)))
        (ok (equal (value-of conn "1 + 2") "3"))))
    (testing "the KEEP-WAITING restart of a timeout"
      (let* ((timeouts 0)
             (r (handler-bind ((repl-timeout (lambda (c)
                                               (declare (ignore c))
                                               (incf timeouts)
                                               (invoke-restart 'keep-waiting))))
                  (repl-eval conn "await new Promise(r => setTimeout(() => r('late'), 700))" :timeout 0.2))))
        (ok (plusp timeouts))
        (ok (equal (eval-result-values r) '("'late'")))))
    (testing "a caller that unwinds abandons the request; its late reply is dropped"
      (ok (signals (repl-eval conn "await new Promise(r => setTimeout(() => r('dropped'), 300))" :timeout 0.1)
              'repl-timeout))
      (sleep 0.6)
      (ok (equal (value-of conn "7") "7"))
      (ok (null (repl-debugger-state conn))))))

(deftest eval-contexts
  (with-node (conn)
    (repl-eval conn "globalThis.box = require('vm').createContext({ marker: 'boxed' }, { name: 'box' }); 0")
    (testing "a vm context is a :context, by name or id"
      (ok (equal (value-of conn "marker" :context "box") "'boxed'"))
      (ok (equal (value-of conn "marker" :package "box") "'boxed'"))
      (let ((thread (find "box" (repl-list-threads conn) :key #'thread-info-name :test #'equal)))
        (ok thread)
        (ok (equal (value-of conn "marker" :context (thread-info-id thread)) "'boxed'"))))
    (testing "contexts keep definitions apart"
      (ok (equal (value-of conn "var onlyInBox = 7; onlyInBox" :context "box") "7"))
      (ok (equal (value-of conn "typeof onlyInBox") "'undefined'"))
      (ok (equal (value-of conn "typeof process" :context "box") "'undefined'"))
      (ok (equal (value-of conn "typeof process") "'object'")))
    (testing "objects of another context print and can be inspected"
      (let ((r (repl-eval conn "({ from: marker, list: [1, 2] })" :context "box")))
        (ok (equal (eval-result-values r) '("{ from: 'boxed', list: [ 1, 2 ] }")))
        (ok (search "Object" (inspector-view-title (repl-inspect-result conn r)))))
      (ok (search "onlyInBox: number" (repl-describe conn "onlyInBox" :context "box")))
      (let ((state (repl-eval conn "throw new Error('in the box')" :context "box")))
        (ok (typep state 'debugger-state))
        (ok (search "in the box" (debugger-state-condition state)))
        (ok (search "in the box" (eval-result-reason (repl-invoke-restart conn 1))))))
    (testing "look-up in a context"
      (ok (member "onlyInBox" (repl-completions conn "onlyIn" :context "box") :test #'equal))
      (ok (null (repl-completions conn "onlyIn"))))
    (testing "the default context of a connection"
      (setf (cdp-connection-default-context conn) "box")
      (ok (equal (value-of conn "marker") "'boxed'"))
      (ok (equal (connection-info-context (repl-connection-info conn)) "box"))
      (setf (cdp-connection-default-context conn) nil))
    (testing "an unknown context"
      (ok (signals (repl-eval conn "1" :context "no-such-context") 'repl-remote-error)))))

(deftest load-units
  (with-node (conn)
    (with-fixture (directory temporary-directory)
      (let ((esm (merge-pathnames "my-unit.mjs" directory))
            (cjs (merge-pathnames "old_unit.cjs" directory)))
        (testing "a built-in module by name"
          (let ((r (repl-load-system conn "node:os")))
            (ok (typep r 'eval-result))
            (ok (not (eval-result-aborted-p r)))
            (ok (equal (value-of conn "typeof os.platform()") "'string'"))))
        (testing "an ES module file, bound to a global named after it"
          (write-file esm "export const version = 1; export function hello() { return 'hello 1'; }")
          (ok (search "version: 1" (first (eval-result-values (repl-load-system conn (uiop:native-namestring esm))))))
          (ok (equal (value-of conn "myUnit.hello()") "'hello 1'")))
        (testing "loading again picks up the changed file"
          (write-file esm "export const version = 2; export function hello() { return 'hello 2'; }")
          (repl-load-system conn (uiop:native-namestring esm))
          (ok (equal (value-of conn "myUnit.hello()") "'hello 2'")))
        (testing "a CommonJS file, and its reload"
          (write-file cjs "exports.answer = () => 1;")
          (repl-load-system conn (uiop:native-namestring cjs))
          (ok (equal (value-of conn "old_unit.answer()") "1"))
          (write-file cjs "exports.answer = () => 2;")
          (repl-load-system conn (uiop:native-namestring cjs))
          (ok (equal (value-of conn "old_unit.answer()") "2")))
        (testing "a unit that is not there"
          (let ((r (repl-load-system conn "no-such-package-for-repl-backend-cdp")))
            (abort-stops conn)
            (ok (or (typep r 'debugger-state)
                    (and (typep r 'eval-result) (eval-result-aborted-p r))))))))))

(deftest compile-strings
  (with-node (conn)
    (testing "the file name shows in stack traces and in find-definitions"
      (let ((c (repl-compile-string conn (format nil "// a comment~%function fromFile() { throw new Error('traced'); }")
                                    :filename "/virtual/from-file.js")))
        (ok (compile-result-success-p c))
        (ok (null (compile-result-notes c))))
      (ok (search "/virtual/from-file.js:2" (value-of conn "try { fromFile() } catch (e) { e.stack }")))
      (let ((found (repl-find-definitions conn "fromFile")))
        (ok (= (length found) 1))
        (ok (equal (xref-entry-name (first found)) "fromFile"))
        (ok (equal (source-location-file (xref-entry-location (first found))) "/virtual/from-file.js"))
        (ok (= (source-location-line (xref-entry-location (first found))) 2))
        (ok (search "function fromFile" (source-location-snippet (xref-entry-location (first found)))))))
    (testing "a syntax error is a located note"
      (let* ((code (format nil "function fine() {}~%function bad() { return 1 +; }"))
             (c (repl-compile-string conn code :filename "/virtual/bad.js"))
             (note (first (compile-result-notes c))))
        (ok (not (compile-result-success-p c)))
        (ok (= (length (compile-result-notes c)) 1))
        (ok (eq (compiler-note-severity note) :error))
        (ok (search "SyntaxError" (compiler-note-message note)))
        (let ((location (compiler-note-location note)))
          (ok (equal (source-location-file location) "/virtual/bad.js"))
          (ok (= (source-location-line location) 2))
          (ok (equal (source-location-snippet location) "function bad() { return 1 +; }"))
          (ok (char= (char code (source-location-position location)) #\;)))))
    (testing "a script that throws while it runs stops in the debugger"
      (let ((state (repl-compile-string conn "throw new TypeError('at load')" :filename "/virtual/throws.js")))
        (ok (typep state 'debugger-state))
        (ok (equal (debugger-state-condition-type state) "TypeError"))
        (let ((c (repl-invoke-restart conn 1)))
          (ok (typep c 'compile-result))
          (ok (not (compile-result-success-p c)))
          (ok (search "at load" (compiler-note-message (first (compile-result-notes c))))))))
    (testing "compile-file"
      (with-fixture (directory temporary-directory)
        (let ((good (write-file (merge-pathnames "good.js" directory) "function fromGoodFile() { return 'good'; }"))
              (bad (write-file (merge-pathnames "bad.js" directory) (format nil "let ok = 1;~%let = ;"))))
          (let ((c (repl-compile-file conn good)))
            (ok (compile-result-success-p c))
            (ok (not (compile-result-loaded-p c)))
            (ok (equal (value-of conn "typeof fromGoodFile") "'undefined'")))
          (let ((c (repl-compile-file conn good :load t)))
            (ok (compile-result-success-p c))
            (ok (compile-result-loaded-p c))
            (ok (equal (value-of conn "fromGoodFile()") "'good'"))
            (ok (equal (source-location-file (xref-entry-location (first (repl-find-definitions conn "fromGoodFile"))))
                       (uiop:native-namestring good))))
          (let ((c (repl-compile-file conn bad)))
            (ok (not (compile-result-success-p c)))
            (ok (= (source-location-line (compiler-note-location (first (compile-result-notes c)))) 2))))))))
