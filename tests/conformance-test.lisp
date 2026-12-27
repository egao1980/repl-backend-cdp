(in-package #:repl-backend-cdp/tests)

(defparameter *javascript-phrases*
  (list :value '("1+2" "3")
        :output '("console.log('hi'); 42" "hi")
        :state '("globalThis.conformanceS = 41" "conformanceS + 1" "42")
        :error '("function conformanceBoom(n) { throw new Error('boom ' + n) }; conformanceBoom(1)" "boom 1")
        :long "for (;;) {}"
        ;; the test creates this vm context first
        :context '("conformance-sandbox" "marker" "in-sandbox")
        :load-unit (lambda (conn directory)
                     (declare (ignore conn))
                     (let ((file (merge-pathnames "conformance-unit.mjs" directory)))
                       (write-file file "export function conformanceUnitF() { return 'unit-loaded'; }")
                       (list (uiop:native-namestring file)
                             "conformanceUnit.conformanceUnitF()" "unit-loaded"
                             "conformanceUnit.conformanceUnitF")))
        :redefine '("function conformanceR(a, b) { return 'one'; }"
                    "function conformanceR(a, b) { return 'two'; }"
                    "conformanceR(1, 2)" "one" "two")
        :bad-code '("function conformanceB( { return 1 +; }" 1)
        :frame-eval '("40 + 2" "42")
        :step "function conformanceStep(x) { debugger; let y = x + 1; return y * 2; }; conformanceStep(1)"
        :inspect '("[1, 2, 3]" "Array")
        :describe '("JSON.stringify" "function")
        :arglist '("setTimeout" "callback")
        :completions '("process.ver" "process.version")
        :apropos '("timeout" "setTimeout")
        :trace '("conformanceR" "conformanceR(1, 2)" "conformanceR(1, 2)")
        :concurrent
        (lambda (i)
          (list (format nil "console.log('c~D-out'); ~D * 7" i i)
                (format nil "~D" (* i 7))
                (format nil "c~D-out" i)))
        :trace-values
        '("conformanceR" "conformanceR(1, 2)" "conformanceR(1, 2)" "two")
        :compile-file
        (lambda (conn directory)
          (declare (ignore conn))
          (let ((file (merge-pathnames "conformance-file.js" directory)))
            (write-file file "function conformanceFileF() { return 'from-file'; }")
            (list file "conformanceFileF()" "from-file")))
        :reload-unit
        (lambda (conn directory version)
          (declare (ignore conn))
          (let ((file (merge-pathnames "conformance-reload.mjs" directory)))
            (write-file file (format nil "export function f() { return 'version-~D'; }" version))
            (list (uiop:native-namestring file) "conformanceReload.f()" (format nil "version-~D" version))))
        :inspect-result
        '("[1, 2, 3]" "Array")
        :eval-while-stopped
        '("6 * 7" "42")
        :continue
        '("debugger; 'went-on'" "CONTINUE" "went-on")
        :output-before-stop
        '("console.log('half'); throw new Error('no')" "half"))
  "Phrases for Node.js.")

(deftest node-conformance
  (with-node (conn)
    (repl-eval conn "globalThis.conformanceSandbox = require('vm').createContext({ marker: 'in-sandbox' }, { name: 'conformance-sandbox' }); 0")
    (testing "the capabilities of a spawned Node"
      (ok (null (set-exclusive-or
                 '(:eval :output :interrupt :eval-context :namespaces
                   :load-unit :reload-unit
                   :compile-string :compile-file :compiler-notes :redefine-function :patch-live-frame
                   :break-on-error :backtrace :frame-locals :frame-source :eval-in-frame :step
                   :restart-frame
                   :inspect :inspect-frame-var :inspect-condition
                   :describe :arglist :completions :apropos :find-definitions
                   :trace-function :trace-values :threads)
                 (repl-capabilities conn)))))
    (repl-protocol/conformance:run-capability-conformance conn *javascript-phrases*)))
