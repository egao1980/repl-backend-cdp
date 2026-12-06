(in-package #:repl-backend-cdp/tests)

(defparameter *debugged-script*
  (format nil "function dbgInner(x) {~%  let y = x * 2;~%  throw new RangeError('inner ' + y);~%}~%function dbgOuter(label) {~%  const tag = { label };~%  return dbgInner(21);~%}")
  "dbgInner throws on line 3; dbgOuter calls it on line 7.")

(deftest exception-stop
  (with-node (conn)
    (ok (compile-result-success-p (repl-compile-string conn *debugged-script* :filename "/virtual/dbg.js")))
    (let ((state (repl-eval conn "dbgOuter('here')")))
      (testing "the stop"
        (ok (typep state 'cdp-debugger-state))
        (ok (equal (debugger-state-condition state) "RangeError: inner 42"))
        (ok (equal (debugger-state-condition-type state) "RangeError"))
        (ok (= (debugger-state-level state) 1))
        (ok (stringp (debugger-state-thread state)))
        (ok (equal (mapcar #'restart-info-name (debugger-state-restarts state)) '("ABORT" "CONTINUE")))
        (ok (eq (repl-debugger-state conn) state)))
      (testing "frames"
        (let ((frames (repl-backtrace conn)))
          (ok (= (length frames) 3))
          (ok (equal (frame-info-description (first frames)) "dbgInner (/virtual/dbg.js:3:3)"))
          (ok (search "dbgOuter (/virtual/dbg.js:7:" (frame-info-description (second frames))))
          (ok (search "(anonymous)" (frame-info-description (third frames))))
          (ok (equal (mapcar #'frame-info-index frames) '(0 1 2)))
          (ok (= (length (repl-backtrace conn :start 1 :end 2)) 1))))
      (testing "locals"
        (let ((locals (repl-frame-locals conn 0)))
          (ok (equal (mapcar #'frame-local-name locals) '("x" "y")))
          (ok (equal (mapcar #'frame-local-value locals) '("21" "42"))))
        (let ((locals (repl-frame-locals conn 1)))
          (ok (equal (frame-local-value (find "label" locals :key #'frame-local-name :test #'equal))
                     "\"here\""))
          (ok (search "label: \"here\""
                      (frame-local-value (find "tag" locals :key #'frame-local-name :test #'equal))))))
      (testing "source"
        (let ((location (repl-frame-source conn 0)))
          (ok (equal (source-location-file location) "/virtual/dbg.js"))
          (ok (= (source-location-line location) 3))
          (ok (equal (source-location-snippet location) "  throw new RangeError('inner ' + y);"))
          (ok (eql (char *debugged-script* (source-location-position location)) #\t)))
        (ok (= (frame-line conn 1) 7)))
      (testing "eval in frame"
        (ok (equal (repl-eval-in-frame conn 0 "x + y") "63"))
        (ok (equal (repl-eval-in-frame conn 1 "tag") "{ label: 'here' }"))
        (ok (equal (repl-eval-in-frame conn 0 "typeof dbgOuter") "'function'"))
        (testing "a throw there is returned as text and the stop stays"
          (ok (search "Uncaught ReferenceError: nope is not defined" (repl-eval-in-frame conn 0 "nope.x")))
          (ok (eq (repl-debugger-state conn) state))))
      (testing "inspect a local and the exception"
        (let ((view (repl-inspect-frame-var conn 1 "tag")))
          (ok (search "Object" (inspector-view-title view)))
          (ok (find "\"here\"" (inspector-view-parts view) :key #'inspector-part-text :test #'equal)))
        (ok (equal (inspector-view-title (repl-inspect-frame-var conn 0 1)) "number 42"))
        (ok (signals (repl-inspect-frame-var conn 0 "nope") 'repl-remote-error))
        (let ((view (repl-inspect-condition conn)))
          (ok (search "RangeError" (inspector-view-title view)))
          (ok (find "message: " (inspector-view-parts view) :key #'inspector-part-text :test #'equal))))
      (testing "no such frame, no such restart"
        (ok (signals (repl-frame-locals conn 17) 'repl-remote-error))
        (ok (signals (repl-invoke-restart conn 2) 'repl-invalid-restart))
        (ok (signals (repl-invoke-restart conn -1) 'repl-invalid-restart)))
      (testing "a frame cannot be restarted from an exception stop"
        (ok (notany #'frame-info-restartable-p (repl-backtrace conn)))
        (ok (signals (repl-restart-frame conn 0) 'repl-remote-error))
        (ok (eq (repl-debugger-state conn) state)))
      (testing "CONTINUE lets the exception through"
        (let ((r (repl-invoke-restart conn 1)))
          (ok (typep r 'eval-result))
          (ok (eval-result-aborted-p r))
          (ok (search "Uncaught RangeError: inner 42" (eval-result-reason r)))
          (ok (search "at dbgInner (/virtual/dbg.js:3" (eval-result-reason r)))
          (ok (null (repl-debugger-state conn))))))
    (testing "ABORT ends the evaluation with the message as the reason"
      (let ((state (repl-eval conn "console.log('before'); dbgOuter('again')")))
        (ok (typep state 'debugger-state))
        (let ((r (repl-invoke-restart conn 0)))
          (ok (eval-result-aborted-p r))
          (ok (equal (eval-result-reason r) "Aborted: RangeError: inner 42"))
          (ok (equal (eval-result-output r) (format nil "before~%"))))))
    (testing "not in the debugger"
      (ok (null (repl-debugger-state conn)))
      (ok (signals (repl-backtrace conn) 'repl-not-in-debugger))
      (ok (signals (repl-invoke-restart conn 0) 'repl-not-in-debugger))
      (ok (signals (repl-step conn 0) 'repl-not-in-debugger)))
    (testing "the session works afterwards"
      (ok (equal (value-of conn "1 + 2") "3")))
    (testing "a rejected promise stops too; a caught exception does not"
      (let ((state (repl-eval conn "await Promise.reject(new Error('rejected'))")))
        (ok (typep state 'debugger-state))
        (ok (search "rejected" (debugger-state-condition state)))
        (abort-stops conn))
      (ok (equal (value-of conn "try { dbgOuter('caught') } catch (e) { e.message }") "'inner 42'")))
    (testing "a thrown value that is not an Error"
      (let ((state (repl-eval conn "throw { code: 7 }")))
        (ok (typep state 'debugger-state))
        (let ((r (repl-invoke-restart conn 1)))
          (ok (search "Uncaught { code: 7 }" (eval-result-reason r))))))))

(deftest debugger-events
  (with-node (conn)
    (let ((seen '()))
      (setf (repl-event-listener conn) (lambda (kind data) (push (cons kind data) seen)))
      (let ((state (repl-eval conn "null.x")))
        (ok (typep state 'debugger-state))
        (ok (eq (cdr (assoc :debug seen)) state))
        (repl-invoke-restart conn 0)
        (ok (equal (cdr (assoc :debug-return seen)) (list (debugger-state-thread state) 1)))))))

(defparameter *stepped-script*
  (format nil "function stepLeaf(n) {~%  return n + 1;~%}~%function stepTop() {~%  debugger;~%  const a = stepLeaf(1);~%  const b = stepLeaf(a);~%  return a + b;~%}"))

(deftest stepping
  (with-node (conn)
    (repl-compile-string conn *stepped-script* :filename "/virtual/step.js")
    (let ((state (repl-eval conn "stepTop()")))
      (testing "a debugger statement stops"
        (ok (typep state 'cdp-debugger-state))
        (ok (equal (cdp-debugger-state-reason state) "other"))
        (ok (search "debugger statement" (debugger-state-condition state)))
        (ok (= (frame-line conn) 5))
        (ok (signals (repl-inspect-condition conn) 'repl-remote-error)))
      (testing ":next goes to the next line"
        (let ((next (repl-step conn 0 :mode :next)))
          (ok (typep next 'debugger-state))
          (ok (not (eq next state)))
          (ok (eq next (repl-debugger-state conn)))
          (ok (= (frame-line conn) 6))))
      (testing ":into enters the call"
        (ok (typep (repl-step conn 0 :mode :into) 'debugger-state))
        (ok (= (frame-line conn) 2))
        (ok (search "stepLeaf" (frame-info-description (first (repl-backtrace conn)))))
        (ok (equal (frame-local-value (first (repl-frame-locals conn 0))) "1")))
      (testing ":out returns to the caller, at its next statement"
        (ok (typep (repl-step conn 0 :mode :out) 'debugger-state))
        (ok (search "stepTop" (frame-info-description (first (repl-backtrace conn)))))
        (ok (= (frame-line conn) 7)))
      (testing ":next steps over a call"
        (ok (typep (repl-step conn 0 :mode :next) 'debugger-state))
        (ok (search "stepTop" (frame-info-description (first (repl-backtrace conn)))))
        (ok (= (frame-line conn) 8))
        (ok (equal (repl-eval-in-frame conn 0 "[a, b]") "[ 2, 3 ]")))
      (testing "stepping out of the evaluated code gives its result"
        (let ((r (loop repeat 10
                       for r = (repl-step conn 0 :mode :out)
                       unless (typep r 'debugger-state) return r)))
          (ok (typep r 'eval-result))
          (ok (equal (eval-result-values r) '("5")))
          (ok (null (repl-debugger-state conn))))))
    (testing "the next evaluation does not stop on a left-over step"
      (ok (equal (value-of conn "stepLeaf(1)") "2")))
    (testing "CONTINUE from a debugger statement finishes the evaluation"
      (ok (typep (repl-eval conn "stepTop()") 'debugger-state))
      (ok (equal (eval-result-values (repl-invoke-restart conn 1)) '("5"))))
    (testing "ABORT at a debugger statement terminates the evaluation"
      (let ((state (repl-eval conn "console.log('started'); stepTop(); console.log('not reached')")))
        (ok (typep state 'debugger-state))
        (ok (equal (restart-info-description (first (debugger-state-restarts state))) "Stop the evaluation."))
        (let ((r (repl-invoke-restart conn 0)))
          (ok (eval-result-aborted-p r))
          (ok (equal (eval-result-reason r) "Aborted: Paused: debugger statement or breakpoint"))
          (ok (equal (eval-result-output r) (format nil "started~%")))))
      (ok (equal (value-of conn "stepLeaf(2)") "3"))
      (testing "also after an await, in a continuation"
        (ok (typep (repl-eval conn "await new Promise(r => setTimeout(r, 50)); stepTop(); 'not reached'") 'debugger-state))
        (ok (eval-result-aborted-p (repl-invoke-restart conn 0)))
        (ok (equal (value-of conn "stepLeaf(2)") "3"))))))

(deftest restart-frames
  (with-node (conn)
    (repl-compile-string conn (format nil "globalThis.rfCount = 0;~%function rf(n) {~%  rfCount++;~%  debugger;~%  return rfCount * n;~%}~%function rfTop() { return rf(10) + 1; }")
                         :filename "/virtual/rf.js")
    (let ((state (repl-eval conn "rfTop()")))
      (ok (typep state 'debugger-state))
      (ok (= (frame-line conn) 4))
      (ok (frame-info-restartable-p (first (debugger-state-frames state))))
      (ok (frame-info-restartable-p (second (debugger-state-frames state))))
      (ok (not (frame-info-restartable-p (third (debugger-state-frames state)))))
      (testing "the top-level frame of the evaluation cannot be restarted"
        (ok (signals (repl-restart-frame conn 2) 'repl-remote-error)))
      (testing "restart the function: it stops at its start and runs again"
        (let ((again (repl-restart-frame conn 0)))
          (ok (typep again 'debugger-state))
          (ok (search "rf (" (frame-info-description (first (repl-backtrace conn)))))
          (ok (<= (frame-line conn) 3))
          (ok (equal (repl-eval-in-frame conn 0 "rfCount") "1"))))
      (testing "CONTINUE reaches the debugger statement a second time"
        (ok (typep (repl-invoke-restart conn 1) 'debugger-state))
        (ok (= (frame-line conn) 4))
        (ok (equal (repl-eval-in-frame conn 0 "rfCount") "2")))
      (testing "restart the caller's frame"
        (ok (typep (repl-restart-frame conn 1) 'debugger-state))
        (ok (search "rfTop" (frame-info-description (first (repl-backtrace conn)))))
        (ok (typep (repl-invoke-restart conn 1) 'debugger-state))
        (ok (equal (repl-eval-in-frame conn 0 "rfCount") "3")))
      (testing "and the evaluation finishes"
        (ok (equal (eval-result-values (repl-invoke-restart conn 1)) '("31")))))))

(deftest live-edit
  (with-node (conn)
    (ok (repl-capability-p conn :patch-live-frame))
    (ok (compile-result-success-p
         (repl-compile-string conn (format nil "function liveCalc(x) {~%  debugger;~%  return x + 1;~%}~%function liveTop() { return liveCalc(10); }")
                              :filename "/virtual/live.js")))
    (let ((state (repl-eval conn "liveTop()")))
      (ok (typep state 'debugger-state))
      (ok (= (frame-line conn) 2))
      (testing "new source that does not parse changes nothing"
        (let ((c (repl-compile-string conn "function liveCalc(x) { return x * ; }" :filename "/virtual/live.js")))
          (ok (not (compile-result-success-p c)))
          (ok (search "SyntaxError" (compiler-note-message (first (compile-result-notes c)))))
          (ok (= (source-location-line (compiler-note-location (first (compile-result-notes c)))) 1)))
        (ok (eq (repl-debugger-state conn) state)))
      (testing "set new source of the paused function"
        (let ((c (repl-compile-string conn (format nil "function liveCalc(x) {~%  return x * 100;~%}~%function liveTop() { return liveCalc(10); }")
                                      :filename "/virtual/live.js")))
          (ok (compile-result-success-p c)))
        (let ((now (repl-debugger-state conn)))
          (ok (typep now 'debugger-state) "still paused: V8 restarted the edited function")
          (ok (not (eq now state)))
          (ok (search "liveCalc" (frame-info-description (first (repl-backtrace conn)))))
          (ok (search "x * 100" (source-location-snippet (repl-frame-source conn 0))))))
      (testing "restart the frame: it runs the new code"
        (ok (typep (repl-restart-frame conn 0) 'debugger-state))
        (ok (search "liveCalc" (frame-info-description (first (repl-backtrace conn)))))
        (let ((r (repl-invoke-restart conn 1)))
          (ok (typep r 'eval-result))
          (ok (equal (eval-result-values r) '("1000"))))))
    (testing "later calls use the new code"
      (ok (equal (value-of conn "liveTop()") "1000")))
    (testing "without a stop the file is run again as a whole"
      (ok (compile-result-success-p
           (repl-compile-string conn "function liveCalc(x) { return x - 1; }" :filename "/virtual/live.js")))
      (ok (equal (value-of conn "liveCalc(10)") "9")))))

(deftest stop-outside-an-evaluation
  (with-node (conn)
    (ok (equal (value-of conn "setTimeout(function fromTimer() { debugger; globalThis.timerRan = true; }, 100); 0") "0"))
    (ok (wait-until (lambda () (repl-debugger-state conn))))
    (let ((state (repl-debugger-state conn)))
      (ok (typep state 'debugger-state))
      (ok (null (debugger-state-request-id state)))
      (ok (search "fromTimer" (frame-info-description (first (repl-backtrace conn)))))
      (testing "an evaluation while paused runs at once"
        (ok (equal (value-of conn "typeof timerRan") "'undefined'")))
      (let ((r (repl-invoke-restart conn 1)))
        (ok (typep r 'eval-result))
        (ok (not (eval-result-aborted-p r)))))
    (ok (null (repl-debugger-state conn)))
    (ok (equal (value-of conn "timerRan") "true"))))

(deftest abort-in-a-node-callback
  ;; Runtime.terminateExecution inside a timer callback crashes Node 26
  ;; ("async hook stack has become corrupted"): ABORT only resumes there.
  (with-node (conn)
    (ok (equal (value-of conn "setTimeout(function fromTimer() { debugger; globalThis.timerWentOn = true; }, 100); 0") "0"))
    (ok (wait-until (lambda () (repl-debugger-state conn))))
    (let ((state (repl-debugger-state conn)))
      (ok (equal (restart-info-description (first (debugger-state-restarts state)))
                 "Resume: code in a Node callback cannot be stopped."))
      (let ((r (repl-invoke-restart conn 0)))
        (ok (typep r 'eval-result))
        (ok (eval-result-aborted-p r))))
    (ok (null (repl-debugger-state conn)))
    (ok (equal (value-of conn "timerWentOn") "true"))
    (ok (repl-connected-p conn))))

(deftest uncaught-error-in-a-timer
  (with-node (conn)
    (repl-output conn :clear t)
    (ok (equal (value-of conn "setTimeout(function timerThrows() { throw new Error('from the timer'); }, 100); 0") "0"))
    (ok (wait-until (lambda () (repl-debugger-state conn))))
    (let ((state (repl-debugger-state conn)))
      (ok (search "from the timer" (debugger-state-condition state)))
      (ok (search "timerThrows" (frame-info-description (first (repl-backtrace conn)))))
      (ok (typep (repl-invoke-restart conn 1) 'eval-result)))
    (testing "the spawned Node reports it and lives on, as the Node REPL does"
      (ok (wait-until (lambda () (search "Uncaught Error: from the timer" (repl-output conn)))))
      (ok (equal (value-of conn "1 + 2") "3")))
    (testing "ABORT at a rejected promise ends the evaluation with the rejection"
      (let ((state (repl-eval conn "await Promise.reject(new Error('left alone'))")))
        (ok (typep state 'debugger-state))
        (ok (equal (restart-info-description (first (debugger-state-restarts state)))
                   "End the evaluation with this exception."))
        (let ((r (repl-invoke-restart conn 0)))
          (ok (eval-result-aborted-p r))
          (ok (equal (eval-result-reason r) "Aborted: Error: left alone"))))
      (ok (equal (value-of conn "1 + 2") "3")))))
