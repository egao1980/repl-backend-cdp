(in-package #:repl-backend-cdp)

;;; Look-up, trace, contexts.

(defun evaluate-quietly (conn expression context &key (pure t))
  "Evaluate EXPRESSION without pausing or reporting. → its reply. With PURE
the runtime refuses side effects (getters that are not known to be safe). The
result has a preview: V8 writes it without calling accessors."
  (cdp-call conn "Runtime.evaluate"
            (obj "expression" expression "silent" t "objectGroup" *object-group*
                 "contextId" (or (resolve-context conn context) :omit)
                 "generatePreview" t
                 "throwOnSideEffect" (if pure t :omit))))

;;; 0.1.1: a look-up takes a name, and reading it runs no code that changes
;;; anything. Expressions belong to repl-eval.

(defun identifier-p (string)
  (and (plusp (length string))
       (not (digit-char-p (char string 0)))
       (every (lambda (c) (or (alphanumericp c) (char= c #\_) (char= c #\$))) string)))

(defun name-path-p (name)
  "True for identifiers joined by dots: a, a.b.c, $x._y."
  (and (stringp name)
       (every #'identifier-p (uiop:split-string name :separator "."))))

(defun check-name-path (name)
  "Signal REPL-REMOTE-ERROR unless NAME is a name path. Nothing is sent to the runtime."
  (unless (name-path-p name)
    (error 'repl-remote-error
           :reason (format nil "a look-up takes a name such as a.b.c; use repl-eval for an expression: ~A"
                           name))))

(defun side-effect-refusal-p (text)
  "TEXT is V8's refusal of an evaluation that would have a side effect."
  (and (search "side-effect" text) t))

(defun would-run-code (name)
  (error 'repl-remote-error
         :reason (format nil "getting ~A would run code (a getter or proxy); use repl-eval" name)))

(defun pure-helper-call (conn function name remote context &key pass-name)
  "Helper FUNCTION on the value REMOTE of NAME (after NAME itself with
PASS-NAME), with side effects refused. A proxy is refused unseen: any look at
it runs its traps."
  (when (equal (jget remote "subtype") "proxy")
    (would-run-code name))
  (handler-bind ((repl-remote-error
                   (lambda (e)
                     (when (side-effect-refusal-p (princ-to-string e))
                       (would-run-code name)))))
    (helper-call conn function
                 (append (and pass-name (list (value-argument name)))
                         (list (remote-argument remote)))
                 :context (resolve-context conn context) :pure t)))

(defun name-value (conn name context)
  "RemoteObject the name path NAME stands for. NAME is checked first
(CHECK-NAME-PATH) and then read with side effects refused, and never any other
way: a look-up does not run user code that changes something. A name that does
not resolve, or that only code could give, is a REPL-REMOTE-ERROR."
  (check-name-path name)
  (let* ((reply (evaluate-quietly conn name context))
         (details (jget reply "exceptionDetails")))
    (when details
      (when (side-effect-refusal-p (exception-details-text details))
        (would-run-code name))
      (error 'repl-remote-error :reason (first-lines (exception-details-text details))))
    (jget reply "result")))

(defmethod repl-describe ((conn cdp-connection) name &key package context)
  "Type, class, value or parameters and source head, own property names.
NAME is a name path; see NAME-VALUE. A function is described by the helper
with side effects refused. Any other value is described here from what the
protocol reports (preview, own property descriptors): no getter runs."
  (let* ((context (or package context))
         (remote (name-value conn name context))
         (type (jget remote "type")))
    (cond ((equal type "function")
           (pure-helper-call conn "describe" name remote context :pass-name t))
          ((equal (jget remote "subtype") "proxy")
           (would-run-code name))
          ((jget remote "objectId")
           (let ((own (loop for property in (jlist (jget (cdp-call conn "Runtime.getProperties"
                                                                   (obj "objectId" (jget remote "objectId")
                                                                        "ownProperties" t))
                                                         "result"))
                            unless (jget property "symbol")
                              collect (jget property "name"))))
             (format nil "~A: ~A, class ~A~%Value: ~A~@[~%Own properties: ~{~A~^, ~}~]~:[~;, ...~]"
                     name type (or (jget remote "className") "Object") (remote-brief remote)
                     (subseq own 0 (min 60 (length own))) (> (length own) 60))))
          (t (format nil "~A: ~A~%Value: ~A" name
                     (if (equal (jget remote "subtype") "null") "null" type)
                     (remote-brief remote))))))

(defmethod repl-arglist ((conn cdp-connection) name &key package context)
  "Parameter list as written in the function's source, and its arity."
  (let ((context (or package context)))
    (pure-helper-call conn "arglist" name (name-value conn name context) context :pass-name t)))

(defun global-names (conn context)
  "Names visible at top level: let/const/class declarations and the global
object's properties, its prototype chain included."
  (let ((context-id (resolve-context conn context)))
    (remove-duplicates
     (append (jlist (jget (cdp-call conn "Runtime.globalLexicalScopeNames"
                                    (obj "executionContextId" (or context-id :omit)))
                          "names"))
             (jlist (helper-call conn "globalNames" '() :context context-id)))
     :test #'equal)))

(defun property-names (conn name remote context)
  (jlist (pure-helper-call conn "names" name remote context)))

(defmethod repl-completions ((conn cdp-connection) prefix &key package context)
  "Names starting with PREFIX. A dotted PREFIX (\"process.ver\") completes
property names of the object before the last dot; that part is a name path."
  (let* ((context (or package context))
         (dot (position #\. prefix :from-end t))
         (base (and dot (subseq prefix 0 dot)))
         (partial (if dot (subseq prefix (1+ dot)) prefix))
         (names (if base
                    (property-names conn base (name-value conn base context) context)
                    (global-names conn context))))
    (sort (loop for name in names
                when (alexandria:starts-with-subseq partial name)
                  collect (if base (format nil "~A.~A" base name) name))
          #'string<)))

(defmethod repl-apropos ((conn cdp-connection) pattern &key package context external-only)
  "Top-level names containing PATTERN, whatever the case."
  (declare (ignore external-only))
  (sort (remove-if-not (lambda (name) (search pattern name :test #'char-equal))
                       (global-names conn (or package context)))
        #'string<))

(defmethod repl-find-definitions ((conn cdp-connection) name &key package context)
  "Where the function or class NAME stands for was defined (V8's
[[FunctionLocation]]). → list of XREF-ENTRY; empty for other values."
  (let* ((remote (name-value conn name (or package context)))
         (location (and (jget remote "objectId")
                        (loop for property in (jlist (jget (cdp-call conn "Runtime.getProperties"
                                                                     (obj "objectId" (jget remote "objectId")
                                                                          "ownProperties" t))
                                                           "internalProperties"))
                              when (equal (jget property "name") "[[FunctionLocation]]")
                                return (jget property "value" "value")))))
    (when location
      (list (make-instance 'xref-entry
                           :name name
                           :location (script-location conn (jget location "scriptId")
                                                      (or (jget location "lineNumber") 0)
                                                      (jget location "columnNumber")))))))

;;; Trace

(defun check-traceable-name (name)
  "NAME must be an assignable path: identifiers joined by dots."
  (unless (and (stringp name) (plusp (length name))
               (every (lambda (c) (or (alphanumericp c) (find c "_$."))) name)
               (not (digit-char-p (char name 0)))
               (not (search ".." name))
               (char/= (char name 0) #\.) (char/= (char name (1- (length name))) #\.))
    (error 'repl-remote-error
           :reason (format nil "cannot trace ~S: give a function name or a dotted path" name))))

(defun assign-through-helper (conn name function)
  "NAME = helper.FUNCTION(\"NAME\", NAME), evaluated at top level."
  (let ((reply (evaluate-quietly conn
                                 (format nil "~A = globalThis[Symbol.for('repl-backend-cdp')].~A(~A, ~A); undefined"
                                         name function (js-string name) name)
                                 nil :pure nil)))
    (when (jget reply "exceptionDetails")
      (error 'repl-remote-error
             :reason (first-lines (exception-details-text (jget reply "exceptionDetails")))))))

(defun traced-names (conn)
  (jlist (helper-call conn "tracedNames" '())))

(defmethod repl-trace ((conn cdp-connection) spec &key)
  "Wrap the function at SPEC (a name or dotted path in the main context) so
each call reports its arguments and its return value as :TRACE events. → the
traced names. The binding must be assignable (not a const)."
  (when (eq spec :all)
    (error 'repl-not-supported :operation :trace-all))
  (check-traceable-name spec)
  (assign-through-helper conn spec "wrap")
  (traced-names conn))

(defmethod repl-untrace ((conn cdp-connection) spec &key)
  (dolist (name (if (eq spec :all) (traced-names conn) (list spec)))
    (check-traceable-name name)
    (assign-through-helper conn name "unwrap"))
  (traced-names conn))

;;; Contexts as threads

(defmethod repl-list-threads ((conn cdp-connection))
  "Execution contexts: the main one, vm contexts, frames."
  (let ((contexts (with-state (conn) (reverse (connection-contexts conn))))
        (paused (and (repl-debugger-state conn) t)))
    (loop for context in contexts
          for index from 0
          collect (make-instance 'thread-info
                                 :index index :id (context-id context) :name (context-name context)
                                 :status (format nil "~:[context~;main context~]~:[~;, paused~]"
                                                 (context-default-p context) paused)))))
