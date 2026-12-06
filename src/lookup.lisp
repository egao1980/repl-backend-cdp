(in-package #:repl-backend-cdp)

;;; Look-up, trace, contexts.

(defun evaluate-quietly (conn expression context &key (pure t))
  "Evaluate EXPRESSION without pausing or reporting. → its reply. With PURE
the runtime refuses side effects (getters that are not known to be safe)."
  (cdp-call conn "Runtime.evaluate"
            (obj "expression" expression "silent" t "objectGroup" *object-group*
                 "contextId" (or (resolve-context conn context) :omit)
                 "throwOnSideEffect" (if pure t :omit))))

(defun name-value (conn name context)
  "RemoteObject NAME (an expression such as a dotted path) stands for. A name
that does not resolve is a REPL-REMOTE-ERROR."
  (let* ((reply (evaluate-quietly conn name context))
         (reply (if (and (jget reply "exceptionDetails")
                         (search "side-effect" (exception-details-text (jget reply "exceptionDetails"))))
                    (evaluate-quietly conn name context :pure nil)
                    reply)))
    (when (jget reply "exceptionDetails")
      (error 'repl-remote-error
             :reason (first-lines (exception-details-text (jget reply "exceptionDetails")))))
    (jget reply "result")))

(defmethod repl-describe ((conn cdp-connection) name &key package context)
  "Type, class, value or parameters and source head, own property names."
  (let ((context (or package context)))
    (helper-call conn "describe"
                 (list (value-argument name) (remote-argument (name-value conn name context)))
                 :context (resolve-context conn context))))

(defmethod repl-arglist ((conn cdp-connection) name &key package context)
  "Parameter list as written in the function's source, and its arity."
  (let ((context (or package context)))
    (helper-call conn "arglist"
                 (list (value-argument name) (remote-argument (name-value conn name context)))
                 :context (resolve-context conn context))))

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

(defun property-names (conn remote context)
  (jlist (helper-call conn "names" (list (remote-argument remote))
                      :context (resolve-context conn context))))

(defmethod repl-completions ((conn cdp-connection) prefix &key package context)
  "Names starting with PREFIX. A dotted PREFIX (\"process.ver\") completes
property names of the object before the last dot."
  (let* ((context (or package context))
         (dot (position #\. prefix :from-end t))
         (base (and dot (subseq prefix 0 dot)))
         (partial (if dot (subseq prefix (1+ dot)) prefix))
         (names (if base
                    (property-names conn (name-value conn base context) context)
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
