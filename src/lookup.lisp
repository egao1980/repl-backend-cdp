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

(defun object-properties (conn remote &key own)
  "Property descriptors of the object REMOTE, its prototype chain included
unless OWN. Runtime.getProperties reports an accessor as its get / set
functions and calls nothing."
  (jlist (jget (cdp-call conn "Runtime.getProperties"
                         (obj "objectId" (jget remote "objectId")
                              "ownProperties" (and own t)
                              "generatePreview" t))
               "result")))

(defun property-value (conn remote part path context)
  "RemoteObject of property PART of REMOTE; PATH is the name so far. A
primitive has only built-in properties: those are read with side effects
refused. An export of a module namespace object is read through the helper:
older V8 reports it as an accessor, and reading it runs no code."
  (cond ((equal (jget remote "subtype") "proxy")
         (would-run-code path))
        ((member (jget remote "type") '("undefined") :test #'equal)
         (error 'repl-remote-error
                :reason (format nil "cannot read ~A: the value before it is undefined" path)))
        ((equal (jget remote "subtype") "null")
         (error 'repl-remote-error
                :reason (format nil "cannot read ~A: the value before it is null" path)))
        ((jget remote "objectId")
         (let ((property (find part (object-properties conn remote)
                               :key (lambda (p) (and (not (jget p "symbol")) (jget p "name")))
                               :test #'equal))
               (context-id (resolve-context conn context)))
           (cond ((null property) (obj "type" "undefined"))
                 ((nth-value 1 (gethash "value" property)) (jget property "value"))
                 ((helper-call conn "isModule" (list (remote-argument remote)) :context context-id)
                  (helper-call conn "moduleExport" (list (remote-argument remote) (value-argument part))
                               :remote t :context context-id))
                 (t (would-run-code path)))))
        (t
         (let* ((reply (evaluate-quietly conn path context))
                (details (jget reply "exceptionDetails")))
           (when details
             (when (side-effect-refusal-p (exception-details-text details))
               (would-run-code path))
             (error 'repl-remote-error :reason (first-lines (exception-details-text details))))
           (jget reply "result")))))

;;; A function's parameters, from its source text (the RemoteObject's
;;; description). Nothing of the function is called.

(defun collapse-space (string)
  (with-output-to-string (out)
    (loop with space = nil
          for c across string
          do (if (member c '(#\Space #\Tab #\Newline #\Return))
                 (setf space t)
                 (progn (when space (write-char #\Space out) (setf space nil))
                   (write-char c out)))
          finally (when space (write-char #\Space out)))))

(defun native-source-p (source)
  (let ((at (search "[native code]" source :from-end t)))
    (and at (string= "}" (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq source (+ at 13)))))))

(defun balanced-end (source start)
  "Index after the bracket that closes the one at START, or NIL. Skips string literals."
  (loop with depth = 0 and quote = nil and i = start
        while (< i (length source))
        do (let ((c (char source i)))
             (cond (quote (cond ((char= c #\\) (incf i))
                                ((char= c quote) (setf quote nil))))
                   ((find c "\"'`") (setf quote c))
                   ((find c "([{") (incf depth))
                   ((find c ")]}")
                    (decf depth)
                    (when (zerop depth) (return (1+ i)))))
             (incf i))))

(defun constructor-paren (source)
  "Index of the ( of `constructor (` in a class SOURCE, or NIL."
  (loop for at = (search "constructor" source) then (search "constructor" source :start2 (1+ at))
        while at
        do (let ((paren (position-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return)))
                                         source :start (+ at 11))))
             (when (and paren (char= (char source paren) #\()
                        (or (zerop at)
                            (not (identifier-p (string (char source (1- at)))))))
               (return paren)))))

(defun function-parameters (source)
  "The parameter list written in a function's SOURCE, as \"(a, b = 2)\"; NIL
for native code or when it is not found."
  (let ((start (position #\( source))
        (arrow (search "=>" source)))
    (cond ((native-source-p source) nil)
          ((and (alexandria:starts-with-subseq "class" source)
                (or (= (length source) 5) (not (identifier-p (string (char source 5))))))
           (let ((paren (constructor-paren source)))
             (if paren
                 (let ((end (balanced-end source paren)))
                   (and end (collapse-space (subseq source paren end))))
                 "()")))
          ((and arrow (or (null start) (< arrow start)))
           (let ((head (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq source 0 arrow))))
             (format nil "(~A)" (string-trim '(#\Space)
                                             (if (alexandria:starts-with-subseq "async " head)
                                                 (subseq head 6)
                                                 head)))))
          (start
           (let ((end (balanced-end source start)))
             (and end (collapse-space (subseq source start end))))))))

(defun function-arity (conn remote)
  "The function's own `length`, when it is a plain number."
  (let* ((property (find "length" (object-properties conn remote :own t)
                         :key (lambda (p) (jget p "name")) :test #'equal))
         (value (and property (jget property "value" "value"))))
    (if (integerp value) value 0)))

(defun function-source (remote)
  (or (jget remote "description") ""))

(defun name-value (conn name context)
  "RemoteObject the name path NAME stands for. NAME is checked first
(CHECK-NAME-PATH). Its first identifier is read with side effects refused;
each further part is taken from the property descriptors of the value so far,
so a data property is read and an accessor or a proxy is refused, never
called. A name that does not resolve, or that only code could give, is a
REPL-REMOTE-ERROR."
  (check-name-path name)
  (let* ((parts (uiop:split-string name :separator "."))
         (reply (evaluate-quietly conn (first parts) context))
         (details (jget reply "exceptionDetails")))
    (when details
      (when (side-effect-refusal-p (exception-details-text details))
        (would-run-code (first parts)))
      (error 'repl-remote-error :reason (first-lines (exception-details-text details))))
    (loop with remote = (jget reply "result")
          with seen = (list (first parts))
          for part in (rest parts)
          do (setf seen (append seen (list part))
                   remote (property-value conn remote part (format nil "~{~A~^.~}" seen) context))
          finally (return remote))))

(defmethod repl-describe ((conn cdp-connection) name &key package context)
  "Type, class, value or parameters and source head, own property names.
NAME is a name path; see NAME-VALUE. The text is made here from what the
protocol reports (source text, preview, property descriptors): no getter and
nothing of the value runs."
  (let* ((remote (name-value conn name (or package context)))
         (type (jget remote "type")))
    (when (equal (jget remote "subtype") "proxy")
      (would-run-code name))
    (flet ((own-names ()
             (loop for property in (object-properties conn remote :own t)
                   unless (jget property "symbol")
                     collect (jget property "name"))))
      (cond ((equal type "function")
             (let* ((source (function-source remote))
                    (lines (uiop:split-string source :separator '(#\Newline)))
                    (own (own-names)))
               (format nil "~A: function, class ~A~%Parameters: ~A, arity ~D~%Source:~%~{~A~^~%~}~@[~%Own properties: ~{~A~^, ~}~]"
                       name (or (jget remote "className") "Function")
                       (or (function-parameters source) "(native code)")
                       (function-arity conn remote)
                       (subseq lines 0 (min 12 (length lines)))
                       (subseq own 0 (min 60 (length own))))))
            ((jget remote "objectId")
             (let ((own (own-names)))
               (format nil "~A: ~A, class ~A~%Value: ~A~@[~%Own properties: ~{~A~^, ~}~]~:[~;, ...~]"
                       name type (or (jget remote "className") "Object") (remote-brief remote)
                       (subseq own 0 (min 60 (length own))) (> (length own) 60))))
            (t (format nil "~A: ~A~%Value: ~A" name
                       (if (equal (jget remote "subtype") "null") "null" type)
                       (remote-brief remote)))))))

(defmethod repl-arglist ((conn cdp-connection) name &key package context)
  "Parameter list as written in the function's source, and its arity."
  (let ((remote (name-value conn name (or package context))))
    (when (equal (jget remote "subtype") "proxy")
      (would-run-code name))
    (unless (equal (jget remote "type") "function")
      (error 'repl-remote-error :reason (format nil "~A is not a function" name)))
    (let ((parameters (function-parameters (function-source remote)))
          (arity (function-arity conn remote)))
      (format nil "~A arity ~D~:[ (native code)~;~]"
              (or parameters (format nil "(~{arg~D~^, ~})" (alexandria:iota arity)))
              arity parameters))))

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
  "Property names of the value REMOTE of NAME, its prototype chain included.
An object's come from its property descriptors. A primitive's are those of its
built-in prototype: the helper lists them (names only, nothing is called)."
  (cond ((equal (jget remote "subtype") "proxy")
         (would-run-code name))
        ((jget remote "objectId")
         (remove-duplicates
          (loop for property in (object-properties conn remote)
                unless (jget property "symbol")
                  collect (jget property "name"))
          :test #'equal))
        (t (jlist (helper-call conn "names" (list (remote-argument remote))
                               :context (resolve-context conn context))))))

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
