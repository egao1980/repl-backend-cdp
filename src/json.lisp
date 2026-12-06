(in-package #:repl-backend-cdp)

;;; JSON through json-protocol: objects are string-key hash tables, arrays
;;; vectors, false NIL, null :NULL.

(defun obj (&rest keys-and-values)
  "A JSON object. A value of :OMIT leaves its key out."
  (let ((table (make-hash-table :test 'equal)))
    (loop for (key value) on keys-and-values by #'cddr
          unless (eq value :omit)
            do (setf (gethash key table) value))
    table))

(defun jget (object &rest keys)
  "Walk KEYS (strings, or integers for arrays) into OBJECT. NIL when a step is
missing or null."
  (dolist (key keys object)
    (setf object
          (cond ((and (hash-table-p object) (stringp key)) (gethash key object))
                ((and (vectorp object) (not (stringp object)) (integerp key) (< -1 key (length object)))
                 (aref object key))
                (t nil)))
    (when (or (null object) (eq object :null))
      (return nil))))

(defun jlist (value)
  "A JSON array as a list."
  (if (and (vectorp value) (not (stringp value))) (coerce value 'list) '()))

(defun encode-json (value)
  (json-protocol:encode value))

(defun decode-json (text)
  "→ the decoded value. Malformed text is a REPL-PROTOCOL-ERROR."
  (handler-case (json-protocol:decode text)
    (json-protocol:json-error (e)
      (error 'repl-protocol-error :message (format nil "malformed JSON from the runtime: ~A" e)))))

(defun js-string (string)
  "STRING as a JavaScript string literal."
  (encode-json string))
