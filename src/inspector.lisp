(in-package #:repl-backend-cdp)

;;; Inspector: a history of views over Runtime.getProperties.

(defstruct (inspected (:constructor make-inspected (remote view targets)))
  remote                                ; RemoteObject
  view                                  ; INSPECTOR-VIEW
  targets)                              ; vector: part index → RemoteObject

(defun remote-title (remote)
  (let ((class (or (jget remote "className") (jget remote "subtype") (jget remote "type") "value"))
        (text (remote-brief remote)))
    (if (or (equal class text) (alexandria:starts-with-subseq class text))
        text
        (format nil "~A ~A" class text))))

(defun build-view (conn remote id)
  "→ INSPECTED for REMOTE: own properties, then internal ones, as :VALUE parts."
  (let ((targets (make-array 0 :adjustable t :fill-pointer 0))
        (parts '()))
    (flet ((add (label value)
             (push (make-instance 'inspector-part :kind :text :text (format nil "~A: " label)) parts)
             (push (make-instance 'inspector-part :kind :value :text (remote-brief value)
                                                  :index (vector-push-extend value targets))
                   parts)
             (push (make-instance 'inspector-part :kind :text :text (string #\Newline)) parts)))
      (when (jget remote "objectId")
        (let ((reply (cdp-call conn "Runtime.getProperties"
                               (obj "objectId" (jget remote "objectId")
                                    "ownProperties" t "generatePreview" t))))
          (dolist (property (jlist (jget reply "result")))
            (cond ((jget property "value") (add (jget property "name") (jget property "value")))
                  ((jget property "get") (add (format nil "get ~A" (jget property "name"))
                                              (jget property "get")))))
          (dolist (property (jlist (jget reply "internalProperties")))
            (when (jget property "value")
              (add (jget property "name") (jget property "value")))))))
    (make-inspected remote
                    (make-instance 'inspector-view :title (remote-title remote) :id id
                                                   :parts (nreverse parts))
                    targets)))

(defun push-inspected (conn remote)
  "Inspect REMOTE as the next history entry. → INSPECTOR-VIEW."
  (let* ((stack (connection-inspector-stack conn))
         (index (1+ (connection-inspector-index conn)))
         (entry (build-view conn remote index)))
    (setf (fill-pointer stack) index)
    (vector-push-extend entry stack)
    (setf (connection-inspector-index conn) index)
    (inspected-view entry)))

(defun current-inspected (conn)
  (let ((index (connection-inspector-index conn))
        (stack (connection-inspector-stack conn)))
    (if (< -1 index (length stack))
        (aref stack index)
        (error 'repl-remote-error :reason "nothing is being inspected"))))

(defun kept-value (conn token)
  "RemoteObject of the value an evaluation left under TOKEN (\"…@ID\" when it
ran in context ID: that context's helper keeps it)."
  (let ((at (position #\@ token)))
    (helper-call conn "value" (list (value-argument token)) :remote t
                                                            :context (and at (parse-integer token :start (1+ at))))))

(defmethod repl-inspect ((conn cdp-connection) string &key package context)
  (let ((result (repl-eval conn string :context (or package context))))
    (cond ((typep result 'debugger-state) result)
          ((eval-result-aborted-p result)
           (error 'repl-remote-error :reason (eval-result-reason result)))
          (t (push-inspected conn (kept-value conn (eval-result-id result)))))))

(defmethod repl-inspect-result ((conn cdp-connection) (result eval-result) &optional (index 0))
  (declare (ignore index))
  (unless (eval-result-id result)
    (error 'repl-remote-error :reason "the result has no value to inspect"))
  (push-inspected conn (kept-value conn (eval-result-id result))))

(defmethod repl-inspect-part ((conn cdp-connection) index)
  (let ((targets (inspected-targets (current-inspected conn))))
    (unless (and (integerp index) (< -1 index (length targets)))
      (error 'repl-remote-error :reason (format nil "no part ~A" index)))
    (push-inspected conn (aref targets index))))

(defmethod repl-inspector-pop ((conn cdp-connection))
  (when (plusp (connection-inspector-index conn))
    (inspected-view (aref (connection-inspector-stack conn) (decf (connection-inspector-index conn))))))

(defmethod repl-inspector-next ((conn cdp-connection))
  (when (< (1+ (connection-inspector-index conn)) (length (connection-inspector-stack conn)))
    (inspected-view (aref (connection-inspector-stack conn) (incf (connection-inspector-index conn))))))

(defmethod repl-inspect-frame-var ((conn cdp-connection) frame var)
  "VAR is a local's id (its position in REPL-FRAME-LOCALS) or its name."
  (let* ((variables (frame-variables conn (stop-frame conn frame)))
         (found (etypecase var
                  (integer (nth var variables))
                  (string (assoc var variables :test #'equal)))))
    (unless found
      (error 'repl-remote-error :reason (format nil "frame ~D has no variable ~A" frame var)))
    (push-inspected conn (cdr found))))

(defmethod repl-inspect-condition ((conn cdp-connection))
  (let ((exception (state-exception (session-require-debugger conn))))
    (unless exception
      (error 'repl-remote-error :reason "this stop is not an exception"))
    (push-inspected conn exception)))
