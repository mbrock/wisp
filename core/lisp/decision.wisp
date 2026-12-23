;; Only the outer presentation handler needs the original lexical scope.
(defmacro choose (question &rest options)
  `(send! :decision (list ,question (list ,@options) (env))))

;; A policy runs outside its own prompt. Both a decline and a fresh CHOOSE
;; inside the policy go to the next handler. RESUME reinstalls this one.
(defun %decision-handler (policy)
  (fn (request resume raise)
    (let* ((options (second request))
           (answer (call policy (head request) options)))
      (if (and answer (not (includes? options answer)))
        (call raise 'invalid-decision answer)
        (call resume (or answer (send! :decision request)))))))

(defmacro with-decision-handler (policy &rest body)
  `(call-with-effect-handler :decision (fn () ,@body) (%decision-handler ,policy)))
