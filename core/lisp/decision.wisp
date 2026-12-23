;; A decision carries the policy's arguments, lexical scope, public menu
;; and call site. Only the suspended caller needs the private alternatives.
(defun decision-menu (request) (head (tail (tail (tail request)))))
(defun decision-form (request) (head (tail (tail (tail (tail request))))))

(defun option (key label value)
  (assert (and (integer? key) (not (< key 0)) (string? label)))
  (vector key label value))

(defun %offered (question options scope form)
  (assert options)
  (let ((keys nil))
    (for-each options (fn (item)
      (let ((key (vector-get item 0)))
        (when (includes? keys key) (error 'duplicate-option key))
        (set! keys (cons key keys)))))
    (let* ((menu (map (fn (item) (vector (vector-get item 0) (vector-get item 1))) options))
           (key (send! :decision (list question (reverse keys) scope menu form)))
           (hit (find options (fn (item) (eq? (vector-get item 0) key)))))
      (if hit (vector-get (head hit) 2) (error 'invalid-decision key)))))

(defmacro offer (question &rest options)
  `(%offered ,question (list ,@options) (env) '(offer ,question ,@options)))

;; Each restart closes over the operation that offered it. Only the selected
;; body runs, back inside that operation, even if it offers another restart.
(defmacro restart-choice (question &rest clauses)
  (let ((options (map (fn (clause)
                        `(option ,(head clause) ,(second clause) (fn () ,@(tail (tail clause)))))
                      clauses)))
    `(call (%offered ,question (list ,@options) (env) '(restart-choice ,question ,@clauses)))))

;; CHOOSE keeps its value-based policy API. Prefer the exact option, then
;; resolve an equal answer (e.g. a string from a different heap) locally.
(defun %choose-value (question values scope form)
  (let* ((answer (send! :decision (list question values scope nil form)))
         (hit (or (find values (fn (v) (eq? v answer))) (includes? values answer))))
    (if hit (head hit) (error 'invalid-decision answer))))

(defmacro choose (question &rest options)
  `(%choose-value ,question (list ,@options) (env) '(choose ,question ,@options)))

;; A plain CHOOSE has no author-assigned keys. Number it once per wait.
(defun decision-presentations (request)
  (or (decision-menu request)
      (let ((key 0))
        (map (fn (value)
               (set! key (+ key 1))
               (vector key (if (string? value) value (print-to-string value))))
             (second request)))))

(defun decision-pick (request key)
  (if (decision-menu request) key
    (vector-get (vector-from-list (second request)) (- key 1))))

(defun decision-labels (request)
  (map (fn (p) (vector-get p 1)) (decision-presentations request)))

(defun decision-at (request index)
  (vector-get (vector-from-list (second request)) index))

;; A cassette receives just the text and returns a one-based button number.
(defun %buttons (request resume raise)
  (let ((button (send! :choose (vector-from-list (cons (head request) (decision-labels request))))))
    (call resume (decision-at request (- button 1)))))

(defmacro with-buttons (&rest body)
  `(call-with-effect-handler :decision (fn () ,@body) #'%buttons))

;; A policy runs outside its own prompt. Both a decline and a fresh CHOOSE
;; inside the policy go to the next handler. RESUME reinstalls this one.
(defun %decision-handler (policy)
  (fn (request resume raise)
    (let ((answer (call policy (head request) (second request))))
      (call resume (or answer (send! :decision request))))))

(defmacro with-decision-handler (policy &rest body)
  `(call-with-effect-handler :decision (fn () ,@body) (%decision-handler ,policy)))
