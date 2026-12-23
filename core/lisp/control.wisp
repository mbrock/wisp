;;; Local functions are values, just as in LET. All names are in scope
;;; before any closure is created, including mutually recursive ones.
(defmacro letrec (bindings &rest body)
  `(let ,(map (fn (b) (list (head b) nil)) bindings)
     ,@(map (fn (b)
              (assert (eq? (length b) 2))
              `(set! ,(head b) ,(second b))) bindings)
     ,@body))

;; A normal return ends the loop. NEXT abandons only this iteration,
;; including return-only DO frames a debugger would otherwise retain.
;; A wait on any other tag preserves the unfinished iteration as usual.
(defun %iterate (step tag args)
  (call-with-prompt tag (fn () (apply step args))
    (fn (next k) (%iterate step tag next))))

(defmacro iterate (again bindings &rest body)
  (let ((tag (gensym)))
    (for-each bindings (fn (b)
      (assert (and (eq? (length b) 2) (not (eq? (head b) again))))))
    `(let ((,tag (cons nil nil)))
       (%iterate (let ((,again (fn (&rest values) (send! ,tag values))))
                   (fn ,(map #'head bindings) ,@body))
                 ,tag (list ,@(map #'second bindings))))))

(defmacro dolist (binding &rest body)
  (destructuring-bind (name xs) binding
    `(for-each ,xs (fn (,name) ,@body))))

(defun %dotimes (i end f)
  (when (< i end)
    (call f i)
    (%dotimes (+ i 1) end f)))

(defmacro dotimes (binding &rest body)
  (destructuring-bind (name count) binding
    `(%dotimes 0 ,count (fn (,name) ,@body))))

;; A hit is (value), including (nil). A miss is nil. FIND, READ's stream
;; protocol and TAKE! all use this representation.
(defmacro when-present (binding &rest body)
  (destructuring-bind (name expr) binding
    (let ((result (gensym)))
      `(let ((,result ,expr))
         (when ,result (let ((,name (head ,result))) ,@body))))))

;; Outermost first. The handler runs outside its own prompt. Resuming
;; reinstalls that prompt and the remaining inner handlers.
(defmacro with-handlers (clauses &rest body)
  (if clauses
      (destructuring-bind (tag handler) (head clauses)
        `(call-with-effect-handler ,tag
           (fn () (with-handlers ,(tail clauses) ,@body)) ,handler))
    (prognify body)))

(defun emit! (value) (send! :collect value))

(defun %collect (thunk)
  (let ((out nil))
    (call-with-effect-handler :collect thunk
      (fn (value resume raise) (push! value out) (call resume nil)))
    (reverse out)))

(defmacro collecting (&rest body)
  `(%collect (fn () ,@body)))

;; ENV is an inner-first list of alternating name/value vectors.
(defun for-each-binding (scope f)
  (let ((seen nil))
    (dolist (frame scope)
      (dotimes (slot (/ (vector-length frame) 2))
        (let* ((i (* 2 slot)) (name (vector-get frame i)))
          (unless (includes? seen name)
            (push! name seen)
            (call f name (vector-get frame (+ i 1)))))))))
