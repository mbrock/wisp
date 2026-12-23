;;; A layout names the slots of an ordinary vector. Constructors,
;;; readers and writers all disappear at macroexpansion time.
(defmacro deflayout (name &rest fields)
  (let ((pkg (symbol-package name)) (prefix (symbol-name name)) (i 0))
    `(do
       (defmacro ,(intern (string-append "MAKE-" prefix) pkg) ,fields
         (list 'vector ,@fields))
       ,@(map (fn (field)
                (let* ((label (string-append prefix "-" (symbol-name field)))
                       (reader (intern label pkg))
                       (writer (intern (string-append "SET-" label "!") pkg)))
                  (returning
                    `(do (defmacro ,reader (obj) (list 'vector-get obj ,i))
                         (defmacro ,writer (obj value) (list 'vector-set! obj ,i value)))
                    (set! i (+ i 1))))) fields)
       nil)))

;; SET-HEAD! and SET-TAIL! return the pair, not the assigned value.
(defun %store (place value)
  (cond ((eq? (type-of place) 'symbol) `(set! ,place ,value))
        ((atom? place) (error 'invalid-place place))
        ((and (eq? (head place) 'vector-get) (eq? (length place) 3))
         `(vector-set! ,(second place) ,(third place) ,value))
        ((and (eq? (head place) 'head) (eq? (length place) 2))
         `(head (set-head! ,(second place) ,value)))
        ((and (eq? (head place) 'tail) (eq? (length place) 2))
         `(tail (set-tail! ,(second place) ,value)))
        (t (error 'invalid-place place))))

(defmacro setf (place value)
  (%store (macroexpand-1 place) value))

;; Capture computed addresses (and the item of PUSH!) in source order.
;; With only bare references and constants, emit the direct update.
(defun %modify-place (place op operand)
  (let* ((p (macroexpand-1 place))
         (push (eq? op 'cons))
         (args (when (pair? p) (tail p)))
         (inputs (if push (cons operand args) args))
         (bindings (when (and args (some? #'pair? inputs))
                     (map (fn (x) (list (gensym) x)) inputs)))
         (refs (if bindings (map #'head bindings) inputs))
         (target (if args (cons (head p) (if push (tail refs) refs)) p))
         (store (%store target (if push `(cons ,(head refs) ,target)
                                  `(,op ,target ,operand)))))
    (if bindings `(let ,bindings ,store) store)))

(defmacro push! (item place) (%modify-place place 'cons item))
(defmacro inc! (place &optional delta) (%modify-place place '+ (or delta 1)))
(defmacro dec! (place &optional delta) (%modify-place place '- (or delta 1)))

;; HEAD and TAIL both accept NIL. Check each spine before taking it
;; apart, including the unconsumed suffix bound by &REST.
(defun %proper-list? (xs)
  (if (pair? xs) (%proper-list? (tail xs)) (nil? xs)))

(defun %destructure (pattern expr body)
  (assert (list? pattern))
  (cond ((nil? pattern) `(if (nil? ,expr) ,body (error 'destructuring-mismatch)))
        ((eq? (head pattern) '&rest)
         (let ((name (second pattern)))
           (assert (and (eq? (type-of name) 'symbol) (nil? (tail (tail pattern)))))
           `(let ((,name ,expr))
              (if (%proper-list? ,name) ,body (error 'destructuring-mismatch)))))
        (t (let* ((xs (gensym)) (item (head pattern))
                  (next (%destructure (tail pattern) `(tail ,xs) body)))
             (assert (or (list? item) (eq? (type-of item) 'symbol)))
             `(let ((,xs ,expr))
                (if (pair? ,xs)
                    ,(if (list? item) (%destructure item `(head ,xs) next)
                       `(let ((,item (head ,xs))) ,next))
                  (error 'destructuring-mismatch)))))))

(defmacro destructuring-bind (pattern expr &rest body)
  (%destructure pattern expr (prognify body)))
