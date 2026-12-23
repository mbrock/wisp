;;; The topic is a process number. Wait IDs are separate, minted by Town.
(defvar *processes* nil)

(defun watch! (name thunk)
  (let* ((pid (+ 1 (length *processes*)))
         (task (room-spawn! (fn () (with-room-decisions pid (call thunk))))))
    (set! *processes* (cons (list pid name task) *processes*))))

;; Don't print a closure's environment or walk an arbitrary object graph.
(defun %brief (x)
  (cond ((vector? x) (string-append "vector[" (print-to-string (vector-length x)) "]"))
        ((pair? x) (if (symbol? (head x)) (print-to-string (head x)) "cons"))
        ((or (integer? x) (symbol? x) (string? x)) (print-to-string x))
        (t (print-to-string (type-of x)))))

(defun %locals (scope)
  (let ((names nil) (lines nil))
    (for-each scope (fn (frame)
      (let ((i 0))
        (vector-each frame (fn (name)
          (when (and (eq? (mod i 2) 0) (not (includes? names name)))
            (set! names (cons name names))
            (set! lines (cons (vector (symbol-name name) (%brief (vector-get frame (+ i 1)))) lines)))
          (set! i (+ i 1)))))))
    (vector-from-list (reverse lines))))

(defun %process-view (process)
  (let* ((pid (head process)) (task (third process))
         (wait (find *room-waits* (fn (w) (eq? task (vector-get (tail w) 0)))))
         (op (when wait (operation-request (tail (head wait)))))
         (request (when (and op (eq? 1 (head op))) (head (tail (tail (tail op)))))))
    (vector pid (second process) (symbol-name (engine-state task))
            (when (finished? task) (print-to-string (engine-value task)))
            (when wait (head (head wait)))
            (when request
              (vector (head request) (vector-from-list (decision-presentations request))
                      (print-to-string (decision-form request)) (%locals (third request))))
            (when (and op (eq? 2 (head op))) (second op)))))

(defun processes () (vector-from-list (map #'%process-view (reverse *processes*))))
