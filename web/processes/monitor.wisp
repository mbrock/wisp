;;; The process number supplies a default topic. An inner decision handler
;;; can choose another topic. Only Town mints wait IDs.
(defvar *processes* nil)

(defun %observed-spawn (thunk name)
  (let* ((pid (+ 1 (length *processes*)))
         (label (or name (string-append "Task " (print-to-string pid))))
         (task (spawn! *room* (fn () (with-room-decisions pid (call thunk))))))
    (set! *processes* (cons (list pid label task) *processes*))
    task))

(set! *room-spawner* #'%observed-spawn)

;; Don't print a closure's environment or walk an arbitrary object graph.
(defun %brief (x)
  (cond ((vector? x) (string-append "vector[" (print-to-string (vector-length x)) "]"))
        ((pair? x) (if (symbol? (head x)) (print-to-string (head x)) "cons"))
        ((or (integer? x) (symbol? x) (string? x)) (print-to-string x))
        (t (print-to-string (type-of x)))))

;; Preserve small return values without descending into a circular vector,
;; an engine or an arbitrarily long list.
(defun %small-result? (x fuel)
  (cond ((eq? fuel 0) nil)
        ((pair? x) (and (%small-result? (head x) (- fuel 1))
                        (%small-result? (tail x) (- fuel 1))))
        (t (or (not x) (eq? x t) (integer? x) (symbol? x) (string? x)))))

(defun %result (x)
  (if (%small-result? x 10) (print-to-string x) (%brief x)))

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
            (when (finished? task) (%result (engine-value task)))
            (when wait (head (head wait)))
            (when request
              (vector (if (string? (head request)) (head request) (print-to-string (head request)))
                      (vector-from-list (decision-presentations request))
                      (when (decision-form request) (print-to-string (decision-form request)))
                      (%locals (third request))))
            (when (and op (eq? 2 (head op))) (second op))
            (when (and (not wait) (not (finished? task))) (print-to-string (task-view task))))))

(defun processes () (vector-from-list (map #'%process-view (reverse *processes*))))
