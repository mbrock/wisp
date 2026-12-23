;;; The process number supplies a default topic. An inner decision handler
;;; can choose another topic. Only Town mints wait IDs.
(defvar *processes* nil)

(defun %observed-spawn (thunk name)
  (let* ((pid (+ 1 (length *processes*)))
         (label (or name (format nil "Task ~d" pid)))
         (task (spawn! *room* (fn () (with-room-decisions pid (call thunk))))))
    (push! (list pid label task) *processes*)
    task))

(set! *room-spawner* #'%observed-spawn)

(defun %locals (scope)
  (vector-from-list
    (collecting
      (for-each-binding scope (fn (name value)
        (emit! (vector (symbol-name name) (describe-value value))))))))

(defun %process-view (process)
  (destructuring-bind (pid label task) process
    (let* ((wait (head (find *room-waits* (fn (w) (eq? task (claim-task (tail w)))))))
           (op (when wait (operation-request (tail wait))))
           (request (when (eq? 1 (head op)) (head (drop 3 op)))))
      (vector pid label (symbol-name (engine-state task))
              (when (finished? task) (describe-value (engine-value task)))
              (head wait)
              (when request
                (vector (if (string? (head request)) (head request) (describe-value (head request)))
                        (vector-from-list (decision-presentations request))
                        (when (decision-form request) (describe-value (decision-form request)))
                        (%locals (third request))))
              (when (eq? 2 (head op)) (second op))
              (when (and (not wait) (not (finished? task))) (describe-value (task-view task)))))))

(defun processes () (vector-from-list (map #'%process-view (reverse *processes*))))
