;; Same patterns, input and successful bindings. Ordinary return on mismatch.
;; NIL is a successful match with zero bindings, so failure needs its own value.
(defun try-route (pattern parts acc)
  (cond ((nil? pattern) (if (nil? parts) (reverse acc) 'not-found))
        ((nil? parts) 'not-found)
        ((equal? (head pattern) (head parts))
         (try-route (tail pattern) (tail parts) acc))
        ((and (symbol? (head pattern)) (string? (head parts)))
         (try-route (tail pattern) (tail parts) (cons (head parts) acc)))
        (t 'not-found)))

(defun search-routes (patterns parts)
  (if (nil? patterns) 'not-found
    (let ((match (try-route (head patterns) parts nil)))
      (if (eq? match 'not-found)
          (search-routes (tail patterns) parts)
        match))))

(defun repeat-search (count parts)
  (let ((bindings (search-routes *benchmark-route-patterns* parts)))
    (if (eq? count 1) bindings (repeat-search (- count 1) parts))))
