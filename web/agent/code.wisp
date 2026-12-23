;; The host validates every request, even if the guest replaces these functions.
(do
  (defun search (query) (send! :library (vector "search" query)))
  (defun lines (file start) (send! :library (vector "lines" file (print-to-string start))))
  (defun samples (job engine) (send! :library (vector "samples" job engine)))

  (defmacro choose (question &rest options)
    `(third (head (send! :library (vector (env) "choose" ,question ,@options)))))

  (defun take (n xs)
    (when (and xs (< 0 n)) (cons (head xs) (take (- n 1) (tail xs)))))

  (defun insert-number (n xs)
    (if (or (not xs) (< n (head xs))) (cons n xs)
      (cons (head xs) (insert-number n (tail xs)))))

  (defun middle (xs skip even)
    (if (< 0 skip) (middle (tail xs) (- skip 1) even)
      (if even (+ (head xs) (/ (- (second xs) (head xs)) 2)) (head xs))))

  (defun median (xs)
    (assert xs)
    (let ((sorted nil) (n (length xs)))
      (for-each xs (fn (x) (set! sorted (insert-number x sorted))))
      (middle sorted (/ (- n 1) 2) (eq? (mod n 2) 0))))

  (defun extra-ns (row)
    (/ (- (second row) (head row)) (- (third row) 1)))

  (defun medians (rows)
    (list (median (map #'head rows)) (median (map #'extra-ns rows))))

  (defun with-library (thunk)
    (call-with-effect-handler :library
      (fn () (vector (call thunk)))
      (fn (request resume raise) (vector request resume)))))
