;; The host validates every request, even if the guest replaces these functions.
(do
  (defun search (query) (send! :library (vector "search" query)))
  (defun lines (file start) (send! :library (vector "lines" file (print-to-string start))))
  (defun samples (job engine) (send! :library (vector "samples" job engine)))

  (defun %ask-desk (request resume raise)
    (let* ((fields (cons (third request) (cons "choose" (cons (head request) (decision-labels request)))))
           (reply (send! :library (vector-from-list fields))))
      (call resume (decision-at request (second (head reply))))))

  ;; In a separate heap, each answer suspends the policy until the next
  ;; question. The closure, including its local state, travels on that tape.
  (defun %serve-decisions (policy rows)
    (let* ((answer (call policy (second (head rows)) (map #'third rows)))
           (pick (if (and answer (integer? (third (head rows))))
                     (do (assert (integer? answer)) (print-to-string answer)) answer))
           (reply (if pick (vector "policy" "pick" pick) (vector "policy" "pass"))))
      (%serve-decisions policy (send! :library reply))))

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
      (fn () (vector (call-with-effect-handler :decision thunk #'%ask-desk)))
      (fn (request resume raise) (vector request resume)))))
