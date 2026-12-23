;; The host validates every request, even if the guest replaces these functions.
(do
  (defun search (query) (send! :library (vector "search" query)))
  (defun lines (file start) (send! :library (vector "lines" file (print-to-string start))))
  (defun samples (job engine) (send! :library (vector "samples" job engine)))

  (defun %ask-desk (request resume raise)
    (let* ((fields (cons (third request) (cons "choose" (cons (head request) (decision-labels request)))))
           (reply (send! :library (vector-from-list fields))))
      (call resume (decision-at request (second (head reply))))))

  (defun %policy-reply (policy rows)
    (let* ((answer (call policy (second (head rows)) (map #'third rows)))
           (pick (if (and answer (integer? (third (head rows))))
                     (do (assert (integer? answer)) (print-to-string answer)) answer)))
      (if pick (vector "policy" "pick" pick) (vector "policy" "pass"))))

  ;; Only the policy closure and reply cross the wait. A question survives
  ;; on the next tape only if the policy itself chose to remember it.
  (defun %serve-decisions (policy)
    (iterate next ((reply (vector "policy" "start")))
      (call next (%policy-reply policy (send! :library reply)))))

  (defun median (xs)
    (assert xs)
    (let* ((n (length xs)) (middle (drop (/ (- n 1) 2) (sort xs #'<))) (lo (head middle)))
      (if (eq? (mod n 2) 0) (+ lo (/ (- (second middle) lo) 2)) lo)))

  (defun extra-ns (row)
    (/ (- (second row) (head row)) (- (third row) 1)))

  (defun medians (rows)
    (list (median (map #'head rows)) (median (map #'extra-ns rows))))

  (defun with-library (thunk)
    (call-with-effect-handler :library
      (fn () (vector (call-with-effect-handler :decision thunk #'%ask-desk)))
      (fn (request resume raise) (vector request resume)))))
