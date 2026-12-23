;;; Binary integer operations, like < and >.
(defun <= (x y) (not (< y x)))
(defun >= (x y) (not (< x y)))
(defun min (x y) (if (< x y) x y))
(defun max (x y) (if (< x y) y x))

;; TAKE copies a prefix; DROP shares the remaining list. Clamp the
;; count to the list's bounds without measuring the list first.
(defun %take (n xs acc)
  (if (and xs (< 0 n))
      (%take (- n 1) (tail xs) (cons (head xs) acc))
    (reverse acc)))

(defun take (n xs) (%take n xs nil))

(defun drop (n xs)
  (if (and xs (< 0 n)) (drop (- n 1) (tail xs)) xs))

;; A zero-based list index must name an element, even if that
;; element is NIL. An invalid index signals (INDEX-OUT-OF-RANGE n).
(defun nth (n xs)
  (let ((rest (and (integer? n) (<= 0 n) (drop n xs))))
    (if rest (head rest) (error 'index-out-of-range n))))

;; Return the first original pair with an EQUAL? key, or NIL.
(defun assoc (key pairs)
  (cond ((nil? pairs) nil)
        ((and (head pairs) (equal? key (head (head pairs)))) (head pairs))
        (t (assoc key (tail pairs)))))

;; Visit a list or vector in order, calling F with (index element)
;; starting at zero. Return NIL.
(defun for-each-indexed (xs f)
  (let ((i 0))
    (call (if (vector? xs) #'vector-for-each #'for-each) xs
      (fn (x)
        (call f i x)
        (set! i (+ i 1))))))

;; F returns a list for each element. Copy each result into one
;; reversed accumulator, keeping both visits and results in order.
(defun append-map (f xs)
  (reverse (reduce (fn (acc x) (reverse-append (call f x) acc)) xs nil)))

;; Merge contiguous runs, taking from the left on a tie. Only the
;; divide step of the sort needs stack space (logarithmic depth).
(defun %merge-sorted (xs ys less? acc)
  (cond ((nil? xs) (reverse-append acc ys))
        ((nil? ys) (reverse-append acc xs))
        ((call less? (head ys) (head xs))
         (%merge-sorted xs (tail ys) less? (cons (head ys) acc)))
        (t (%merge-sorted (tail xs) ys less? (cons (head xs) acc)))))

(defun %sort-prefix (xs n less?)
  (if (eq? n 1) (list (head xs))
    (let ((mid (/ n 2)))
      (%merge-sorted (%sort-prefix xs mid less?)
                     (%sort-prefix (drop mid xs) (- n mid) less?)
                     less? nil))))

;; Stable list sort by a strict ordering. Never modify the input.
(defun sort (xs less?)
  (when xs (%sort-prefix xs (length xs) less?)))
