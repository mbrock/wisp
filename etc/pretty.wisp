;; -*- mode: wisp; fill-column: 64; -*-
;;
;; This file is part of Wisp.
;;
;; Wisp is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License
;; as published by the Free Software Foundation, either version
;; 3 of the License, or (at your option) any later version.
;;
;; Wisp is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General
;; Public License along with Wisp. If not, see
;; <https://www.gnu.org/licenses/>.
;;

;; A document is a list of possible layouts. Each box records the
;; number of breaks, final width, maximum width and lines of text.
(deflayout box len fin max txt)
(defparameter *pp-width* 62)

(defun pp-indent (n lines)
  (let ((prefix (string-repeat " " n)))
    (map (fn (line) (string-append prefix line)) lines)))

(defun box-indent (a n)
  (make-box (box-len a) (+ n (box-fin a)) (+ n (box-max a))
            (pp-indent n (box-txt a))))

(defun box-flush (a)
  (make-box (+ 1 (box-len a)) 0 (box-max a)
            (append (box-txt a) '(""))))

;; Join the last line of A to the first of B. All following
;; lines of B start in the same column as its first line.
(defun box-hcat (a b)
  (let ((as (box-txt a)) (bs (box-txt b)) (n (box-fin a)))
    (make-box (+ (box-len a) (box-len b))
              (+ n (box-fin b))
              (max (box-max a) (+ n (box-max b)))
              (append (butlast as)
                      (cons (string-append (head (last as)) (head bs))
                            (pp-indent n (tail bs)))))))

(defun box<= (a b)
  (and (<= (box-len a) (box-len b))
       (<= (box-max a) (box-max b))
       (<= (box-fin a) (box-fin b))))

;; A taller but narrower layout can still win when combined with
;; another document. Discard it only if beaten on all three counts.
(defun pp-pareto (boxes)
  (let ((best nil))
    (dolist (x boxes)
      (unless (some? (fn (y) (box<= y x)) best)
        (set! best (cons x (remove-if (fn (y) (box<= x y)) best)))))
    best))

(defun pp-text (s)
  (let ((n (utf8-length s)))
    (when (< n *pp-width*) (list (make-box 0 n n (list s))))))

(defun pp-hcat (xs ys)
  (let ((candidates nil))
    (dolist (x xs)
      (dolist (y ys)
        (let ((xy (box-hcat x y)))
          (when (< (box-max xy) *pp-width*)
            (push! xy candidates)))))
    (pp-pareto candidates)))

(defun pp-vcat (xs ys)
  (pp-hcat (pp-pareto (map #'box-flush xs)) ys))

(defun pp-choose (xs ys)
  (pp-pareto (append xs ys)))

(defun pp-hspace (a b)
  (pp-hcat a (pp-hcat (pp-text " ") b)))

(defun pp-hjoin (xs)
  (reduce #'pp-hcat (tail xs) (head xs)))

;; Try separating the documents with spaces or stacking them.
(defun pp-join (xs)
  (if (nil? xs) (pp-text "")
    (pp-choose (reduce #'pp-hspace (tail xs) (head xs))
               (reduce #'pp-vcat (tail xs) (head xs)))))

;; How many arguments stay with the operator before a hanging body?
(defparameter *pp-hang* '((defun . 2) (cond . 0) (if . 1) (let . 1)))

(defun pp-form (x)
  (if (atom? x) (pp-text (print-to-string x))
    (let ((hang (assoc (head x) *pp-hang*))
          (open (pp-text "(")) (close (pp-text ")")))
      (cond
        (hang
         (let* ((n (+ 1 (tail hang)))
                (header (pp-join (map #'pp-form (take n x))))
                (body (pp-join (map #'pp-form (drop n x)))))
           (pp-hcat open
             (pp-vcat header (map (fn (b) (box-indent b 1))
                                  (pp-hcat body close))))))
        ((> (length x) 2)
         (pp-hjoin (list open (pp-form (head x)) (pp-text " ")
                         (pp-join (map #'pp-form (tail x))) close)))
        (t (pp-hjoin (list open (pp-join (map #'pp-form x)) close)))))))

;; Return the shortest layout, or NIL if none fit the strict width.
(defun pp-render (boxes)
  (when boxes
    (let ((shorter? (fn (a b) (< (box-len a) (box-len b)))))
      (join-strings "\n" (box-txt (head (sort boxes shorter?)))))))

(assert (equal? "(IF P\n  X Y)" (pp-render (pp-form '(if p x y)))))
(binding ((*pp-width* 9))
  (assert (equal? "(F ALPHA\n   BETA)" (pp-render (pp-form '(f alpha beta))))))
