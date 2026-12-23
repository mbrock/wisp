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

(defun base-test ()
  (sequence-test)
  (places-test)
  (assert (eq? 3 (utf8-length "aλ🚢")))
  (assert (eq? 7 (string-length "aλ🚢")))
  (assert (eq? 0 (utf8-length "")))
  (assert (equal? '("a" "λ" "🚢") (collecting (utf8-for-each "aλ🚢" #'emit!))))
  (assert (try (do (utf8-next "λ" 1) nil) (catch (e k) t)))
  (assert (try (do (utf8-length (string-nth "λ" 0)) nil) (catch (e k) t)))
  (assert (equal? "λ ~ -3 \"ok\"\n" (format nil "~a ~~ ~d ~S~%" "λ" -3 "ok")))
  (assert (equal? '(write "Answer 42")
                  (with-handlers ((:log (fn (request resume raise) request)))
                    (format :log "Answer ~d" 42))))
  (dolist (form '("~" "~d" "~a ~a" "~?" ""))
    (assert (try (do (format nil form "x") nil) (catch (e k) t))))
  (assert (equal? '(0 1 2 (nil 42))
                  (collecting (dotimes (i 3) (emit! i))
                              (emit! (collecting (dolist (x '(nil 42)) (emit! x)))))))
  (assert (when-present (v (find '(nil) #'nil?)) (nil? v)))
  (assert (not (when-present (v nil) (error :absent))))
  (letrec ((even (fn (n) (if (eq? n 0) t (call odd (- n 1)))))
           (odd (fn (n) (if (eq? n 0) nil (call even (- n 1))))))
    (assert (call even 42)) (assert (call odd 41)))
  (assert (eq? 42 (iterate next ((i 0))
                    (if (eq? i 42) i (call next (+ 1 i))))))
  (let ((next 40))
    (assert (eq? 42 (iterate next ((i next))
                      (if (eq? i 42) i (iterate inner () (call next (+ 1 i))))))))
  (assert (try (do (macroexpand-1 '(iterate go ((x 1 2)) x)) nil) (catch (e k) t)))
  (assert (equal? '((x 1) (y 2))
                  (collecting
                    (for-each-binding (list (vector 'x 1) (vector 'x 0 'y 2))
                      (fn (name value) (emit! (list name value)))))))
  (assert (equal? 1 1))
  (assert (equal? '(1 2 3) '(1 2 3)))
  (assert (equal? '((1 2) (3 4)) '((1 2) (3 4))))
  (assert (not (equal? '(1) '(1 2))))
  (assert (equal? (cons 1 "tail") (cons 1 "tail")))
  (assert (not (equal? (cons 1 2) (cons 1 3))))
  (assert (not (equal? (cons 1 2) '(1 2))))

  (let ((n 0))
    (assert (eq? 42 (cond (nil (error :wrong)) (t (set! n 1) 42))))
    (assert (eq? 2 (cond ((do (set! n (+ 1 n)) n)) (t (error :wrong)))))
    (assert (eq? n 2)))
  (let* ((keys (find-package "KEY")) (before (length (package-symbols keys))))
    (macroexpand-1 '(ecase x (1 :one)))
    (macroexpand-1 '(with-vector-elements v (x y) x))
    (macroexpand-1 '(returning x y))
    (gc)
    (assert (eq? before (length (package-symbols keys))))
    (assert (not (eq? (gensym) (gensym))))
    (assert (not (symbol-package (gensym)))))

  (assert (eq? -7 (- 7)))
  (assert (eq? +7 (- -7)))
  (assert (eq? -8 (- -1 2 5)))
  (assert (eq? -3 (/ -5 2)))
  (assert (try (do (/) nil) (catch (e k) t)))
  (assert (eq? -1073741824 (read-from-string (print-to-string -1073741824))))
  (assert (string-equal? "-3" (print-to-string (- 0 3))))
  (assert (symbol? '-1st))
  (assert (try (do (- -1073741824) nil) (catch (e k) t)))
  (assert (try (do (head 7) nil) (catch (e k) t)))
  (assert (try (do (set-tail! nil nil) nil) (catch (e k) t)))
  (assert (try (do (intern "X" nil) nil) (catch (e k) t)))
  (assert (eq? 'bounds-error (try (vector-get [1] -1)
                              (catch (e k) (vector-get (vector-get e 2) 0)))))
  (assert (eq? 'bounds-error (try (vector-set! [1] 1 nil)
                              (catch (e k) (vector-get (vector-get e 2) 0)))))
  (let ((in (string-input-stream "\"λ🚢\" -2")))
    (assert (equal? "λ🚢" (read in)))
    (assert (eq? -2 (read in))))

  (defvar *x* 1)
  (assert (eq? *x* 1))
  (set! *x* 2)
  (assert (eq? *x* 2))

  (assert (eq? 3
               (try (+ 1 (/ 1 0))
                 (catch (error restart)
                   (call restart 2))))))
