;;; The press commits an actual numbered SVG. Simulate losing the reply to
;;; the artist after the registrar has already recorded the receipt.
(defun send-plate (plate)
  (room-effect! 1 (list-from-vector plate)))

(defun register-edition (seed ink)
  (let* ((plate (separate-inks seed (survey seed) ink))
         (receipt (send-plate plate)))
    (try (list :registered (error :missing-ack))
      (catch (problem resume)
        (restart-choice "The press didn't acknowledge the print."
          (10 "Use receipt" (call resume receipt))
          (20 "Send again" (send-plate plate))
          (30 "Stop registration" :stopped))))))

(defun read-count (token fallback)
  (try (+ 1 (error :expected-integer token))
    (catch (problem resume)
      (restart-choice "The edition size isn't a number."
        (31 "Use default" (call resume fallback))
        (32 "Skip this row" :skipped)))))

(defun bind-book ()
  (let* ((red (vector 17)) (blue (vector 42))
         (ink (offer "Which ink for the binding?"
                (option 17 "Vermilion" red)
                (option 42 "Ultramarine" blue))))
    (assert (or (eq? ink red) (eq? ink blue)))
    (list :bound (if (eq? ink red) :vermilion :ultramarine))))

(defun room-main ()
  (watch! "Silver Valley" (fn () (register-edition 3379 0)))
  (watch! "Alder Pass" (fn () (register-edition 1493 2)))
  (watch! "Edition reader" (fn () (read-count "4I" 41)))
  (watch! "Bookbinder" #'bind-book)
  (for-each *processes* (fn (p) (select-event! (list (exit-event (third p)))))))
