;;; The harbour closes at tick 12. Each message carries the actual berth,
;;; not the number or the label that the operator saw.
(set! *room-main-name* "Harbour master")

(defun room-main ()
  (let ((radio (make-inbox 1)) (tide (timer-event 12))
        (east (vector :east 6)) (west (vector :west 3)))
    (room-spawn!
      (fn ()
        (let ((berth (offer "Which berth is clear?"
                       (option 6 "East pier" east)
                       (option 3 "West pier" west))))
          (send-message! radio berth)
          :sent))
      "Signal tower")
    (let ((signal (select-event! (list (inbox-event radio) tide))))
      (if (eq? tide (head signal)) :harbour-closed
        (let* ((berth (second signal)) (depth (vector-get berth 1))
               (pier (vector-get berth 0))
               (draft (offer (string-append "Depth " (print-to-string depth) " m. Which ferry?")
                        (option 4 "Night ferry · 4 m" 4)
                        (option 2 "Water taxi · 2 m" 2))))
          (if (< depth draft)
            (restart-choice "Too shallow. What should the captain do?"
              (1 "Transfer to water taxi" (list :arrived pier 2))
              (0 "Stay in port" :moored))
            (list :arrived pier draft)))))))
