;; The receiver remembers each call until you rewind the tape.
(do
  (defparameter *calls* 0)
  (defun cassette-main ()
    (set! *calls* (+ *calls* 1))
    (let* ((band (send! :choose (vector "Midnight. A voice breaks through the static. Where do you tune?" "The harbor" "The moon")))
           (sea (eq? band 1))
           (reply (send! :choose
                    (vector (if sea "The lighthouse is calling. Nobody has lived there since 1963."
                                    "An astronaut is counting backwards. She stops at your birthday.")
                            "Answer" "Keep listening"))))
      (if (eq? reply 1)
          (if sea "The lamp blinks once. Across the bay, your kitchen light blinks back."
                  "Your voice reaches her in a second. Her reply takes twenty years.")
          (if sea "At dawn a boat comes in. On deck is a radio, tuned to this room."
                  "She counts down to zero. For a moment, the whole moon goes out."))))
  :ready)
