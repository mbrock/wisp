(defvar *fields* (map (fn (x) (if (< x 63) "a" "bc")) (%benchmark-iota 128 nil)))

(defun roundtrip (n)
  (let ((xs (split-string (join-strings "/" *fields*) "/")))
    (if (eq? n 1) xs (roundtrip (- n 1)))))
