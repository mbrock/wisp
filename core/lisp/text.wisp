;; Strings also carry binary data. Only these walks decode UTF-8.
(defun %walk-utf8 (s i count f)
  (let ((end (utf8-next s i)))
    (when (and end f) (call f (string-slice s i end)))
    (if end (%walk-utf8 s end (+ count 1) f) count)))

(defun utf8-length (s) (%walk-utf8 s 0 0 nil))
(defun utf8-for-each (s f) (%walk-utf8 s 0 0 f) nil)

;; Copy whole literal spans. Check the entire format before writing to
;; an effectful stream, so a bad directive never leaves partial output.
(defun %format (control start args parts)
  (let ((at (string-search control "~" start)))
    (if (not at)
        (do (when args (error 'extra-format-arguments))
            (join-strings "" (reverse (cons (string-slice control start (string-length control)) parts))))
      (let* ((i (+ at 1)) (end (utf8-next control i))
             (op (if end (string-slice control i end) (error 'unfinished-format)))
             (literal (cond ((equal? op "~") "~") ((equal? op "%") "\n")))
             (value (head args))
             (text (cond (literal)
                         ((not args) (error 'missing-format-argument op))
                         ((or (equal? op "a") (equal? op "A"))
                          (if (string? value) value (print-to-string value)))
                         ((or (equal? op "s") (equal? op "S")) (print-to-string value))
                         ((or (equal? op "d") (equal? op "D"))
                          (assert (integer? value)) (print-to-string value))
                         (t (error 'unknown-format-directive op)))))
        (%format control end (if literal args (tail args))
                 (cons text (cons (string-slice control start at) parts)))))))

(defun format (destination control &rest args)
  (let ((text (%format control 0 args nil)))
    (if destination
        (do (write-to (if (eq? destination t) *standard-output* destination) text) nil)
      text)))
