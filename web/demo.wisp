(+ 20 22)

(map (fn (n) (* n n)) '(1 2 3 4))

(let ((name "world"))
  (string-append "Hello, " name "!"))

(do
  (defun square (n) (* n n))
  (square 9))

(let* ((width 6)
       (height 7)
       (area (* width height))
       (perimeter (* 2 (+ width height))))
  (list :area area :perimeter perimeter))
