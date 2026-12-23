;;; A room owns one deck. Only the driver sees claims. Their public numbers
;;; survive collection and are never reused, even for identical questions.
(defvar *room* (make-deck 2048))
(defvar *room-root* nil)
(defvar *room-now* 0)
(defvar *room-next* 0)
(defvar *room-waits* nil)
(defvar *room-display* nil)
(defvar *room-failure* nil)

(defun room-spawn! (thunk) (spawn! *room* thunk))

;; Keep the actual objects in the suspended call. Only the keys leave Lisp.
(defun room-choose! (topic choices)
  (let* ((keys (map #'head choices))
         (key (perform! (list 1 topic keys)))
         (hit (find choices (fn (entry) (eq? key (head entry))))))
    (assert hit)
    (tail (head hit))))

(defun room-effect! (service arguments)
  (perform! (list 2 service arguments)))

(defun %room-live? (wait)
  (with-vector-elements (tail wait) (task ticket)
    (eq? ticket (engine-ticket task))))

(defun %room-describe (wait)
  (let ((op (operation-request (tail wait))))
    (append (list (head wait) (head op) (second op) (length (third op))) (third op))))

(defun %room-deadline ()
  (let ((due nil))
    (for-each (parked-tasks *room*)
      (fn (task)
        (let ((op (engine-value task)))
          (when (and (pair? op) (eq? (head op) :select))
            (for-each (tail op)
              (fn (event)
                (when (and (eq? (head event) :timer)
                           (or (not due) (< (tail event) due)))
                  (set! due (tail event)))))))))
    (or due 0)))

(defun %room-pump (fuel)
  (cond ((or (finished? *room-root*) *room-failure*)
         (do (cancel-deck! *room*) (if *room-failure* 3 2)))
        ((eq? fuel 0) 1)
        (t (let ((task (step-deck! *room* *room-now*)))
             (if (not task) 0
               (do
                 (when (eq? (engine-state task) :failed) (set! *room-failure* task))
                 (let ((claim (claim-operation! task)))
                   (when claim
                     (set! *room-next* (+ 1 *room-next*))
                     (set! *room-waits* (cons (cons *room-next* claim) *room-waits*))))
                 (%room-pump (- fuel 1))))))))

;; One bounded turn. Zero is a clock tick or continuation of a CPU slice.
;; The host supplies only an offered choice or an adapter receipt.
(defun room-turn (now id value)
  (set! *room-now* now)
  (unless (eq? 0 id)
    (let ((wait (head (find *room-waits* (fn (e) (eq? (head e) id))))))
      (assert (complete-operation! (tail wait) value))))
  (let ((state (%room-pump 64)))
    (set! *room-waits* (filter *room-waits* #'%room-live?))
    (vector-from-list
      (append (list state (%room-deadline) (length (deck-tasks *room*))
                    (length *room-display*))
              *room-display*
              (apply #'append (map #'%room-describe (reverse *room-waits*)))))))

(defun room-start (main)
  (set! *room-root* (room-spawn! main))
  (room-turn 0 0 0))
