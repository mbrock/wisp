;;; A room owns one deck. Only the driver sees claims. Their public numbers
;;; survive collection and are never reused, even for identical questions.
(defvar *room* (make-deck 2048))
(defvar *room-root* nil)
(defvar *room-now* 0)
(defvar *room-next* 0)
(defvar *room-waits* nil)
(defvar *room-display* nil)
(defvar *room-failure* nil)

;; A debugging host can name and observe tasks from birth, including MAIN.
;; Ordinary rooms keep no references to tasks after they leave the deck.
(defvar *room-spawner* nil)
(defvar *room-main-name* "Room main")
(defun room-spawn! (thunk &optional name)
  (if *room-spawner* (call *room-spawner* thunk name) (spawn! *room* thunk)))

;; The inspector can read the fourth field in a trusted copy. The kernel
;; still receives only fixnums, and remains the sole owner of the wait ID.
(defun %room-decision (topic)
  (fn (request resume raise)
    (let* ((keys (map (fn (p) (vector-get p 0)) (decision-presentations request)))
           (key (perform! (list 1 topic keys request))))
      (call resume (decision-pick request key)))))

(defmacro with-room-decisions (topic &rest body)
  `(call-with-effect-handler :decision (fn () ,@body) (%room-decision ,topic)))

(defun room-choose! (topic choices)
  (with-room-decisions topic
    (%offered topic (map (fn (entry)
                           (option (head entry) (print-to-string (head entry)) (tail entry)))
                         choices) nil nil)))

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
  (set! *room-root* (room-spawn! main *room-main-name*))
  (room-turn 0 0 0))
