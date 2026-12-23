;;; Text stays in the journal. A reference is a receipt number within this
;;; investigation; zero is the original question. Only the driver has I/O.
(defvar *desk* (make-deck 2048))
(defvar *author* nil)
(defvar *claim* nil)
(defvar *code-mode* nil)

(defun consult (question)
  (let ((child (spawn! *desk* (fn () (investigate question 4 nil 0 nil)))))
    (select-event! (list (exit-event child)))
    (assert (eq? :done (engine-state child)))
    (engine-value child)))

;; The parent sees the scout's answer, not its scratch conversation.
(defun investigate (goal remaining delegate revisions history)
  (assert (< 0 remaining))
  (let* ((request (vector-append (vector (if *code-mode* 8 1) goal remaining (if delegate 1 0))
                                 (vector-from-list (reverse history))))
         (decision (perform! request))
         (action (head decision)) (ref (tail decision)))
    (if (eq? action :finish)
      (if (not (eq? goal 0)) ref
        (let ((verdict (perform! (vector 5 ref revisions))))
          (if (eq? (head verdict) :approve)
            (tail (perform! (vector 6 ref)))
            (do (assert (and (eq? :revise (head verdict)) (< 0 revisions)))
                (investigate goal 3 nil (- revisions 1)
                  (cons (tail verdict) (cons ref history)))))))
      (let ((result (ecase action
                      (:search (tail (perform! (vector 2 ref))))
                      (:read (tail (perform! (vector 3 ref))))
                      (:code (do (assert *code-mode*) (tail (perform! (vector 7 ref)))))
                      (:ask (do (assert (eq? goal 0)) (tail (perform! (vector 4 ref)))))
                      (:delegate (do (assert delegate) (consult ref))))))
        (investigate goal (- remaining 1) (and delegate (not (eq? action :delegate)))
          revisions (cons result (cons ref history)))))))

(defun desk-turn ()
  (let ((state (pump! *desk* 0 5000)))
    (assert (not (eq? :failed (engine-state *author*))))
    (ecase state
      (:done (vector 0 (engine-value *author*)))
      (:blocked
        (do (set! *claim* (find-claim (parked-tasks *desk*)))
            (assert *claim*)
            (operation-request *claim*))))))

(defun find-claim (tasks)
  (when tasks (or (claim-operation! (head tasks)) (find-claim (tail tasks)))))

(defun open-desk (&optional code-mode)
  (set! *code-mode* code-mode)
  (set! *author* (spawn! *desk* (fn () (investigate 0 8 t 2 nil))))
  (desk-turn))

(defun resume-desk (action receipt)
  (assert (complete-operation! *claim* (cons action receipt)))
  (set! *claim* nil)
  (desk-turn))
