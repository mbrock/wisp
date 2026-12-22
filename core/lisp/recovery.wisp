;;; An acknowledgement went missing after a write. The automatic rule
;;; proposes retrying, but the writer cannot safely repeat the operation.
;;; Stop at the question so a driver can save this world before replying.

(defvar *panel* (make-panel))

(defun reconcile ()
  (let ((receipt 41))
    (try (+ 1 (error :missing-ack))
      (catch (problem resume)
        (ecase (present! *panel* (list problem '(:use-receipt :stop)) '(:retry))
          (:use-receipt (call resume receipt))
          (:stop :stopped)
          (:retry :would-repeat-write))))))

(defvar *recovery*
  (make-game 32
    (list #'reconcile
          (fn () (sync! '(:retry) '(:use-receipt :stop) nil nil 10))
          (fn () (sync! nil '(:use-receipt :stop) '(:retry))))))

(defun drive-recovery ()
  (let ((state (step-game! *recovery* 0)))
    (if (eq? state :running) (drive-recovery) state)))

(defun decide! (choice)
  (assert (reply! *panel* (current-question *panel*) choice))
  (assert (eq? :chosen (drive-recovery)))
  (assert (eq? :done (drive-recovery)))
  (engine-value (head (game-rules *recovery*))))

(assert (eq? :blocked (drive-recovery)))
(game-view *recovery*)
