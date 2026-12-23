;;; An engine has one driver. Its run, waits and results are ordinary heap
;;; values. A ticket names one wait, never the engine or its continuation.

(deflayout engine-data state value run ticket resume raise)

(defun engine-state (engine) (engine-data-state engine))
(defun engine-value (engine) (engine-data-value engine))
(defun engine-run (engine) (engine-data-run engine))
(defun engine-ticket (engine) (engine-data-ticket engine))

(defun %engine-wait (request resume raise)
  (vector :blocked request resume raise))

(defun %engine-entry (thunk)
  (call-with-effect-handler :engine
    (fn () (try (vector :done (call thunk))
             (catch (condition k) (vector :failed condition))))
    #'%engine-wait))

(defun make-engine (thunk)
  (make-engine-data :paused nil (run '(%engine-entry thunk)) nil nil nil))

(defun engine-await (request)
  (send! :engine request))

(defun %engine-stop! (engine state value)
  (setf (engine-data-value engine) value)
  (setf (engine-data-run engine) nil)
  (setf (engine-data-ticket engine) nil)
  (setf (engine-data-resume engine) nil)
  (setf (engine-data-raise engine) nil)
  (setf (engine-data-state engine) state))

(defun advance! (engine budget)
  (if (not (eq? (engine-state engine) :paused)) (engine-state engine)
    (let ((run (engine-run engine)))
      (ecase (advance-run! run budget)
        (:paused :paused)
        (:failed (%engine-stop! engine :failed (run-err run)))
        (:done
          (let* ((packet (run-val run)) (state (vector-get packet 0)))
            (%engine-stop! engine state (vector-get packet 1))
            (when (eq? state :blocked)
              (setf (engine-data-ticket engine) (cons nil nil))
              (setf (engine-data-resume engine) (vector-get packet 2))
              (setf (engine-data-raise engine) (vector-get packet 3)))
            state))))))

;; Keep the old engine and ticket out of the new run's environment.
(defun %delivery (resume value) (run '(call resume value)))

(defun answer! (engine ticket value &optional failed)
  (when (and ticket (eq? ticket (engine-ticket engine)))
    (let ((run (%delivery (if failed (engine-data-raise engine) (engine-data-resume engine)) value)))
      (%engine-stop! engine :paused nil)
      (setf (engine-data-run engine) run)
      t)))

(defun cancel-engine! (engine)
  (when (or (eq? (engine-state engine) :paused)
            (eq? (engine-state engine) :blocked))
    (%engine-stop! engine :cancelled nil)))

;; Only the driver may claim work. A claim names the original ticket,
;; even if the same task later asks for the very same operation.
(deflayout operation tag payload claimed)
(deflayout claim task ticket request)

(defun perform! (request) (engine-await (make-operation :operation request nil)))

(defun %operation? (op)
  (and (vector? op) (eq? 3 (vector-length op)) (eq? :operation (operation-tag op))))

(defun claim-operation! (task)
  (let ((op (engine-value task)))
    (when (and (eq? :blocked (engine-state task)) (%operation? op) (not (operation-claimed op)))
      (setf (operation-claimed op) t)
      (make-claim task (engine-ticket task) (operation-payload op)))))

(defun operation-request (claim) (claim-request claim))

(defun complete-operation! (claim value &optional failed)
  (answer! (claim-task claim) (claim-ticket claim) value failed))
