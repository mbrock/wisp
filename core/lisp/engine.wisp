;;; An engine has one driver. Its run, waits and results are ordinary heap
;;; values. A ticket names one wait, never the engine or its continuation.

(defun engine-state (engine) (vector-get engine 0))
(defun engine-value (engine) (vector-get engine 1))
(defun engine-run (engine) (vector-get engine 2))
(defun engine-ticket (engine) (vector-get engine 3))

(defun %engine-wait (request resume raise)
  (vector :blocked request resume raise))

(defun %engine-entry (thunk)
  (call-with-effect-handler :engine
    (fn () (try (vector :done (call thunk))
             (catch (condition k) (vector :failed condition))))
    #'%engine-wait))

(defun make-engine (thunk)
  (vector :paused nil (run '(%engine-entry thunk)) nil nil nil))

(defun engine-await (request)
  (send! :engine request))

(defun %engine-stop! (engine state value)
  (vector-set! engine 1 value)
  (vector-set! engine 2 nil)
  (vector-set! engine 3 nil)
  (vector-set! engine 4 nil)
  (vector-set! engine 5 nil)
  (vector-set! engine 0 state))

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
              (vector-set! engine 3 (cons nil nil))
              (vector-set! engine 4 (vector-get packet 2))
              (vector-set! engine 5 (vector-get packet 3)))
            state))))))

;; Keep the old engine and ticket out of the new run's environment.
(defun %delivery (resume value) (run '(call resume value)))

(defun answer! (engine ticket value &optional failed)
  (when (and ticket (eq? ticket (engine-ticket engine)))
    (let ((run (%delivery (vector-get engine (if failed 5 4)) value)))
      (%engine-stop! engine :paused nil)
      (vector-set! engine 2 run)
      t)))

(defun cancel-engine! (engine)
  (when (or (eq? (engine-state engine) :paused)
            (eq? (engine-state engine) :blocked))
    (%engine-stop! engine :cancelled nil)))

;; Only the driver may claim work. A claim names the original ticket,
;; even if the same task later asks for the very same operation.
(defun perform! (request) (engine-await (vector :operation request nil)))

(defun %operation? (op)
  (and (vector? op) (eq? 3 (vector-length op)) (eq? :operation (vector-get op 0))))

(defun claim-operation! (task)
  (let ((op (engine-value task)))
    (when (and (eq? :blocked (engine-state task)) (%operation? op) (not (vector-get op 2)))
      (vector-set! op 2 t)
      (vector task (engine-ticket task) (vector-get op 1)))))

(defun operation-request (claim) (vector-get claim 2))

(defun complete-operation! (claim value &optional failed)
  (answer! (vector-get claim 0) (vector-get claim 1) value failed))
