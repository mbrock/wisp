;;; One driver owns a deck and its inboxes. Tasks ask the driver to
;;; transfer values. Never run a reader inline in the writer's turn.

;; Two-stack FIFO: capacity, size, front, reversed back, closed.
(defun make-inbox (capacity)
  (assert (and (integer? capacity) (< 0 capacity)))
  (vector capacity 0 nil nil nil))

(defun pending-count (box) (vector-get box 1))
(defun inbox-closed? (box) (vector-get box 4))
(defun close-inbox! (box) (vector-set! box 4 t))

(defun offer! (box value)
  (cond ((inbox-closed? box) :closed)
        ((eq? (pending-count box) (vector-get box 0)) :full)
        (t (do (vector-set! box 3 (cons value (vector-get box 3)))
               (vector-set! box 1 (+ 1 (pending-count box)))
               :sent))))

;; A one-element list distinguishes a message containing NIL from EOF.
(defun take! (box)
  (when (< 0 (pending-count box))
    (unless (vector-get box 2)
      (vector-set! box 2 (reverse (vector-get box 3)))
      (vector-set! box 3 nil))
    (let ((front (vector-get box 2)))
      (vector-set! box 2 (tail front))
      (vector-set! box 1 (- (pending-count box) 1))
      (list (head front)))))

(defun inbox-event (box) (cons :inbox box))
(defun timer-event (deadline) (cons :timer deadline))
(defun exit-event (task) (cons :exit task))

(defun finished? (task)
  (not (or (eq? (engine-state task) :paused)
           (eq? (engine-state task) :blocked))))

(defun %ready? (event now)
  (let ((target (tail event)))
    (ecase (head event)
      (:inbox (or (< 0 (pending-count target)) (inbox-closed? target)))
      (:timer (not (< now target)))
      (:exit (finished? target)))))

(defun %commit-event! (event)
  (let ((target (tail event)))
    (cons event
      (ecase (head event)
        (:inbox (take! target))
        (:timer nil)
        (:exit (list (engine-state target) (engine-value target)))))))

;; Only the winning alternative can consume anything. The event object
;; itself identifies the winner, even for two waits of the same kind.
(defun select-event! (events) (engine-await (cons :select events)))
(defun receive! (box) (tail (select-event! (list (inbox-event box)))))
(defun sleep-until! (deadline) (select-event! (list (timer-event deadline))) nil)
(defun send-message! (box value) (engine-await (list :send box value)))
(defun yield! () (engine-await '(:yield)))

(defun %poll-task! (task now)
  (when (eq? (engine-state task) :blocked)
    (let ((op (engine-value task)) (ticket (engine-ticket task)))
      (when (pair? op)
        (try
          (cond ((eq? (head op) :select)
                 (let ((hit (find (tail op) (fn (event) (%ready? event now)))))
                   (when hit (answer! task ticket (%commit-event! (head hit))))))
                ((eq? (head op) :send)
                 (answer! task ticket (offer! (second op) (third op))))
                ((eq? (head op) :yield) (answer! task ticket nil)))
          (catch (e k) (answer! task ticket e t)))))))

;; Ready FIFO and parked set are disjoint. A task leaves one before
;; entering the other; terminal tasks belong only to their observers.
(defun make-deck (quantum)
  (assert (and (integer? quantum) (< 0 quantum)))
  (vector quantum (make-inbox 1073741823) nil))

(defun %ready-queue (deck) (vector-get deck 1))
(defun parked-tasks (deck) (vector-get deck 2))

(defun spawn! (deck thunk)
  (let ((task (make-engine thunk)))
    (offer! (%ready-queue deck) task)
    task))

(defun %schedule! (deck task)
  (ecase (engine-state task)
    (:paused (offer! (%ready-queue deck) task))
    (:blocked (vector-set! deck 2 (cons task (parked-tasks deck))))
    (:done nil) (:failed nil) (:cancelled nil)))

(defun %wake! (deck now)
  (let ((parked (parked-tasks deck)))
    (vector-set! deck 2 nil)
    (for-each (reverse parked)
      (fn (task)
        (%poll-task! task now)
        (%schedule! deck task)))))

(defun %next-task! (ready)
  (let ((entry (take! ready)))
    (when entry
      (if (finished? (head entry)) (%next-task! ready) (head entry)))))

(defun step-deck! (deck now)
  (when (parked-tasks deck) (%wake! deck now))
  (let ((task (%next-task! (%ready-queue deck))))
    (when task
      (advance! task (vector-get deck 0))
      (%schedule! deck task)
      task)))

(defun pump! (deck now turns)
  (cond ((< turns 1) :limit)
        ((step-deck! deck now) (pump! deck now (- turns 1)))
        ((parked-tasks deck) :blocked)
        (t :done)))

(defun deck-tasks (deck)
  (let ((q (%ready-queue deck)))
    (append (vector-get q 2) (reverse (vector-get q 3))
            (reverse (parked-tasks deck)))))

;; Keep the objects themselves out of the printed view: a task can
;; wait on an owner whose closure refers back to the same task.
(defun %event-view (event)
  (let ((target (tail event)))
    (ecase (head event)
      (:timer (list :timer target))
      (:exit (list :exit (engine-state target)))
      (:inbox (list :inbox (pending-count target) (vector-get target 0)
                    (if (inbox-closed? target) :closed :open))))))

(defun task-view (task)
  (let ((op (engine-value task)))
    (cond ((not (eq? :blocked (engine-state task))) (list (engine-state task)))
          ((%operation? op) (list :blocked (if (vector-get op 2) :claimed :operation)
                                   (vector-get op 1)))
          ((not (pair? op)) '(:blocked :external))
          ((eq? :select (head op)) (cons :blocked (map #'%event-view (tail op))))
          ((eq? :send (head op)) (list :blocked :send (%event-view (inbox-event (second op)))))
          (t (list :blocked (head op))))))

(defun cancel-deck! (deck)
  (for-each (deck-tasks deck) #'cancel-engine!)
  (vector-set! deck 1 (make-inbox 1073741823))
  (vector-set! deck 2 nil))

;; Fixed groups observe all outcomes in input order. A stop only affects
;; this group's own deck. Guest waits have no native resources to drain.
(defun make-group (quantum policy thunks)
  (assert (includes? '(:all :first-success :fail-fast) policy))
  (let ((deck (make-deck quantum)))
    (vector deck policy (map (fn (f) (spawn! deck f)) thunks))))

(defun group-tasks (group) (vector-get group 2))
(defun cancel-group! (group) (cancel-deck! (vector-get group 0)))

(defun step-group! (group now)
  (with-vector-elements group (deck policy tasks)
    (let ((task (step-deck! deck now)))
      (when (and task
                 (or (and (eq? policy :first-success) (eq? (engine-state task) :done))
                     (and (eq? policy :fail-fast) (eq? (engine-state task) :failed))))
        (cancel-deck! deck))
      (cond ((not (some? (fn (x) (not (finished? x))) tasks)) :done)
            (task :running)
            (t :blocked)))))

;; A completed task still uses its admission credit until taken.
(defun make-pool (quantum capacity)
  (vector (make-deck quantum) (make-inbox capacity) capacity))

(defun pool-waits (pool) (parked-tasks (vector-get pool 0)))

(defun submit! (pool thunk)
  (with-vector-elements pool (deck results free)
    (when (< 0 free)
      (vector-set! pool 2 (- free 1))
      (spawn! deck thunk)
      t)))

(defun step-pool! (pool now)
  (let ((task (step-deck! (vector-get pool 0) now)))
    (when (and task (finished? task)) (offer! (vector-get pool 1) task))
    (when task (engine-state task))))

(defun take-result! (pool)
  (let* ((results (vector-get pool 1)) (item (when results (take! results))))
    (when item
      (vector-set! pool 2 (+ 1 (vector-get pool 2)))
      (head item))))

(defun close-pool! (pool)
  (cancel-deck! (vector-get pool 0))
  (vector-set! pool 1 nil)
  (vector-set! pool 2 0))

;; Only this task can invoke the handler. Even if it sleeps or needs
;; many CPU slices, another command cannot enter it until it returns.
;; Keep the recursive call last in a two-expression LET. A singleton
;; body retains its observable DO frame and the reply on every turn.
(defun %serve-inbox (box handler)
  (let ((entry (receive! box)))
    (when entry
      (with-vector-elements (head entry) (message reply)
        (let ((result (try (cons :done (call handler message))
                        (catch (e k) (cons :failed e)))))
          (send-message! reply result))))
    (when entry (%serve-inbox box handler))))

(defun spawn-actor! (deck capacity handler)
  (let ((box (make-inbox capacity)))
    (vector box (spawn! deck (fn () (%serve-inbox box handler))))))

(defun actor-task (actor) (vector-get actor 1))
(defun close-actor! (actor) (close-inbox! (vector-get actor 0)))

(defun ask! (actor message &optional deadline)
  (let* ((reply (make-inbox 1))
         (reader (inbox-event reply))
         (owner (actor-task actor))
         (timeout (when deadline (timer-event deadline)))
         (sent (if (finished? owner) :closed
                 (send-message! (vector-get actor 0) (vector message reply)))))
    (unless (eq? sent :sent) (error sent))
    (let ((result (select-event! (cons reader (cons (exit-event owner) (when timeout (list timeout)))))))
      (when (eq? (head result) timeout) (error :timeout))
      (unless (eq? (head result) reader) (error :closed))
      (let ((packet (second result)))
        (if (eq? (head packet) :failed)
            (send-or-invoke 'error (tail packet) #'unhandled-error)
          (tail packet))))))
