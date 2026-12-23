;;; One driver owns a deck and its inboxes. Tasks ask the driver to
;;; transfer values. Never run a reader inline in the writer's turn.

;; Two-stack FIFO: the back stack is in reverse order.
(deflayout fifo capacity size front back closed)

(defun make-inbox (capacity)
  (assert (and (integer? capacity) (< 0 capacity)))
  (make-fifo capacity 0 nil nil nil))

(defun pending-count (box) (fifo-size box))
(defun inbox-closed? (box) (fifo-closed box))
(defun close-inbox! (box) (setf (fifo-closed box) t))

(defun offer! (box value)
  (cond ((inbox-closed? box) :closed)
        ((eq? (pending-count box) (fifo-capacity box)) :full)
        (t (do (push! value (fifo-back box))
               (inc! (fifo-size box))
               :sent))))

;; A one-element list distinguishes a message containing NIL from EOF.
(defun take! (box)
  (when (< 0 (pending-count box))
    (unless (fifo-front box)
      (setf (fifo-front box) (reverse (fifo-back box)))
      (setf (fifo-back box) nil))
    (let ((front (fifo-front box)))
      (setf (fifo-front box) (tail front))
      (dec! (fifo-size box))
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
(deflayout scheduler quantum ready parked)

(defun make-deck (quantum)
  (assert (and (integer? quantum) (< 0 quantum)))
  (make-scheduler quantum (make-inbox 1073741823) nil))

(defun parked-tasks (deck) (scheduler-parked deck))

(defun spawn! (deck thunk)
  (let ((task (make-engine thunk)))
    (offer! (scheduler-ready deck) task)
    task))

(defun %schedule! (deck task)
  (ecase (engine-state task)
    (:paused (offer! (scheduler-ready deck) task))
    (:blocked (push! task (scheduler-parked deck)))
    (:done nil) (:failed nil) (:cancelled nil)))

(defun %wake! (deck now)
  (let ((parked (parked-tasks deck)))
    (setf (scheduler-parked deck) nil)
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
  (let ((task (%next-task! (scheduler-ready deck))))
    (when task
      (advance! task (scheduler-quantum deck))
      (%schedule! deck task)
      task)))

(defun pump! (deck now turns)
  (cond ((< turns 1) :limit)
        ((step-deck! deck now) (pump! deck now (- turns 1)))
        ((parked-tasks deck) :blocked)
        (t :done)))

(defun deck-tasks (deck)
  (let ((q (scheduler-ready deck)))
    (append (fifo-front q) (reverse (fifo-back q))
            (reverse (parked-tasks deck)))))

;; Keep the objects themselves out of the printed view: a task can
;; wait on an owner whose closure refers back to the same task.
(defun %event-view (event)
  (let ((target (tail event)))
    (ecase (head event)
      (:timer (list :timer target))
      (:exit (list :exit (engine-state target)))
      (:inbox (list :inbox (pending-count target) (fifo-capacity target)
                    (if (inbox-closed? target) :closed :open))))))

(defun task-view (task)
  (let ((op (engine-value task)))
    (cond ((not (eq? :blocked (engine-state task))) (list (engine-state task)))
          ((%operation? op) (list :blocked (if (operation-claimed op) :claimed :operation)
                                   (operation-payload op)))
          ((not (pair? op)) '(:blocked :external))
          ((eq? :select (head op)) (cons :blocked (map #'%event-view (tail op))))
          ((eq? :send (head op)) (list :blocked :send (%event-view (inbox-event (second op)))))
          (t (list :blocked (head op))))))

(defun cancel-deck! (deck)
  (for-each (deck-tasks deck) #'cancel-engine!)
  (setf (scheduler-ready deck) (make-inbox 1073741823))
  (setf (scheduler-parked deck) nil))

;; Fixed groups observe all outcomes in input order. A stop only affects
;; this group's own deck. Guest waits have no native resources to drain.
(deflayout task-group deck policy tasks)

(defun make-group (quantum policy thunks)
  (assert (includes? '(:all :first-success :fail-fast) policy))
  (let ((deck (make-deck quantum)))
    (make-task-group deck policy (map (fn (f) (spawn! deck f)) thunks))))

(defun group-tasks (group) (task-group-tasks group))
(defun cancel-group! (group) (cancel-deck! (task-group-deck group)))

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
(deflayout work-pool deck results free)

(defun make-pool (quantum capacity)
  (make-work-pool (make-deck quantum) (make-inbox capacity) capacity))

(defun pool-waits (pool) (parked-tasks (work-pool-deck pool)))

(defun submit! (pool thunk)
  (when (< 0 (work-pool-free pool))
    (dec! (work-pool-free pool))
    (spawn! (work-pool-deck pool) thunk)
    t))

(defun step-pool! (pool now)
  (let ((task (step-deck! (work-pool-deck pool) now)))
    (when (and task (finished? task)) (offer! (work-pool-results pool) task))
    (when task (engine-state task))))

(defun take-result! (pool)
  (let* ((results (work-pool-results pool)) (item (when results (take! results))))
    (when item
      (inc! (work-pool-free pool))
      (head item))))

(defun close-pool! (pool)
  (cancel-deck! (work-pool-deck pool))
  (setf (work-pool-results pool) nil)
  (setf (work-pool-free pool) 0))

;; Only this task can invoke the handler. Even if it sleeps or needs
;; many CPU slices, another command cannot enter it until it returns.
(defun %serve-inbox (box handler)
  (iterate next ()
    (when-present (entry (receive! box))
      (with-vector-elements entry (message reply)
        (let ((result (try (cons :done (call handler message))
                        (catch (e k) (cons :failed e)))))
          (send-message! reply result)))
      (call next))))

(deflayout actor-ref inbox task)

(defun spawn-actor! (deck capacity handler)
  (let ((box (make-inbox capacity)))
    (make-actor-ref box (spawn! deck (fn () (%serve-inbox box handler))))))

(defun actor-task (actor) (actor-ref-task actor))
(defun close-actor! (actor) (close-inbox! (actor-ref-inbox actor)))

(defun ask! (actor message &optional deadline)
  (let* ((reply (make-inbox 1))
         (reader (inbox-event reply))
         (owner (actor-task actor))
         (timeout (when deadline (timer-event deadline)))
         (sent (if (finished? owner) :closed
                 (send-message! (actor-ref-inbox actor) (vector message reply)))))
    (unless (eq? sent :sent) (error sent))
    (let ((result (select-event! (cons reader (cons (exit-event owner) (when timeout (list timeout)))))))
      (when (eq? (head result) timeout) (error :timeout))
      (unless (eq? (head result) reader) (error :closed))
      (let ((packet (second result)))
        (if (eq? (head packet) :failed)
            (send-or-invoke 'error (tail packet) #'unhandled-error)
          (tail packet))))))
