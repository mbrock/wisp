;;; Behavioral rules run to a common decision point. A CPU slice is
;;; invisible to the game. Only sync! declares offers and vetoes.

;; The immutable-by-convention view is separate from the answer slot.
(defun make-panel () (vector nil nil))
(defun current-question (panel) (vector-get panel 0))
(defun question-view (question) (head question))

(defun reply! (panel question value)
  (when (and question (eq? question (current-question panel))
             (not (vector-get panel 1)))
    (vector-set! panel 1 (list value))
    t))

;; At a decision point: immediate posts, interests, vetoes, optional
;; producer, priority, and optionally the panel holding a human offer.
(defun sync! (posts waits vetoes &optional producer priority)
  (engine-await (vector posts waits vetoes
                  (when producer (make-engine producer)) (or priority 0) nil nil :point)))

(defun present! (panel view &optional waits)
  (assert (and (vector? panel) (eq? 2 (vector-length panel))))
  (engine-await (vector nil waits nil nil 0 panel (list view) :point)))

(defun %point? (point)
  (and (vector? point) (eq? 8 (vector-length point))
       (eq? :point (vector-get point 7))))

(defun make-game (quantum rules)
  (assert (and (integer? quantum) (< 0 quantum)))
  (vector quantum (map #'make-engine rules) :running nil))

(defun game-rules (game) (vector-get game 1))
(defun game-state (game) (vector-get game 2))
(defun game-value (game) (vector-get game 3))

(defun %game-state! (game state value)
  (vector-set! game 3 value)
  (vector-set! game 2 state))

(defun %withdraw! (rule)
  (when (and (eq? :blocked (engine-state rule)) (%point? (engine-value rule)))
    (with-vector-elements (engine-value rule) (posts waits vetoes producer priority panel question)
      (when producer (cancel-engine! producer))
      (when (and panel (eq? (current-question panel) question))
        (vector-set! panel 0 nil)
        (vector-set! panel 1 nil)))))

(defun cancel-game! (game)
  (when (includes? '(:running :blocked :chosen) (game-state game))
    (for-each (game-rules game)
      (fn (rule) (%withdraw! rule) (cancel-engine! rule)))
    (%game-state! game :cancelled nil)))

(defun %offers (point)
  (with-vector-elements point (posts waits vetoes producer priority panel)
    (cond (panel (vector-get panel 1))
          ((and producer (eq? :done (engine-state producer)))
           (append posts (list (engine-value producer))))
          (t posts))))

(defun rule-producer (rule)
  (when (and (eq? :blocked (engine-state rule)) (%point? (engine-value rule)))
    (vector-get (engine-value rule) 3)))

(defun game-view (game)
  (map (fn (rule)
         (let ((point (engine-value rule)))
           (if (and (eq? :blocked (engine-state rule)) (%point? point))
               (with-vector-elements point (posts waits vetoes producer priority panel question)
                 (append (list :offers (%offers point) :waits waits :vetoes vetoes :priority priority)
                         (when producer (list :producer (task-view producer)))
                         (when panel (list :question (question-view question)))))
             (task-view rule))))
       (game-rules game)))

(defun %choose (rules)
  (let ((winner nil) (best nil))
    (for-each rules
      (fn (rule)
        (let* ((point (engine-value rule)) (priority (vector-get point 4)))
          (when (or (not winner) (< best priority))
            (let ((hit (find (%offers point)
                         (fn (event)
                           (not (some? (fn (r) (includes? (vector-get (engine-value r) 2) event))
                                       rules))))))
              (when hit (set! winner hit) (set! best priority)))))))
    winner))

(defun %broadcast! (game rules event)
  ;; Freeze the audience and retire every interrupted producer before
  ;; making any participant runnable. Unrelated offers remain live.
  (let ((audience (filter rules
                    (fn (rule)
                      (let ((point (engine-value rule)))
                        (or (includes? (%offers point) event)
                            (includes? (vector-get point 1) event)))))))
    (for-each audience #'%withdraw!)
    (for-each audience (fn (r) (answer! r (engine-ticket r) event)))
    (%game-state! game :chosen event)))

(defun %check-rule (task)
  (when (eq? :failed (engine-state task)) (error :rule-failed (engine-value task))))

(defun %decide! (game rules now)
  (let ((running nil) (pending nil))
    (for-each rules
      (fn (rule)
        (with-vector-elements (engine-value rule) (posts waits vetoes work priority panel question)
          (when panel
            (cond ((not (current-question panel)) (vector-set! panel 0 question))
                  ((not (eq? (current-question panel) question)) (error :panel-busy)))
            (unless (vector-get panel 1) (set! pending t)))
          (when work
            (%poll-task! work now)
            (advance! work (vector-get game 0))
            (%check-rule work)
            (unless (finished? work) (set! pending t))))))
    ;; Poll newly parked operations before reporting that the driver
    ;; needs outside input. A successful send leaves its sender runnable.
    (for-each rules
      (fn (rule)
        (let ((work (vector-get (engine-value rule) 3)))
          (when work
            (%poll-task! work now)
            (when (eq? :paused (engine-state work)) (set! running t))))))
    (let ((choice (%choose rules)))
      (cond (choice (%broadcast! game rules (head choice)))
            (running (%game-state! game :running nil))
            (pending (%game-state! game :blocked nil))
            (t (do (for-each rules #'%withdraw!) (%game-state! game :stalled nil)))))))

(defun step-game! (game now)
  (if (includes? '(:done :failed :cancelled :stalled) (game-state game)) (game-state game)
    (try
      (let ((rules (game-rules game)))
        (for-each rules
          (fn (rule)
            (advance! rule (vector-get game 0))
            (%check-rule rule)
            (when (and (eq? :blocked (engine-state rule)) (not (%point? (engine-value rule))))
              (error :expected-sync))))
        (let ((live (filter rules (fn (r) (not (finished? r))))))
          (cond ((nil? live) (%game-state! game :done nil))
                ((some? (fn (r) (eq? :paused (engine-state r))) live)
                 (%game-state! game :running nil))
                (t (%decide! game live now)))))
      (catch (e k)
        (cancel-game! game)
        (%game-state! game :failed e)))))
