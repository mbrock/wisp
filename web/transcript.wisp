;;; A transcript is part of the image. Only the deck driver edits its records.
;;; Engines carry a place across waits, never a DOM node or a browser callback.

(defparameter *place* nil)
(defvar *output-tag* (fresh-symbol!))

(defun %emit (kind label &optional detail value)
  (assert (and *place* (string? label)))
  (perform! (cons *output-tag* (vector *place* kind label detail value))))

(defun text (s) (%emit "text" s) nil)

(defmacro with-section (title &rest body)
  `(%at-place (%emit "section" ,title) (fn () ,@body)))

(defun live! (name value)
  (%emit "live" name (describe-value value))
  value)

(defun present (object &optional type)
  (let ((name (or type (type-of object))))
    (assert (symbol? name))
    (%emit "value" (describe-value object) (describe-value name) (cons name object))
    object))

(defun spawn-view! (title thunk) (%emit "spawn" title nil thunk))
(defun wait-for-button (label) (%emit "button" label))
(defun read-string (label) (%emit "input" label))

(defun pause-ms (delay)
  (assert (and (integer? delay) (not (< delay 0))))
  (sleep-until! (+ (%emit "clock" "") delay)))

(defun %read-source (source)
  (let ((forms (try (read-many-from-string source) (catch (e k) nil))))
    (if forms (eval (cons 'do forms)) (error :unreadable-input source))))

;; Answers are themselves computations. An error in a supplied expression
;; opens a child debugger; the parent continuation stays on the stack.
(defun %attend (body)
  (try (call body)
    (catch (problem resume)
      (let* ((context (try (describe-value (show-ktx resume))
                        (catch (e k) "Context unavailable")))
             (place (%emit "condition" (describe-value problem) context))
             (answer (%at-place place (fn () (%ask-value "restart" "Supply a value" nil)))))
        (if (eq? :retry (head answer))
            (%attend body)
          (%attend (fn () (call resume (second answer)))))))))

(defun %ask-value (kind label type)
  (let* ((reply (%emit kind label (when type (describe-value type)) type))
         (action (head reply)))
    (if (eq? action :source)
        (let ((value (%attend (fn () (%read-source (second reply))))))
          (if (or (not type) (eq? (type-of value) type))
              (list :value value)
            (do (text (string-append "Expected " (describe-value type)
                        ", got " (describe-value (type-of value)) "."))
                (%ask-value kind label type))))
      reply)))

(defun accept (type label)
  (assert (symbol? type))
  (second (%ask-value "accept" label type)))

(defun %output (request resume raise)
  (text (apply #'string-append (tail request)))
  (call resume nil))

(defun %input (request resume raise)
  (call resume
    (ecase (head request)
      (read-line (read-string "Read line"))
      (read (list (read-from-string (read-string "Read a Lisp form")))))))

;; A section supplies a destination, not a policy. Keep the innermost
;; destination while asking any enclosing handlers before showing buttons.
(defun %place-decision (request resume raise)
  (let ((end (head (last request))))
    (call resume (send! :decision
      (if (and (pair? end) (eq? (head end) *output-tag*)) request
        (append request (list (cons *output-tag* *place*))))))))

(defun %transcript-decision (request resume raise)
  (binding ((*place* (tail (head (last request)))))
    (let* ((q (head request))
           (key (%emit "decision" (if (string? q) q (describe-value q))
                        (vector-from-list (decision-presentations request)))))
      (call resume (decision-pick request key)))))

;; Install the stream handlers inside the binding. A handler outside it
;; would see its caller's place when PRINT suspends a nested section.
(defun %at-place (place thunk)
  (binding ((*place* place))
    (with-handlers ((:stdout #'%output) (:stdin #'%input) (:decision #'%place-decision))
      (call thunk))))

(defun %conversation (place thunk)
  (fn () (call-with-effect-handler :decision
           (fn () (%at-place place (fn () (%attend thunk)))) #'%transcript-decision)))

;;; Records are newest first. A view is [id parent kind label detail]; its
;;; private payload (engine, operation claim or live object) never leaves Lisp.
(defvar *transcript* nil)
(defvar *transcript-deck* (make-deck 2048))
(defvar *next-record* 0)
(defvar *changed* nil)

(deflayout entry view data owner family)
(deflayout view id parent kind label detail)
(deflayout family live)

(defun %id (entry) (view-id (entry-view entry)))
(defun %parent (entry) (view-parent (entry-view entry)))
(defun %kind (entry) (view-kind (entry-view entry)))
(defun %label (entry) (view-label (entry-view entry)))

(defun %lookup (id)
  (head (find *transcript* (fn (entry) (eq? id (%id entry))))))

;; A submission and all its descendants share one live process count.
;; A child can outlive the process that printed its enclosing section.
(defun %record (parent kind label detail value)
  (inc! *next-record*)
  (let* ((owner (when parent (%lookup parent)))
         (family (if owner (entry-family owner) (make-family 0)))
         (entry (make-entry (make-view *next-record* parent kind label detail) value owner family)))
    (push! entry *transcript*)
    (set! *changed* t)
    entry))

(defun %update (entry kind label detail value)
  (setf (entry-view entry) (make-view (%id entry) (%parent entry) kind label detail))
  (setf (entry-data entry) value)
  (set! *changed* t))

(defun %start (parent title thunk)
  (let ((entry (%record parent "process" title "running" nil)))
    (inc! (family-live (entry-family entry)))
    (setf (entry-data entry) (spawn! *transcript-deck* (%conversation (%id entry) thunk)))
    (%id entry)))

(defun %end-process (entry state)
  (dec! (family-live (entry-family entry)))
  (%update entry "process" (%label entry) state nil))

(defun %submit (source)
  (%start nil source (fn () (%read-source source))))

(defun %question? (kind)
  (includes? '("input" "button" "accept" "restart" "decision") kind))

(defun %live (parent label detail)
  (let ((slot (find *transcript*
                (fn (e) (and (eq? parent (%parent e))
                             (equal? "live" (%kind e))
                             (equal? label (%label e)))))))
    (if slot (%update (head slot) "live" label detail nil)
      (%record parent "live" label detail nil))
    nil))

(defun %publish (claim now)
  (let ((request (operation-request claim)))
    (if (not (and (pair? request) (eq? (head request) *output-tag*)))
        (complete-operation! claim :unknown-operation t)
      (with-vector-elements (tail request) (parent name label detail value)
        (if (%question? name)
            (%record parent name label detail (cons value claim))
          (complete-operation! claim
            (cond ((equal? name "clock") now)
                  ((equal? name "spawn") (%start parent label value))
                  ((equal? name "live") (%live parent label detail))
                  (t (%id (%record parent name label detail value))))))))))

;; Each wait has its own record, even when the next prompt is identical.
;; Validate both the question and the selected presentation at delivery.
(defun %reply (entry action input)
  (with-vector-elements (entry-view entry) (id parent kind label type)
    (let* ((restart (equal? kind "restart"))
           (picker (or restart (equal? kind "accept")))
           (record (when (and picker (equal? action "pick")) (%lookup input)))
           (option (when (and (equal? kind "decision") (equal? action "decide"))
                     (find (list-from-vector type) (fn (p) (eq? (vector-get p 0) input)))))
           (reply
             (cond (option input)
                   ((and record (includes? '("value" "result") (%kind record))
                         (or restart (eq? (head (entry-data entry)) (head (entry-data record)))))
                    (list :value (tail (entry-data record))))
                   ((and picker (equal? action "source")) (list :source input))
                   ((and restart (equal? action "retry")) (list :retry))
                   ((and (equal? kind "button") (equal? action "click")) t)
                   ((and (equal? kind "input") (equal? action "input")) input))))
      (when (and reply (complete-operation! (tail (entry-data entry)) reply))
        (%update entry "answer" label
          (cond (option (vector-get (head option) 1))
                (record (%label record))
                ((equal? action "retry") "Retry")
                ((equal? action "click") nil)
                (t input)) nil)))))

(defun %under? (entry root)
  (or (eq? entry root) (and (entry-owner entry) (%under? (entry-owner entry) root))))

(defun %stop (root)
  (for-each *transcript*
    (fn (e)
      (when (%under? e root)
        (cond ((and (equal? (%kind e) "process") (entry-data e))
               (cancel-engine! (entry-data e)) (%end-process e "stopped"))
              ((%question? (%kind e))
               (%update e "answer" (%label e) "Cancelled" nil)))))))

(defun %clear-finished ()
  (set! *transcript* (filter *transcript* (fn (e) (< 0 (family-live (entry-family e))))))
  (set! *changed* t))

(defun %finish-process (task)
  (let* ((entry (head (find *transcript*
                        (fn (e) (and (equal? (%kind e) "process") (eq? (entry-data e) task))))))
         (value (engine-value task)) (ok (eq? :done (engine-state task))))
    (%end-process entry (if ok "done" "failed"))
    (%record (%id entry) (if ok "result" "failure")
      (describe-value value) (describe-value (type-of value))
      (when ok (cons (type-of value) value)))))

(defun %turns (now fuel)
  (if (eq? fuel 0) 0
    (let ((task (step-deck! *transcript-deck* now)))
      (if task
          (do
            (if (finished? task) (%finish-process task)
              (let ((claim (claim-operation! task)))
                (when claim (%publish claim now))))
            (%turns now (- fuel 1)))
        (when (some? (fn (e) (not (%operation? (engine-value e))))
                     (parked-tasks *transcript-deck*)) 16)))))

(defun transcript-turn (event)
  (with-vector-elements event (now action id input)
    (let ((entry (when id (%lookup id))))
      (cond ((equal? action "run") (%submit input))
            ((equal? action "clear") (%clear-finished))
            ((equal? action "view") (set! *changed* t))
            ((and entry (equal? action "stop") (equal? (%kind entry) "process")) (%stop entry))
            ((and entry (%question? (%kind entry))) (%reply entry action input))))
    (let ((delay (%turns now 12)))
      (vector delay
        (when *changed*
          (set! *changed* nil)
          (vector-from-list (map (fn (e) (entry-view e)) (reverse *transcript*))))))))
