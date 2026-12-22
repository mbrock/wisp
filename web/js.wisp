(defvar *window* (js-global-this))
(defvar *wisp* (js-get *window* "wisp"))
(defvar *document* (js-get *window* "document"))
(defvar *console* (js-get *window* "console"))
(defvar <promise> (js-get *window* "Promise"))

(defmacro callback (args &rest body)
  `(make-pinned-value
    (fn ,args ,@body)))

(defun make-callback (symbol)
  (callback (&rest args)
    (apply (symbol-function symbol) args)))

;; A socket owns its listeners until close, even if it never opened.
(defun install-socket-handlers! (socket open message close)
  (let ((opened (make-pinned-value open))
        (received (make-pinned-value message))
        (closed nil))
    (set! closed
      (callback (event)
        (js-set! socket "onopen" nil)
        (js-set! socket "onmessage" nil)
        (js-set! socket "onclose" nil)
        (release-pinned-value! opened)
        (release-pinned-value! received)
        (release-pinned-value! closed)
        (call close event)))
    (js-set! socket "onopen" opened)
    (js-set! socket "onmessage" received)
    (js-set! socket "onclose" closed)))

(defun js-get* (object indices)
  (if (nil? indices)
      object
    (js-get* (js-get object (head indices))
             (tail indices))))

(defun new (constructor &rest args)
  (apply #'js-new (cons constructor args)))

(defun query-selector (selector &optional root)
  (js-call (or root *document*) "querySelector" selector))

(defun query-selector-all (selector &optional root)
  (print `(query-selector-all ,selector ,root))
  (js-call (or root *document*) "querySelectorAll" selector))

(defun promise? (x)
  (if (and (eq? 'external (type-of x))
           (js-get x "then"))
      t
    nil))

(defun log (x)
  (js-call *console* "log" X))

(defun alert (x)
  (js-call *window* "alert" x))

(defun yes-or-no? (x)
  (js-call *window* "prompt" x))

(defun json (str)
  (js-call (js-get *window* "JSON") "parse" str))

;; Promise runs its executor synchronously. The resolver can outlive it.
(defun make-promise (executor)
  (let ((pin (make-pinned-value executor)))
    (returning (new <promise> pin)
      (release-pinned-value! pin))))

(defun js-then (p f)
  (if (promise? p)
      (js-call *wisp* "thenOnce" p (make-pinned-value f))
    (call f p)))

(defun js-catch (p f)
  (if (promise? p)
      (js-call *wisp* "catchOnce" p (make-pinned-value f))
    p))

(defun async (f)
  (call-with-effect-handler :async f
    (fn (v resume raise)
      (js-catch
          (js-then v
            resume)
        (fn (e)
          (log e)
          (call raise e))))))

(defun await (x)
  (send! :async x))

(defmacro fetch (url &rest opts)
  `(await (js-call *window* "fetch" ,url (js-object ,@opts))))

(defun response-text (x)
  (await (js-call x "text")))

(defun sleep (secs)
  (await (make-promise
          (fn (resolve)
            (js-call *window* "setTimeout" resolve (* 1000 secs))))))
