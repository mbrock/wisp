(defparameter *request* nil)
(defparameter *response* nil)

(defun set-response-status! (status)
  (vector-set! *response* 0 status))

(defun set-response-body! (body)
  (vector-set! *response* 2 body))

(defun string-drop (n s)
  (string-slice s n (string-length s)))

(defun %request-parts (method path)
  (cons method (split-string (string-drop 1 path) "/")))

(defun parse-request ()
  (%request-parts (request-method) (request-path)))

(defvar *routes* nil)

;; Index only adjacent literals of the same method. A symbolic pattern
;; between two literals must still get its turn, even after a live edit.
;; Each bucket holds (byte-length (pathname handler) ...) newest first.
(defun %index-path (buckets size entry)
  (cond ((nil? buckets) (list (list size entry)))
        ((eq? size (head (head buckets)))
         (cons (cons size (cons entry (tail (head buckets)))) (tail buckets)))
        (t (cons (head buckets) (%index-path (tail buckets) size entry)))))

(defun %literal-route? (pattern)
  (and (string? (head pattern)) (tail pattern)
       (not (some? (fn (part) (or (not (string? part)) (string-search part "/")))
                   (tail pattern)))))

(defun install-route (pattern handler)
  (if (%literal-route? pattern)
      (let* ((method (head pattern))
             (path (string-append "/" (join-strings "/" (tail pattern))))
             (extend (equal? method (head (head *routes*))))
             (buckets (if extend (tail (head *routes*)) nil))
             (index (%index-path buckets (string-length path) (list path handler))))
        (set! *routes* (cons (cons method index) (if extend (tail *routes*) *routes*))))
      (set! *routes* (cons (list pattern handler) *routes*))))

(defmacro defroute (pattern &rest body)
  `(install-route ',pattern (fn (,@(filter pattern #'symbol?))
                              ,(prognify body))))

(defun match-route (pattern parts acc)
  (if (and (nil? pattern) (nil? parts))
      (reverse acc)
    (let ((a-head (head pattern))
          (b-head (head parts))
          (a-tail (tail pattern))
          (b-tail (tail parts)))
      (cond
        ((not (eq? (nil? a-tail) (nil? b-tail)))
         (send! 'route-mismatch (list pattern parts acc)))
        ((equal? a-head b-head)
         (match-route a-tail b-tail acc))
        ((and (symbol? a-head) (string? b-head))
         (match-route a-tail b-tail (cons b-head acc)))
        (t
         (send! 'route-mismatch (list pattern parts acc)))))))

;; The prompt closes over parameters, so the VM can run the
;; whole mismatch path without publishing a LET environment.
(defun %try-route (pattern handler parts)
  (handle
      (send! :respond
        (returning *response*
          (if parts (apply handler (match-route pattern parts ()))
              (call handler))))
    (route-mismatch (v k) nil)))

(defun %path-bucket (buckets size)
  (cond ((nil? buckets) nil)
        ((eq? size (head (head buckets))) (tail (head buckets)))
        (t (%path-bucket (tail buckets) size))))

(defun %try-literals (entries path)
  (when entries
    (when (string-equal? path (head (head entries)))
      ;; Even an exact handler can decline a request via ROUTE-MISMATCH.
      (%try-route nil (second (head entries)) nil))
    (%try-literals (tail entries) path)))

(defun %dispatch (routes method path parts)
  (when routes
    (let* ((route (head routes))
           (key (head route))
           (literal (string? key))
           (parsed (if literal parts (or parts (%request-parts method path)))))
      (if literal
          (when (string-equal? method key)
            (%try-literals (%path-bucket (tail route) (string-length path)) path))
          (%try-route key (second route) parsed))
      (%dispatch (tail routes) method path parsed))))

(defun route-request ()
  (%dispatch *routes* (request-method) (request-path) nil)
  (send! :respond (response 404 nil "no route")))

(defun request-accept-types ()
  (split-string (or (request-header "accept") "text/plain") ", "))

(defun request-accepts? (type)
  (includes? (request-accept-types) type))
