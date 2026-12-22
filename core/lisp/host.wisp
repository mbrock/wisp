;;; Buffered HTTP adapter. The transport never calls into a suspended heap.
(defparameter *assets* nil)
(defparameter *timer* nil)

(defun request-method () (vector-get *request* 0))
(defun request-path () (vector-get *request* 1))
(defun request-query-string () (vector-get *request* 2))
(defun request-headers () (vector-get *request* 3))
(defun request-body () (vector-get *request* 4))
(defun request-text () (request-body))

(defun request-header (key)
  (let* ((name (string-to-uppercase key))
         (entry (find (request-headers)
                  (fn (pair) (string-equal? (head pair) name)))))
    (tail (head entry))))

(defun response (status headers &optional body)
  (vector status headers body))

(defun add-header! (name value)
  (vector-set! *response* 1
    (append (vector-get *response* 1) (list name value))))

(defun sleep-ms (ms)
  (send! :host (vector :sleep *timer* ms)))

(defun asset-bytes (assets name)
  (send! :host (vector :read-asset assets name)))

(defun serve-file (path type)
  (add-header! "content-type" type)
  (add-header! "cache-control" "no-store")
  (set-response-body! (asset-bytes *assets* path)))

(defun %park (operation resume raise)
  (vector :wait operation resume raise))

(defun %serve-request (request token assets)
  (call-with-effect-handler :host
    (fn ()
      (binding ((*request* request) (*response* (response 200 nil))
                (*timer* token) (*assets* assets))
        (vector :done token
          (try
            (handle (route-request) (:respond (v k) v))
            (catch (e k) (response 500 nil "Internal Server Error"))))))
    #'%park))
