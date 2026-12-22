;;; * HTTP serving via Deno

(defvar <url> (js-get *window* "URL"))
(defvar <response> (js-get *window* "Response"))
(defvar <headers> (js-get *window* "Headers"))

(defvar +liberal-cors-headers+
  '("Access-Control-Allow-Origin" "*"
    "Access-Control-Allow-Methods" "POST, GET, OPTIONS"
    "Access-Control-Allow-Credentials" "true"
    "Access-Control-Allow-Headers" "Content-Type, Authorization"))

(defun response (status headers &optional body)
  (vector status (apply #'js-object headers) body))

(defun request-handler (handler)
  (callback (request)
    (async
     (fn ()
       (binding ((*request* request)
                 (*response* (vector 200 (new <headers>) nil)))
         (try
           (call-with-prompt :respond
             (fn () (call handler))
             (fn (value continuation)
               (set! *response* value)))
           (catch (condition continuation)
             (print `(http-condition ,condition))
             (set! *response*
                   (vector 500 (new <headers>)
                           "Internal Server Error"))))
         (if (eq? 'external (type-of *response*))
             *response*
           (new <response> (vector-get *response* 2)
                (js-object
                 "status" (vector-get *response* 0)
                 "headers" (vector-get *response* 1)))))))))

(defun serve-http (port handler)
  (returning
      (js-call <deno> "serve"
        (js-object "port" port)
        (request-handler handler))
    (print `(http server port ,port))))

(defun serve (port cert-file key-file handler)
  (async
   (fn ()
     (returning
         (js-call <deno> "serve"
           (js-object "port" port
                      "cert" (read-text-file cert-file)
                      "key" (read-text-file key-file))
           (request-handler handler))
       (print `(https server port ,port))))))

(defun request-header (header)
  (js-call (js-get *request* "headers") "get" header))

(defun request-text ()
  (await (js-call *request* "text")))

(defun bearer-token (authorization)
  (let ((parts (split-string authorization " ")))
    (if (eq? 2 (length parts))
        (second parts)
      nil)))

(defun authentication-error! ()
  (send! :respond (response 401 () "Unauthorized\n")))

(defun request-path () (js-get (request-url) "pathname"))

(defun drop-path-prefix (n)
  (string-append "/"
                 (join-strings
                  "/"
                  (drop n (tail (split-string
                                 (js-get (request-url) "pathname")
                                 "/"))))))

(defun request-url ()
  (new <url> (js-get *request* "url")))

(defun request-query-string ()
  (string-drop 1 (js-get (request-url) "search")))

(defun request-method ()
  (js-get *request* "method"))

(defun post-request? ()
  (equal? (request-method) "POST"))

(defun add-header! (key value)
  (js-call (response-headers) "append" key value))

(defun drop (n xs)
  (if (eq? n 0)
      xs
    (drop (- n 1) (tail xs))))

(defun cgi-read-headers! (reader)
  (let ((line (await (js-call reader "readString" "\n"))))
    (when (> (string-length line) 2)
      (let* ((parts (split-string line ": "))
             (header (head parts))
             (value
               (string-slice (second parts)
                             0
                             (- (string-length (second parts)) 2))))
        (add-header! header value)
        (cgi-read-headers! reader)))))

(defun cgi-headers (path-prefix-drop-count)
  (append
   (list "REQUEST_METHOD" (request-method)
         "QUERY_STRING" (if (post-request?) ""
                          (request-query-string))
         "PATH_INFO" (drop-path-prefix path-prefix-drop-count))
   (apply #'append
          (map (fn (entry)
                 (list (cgi-fix-header-name
                        (string-append
                         "HTTP_"
                         (string-to-uppercase
                          (join-strings
                           "_"
                           (split-string (vector-get entry 0) "-")))))
                       (vector-get entry 1)))
               (iterator-values (js-call (request-headers) "entries"))))))

(defun pipe-stream! (src dst)
  (js-call src "pipeTo" dst))

(defun request-headers ()
  (js-get *request* "headers"))

(defun request-body ()
  (js-get *request* "body"))

(defun process-stdin (process)
  (js-get* process '("stdin" "writable")))

(defun reader-stream (reader)
  (js-call <conversion> "readableStreamFromReader" reader))

(defun cgi (path-drop-count cmd)
  (let* ((cgi-env (append (cgi-headers path-drop-count) *env*))
         (process (js-call <deno> "run"
                    (js-object "cwd" *cwd*
                               "env" (apply #'js-object cgi-env)
                               "cmd" (vector-from-list cmd)
                               "stdin" (if (post-request?) "piped" "null")
                               "stdout" "piped")))
         (stdout-reader (new <buffered-reader> (js-get process "stdout"))))
    (when (post-request?)
      (pipe-stream! (request-body)
                    (process-stdin process)))
    (cgi-read-headers! stdout-reader)
    (set-response-body! (reader-stream stdout-reader))))

(defun response-headers ()
  (vector-get *response* 1))

(defun add-cors-headers! ()
  (let ((headers (response-headers)))
    (do (add-header! "Access-Control-Allow-Origin" "*")
        (add-header! "Access-Control-Allow-Credentials" "true"))))

(defun iterator-values (it &optional acc)
  (let ((next (js-call it "next")))
    (if (js-get next "done")
        (reverse acc)
      (iterator-values it (cons (js-get next "value") acc)))))

(defun cgi-fix-header-name (name)
  (cond
    ((equal? name "HTTP_CONTENT_TYPE")
     "CONTENT_TYPE")
    ((equal? name "HTTP_CONTENT_LENGTH")
     "CONTENT_LENGTH")
    (t name)))
