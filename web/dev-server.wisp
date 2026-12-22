;;; * Local Wisp development server

(load "http.wisp")

(defvar *dev-browsers* nil)
(defvar *dev-replies* nil)

(defun serve-file (path type)
  (add-header! "content-type" type)
  (add-header! "cache-control" "no-store")
  (set-response-body! (await (js-call <deno> "readFile" path))))

(defun forget-dev-browser! (socket)
  (set! *dev-browsers* (remove *dev-browsers* socket))
  (print `(browser disconnected
           ,(length *dev-browsers*) connected)))

(defun accept-dev-browser! ()
  (let* ((upgrade
           (js-call <deno> "upgradeWebSocket" *request*))
         (socket (js-get upgrade "socket")))
    (do
      (install-socket-handlers! socket
        (fn (event)
          (set! *dev-browsers*
                (cons socket *dev-browsers*))
          (print `(browser connected
                   ,(length *dev-browsers*) connected))
          nil)
        (fn (event)
          (set! *dev-replies*
                (cons (js-get event "data")
                      *dev-replies*))
          nil)
        (fn (event)
          (forget-dev-browser! socket)
          nil))
      (send! :respond (js-get upgrade "response")))))

(defun send-to-dev-browsers! (source)
  (if (nil? *dev-browsers*)
      (do
        (set-response-status! 503)
        (set-response-body! "no browser connected\n"))
    (do
      (for-each *dev-browsers*
        (fn (socket)
          (js-call socket "send" source)))
      (set-response-status! 202)
      (set-response-body!
       (string-append
        "sent to "
        (print-to-string (length *dev-browsers*))
        " browser(s)\n")))))

(defun drain-dev-replies! ()
  (let ((replies (reverse *dev-replies*)))
    (do
      (set! *dev-replies* nil)
      (add-header! "content-type" "application/wisp")
      (add-header! "cache-control" "no-store")
      (set-response-body!
       (if (nil? replies)
           ""
         (string-append
          (join-strings "\n" replies)
          "\n"))))))

(defroute ("GET" "swank")
  (accept-dev-browser!))

(defroute ("POST" "swank" "eval")
  (add-header! "content-type" "text/plain")
  (add-header! "cache-control" "no-store")
  (send-to-dev-browsers! (request-text)))

(defroute ("GET" "swank" "replies")
  (drain-dev-replies!))

(load "static.wisp")
(serve-http 8765 #'route-request)
