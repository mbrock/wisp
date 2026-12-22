"""Exercise the proposed host boundary with ordinary Wisp values, without sockets."""
import json
import subprocess

from hosts import BUILDS, HERE, routes


# Each driver makes three separate entries and collects after the first.
# Globals stand in for the scheduler's private roots. No actual I/O is issued.
setup = f'''(do {routes()}
  (set-symbol-dynamic! '*response* t)
  (defparameter *request* nil)
  (defroute ("GET" "data" id)
    (let* ((data (send! :host (list 'read id)))
           (stamp (send! :host (list 'stamp data))))
      (vector-set! *response* 0 (list *request* id data stamp))))
  (defun park (op resume raise) (vector :wait op resume raise))
  (defun waiting? (v op)
    (and (eq? (vector-get v 0) :wait) (equal? (vector-get v 1) op)))
  (defun done? (v token)
    (and (eq? (vector-get v 0) :done) (eq? (vector-get v 1) token)))
  (defun start-request (path token)
    (call-with-effect-handler :host
      (fn ()
        (binding ((*request* path) (*response* (vector nil)))
          (vector :done token
            (try
              (handle (%dispatch *routes* "GET" path nil) (:respond (v k) v))
              (catch (e k) (vector (list *request* e)))))))
      #'park))
  (defvar *token-a* (cons nil nil))
  (defvar *token-b* (cons nil nil))
  (defvar *a* (start-request "/data/a" *token-a*))
  (defvar *b* (start-request "/data/b" *token-b*))
  (if (and (waiting? *a* '(read "a")) (waiting? *b* '(read "b"))) 1 0))'''

complete_b = '''(do
  (defvar *failed* (call (vector-get *b* 3) 'denied))
  (defvar *next* (call (vector-get *a* 2) 41))
  (if (and (done? *failed* *token-b*) (not (done? *failed* *token-a*))
           (waiting? *next* '(stamp 41))) 1 0))'''

# Replay the final continuation deliberately. Copying out the first response
# before replay matters: both results point at the same mutable vector.
complete_a = '''(do
  (gc)
  (let* ((result (call (vector-get *next* 2) 42))
         (response (vector-get result 2))
         (first (vector-get response 0))
         (again (call (vector-get *next* 2) 99)))
    (if (and (done? result *token-a*) (done? again *token-a*)
             (equal? first '("/data/a" "a" 41 42))
             (eq? response (vector-get again 2))
             (equal? (vector-get response 0) '("/data/a" "a" 41 99))
             (equal? (vector-get (vector-get *failed* 2) 0) '("/data/b" (denied)))
             (nil? *request*)) 1 0)))'''

for mode in ('source', 'vm'):
    build = BUILDS / mode
    forms = [setup, complete_b, complete_a]
    subprocess.run([build / 'host', *forms], check=True, stdout=subprocess.DEVNULL)
    print(mode, 'native OK', flush=True)
    subprocess.run(['deno', 'run', '--allow-read', HERE / 'host.mjs',
                    build / 'core/zig-out/bin/wisp.wasm'],
                   input=json.dumps(forms) + '\n', text=True, check=True, stdout=subprocess.DEVNULL)
    print(mode, 'Wasm OK')
