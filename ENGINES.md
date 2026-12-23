# Engines and decisions

An engine is a computation with one driver. You can run it for a while,
inspect why it stopped, and resume it later. Its state lives in the Wisp
heap. Nothing has to keep a native thread or a JavaScript promise alive.

## Try a fork in the middle of an error handler

Run `core/zig-out/bin/wisp run core/lisp/recovery.wisp` to see the three
rules at their decision point. In a live image, evaluate the forms in
[recovery.wisp](core/lisp/recovery.wisp), inspect `(game-view *recovery*)`,
then evaluate **one** of these:

```lisp
(decide! :use-receipt)  ; 42: resume the failed expression with 41
(decide! :stop)         ; :STOPPED: abandon that continuation
```

The example simulates a missing acknowledgement. Even a high-priority
proposal to repeat the write loses to a veto. The [tape test](core/host-test.zig)
saves that situation alongside an unrelated paused loop, loads the same
bytes twice and checks both decisions. In each copy the recovery function
runs once and the loop finishes with exactly 1,001 calls.

**A tape copies the question, not the world.** Take it between turns.
It cannot clone a socket, withdraw a write or guarantee that two restored
images won't perform the same operation. Keep live I/O in the driver.

## Let the caller decide

`choose` asks the nearest [decision handler](core/lisp/decision.wisp).
The handler receives a question and a list of options. Return one of them
or return `nil` to pass the same question outward. Here the print shop
knows its paper stock, while the customer supplies the ink:

```lisp
(defun order ()
  (list (choose :paper :linen :plain) (choose :ink :red :blue)))

(with-decision-handler (fn (q options) (when (eq? q :ink) :blue))
  (with-decision-handler (fn (q options) (when (eq? q :paper) :linen))
    (order))) ; (:LINEN :BLUE)
```

The policy runs outside its own handler. It can ask a different question
with `choose` or park its engine with `engine-await`. Resuming reinstalls
the handler for subsequent calls. A value outside the options signals
`invalid-decision` at the original `choose`. Reserve `nil` for passing.
Without an outer handler, an unanswered choice is an unhandled effect.
[Fieldwork](web/agent/README.md#attach-a-wisp-handler) supplies an outer
handler that saves the computation and presents the choice at the desk.

## Give alternatives names that survive a change of screen

Use `offer` when the value matters more than its printed representation.
The handler sees the question and a list of nonnegative integer keys.
Each key must be unique within that offer. Use the same key for the same
alternative when you translate labels or rearrange a menu.

```lisp
(let ((a (vector 41)) (b (vector 41)))
  (with-decision-handler (fn (q keys) 17)
    (eq? b (offer "Which copy?"
             (option 42 "First" a)
             (option 17 "Second" b)
             (option 0 "Neither" nil))))) ; T
```

Returning `0` here selects `nil`. Returning `nil` passes the question
outward. `offer` evaluates the values up front and resolves the chosen
key to the original object. `choose` still accepts values: it prefers
an identical option, then the first equal one. Use keys for ambiguity.

Use `restart-choice` to delay the bodies until a decision arrives. Only
one runs, in the lexical environment that offered it. Try this in the
[transcript](https://mbrock.github.io/wisp/?transcript):

```lisp
(let ((receipt 41))
  (try (+ 1 (error :missing-ack))
    (catch (problem resume)
      (restart-choice "The reply went missing."
        (17 "Use receipt" (call resume receipt))
        (42 "Abandon sum" :stopped)))))
```

All three forms send `:decision`. The transcript associates its buttons
with a record; `with-room-decisions` uses a Town wait. A cassette can wrap
its body in `with-buttons` to translate the player's one-based button number
back to an option. Fieldwork uses a zero-based index and still requires
two or three distinct short labels. These adapters resolve the position
inside the suspended call. A key alone never authorizes a live action.
See the [process browser](web/processes/README.md) for rehearsal and delivery.

## Advance one engine

```lisp
(let ((job (make-engine (fn () (+ 1 (engine-await :input))))))
  (advance! job 2048)
  (answer! job (engine-ticket job) 41)
  (advance! job 2048)
  (engine-value job))
```

Each `advance!` returns the state. In general keep driving `:paused`
engines: collection or a competing HTTP request can cut a slice short.

| State | What the driver can do |
| --- | --- |
| `:paused` | Inspect `engine-run` with `run-exp` and `run-way`, or advance again. |
| `:blocked` | Read the request with `engine-value`. Keep the current `engine-ticket` with the work. |
| `:done` or `:failed` | Read the result or condition with `engine-value`. |
| `:cancelled` | No further work. `cancel-engine!` drops the pending run or wait. |

`answer!` accepts one matching ticket, queues a fresh run and returns true.
It never runs the recipient inline. A fourth argument of `t` raises the
answer at the wait. A late, duplicate or cancelled answer returns `nil`.
This is independent of Wisp continuations being multi-shot.

The only new primitive is `advance-run!`. Zero polls; positive fuel counts
source steps and compiled call boundaries. This is neither wall time nor
the exact source stepping of `step!`. Compiled code publishes source frames
before returning. A nested drive spends the parent's remaining fuel and
returns before moving GC. Active runs cannot drive themselves. At most
eight drives can nest on the native stack. A long primitive can still block.
Thunks capture lexical variables, not the driver's dynamic bindings or prompts.

## One driver owns each deck

```lisp
(let* ((d (make-deck 64)) (n 0)
       (a (spawn-actor! d 2 (fn (x) (set! n (+ n x)) n)))
       (client (spawn! d (fn () (list (ask! a 1) (ask! a 2))))))
  (pump! d 0 500)
  (close-actor! a)
  (pump! d 0 500)
  (engine-value client))  ; (1 3)
```

`step-deck!` polls parked tasks in arrival order and advances at most one
ready task. `pump!` takes a deck, a caller-supplied clock value and a turn
limit. It returns `:done`, `:blocked` or `:limit`. Inspect the next turn
with `(map #'task-view (deck-tasks d))`. Polling scans the parked set;
this is for small local groups. The native socket loop keeps its own queues.

- Tasks use `send-message!`, `receive!`, `sleep-until!` and `yield!`.
  Drivers use `offer!`, `take!` and `close-inbox!` between turns. Sends
  report `:sent`, `:full` or `:closed`. Closing allows the queue to drain.
  A received message is a singleton list, so `(nil)` differs from EOF (`nil`).
- `select-event!` takes an ordered list of `inbox-event`, `timer-event`
  and `exit-event` values. Only the first ready alternative commits. The
  result's head is the winning event itself; its tail is the message list,
  `nil` for a timer, or the terminal state and value for an exit.
- `ask!` gives each command a private reply inbox. An optional absolute
  deadline limits the wait for a reply. Timing out doesn't retract the
  command. A suspended actor cannot start the next command, so waiting
  for itself without a deadline deadlocks. `close-actor!` drains accepted work.
- `make-group` takes a quantum, `:all`, `:first-success` or `:fail-fast`,
  and a list of thunks. Drive with `step-group!` and inspect `group-tasks`
  in input order. `cancel-group!` stops the remaining children.
- `make-pool` takes a quantum and capacity. `submit!` returns false when
  full or closed. Drive with `step-pool!`. Even a failed result holds a
  place until `take-result!` returns its engine. `close-pool!` cancels
  unfinished work and discards outstanding results.

Tasks share mutable references. Send a complete operation to a single
owner; separate read and write messages can still race. Don't mutate
driver queues from tasks or drive one deck from independent HTTP requests.
These conventions don't isolate untrusted programs.

## The driver decides what work to execute

`perform!` suspends with a description. Call `claim-operation!` on the
blocked task once, inspect `operation-request` and use the driver's own
capabilities to execute or deny it. `complete-operation!` takes the claim,
answer and optional failure flag. Cancellation invalidates delivery; the
driver still owns cleanup of any operation it started. Look for work in
`parked-tasks`, `group-tasks`, `pool-waits` or a rule's `rule-producer`.
The [HTTP test](core/http-test.py) has a route that serves an asset this way.

## A game decides which proposals become events

`make-game` takes a quantum and a list of rule thunks. `step-game!` takes
the game and current time. Every active rule must finish or reach
`(sync! posts waits vetoes [producer [priority]])` or `present!` before
the game decides. CPU pauses alone don't count as declarations.

Events compare with `equal?`. A producer is a separate engine whose
completed result adds an offer. Any rule can veto an event. Higher priority
wins among eligible offers, then rule order and offer order. The game fixes
the audience, cancels interrupted producers and retires questions before
making all matching posters and waiters runnable. Other offers stay live.

`present!` takes a panel, a view and optional events that interrupt it.
Pass the original `current-question` to `reply!`, never a fresh lookup in a
late callback. An identical replacement has a different identity. Treat
views as read-only. A reply is a proposal and may itself lose or be vetoed.

Drive again on `:running` or `:chosen` (read `game-value` for the event).
On `:blocked`, supply input or advance time. `:stalled` means there are
rules left but no eligible proposal or pending source. `:done`, `:failed`,
`:cancelled` and `:stalled` are terminal. Inspect `game-view` for the
offers, interests and vetoes. See [the executable cases](core/lisp/engine-test.wisp).
