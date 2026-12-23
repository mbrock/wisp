# Wisp Town

A room is a shared Wisp heap with a durable inbox. The processes inside it
can wait independently. A host can shut down while they're waiting. A new
worker restores the last committed tape and continues the same calls.

## Run the night edition

Run `make town` with Node 24 and Zig 0.17.1. Open the loopback port it
prints (default 8791). No model, npm install or outside service is required.

1. Open the editor and copy the ink link into another browser. The editor
   can answer either question. The ink link can only choose an ink.
2. Pick a landscape. Stop the server. Run `make town` again with the same
   directory and open the original ink link. Choose an ink within 24 hours
   of starting the edition. The other order works too.
3. Both windows see the same numbered SVG. Check the journal: three live
   processes become two, one and zero. The editor starts once. A slow
   calculation can add extra checkpoints without another answer.

Keep this demo private. Anyone with server access can start editions.
Links are bearer credentials in the URL fragment. A desk can read the whole
edition and download its print. It cannot issue invitations, act for the
other desk or resolve a missing receipt. The server accepts no code or tapes.
Separate network access to the server is still required.

## Write a room

The [editor](edition.wisp) is a Lisp program. The host supplies a generic
[driver](room.wisp), a clock, storage and a map of allowed services. Try a
smaller room from the repository root after the build:

```sh
node --input-type=module <<'JS'
import { town } from './web/town/kernel.mjs';
const k = town('wisp-tapes/example');
const room = await k.create(`
  (defun room-main ()
    (let* ((a (vector 41)) (b (vector 99))
           (pick (room-choose! 7 (list (cons 1 a) (cons 2 b)))))
      (set! *room-display* (list (+ 1 (vector-get pick 0))))))`);
const [question] = k.inspect(room).questions;
const answer = { event: 'my-first-choice', wait: question.id, topic: 7, choice: 1 };
console.log(k.post(room, answer));  // pending: durable, not delivered yet
while (await k.step(room)) continue;
console.log(k.post(room, answer), k.inspect(room).display);  // accepted [42]
k.close();
JS
```

`room-choose!` returns the original object, not its number. Treat the
associations as immutable while a question is open. Change the offer by
retiring the wait and asking again. The public wire values (topic, choice
keys, service IDs, arguments, receipts and display entries) are nonnegative
Wisp fixnums. Keep private objects in the heap. No answer goes to the Lisp
reader as source.

`room-spawn!` starts a child on the same [deck](../../ENGINES.md). Use
ordinary mailboxes and `select-event!`. `*room-now*` counts whole seconds
since creation, including downtime. A timer takes an absolute value on
that clock. Finishing the root cancels its remaining children. An uncaught
task failure stops the room and leaves the failed engine in `*room-failure*`
for inspection. A worker failure instead leaves the previous tape intact.

## Commit a turn before acting on it

The [kernel](kernel.mjs) uses one exclusive SQLite owner. `ready()` returns
rooms with queued inputs, due timers, runnable work or unsent effects. The
[example host](server.mjs) rotates through those rooms. Sleeping rooms have
no resident Lisp process. The host can inspect the saved view without
loading a heap.

1. `post` validates the open wait, topic and choice, then records a unique
   event in the room's FIFO. Reposting the same event returns its recorded
   outcome. Reusing an ID with different content conflicts. Two competing
   answers can both be pending; only one consumes the wait. A different
   open wait remains valid across unrelated commits.
2. `step` takes one input, timer wakeup or CPU turn. A due timer runs before
   an input admitted at or after the deadline. Use the stored admission
   time, even after a crash. A retired wait makes a queued input stale.
3. A fresh native worker runs at most 64 deck slices of 2,048 evaluator
   safe points each. These are scheduling limits, not wall-clock bounds.
   One transaction installs the tape, display, open waits, next deadline,
   effect intents and input outcome. No network operation or Wisp evaluation
   holds a transaction open. The current code saves a full tape per turn.
4. `room-effect!` suspends with a service and a list of arguments. For a
   ready effect, call `dispatch(room, id)` after processing pending inputs
   and due timers. The adapter gets a stable `room:id` key and copied
   arguments. Town records the attempt before calling out and commits the
   receipt and queued delivery together. A cancelled wait can retain a late
   receipt as evidence, but cannot wake up again.

| Last durable fact | Recovery |
| --- | --- |
| Input pending | Load the last committed tape and process that input. |
| Intent ready | Check the service binding and dispatch. |
| Interrupted attempt, deduplicating destination | Use the same effect key again. The [press](../press/studio.mjs) returns the original serial from its own database. |
| Interrupted ordinary attempt or unusable reply | Mark uncertain. `resolve(room, id, attempt, 'retry')` explicitly risks a duplicate. `'stop'` delivers `nil` without another call. |
| Receipt saved | Deliver it to Lisp without dispatch, even if the service is no longer installed. |

Only declare `dedup: true` when the destination itself enforces that
contract. Keep service names stable and never reuse one for a different
destination. The room checkpoint and the outside world are separate.

## Operating limits

Back up the entire `TOWN_DIR` (default `wisp-tapes/town`) with the server
stopped. Keep the invitation key private. Use the same Wisp build to
resume. Do not run two copies of the database against a live service.
There is no distributed fencing, cross-room delivery, retention policy or
automatic tape upgrade. Programs are trusted: the kernel is not a sandbox.
Route all external writes through adapters. A primitive that writes directly
to a file can repeat if the worker dies before committing.

Run `node --test web/town/test.mjs` after building native and Wasm Wisp.
The suite uses real SQLite files, disposable workers, Wasm restoration,
competing submissions, a controlled clock, HTTP clients and host SIGKILL.
