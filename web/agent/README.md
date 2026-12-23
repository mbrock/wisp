# Fieldwork

Fieldwork investigates the Wisp sources, asks questions and submits a brief
for review. A native Wisp process can disappear **at every tool call**.
Its replacement resumes the saved computation, including any waiting parent
and child, without replaying the investigation from the start.

Run `make agent` with Zig 0.17.1, Node 24 and `OPENAI_API_KEY` in the
environment. Open the loopback port it prints (default 8790). Keep it private:
anyone with server access can spend the key's budget, and anyone with an
inquiry link and access can read it and answer it. There are no accounts.
The browser remembers the last 16 links and questions on this device.

Try the example that starts “Ask me”. At the agent's question, choose **Fork here**.
Answer one copy with “Show me the `answer!` ticket check” and the other
with “How does `consult` join a scout?” Close the browser or restart the
server between turns. Return to either link. Expand a source excerpt to
check the draft, then ask for a revision or approve that exact text as a
local note. A model can get the mechanism or the line numbers wrong.

## Code Mode: one program can make many reads

Choose the Wisp vs V8 example to enable **Code Mode**, then start the
inquiry. Instead of asking the model to pick each search or file read, the
desk asks it for Wisp source. The program can use the result of one read to
choose the next. Expand **Wisp program** and **Result → Library reads** in
the transcript to check the code, its answer and what it actually read.
The model sees its source and the last value or error. It doesn't see
stdout or the intermediate rows unless its program returns them.

For example, this program makes four reads and returns two comparisons:

```lisp
(map (fn (job)
       (list job (medians (samples job "vm")) (medians (samples job "deno"))))
     (list "fields" "changes-1000"))
```

`samples` pairs each single process with its batch in the same block of
the [archive](../../benchmarks/cross-language/embedded/engines.jsonl).
Each of 12 rows holds `(single-ns batch-ns batch-count)`. The [Lisp
helpers](code.wisp) compute medians for a fresh process and one additional
job, respectively. Integer division truncates fractions of a nanosecond.
These are archived CLI measurements, not timings of this sandbox.

`search` and `lines` return `(file line text)` rows from the [library](library.mjs).
The [parent](code.mjs) checks names and arguments on every request. It sends
typed rows to a suspended Lisp continuation, never source to evaluate.
The [worker](code-worker.mjs) runs each program in a fresh [WebAssembly
instance](../../core/sandbox.zig) with no imports, no access to the native
agent's heap or API key, and at most 128 MiB of linear memory. Each program
gets 3 seconds, 4,000 bytes of source, 32 reads of up to 64 KiB each and
8 KiB of output. A failed program consumes a decision. The agent can try a
corrected one if it has decisions left. The sandbox limits access, not
accuracy: check the returned numbers against the draft before approval.

The durable unit is **one whole program**. Its source is committed before
execution. A crash before the result receipt reruns that read-only program
from the beginning against the current library. Once recorded, its value
and read log survive restart or a fork without running it again. A fork
carries the mode and history, not a live sandbox or its definitions.

## A tape holds control, a journal holds evidence

[The Lisp program](agent.wisp) owns the loop. Each `perform!` returns an
action and a receipt number. The parent blocks on the scout's exit event
and adds only its final answer to the parent context. The transcript can
still show the scout's search results. The two processes share a heap;
they don't run two model calls in parallel.

The [driver](desk.mjs) commits each tape, pending operation and any model
request to SQLite before dispatch. It records the receipt **before** it
starts another `wisp drive` process to deliver it. References are local to
one inquiry. Model text never goes through the native Lisp reader. No key, socket or
database handle travels in the tape. The driver holds an exclusive SQLite
lock, so a second server cannot mistake a running request for a crash.

| Last durable state | After a restart |
| --- | --- |
| Ready | Dispatch the pending operation. Unrecorded reads see the current library. |
| Calling, no usable receipt | Wait for an explicit retry or stop. The provider may already have charged for the call. |
| Receipt recorded | Deliver the receipt to the pending claim. No second model or tool call. |
| Question or review | Accept one answer for this step. Late or competing decisions get HTTP 409. |
| Approved | Check the draft reference and commit the local note as the save receipt itself. |
| Worker failed | Keep the checkpoint and any receipt. Fix the worker and choose Resume. |
| Done or cancelled | No further dispatch. Cancellation cannot recall a sent request. |

The [model adapter](research.mjs) sends the question, selected source
excerpts, previous calls and replies to OpenAI's Responses API with
`store: false`. Only allowlisted files are readable. There is no shell,
arbitrary network tool, or model-controlled write. The author gets eight
decisions, one optional scout gets four, and two revisions get up to three
each. The last decision in each budget must finish. A retry can add a
charge. Forks have independent remaining budgets. There is no global cap.

## Move a wait, or inspect one turn

**Download agent** at a question or review saves a gzip bundle of the tapes
and receipt history up to that wait, excluding its answer. Even after saving
the brief, expand a past review to fork there. On another trusted checkout
of the same build, with the key configured, start a separate desk:

```sh
(cd core && zig build -Doptimize=fast -Dbytecode)
AGENT_DIR=wisp-tapes/second PORT=8791 node web/agent/server.mjs fieldwork-8.wisp.gz
```

Use the actual filename and open the fragment printed at startup. Each
import makes an independent copy. New reads use the destination's files.
Never import someone else's image: a tape is executable. The HTTP server
accepts no uploaded tapes. Back up `wisp-tapes/agent` (or `AGENT_DIR`)
with the server stopped to preserve all jobs, including unfinished I/O.
Use persistent storage for long waits. There is no retention policy.

**Inspect in Wasm** evaluates `task-view` on a private copy of an actual
native checkpoint. At review it tries approval and, when available, revision
in separate copies and stops at the next operation. **Get tape** downloads
just that heap. Inspect it from the root with a fresh output filename:

```sh
echo "(map #'task-view (deck-tasks *desk*))" | core/zig-out/bin/wisp drive step-8.tape inspected.tape
```

Run `node --test web/agent/test.mjs web/press/test.mjs` after building both
hosts. Tests use scripted model responses, real native workers, WebAssembly,
SQLite and SIGKILL. They need no key or network.
