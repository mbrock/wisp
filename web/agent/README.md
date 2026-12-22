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

Try the second example. At the agent's question, choose **Fork here**.
Answer one copy with “Show me the `answer!` ticket check” and the other
with “How does `consult` join a scout?” Close the browser or restart the
server between turns. Return to either link. Expand a source excerpt to
check the draft, then ask for a revision or approve that exact text as a
local note. A model can get the mechanism or the line numbers wrong.

## A tape holds control, a journal holds evidence

[The Lisp program](agent.wisp) owns the loop. Each `perform!` returns an
action and a receipt number. The parent blocks on the scout's exit event
and adds only its final answer to the parent context. The transcript can
still show the scout's search results. The two processes share a heap;
they don't run two model calls in parallel.

The [driver](desk.mjs) commits each tape, pending operation and any model
request to SQLite before dispatch. It records the receipt **before** it
starts another `wisp drive` process to deliver it. References are local to
one inquiry. Text never goes through the Lisp reader. No key, socket or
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
