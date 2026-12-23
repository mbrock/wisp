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

Choose either Wisp vs V8 example to enable **Code Mode**, then start the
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

## Fork a calculation before it returns

Try the first example. The model can write a program like this:

```lisp
(let* ((wisp (medians (samples "changes-1000" "vm")))
       (v8 (medians (samples "changes-1000" "deno")))
       (metric (choose "Which metric?" "Fresh process" "One extra job"))
       (fresh (string-equal? metric "Fresh process")))
  (list metric (if fresh (head wisp) (second wisp))
               (if fresh (head v8) (second v8))))
```

At `choose`, both medians are already in memory. The worker exits. The
desk shows a bounded preview of the local variables. **Fork here**, pick
one metric, then go back to the original link and pick the other. The
same calculation gives opposite winners. In nanoseconds, Wisp beats V8
2,595,699 to 17,931,260 for a fresh process. V8 wins 2,755 to 87,664 for
one extra job. Neither branch needs another read. Each sends its own
return value to the model for a brief.

The agent waits on one `code` call throughout. The sandbox saves the
program's continuation and key counter in a separate Wisp tape at each
library request. SQLite commits the tape and exact reply together **before**
the worker receives it. Recovery loads the latest tape into fresh import-free
Wasm and supplies that reply. A crash can repeat computation since the last
checkpoint, including an uncommitted read. Before the first checkpoint the
desk starts from the saved source. New reads see the current library.

A read replaces the previous automatic checkpoint. Each `choose` that
reaches the desk keeps a fork point even after an answer. Only the
author's programs can ask the desk, up to
four times per program. The desk requires two or three distinct labels,
each at most 64 UTF-8 bytes. A separate desk handler sees those labels.
The suspended guest maps the selected position back to its original
value or [restart](../../ENGINES.md#give-alternatives-names-that-survive-a-change-of-screen).
Waiting doesn't spend the three-second budget;
resuming doesn't reset it or the read limit. A compacted program must fit
in a 2 MiB tape at each stop. A new `code` call starts with a clean sandbox.

## Attach a Wisp handler

Try the example with `fields`, `changes-1000` and `tak`. At the first
choice, select **Wisp handler…** and run **Every other**:

```lisp
(let ((turn 0))
  (fn (question options)
    (set! turn (+ turn 1))
    (when (eq? (mod turn 2) 1)
      (head options))))
```

The closure picks the first option, then returns `nil` on the second
question. Answer it yourself or ask Jev. On question three the closure
remembers its counter and picks the first option again. Each decision
in the transcript shows who answered. The policy ends with this program.
Editing and running it again starts a new closure at the current choice.

**Fork here** at a pass copies both suspended computations. Fork at an
automatic pick to override it without the handler. The desk records the
handler's next tape and its decision together. If the desk dies before
that commit, it can rerun the handler from its preceding state without I/O.

Unlike a [local handler](../../ENGINES.md#let-the-caller-decide), a desk
handler runs in a separate import-free Wasm instance. It receives just the
question and option strings, never the program's bindings. It has no tools,
API keys, approval rights or permission to call Jev. Invalid answers and
errors stop the handler and leave the question open. Limits: 3,000 UTF-8
bytes of source, three seconds per turn and 2 MiB per handler tape. Sol
gets the choice attribution, not the handler source. The transcript and
downloaded investigation can contain the source, so keep secrets out of it.

## Give the same choice to Jev

With `TYPESAFE_API_KEY` set on the server, **Ask Jev** offers another
handler for `choose`. Try three forks at the metric question. Give Jev
“A command-line utility that starts and exits for each file” on one and
“Cost of one more request in a running process” on another. Leave the
third blank to use the original inquiry. Expand the decision in the
transcript to compare the scores. No change to the Lisp program is needed.

Only **Let Jev decide** sends a request to TypeSafe. It sends the question,
the options and either your guidance or the inquiry. It sends no heap,
bindings or separate read log. The question and labels are program output
and could themselves contain excerpts. The desk keeps the guidance and
judgment with that step. Sol sees which option Jev chose, not the private
guidance. Forking at the step starts before delegation.

The [handler](jev.mjs) asks two questions in one `jev-latest` call. A
[Choice](https://docs.typesafe.ai/primitives/choice) ranks the labels. A
[Noul](https://docs.typesafe.ai/patterns/companion-noul) estimates whether
the context favors one of them at all. These are experimental cutoffs:
the top label needs at least 90% and the preference needs at least 80%.
They do not guarantee correctness. If both pass, the desk records the
choice before resuming with the exact same string a button would supply.
Otherwise the program stays parked for a person. Invalid replies, timeouts
and interrupted requests also fall back to a person without a paid retry.
Each wait permits one optional TypeSafe call in addition to the Sol budget.
Jev cannot answer free-text questions, approve a brief or save anything.

Choose labels that distinguish the situations a person might describe.
In one trial, we asked Jev 1.14.0 which layer to investigate, given “I care
about database transactions and a second process reopening the file.” With
just “Engine tickets”, “Fieldwork journal” and “Interactive transcript”, it
picked **Engine tickets** with 98% probability and 82% preference support.
Both checks passed. Describing late replies, SQLite commits and repeated
button clicks in the respective labels led it to **Fieldwork journal**.
Sol's own wording, “a saved prompt gets an answer”, led to a human handoff.
The handler can't infer implementation details it never sees.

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
| Program read committed | Resume inside the sandbox with the recorded rows. |
| Calling, no usable receipt | Wait for an explicit retry or stop. The provider may already have charged for the call. |
| Receipt recorded | Deliver the receipt to the pending claim. No second model or tool call. |
| Question, program choice or review | Accept one answer for this step. Late or competing decisions get HTTP 409. |
| Approved | Check the draft reference and commit the local note as the save receipt itself. |
| Worker failed | Keep the checkpoint and any receipt. Fix the worker and choose Resume. |
| Done or cancelled | No further dispatch. Cancellation cannot recall a sent request. |

The [model adapter](research.mjs) sends the question, selected source
excerpts, previous calls and replies to GPT-6.2 Sol via OpenAI's Responses
API with `store: false`. Only allowlisted files are readable. There is no shell,
arbitrary network tool, or model-controlled write. The author gets eight
decisions, one optional scout gets four, and two revisions get up to three
each. The last decision in each budget must finish. A retry can add a
charge. Forks have independent remaining budgets. There is no global cap.

## Move a wait, or inspect one turn

**Download agent** at a question, program choice or review saves a gzip
bundle of the agent tapes, suspended programs and receipt history up to
that wait, excluding its answer. Even after saving the brief, expand a past
choice or review to fork there. On another trusted checkout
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
just that heap. Neither operation loads model-generated code into the agent.
Inspect the agent from the root with a fresh output filename:

```sh
echo "(map #'task-view (deck-tasks *desk*))" | core/zig-out/bin/wisp drive step-8.tape inspected.tape
```

Run `node --test web/agent/test.mjs web/press/test.mjs` after building both
hosts. Tests use scripted model responses, real native workers, WebAssembly,
SQLite and SIGKILL. They need no key or network.
