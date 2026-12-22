# A native host for a live Wisp image

**Proposal.** Give each image one evaluator and many outstanding I/O operations. Wisp decides what to do next. The host decides what the program may touch and whether an operation is still live. Start with a single image serving the same Wisp routes over Zig HTTP and Deno/Wasm. Neither host needs a second router or a new kind of Lisp stack.

The [native comparison](benchmarks/cross-language/embedded/README.md) ran the real matcher with simulated response writes. Moving `/` from Wasm to native saved about 2 µs (4.51 to 2.47 µs). A real Wasm file GET took about 266 µs. What matters next is the price of a complete request, including copies, scheduling, file access and slow clients. There is no native HTTP measurement yet.

Compile **the same Zig scheduler** into both builds. Give it no sockets, clocks or thread API. Its driver supplies monotonic time and events (admit, complete, disconnect, stop). A turn consumes a bounded batch, runs ready Lisp and returns commands (submit, cancel, reply, close) plus the next wakeup time. Native threads feed it through queues. Deno drains commands after returning from Wasm and feeds events back on a later turn. A test can drive it by hand. Keep the transport's resource table separate from the scheduler's policy and task table.

## A request can go to sleep in the middle of an ordinary function

Here is the proposed application surface. `assets` is a grant from startup, and `asset-bytes` performs an effect. A unit test can answer it with bytes from memory. Neither the router nor the route knows about promises, file descriptors or worker threads.

```lisp
(defun asset-bytes (assets name)
  (send! :host (vector :read-asset assets name)))

(defroute ("GET" "")
  (add-header! "content-type" "text/html")
  (set-response-body! (asset-bytes *assets* "index.html")))
```

The host calls a Wisp entry function with a fresh request and private request identity. Install the [deep handler](core/lisp/base.wisp) **outside** the dynamic request and response bindings, error catcher, `:respond` prompt and route search. Only the part inside the matching prompt survives a send. Put the bindings outside it and a later resume can see the wrong request. The handler itself needs no access to those bindings.

Each entry, including a resumed entry, returns one of two ordinary, explicitly tagged values:

| Result | Owner action |
| --- | --- |
| `(:wait operation resume raise)` | Validate the request for work. Keep the two closures alive. Submit only owned host data. |
| `(:done request-identity response)` | Check identity and open reply slot. Validate and copy the response before another evaluation. Hand it to the connection owner once. |

Wrap the normal result in `:done` **inside** the handler's thunk. A send escapes that wrapper, and calling `resume` later reinstalls the handler, so a second wait works without a chain of host callbacks. A malformed result or uncaught evaluator failure fails that task. The host never evaluates a string returned by I/O. Boot once, then use the ordinary call path as in [wisp_call](core/wasm.zig); [Heap.load](core/heap.zig) parses source and collects the entire heap after loading.

The [executable probe](benchmarks/cross-language/embedded/host-effects.py) uses the existing matcher, globals as roots and tagged vectors for these two outcomes. It parks `/data/a` and `/data/b`, collects, raises `denied` into B, resumes A with 41, collects again and resumes its second wait with 42. Both requests see their own paths and return the correct identities. **Replaying A's last continuation with 99 changes the very same response vector from 42 to 99.** [Snapshots](core/continuation.zig) preserve control and dynamic bindings; they do not clone mutable objects. This passed on native and Wasm in source and bytecode builds. After [building the host drivers](benchmarks/cross-language/embedded/REPRODUCE.md#compare-native-and-wasm-evaluation), run `python3 -B benchmarks/cross-language/embedded/host-effects.py`. This checks Lisp semantics only.

## A continuation, a wait and a reply have different lifetimes

Keep all three distinct. Lisp can invoke a continuation many times. The scheduler delivers at most one outcome per wait. A connection accepts at most one final response per request. None of this guarantees delivery to the peer or rolls back an external write.

1. On admission, allocate a request scope with a monotonic deadline, grants, quotas and a reserved reply mailbox. Bind a fresh response builder. Only the owner enters the heap, including for debugger commands and GC.
2. On a wait, validate and snapshot arguments, reserve work and completion capacity, and register the closures **before** dispatch. Give the adapter a ticket `(image epoch, slot, generation)`. The ticket stays outside Lisp. Never reuse a generation on wrap. Even immediately available results go through the ready queue; no recursive entry.
3. Only the owner settles a ticket. Check epoch, generation, open scope and deadline. Move the winning closure to a rooted ready item, retire the ticket and drop its sibling before invoking Lisp. Recheck scope before invocation. A stale result only frees its payload. A new wait gets a new ticket.
4. Deliver ordinary failures, including denial and operation timeout, through `raise` with a stable condition such as `(:host-error :read-asset :not-found)`. A Wisp handler can substitute bytes or issue a fresh request. Never retry a write implicitly. Distinguish a failed operation from an error thrown by the resumed program.
5. On disconnect, whole-request expiry or shutdown, revoke the scope, discard queued turns, release roots and request physical cancellation. No guest cleanup is necessary for host safety. If expiry wins before commitment, the transport can send a timeout response; after commitment it can only finish or close. A worker may still own buffers and resource leases. Return those credits only on actual completion or confirmed teardown.

For example, let A time out and B reuse A's slot. A's read can finish after B starts. Its generation rejects the result, and its buffer is still charged to A until freed. Without that accounting, rapid timeouts turn a bounded queue into unbounded in-flight memory.

The transport owns the final write decision. Recheck the absolute deadline and connection generation there, even when the evaluator has been busy for a whole timeout. Mark the reply committed before writing any bytes. Send an acknowledgement for success or failure to retire the copied payload. A timeout and a normal reply must compete for the same slot.

## An effect describes work. A grant authorizes it.

The launcher opens the listener and supplies named grants. The first application gets a read-only map of asset names to preopened regular files, a timer and its own reply. Read by offset so concurrent reads never share a cursor. On Deno use equivalent independent reads or serialize access per file. No arbitrary paths, ambient working directory, listen-by-port, environment, network dial or process execution. A manifest entry is an exact key, never a URL concatenated with a directory. Replacing a file by rename requires an explicit manifest refresh.

Represent a grant in Lisp by a fresh identity object, for example a cons. Compare by `eq?` against the owner's small rooted grant set. Ignore the object's contents. Keep the actual resource, rights, lifetime and byte limits outside the image. On each submission require both possession and membership in the current task's allowed set. Check request-local identities against the current scope. A copied list, guessed index, rebound dynamic variable, forged `:host` message or old tape cannot mint access. A narrower grant can only reduce rights, lifetime and budget. Revoke descendants with their parent. Already issued work retains a lease until the adapter releases it.

**One image is one trust domain.** Closures, global variables and inspection can share authority and data. The above checks limit the host interface; they do not isolate mutually hostile Lisp programs. Use a separate process and OS policy for that. Preserve the trusted CLI. A restricted server must gate [LOAD, SAVE and direct stdio](core/jets-fun.zig) at the actual primitive boundary, including saved jet references. Raw JS imports and writable Wasm memory make the existing Deno environment privileged too. Give the portable Deno runner only narrow imports and Deno permissions before claiming enforcement. Keep eval, CGI and the live development socket in an explicit trusted profile.

Keep a private, bounded root set for live identities, queued calls and waiting closures. Visit it in [Tidy.root](core/tidy.zig) on every collection, including direct full collections and nursery restoration. `Step.moveRoots` alone misses standalone GC. Public pins are Lisp-releasable, use a monotone 27-bit counter and [survive tapes](core/tape.zig). Never send a heap word, borrowed slice, register or code pointer to a worker. On Wasm, reacquire memory views after entry.

For v1, stop admission and drain or cancel before saving a service image. Restore into a fresh epoch with no grants, pending operations or sockets. Rebind explicitly at startup. A saved continuation remains inspectable; replay it against a simulated handler, without reviving its old reply slot. Live edits run between turns: a new dispatch sees the current routes, while a parked computation follows Wisp's existing live source and shared-store semantics. There is no request-wide version isolation.

## Keep the evaluator out of the blocking pool

Start with Zig 0.16 `std.Io.Threaded`. Run a dedicated owner, a bounded set of connection tasks and separately reserved file workers. Use `Io.Group.concurrent` for tasks that must progress independently. `async` may execute inline. Set explicit limits, count idle keep-alives, reserve capacity for control work and handle `ConcurrencyUnavailable` without falling back to blocking the owner. A connection waiting on Lisp must never occupy the last worker needed to finish its file read. This favors a simple first implementation over high idle connection counts.

Use bounded ingress, work and completion queues. Reserve one completion per admitted operation, separate from ingress. A worker must be able to report retirement even during shutdown. Keep cancellation control independent of the saturated data queue. Apply both count and byte limits before copying, including a maximum result reservation. Reject excess requests with 503 or close before admission; report `:busy` for a denied work reservation. On any dispatch failure unwind the reservations and settle the wait. Poll deadlines, drain bounded batches of completions and admissions, then run ready tasks round-robin. Sleep until a wakeup or the next timer when idle.

Zig's `Future.cancel` and `Group.cancel` **wait**. Cancellation is observed at a cancellation point and normally delivered only once. A supervisor owns joins and cancellation, never the heap owner. Use transport-level timeouts or interruption for blocked connections; don't depend on a Lisp turn noticing a silent peer. During shutdown stop accepting, expire remaining scopes after the grace period, keep draining retirements, join workers, then destroy queues and heap. If an OS operation cannot be interrupted, keep the lease or terminate the isolated process. Do not free memory under the worker.

The portable Deno adapter uses the same owner discipline. Promise fulfillment and rejection enqueue disjoint outcomes for the same ticket. An exception in `resume` must not fire `raise` for that ticket. Yield to the event loop between batches so network events and deadlines run. No promise chain or Zig future appears in a route.

**A request scope initially has one task and one outstanding wait.** Different requests overlap. Later add scoped child tasks, join and race as scheduler effects, with explicit grant subsets, shared budgets and no inherited reply right. A parent cancels and joins unfinished children before normal completion. Parallel CPU work uses separate images and copied messages, with explicit state ownership. Replicating the image per core would silently split live routes and globals today.

**Fairness needs a VM change.** Start the experiment with trusted cooperative code. An infinite computation can stall the owner. [Finite evaluation](core/step.zig) disables bytecode and reports `EXHAUSTED`; that is not a yield. Before promising bounded turns, add a separate scheduler stop at source step boundaries and [bytecode](core/bytecode.zig) safe points with complete reconstruction recipes. Cover recursive calls and back edges. Publish a resumable run, release compiled storage and requeue without repeating effects. Bound or split long jets. Keep the debugger's exact step semantics. Measure the longest gap between polls, including GC, before setting a latency target.

## One portable HTTP application, two transports

Split [web/http.wisp](web/http.wisp) at the request boundary. Keep `defroute`, `%dispatch`, ordered fallthrough, `route-mismatch`, `:respond`, errors, 404 and response helpers in Lisp. The transport supplies method, escaped pathname, query without `?`, headers and bounded body bytes. Return status, ordered header pairs and bytes. Text helpers encode or decode UTF-8 explicitly. Header lookup ignores case; preserve repeated response fields such as `Set-Cookie`. Keep binary data out of JS string conversion.

Start with origin-form requests on loopback, one active request per HTTP/1.1 connection, buffered bodies and strict header, body, idle and write limits. Zig's `std.http.Server` borrows head fields until body reading starts. Copy first, count decoded bytes even for chunked bodies, reject excess with 413 and close. Validate final status, header names and values in release builds. Forbid application framing and hop-by-hop fields. Let the transport frame, suppress HEAD bodies and handle keep-alive. Use an explicit policy for bodyless statuses. Do not reuse a connection after a framing error or partial write.

Match Deno's URL semantics on the supported subset. Split query before routing, preserve `%2F` within a segment, repeated slashes and trailing slash. Test dot segments, encoded dots, backslashes and invalid escapes against the actual Deno `Request` before widening that subset. The host may normalize the target before Lisp sees it. Never use pathname spelling for filesystem confinement.

Port the ordinary file routes from [dev-server.wisp](web/dev-server.wisp) first. Delay TLS, upgrades, streaming and [Git subprocesses](web/server.wisp). Streaming should later use bounded pulls and acknowledged writes, one outstanding chunk per direction, with an irreversible header commit. A slow reader must exert backpressure all the way to its producer.

## What would justify building further?

1. **Deterministic owner first.** Drive real Wisp with a fake clock and adapter. Permute completion, timeout, disconnect, revocation and slot reuse. Inject dispatch failure, queue saturation, duplicate callbacks, GC between every turn and tape reload. Require at most one delivery and commit, zero leaked roots, leases or credits after drain, and no I/O for denied operations.
2. **One vertical slice.** Serve the same literal, parameter, 404, timed wait, binary asset and bounded POST routes on Zig and Deno. Compare status, headers and exact bytes. Hold A's file read, finish B, edit a route, collect, then release A. Repeat with A disconnected. Test slow uploads, blocked writes and shutdown at capacity.
3. **Measure the whole system.** Compare direct Zig, native Wisp, Deno/Wasm Wisp and direct Deno JS with the same asset and caching policy. Separate in-memory replies from file reads. Measure one keep-alive client, concurrent load and fixed-rate overload. Report throughput, errors, p50/p99/p99.9, queue wait, owner time, copied bytes, GC, live roots, descriptors and RSS after drain. Include a CPU hog beside a cheap route to test fairness. Change the I/O backend or add images only after identifying which queue grows.
