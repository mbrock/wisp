# A native host for a live Wisp image

**`wisp serve` runs a Wisp application on Zig HTTP without JavaScript.** One evaluator shares the image among requests, even when a handler is busy computing. The native and Deno/Wasm servers share the [router](core/lisp/routes.wisp) and [14 playground routes](web/static.wisp). Deno still uses its own promise adapter and hosts the development socket.

Run `make dev-native` for the playground on loopback port 8767. For a standalone server use `wisp serve PORT APP.wisp [[NAME=]FILE ...]` with the [README example](README.org#native-http). Zero selects a free port. Each file is a read-only regular file opened at startup. The name defaults to the exact argument. Restart after replacing a file by rename. No directory grants, eval endpoint, WebSockets, streaming, Git commands or TLS. See the [real HTTP comparison](benchmarks/cross-language/embedded/README.md) for costs, including file access and socket I/O.

## What runs today

The [scheduler](core/host.zig) takes a monotonic timestamp and one admission or completion per turn. It returns `wait`, `reply` or `drop`. The [Wisp adapter](core/lisp/host.wisp) captures the request bindings and both continuations inside the host prompt. A wait gets a private ticket and traced roots. The owner validates the operation and consumes that ticket once, even when Lisp can replay its own control state. `(:host-error :denied)` and other operation failures go back through `raise`. An unhandled error becomes a 500, and stderr gets the method, path and condition. The owner copies reply bytes out of the heap before the next turn starts.

The [driver](core/http.zig) runs one nonblocking socket loop, one heap owner and four workers for positional file reads. The loop handles timers, [incremental HTTP framing](core/http-wire.zig) and partial writes. One request runs per connection. The loop preserves pipelined bytes until the previous reply finishes. File workers keep their buffers until the owner acknowledges consumption. SIGINT and SIGTERM close sockets, cancel tasks, drain completions and join the workers and owner before freeing the heap.

Zig 0.17.1's `std.Io.Evented` still lacks a working TCP listener: both Linux `Io.Uring` and macOS `Io.Dispatch` mark listen and accept unavailable. The [readiness layer](core/http-poll.zig) uses `epoll` on Linux and `poll` on macOS or when Linux denies `epoll_create1`. Zig's `std.Io` still provides queues, workers, clocks and file operations.

| Boundary | Native behavior |
| --- | --- |
| Capacity | Up to 1,024 connections, subject to the OS descriptor limit. Additional connections close. Up to 128 admitted requests, including parked timers and reads. Idle sockets, uploads and queued writes use no evaluator slots. Excess requests get 503. |
| Buffers | 32 MiB total upload reservations, charging the full 1 MiB for each chunked request. 128 MiB of queued response bodies, plus one snapshot under construction. Over budget returns 503. A disconnected task keeps its storage until it retires. |
| Request | Origin-form target, literal escaped path and raw query without `?`. No URL dot normalization. At most 16 KiB of head and 64 fields. `request-header` returns the first matching value, ignoring name case. |
| Body | Up to 1 MiB decoded from Content-Length or chunked framing on POST, PUT or PATCH. Both `request-text` and `request-body` return raw bytes. No charset conversion or decompression. |
| Reply | At most 8 MiB, 64 fields and 16 KiB of application headers. Transport controls framing. HEAD suppresses bytes. 204, 205 and 304 require empty bodies. |
| Time | 10 seconds to receive a head. 5 seconds from head receipt to reply decision, including upload. The loop wakes for timers and deadlines, at least every 50 ms, and allows one extra second beyond the request deadline to finish writing. A normal half-close can still receive a reply. A file read can finish before a disconnect becomes visible. |
| Runaway turn | The evaluator checks the deadline at each source step and bytecode call. It abandons an expired turn with a 504, or a turn holding more than 256 MiB of live heap with a 500. Shutdown abandons the current turn too. Lisp cannot catch any of these. Earlier changes to globals remain. |
| Output | `print` and `write` go to stderr. `print` stays quiet while the application loads. |

Use trusted applications and local files. Service heaps gate ambient file and stdio primitives except writes to stderr, including indirect calls, but are not a security sandbox. One long primitive, such as printing a cyclic list, runs without checks and can still hang the owner. A stuck filesystem call can hold a worker and delay shutdown. The heap limit applies at collections, so memory can briefly exceed it. Copying survivors needs more space again.

```sh
zig build --build-file core/build.zig native test-host -Dbytecode -Doptimize=fast
python3 core/http-test.py
```

Omit `-Dbytecode` for source. [Scheduler tests](core/host-test.zig) interleave requests, edit a live route, collect, reject stale completions, abandon runaway turns and check request roots. The [socket test](core/http-test.py) starts and terminates its own child on a free port. It exercises fragmented chunks, `100 Continue`, ordered pipelines, half-close, file identity, 64 partial uploads alongside stalled readers, upload and scheduler saturation, timeout recovery, error logs, a file response and shutdown during an infinite Lisp loop, and restart on the same port.

## A cheap request can overtake a CPU loop

When another admission or completion is ready, the owner allows 2,048 more [source steps](core/step.zig) or [bytecode call boundaries](core/bytecode.zig) in the current slice. It then puts the computation at the back of the same FIFO. All bytecode loops go through calls. With no competing work, the evaluator checks for arrivals and deadlines but never parks just because a slice elapsed. Sleeping requests and idle sockets do not count as competition.

The VM restores the callers and the selected callee just before its body, after binding arguments and counting the call. The owner roots that ordinary Wisp `run` under a fresh ticket, keeping the original request deadline. A collection or cache eviction between turns is safe. A scheduler stop never enters Lisp as an effect or consumes the debugger's finite step budget.

**Shared writes can now become visible between Lisp steps, even without an explicit wait.** Avoid relying on an entire handler or a read-modify-write sequence being atomic. Only one handler runs at a time. The slice limits work at safe points, not elapsed time: a long native primitive or a collection can delay everyone.

| Median over 21 blocks, Linux | Before | Fair turns |
| --- | ---: | ---: |
| Ping during 3 million bytecode iterations | 83.41 ms | 0.237 ms |
| Bytecode loop alone | 83.32 ms | 86.62 ms |
| Four bytecode loops, time until all finish | 337.61 ms | 346.84 ms |
| Ping during 50,000 source iterations | 27.61 ms | 0.293 ms |
| Source loop alone | 27.57 ms | 28.12 ms |
| Four source loops, time until all finish | 112.31 ms | 113.79 ms |

The [probe](benchmarks/cross-language/embedded/fairness.py) waits for a marker from inside the route, then sends a ping on a separate warm connection. The ping saw the loop's busy flag in 21/21 trials per evaluator, up from 0/21. In every burst, all four loops started before the first finished, up from one. Each response checked the computed answer and its own request path. Iteration counts differ, so compare across columns within each row.

The [raw samples](benchmarks/cross-language/embedded/fairness.jsonl) also include a bytecode playground control: one-client `GET /` median went from 160 to 161 µs and eight-client throughput from 9,388 to 9,522 requests/s. Those are medians of nine 600-request blocks, too close to call a throughput win. Both comparisons used Zig 0.17.1, the same boot image and separate CPUs for Python and the server. Each CPU-loop trial started a fresh server; each block shuffled the two builds and three cases.

```sh
d=$(mktemp -d)
git archive a532357 core | tar -x -C "$d"
zig build --build-file core/build.zig boot-image -Doptimize=fast
cp core/boot.core "$d/core/"
b=benchmarks/cross-language/embedded
for mode in source vm; do
  flags="-Doptimize=fast -Dreuse-boot"; count=50000
  if [ "$mode" = vm ]; then flags="$flags -Dbytecode"; count=3000000; fi
  zig build --build-file "$d/core/build.zig" native $flags -p "$d/before"
  zig build --build-file core/build.zig native $flags -p "$d/ready"
  cp "$d/before/bin/wisp" "$d/before-$mode"
  cp "$d/ready/bin/wisp" "$d/ready-$mode"
  taskset -c 2 python3 "$b/fairness.py" 4 "$d/before-$mode" "$d/ready-$mode"
done
PYTHONPATH="$b" taskset -c 2 python3 -B - "$d" <<'PY'
from connections import compare
import sys
for active in (1, 8):
    compare({n: sys.argv[1] + '/' + n for n in ('before-vm', 'ready-vm')}, '4', active, 0)
PY
```

## The event loop buys capacity at a small latency cost

On Linux the old driver reused 32 connections on 34 threads. The event loop reused all 1,024 on six threads. At capacity the new process held about 28 MiB of resident memory. After closing the clients, its descriptor count returned from 1,032 to eight in all three runs. These are keep-alive sockets, not 1,024 simultaneous evaluations.

| Playground `GET /` | Threaded | Evented |
| --- | ---: | ---: |
| One client, median | 150 µs | 156 µs |
| One client plus 1,000 idle, median | Beyond limit | 167 µs |
| Eight clients, requests/s | 9,646 | 9,440 |
| Eight clients, p99 | 1.03 ms | 1.15 ms |

The [benchmark](benchmarks/cross-language/embedded/connections.py) checks the 1,173-byte `index.html` from the shared routes. Both drivers used Zig 0.17.1, optimized bytecode, the same boot image, one CPU for the server and another for Python. The table gives medians of [27 blocks](benchmarks/cross-language/embedded/connections.jsonl) per case, 600 requests each, across three launches. Each launch discarded one warmup block and shuffled the driver order. This closed-loop test does not measure peak throughput. The Linux loop still scans connections for deadlines on each wake.

To repeat on Linux with CPUs 2 and 4 and a descriptor limit above 1,032, run from the repository root. The benchmark starts its own servers on ephemeral loopback ports.

```sh
old=$(mktemp -d)
git archive feabaae core | tar -x -C "$old"
zig build --build-file core/build.zig native -Dbytecode -Doptimize=fast
cp core/boot.core "$old/core/"
zig build --build-file "$old/core/build.zig" native -Dbytecode -Doptimize=fast -Dreuse-boot -p "$old"
for run in 1 2 3; do
  taskset -c 2 python3 benchmarks/cross-language/embedded/connections.py 4 "$old/bin/wisp" core/zig-out/bin/wisp
done
```

## Design and remaining work

The following describes the longer-term contract. A shared scheduler for Deno, independent cancellation of in-flight reads, revocable subgrants and service tape restoration remain design goals. The native implementation uses one event per turn and can close a connection while a worker still holds its request slot.

## A request can go to sleep in the middle of an ordinary function

`*assets*` is a grant from startup, and `asset-bytes` performs an effect. A unit test can answer it with bytes from memory. Neither the router nor the route knows about promises, file descriptors or worker threads.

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

Use Zig's `std.Io.Threaded` and `Io.Group.concurrent` for tasks that must progress independently. `async` may execute inline. Reserve independent capacity for file work. A connection waiting on Lisp must never occupy the last worker needed to finish its file read.

Use bounded ingress, work and completion queues. Reserve one completion per admitted operation, separate from ingress. A worker must be able to report retirement even during shutdown. Keep cancellation control independent of the saturated data queue. Apply both count and byte limits before copying, including a maximum result reservation. Reject excess requests with 503 or close before admission; report `:busy` for a denied work reservation. On any dispatch failure unwind the reservations and settle the wait. Poll deadlines, drain bounded batches of completions and admissions, then run ready tasks round-robin. Sleep until a wakeup or the next timer when idle.

Zig's `Future.cancel` and `Group.cancel` **wait**. Cancellation is observed at a cancellation point and normally delivered only once. A supervisor owns joins and cancellation, never the heap owner. Use transport-level timeouts or interruption for blocked connections; don't depend on a Lisp turn noticing a silent peer. During shutdown stop accepting, expire remaining scopes after the grace period, keep draining retirements, join workers, then destroy queues and heap. If an OS operation cannot be interrupted, keep the lease or terminate the isolated process. Do not free memory under the worker.

The portable Deno adapter uses the same owner discipline. Promise fulfillment and rejection enqueue disjoint outcomes for the same ticket. An exception in `resume` must not fire `raise` for that ticket. Yield to the event loop between batches so network events and deadlines run. No promise chain or Zig future appears in a route.

**A request scope initially has one task and one outstanding wait.** Different requests overlap. Later add scoped child tasks, join and race as scheduler effects, with explicit grant subsets, shared budgets and no inherited reply right. A parent cancels and joins unfinished children before normal completion. Parallel CPU work uses separate images and copied messages, with explicit state ownership. Replicating the image per core would silently split live routes and globals today.

Before setting a latency target, measure the longest gap between safe points, including GC, and bound or split long native operations.

## One portable HTTP application, two transports

The [shared router](core/lisp/routes.wisp) keeps `defroute`, `%dispatch`, ordered fallthrough, `route-mismatch`, `:respond` and 404 in Lisp. The [Deno adapter](web/http.wisp) still uses JS Request and Response objects. A future common driver should exchange method, escaped pathname, query without `?`, headers and bounded body bytes. Return status, ordered header pairs and bytes. Preserve repeated response fields such as `Set-Cookie`. Keep binary data out of JS string conversion.

Start with origin-form requests on loopback, one active request per HTTP/1.1 connection, buffered bodies and strict header, body, idle and write limits. Zig's `std.http.Server` borrows head fields until body reading starts. Copy first, count decoded bytes even for chunked bodies, reject excess with 413 and close. Validate final status, header names and values in release builds. Forbid application framing and hop-by-hop fields. Let the transport frame, suppress HEAD bodies and handle keep-alive. Use an explicit policy for bodyless statuses. Do not reuse a connection after a framing error or partial write.

Match Deno's URL semantics on the supported subset. Split query before routing, preserve `%2F` within a segment, repeated slashes and trailing slash. Test dot segments, encoded dots, backslashes and invalid escapes against the actual Deno `Request` before widening that subset. The host may normalize the target before Lisp sees it. Never use pathname spelling for filesystem confinement.

Delay TLS, upgrades, streaming and [Git subprocesses](web/server.wisp). Streaming should later use bounded pulls and acknowledged writes, one outstanding chunk per direction, with an irreversible header commit. A slow reader must exert backpressure all the way to its producer.

## What would justify building further?

1. **Deterministic owner first.** Drive real Wisp with a fake clock and adapter. Permute completion, timeout, disconnect, revocation and slot reuse. Inject dispatch failure, queue saturation, duplicate callbacks, GC between every turn and tape reload. Require at most one delivery and commit, zero leaked roots, leases or credits after drain, and no I/O for denied operations.
2. **One vertical slice.** Serve the same literal, parameter, 404, timed wait, binary asset and bounded POST routes on Zig and Deno. Compare status, headers and exact bytes. Hold A's file read, finish B, edit a route, collect, then release A. Repeat with A disconnected. Test slow uploads, blocked writes and shutdown at capacity.
3. **Measure the whole system.** Compare direct Zig, native Wisp, Deno/Wasm Wisp and direct Deno JS with the same asset and caching policy. Separate in-memory replies from file reads. Measure one keep-alive client, concurrent load and fixed-rate overload. Report throughput, errors, p50/p99/p99.9, queue wait, owner time, copied bytes, GC, live roots, descriptors and RSS after drain. Include a CPU hog beside a cheap route to test fairness. Change the I/O backend or add images only after identifying which queue grows.
