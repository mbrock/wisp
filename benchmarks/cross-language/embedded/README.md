# Wisp is fast enough to handle a click and expensive inside a loop

**Use Wisp where stopping, inspecting and resuming a computation matters. Give the host the bulk work.** On this Xeon, Wisp's actual development server usually served a small file in under a millisecond. Summarizing 1,000 file changes in an already running interpreter cost 3.14 ms in Zig Wisp, 0.083 ms in QuickJS and 0.027 ms in Lua. Run that query once on a click and the difference is small. Run it on every 60 Hz frame and Wisp alone spends about 19% of the 16.7 ms budget, before any rendering.

The immediate obstacle to a long-running Wisp server is memory growth. A thousand completed home-page requests left 2,000 extra pinned callbacks even after collection. Fix callback lifetimes and provide safe opportunities to collect before chasing a few percent in [heap layout](../../heap/README.md).

[Reproduce or reanalyze](REPRODUCE.md) · [Script timings](scripts.jsonl) · [Evaluator timings](evaluators.jsonl) · [HTTP timings](requests.csv) · [Heap probe](heap.jsonl)

This study measures the **source evaluator**. The [opt-in register VM](../../../BYTECODE.md) has a separate four-engine comparison using the same scripts. It does not change the host callback lifetime measured here.

## Small jobs cost tens of microseconds in Wisp

Median estimated time for one additional job in the same process, including the guest loop and any collections. These are **microseconds**, except for the last two rows. All three engines are interpreters. Lua is PUC Lua 5.5.1, QuickJS is Bellard's 2026-06-04 release, and Wisp is the native CLI at `ce9fc1d` with stock columns, Zig 0.16.0 ReleaseFast and LLVM.

| Job | Wisp | Lua | QuickJS | Wisp / Lua | Wisp / QuickJS |
|---|---:|---:|---:|---:|---:|
| Find last of eight routes, bind `alice` | 95.1 µs | 0.58 µs | 1.04 µs | 164× | 92× |
| Reject all eight routes | 58.8 µs | 0.43 µs | 0.83 µs | 136× | 71× |
| Summarize 20 file changes | 61.0 µs | 0.61 µs | 1.85 µs | 100× | 33× |
| Summarize 1,000 file changes | 3.14 ms | 0.027 ms | 0.083 ms | 116× | 38× |
| TAK (recursive control) | 46.49 ms | 1.19 ms | 1.90 ms | 39× | 25× |

The [router](../../../core/lisp/repo-benchmarks.wisp) uses the Wisp web matcher on pre-split paths. Lua and QuickJS scan the same eight patterns in order, skip unequal lengths using constant-time array lengths and return ordinary bindings. Wisp walks lists and uses a continuation for each failed match. A [return-based Wisp search](return.wisp) brought hit/miss down to **66.0/36.7 µs**. It changes traversal too, so the difference cannot be charged entirely to continuations. These are costs of writing the application in each system, not comparisons of identical VM operations.

The Git summary adds insertions and deletions, counts file changes of at least 100 lines and finds the largest change. Inputs are real `git log --numstat` pairs from Wisp history. The 1,000-row answer was 138,639 insertions, 396,895 deletions, 192 large changes and a maximum of 211,458. Wisp walks a list of pairs of numbers using tail calls, Lua and JS loop over arrays. The workload excludes Git itself, file paths and parsing diff text. TAK uses the same recurrence in all three and says little about HTTP or UI performance.

## Starting a process narrows the gap

Median wall time in milliseconds from spawning the process through reading its answer and exit. Each interpreter loads its script and input literals once. Filesystem caches are warm.

| One invocation | Wisp | Lua | QuickJS |
|---|---:|---:|---:|
| Route hit | 6.95 | 1.23 | 1.68 |
| Route miss | 6.98 | 1.25 | 1.64 |
| 20 file changes | 3.25 | 1.20 | 1.51 |
| 1,000 file changes | 7.12 | 1.56 | 2.81 |
| TAK | 48.25 | 2.42 | 3.54 |

[measure.py](measure.py) runs 12 randomized blocks with one process for a single job and another for a batch per case and engine. Both must print the expected final answer. Subtract the single time from the batch time in the same block, divide by the number of additional jobs, then take the median of the 12 estimates. Batches vary by runtime so the faster engines run long enough to measure. This estimates incremental cost, not individual latency. It includes any change in shutdown cost or GC as the batch grows. The 1,000-row estimates ranged from 3.06 to 4.45 ms for Wisp, 26.7 to 28.7 µs for Lua and 81.5 to 88.8 µs for QuickJS. No samples were trimmed. Ratios divide unrounded medians.

## The C++ port narrows the gap but does not close it

Separate direct evaluator clocks, 12 randomized blocks, same Wisp programs and iteration counts, setup and warmup outside the timer. The benchmark checks the answer in every process. Nxtui at `b93a237` used Clang 23.1, with lowering of the program and library outside the clock. Its GC policy differs from Zig's. These are independent checks on scale, not interchangeable observations with the CLI estimates above.

| Job | Zig benchmark | Zig linked to libc | nxtui source | nxtui lowered |
|---|---:|---:|---:|---:|
| Route hit | 137 µs | 117 µs | 74.5 µs | 50.3 µs |
| Route miss | 81.8 µs | 71.6 µs | 47.5 µs | 29.8 µs |
| TAK | 56.4 ms | 50.1 ms | 33.6 ms | 23.9 ms |

The CLI links libc through Arrow. The standalone benchmark normally does not. That changes Zig's default allocator from the CLI's C allocator to the SMP allocator. Linking libc brought the direct timings closer but did not account for the entire difference. Code generation, live setup data, timing method and host variation can all differ. Even the lowered evaluator took tens of microseconds on a route where both other interpreters took about one or less.

## Real HTTP requests took about half a millisecond extra at the median

The unmodified [development server](../../../web/dev-server.wisp) at `35552fb` runs Wisp as WebAssembly under Deno. The [JavaScript control](files.js) uses the same Deno and V8, **not QuickJS**. It matches paths in the same file order and reads from disk on every request, but has no Lisp effects, WebAssembly bridge or live development endpoints. The client checked status, every body byte, content type and no-store headers. The three URLs returned 1,173, 10,875 and 154 bytes respectively.

| Loopback GET | Wisp median | JS median | Wisp p95 | JS p95 |
|---|---:|---:|---:|---:|
| `/` | 0.744 ms | 0.168 ms | 1.339 ms | 0.268 ms |
| `/index.js` | 0.731 ms | 0.181 ms | 1.204 ms | 0.280 ms |
| `/demo.wisp` | 0.447 ms | 0.161 ms | 0.825 ms | 0.261 ms |
| Equal mix | **0.694 ms** | **0.171 ms** | **1.211 ms** | **0.269 ms** |

One sequential keep-alive client, 150 warmup requests and 20 blocks of 150 timed requests per server. Each block shuffled the URLs and server order. Wisp p99 was 3.15 ms; its slowest response was 44.4 ms. This measures local latency with hot files, not concurrent throughput, remote traffic or full page loads. A separate `GET /nonexistent` returned 500 instead of the intended 404 on both the branch and the original build. The bridge tried to construct a `Uint32Array` at offset −4 in `Wisp.getVector` while building an empty headers object. The native router miss above only tests finding no match.

## Completed requests left callbacks reachable

Wisp's Deno process went from 83,464 to 456,868 KiB RSS over the HTTP run including warmup. The JS control went from 32,656 to 46,060 KiB. RSS includes much more than live objects. A separate [diagnostic](heap-check.js) requested only `/`, explicitly collected after completed responses, and counted callback handles (pins) and JavaScript objects held by the bridge.

| After collection | Logical Wisp bytes | Pins | External objects |
|---|---:|---:|---:|
| Warm baseline | 95,214 | 7 | 14 |
| 100 requests | 236,514 | 207 | 414 |
| 500 requests | 801,714 | 1,007 | 2,014 |
| 1,000 requests | 1,508,214 | 2,007 | 4,014 |
| Release only handles exported during those requests and collect again | 148,214 | 7 | 14 |

The last collection reclaimed **1,360,000 logical bytes**. The remaining 53,000 bytes match growth in the byte buffer that the collector preserves wholesale. RSS did not fall. The probe served and checked another page after releasing the handles. A blanket release would be unsafe with outstanding work.

There are two problems to address. [Callbacks inhibit collection](../../../core/wasm.zig) while running, so the host needs a safe point between calls. And even an explicit collection keeps pinned objects alive. [The promise bridge](../../../web/js.wisp) pins both success and error callbacks. Give those pins a lifetime tied to settlement, including the callback that never fires. Test concurrent requests, errors and deliberately persistent callbacks. This is a different retention path from the Lisp handler capturing old continuations.
