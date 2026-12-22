# Wisp runs the original two-prompt router in one bytecode entry

**A late hit fell from 25.7 to 7.43 µs, a miss from 21.7 to 4.78 µs.** The [native router](../../../core/lisp/repo-benchmarks.wisp) still walks lists and uses the same effects. QuickJS takes 1.08 µs for the hit with arrays and ordinary returns. The gap is now 6.9×. On the Git summary the two are effectively tied.

[Reproduce](REPRODUCE.md#measure-effects-and-resumes) · [720 process timings](effects.jsonl) · [144 in-process timings](effects-bench.jsonl) · [100 profiles](effects-profile.jsonl) · [HTTP](effects-requests.csv) · [HTTP repeat](effects-repeat.csv)

## The VM now skips work that handlers discard

Median time per additional job over 12 randomized blocks on one Linux x86-64 Xeon core. Each block subtracts the time for one job from a separate batch process, then divides by the additional jobs. Zig 0.16.0 ReleaseFast with LLVM, stock columns, 1 MiB nursery. **Previous → new VM, old library** holds the boot image fixed. The final VM and source interpreter use the same rebuilt image with the updated effect library. All three VMs use identical batch sizes.

| Job | Source | Previous VM | New VM, old library | New VM | QuickJS | Lua |
|---|---:|---:|---:|---:|---:|---:|
| Last of eight routes | 87.4 µs | 25.7 µs | 7.51 µs | 7.43 µs | 1.08 µs | 0.62 µs |
| Reject all routes | 54.3 µs | 21.7 µs | 4.85 µs | 4.78 µs | 0.85 µs | 0.44 µs |
| 20 Git changes | 54.3 µs | 2.66 µs | 2.29 µs | 2.27 µs | 1.93 µs | 0.63 µs |
| 1,000 Git changes | 2,875 µs | 104 µs | 86.1 µs | 83.0 µs | 84.7 µs | 27.0 µs |
| TAK | 37.8 ms | 3.28 ms | 3.28 ms | 3.28 ms | 1.91 ms | 1.22 ms |

The hit still makes 209 function calls and eight logical captures. The handlers return a constant or the request, so no code can observe a snapshot. One hit went from 27 exits to zero, and from 139 heap continuation allocations to one. Even **3,200 hits** needed just one such allocation for the whole batch, versus 475,486 before. Collections fell from 29 to three. Wisp still creates 27 closures per hit. Each gets its own environment and counter even when it reuses compiled code.

The compiler also lets scalar operations read local registers directly when later operands cannot change them. That matters to the Git loop. The 1,000-row estimates span 79.8–111.6 µs in the final VM and 82.5–143.8 µs in QuickJS. Don't infer a winner from the small median difference. A fresh process including startup took 2.92 and 2.74 ms respectively.

## Resuming a real continuation benefits most from releasing its predecessor

The router never resumes. These separate `wisp-bench` workloads resume **every** request. The clock covers one unbounded evaluation including compilation and collection, after setup and parsing. These are medians per request over 12 shuffled blocks, without profiling overhead.

| Work per request | Batch | Previous VM | New VM, old library | New VM |
|---|---:|---:|---:|---:|
| Resume immediately | 5,000 | 5.53 µs | 4.68 µs | 2.31 µs |
| Resume through 64 additions | 1,200 | 41.7 µs | 29.5 µs | 10.6 µs |

The VM publishes a normal multi-shot snapshot when the handler might inspect it. Source still composes it. Finishing a frozen call's last argument in scratch space helps cut heap frame allocations in the deep batch from 174,001 to 93,594. The larger time saving came with **no further change in that count**. The library now constructs the handler outside the thunk's scope. Previously each reinstated handler retained the previous continuation via that thunk. A regression test keeps the last resume reachable, collects after two and 100 preceding sends, checks equal live frame counts and resumes twice. Before the fix it found nine versus 303 frames.

The profiles agree on function calls, searches, captures, continuation invocations and boundaries across 21 single jobs and four batches within each image. The new library adds one helper call per handler installation. The tests also check that `raise` searches the suspended segment first and propagates to the caller if no inner handler catches it.

## The server wins mainly on late matches

The same three static files ran through the real Wasm development server in Deno. Each column shows first run / fresh-process repeat, in ms, over 3,000 sequential loopback GETs per build per run after warmup. The middle row isolates the runtime with the original web code. The last row also moves each route attempt into a parameterized function, so its prompt no longer captures a `let` scope that forces an exit.

| Wasm server | Median | p95 | p99 |
|---|---:|---:|---:|
| Previous VM | 0.549 / 0.613 | 1.109 / 1.230 | 2.366 / 2.526 |
| New VM, original web code | 0.531 / 0.583 | 1.057 / 1.156 | 2.378 / 2.615 |
| New VM and route helper | 0.490 / 0.560 | 0.929 / 1.053 | 2.433 / 2.688 |

Median latency fell 9–11% overall. The early `/demo.wisp` match barely changed or got slightly slower. The late `/` match fell from 0.570 to 0.492 ms and from 0.639 to 0.563 ms. **p99 rose in both runs.** These timings include the bridge, file reads and HTTP. They don't measure concurrent throughput or isolate pauses. The separate missing-route check now returns `404 no route` instead of 500: the bridge handles empty argument vectors and the router sends the result to `:respond`. Callback pin ownership remains a separate problem.

## Earlier comparison: the nursery helped the allocation-heavy VM

[Reproduce](REPRODUCE.md#measure-the-default-nursery) · [600 native timings](nursery.jsonl) · [HTTP](nursery-requests.csv) · [HTTP repeat](nursery-repeat.csv) · [Heap probe](nursery-heap.jsonl) · [Collector controls](../../gc/README.md)

Median cost per additional job in 12 randomized blocks on one Linux Xeon core. Each estimate subtracts a single-job process from a batch and divides by the extra jobs. Batches vary by runtime; the two VM builds use identical counts. All three Wisp builds use Zig 0.16.0 ReleaseFast with LLVM, the same frozen image, standard columns, allocation pressure and pointer filtering. Source with the nursery is the default. `-Dbytecode` enables the [VM](../../../BYTECODE.md); `-Dnursery=0` disables minor collections.

| Native job | Source + nursery | VM full GC | VM + nursery | QuickJS 2026-06-04 | Lua 5.5.1 |
|---|---:|---:|---:|---:|---:|
| 20 Git changes | 48.2 µs | 2.61 µs | 2.63 µs | 1.87 µs | 0.61 µs |
| 1,000 Git changes | 2,754 µs | 103.9 µs | 103.0 µs | 84.2 µs | 27.2 µs |
| TAK | 36.5 ms | 3.23 ms | 3.28 ms | 1.90 ms | 1.20 ms |
| Last of eight routes | 84.3 µs | 32.6 µs | 25.0 µs | 1.05 µs | 0.60 µs |
| Reject all routes | 51.7 µs | 26.9 µs | 21.2 µs | 0.85 µs | 0.43 µs |

With the same nursery, bytecode cut the 1,000-row time by a factor of **26.7**. The VM walked Wisp lists using tail calls. Lua and JS looped over arrays. The 12 VM estimates with the nursery ranged from 102 to 145 µs. A single process including startup, input and exit took 3.52 ms in the VM, 7.23 ms in source, 2.84 ms in QuickJS and 1.65 ms in Lua. The script reads numeric literals from real Git history, excluding Git and diff parsing.

Compare the two VM columns to isolate collection policy. Differences on Git and TAK are small relative to run variation. The nursery cut late-hit time by **23%** and miss time by **21%**. In a separate profile, one TAK made 127,219 calls, allocated one continuation and never collected in the VM. A late hit entered and left bytecode 27 times, allocating 139 continuations. All 21 checked source and VM profiles agreed on function calls, continuation calls and captures.

## On real HTTP the nursery helped the slowest requests

One client requested the same three files from four Deno servers in shuffled blocks. Each run checked 3,000 timed responses per server after warmup. Each cell gives **first run / fresh-process repeat**, in milliseconds. JS here is a smaller Deno/V8 handler, not QuickJS. The Wisp builds run the actual development server in Wasm.

| Loopback GET | Median | p95 | p99 |
|---|---:|---:|---:|
| Source + nursery | 0.690 / 0.694 | 1.221 / 1.145 | 2.249 / 2.015 |
| VM full GC | 0.536 / 0.536 | 1.198 / 0.976 | 5.975 / 5.038 |
| VM + nursery | 0.533 / 0.532 | 1.061 / 1.051 | 2.233 / 2.305 |
| JS | 0.172 / 0.172 | 0.248 / 0.253 | 0.417 / 0.452 |

Bytecode cut median latency by about 23% with the nursery. Among VM builds the medians were nearly identical, but the nursery brought p99 down in both runs. These are sequential end-to-end latencies with warm files. They do not isolate individual GC pauses or measure concurrent throughput.

**Collection now runs during ordinary callbacks, but pins still grow.** In the separate probe, after 1,000 completed requests the VM held 1.97 MB before explicit collection, versus 38.80 MB in the historical probe below. After collection both held exactly 1,508,214 logical bytes and 2,007 pins. Releasing only the 2,000 new pins and collecting left 148,214 bytes. The collector must retain pinned callbacks. The host needs to release them when their promises settle.

## Historical baseline: source with the step clock

The remaining measurements predate bytecode and allocation-based collection. [Script timings](scripts.jsonl) · [Evaluator timings](evaluators.jsonl) · [HTTP timings](requests.csv) · [Heap probe](heap.jsonl)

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

In that build callbacks inhibited collection throughout the call. The current [web jet guard](../../../core/step.zig) protects only synchronous reentry. [The promise bridge](../../../web/js.wisp) still pins both success and error callbacks. Give those pins a lifetime tied to settlement, including the callback that never fires. Test concurrent requests, errors and deliberately persistent callbacks. This is a different retention path from the Lisp handler capturing old continuations.
