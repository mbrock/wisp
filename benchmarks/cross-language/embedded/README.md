# Bytecode Wisp: library, server and evaluator measurements

## Native Wisp cuts median file GET latency by 47–49% versus Wasm Wisp

The [native host](../../../HOST.md) and the development server ran the same [Wisp router](../../../core/lisp/routes.wisp) and [file routes](../../../web/static.wisp). A sequential loopback client timed 12,000 requests per server, restarted all servers and repeated. Native had the lower block median in 160/160 blocks against Wasm Wisp and 152/160 against direct JavaScript. [Run](native-http.csv.gz) · [Fresh processes](native-repeat.csv.gz) · [Reproduction](REPRODUCE.md#compare-native-http-with-deno)

| File GET, µs, run / repeat | Median | p95 | p99 |
|---|---:|---:|---:|
| Native Wisp, Zig HTTP | 164 / 149 | 252 / 231 | 336 / 319 |
| Direct JavaScript, Deno | 195 / 174 | 308 / 283 | 474 / 600 |
| Wasm Wisp, Deno | 320 / 279 | 568 / 486 | 954 / 1,355 |

This compares whole servers. Native reads from preopened files by offset. Both Deno servers call `Deno.readFile` by path on every request. None cache bodies. Deno Wisp also supports live development endpoints. The gap includes those differences, HTTP stacks, scheduling, the JS bridge and copying. It does not measure isolated interpreter cost or concurrent capacity.

[requests.py](requests.py) shuffles `/`, `/index.js` and `/demo.wisp` and server order in each block, discards one warmup block and checks status, content type, cache policy and every byte outside the timer. Each server gets an untimed 404 too. Linux x86-64 Xeon, Zig 0.16.0 ReleaseFast bytecode with the default nursery, Deno 2.9.6, one CPU for servers and another for the client. Absolute times varied even across fresh processes.

## Native Wisp runs the same bytecode workloads 1.52–1.82× as fast as Wasm

The language comparisons below use the **optimized native CLI**. The earlier HTTP comparisons below use **Wisp compiled to WebAssembly in Deno**. Here we time the same Wisp programs and input on both, with the same number of repetitions in each pair. Native won all 90 bytecode pairs and all 90 source pairs. This measures evaluation, not HTTP latency.

Median µs/job, ten shuffled blocks. Linux x86-64 Xeon, Zig 0.16.0 ReleaseFast, native LLVM and the development server's wasm32-wasi module on Deno 2.9.6 (V8 15.0). Both use the same frozen library, stock columns and 1 MiB nursery. [360 samples](hosts.jsonl) · [Reproduction](REPRODUCE.md#compare-native-and-wasm-evaluation)

| Job | Native bytecode | Wasm bytecode | Wasm / native | Native source | Wasm source |
|---|---:|---:|---:|---:|---:|
| Indexed `/` | 2.47 | 4.51 | 1.82× | 7.60 | 12.7 |
| Indexed `/things/alice` | 5.31 | 9.47 | 1.78× | 34.5 | 67.7 |
| Linear hit | 5.87 | 10.2 | 1.74× | 75.6 | 148 |
| Linear miss | 3.56 | 6.33 | 1.78× | 46.5 | 91.2 |
| Summarize 20 Git changes | 2.36 | 3.88 | 1.65× | 47.7 | 89.9 |
| Summarize 1,000 Git changes | 93.1 | 152 | 1.63× | 2,534 | 4,721 |
| List pipeline | 29.6 | 48.4 | 1.64× | 318 | 648 |
| Join and split 128 fields | 51.5 | 78.9 | 1.53× | 392 | 772 |
| TAK | 3,511 | 5,320 | 1.52× | 36,584 | 74,798 |

[hosts.py](hosts.py) sends the same setup, warmup and checked batch to [native](host.zig) and [Wasm](host.mjs). Each sample starts with a fresh Wisp heap, collects after setup, then runs a shorter warmup. The Wasm process keeps the module loaded and we discard the first pass on both hosts. The clocks surround one unbounded evaluation per batch, including the guest loop, collections and one final answer check. They exclude process and module startup, parsing and host I/O. This compares two actual builds with different allocators and code generators, not the isolated cost of an instruction or JS call.

The two indexed cases run `defroute`, `%dispatch`, matching and the `:respond` prompt from the [Wisp router](../../../core/lisp/routes.wisp), with the 14 file patterns from the [development server](../../../web/static.wisp) and one parameter route. The test replaces file I/O with a vector write and checks the selected route or bound string. The linear cases use different patterns and inputs. The roughly 2 µs difference for `/` does **not** predict the speed of a native server: the real 266 µs Wasm GET also constructs request and response objects, crosses the JS bridge, reads the file and uses a socket.

## Wisp approaches QuickJS on Git summaries, but trails on strings and routing

At `d28d519`, bytecode Wisp took **87.7 µs** to summarize 1,000 real Git changes. QuickJS took 84.2 µs, Lua 27.0 µs and V8 2.76 µs. Wisp came within 4.1% of QuickJS here, with overlapping ranges and four wins in 12 blocks. On the other six jobs Wisp lost every block to QuickJS. Lua beat Wisp by 2.65–9.85×. Direct JavaScript on V8 was fastest on every repeated job.

Median **µs per additional job**, including the guest loop, compilation during the batch and collections. Lower is better. Linux x86-64 Xeon, Zig 0.16.0 ReleaseFast with [LLVM](../../heap/README.md), stock columns, 1 MiB nursery, same frozen boot image for both Wisp builds. Bytecode is opt-in. Lua is PUC Lua 5.5.1. QuickJS 2026-06-04 and Deno 2.9.6 (V8 15.0) run the same JS workload functions. [888 checked processes](engines.jsonl) · [Reproduction](REPRODUCE.md#compare-wisp-lua-quickjs-and-v8)

| Repeated job | Wisp source | Wisp bytecode | Lua | QuickJS | JS on V8 |
|---|---:|---:|---:|---:|---:|
| Summarize 20 Git changes | 49.0 | 2.35 | 0.617 | 1.89 | 0.068 |
| Summarize 1,000 Git changes | 2,711 | 87.7 | 27.0 | 84.2 | 2.76 |
| Map, mirror, filter and count 64 items | 330 | 28.9 | 7.12 | 16.0 | 1.02 |
| Join and split 128 fields | 398 | 48.5 | 18.3 | 7.47 | 4.69 |
| Match last of eight routes | 76.4 | 5.86 | 0.595 | 1.05 | 0.061 |
| Reject all eight routes | 46.4 | 3.54 | 0.428 | 0.838 | 0.027 |
| TAK (18, 12, 6) | 37,457 | 3,414 | 1,180 | 1,905 | 217 |

[measure.py](measure.py) shuffles the workload order, then shuffles each workload's single and batch processes across engines in each of 12 blocks. It subtracts the time of one job from the batch time in the same block and divides by the extra jobs. The table reports medians of those estimates with no trimming. V8 stores results in a rotating array so they escape the loop. All engines check the final output, including all 128 fields. `changes-1000` ranges were 86.1–96.3 µs in bytecode and 83.0–97.7 in QuickJS.

These are application comparisons. The Git task starts with pre-parsed numeric pairs. Wisp traverses lists, Lua and JS arrays. The [list pipeline](../../../core/lisp/repo-benchmarks.wisp) uses higher-order Lisp operations, [Lua](pipeline.lua) uses loops and `table.move`, and [JS](pipeline.js) uses array methods. The [string job](fields.wisp) builds a 320-byte string and splits it again. [Lua](fields.lua) uses plain substring search and [JS](fields.js) calls `join` and `split`. These CLI batches use a different driver and iteration count than the native library experiment below.

The route cases use pre-split paths and the original linear search, not the indexed HTTP server. Wisp handles mismatches with effects. Lua and JS check array lengths first and use ordinary returns. The [ordinary-return Wisp control](return.wisp) took 4.22 µs for a hit and 2.27 µs for a miss. It also changes traversal, so the difference doesn't isolate the cost of effects.

**Startup reverses the V8 comparison.** Running the 1,000-row script once in a fresh process took 1.51 ms in Lua, 2.60 ms in bytecode Wisp, 2.63 ms in QuickJS, 6.91 ms in Wisp source and 17.93 ms in Deno. This includes process launch, loading the script, parsing the literals, execution, printing and exit. It measures CLI use, not an already embedded runtime.

## Turning off the V8 JIT barely changes string time

In a [separate 12-block control](engines-jit.jsonl), Deno ran identical scripts with and without `--v8-flags=--jitless`. Here we timed just the second half of each batch inside the process. Disabling the JIT slowed the Git loop **23.9×** (2.36 → 56.3 µs) and the late hit **16.6×** (0.050 → 0.833 µs), but join and split only **1.04×** (4.54 → 4.72 µs). The JS string workload spends little time in user-written loops. V8 keeps its built-in operations even with the JIT off. This control doesn't measure what compiling Wisp to machine code would save.

## The Wasm file server adds about 96 µs over direct JavaScript

Both Wisp builds run [the development server](../../../web/dev-server.wisp) in Wasm under Deno. The [direct JS handler](files.js) uses the same host, file reads and response headers, without Wisp's live endpoints, effects or bridge. One keep-alive client checked status, headers and bytes for `/`, `/index.js` and `/demo.wisp`, plus an untimed 404. We measured 12,000 GETs per server twice in 80 shuffled blocks per run. These are loopback latencies, not concurrent throughput. We didn't run Lua or QuickJS HTTP servers. [Run](engines-http.csv.gz) · [Fresh processes](engines-repeat.csv.gz)

| Server | Median ms, run / repeat | p95 ms | p99 ms |
|---|---:|---:|---:|
| Direct JavaScript | 0.170 / 0.171 | 0.248 / 0.261 | 0.355 / 0.375 |
| Wisp bytecode | 0.266 / 0.266 | 0.408 / 0.431 | 0.729 / 0.747 |
| Wisp source | 0.284 / 0.280 | 0.432 / 0.453 | 0.723 / 0.731 |

Direct JS beat bytecode in all 160 blocks on median latency. Bytecode beat source in 133. Changing evaluator saved just 14–18 µs on this file-serving path. The end-to-end gap includes routing, callbacks, conversions and host work; these timings don't partition it. The slowest requests deserve separate attention: bytecode p99 was about twice the JS value and p99.9 was 7.6 ms versus about 1 ms.

## Less copying in Lisp, 19–20% lower median HTTP latency

The [library](../../../core/lisp/base.wisp) still implements list construction, splitting, joining and short-circuiting in Lisp. `or` previously expanded the successful test twice, and `and` repeated a failing test. Folding eight operands from the left ran the first decisive expression **128 times**. Right-nested branches now evaluate it once. A fresh uninterned binding preserves the value of `or`, even when a captured continuation returns a different answer on each resume.

Native Linux Xeon, Zig 0.16.0 ReleaseFast with LLVM, 1 MiB nursery. Medians in µs/job over 12 shuffled blocks. Each timed batch starts cold, includes compilation and GC, and checks the final result outside the timer. Bytes are logical heap growth for one job in a separate bytecode run without a collection. [Samples](library-native.jsonl) · [Replay](REPRODUCE.md#measure-library-and-server-changes)

| Workload | Source µs, old → new | Bytecode µs, old → new | Bytecode speedup | Bytes, old → new |
|---|---:|---:|---:|---:|
| Append 32 singleton lists | 1,635 → 66.6 | 446.6 → 6.84 | **65.3×** | 135,116 → 1,224 |
| Map, mirror, filter and count 64 items | 489 → 332 | 80.7 → 29.6 | **2.73×** | 19,124 → 2,204 |
| Join and split 128 fields | 478 → 411 | 278 → 42.3 | **6.58×** | 129,697 → 6,261 |

All six comparisons won 12/12 blocks. The append stress case exposes two problems: copying ever-longer prefixes and re-entering the variadic wrapper at every cell. The new helper recurses directly and copies each prefix once. The VM can bind `&rest`, `&body` and omitted optionals, including through `apply`. The list pipeline now exits bytecode zero times instead of 65. The 65× result applies to many short lists, not arbitrary list programs.

The original release binary **crashed** on the new string workload. GDB traced the invalid read to `STRING-SLICE` growing the pool while copying from it. The native control is `4ef3c40` plus only the slice repair from `95ee773` and the common benchmark driver. The new library joins through one `string-append` and searches the original string by byte offset. It writes 513 string bytes instead of 45,117: 320 for the joined result and 193 for its fields. Splitting on an empty separator now signals `empty-separator` instead of recurring forever.

The original linear router benchmark still exercises effects. Its hit fell from 6.46 to 5.92 µs, backquote expansion from 11.84 to 11.16 µs and deep resume from 10.65 to 10.05 µs. **TAK regressed 2.6%**, from 3.118 to 3.199 ms, losing 10/12 blocks despite identical allocation and call counts. These small differences don't isolate individual VM changes.

## The HTTP gains came mostly from dispatch and the JS bridge

Each stage adds one change to the preceding server. [First run](library-http.csv.gz) / [fresh processes](library-repeat.csv.gz): 80 shuffled blocks each, 12,000 sequential loopback GETs per stage per run. Each response includes a real file read. The client verified headers, status and body. This measures Deno 2.9.6 and Wasm with bytecode enabled, not concurrent throughput.

| Cumulative stage | Median ms | p95 ms | p99 ms |
|---|---:|---:|---:|
| Persistent VM (`4ef3c40`) | 0.326 / 0.322 | 0.501 / 0.521 | 1.078 / 1.040 |
| New library and VM | 0.319 / 0.312 | 0.507 / 0.522 | 1.289 / 0.992 |
| Indexed Lisp router | 0.296 / 0.289 | 0.476 / 0.479 | 1.350 / 0.897 |
| Streamlined JS bridge | **0.262 / 0.260** | **0.420 / 0.430** | 1.109 / 0.785 |

The final build beat the original median in 153 of 160 blocks. P99 went in opposite directions, so no consistent tail improvement. The [router](../../../core/lisp/routes.wisp) groups consecutive literal routes by method and path byte length at registration. It still compares strings inside a bucket. Symbolic routes split the groups to preserve installation order, and any handler can decline via `route-mismatch`. The [bridge](../../../web/wisp.js) reuses codecs and snapshots argument words once before conversion can reenter Wasm.

The index and library occupy more space at rest. At six [forced collections](library-steady.jsonl) from GET 1 through 30,000 we saw **84,674 live Wisp bytes** (previously 79,355), one pin, eight JS handles and no retained output chunks. This does not bound process RSS or host allocations. The following sections record earlier experiments against their own controls.

## Reusing code across calls cut median HTTP latency by 14–16%

The first router measurements timed a Wisp loop. An embedder often starts a new evaluation per event. **A separate evaluation for each late hit used to cost 33.66 µs. It now costs 7.40 µs**, close to the 6.98 µs loop. A heap now owns up to 64 plans. A [write barrier](../../../BYTECODE.md#keep-code-between-calls-without-keeping-requests-alive) handles live edits, including edits during a synchronous JS callback.

The real Deno server uses two calls per file GET: dispatch and file completion. In the middle build we forced the new VM to discard its cache on leaving each unbounded evaluation. That kept the other changes, including reuse across browser jets within a call. Almost all the median gain required **keeping the cache across calls**.

| Server | Median ms | p95 ms | p99 ms |
|---|---:|---:|---:|
| Previous (`93c2f49`) | 0.419 / 0.409 | 0.704 / 0.678 | 1.180 / 1.136 |
| New, discard after each evaluation | 0.412 / 0.405 | 0.675 / 0.679 | 1.245 / 1.113 |
| Persistent (`c42e830`) | **0.351 / 0.352** | **0.595 / 0.613** | **1.110 / 1.009** |

[Run](plans-http.csv.gz) / [fresh processes](plans-repeat.csv.gz). Each timed 12,000 sequential keep-alive GETs per server in 80 shuffled blocks after warmup. The client checked headers and every byte of three files. The persistent server beat the old median in 73 and 71 blocks and the discard control in 70 blocks both times. P99 fell 6% and 11%, but `/` alone got worse on the repeat. P99.9 remained around 8–9 ms. This measures loopback latency, not concurrent throughput.

Separate, untimed probes explain the change:

- In 3,000 GETs, [162,006 compilations](plans-before.jsonl) became [748](plans-after.jsonl). The probe counted distinct body and parameter identities afresh after each collection, including minors. Both runs saw 17 minors, no full collections and 748 new identities after warmup. The new build compiled each once in this trace. Editing a pair or exceeding the cache can still cause recompilation without GC.
- In 6,000 GETs, V8 attributed [452 of 5,094](plans-cpu-before.json) non-idle leaf hits to `bytecode.Compiler.*` before and [5 of 3,005](plans-cpu-after.json) after. These are samples, not precise time shares. `getVector` and `getString` still account for 296 hits together in the new profile.
- From the first through the [30,000th GET](plans-steady.jsonl), each forced full collection left **79,355 live Wisp bytes, one pin and eight JS handles**. The Wasm memory buffer stayed at 21,626,880 bytes from request 1,000 onward. The live byte count excludes host storage for code, which an idle full collection releases.

## A long Wisp loop already amortized compilation

Median µs/job in 12 shuffled blocks. Each separate evaluation reuses the same parsed one-job expression and starts a fresh run. The loop uses the original benchmark driver. Both include compilation, allocation and collection. [Native samples and counters](plans-native.jsonl) · [Reproduce](REPRODUCE.md#measure-persistent-compilation)

| Job | Separate, old → new | Plans, separate | One loop, old → new |
|---|---:|---:|---:|
| 3,200 late hits | 33.66 → 7.40 | 64,000 → 41 | 7.01 → 6.98 |
| 5,000 misses | 29.71 → 4.30 | 95,000 → 57 | 4.23 → 4.28 |
| 5,000 escaping `let` closures | 12.80 → 0.79 | 30,000 → 6 | 0.65 → 0.71 |
| 1,200 resumes through 64 additions | 27.27 → 12.41 | 13,200 → 81 | 13.51 → 13.30 |

Separate evaluations won every paired block. The batch control showed no general speedup and the small closure loop had a slower median. The two drivers do different work for deep resumes: the loop shares an outer handler, whereas separate evaluations install one each. Within each driver, function calls, captures and resumes matched. One loop of late hits still compiled 20 plans and collected once. All four new native profiles peaked at 218,160 bytes of arena capacity, including registers and frames. Persistence keeps that storage between calls.

Linux Xeon, Zig 0.16.0 ReleaseFast, native LLVM, Wasm on Deno 2.9.6, same frozen library and 1 MiB nursery. No timing run included the compiler counter imports, V8 profiler or forced collections.

## The router allocates one closure instead of 27

**Native route matching took 12–15% less time on a late hit and 20–21% less on a miss.** Each won 23 of 24 paired blocks. The largest gain was elsewhere: returning a closure over a `let` binding and mapping it over four offsets took half the time in both runs. We did not retime HTTP for this change.

Medians in µs per job, first run / repeat. Each used 12 randomized blocks on one Linux Xeon core, Zig 0.16.0 ReleaseFast with LLVM, stock columns, bytecode and a 1 MiB nursery. The clock includes compilation and collection inside one evaluation, excluding process startup, setup and parsing. The middle column changes only the VM. [Run](closures-bench.jsonl) · [Repeat](closures-repeat.jsonl) · [Profiles](closures-profile.jsonl) · [Reproduce](REPRODUCE.md#measure-closures-and-lexical-scopes)

| Job | Before (`c032d00`) | New VM, old library | New VM and `send!` |
|---|---:|---:|---:|
| Last of eight routes | 7.52 / 7.39 | 6.93 / 6.95 | **6.37 / 6.47** |
| Reject all routes | 4.86 / 4.87 | 4.31 / 4.36 | **3.84 / 3.90** |
| Escape a `let`, map four values | 1.187 / 1.168 | 0.601 / 0.587 | **0.592 / 0.584** |
| Close over a parameter | 0.221 / 0.210 | 0.216 / 0.213 | 0.218 / 0.213 |
| Immediate resume | 2.33 / 2.36 | 2.35 / 2.38 | 2.31 / 2.35 |
| Resume through 64 additions | 10.60 / 10.57 | 10.57 / 10.60 | 10.69 / 10.44 |
| List pipeline | 81.9 / 81.1 | 85.1 / 82.1 | 81.2 / 83.0 |
| TAK | 3,194 / 3,224 | 3,208 / 3,156 | 3,133 / 3,168 |

The [router](../../../core/lisp/repo-benchmarks.wisp) installs nine prompts. The VM can call their anonymous thunks and handlers directly, which removes 18 heap functions. Keeping the missing-tag error inside [send!](../../../core/lisp/base.wisp) removes eight fallback closures, eight parameter scopes and eight calls to `send-or-invoke`. The remaining closure is the `for-each` callback. With no intervening GC, a single hit or miss grew the heap by **1,304 → 944 → 528 bytes**. A batch of 3,200 hits collected three, two and one times respectively. Each build still made 25,600 logical captures.

The [offset reader](../../../core/benchmark.zig) still creates 5,000 real closures in 5,000 jobs. Compiling captured `let` scopes removed 5,000 exits to source and reduced continuation frame allocations from 24,998 to one. Every paired block improved. The compiler already handled closures over parameters, and the control workloads show no clear general speedup. Separate profiles checked calls, searches, captures, resumes and boundaries for 22 single jobs and eight batches within each boot image.

## Earlier HTTP results: 0.41–0.42 ms without retaining completed requests

**p99 fell 33% and 26% in two fresh processes.** Releasing promise callbacks helped the tail. Most of the median improvement came later, when the router stopped formatting two debug records per request. The fixed server returned to exactly 79,219 logical bytes after 30,000 GETs. The simpler JavaScript handler still wins on latency.

## The median and the tail improved for different reasons

Milliseconds, first run / fresh-process repeat. Each run shuffled 20 blocks of 150 sequential keep-alive GETs per server after 150 warmups. The client checked status, headers and every byte of `/`, `/index.js` and `/demo.wisp`. Same files and Deno 2.9.6 throughout. The Wasm builds use Zig 0.16.0 ReleaseFast, bytecode, a 1 MiB nursery and the same boot image. [Run](callbacks.csv) · [Repeat](callbacks-repeat.csv) · [Reproduce](REPRODUCE.md#trace-callbacks-and-slow-requests)

| Server | Median | p95 | p99 |
|---|---:|---:|---:|
| Previous router (`d396fc3`) | 0.458 / 0.478 | 0.814 / 0.991 | 2.280 / 2.539 |
| New promise bridge, old Wasm | 0.466 / 0.488 | 0.783 / 0.946 | 1.804 / 2.162 |
| Also compact strings and unwind host errors | 0.471 / 0.496 | 0.785 / 0.961 | 1.848 / 2.165 |
| Also fix output, drop debug prints and release socket listeners | **0.405 / 0.423** | **0.647 / 0.895** | **1.536 / 1.878** |
| Deno JS control | 0.175 / 0.189 | 0.287 / 0.330 | 0.455 / 0.526 |

With the bridge alone p99 fell 21% and 15%, but the median rose about 2%. Compaction fixed memory growth without a visible speed win. The final step cut median latency 14–15% relative to the preceding row. No sockets connected during these measurements. The former router called `print` twice on every request, even in ReleaseFast. The old output adapter hid both lines. The final server still logs errors and startup.

Against the first row the overall median fell about 12%. **Outliers remain:** the worst response in the second run took 18.84 ms versus 18.61 ms before. Only 30 observations per run lie above p99. These are warm loopback latencies, not throughput, and they do not diagnose the smaller p99 change in the earlier VM experiment retroactively.

## The worst old pause was real, but most slow requests did not collect

A [separate trace](callbacks-trace.csv) bracketed `Step.collect` in Wasm, timed both `wisp_call` entries and the enclosing Deno handler, and paired each response with its client clock. Over 12,000 GETs per server, time inside Wisp collections fell **228 → 35 ms**. The four previous full traces took 5.23, 9.85, 19.58 and 41.25 ms as pins accumulated. The last accounted for 41.25 of the worst 42.35 ms GET. The final server had two full traces (5.79 and 0.49 ms). Median time in minor GC on requests that had one fell from 1.16 to 0.15 ms.

| Slowest 120 GETs per server | With Wisp GC | Mean total | GC | Other time in calls | Handler outside calls | Outside handler |
|---|---:|---:|---:|---:|---:|---:|
| Previous | 33 | 6.19 ms | 1.16 | 2.18 | 0.16 | 2.70 |
| Final | 7 | 3.43 ms | 0.19 | 1.40 | 0.13 | 1.71 |

These are **means within the slowest 1%**, not percentiles to add together. Calls include synchronous JS imports. The gap includes scheduling and the portion of the file wait outside those calls. The remainder includes the HTTP stack, client and instrumentation. Clocks measure elapsed time, including preemption. The slowest final GET took 13.41 ms, of which 11.33 ms fell outside the handler. It had no Wisp GC.

## The earlier profile pointed to bridge copies and recompilation

A separate [V8 sampling profile](callbacks-cpu.json) during 6,000 GETs attributed 4,560 non-idle leaf hits: 2,064 in Wasm (45%), 774 in `wisp.js` (17%) and 569 in the native asynchronous file-read operation (12%). The rest include Deno, V8 and HTTP. Four of 8,442 samples lacked a leaf hit and 3,878 were idle. These counts describe typical work, not the cause of any individual stall.

`getVector` alone had 264 hits. It builds an array, slices it, then maps it before the caller converts each argument. Measure removing redundant copies while preserving a stable snapshot across JS reentry. `bytecode.Compiler.*` had 362 hits. This version dropped plans across browser jets. Neither improvement would remove the 50% of slow-request time spent outside the handler.

## Three different owners kept memory alive

1. Each `/` request left two pinned continuations and four JS objects reachable. At 1,000 requests, [releasing just those pins](callbacks-before.jsonl) and collecting took the heap from 1,464,519 to 148,519 bytes. The [bridge](../../../web/js.wisp) now releases each fresh pin even when its handler never runs. Persistent listeners survive until explicitly released. The HTTP listener is the sole remaining pin.
2. With [only that web change](callbacks-pins.jsonl), the heap still grew 53 bytes per `/` because the collector saved the entire string buffer. Full collections now copy live bytes; minors preserve offsets. The [intermediate](callbacks-bridge.jsonl) and [final](callbacks-after.jsonl) heaps each returned to their own exact baseline through 10,000 GETs, including 32 outstanding at once. The final one held eight JS objects and 6,995 string bytes.
3. The WASI writer searched only byte zero for a newline. A [server-only probe](callbacks-memory.jsonl) found 60,082 queued output chunks after 30,000 GETs. Changing [only the writer](callbacks-flushed.jsonl) drained all of them with both prints still enabled. After V8 GC the JS heap used 3.97 MB instead of 16.55 MB. On the [final server](callbacks-steady.jsonl) it used 3.91 MB. RSS rose from 60 to 137 MB, but changed less than 1 MB between 20,000 and 30,000 requests. Reserved memory is not live heap.

The [callback checks](../../../web/callbacks.mjs) also cover rejection, JS throws, collection during two pending promises, nested waits, repeated listeners and sockets that never open. Chromium held 37 pins connected and 34 between connections across five reconnects. Arbitrary user callbacks still need an owner. A never-settling promise can hold its pins, and the 27-bit pin ID counter still imposes a lifetime limit.

## The original two-prompt router fits in one bytecode entry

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

At this stage the hit made 209 function calls and eight logical captures. The handlers return a constant or the request, so no code can observe a snapshot. One hit went from 27 exits to zero, and from 139 heap continuation allocations to one. Even **3,200 hits** needed just one such allocation for the whole batch, versus 475,486 before. Collections fell from 29 to three. This version still created 27 closures per hit.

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

Median latency fell 9–11% overall. The early `/demo.wisp` match barely changed or got slightly slower. The late `/` match fell from 0.570 to 0.492 ms and from 0.639 to 0.563 ms. **p99 rose in both runs.** These timings include the bridge, file reads and HTTP. They don't measure concurrent throughput or isolate pauses. The separate missing-route check now returns `404 no route` instead of 500: the bridge handles empty argument vectors and the router sends the result to `:respond`. All three builds predate the callback fix.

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

**This version collected during ordinary callbacks, but pins still grew.** In the separate probe, after 1,000 completed requests the VM held 1.97 MB before explicit collection, versus 38.80 MB in the historical probe below. After collection both held exactly 1,508,214 logical bytes and 2,007 pins. Releasing only the 2,000 new pins and collecting left 148,214 bytes.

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

The last collection reclaimed **1,360,000 logical bytes**. The remaining 53,000 bytes match growth in the byte buffer that the old collector preserved wholesale. RSS did not fall. The probe served and checked another page after releasing the handles. A blanket release would be unsafe with outstanding work.

In that build callbacks inhibited collection throughout the call. The current [web jet guard](../../../core/step.zig) protects only synchronous reentry. The promise pin leak was a separate retention path from the Lisp handler capturing old continuations.
