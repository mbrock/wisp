# Wisp's heap: use rows to evaluate, columns to inspect

**If I were starting over, I'd keep the 32-bit words, per-type tables and explicit control state. I'd choose layout per table at compile time, starting with rows for pairs, continuation frames and word-vector descriptors on Xeon.** Keep the columnar tape and Arrow schema. Make the inspector work from a snapshot, with a way to request just the columns it needs. For today's browser, keep real columns until clients no longer depend on writable column pointers. No production default changes in this experiment.

Rows cut evaluation time by **12.0% on Xeon, 4.75% on Apple ARM and 10.1% on Wasm/V8** relative to Wisp's `MultiArrayList` columns. Making column access cheaper erased the ARM advantage and roughly halved the Xeon one. When the job was finding all frames with a given `fun`, direct columns processed **6.3 times** as many frames per second as rows with the same vector algorithm. The decision turns on how often you ask that question compared with how often you execute a frame.

[Reproduce the experiments](REPRODUCE.md) · [Raw measurements](raw/) · [Per-case timings, pauses and memory](cases.csv) · [Analysis and plots](analyze.py)

## What the interpreter actually reads

In [word.zig](../../core/word.zig), a reference contains a five-bit tag, a 26-bit index and a one-bit collection era. The tag chooses one of ten tables. The index selects one of up to 67,108,864 positions per type, subject to allocation and implementation limits. There is no per-object header or extra object-table pointer chase. This is a compressed reference, not a truncated machine address. A cons costs 8 bytes and a continuation frame costs 20 in **both** layouts. Homogeneity and compactness do not require columnar storage.

[heap.zig](../../core/heap.zig) stores each table in one growing allocation. In stock Wisp the first `capacity` words of the pair table are cars, the next `capacity` are cdrs. A row table interleaves them. Byte and word vectors have two-word descriptors; their payloads already live in separate linear buffers. Package lookup follows a cons chain, reads symbol string descriptors and compares bytes. It does not scan a dense symbol column.

[step.zig](../../core/step.zig) operates on an active six-word run (`exp, val, err, env, way, meta`). The run can be represented in the heap, but a step doesn't fetch six table columns to get its registers. `way` links ordinary five-word frames (`hop, env, fun, acc, arg`); `meta` links prompt, binding and resume boundaries. [Capture](../../core/continuation.zig) searches boundaries and freezes a prefix of the frame table by moving a watermark. Composition copies a meta prefix; updates to frozen frames use copy-on-write. Lexical storage stays shared. A single-frame dispatch often needs several fields, whereas searching a chain can need only `hop`.

[Tidy](../../core/tidy.zig) flips the era, forwards reachable records using the old record's first two words, and scans to-space using **a cursor per type** plus one for vector words. It drains a table, visits other tables, then repeats until all are quiet. That's Cheney-style copying without a single global breadth-first order. Forwarding a child can grow the table currently being scanned. The scanner must reacquire the destination cell after the recursive work. Word payloads move; byte descriptors move but the byte buffer survives wholesale. A compacted heap can still retain dead string bytes. Unbounded evaluation normally collects every 100,000 steps, or on request, rather than at a byte threshold.

These observations give competing predictions. Narrow words should help large working sets but cost address arithmetic. Grouping by type should help homogeneous walks and hurt some alternating ones. Rows should help dispatch and copying; columns should help projected scans. Copying should help *if the next walk agrees with the copy order*. If frames alone explain the row advantage, moving only `ktx` should recover it.

## A second column implementation changed the conclusion

All four builds use the same evaluator, tags, roots, traversal order, vector payloads, allocator and capacity growth rule. There is no runtime layout switch. `soa` is the stock Zig container behind the shared accessors; `aos` stores rows in all ten tables; `frames` changes only `ktx` to rows. `flat` uses the same custom allocation code as `aos` but computes a field's base as `words + field_number * capacity`. This works because every field is a `u32`. It preserves the physical column layout. The custom stores match Zig's allocate-copy-free growth rather than using `ArrayList`'s different resize behavior.

![Paired evaluation time relative to stock columns; bars are 95% block bootstrap intervals](evaluator.png)

Each point gives equal weight to 14 Lisp workloads. Times below are ratios, **lower is better**. Brackets on the last column compare the two custom stores directly. That is the closest physical-layout comparison, though the compiler still generates different code for each.

| Target | Frame rows / stock | Direct columns / stock | Rows / stock | Rows / direct columns [95%] |
|---|---:|---:|---:|---:|
| Xeon | 0.972 | 0.935 | 0.880 | 0.941 [0.926, 0.953] |
| Xeon, no timing hooks inside evaluation | 0.978 | 0.942 | 0.892 | 0.947 [0.938, 0.957] |
| Apple ARM | 1.002 | 0.953 | 0.953 | 1.000 [0.996, 1.003] |
| Wasm, V8 on Xeon | 0.964 | 1.002 | 0.899 | 0.898 [0.871, 0.926] |

The Xeon result wasn't one slow benchmark. Median paired row/stock ratios ranged from 0.860 for lookup eight environments out to 0.906 for deep effects. The library list pipeline, backquote and both router cases were between 0.878 and 0.888. An earlier session on another vCPU put rows at 0.887 of stock and 0.965 of direct columns. Treat a few percentage points as sensitive to the run environment. Against the **untouched** `35552fbe` executable built with the same image, the 13 shared cases without hooks gave 0.987 [0.979, 0.996] for the new stock control, 0.929 for direct columns and 0.890 for rows. The abstraction did not slow the baseline to create the effect.

On ARM, the tie conceals opposing effects. Relative to direct columns, rows took 6.4% less time creating closures but 4.2% more time on iterative list division (paired geometric means). Don't transfer an x86 win to every Wisp host. The Wasm run used WASI and eager V8 compilation, not the browser's DOM bindings or a browser startup benchmark.

### Three row tables beat all ten in a fresh Xeon run

Zig can [choose rows independently for any table](REPRODUCE.md#choose-rows-per-table). The build derives the legal table names from the pointer tags. Each `Tab(tag)` resolves its storage type at compile time, so a field access never asks which layout is active. For example, `-Dlayout=flat -Drows=duo -Drows=ktx -Drows=v32` puts pairs, continuation frames and word-vector descriptors in rows. Vector contents stay in their existing word buffer. The other seven tables use direct columns.

The [first sweep](raw/mixed.jsonl) tried all eight combinations of those three switches plus all rows, with LLVM, GC clocks, 14 programs and 12 randomized blocks. Each column below divides time by the corresponding time with all tables in direct columns. The `ktx` row differs from the earlier `frames` preset because the other tables here use direct rather than stock columns.

| Tables in rows | Wall time [95%] | Outside GC | In GC |
|---|---:|---:|---:|
| None | 1.000 | 1.000 | 1.000 |
| Pairs | 0.990 [0.979, 1.002] | 0.993 | 0.970 |
| Frames | 0.961 [0.941, 0.983] | 0.955 | 1.001 |
| Vector descriptors | 0.978 [0.968, 0.988] | 0.977 | 0.991 |
| Pairs + frames | 0.971 [0.960, 0.980] | 0.972 | 0.968 |
| Pairs + vector descriptors | 0.977 [0.965, 0.988] | 0.979 | 0.964 |
| Frames + vector descriptors | 0.956 [0.944, 0.968] | 0.953 | 0.988 |
| All three | **0.939 [0.927, 0.950]** | 0.936 | 0.962 |
| All ten | 0.954 [0.939, 0.971] | 0.954 | 0.960 |

Frames alone saved 4.5% outside GC and almost nothing inside. Pairs alone showed the opposite pattern, saving 3% inside GC and little outside. The three-table mix had the lowest wall time, but we picked it after seeing these numbers and its paired ratio to all rows was 0.984 [0.968, 1.001].

I kept just that mix and both controls for [16 new randomized blocks](raw/confirm.jsonl) without GC clocks or semantic counters. The mix took **0.945 [0.931, 0.956] of direct-column time and 0.981 [0.972, 0.989] of all-row time**. All 14 median paired ratios favored the mix over direct columns. The same programs and machine limit the conclusion. We didn't search all 1,024 combinations, and each choice also changes generated code. For example, the mixed `step.attemptOneStep` had the same three conditional moves and 37 call sites as all rows, but occupied 43 more bytes. These data don't establish why the seven remaining tables did better in columns.

Both the pair-and-frame build and the three-table build produced the same four tape snapshots and Arrow file as stock, byte for byte. The three-table mix still requires gathering `ktx` fields for a columnar export. If zero-copy frame queries matter more than evaluation, the pairs-plus-descriptors mix keeps frame columns and saved 2.3% against direct columns in the first sweep only.

### Zig's code generator changes the apparent payoff from rows

**The Linux results above used LLVM.** `native` names the target CPU. Zig 0.16.0 reported `stage2_llvm` for `-OReleaseFast` on this host. Forcing `-fllvm` reproduced the `.text` machine code of all four plain builds byte for byte. Forcing `-fno-llvm` selected Zig's own `stage2_x86_64` generator at the same optimization setting.

| Code generator | Stock TAK | Row TAK | Direct columns / stock | Rows / stock [95%] |
|---|---:|---:|---:|---:|
| LLVM | 53.68 ms | 48.05 ms | 0.965 | 0.903 [0.882, 0.929] |
| Zig x86-64 | 929.10 ms | 509.03 ms | 0.727 | 0.560 [0.550, 0.572] |

TAK times are medians. Ratios cover all 14 programs in a [separate six-block sweep](raw/backends.jsonl) with shorter loops. On stock columns, Zig's x86-64 backend took **15.53×** LLVM time [15.30, 15.80]. Rows cut time by 44% there, versus 9.7% under LLVM. The x86-64 binary has 60 direct call sites targeting ten `Heap.row` specializations; the LLVM binary has none. Those are static counts, not a breakdown of runtime. Use the optimizing backend for layout decisions and report the backend alongside the optimization setting. [Reproduce the comparison](REPRODUCE.md#isolate-the-zig-code-generator-on-linux-x86-64).

### The evidence points to instruction cost before cache misses

In the Xeon `step.attemptOneStep` disassembly I counted 12 conditional moves for stock, 2 for direct columns and 3 for rows. One stock field load looked like this after extracting the index:

```asm
lea    rdi,[rax+rcx*4]       ; base + capacity words
test   rcx,rcx
mov    r8d,0x4
cmovne r8,rdi
mov    r8d,[r8+rbx*4]
```

Zig 0.16's `multi_array_list.zig` handles zero capacity when making a slice. The generated code here selects a fallback pointer even though a valid object reference implies a nonempty table. The direct version can compute the address and load. This motivated `flat`. The experiment changes other details including how growth copies fields, so the recovered time cannot all be assigned to that one instruction sequence. A conditional move isn't a branch misprediction.

The VM did not expose hardware performance counters. **These are Cachegrind simulations, not retired hardware instructions or observed cache events.** Each cell is the incremental cost of doubling a run, stock → rows. The baseline x86 build differs from the native timing build.

| Additional work | Instructions, M | Data refs, M | L1 data misses, k | Branch mispredicts, k |
|---|---:|---:|---:|---:|
| 20,000 unary calls | 87.8 → 76.2 | 39.6 → 33.5 | 216.9 → 216.8 | 367.8 → 387.3 |
| 100 deep effects | 56.0 → 47.2 | 26.3 → 21.9 | 186.3 → 182.4 | 263.7 → 262.7 |
| 100 late route hits | 101.2 → 86.5 | 45.7 → 37.7 | 345.8 → 339.1 | 643.3 → 641.3 |
| 20 library pipelines | 123.6 → 106.6 | 55.7 → 46.7 | 341.4 → 329.5 | 743.9 → 722.5 |

In unary calls direct columns also reduced simulated instructions to 79.9 M with essentially unchanged L1 misses (216.8 k). Fewer instructions and references fit all four comparisons. A large drop in misses or better branch prediction doesn't. This model cannot establish the hardware cause, particularly on ARM or V8.

## The live set separates two kinds of Lisp program

![Fraction of time spent collecting, by Lisp workload](gc.png)

`tak` allocated 365,922 frames and copied only 210 across 14 collections. `effect-shallow` allocated fewer frames (168,009) but copied **84,013** across seven collections. Those are copy events, possibly the same object many times. The router hit case performed 3,200 captures yet copied just 122 frames. Capture count alone is a poor predictor of cost. The shallow workload performs 7,000 effects versus 300 at depth 64, so this is not an estimate of the cost of adding a level of recursion.

| Xeon, stock | Evaluator outside GC, ms | In GC, ms | Pause p50 / p95 / max, ms | Sum of bytes after / before GC |
|---|---:|---:|---:|---:|
| `tak` | 50.47 | 3.69 | 0.26 / 0.38 / 0.56 | 5.2% |
| `make-closure` | 25.29 | 20.83 | 4.21 / 6.61 / 8.24 | 44.8% |
| `effect-shallow` | 32.35 | 45.95 | 6.33 / 11.34 / 13.32 | 56.6% |
| `effect-deep` | 14.47 | 9.70 | 3.20 / 5.68 / 5.87 | 41.0% |
| `router-hit` | 49.85 | 3.03 | 0.24 / 0.33 / 0.50 | 4.3% |

The last column includes the byte store, not just objects copied. Across cases, row/stock time outside GC and inside GC was 0.878 / 0.867 on Xeon, 0.959 / 0.913 on ARM and 0.901 / 0.867 on Wasm. Moving frames alone barely changed shallow-effect wall time on Xeon (1.000). Keep segmented control and investigate *what holds frames live* before changing capture semantics. These tests did not compare heap frames to a native stack.

Median logical allocation throughput across Xeon cases rose from 311 MB/s for stock to 336 for direct columns and 352 for rows. This includes all mutator work. With capacity already reserved, appending a pair took 4.62, 4.87 and 4.65 ns respectively; appending a frame took 9.07, 9.17 and 8.92 ns. A faster evaluator is not evidence of a much faster append primitive. Median process peak RSS without hooks was 3,490, 3,488 and 3,483 KiB. Within each target, the four main layouts finished with identical logical and reserved heap sizes per case. The 20-byte frame is already tightly packed.

### A plausible GC optimization mostly moved work around

Keep one list alive for eight flips, top up with garbage to 400,000 pairs before each flip, and vary how much survives. At 90% live, rows copied about **32.4 million live pairs/s** (259 MB/s of useful pair data). At 1% fixed root and setup costs matter much more. Timings include allocating to-space and disposing of from-space.

| Live pairs | Median pause, stock / rows, ms | Stock ns/live pair | Direct columns | Rows | Rows with known live size |
|---|---:|---:|---:|---:|---:|
| 1% | 0.21 / 0.20 | 53.3 | 50.1 | 49.2 | 46.5 |
| 10% | 1.39 / 1.23 | 34.7 | 31.8 | 30.8 | 25.7 |
| 50% | 6.35 / 5.67 | 31.7 | 28.9 | 28.4 | 22.8 |
| 90% | 12.38 / 11.11 | 34.4 | 31.5 | 30.9 | 22.9 |

The last column reserves the spine length plus 128 slots before tracing. This oracle reduces growth copies, but real code doesn't know the future. A follow-up used only information the collector already has: when a scan finishes, its cursor equals the survivor count, and subsequent appends leave that number alone. `-Dreserve-survivors` reserves that many slots in each new table and the word buffer at the next evaluator GC.

In a fresh 12-block Xeon run, this cut collector time **6.5% for stock and 6.1% for rows**. Outside GC, time rose 2.5% and 1.1%. Overall ratios were 1.005 [0.995, 1.017] and 0.993 [0.983, 1.005]. Row shallow effects improved 8.3% (median paired), with p95 pauses falling from 10.24 to 8.61 ms, while `tak` took 1.9% longer. Preallocation changes subsequent growth sizes, allocator traffic and generated code. **Leave it off by default.** A policy conditioned on high survival is a better next test than unconditional reservation.

## Physical order can dwarf the row versus column decision

For 524,288 conses, the benchmark permutes the physical cells while preserving the logical list. Tidy then copies it into traversal order. The values below are medians in ns per node, after an untimed traversal.

| Walk | Direct columns, linear → shuffled → copied | Rows, linear → shuffled → copied |
|---|---:|---:|
| Follow cdr | 1.87 → 15.56 → 1.87 | 1.89 → 22.49 → 1.90 |
| Sum car, follow cdr | 2.42 → 21.12 → 2.42 | 2.38 → 22.47 → 2.37 |

The full row walk became **9.5× faster** after copying. But the copy cost 43.36 ns per node. At a saving of 20.10 ns per node per walk it would take three more walks to repay a collection performed just for locality. For the already ordered list there's essentially nothing to win. A 524,287-node perfect tree was less dramatic: DFS after postorder construction took 4.64 ns/node in rows versus 3.93 after copying, and 4.36 versus 3.88 in direct columns. The phases were fixed, not randomized; addresses, cache state and order may all change with collection. These results don't imply all trees benefit from breadth-first placement.

Interning 4,096 hits among 2,048 package names took 6.16 µs/hit for stock, 5.62 for direct columns and 6.15 for rows. This tests Wisp's current linear search. If interning dominates, benchmark a package index before changing symbol layout.

### Narrow words and type segregation are independent bets

The [placement experiment](placement.c) varies word width and adjacency **outside Wisp**. It allocates two equal-sized populations of 1,048,576 pairs. A walk visits only A, or A then its matching B, before the next A. Segregation puts the two populations in separate halves; interleaving places partners side by side. A 64-bit tagged-index version keeps the mask and shift; direct pointers remove decoding at the same wider record size. All variants check the sum. There are no object headers, type dispatch, evaluator, barriers or GC here.

| Access pattern | Placement | 32-bit indices | 64-bit indices | Direct pointers |
|---|---|---:|---:|---:|
| Linear A only | Segregated | 2.71 | 3.18 | **2.18** |
| Shuffled A only | Segregated | **29.76** | 84.26 | 77.51 |
| Shuffled A only | Interleaved | **71.22** | 113.46 | 109.73 |
| Shuffled A+B | Segregated | **71.61** | 103.81 | 109.56 |
| Shuffled A+B | Interleaved | **36.87** | 57.30 | 55.64 |

Medians in ns/node. Widening both fields doubles this allocation from 16 to 32 MiB. Direct pointers win the dense linear case despite their size. Small indices win the shuffled cases, but only at these particular working-set sizes. **Segregation reverses sign** when the consumer needs the adjacent partner. Per-type allocation still buys Wisp implicit shape, compact fields and easy enumeration. To justify fusing any two tables, first trace which objects are actually visited together. This experiment doesn't quantify the net speed of a hypothetical 64-bit or mixed-type Wisp.

## Columns earn their keep in the inspector

![Direct heap kernels on Xeon, ratio of medians on a log scale](kernels.png)

On a linear chain of 1,048,576 frames, even reading *all* fields favored direct columns (2.67 versus 4.28 ns/frame). Following `hop` alone took 1.91 versus 3.65. The dependency runs through a dense 4-byte link column instead of a 20-byte stride. That explanation is plausible; the test does not separate stride, prefetch and address-generation costs. Pure unwinding is a bad proxy for the interleaved allocation, mutation and dispatch that made rows win in the evaluator.

For an inspector's “how many frames reference this function?” query, a scalar-source scan took 0.365 ns/frame in direct columns versus 0.802 in rows. Explicit 16-lane comparisons took **0.124 versus 0.778** (paired time ratio 6.29 [6.03, 6.63]). Xeon generated `vpcmpeqd` with a contiguous ZMM memory operand for the column; the row version assembled lanes with `vpinsrd`. This is a real algorithmic opportunity for reverse references, tag histograms and breakpoint searches. It is a repeated warm projection over synthetic fields, not a complete debugger or a general SIMD speedup. Forwarding needs dependent lookups, duplicate suppression and writes. A vector filter over a frozen batch of candidate references could help; a faster vectorized collector remains unproven.

**The economics of a snapshot.** Writing an existing-format tape to memory cost 0.152 ns/byte for direct columns and 0.367 for rows (about 6.6 versus 2.7 GB/s). These include gathering row fields into 1,024-word chunks, not disk I/O. On a million frames the difference is about 4.5 ms per full tape. One vector scan saves about 0.69 ms. As a rough scale, six or seven such scans can repay that *extra tape cost*. A debugger that gathers just `fun` has different economics; measure extraction and query together before caching anything.

[Arrow export](../../core/arrow.zig) builds a nested one-row heap with list-of-struct tables, borrowing existing column buffers through the C Data Interface. Row builds gather in the export arena. Neither path makes IPC file output free. All four produced byte-identical 2,687,646-byte Arrow files for the library pipeline. PyArrow validated them. [The DuckDB query](images.py) decoded tagged `ktx.fun` and `fun.sym` indices and joined 63,046 frames to functions and symbols. `NIL?` appeared 9,348 times, `REDUCE-LOOP` 2,328. These are **allocated records**, including dead ones, not a live stack or a call profile.

The first run with correlated `UNNEST ... WITH ORDINALITY` views in [arrow.sql](../../core/arrow.sql) spilled about 8.7 GB before I stopped it. Projecting `unnest` and `generate_subscripts` together for just the four relevant views completed with a 256 MB DuckDB limit and spilling disabled. This is a query shape warning for DuckDB 1.4.3, not an Arrow memory requirement. The benchmark leaves the original SQL intact.

| Tape data | Bytes | zlib level 6, columns / rows | Changed 4 KiB chunks, columns / rows |
|---|---:|---:|---:|
| Pipeline, edit one field every 32 frames | 2,678,037 | 507,710 / 657,171 | 63 / 309 |
| Live heap, collect again without evaluation | 56,481 | 20,988 / 22,487 | 14 / 14 |

The row order here is an offline transpose, not another wire format. The first edit is deliberately column-friendly: flip a bit in 1,971 accumulators, restore them before resuming. Both orders changed 1,971 64-byte chunks. The second changed 8,702 four-byte chunks even without mutator work. Era changes and possible renumbering invalidate positional diffs. Use per-column dirty ranges **within an era**; rebase at collection or persist an explicit relocation map if cross-collection identity matters. Two images and a single codec don't establish a general compression ratio.

## How far the evidence travels

The [runner](run.py) shuffles cases and then layouts within each block, one fresh process per case/layout. It warms up on the same heap with 10% of the count (at least one), excludes setup, parsing, compilation, output and result checks, and measures `Step.evaluate` with Zig's monotonic awake clock. GC time includes preparing roots, scanning and retiring the old heap. Mutator time is the remainder. Logical allocation equals heap growth plus bytes reclaimed, checked independently against semantic allocation counts. Peak RSS covers the whole process, including any post-timing tape and, on Wasm, Node. Reserved bytes cover table and payload capacity at the end, not transient two-space peaks.

Each aggregate is the geometric mean of within-block time ratios, first across cases and then blocks. Intervals resample **whole blocks** 10,000 times with replacement and take the central 95%. No samples were trimmed. Per-case CSV summaries use medians and pooled nearest-rank p95 pauses. Kernels use medians across repeated runs, with eight dependent flips per survival trial. Small samples and fixed workloads limit inference: these intervals describe run variability on these hosts, not uncertainty over future Lisp programs. The follow-ups are exploratory. No production session, hardware counters, physical machine isolation, browser interaction or alternate continuation semantics were measured.

Every timed Lisp case checks its result. For the metrics runs, final canonical tape hashes, result words, heap lengths, collection counts and before/after byte totals matched across targets and layouts, including the reservation experiment. Counts from the separate semantic profiles matched across all layouts. For the export experiment, actual bytes matched. The standalone tests passed 89 of 90 on each layout. The same `CALL-WITH-EFFECT-HANDLER raises into the suspended continuation` test trapped on untouched `35552fbe`: `HEAD` received a word-vector reference. That path is still broken; passing comparisons establish agreement on tested inputs, not correctness of the whole language.

## What prior systems suggest trying next

* Richard Fateman's [Memory Cache and Lisp](https://people.eecs.berkeley.edu/~fateman/papers/cachelisp.pdf) found gains, negligible effects and even regressions after GC. Rene Lim Llames studied [dynamic reordering in a Lisp system](https://ntrs.nasa.gov/api/citations/19910014425/downloads/19910014425.pdf), including letting access drive copying. Wisp's shuffled spine is the favorable extreme. Test intertwined lists and shared subtrees before paying for a new order.
* David Ungar's [Generation Scavenging](https://doi.org/10.1145/390011.808261) in Berkeley Smalltalk targeted short-lived objects and eliminated an object-table indirection. Wisp already avoids that indirection. Its large repeated copy counts motivate lifetime sampling, not importing a nursery without accounting for old-to-young stores, including host writes.
* [V8 pointer compression](https://v8.dev/blog/pointer-compression) and [HotSpot compressed oops](https://docs.oracle.com/en/java/javase/21/vm/java-hotspot-virtual-machine-performance-enhancements.html) also trade decoding work for density. Wisp's bases and scales depend on type, and it compresses entire value slots. The direct-pointer control shows why address generation deserves its own measurement.
* [Cache-conscious structure definition](https://doi.org/10.1145/301631.301635) separates hot fields based on access patterns. [Intel's layout guide](https://www.intel.com/content/www/us/en/developer/articles/technical/memory-layout-transformations.html) discusses gathers and blocked layouts. Don't assume splitting every 8-byte pair is the right application of either idea.
* [Abadi, Madden and Hachem](https://www.cs.umd.edu/~abadi/papers/abadi-sigmod08.pdf) distinguish physical storage from execution strategy. [MonetDB/X100](https://www.cidrdb.org/cidr2005/papers/P19.pdf) operates on batches, and [Arrow](https://arrow.apache.org/docs/format/Columnar.html) specifies a relocatable, scan-friendly representation. Wisp's frame projection benefits from the same independent work. The next instruction of one Lisp evaluation usually depends on the previous one.

## What I would change first

1. For the Xeon evaluator, try rows for `duo`, `ktx` and `v32` first. Compare that mix with both uniform layouts on other hosts. Keep a canonical columnar interchange format. For a live browser inspector that writes through column pointers, start with direct columns and measure end-to-end interaction before changing the ABI. A temporary gathered array cannot preserve write-through semantics.
2. Instrument retainer paths from `way`, `meta`, closures and vectors at collections. Compare bytes copied per completed request and p95 pause, not just frame allocation counts. Address persistent string payloads separately. Try adaptive reservation only on high-survival tables.
3. Give the inspector projected scans over a paused heap or snapshot, and invalidate cached indices on collection. If repeated inspection dominates real sessions, prefer direct columns there. The ARM tie makes that a particularly inexpensive choice on the tested host.
