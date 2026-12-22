# Wisp spends less time collecting when it counts bytes

**Native and Wasm builds now use allocation pressure, scalar pointer filtering and a 1 MiB nursery by default.** Counting bytes alone brought a bytecode summary of 1,000 Git changes from 358 to 106 µs. The nursery did nothing extra for that job. It cut a sustained routing batch with a large unrelated list from 563 to 239 ms, even after two full collections.

From `core`, try `zig build -Doptimize=ReleaseFast -Dbytecode`. Omit `-Dbytecode` for source. Use `-Dnursery=0` for full collections only. The nursery size is a byte threshold, not a memory limit. These collector timings are native. The [application study](../cross-language/embedded/README.md) includes a separate Wasm server comparison.

## The VM was paying for objects it never allocated

The original evaluator collected every 100,000 steps. The compiler estimated those steps even when it ran entirely in registers. The [heap](../../core/heap.zig) charges the logical bytes of rows and vector payloads, including new string bytes. The budget spans evaluations. These experiments excluded the then-permanent string pool from the surviving size. Since the [HTTP retention study](../cross-language/embedded/README.md#three-different-owners-kept-memory-alive), full collections copy live strings and include their bytes in the surviving size, with a 1 MiB minimum budget. Minor collections preserve string offsets.

[Source](../../core/step.zig) checks pressure between unbounded transitions; the [VM](../../core/bytecode.zig) checks at callee entry with known live registers. Neither needs estimated step charges. Finite fuel still counts actual source transitions. Inhibition postpones collection, and explicit GC still traces the whole heap.

Median wall time in **ms per batch**, including compilation and GC. Each column adds one change to the previous one, except the last two, which are alternative nursery sizes on top of filtering. The old-list cases pin 131,072 extra pairs (1 MiB) before timing and verify every link and value afterward.

| Workload | Step clock | Bytes | + filter | 256 KiB | 1 MiB |
|---|---:|---:|---:|---:|---:|
| VM, 16 Git summaries | 5.73 | 1.70 | 1.70 | 1.71 | 1.70 |
| VM, 5 TAK | 34.2 | 16.1 | 16.7 | 16.5 | 16.6 |
| VM, 800 list halvings (`diviter`) | 53.3 | 24.3 | 23.7 | 21.9 | 21.7 |
| Same, old list | 486.1 | 33.6 | 31.1 | 20.6 | 21.5 |
| VM, 1,000 late route hits | 41.9 | 36.7 | 37.9 | 27.3 | 27.2 |
| Same, old list | 176.3 | 73.5 | 63.4 | 26.8 | 27.6 |
| VM, 5,000 shallow effects | 42.9 | 42.6 | 36.5 | 26.0 | 27.9 |
| Source, 1 TAK | 55.8 | 55.2 | 55.3 | 38.1 | 37.6 |

Five VM TAKs went from 73 collections to zero. Source TAK still allocated enough for 15 collections, up from 14. The Git counter pass found one heap continuation and one VM entry in every build. The step clock triggered 12 collections; all four alternatives triggered zero. The pressure change also removes instruction accounting, so its timing includes both savings.

The scalar filter checks the high five bits before following a word. Integers, characters, jets, pins and system constants skip forwarding. Pressure and filter ended with identical tape hashes for every matched case. On the VM old-list router, the same eight collections took 37.2 ms before filtering and 26.8 ms after. On ordinary hits the total time actually rose 1.1 ms. The filter helps most when tracing dominates. The collector uses no explicit SIMD.

Across ten ordinary workloads the 1 MiB nursery cut **total elapsed time by 32% in source and 18% in bytecode** relative to filtered full collection. The 256 KiB version saved 31% and 19%. For each randomized block we take the geometric mean of ten elapsed-time ratios against the filter, then the median across nine blocks. The 1 MiB ratios ranged from 64–74% in source and 75–95% in bytecode. We exclude the two pinned controls and the separate Git harness. Compare columns within a row: source and VM batch sizes differ.

## The nursery wins even when full collections come due

Each long run kept the extra list alive, including the effect case. Seven blocks. Each cell gives **total ms / GC ms / full collections**. All nursery runs reached at least one full collection.

| Workload | Filtered full GC | 256 KiB | 1 MiB |
|---|---:|---:|---:|
| VM, 8,400 route hits | 563 / 256 / 73 | 241 / 9 / 2 | 239 / 9 / 2 |
| VM, 20,000 list halvings | 896 / 261 / 72 | 539 / 11 / 2 | 552 / 11 / 2 |
| VM, 1,200 deep effects | 51 / 26 / 3 | 59 / 36 / 2 | 42 / 20 / 1 |
| Source, 2,200 route hits | 587 / 276 / 74 | 209 / 9 / 2 | 229 / 9 / 2 |
| Source, 600 list halvings | 575 / 268 / 79 | 219 / 10 / 2 | 214 / 9 / 2 |
| Source, 1,200 deep effects | 158 / 79 / 7 | 82 / 31 / 2 | 90 / 37 / 2 |

The VM router promoted just 0.042 MiB across 75 minor collections at 1 MiB. Deep effects promoted 4.01 MiB in seven. At 256 KiB those effects promoted 4.78 MiB across 33 minors and paid for an extra full collection. This is a real regression against full GC alone. The workload retains a chain of control state; the collector cannot discard reachable objects.

**Throughput is not a pause bound.** On VM routing the median of each batch’s longest pause fell from 5.58 to 4.45 ms with 1 MiB. On list halving it rose from 5.67 to 6.04 ms. Short runs without full collections overstate the latency benefit.

## Reusing space accounts for part of the win

In a separate seven-block [control](capacity.patch), full GC reserves the pre-collection length of each table and word buffer before copying. This leaves room to allocate after the collection. Unlike [reserving last time’s survivors](../heap/README.md), it also reserves room for dead objects. It preserves the schedule and every final tape hash.

For 1,000 ordinary VM hits, full GC took 34.3 ms, reservation 30.0 ms, and the 1 MiB nursery 26.1 ms. GC itself took 1.95, 1.97 and 0.05 ms. **Reservation recovered about half the improvement without shortening the pauses.** With the pinned list, times were 59.2, 47.9 and 26.3 ms. Avoiding repeated copies of the old list matters more there.

The five-block memory pass shows why a smaller nursery remains interesting. These are medians for 1,000 VM hits with the old list. Capacity counts allocated table and payload space at the end. Peak RSS and OS minor page faults cover the whole process, including setup, verification and tape serialization. Page faults are distinct from minor collections.

| Collector | End capacity | Peak RSS | Minor faults |
|---|---:|---:|---:|
| Filtered full | 2.43 MiB | 4,992 KiB | 19,026 |
| Full with reservation | 3.16 MiB | 4,968 KiB | 8,832 |
| 256 KiB nursery | 1.40 MiB | 3,828 KiB | 4,347 |
| 1 MiB nursery | 2.71 MiB | 4,588 KiB | 5,708 |

## Old rows stay put and new objects keep Wisp’s format

Each table’s scan cursor separates the old prefix from the young suffix. The [collector](../../core/tidy.zig) starts from ordinary roots, live VM state and old owners recorded on writes. It stops at old pointers. Mutable vector access records the owner; read-only views and call counters avoid that cost. A raw column borrow or shallow vector copy forces the next collection to be full. Native code must use the heap write paths and never retain borrowed storage across a collection.

Survivors go into scratch tables with their final indices. An 8 KiB stack buffer handles small copies and falls back to the heap. A temporary era bit distinguishes already-forwarded roots, including aliases in shared compiler recipes. A second root pass restores the original era, and survivors replace the dead suffix in the existing allocation. All survivors become old. Tapes store no generation metadata; loaded rows start old.

The pilot forced a full trace after at most 32 minors. That penalized small nurseries even when almost nothing survived. The tuned collector charges the larger of promoted bytes, one byte and 1/32 of allocation against the full-GC budget at each minor. Exhaustion makes the next collection full, so old garbage cannot stay forever under continued allocation. In the paired tuning run, the 256 KiB VM router with the list went from 30.4 to 26.7 ms. That comparison includes the scratch allocator change.

## JavaScript can inspect the heap without changing it

Treat raw Wasm memory as borrowed and read-only. Writing a young reference directly into an old column or vector bypasses the write barrier. The next minor collection can discard the referent or reuse its index without changing the heap era. Use Wisp setters and pins instead. The demos copy data through temporary buffers and use the tape interface to fork.

An ordinary top-level callback can collect. A web primitive that calls JavaScript temporarily inhibits collection: a synchronous call back into Wisp must leave the outer computation and its borrowed arguments alone. During that interval `wisp_heap_tidy` returns `zap`; retry after returning to the host. A minor collection releases only dead young JS handles. Explicit collection outside that interval still traces all generations. Pinned callbacks remain roots.

## Reproduce the measurements

Linux x86-64 Xeon, Zig 0.16.0 ReleaseFast with explicit LLVM, stock columns. Run from the repository root with full Git history. [Raw samples and frozen boot image](raw/) use gzip. The replay extracts revisions under `.amp/in/orb-backup/gc` without replacing your boot image.

```sh
python3 -B benchmarks/gc/analyze.py       # read the archived samples
bash benchmarks/gc/reproduce.sh           # rebuild and run; set CPU to override affinity
```

[Builds](build.sh) use the same diagnostic harness and profile counters on each revision. [Runs](run.py) randomize cases and variant order within blocks, pin to CPU 4, and use a fresh process per sample. Timing starts after parsing and setup, with no warmup. It includes GC clocks but excludes result checks, pin verification and tape hashing. Different collection schedules leave different garbage and indices, so cross-policy correctness uses guest answers, not tape equality.

The [Git pass](summary.py) uses CPU 6, libc and the [in-process clock](../../core/bytecode-bench.zig) on 1,000 checked changes from this repository. Block zero collects counters and does not contribute timing. The other 21 blocks time the automatic VM (`source_ns`), excluding the hand loop, startup and loading. Do not combine this with the [incremental process comparison](../../BYTECODE.md) to infer a new ratio against Lua or QuickJS.

The native checks cover both evaluators, rows with a 4 KiB nursery, columns with 256 KiB and 1 MiB, and full GC. They exercise cycles, repeated writes, duplicate roots, tape reload, active bytecode and eventual reclamation. The [known suspended-error trap](../heap/README.md) is excluded. After a default build, run `node core/wasm-gc.mjs` from the repository root to check JS releases, old-to-young references and synchronous reentry. With both evaluators, Chromium ran 24 playground evaluations, forked the system and evaluated in both parent and child.
