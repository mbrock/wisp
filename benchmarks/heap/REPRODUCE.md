# Reproducing the Wisp heap study

Run from `benchmarks/heap`. To check the archived data, regenerate [cases.csv](cases.csv) and all three figures, and print estimates and simulated counter deltas, you only need Python 3.11+ and Matplotlib. Keep Python assertions enabled.

```sh
uv run --with matplotlib==3.11.2 python -B analyze.py
```

## Compare two builds locally

Use Zig 0.16.0, Bash, Python and `/usr/bin/time` (GNU on Linux, system on macOS). Start with the same boot image for **every** build. The boot process can generate different symbol names, which invalidates byte comparisons. The following replaces the generated `core/boot.core` in a working checkout. The fixture is for this revision, not an application image.

```sh
gzip -dc raw/boot.core.gz > ../../core/boot.core
sha256sum ../../core/boot.core  # 53a62abf77e76e3ca75ce1a2f5c9f5f406e56ce6a25c708405d756c1968ea18e
bash build.sh native 'soa aos'
python3 -B run.py --layouts soa,aos --blocks 1
```

For a new image, instead run `(cd ../../core && zig build boot-image -Doptimize=ReleaseFast)` once. Use `-Dreuse-boot` thereafter, including on tests, or the build will regenerate it. All `build.sh` variants reuse it. To try the actual CLI, run `(cd ../../core && zig build -Dreuse-boot -Dlayout=aos -Doptimize=ReleaseFast)` and start `../../core/zig-out/bin/wisp`. `-Dlayout` accepts `soa` (default), `aos`, `frames`, `flat`. The boot generator and browser module stay `soa` for all builds. `wasm32-wasi` below builds the standalone benchmark for the selected layout.

## Choose rows per table

Repeat `-Drows` to add row tables to a preset. Zig derives the accepted names from `word.pointerTags`: `duo`, `sym`, `fun`, `mac`, `v08`, `v32`, `pkg`, `run`, `ktx`, `ext`. For example, to try the three-table mix in the CLI:

```sh
(cd ../../core && zig build -Dreuse-boot -Doptimize=ReleaseFast -Dlayout=flat -Drows=duo -Drows=ktx -Drows=v32)
```

`flat` keeps the other tables in direct columns. Omit it to keep them in stock `MultiArrayList` columns. `-Drows=ktx` alone is equivalent to `-Dlayout=frames`. These flags apply at compile time. They do not change the image format or the browser's writable columns.

The [mixed sweep](raw/mixed.jsonl) tests eight combinations plus all rows. In `build.sh`, hyphens separate row tags on a `flat` base. The [confirmation](raw/confirm.jsonl) compares the selected mix against both controls in fresh blocks with GC clocks and semantic counters off. The commands replace the archived measurements.

```sh
bash build.sh mixed
bash build.sh confirm
taskset -c 4 python3 -B run.py --target mixed --layouts flat,duo,ktx,v32,duo-ktx,duo-v32,ktx-v32,duo-ktx-v32,aos --blocks 12 --seed 766 > raw/mixed.jsonl
taskset -c 4 python3 -B run.py --target confirm --plain --layouts flat,duo-ktx-v32,aos --blocks 16 --seed 2087 > raw/confirm.jsonl
```

## Isolate the Zig code generator on Linux x86-64

`native` in the original experiment names the target, not Zig's self-hosted backend. Run `python3 -B backends.py` to check the archived [backend data](raw/backends.jsonl). To repeat it, start with the same frozen image as above. `-Dbench-llvm` sets the code generator for the evaluator benchmark only. `--show-builtin` reports `stage2_llvm` by default and with `-fllvm`, `stage2_x86_64` with `-fno-llvm` on Zig 0.16.0 here.

```bash
set -eu
(
  cd ../../core
  for flag in '' -fllvm -fno-llvm; do
    zig build-exe -OReleaseFast $flag --show-builtin | grep 'pub const zig_backend'
  done
  for layout in soa aos flat frames; do
    flags=(-Dreuse-boot -Doptimize=ReleaseFast -Dsemantic-profile=false -Dlayout="$layout")
    zig build bench-build "${flags[@]}" -Dbench-llvm=true -p "zig-out/backends/$layout-fllvm"
    zig build bench-build "${flags[@]}" -Dbench-llvm=false -p "zig-out/backends/$layout-fno-llvm"
  done
)
taskset -c 4 python3 -B backends.py --measure > raw/backends.jsonl
python3 -B backends.py
```

Six randomized blocks pair all eight binaries on each of 14 cases. Both backends use one fifth of the original iteration counts, rounded down with a minimum of one, and the usual 10% warmup (minimum one). Compare timings within this sweep. Each process checks its Lisp result and the analysis compares pre/post heap sizes; this plain build does not hash tapes. The sweep overlapped separate experiments pinned to other virtual cores.

## Repeat the measurements

These commands **replace the archived JSONL**. Use a separate checkout to preserve the originals. Adjust CPU numbers to your allowed set, or omit `taskset` on other systems. The first group runs on Linux. Use Node 24.20.0 for WASI, GCC 14.2 for the placement model and Valgrind 3.24.0 for simulation. The historical control requires Git object `35552fbe789c3297298f4f69e81ff647fe07e89e` and an empty scratch directory. `original.sh` interprets the argument from the repository root. It extracts only `core` and bypasses the boot generator.

```sh
set -eu
for target in native plain profile wasm32-wasi cache image aarch64-macos; do
  bash build.sh "$target"
done
bash build.sh micro 'soa aos flat'
bash build.sh reserve 'soa aos'
bash original.sh .amp/in/orb-backup/original-source

taskset -c 2 python3 -B run.py --seed 1221 > raw/specialized.jsonl
taskset -c 4 python3 -B run.py > raw/native.jsonl
taskset -c 4 python3 -B run.py --target plain --plain --blocks 10 --seed 413 > raw/plain.jsonl
taskset -c 4 python3 -B run.py --target profile --profile --blocks 1 > raw/profile.jsonl
taskset -c 4 python3 -B run.py --target micro --micro --layouts soa,aos,flat > raw/micro.jsonl
taskset -c 4 python3 -B placement.py > raw/placement.jsonl
taskset -c 2 python3 -B run.py --target wasm32-wasi --blocks 8 --seed 490 > raw/wasm.jsonl
taskset -c 4 python3 -B run.py --layouts soa,reserve-soa,aos,reserve-aos --seed 793 > raw/reserve.jsonl
taskset -c 4 python3 -B run.py --target plain --plain --layouts original,soa,flat,aos --seed 519 > raw/original.jsonl
mkdir -p ../../.amp/in/orb-backup
taskset -c 6 python3 -B counters.py ../../.amp/in/orb-backup/cg > raw/cache.jsonl
uv run --with pyarrow==22.0.0 --with duckdb==1.4.3 python -B images.py ../../.amp/in/orb-backup/images > raw/images.jsonl
```

Copy the four `../../core/zig-out/aarch64-macos/<layout>/bin/wisp-bench` files to an ARM Mac with the directory structure intact. Run the following there with `run.py` and that directory, and copy `mac.jsonl` back into `raw/` before analysis. No Mac required to reanalyze the recorded run.

```sh
python3 -B run.py --bin /path/to/aarch64-macos --blocks 12 --seed 2718 > mac.jsonl
```

The Linux guest reported Xeon 2.60 GHz, family 6 model 106, 8 vCPUs, 16 GiB, KVM, Python 3.13.5. The Mac reported Apple M6 (Virtual), arm64, macOS 27.3 (26C62), Python 3.15.3. Zig cross-compiled the Mac binaries on Linux without an explicit CPU model. All timings use ReleaseFast. The runners used different logical CPUs; builds, Wasm, counter runs and other work sometimes overlapped. Affinity does not isolate the host, stabilize frequency or partition shared caches. The earlier `specialized` session is a separate replication, not additional blocks in the headline estimate. It may have overlapped a memory-intensive SQL experiment. Prefer a quiet host for replication.

## Read the records

* [run.py](run.py) fixes case counts, default seed 314159 and 12 blocks. `block` and `position` are zero-based. Elapsed times and individual pauses are ns, heap totals are bytes, RSS is KiB. A nonzero exit, differing result or differing semantic identity aborts the run. `reserved` can differ in the optional reservation experiment. `tape` is a post-timing Wyhash of the full canonical tape, including uncollected garbage. `before` and `after` sum heap lengths over all measured collections.
* `native`, `specialized`, `mac`, `wasm` and `reserve` time GC but disable semantic counters. `plain` and `original` disable both: ignore their zero-valued counters. `profile` turns on semantic counters for an independent check of the work performed, not for timing comparisons. Derived `ns_per_iteration` and aggregate `gc_ns` are dropped from the non-metrics output. `cases.csv` gives the reference for each paired ratio. The untouched baseline excludes `make-closure`, added in this study.
* [benchmark.zig](../../core/benchmark.zig) supplies the Lisp harness. The [Gabriel-style cases](../../core/lisp/benchmarks.wisp) and [library and router cases](../../core/lisp/repo-benchmarks.wisp) include source and inputs. The latter exercise route matching with fixed data, without a server. Runtime counts and specific invocation syntax are in `run.py` and `benchmark.zig`.
* [heap-bench.zig](../../core/heap-bench.zig) runs one process per layout/block with a shared seed per block. Divide `elapsed_ns` by `units`: objects, probes, live pairs, scanned frames or **bytes** for tape. Phases are in fixed order except the oracle comparison, which alternates order each block. The final number in a survival case is the flip number, starting at zero. `check` is a result, size, address word or hash, not another duration.
* [placement.py](placement.py) randomizes the 24 combinations within 12 blocks (seed 883). Each process warms once and times three traversals of 1,048,576 or 2,097,152 nodes. `mixed` interleaves partners, `both` visits both populations, `shuffle` permutes the pair order. Inputs depend on the C library's `rand_r`.
* [images.py](images.py) checks identical snapshots and Arrow IPC across the four layouts, runs SQL and compares zlib compression and changed chunks for two physical orders. Offsets follow Wisp tape v0.9.0 on little-endian hosts. [counters.py](counters.py) simulates 32 KiB I1, 48 KiB D1, 56 MiB LL, 64-byte lines. Subtract the smaller count from the larger for each event. This removes constant startup costs approximately; collection boundaries and differing end states remain.

## Inspect code generation and run the tests

```sh
for layout in soa flat aos; do
  objdump -d -Mintel --disassemble=step.attemptOneStep ../../core/zig-out/native/$layout/bin/wisp-bench
  objdump -d -Mintel --disassemble=heap-bench.selectVector ../../core/zig-out/micro/$layout/bin/heap-bench
done
```

`perf stat -e instructions,cache-misses,branch-misses` reported unsupported events here. On a host with PMU access, use `perf stat` on `plain` executables at two counts with zero warmup, as in `counters.py`, to distinguish whole-process startup from evaluator work.

The normal `zig build test` runs Arrow metadata tests but only compiles the evaluator tests. Run the installed standalone executable to exercise those. The commands below use GDB to continue past the known `@breakpoint()` in the suspended-continuation test. Inspect the test summary, not GDB's exit status. Use `zig build` so the generated `heap_options` module is available.

```sh
cd ../../core
for layout in soa aos flat frames; do
  zig build test heap-test-build -Dreuse-boot -Dlayout="$layout" -p "zig-out/test/$layout"
  gdb -batch -ex run -ex 'bt 4' -ex continue "zig-out/test/$layout/bin/heap-tests"
done
```

The recorded result was 89 passed, one failure per layout. The new tape contract test checks the two physical wire columns independently of the reader, including an unaligned start and a final partial chunk. To reproduce the unrelated trap alone in the original extracted `core` tree, use `zig test repl.zig --test-filter 'raises into the suspended'` with a boot image present.
