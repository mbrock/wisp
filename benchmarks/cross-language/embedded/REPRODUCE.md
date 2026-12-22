# Repeat the application comparison

Run from the Wisp repository root. To read the archived samples without any runtime builds, use Python 3.11+ with assertions enabled:

```sh
b=benchmarks/cross-language/embedded
python3 -B "$b/requests.py" --native
python3 -B "$b/hosts.py"
python3 -B "$b/measure.py" --engines
python3 -B "$b/measure.py" --jit
python3 -B "$b/requests.py" --engines
python3 -B "$b/library.py"
python3 -B "$b/requests.py" --library
python3 -B "$b/plans.py"
python3 -B "$b/requests.py" --plans
python3 -B "$b/effects.py" --closures
python3 -B "$b/requests.py" --callbacks
python3 -B "$b/requests.py" --trace
python3 -B "$b/measure.py" --effects
python3 -B "$b/effects.py"
python3 -B "$b/requests.py" --effects
python3 -B "$b/measure.py" --nursery
python3 -B "$b/requests.py" --nursery
cat "$b/nursery-heap.jsonl"
python3 -B "$b/measure.py"
python3 -B "$b/evaluators.py"
python3 -B "$b/requests.py"
cat "$b/heap.jsonl"
```

The remaining commands replace the samples. Use Bash in a fresh checkout with full Git history. On this Linux Xeon guest I used Zig 0.16.0, GCC 14.2 for the script engines, Python 3.13.5, Deno 2.9.6 and V8 15.0.245.2. Adjust CPU affinity to suit the machine. Affinity does not isolate the VM from other tenants or control CPU frequency.

## Compare native HTTP with Deno

Build both Wisp servers together. Run these three server commands separately on an isolated machine. Deno's development server listens on all interfaces. The native server reads the same files through preopened descriptors. None of the servers caches response bodies.

```bash
zig build --build-file core/build.zig install -Doptimize=ReleaseFast -Dbytecode
mkdir -p web/dist
cp core/zig-out/bin/wisp.wasm web/dist/
(cd web && taskset -c 4 deno run --allow-read=.,../core/zig-out/bin,../core/lisp --allow-net=0.0.0.0:8765 server.js dev-server.wisp)
(cd web && taskset -c 4 deno run --allow-read=. --allow-net=127.0.0.1:8766 ../benchmarks/cross-language/embedded/files.js)
(cd web && taskset -c 4 ../core/zig-out/bin/wisp serve 8767 static.wisp \
  index.html index.js index.css service-worker.js dist/wisp.wasm=../core/zig-out/bin/wisp.wasm \
  lib/idom.js lib/codemirror.js lib/git.js lib/wisplang.js wisp.js wasi.js js.wisp dexp.wisp demo.wisp)
```

Run the client once, restart all three processes and repeat with `run=repeat`. Keep the same binaries and files. Replay both runs with `python3 -B "$b/requests.py" --native`.

```bash
set -eo pipefail
b=benchmarks/cross-language/embedded
run=http
for port in 8765 8766 8767; do curl -fsS "http://127.0.0.1:$port/" | cmp - web/index.html; done
taskset -c 2 python3 -B "$b/requests.py" --native --measure | gzip -n > "$b/native-$run.csv.gz"
```

## Compare native and Wasm evaluation

Generate `changes.txt` as in [input preparation](#prepare-the-inputs-and-engines). No Lua or QuickJS build is required. Run the [engine build below](#compare-wisp-lua-quickjs-and-v8) through the first `done` to set `b` and `d`, extract the core and build both Wasm modules. Use this report's checkout for the Wisp workloads and Deno imports. The native timing driver checks the selected compiler backend at build time.

```bash
cp "$b/host.zig" "$d/core/host.zig"
for name in vm source; do
  vm=true; if [[ $name == source ]]; then vm=false; fi
  printf 'pub const bytecode = %s;\npub const nursery: usize = 1048576;\npub const row_mask: u32 = 0;\npub const direct_columns = false;\n' "$vm" > "$d/$name/options.zig"
  zig build-exe -OReleaseFast -fllvm -lc --dep heap_options -Mroot="$d/core/host.zig" \
    -Mheap_options="$d/$name/options.zig" -femit-bin="$d/$name/host"
done
taskset -c 4 python3 -B "$b/hosts.py" --measure > "$b/hosts.jsonl"
python3 -B "$b/hosts.py"
```

## Compare Wisp, Lua, QuickJS and V8

First [prepare the inputs and engines](#prepare-the-inputs-and-engines), including the `PATH` export. Run from the checkout containing this report. Both Wisp builds use the same frozen image. `plain` runs the ordinary-return search on the bytecode build. The V8 control uses the same generated file for both invocations, changing only `--v8-flags=--jitless`.

```bash
set -euo pipefail
b=$PWD/benchmarks/cross-language/embedded
d=$PWD/.amp/in/orb-backup/engines
mkdir -p "$d"
git archive d28d519 core web | tar -x -C "$d"
gzip -dc "$b/library-boot.core.gz" > "$d/core/boot.core"
for name in vm source; do
  vm=true; if [[ $name == source ]]; then vm=false; fi
  zig build --build-file "$d/core/build.zig" install -Dreuse-boot -Dbytecode="$vm" \
    -Doptimize=ReleaseFast -p "$d/$name/core/zig-out"
  cp -r "$d/web" "$d/$name/"
done
sed -i 's/(serve-http 8765/(serve-http 8767/' "$d/source/web/dev-server.wisp"
taskset -c 4 python3 -B "$b/measure.py" --measure --engines > "$b/engines.jsonl"
taskset -c 4 python3 -B "$b/measure.py" --measure --jit > "$b/engines-jit.jsonl"
```

Run the HTTP comparison separately on an isolated machine. The Wisp development server listens on all interfaces. Start these three commands in separate terminals or supervised services, setting `b` and `d` as above. Deno must be able to read the same files in all three web directories.

```bash
(cd "$d/vm/web" && taskset -c 4 deno run --allow-read=.,../core/zig-out/bin --allow-net=0.0.0.0:8765 server.js dev-server.wisp)
(cd "$d/web" && taskset -c 4 deno run --allow-read=. --allow-net=127.0.0.1:8766 "$b/files.js")
(cd "$d/source/web" && taskset -c 4 deno run --allow-read=.,../core/zig-out/bin --allow-net=0.0.0.0:8767 server.js dev-server.wisp)
```

Run the client from the root. Restart all three servers and repeat both commands, saving the second run to `engines-repeat.csv.gz`. Stop the servers, then replay `measure.py --engines`, `measure.py --jit` and `requests.py --engines` as above.

```bash
for port in 8765 8766 8767; do curl -fsS "http://127.0.0.1:$port/" | cmp - web/index.html; done
taskset -c 6 python3 -B "$b/requests.py" --measure --engines | gzip -n > "$b/engines-http.csv.gz"
```

## Measure library and server changes

Build the Wasm controls **before** changing the native driver or repairing the old `STRING-SLICE`. The old native release crashed on the new string workload, so only the native control gets the slice fix. Each version needs its own frozen boot image because the Lisp library changed. Use the `benchmark.zig` from this report for both. The `profile` runs measure one job without collection, separately from timings.

```bash
set -euo pipefail
b=$PWD/benchmarks/cross-language/embedded
d=$PWD/.amp/in/orb-backup/library-replay
for name in old new; do
  dir=$d/$name
  mkdir -p "$dir"
  if [[ $name == old ]]; then rev=4ef3c40; image=closures; else rev=2473b99; image=library; fi
  git archive "$rev" core | tar -x -C "$dir"
  gzip -dc "$b/$image-boot.core.gz" > "$dir/core/boot.core"
  (cd "$dir/core" && zig build install -Dreuse-boot -Dbytecode -Doptimize=ReleaseFast)
  cp core/benchmark.zig "$dir/core/"
  if [[ $name == old ]]; then git show 95ee773:core/jets-fun.zig > "$dir/core/jets-fun.zig"; fi
  for mode in vm source profile; do
    vm=true; profile=false
    if [[ $mode == source ]]; then vm=false; fi
    if [[ $mode == profile ]]; then profile=true; fi
    (cd "$dir/core" && zig build bench-build -Dreuse-boot -Doptimize=ReleaseFast \
      -Dbytecode="$vm" -Dsemantic-profile="$profile" -p "$dir/$mode")
  done
done
taskset -c 4 python3 -B "$b/library.py" --measure "$d/old" "$d/new" > "$b/library-native.jsonl"
```

Use an isolated machine: the development server listens on all interfaces. Keep the files served and the host scripts identical except for the router and bridge as indicated. The native `router-hit` case deliberately keeps the original linear effect search.

```bash
for pair in before:8765 core:8766 router:8767 after:8768; do
  name=${pair%:*}; port=${pair#*:}; dir=$d/$name
  mkdir -p "$dir/core/zig-out/bin"
  git archive 4ef3c40 web | tar -x -C "$dir"
  build=new; if [[ $name == before ]]; then build=old; fi
  cp "$d/$build/core/zig-out/bin/wisp.wasm" "$dir/core/zig-out/bin/"
  if [[ $name == router || $name == after ]]; then git show 2473b99:web/http.wisp > "$dir/web/http.wisp"; fi
  if [[ $name == after ]]; then git show 2473b99:web/wisp.js > "$dir/web/wisp.js"; fi
  sed -i -E "s/\(serve-http [0-9]+/(serve-http $port/" "$dir/web/dev-server.wisp"
done
```

Start each `name` and `port` pair in its own terminal or supervised service. Restart all four processes for the second run, including the readiness GETs. The client discards one warmup block, then checks status, body and headers for 80 shuffled blocks per server and a final 404 on `after`.

```bash
(cd "$d/$name/web" && taskset -c 4 deno run --allow-read=.,../core/zig-out/bin \
  --allow-net=0.0.0.0:$port server.js dev-server.wisp)
```

```bash
for port in 8765 8766 8767 8768; do curl -fsS "http://127.0.0.1:$port/" | cmp - web/index.html; done
taskset -c 6 python3 -B "$b/requests.py" --measure --library | gzip -n > "$b/library-http.csv.gz"
# Restart, repeat the readiness requests and save the second run to library-repeat.csv.gz.
```

Stop the timed servers. Follow the [server memory instructions](#trace-callbacks-and-slow-requests) with the `after` directory above, `port=8768` and `mode=memory`. Start a fresh instrumented process without a readiness GET. Save the six JSON lines to `library-steady.jsonl`, then run both library replay commands at the top of this file.

## Measure persistent compilation

Use fresh directories. Build both native drivers from the same sources. The patch changes the driver from one evaluation of N jobs to N evaluations of a single parsed job. Both check the final result. Block −1 runs with profiling; the timed blocks have counters disabled.

```bash
set -euo pipefail
b=$PWD/benchmarks/cross-language/embedded
d=$PWD/.amp/in/orb-backup/plans
mkdir -p "$d"
printf 'pub const %s = false;\n' semantic_profile heap_metrics reserve_survivors > "$d/plain.zig"
sed 's/semantic_profile = false/semantic_profile = true/' "$d/plain.zig" > "$d/profile.zig"
printf 'pub const bytecode = true;\npub const nursery: usize = 1048576;\npub const row_mask: u32 = 0;\npub const direct_columns = false;\n' > "$d/options.zig"
for pair in before:93c2f49 after:c42e830 local:c42e830; do
  name=${pair%:*}; dir=$d/$name
  mkdir -p "$dir"
  git archive "${pair#*:}" core web | tar -x -C "$dir"
  gzip -dc "$b/closures-boot.core.gz" > "$dir/core/boot.core"
  if [[ $name == local ]]; then
    sed -i '/^fn evaluateLoop(.*allow_bytecode.*{/a\    defer if (compiled and allow_bytecode) heap.discardCode();' "$dir/core/step.zig"
  fi
  (cd "$dir/core" && zig build install -Dbytecode -Dreuse-boot -Doptimize=ReleaseFast)
  if [[ $name == local ]]; then continue; fi
  batch=batch; if [[ $name == before ]]; then batch=old-batch; fi
  for mode in "$batch" "$name"; do
    if [[ $mode == "$name" ]]; then patch -d "$dir/core" -p1 < "$b/plans-native.patch"; fi
    for v in plain profile; do
      zig build-exe -OReleaseFast -fllvm --dep build_options --dep heap_options \
        -Mroot="$dir/core/benchmark.zig" -Mbuild_options="$d/$v.zig" -Mheap_options="$d/options.zig" \
        -femit-bin="$d/$mode-$v"
    done
  done
done
taskset -c 4 python3 -B "$b/plans.py" --measure > "$b/plans-native.jsonl"
```

On an isolated machine, start each server in its own terminal or supervised service as below. Set `name` and `port` to `before` 8765, `local` 8766 and `after` 8767. All use the same web sources. The local control changes only the lifetime of the new cache. Use the same three ports after restarting all processes for the repeat.

```bash
sed -i -E "s/\(serve-http [0-9]+/(serve-http $port/" "$d/$name/web/dev-server.wisp"
(cd "$d/$name/web" && taskset -c 4 deno run --allow-read=.,../core/zig-out/bin \
  --allow-net=0.0.0.0:$port server.js dev-server.wisp)
```

```bash
for port in 8765 8766 8767; do curl -fsS "http://127.0.0.1:$port/" -o /dev/null; done
taskset -c 6 python3 -B "$b/requests.py" --plans --measure | gzip -n > "$b/plans-http.csv.gz"
# Restart, repeat the readiness requests and save the second run to plans-repeat.csv.gz.
```

Stop the timed servers. Use the [callback probes below](#trace-callbacks-and-slow-requests) on these uninstrumented Wasm binaries: `server-memory.js` on `after` for `plans-steady.jsonl`, then `http-cpu.js` on `before` and `after` separately for `plans-cpu-{before,after}.json`. Use the corresponding port in each client. Finally rebuild with both counter imports. This self-contained server/client measures compilation counts only. It warms 150 GETs and keeps the identity set across block boundaries until GC.

```bash
for name in before after; do
  dir=$d/$name
  sed -i -E 's/\(serve-http [0-9]+/(serve-http 8765/' "$dir/web/dev-server.wisp"
  patch -d "$dir/core" -p1 < "$b/http-gc.patch"
  patch -d "$dir/core" -p1 < "$b/http-plans.patch"
  (cd "$dir/core" && zig build install -Dbytecode -Dreuse-boot -Doptimize=ReleaseFast)
  sed "/^const wasd = new WASD/r $b/http-plans.js" "$dir/web/server.js" > "$dir/web/plans.js"
  (cd "$dir/web" && taskset -c 4 deno run --allow-read=.,../core/zig-out/bin \
    --allow-net=0.0.0.0:8765,127.0.0.1:8765 plans.js dev-server.wisp) | grep '^{' > "$b/plans-$name.jsonl"
done
python3 -B "$b/plans.py"
python3 -B "$b/requests.py" --plans
```

## Measure closures and lexical scopes

Use the same benchmark driver throughout. The first two builds share the previous library. `closures-boot.core.gz` freezes the new `send!` from `zig build boot-image -Doptimize=ReleaseFast` at `836523e`. The source interpreter checks call and capture counts on the new image. Both timing runs use the same block order with fresh processes.

```bash
set -euo pipefail
b=benchmarks/cross-language/embedded
d=.amp/in/orb-backup/closures
mkdir -p "$d"
printf 'pub const %s = false;\n' semantic_profile heap_metrics reserve_survivors > "$d/plain.zig"
sed 's/semantic_profile = false/semantic_profile = true/' "$d/plain.zig" > "$d/profile.zig"
for mode in before old-image new source; do
  rev=836523e; image=closures; vm=true
  case $mode in
    before) rev=c032d00; image=effects ;;
    old-image) image=effects ;;
    source) vm=false ;;
  esac
  src=$d/$mode/core
  mkdir -p "$src"
  git archive "$rev" core | tar -x -C "$d/$mode"
  git show 836523e:core/benchmark.zig > "$src/benchmark.zig"
  gzip -dc "$b/$image-boot.core.gz" > "$src/boot.core"
  printf 'pub const bytecode = %s;\npub const nursery: usize = 1048576;\npub const row_mask: u32 = 0;\npub const direct_columns = false;\n' "$vm" > "$d/$mode.zig"
  for v in plain profile; do
    if [[ $mode == source && $v == plain ]]; then continue; fi
    zig build-exe -OReleaseFast -fllvm --dep build_options --dep heap_options \
      -Mroot="$src/benchmark.zig" -Mbuild_options="$d/$v.zig" -Mheap_options="$d/$mode.zig" \
      -femit-bin="$d/$mode-$v"
  done
done
taskset -c 4 python3 -B "$b/effects.py" --closures --profiles > "$b/closures-profile.jsonl"
for run in bench repeat; do
  taskset -c 4 python3 -B "$b/effects.py" --closures --measure > "$b/closures-$run.jsonl"
done
python3 -B "$b/effects.py" --closures
```

## Trace callbacks and slow requests

Use an isolated machine. The development server listens on all interfaces and supports live evaluation. These commands prepare disposable servers from the exact revisions used. The browser entry point changed, so serve the same `index.js` fixture everywhere. It is data here, never executed by the HTTP client.

```bash
set -euo pipefail
b=$PWD/benchmarks/cross-language/embedded
d=$PWD/.amp/in/orb-backup/replicate-callbacks
for pair in before:d396fc3 pins:9da92fd bridge:9da92fd after:c5cd1a8; do
  dst=$d/${pair%:*}; mkdir -p "$dst/core/zig-out/bin"
  git archive "${pair#*:}" web | tar -x -C "$dst"
  cp web/index.js "$dst/web/"
done
for pair in before:d396fc3 after:c5cd1a8; do
  dst=$d/${pair%:*}
  git archive "${pair#*:}" core | tar -x -C "$dst"
  gzip -dc "$b/effects-boot.core.gz" > "$dst/core/boot.core"
  (cd "$dst/core" && zig build -Dreuse-boot -Dbytecode -Doptimize=ReleaseFast)
done
cp "$d/before/core/zig-out/bin/wisp.wasm" "$d/pins/core/zig-out/bin/"
cp "$d/after/core/zig-out/bin/wisp.wasm" "$d/bridge/core/zig-out/bin/"
deno run --allow-read web/callbacks.mjs "$d/after/core/zig-out/bin/wisp.wasm"
deno run web/wasi-test.mjs
```

First, with port 8765 free, run the self-contained retention checks. Only the baseline ends with a diagnostic release. For the last two, a batch of 32 concurrent GETs starts the final 9,000 requests.

```bash
for name in before pins bridge after; do
  args=()
  case $name in pins) args=(--released);; bridge|after) args=(--steady);; esac
  (cd "$d/$name/web" && cat server.js "$b/heap-check.js" > check.js &&
    taskset -c 4 deno run --allow-read=.,../core/zig-out/bin \
      --allow-net=0.0.0.0:8765,127.0.0.1:8765 check.js dev-server.wisp "${args[@]}") |
    grep '^{"requests"' > "$d/callbacks-$name.jsonl"
done
for pair in after:8767 pins:8768 bridge:8769; do
  sed -i "s/(serve-http 8765/(serve-http ${pair#*:}/" "$d/${pair%:*}/web/dev-server.wisp"
done
```

Start `before:8765`, `after:8767`, `pins:8768`, `bridge:8769` and the JS control separately, in terminals or supervised orb services. Wait for the listening messages. Use a new process for each repeat and no readiness GETs.

```bash
# Set name and port for each Wisp server.
(cd "$d/$name/web" && taskset -c 4 deno run --allow-read=.,../core/zig-out/bin \
  --allow-net=0.0.0.0:$port server.js dev-server.wisp)
(cd web && taskset -c 4 deno run --allow-read=. --allow-net=127.0.0.1:8766 "$b/files.js")
taskset -c 6 python3 -B "$b/requests.py" --callbacks --measure > "$b/callbacks.csv"
# Restart all five, then repeat with output callbacks-repeat.csv.
```

For the separate server memory runs use `bridge`, a copy of `bridge` with **only** `wasi.js` from `after`, and `after`, one at a time. Insert the probe with `sed "/^wasd.setWisp(wisp)/r $b/server-memory.js" server.js > memory.js` in that server's web directory. Use `memory.js` instead of `server.js` and add `--v8-flags=--expose-gc` to `deno run`. Redirect output to a file; keep the six lines starting with `{"requests":`. These are `callbacks-memory.jsonl`, `callbacks-flushed.jsonl` and `callbacks-steady.jsonl`, respectively.

For the sampling run use `after` with `http-cpu.js` inserted instead of `server-memory.js` and `--allow-sys` instead of the GC flag for Deno's in-process inspector. Keep the JSON line starting with `{"samples":`. Use this client from the repository root, setting `port` to the server's port and `mode` to `cpu` or `memory`:

```bash
taskset -c 6 python3 - "$port" "$mode" <<'PY'
from http.client import HTTPConnection
from pathlib import Path
import sys
c = HTTPConnection('127.0.0.1', int(sys.argv[1]), timeout=5)
paths, rounds = (['', 'index.js', 'demo.wisp'], 2100) if sys.argv[2] == 'cpu' else ([''], 30000)
files = {n: Path('web', n or 'index.html').read_bytes() for n in paths}
for _ in range(rounds):
    for n, body in files.items():
        c.request('GET', '/' + n)
        r = c.getresponse()
        assert r.status == 200 and r.read() == body
PY
```

Finally, stop all servers. Instrument only `before` and `after`. Run these two with `trace.js` instead of `server.js` and no inspector or exposed GC. `x-trace` carries nanoseconds for dispatch, resume, handler, minor and full GC plus the pin count after settlement. The single-client restriction makes the association unambiguous.

```bash
for name in before after; do
  (cd "$d/$name/core" && patch -p1 < "$b/http-gc.patch" &&
    zig build -Dreuse-boot -Dbytecode -Doptimize=ReleaseFast)
  (cd "$d/$name/web" && sed "/^const wasd = new WASD/r $b/http-trace.js" server.js > trace.js)
done
# Start the two trace servers, then:
taskset -c 6 python3 -B "$b/requests.py" --trace --measure > "$b/callbacks-trace.csv"
python3 -B "$b/requests.py" --trace
```

## Prepare the inputs and engines

The input consists of the first 1,000 numeric file changes in the pre-study history. We exclude merges and binary records, disable rename detection, and take only the addition and deletion counts. Check the digest before timing. Script generation, including converting the numbers into source literals, happens outside the clock.

```bash
set -euo pipefail
b=$PWD/benchmarks/cross-language/embedded
out=$PWD/.amp/in/orb-backup/embedded
base=35552fbe789c3297298f4f69e81ff647fe07e89e
mkdir -p "$out"
git log --no-renames --no-merges --format= --numstat "$base" |
  awk '$1 ~ /^[0-9]+$/ && ++n<=1000 {print $1, $2}' > "$out/changes.txt"
(
  cd "$out"
  curl -fLsSO https://www.lua.org/ftp/lua-5.5.1.tar.gz
  curl -fLsSO https://bellard.org/quickjs/quickjs-2026-06-04.tar.xz
  sha256sum -c <<'END'
977e9f5add14a499287959f6c403d4428f55ba0d1cf3515c3305e5632684028c  changes.txt
1c4b4068d67061f2a2231ad2b5422e77acea1487ea9890f6320af614f4373dce  lua-5.5.1.tar.gz
b376e839b322978313d929fd20663b11ba58b75df5a46c126dd19ea2fa70ad2a  quickjs-2026-06-04.tar.xz
END
  tar xf lua-5.5.1.tar.gz
  tar xf quickjs-2026-06-04.tar.xz
  make -C lua-5.5.1 -j5 linux
  make -C quickjs-2026-06-04 -j5 qjs
)
export PATH="$out/lua-5.5.1/src:$out/quickjs-2026-06-04:$PATH"
```

## Measure effects and resumes

Prepare the inputs above. Use the previous VM and the new runtime with the original boot image (`vm`, `fast`), then the new VM and source interpreter with the new library (`fx`, `fx-source`). The image contains the Lisp handler, so rebuilding Zig with the old image alone won't test the retention fix. `effects-boot.core.gz` came from `zig build boot-image -Doptimize=ReleaseFast` at `96e09d0`. Freeze it across builds because boot-time symbol generation varies.

```bash
d=$PWD/.amp/in/orb-backup/effects
dest=$PWD/core/zig-out
mkdir -p "$d"
printf 'pub const %s = false;\n' semantic_profile heap_metrics reserve_survivors > "$d/plain.zig"
printf 'pub const bytecode = true;\npub const nursery: usize = 1048576;\npub const row_mask: u32 = 0;\npub const direct_columns = false;\n' > "$d/options.zig"
for mode in vm fast fx fx-source; do
  rev=57bde63; image=$b/effects-boot.core.gz; flags=(-Dbytecode)
  case "$mode" in
    vm) rev=a0d17d5; image=benchmarks/gc/raw/boot.core.gz; plain=old ;;
    fast) rev=5e6f5b0; image=benchmarks/gc/raw/boot.core.gz; plain=old-handler ;;
    fx) plain=release ;;
    fx-source) flags=() ;;
  esac
  mkdir -p "$d/$mode"
  git archive "$rev" core | tar -x -C "$d/$mode"
  src=$d/$mode/core
  gzip -dc "$image" > "$src/boot.core"
  (cd "$src" && zig build install bench-build -Doptimize=ReleaseFast -Dreuse-boot \
    "${flags[@]}" -p "$dest/bc-$mode")
  if [ "$mode" != fx-source ]; then
    zig build-exe -OReleaseFast -fllvm --dep build_options --dep heap_options \
      -Mroot="$src/benchmark.zig" -Mbuild_options="$d/plain.zig" -Mheap_options="$d/options.zig" \
      -femit-bin="$d/$plain"
  fi
done
taskset -c 4 python3 -B "$b/effects.py" --profiles > "$b/effects-profile.jsonl"
taskset -c 4 python3 -B "$b/effects.py" --measure > "$b/effects-bench.jsonl"
taskset -c 4 python3 -B "$b/measure.py" --effects --measure > "$b/effects.jsonl"
python3 -B "$b/effects.py"
python3 -B "$b/measure.py" --effects
```

For HTTP, keep the old web code for the first two servers. The third uses the same Wasm as the second with the new web code. Run only on an isolated machine. Start each server in a separate terminal or supervised orb service, as in the nursery instructions below.

```bash
for pair in vm:8765 fx:8767 route:8768; do
  mode=${pair%:*}; port=${pair#*:}; dst=$d/http-$mode
  rev=a0d17d5; wasm=$mode
  if [ "$mode" = route ]; then rev=57bde63; wasm=fx; fi
  mkdir -p "$dst/core/zig-out/bin"
  git archive "$rev" web | tar -x -C "$dst"
  cp web/index.js "$dst/web/"
  sed -i "s/(serve-http 8765/(serve-http $port/" "$dst/web/dev-server.wisp"
  cp "$dest/bc-$wasm/bin/wisp.wasm" "$dst/core/zig-out/bin/"
done
# For each mode and port above:
(cd "$d/http-$mode/web" && taskset -c 4 deno run --allow-read=.,../core/zig-out/bin \
  --allow-net=0.0.0.0:$port server.js dev-server.wisp)
```

```bash
for port in 8765 8767 8768; do curl -fsS -o /dev/null "http://127.0.0.1:$port/"; done
taskset -c 6 python3 -B "$b/requests.py" --effects --measure > "$b/effects-requests.csv"
# Restart all three servers, repeat the readiness GETs, then:
taskset -c 6 python3 -B "$b/requests.py" --effects --measure > "$b/effects-repeat.csv"
python3 -B "$b/requests.py" --effects
```

The client checks status, body, content type and cache policy after every timed request. It checks the new server's 404 separately outside the clock. Stop the servers afterward.

## Measure the default nursery

Use the variables, inputs and engines above at `a0d17d5`. This comparison uses the GC study's boot image, which differs from the earlier heap study's. The builds only differ in their bytecode and nursery settings. The Node test expects the default 1 MiB nursery.

```bash
gzip -dc benchmarks/gc/raw/boot.core.gz > core/boot.core
for mode in source vm full; do
  flags=()
  if [ "$mode" != source ]; then flags+=(-Dbytecode); fi
  if [ "$mode" = full ]; then flags+=(-Dnursery=0); fi
  (cd core && zig build install bench-build -Dreuse-boot -Doptimize=ReleaseFast \
    "${flags[@]}" -p zig-out/bc-$mode)
  if [ "$mode" != full ]; then
    node core/wasm-gc.mjs core/zig-out/bc-$mode/bin/wisp.wasm
    core/zig-out/bc-$mode/bin/wisp-bench all 1 > "$out/$mode.jsonl"
  fi
done
diff <(jq -c '[.benchmark,.function_calls,.continuation_captures,.continuation_calls]' "$out/source.jsonl") \
     <(jq -c '[.benchmark,.function_calls,.continuation_captures,.continuation_calls]' "$out/vm.jsonl")
taskset -c 4 python3 -B "$b/measure.py" --nursery --measure > "$b/nursery.jsonl"
```

For the HTTP comparison, give each server its own copy of the same web sources and change only the listening port. Run on an isolated machine: the development server listens on all interfaces. Start the four servers in separate terminals with the same variables, or use supervised services in an orb.

```bash
for pair in vm:8765 source:8767 full:8768; do
  mode=${pair%:*}; port=${pair#*:}; dst=$out/$mode
  mkdir -p "$dst"/{web,core/zig-out/bin}
  cp -r web/{lib,vendor,*.wisp,*.js,*.html} "$dst/web/"
  sed "s/(serve-http 8765/(serve-http $port/" web/dev-server.wisp > "$dst/web/dev-server.wisp"
  cp core/zig-out/bc-$mode/bin/wisp.wasm "$dst/core/zig-out/bin/"
done
```

```bash
# Run once each with mode=vm port=8765, mode=source port=8767, mode=full port=8768.
(cd "$out/$mode/web" && taskset -c 4 deno run --allow-read=.,../core/zig-out/bin \
  --allow-net=0.0.0.0:$port server.js dev-server.wisp)
# JS control
(cd web && taskset -c 4 deno run --allow-read=. --allow-net=127.0.0.1:8766 "$b/files.js")
```

```bash
taskset -c 6 python3 -B "$b/requests.py" --nursery --measure > "$b/nursery-requests.csv"
# Restart all four servers and check readiness with one GET / on each.
for port in 8765 8766 8767 8768; do curl -fsS -o /dev/null "http://127.0.0.1:$port/"; done
taskset -c 6 python3 -B "$b/requests.py" --nursery --measure > "$b/nursery-repeat.csv"
```

Stop the servers. Repeat the [diagnostic at the end](#exercise-the-real-server) with `"$out/vm/web"` instead of `"$out/base/web"` and save to `"$b/nursery-heap.jsonl"`.

## Time the historical scripts

For the original source measurements use the runtime at `ce9fc1d`. For the first VM comparison below use `d30299e`. The current runtime uses a different collection policy even with `-Dnursery=0`.

```bash
gzip -dc benchmarks/heap/raw/boot.core.gz > core/boot.core
(cd core && zig build -Dreuse-boot -Doptimize=ReleaseFast -p zig-out/control)
taskset -c 4 python3 -B "$b/measure.py" --measure > "$b/scripts.jsonl"
```

## Compare the register VM

Use the same inputs, frozen image, engine versions and `PATH` as above. For analysis only, run the last command. The `--bytecode` option pairs two builds of Wisp with Lua and QuickJS. The script, job counts and expected answers for both Wisp builds are identical. Profiles come from separate executables; `wisp-bench` checks each result before reporting it.

```bash
for mode in source vm; do
  flags=()
  if [ "$mode" = vm ]; then flags=(-Dbytecode); fi
  (cd core && zig build install bench-build -Dreuse-boot -Doptimize=ReleaseFast \
    "${flags[@]}" -p zig-out/bc-$mode)
  taskset -c 4 core/zig-out/bc-$mode/bin/wisp-bench all 1 > "$b/bytecode-$mode.jsonl"
done
diff <(jq -c '[.benchmark,.function_calls,.continuation_captures,.continuation_calls]' "$b/bytecode-source.jsonl") \
     <(jq -c '[.benchmark,.function_calls,.continuation_captures,.continuation_calls]' "$b/bytecode-vm.jsonl")
taskset -c 4 python3 -B "$b/measure.py" --bytecode --measure > "$b/bytecode.jsonl"
python3 -B benchmarks/cross-language/embedded/measure.py --bytecode
```

For the automatic compiler against the hand loop, first generate the files in [the dispatch experiment](#isolate-the-bytecode-loop). In that harness `source_ns` is the clock for evaluating the Wisp form. Relabel it here because this build compiles the form's calls. Run the profiles separately from the timings.

```bash
cat "$out/heap.zig" > "$out/bc.zig"
echo 'pub const bytecode = true;' >> "$out/bc.zig"
for mode in bench profile; do
  zig build-exe -OReleaseFast -fllvm -lc --dep build_options --dep heap_options \
    -Mroot=core/bytecode-bench.zig -Mbuild_options="$out/$mode.zig" -Mheap_options="$out/bc.zig" \
    -femit-bin="$out/vm-$mode"
done
{
  for mode in bench profile; do
    for i in {1..12}; do
      for n in 1 16; do
        taskset -c 4 "$out/vm-$mode" "$out/changes-1000-wisp-1.wisp" "$n"
      done
    done
  done
} | jq -c '{rows,jobs,vm_ns:.source_ns,kernel_ns,answer,vm_profile:.source_profile}' > "$b/bytecode-dispatch.jsonl"
```

```bash
python3 -B - <<'PY'
import json, statistics as s
data = list(map(json.loads, open('benchmarks/cross-language/embedded/bytecode-dispatch.jsonl')))
assert all(r['answer'] == [138639,396895,192,211458] for r in data)
for n in (1,16):
    runs = [r for r in data if r['jobs'] == n and not r['vm_profile']]
    prof = [r for r in data if r['jobs'] == n and r['vm_profile']]
    assert len(runs) == len(prof) == 12
    for k in ('vm_ns','kernel_ns'):
        print(n, k, 'us/job', s.median(r[k] for r in runs)/n/1000)
    for k in ('gc_ns','compile_ns','collections','entries','exits','frames','peak_capacity'):
        print(n, k, 'per batch', s.median(r['vm_profile'][k] for r in prof))
    print('GC share', s.median(r['vm_profile']['gc_ns']/r['vm_ns'] for r in prof))
PY
```

## Check the Wisp evaluator clocks separately

Use the same shell variables and boot image. The second Zig benchmark adds `-lc` to use the same allocator family as the CLI. For the optional C++ comparison, use Clang 23.1 with C++23 and `#embed` support, the zlib headers and read access to nxtui. This directly links its Wisp translation unit, with profiling off. Set `ZLIB_INCLUDE` if needed.

```bash
bash benchmarks/heap/build.sh plain soa
printf 'pub const %s: bool = false;\n' heap_metrics reserve_survivors semantic_profile > "$out/bench.zig"
printf 'pub const row_mask: u32 = 0;\npub const direct_columns: bool = false;\n' > "$out/heap.zig"
zig build-exe -OReleaseFast -fllvm -lc --dep build_options --dep heap_options \
  -Mroot=core/benchmark.zig -Mbuild_options="$out/bench.zig" -Mheap_options="$out/heap.zig" \
  -femit-bin="$out/bench-libc"
git clone https://github.com/mbrock/nxtui.git "$out/nxtui"
(
  cd "$out/nxtui"
  git checkout --detach b93a23799958d7134ae2a8da5833e9e35a900272
  sed "s/@VCS_TAG@/$(git rev-parse HEAD)/" bench/wisp/revision.hpp.in > ../wisp-revision.hpp
  clang++ -std=c++23 -O3 -DNDEBUG -march=native -Isrc -I.. -I"${ZLIB_INCLUDE:-/usr/include}" \
    -ffunction-sections -fdata-sections '-DWISP_BENCH_BUILDTYPE="release"' -DNXT_WISP_PROFILE=0 \
    src/nxt-core-wisp.cpp bench/wisp-bench.cpp -Wl,--gc-sections -o ../clang-native
)
taskset -c 4 python3 -B "$b/evaluators.py" "$out/clang-native" > "$b/evaluators.jsonl"
```

## Isolate the bytecode loop

The [design experiment](../../../BYTECODE.md) needs only Zig and the `changes.txt` and frozen `core/boot.core` from the script comparison. Run from the repository root with `b` and `out` as above. Build the same two one-job scripts without timing the other languages. Only run these trusted inputs: the executable evaluates the file as Wisp source, then assumes the original definitions for its hand-assembled loop.

```bash
set -eu
PYTHONPATH="$b" python3 -B - <<'PY'
from measure import WORK, program
changes = [list(map(int, line.split())) for line in (WORK / 'changes.txt').read_text().splitlines()]
for n in (20, 1000):
    (WORK / f'changes-{n}-wisp-1.wisp').write_text(program(f'changes-{n}', 'wisp', 1, changes[:n]))
PY
printf 'pub const row_mask: u32 = 0;\npub const direct_columns: bool = false;\n' > "$out/heap.zig"
printf 'pub const %s: bool = false;\n' heap_metrics reserve_survivors semantic_profile > "$out/bench.zig"
printf 'pub const semantic_profile = true;\n' > "$out/profile.zig"
for mode in bench profile; do
  zig build-exe -OReleaseFast -fllvm -lc --dep build_options --dep heap_options \
    -Mroot=core/bytecode-bench.zig -Mbuild_options="$out/$mode.zig" -Mheap_options="$out/heap.zig" \
    -femit-bin="$out/dispatch-$mode"
done
{
  taskset -c 4 "$out/dispatch-profile" "$out/changes-1000-wisp-1.wisp" 1
  for i in {1..12}; do
    taskset -c 4 "$out/dispatch-bench" "$out/changes-20-wisp-1.wisp" 800
    taskset -c 4 "$out/dispatch-bench" "$out/changes-1000-wisp-1.wisp" 16
  done
} > "$b/dispatch.jsonl"
```

Analyze the archived or regenerated samples from the root:

```bash
python3 - <<'PY'
import json, statistics as s
profile, *timings = map(json.loads, open('benchmarks/cross-language/embedded/dispatch.jsonl'))
print(profile['source_profile'])
assert len(timings) == 24
for size, answer in [(20, [1044,307,4,360]), (1000, [138639,396895,192,211458])]:
    rows = [x for x in timings if x['rows'] == size]
    assert len(rows) == 12 and all(x['answer'] == answer and x['source_profile'] is None for x in rows)
    for key in ['source_ns', 'kernel_ns']:
        a = [x[key] / x['jobs'] / 1000 for x in rows]
        print(size, key, 'us/job (min, median, max)', min(a), s.median(a), max(a))
PY
```

To see why the loop saves nine words per row, replace the base case with a capture. Run with the CLI built above. Walk the captured frames via the public debugger operations. Expect `NIL`, four `DO`s, then eight `DO`s. Use the primitive directly because the library `send!` wrapper adds frames of its own.

```bash
body=$(sed "s/(list added deleted large biggest)/(send-with-default! 'stop 0 nil)/" "$b/changes.wisp")
for rows in 'nil' "'((2 3))" "'((2 3) (7 5))"; do
  core/zig-out/control/bin/wisp eval "(do $body
    (defun walk (k) (if (top? k) nil (cons (ktx-fun k) (walk (ktx-hop k)))))
    (call-with-prompt 'stop (fn () (summarize $rows 0 0 0 0)) (fn (v k) (walk k))))"
done
```

## Exercise the real server

Use the original source tree for both the timed Wisp server and the heap probe. Its build generates a new boot image, so exact starting sizes can vary. Run only on an isolated test machine: the Wisp development server listens on all interfaces. Start these two commands in separate terminals from the repository root after the build, with the variables above set. In an Amp orb, use supervised services instead.

```bash
mkdir -p "$out/base"
git archive "$base" core web | tar -x -C "$out/base"
cp web/index.js "$out/base/web/"
(cd "$out/base/core" && zig build -Doptimize=ReleaseFast)
```

```bash
(cd "$out/base/web" && taskset -c 4 deno run --allow-read=.,../core/zig-out/bin \
  --allow-net=0.0.0.0:8765 server.js dev-server.wisp)
```

```bash
(cd web && taskset -c 4 deno run --allow-read=. --allow-net=127.0.0.1:8766 "$b/files.js")
```

When both are listening, run the client. The final curl is a separate check of the missing route, outside the measurements.

```bash
taskset -c 6 python3 -B "$b/requests.py" --measure > "$b/requests.csv"
curl -i http://127.0.0.1:8765/nonexistent
```

Stop both servers. The following runs a fresh self-contained server and client with diagnostic access to the heap. Only the disposable host script changes. The diagnostic releases handles after all the measured requests have completed. Never apply that policy to arbitrary callbacks.

```bash
(
  cd "$out/base/web"
  cat server.js "$b/heap-check.js" > inspect.js
  timeout 20 taskset -c 4 deno run --allow-read=.,../core/zig-out/bin \
    --allow-net=0.0.0.0:8765,127.0.0.1:8765 inspect.js dev-server.wisp |
    grep '^{"requests"' > "$b/heap.jsonl"
)
```
