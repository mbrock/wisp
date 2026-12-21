# Repeat the application comparison

Run from the Wisp repository root. To read the archived samples without any runtime builds, use Python 3.11+ with assertions enabled:

```sh
b=benchmarks/cross-language/embedded
python3 -B "$b/measure.py"
python3 -B "$b/evaluators.py"
python3 -B "$b/requests.py"
cat "$b/heap.jsonl"
```

The remaining commands replace the samples. Use Bash in a fresh checkout with full Git history. On this Linux Xeon guest I used Zig 0.16.0, GCC 14.2 for the script engines, Python 3.13.5, Deno 2.9.6 and V8 15.0.245.2. Adjust CPU affinity to suit the machine. Affinity does not isolate the VM from other tenants or control CPU frequency.

## Time the scripts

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
gzip -dc benchmarks/heap/raw/boot.core.gz > core/boot.core
(cd core && zig build -Dreuse-boot -Doptimize=ReleaseFast -p zig-out/control)
taskset -c 4 python3 -B "$b/measure.py" --measure > "$b/scripts.jsonl"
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

## Exercise the real server

Use the original source tree for both the timed Wisp server and the heap probe. Its build generates a new boot image, so exact starting sizes can vary. Run only on an isolated test machine: the Wisp development server listens on all interfaces. Start these two commands in separate terminals from the repository root after the build, with the variables above set. In an Amp orb, use supervised services instead.

```bash
mkdir -p "$out/base"
git archive "$base" core web | tar -x -C "$out/base"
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
