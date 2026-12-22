#!/usr/bin/env bash
set -euo pipefail
# Run at repository root with a single frozen image. Only the
# capacity control patches the collector in the extracted revision.
out=.amp/in/orb-backup/gc
name=$1 rev=$2 nursery=$3 vm=$4
d=$out/$name-$vm
mkdir -p "$d"
git archive "$rev" core | tar x -C "$d" --strip-components=1
cp core/{benchmark,profile}.zig "$d"
gzip -cd benchmarks/gc/raw/boot.core.gz > "$d/boot.core"
if [[ $name == capacity ]]; then
    patch -s "$d/step.zig" < benchmarks/gc/capacity.patch
fi
cat > "$d/options.zig" <<EOF
pub const bytecode = $vm;
pub const nursery: usize = $nursery;
pub const row_mask: u32 = 0;
pub const direct_columns = false;
EOF
cat > "$d/metrics.zig" <<EOF
pub const semantic_profile = false;
pub const heap_metrics = true;
pub const reserve_survivors = false;
EOF
zig build-exe -OReleaseFast -fllvm --dep build_options --dep heap_options \
    -Mroot="$d/benchmark.zig" -Mbuild_options="$d/metrics.zig" -Mheap_options="$d/options.zig" -femit-bin="$d/bench"
