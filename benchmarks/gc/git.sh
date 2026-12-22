#!/usr/bin/env bash
set -euo pipefail
# Use the same data and the same in-process timer as the bytecode study.
d=.amp/in/orb-backup/gc/$1-true
for profile in false true; do
    echo "pub const semantic_profile = $profile;" > "$d/git-$profile.zig"
    zig build-exe -OReleaseFast -fllvm -lc --dep build_options --dep heap_options \
        -Mroot="$d/bytecode-bench.zig" -Mbuild_options="$d/git-$profile.zig" -Mheap_options="$d/options.zig" -femit-bin="$d/git-$profile"
done
