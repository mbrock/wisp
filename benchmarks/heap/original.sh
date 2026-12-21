#!/usr/bin/env bash
# Build the unchanged pre-experiment benchmark against the same frozen image.
set -euo pipefail
cd "$(dirname "$0")/../.."
base=${1:?provide an empty scratch directory}
out=core/zig-out/plain/original/bin
mkdir -p "$out" "$base"
test -z "$(ls -A "$base")"
git archive 35552fbe789c3297298f4f69e81ff647fe07e89e core | tar -x -C "$base"
cp core/boot.core "$base/core/boot.core"
echo 'pub const semantic_profile: bool = false;' > "$base/options.zig"
zig build-exe -OReleaseFast --dep build_options -Mroot="$base/core/benchmark.zig" \
    -Mbuild_options="$base/options.zig" -femit-bin="$out/wisp-bench"
