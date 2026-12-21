#!/usr/bin/env bash
# Run from any directory, after `zig build boot-image -Doptimize=ReleaseFast` in core.
set -eu
cd "$(dirname "$0")/../../core"
test -s boot.core
target=${1:-native}
flags=(-Dreuse-boot -Doptimize=ReleaseFast -Dsemantic-profile=false)
step=bench-build
case $target in
  native) flags+=(-Dheap-metrics) ;;
  reserve) flags+=(-Dheap-metrics -Dreserve-survivors) ;;
  wasm32-wasi|aarch64-macos) flags+=(-Dtarget="$target" -Dheap-metrics) ;;
  plain) ;;
  profile) flags=(-Dreuse-boot -Doptimize=ReleaseFast) ;;
  cache) flags+=(-Dcpu=baseline) ;;
  micro) step=micro-build ;;
  image) step=image-build ;;
  *) exit 2 ;;
esac
for layout in ${2:-soa aos frames flat}; do
  zig build "$step" "${flags[@]}" -Dlayout="$layout" -p "zig-out/$target/$layout"
done
