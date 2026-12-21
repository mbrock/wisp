#!/usr/bin/env bash
# Run from any directory, after `zig build boot-image -Doptimize=ReleaseFast` in core.
set -eu
cd "$(dirname "$0")/../../core"
test -s boot.core
target=${1:-native}
flags=(-Dreuse-boot -Doptimize=ReleaseFast -Dsemantic-profile=false)
step=bench-build
layouts='soa aos frames flat'
case $target in
  native) flags+=(-Dheap-metrics) ;;
  mixed) flags+=(-Dheap-metrics); layouts='flat duo ktx v32 duo-ktx duo-v32 ktx-v32 duo-ktx-v32 aos' ;;
  confirm) layouts='flat duo-ktx-v32 aos' ;;
  reserve) flags+=(-Dheap-metrics -Dreserve-survivors) ;;
  wasm32-wasi|aarch64-macos) flags+=(-Dtarget="$target" -Dheap-metrics) ;;
  plain) ;;
  profile) flags=(-Dreuse-boot -Doptimize=ReleaseFast) ;;
  cache) flags+=(-Dcpu=baseline) ;;
  micro) step=micro-build ;;
  image) step=image-build ;;
  *) exit 2 ;;
esac
for layout in ${2:-$layouts}; do
  case $layout in
    soa|flat|frames|aos) storage=(-Dlayout="$layout") ;;
    *) storage=(-Dlayout=flat)
       for tag in ${layout//-/ }; do storage+=(-Drows="$tag"); done ;;
  esac
  zig build "$step" "${flags[@]}" "${storage[@]}" -p "zig-out/$target/$layout"
done
