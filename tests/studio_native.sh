#!/usr/bin/env bash
# Linux native entry points with exact-length, unaligned allocations.
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p build/studio
for mode in native scalar; do
    flags=()
    if [[ $mode = scalar ]]; then
        flags+=(-DFASTHS_SIMD_SCALAR)
    fi
    "${CLANG:-clang}" -O1 -fno-inline -fno-builtin -ffunction-sections -Wl,--gc-sections \
        -DFASTHS_SHA2_SCALAR "${flags[@]}" -fsanitize=address,undefined \
        -fno-sanitize-recover=all tests/media_runtime.c -lm -o "build/studio/check-$mode"
    printf '%s ' "$mode"
    (ulimit -S -s 8192; "build/studio/check-$mode")
done
