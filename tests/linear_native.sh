#!/usr/bin/env bash
# Linux native entry points with exact-length, unaligned allocations.
set -euo pipefail
cd "$(dirname "$0")/.."
mkdir -p build/flow
for mode in native scalar; do
    flags=()
    if [[ $mode = scalar ]]; then
        flags+=(-DFASTHS_SIMD_SCALAR)
    fi
    "${CLANG:-clang}" -O2 -fno-builtin -ffunction-sections -Wl,--gc-sections \
        -DFASTHS_SHA2_SCALAR "${flags[@]}" -fsanitize=address,undefined \
        -fno-sanitize-recover=all tests/linear_runtime.c -lm -o "build/flow/check-$mode"
    printf '%s ' "$mode"
    (ulimit -S -s 8192; "build/flow/check-$mode")
done
