#!/bin/sh
# Linux. Exercise both the C scheduler and the generated load/store loops.
set -eu
cc=${CLANG:-clang}
dir=${FASTHS_PARALLEL_DIR:-build/parallel-sanitizers}
mkdir -p "$dir"

# Preserve each process's exact compiler argv, result and diagnostics for the
# independent gate. A recovered sanitizer finding also breaks the output check.
check() {
    image=$1
    shift
    printf '%s\0' "$cc" "$@" -o "$image" > "$image.argv"
    "$cc" "$@" -o "$image"
    rc=0
    timeout 60s "$image" > "$image.log" 2>&1 || rc=$?
    printf '%s\n' "$rc" > "$image.exit"
    cat "$image.log"
    return "$rc"
}

(ulimit -s unlimited 2>/dev/null || true; FASTHS_DIR=. bin/fhs -O2 -S tests/ok/parallel_simd.hs -o "$dir/input.ll")
for tool in address thread; do
    flags=$tool
    if [ "$tool" = address ]; then flags=address,undefined; fi
    # Handwritten IR must opt in to the corresponding LLVM instrumentation.
    sed -E "s/^(define .*)\\{$/\\1sanitize_$tool {/" "$dir/input.ll" > "$dir/$tool.ll"
    grep -q "^define .*@range\\..*sanitize_$tool" "$dir/$tool.ll"
    set -- -O1 -g -pthread -fno-omit-frame-pointer "-fsanitize=$flags" -fno-sanitize-recover=all
    check "$dir/$tool-runtime" "$@" tests/parallel_runtime.c
    printf 'parallel runtime OK\n' | cmp - "$dir/$tool-runtime.log"
    check "$dir/$tool-program" "$@" -Wno-override-module -DFAST_POOL_SIZE=8388608ULL "$dir/$tool.ll" \
        rt/fastrt.c rt/parallel.c
    cmp tests/ok/parallel_simd.out "$dir/$tool-program.log"
done
