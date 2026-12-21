#!/bin/sh
# WSL with Windows Python on PATH. Link the exported FastHs kernel only.
set -eu
cd "$(dirname "$0")/.."
dir=build/perf-goal/hybrid
mkdir -p "$dir"
FASTHS_DIR=. bin/fhs -O2 -S bench/fasths/hybrid.hs -o "$dir/hybrid.ll"
"${OPT:-opt}" -passes='internalize,globaldce' -internalize-public-api-list=hs_benchmark \
    "$dir/hybrid.ll" -S -o "$dir/pure.ll"
"${CLANG:-clang}" -target x86_64-pc-windows-msvc -Wno-override-module -O2 -c "$dir/pure.ll" -o "$dir/hybrid.obj"
linker=${LINKER:-"$(rustc --print sysroot)/lib/rustlib/x86_64-unknown-linux-gnu/bin/rust-lld"}
"$linker" -flavor link /dll /noentry /nodefaultlib /opt:ref /export:hs_benchmark \
    /out:"$dir/fh_hybrid.dll" "$dir/hybrid.obj"
python.exe "$(wslpath -w "$PWD/bench/hybrid.py")" "$(wslpath -w "$PWD/$dir/fh_hybrid.dll")" "$@"
