#!/usr/bin/env bash
# Native reference builds. Use the upstream sources and their release flags.
set -euo pipefail
export PATH="$HOME/.cargo/bin:/usr/local/bin:/usr/bin:/bin"
cd "$(dirname "$0")/../../build/kostya"
here="$PWD"
r="$here/sysroot/usr"
lib="$r/lib/x86_64-linux-gnu"
out="$here/bin"
mkdir -p bin
cd upstream
test "$(git rev-parse HEAD)" = 83852b246c4f6342ba676d3f2eabc21c3089ef18
git diff --exit-code HEAD
make -C common/libnotify target/libnotify.a
flags=(-Wall -Wextra -pedantic -Wcast-align -O3 -march=native -flto=auto -Wa,-mbranches-within-32B-boundaries -Icommon/libnotify -isystem "$r/include" -isystem "$r/include/x86_64-linux-gnu")
cc_build() {
    local name=$1 src=$2
    shift 2
    clang-20 -std=c23 "${flags[@]}" "$src" common/libnotify/target/libnotify.a -L"$lib" "$@" -o "$out/$name"
}
cpp_build() {
    local name=$1 src=$2
    shift 2
    g++ -std=c++23 "${flags[@]}" "$src" common/libnotify/target/libnotify.a -L"$lib" "$@" -o "$out/$name"
}
cc_build bf-c brainfuck/bf.c
cc_build base64-c base64/test-nolib.c
# GCC 13 spells the C23 draft mode c2x. Retain both nolib builds so that
# removing the encode loop in one build cannot silently change the ranking.
gcc -std=c2x "${flags[@]}" base64/test-nolib.c common/libnotify/target/libnotify.a -o "$out/base64-gcc"
AVX2_CFLAGS=-mavx2 SSSE3_CFLAGS=-mssse3 SSE41_CFLAGS=-msse4.1 SSE42_CFLAGS=-msse4.2 AVX_CFLAGS=-mavx \
    make -C ../aklomp lib/libbase64.o
clang-20 -std=c23 "${flags[@]}" base64/test-aklomp.c -I../aklomp/include ../aklomp/lib/libbase64.o \
    common/libnotify/target/libnotify.a -o "$out/base64-aklomp"
cc_build matmul-c matmul/matmul.c
cc_build json-yajl json/test_yajl.c -lyajl
cc_build json-yyjson json/test_yyjson.c -I../yyjson/src ../yyjson/src/yyjson.c
cpp_build bf-cpp brainfuck/bf.cpp
cpp_build base64-cpp base64/test-crypto.cpp -lcrypto
cpp_build primes-cpp primes/primes.cpp
cpp_build matmul-cpp matmul/matmul.cpp -isystem "$r/include/eigen3" -fopenmp
cpp_build json-dom json/test_simdjson_dom.cpp -lsimdjson
cpp_build json-ondemand json/test_simdjson.cpp -lsimdjson
# Check compiler sensitivity with the same C sources as the Clang builds.
gcc_build() {
    local name=$1 src=$2
    shift 2
    gcc -std=c2x "${flags[@]}" "$src" common/libnotify/target/libnotify.a -L"$lib" "$@" -o "$out/$name"
}
gcc_build bf-gcc brainfuck/bf.c
gcc_build matmul-gcc matmul/matmul.c
gcc_build base64-aklomp-gcc base64/test-aklomp.c -I../aklomp/include ../aklomp/lib/libbase64.o
gcc_build json-yajl-gcc json/test_yajl.c -lyajl
gcc_build json-yyjson-gcc json/test_yyjson.c -I../yyjson/src ../yyjson/src/yyjson.c
export RUSTFLAGS='-C target-cpu=native -C llvm-args=--x86-branches-within-32B-boundaries'
export JQ_LIB_DIR="$lib" JQ_INCLUDE_DIR="$r/include"
for crate in brainfuck/bf.rs primes/primes.rs base64/base64.rs matmul/matmul.rs matmul/rust-ndarray; do
    cargo build --release --locked --manifest-path "$crate/Cargo.toml"
done
cargo build --release --locked --manifest-path json/json.rs/Cargo.toml --bin json-struct-rs --bin json-value-rs --bin json-pull-rs
git diff --exit-code HEAD
