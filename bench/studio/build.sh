#!/usr/bin/env bash
# Linux x86-64. Prerequisite headers and Cargo dependencies are documented
# in bench/numerics. The ordinary test target never downloads them.
set -euo pipefail
cd "$(dirname "$0")/../.."
ulimit -s unlimited
d="$PWD/build/studio"
p="$PWD/build/numerics/prefix/usr/include"
mkdir -p "$d"
test -f "$p/boost/math/differentiation/autodiff.hpp"
test -f "$p/eigen3/Eigen/Core"
bin/fhs -O2 -march=native --recursion-limit=1024 --json bench/studio/Studio.hs -o build/studio/fhs >"$d/fhs.json"
for cxx in clang++ g++; do
    "$cxx" -std=c++17 -O3 -ffp-contract=off -march=native -DNDEBUG -I"$p" -I"$p/eigen3" \
        bench/studio/peer.cpp -o "$d/$cxx"
done
RUSTFLAGS="-C target-cpu=native" cargo build --release --locked --offline \
    --manifest-path bench/studio/rust/Cargo.toml --target-dir "$d/cargo"
