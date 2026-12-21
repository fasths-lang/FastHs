#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."
ulimit -s unlimited
d="$PWD/build/studio"
pkg="$d/ad"
mkdir -p "$pkg"
while read -r sha path; do
    f="$pkg/${path##*/}"
    if [[ ${1-} == --fetch && ! -f "$f" ]]; then
        curl -fsSL --retry 2 --proto '=https' "https://archive.ubuntu.com/ubuntu/$path" -o "$f"
    fi
    printf '%s  %s\n' "$sha" "$f" | sha256sum -c -
    dpkg-deb -x "$f" "$pkg"
done <bench/studio/ad.sha256
p="$pkg/usr"
lib="$p/lib/x86_64-linux-gnu"
bin/fhs -O2 -march=native --recursion-limit=1024 --json bench/studio/Reverse.hs \
    -o build/studio/reverse >"$d/reverse.json"
for cxx in clang++ g++; do
    args=(-std=c++17 -O3 -ffp-contract=off -march=native -DNDEBUG
          -I"$p/include" -Ibuild/numerics/prefix/usr/include/eigen3
          -L"$lib" -Wl,-rpath,"$lib" bench/studio/reverse.cpp)
    "$cxx" "${args[@]}" -ladolc -o "$d/$cxx-adolc"
    "$cxx" "${args[@]}" -DUSE_CPPAD -lcppad_lib -o "$d/$cxx-cppad"
done
