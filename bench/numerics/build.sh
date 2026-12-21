#!/usr/bin/env bash
# Ubuntu 24.04 x86-64, local extraction only. Never download as part of make.
set -euo pipefail
cd "$(dirname "$0")/../.."
ulimit -s unlimited
d="$PWD/build/numerics"
src="$PWD/bench/numerics"
mkdir -p "$d/pkg" "$d/prefix"
(
    cd "$d/pkg"
    if [[ ${1-} == --fetch ]]; then
        while read -r digest file; do
            if [[ -f $file ]]; then continue; fi
            case "$file" in
                libboost*) path=main/b/boost1.83 ;;
                libeigen*) path=universe/e/eigen3 ;;
                libgsl*) path=universe/g/gsl ;;
                libopenblas*) path=universe/o/openblas ;;
                libquantlib*) path=universe/q/quantlib ;;
                mkl-*.whl)
                    python3 -m pip download --only-binary=:all: --no-deps --dest . mkl==2025.3.0
                    continue ;;
                *) exit 1 ;;
            esac
            curl -fsSL --retry 2 --proto '=https' \
                "https://archive.ubuntu.com/ubuntu/pool/$path/$file" -o "$file.part"
            printf '%s  %s\n' "$digest" "$file.part" | sha256sum -c -
            mv "$file.part" "$file"
        done < "$src/sha256.txt"
    fi
    sha256sum -c "$src/sha256.txt"
    while read -r digest file; do
        case "$file" in
            *.deb) dpkg-deb -x "$file" ../prefix ;;
            *.whl) python3 -m zipfile -e "$file" ../prefix/mkl ;;
        esac
    done < "$src/sha256.txt"
)
p="$d/prefix/usr"
lib="$p/lib/x86_64-linux-gnu"
mkl=$(dirname "$(find "$d/prefix/mkl" -name libmkl_rt.so.2 -print -quit)")
bin/fhs -O2 -march=native --recursion-limit=1024 --json bench/numerics/Bench.hs \
    -o build/numerics/fhs > "$d/fhs.json"
for cxx in g++ clang++; do
    flags=(-std=c++17 -DNDEBUG -O3 -march=native -I"$p/include" -I"$p/include/eigen3")
    for file in peers linalg; do
        "$cxx" "${flags[@]}" -c "$src/$file.cpp" -o "$d/$cxx-$file.o"
    done
    for vendor in mkl blas; do
        if [[ $vendor == mkl ]]; then
            blas="$mkl/libmkl_rt.so.2"
        else
            blas="$lib/openblas-pthread/libopenblas.so"
        fi
        "$cxx" "$d/$cxx-peers.o" "$d/$cxx-linalg.o" "$blas" -L"$lib" \
            -lgsl -lgslcblas -L"$p/lib" -lQuantLib \
            -Wl,--disable-new-dtags,-rpath,"$p/lib:$lib:$mkl:$lib/openblas-pthread" \
            -o "$d/$cxx-$vendor"
    done
done
manifest="$src/rust/Cargo.toml"
if [[ ${1-} == --fetch ]]; then
    cargo fetch --locked --manifest-path "$manifest"
fi
RUSTFLAGS="-C target-cpu=native" cargo build --quiet --frozen --release \
    --manifest-path "$manifest" --target-dir "$d/rust"
cp "$d/rust/release/rust-numerics" "$d/rust-numerics"
