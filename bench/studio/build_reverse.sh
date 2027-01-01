#!/usr/bin/env bash
# Optional local build & dependency fetch for the Studio reverse AD benchmark (#34).
# All downloads and toolchains stay strictly inside build/studio/ under this checkout.
# Usage:
#   bash bench/studio/build_reverse.sh                # build FastHs + CppAD/ADOL-C (and HordeAd if present)
#   bash bench/studio/build_reverse.sh --fetch        # also fetch CppAD/ADOL-C .debs (historical + CppAD)
#   bash bench/studio/build_reverse.sh --fetch-jax    # install pinned JAX CPU x64 into build/studio/jax-venv
#   bash bench/studio/build_reverse.sh --fetch-horde  # install pinned GHC 9.12.4 + cabal + build horde-reverse
#   bash bench/studio/build_reverse.sh --fetch-all    # fetch and build all four peer runners
set -euo pipefail
cd "$(dirname "$0")/../.."
ulimit -s unlimited 2>/dev/null || true

FETCH_AD=0
FETCH_JAX=0
FETCH_HORDE=0
for arg in "$@"; do
    case "$arg" in
        --fetch)       FETCH_AD=1 ;;
        --fetch-jax)   FETCH_JAX=1 ;;
        --fetch-horde) FETCH_HORDE=1 ;;
        --fetch-all)   FETCH_AD=1; FETCH_JAX=1; FETCH_HORDE=1 ;;
        *) echo "unknown option: $arg" >&2; exit 2 ;;
    esac
done

d="$PWD/build/studio"
pkg="$d/ad"
mkdir -p "$d" "$pkg"

# 1. FastHs runner (always built using preinstalled bin/fhs).
bin/fhs --allow-io --legacy-regions -O2 -march=native --recursion-limit=1024 --json \
    bench/studio/Reverse.hs -o "$d/reverse" >"$d/reverse.json"

# 2. CppAD and ADOL-C native runners (Ubuntu 24.04 .debs verified by ad.sha256).
have_ad=1
while read -r sha path; do
    f="$pkg/${path##*/}"
    if [[ $FETCH_AD -eq 1 && ! -f "$f" ]]; then
        curl -fsSL --retry 2 --proto '=https' "https://archive.ubuntu.com/ubuntu/$path" -o "$f.part"
        mv "$f.part" "$f"
    fi
    if [[ ! -f "$f" ]]; then
        have_ad=0
        break
    fi
    printf '%s  %s\n' "$sha" "$f" | sha256sum -c -
    dpkg-deb -x "$f" "$pkg"
done <bench/studio/ad.sha256

if [[ $have_ad -eq 1 ]]; then
    p="$pkg/usr"
    lib="$p/lib/x86_64-linux-gnu"
    for cxx in clang++ g++; do
        args=(-std=c++17 -O3 -ffp-contract=off -march=native -DNDEBUG
              -I"$p/include" -L"$lib" -Wl,-rpath,"$lib" bench/studio/reverse.cpp)
        "$cxx" "${args[@]}" -ladolc -o "$d/$cxx-adolc"
        "$cxx" "${args[@]}" -DUSE_CPPAD -lcppad_lib -o "$d/$cxx-cppad"
    done
else
    echo "note: CppAD/ADOL-C .debs not present; pass --fetch to download them." >&2
fi

# 3. Optional pinned JAX CPU (64-bit) local virtualenv inside build/studio/jax-venv.
if [[ $FETCH_JAX -eq 1 ]]; then
    if [[ ! -x "$d/jax-venv/bin/python" ]]; then
        python3 -m venv --without-pip "$d/jax-venv"
    fi
    python3 -m pip --python "$d/jax-venv/bin/python" install \
        --no-cache-dir --only-binary=:all: --require-hashes \
        -r bench/studio/jax.requirements.txt
fi

# 4. Optional pinned GHC 9.12.4 + cabal-install 3.14.2.0 + horde-ad 0.3.0.0 inside build/studio/.
if [[ $FETCH_HORDE -eq 1 ]]; then
    tc="$d/toolchain"
    ghc_root="$tc/ghc"
    mkdir -p "$tc/downloads" "$tc/bin" "$ghc_root"
    if [[ ! -x "$tc/bin/cabal" ]]; then
        read -r cabal_sha cabal_url < <(grep 'cabal-install-' bench/studio/ghc.sha256)
        curl -fsSL --retry 2 --proto '=https' "$cabal_url" -o "$tc/downloads/cabal.tar.xz"
        printf '%s  %s\n' "$cabal_sha" "$tc/downloads/cabal.tar.xz" | sha256sum -c -
        tar -xf "$tc/downloads/cabal.tar.xz" -C "$tc/bin"
        chmod +x "$tc/bin/cabal"
        rm -f "$tc/downloads/cabal.tar.xz"
    fi
    if [[ ! -x "$ghc_root/bin/ghc" ]]; then
        read -r ghc_sha ghc_url < <(grep '/ghc-9.12.4-' bench/studio/ghc.sha256)
        curl -fsSL --retry 2 --proto '=https' "$ghc_url" -o "$tc/downloads/ghc.tar.xz"
        printf '%s  %s\n' "$ghc_sha" "$tc/downloads/ghc.tar.xz" | sha256sum -c -
        tar -xf "$tc/downloads/ghc.tar.xz" -C "$tc/downloads"
        rm -f "$tc/downloads/ghc.tar.xz"
        ghc_canon="$(realpath "$ghc_root")"
        (
            cd "$tc/downloads/ghc-9.12.4-x86_64-unknown-linux"
            rm -rf doc
            ./configure --prefix="$ghc_canon"
            make install
        )
        rm -rf "$tc/downloads/ghc-9.12.4-x86_64-unknown-linux"
        find "$ghc_root" -type f \( -name '*_p-ghc*.so' -o -name '*_p.a' -o -name '*.p_hi' \) -delete
    fi
fi

if [[ -x "$d/toolchain/ghc/bin/ghc" && -x "$d/toolchain/bin/cabal" ]]; then
    export CABAL_DIR="$d/cabal"
    export PATH="$d/toolchain/ghc/bin:$d/toolchain/bin:$PATH"
    mkdir -p "$CABAL_DIR"
    if [[ $FETCH_HORDE -eq 1 || ! -d "$CABAL_DIR/packages" ]]; then
        cabal update
    fi
    (
        cd bench/studio/horde
        cabal build exe:horde-reverse --builddir="$d/horde-dist" -j4
        cp "$(cabal list-bin exe:horde-reverse --builddir="$d/horde-dist")" "$d/horde-reverse"
    )
elif [[ $FETCH_HORDE -eq 0 ]]; then
    echo "note: GHC 9.12.4 + horde-ad toolchain not present; pass --fetch-horde to install locally." >&2
fi
