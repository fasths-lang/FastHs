#requires -Version 7.4
# Requires the Win64 LLVM and Rust tools on PATH and a built bin/fhs.exe.
# Include contains boost/ and eigen3/, CppAD contains cppad/. Pass the LP64
# MKL runtime DLL and a SciPy LP64 OpenBLAS DLL with scipy_ exported symbols.
param(
    [Parameter(Mandatory)][string]$Include,
    [Parameter(Mandatory)][string]$CppAD,
    [Parameter(Mandatory)][string]$Mkl,
    [Parameter(Mandatory)][string]$OpenBlas,
    [Parameter(Mandatory)][int]$Core,
    [int]$Rounds = 9,
    [string]$BuildDir = 'build/win-bench',
    [string]$Previous,
    [switch]$SkipBuild
)
$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true
$oldPath = $env:PATH
$oldFlags = $env:RUSTFLAGS
Push-Location (Join-Path $PSScriptRoot '..')
try {
    & ./bootstrap/build.ps1 -EnvironmentOnly
    $w = (New-Item -ItemType Directory -Force $BuildDir).FullName
    $env:PATH = "$(Split-Path $Mkl);$(Split-Path $OpenBlas);$env:PATH"
    $env:RUSTFLAGS = '-C target-cpu=native'
    if (!$SkipBuild) {
        $flags = @('-std=c++17','-O3','-march=native','-ffp-contract=off','-DNDEBUG',
                   '-D_CRT_SECURE_NO_WARNINGS',"-I$Include","-I$Include/eigen3")
        # Expand exactly the same loops as the Linux stream comparison.
        @'
from pathlib import Path
import shutil, sys
sys.path.insert(0, "bench/studio")
import stream
d = stream.D = Path(sys.argv[1])/"stream"
stream.expanded("Studio.hs", "      onceMedia task a b\n"*2,
                "      mapM_ (\\_ -> onceMedia task a b) [1..13]\n", 1)
stream.expanded("peer.cpp", "for(int t=0;t<2;++t)", "for(int t=0;t<13;++t)", 3)
stream.expanded("rust/src/main.rs", "for _ in 0..2 {", "for _ in 0..13 {", 3)
for name in ("Cargo.toml", "Cargo.lock"):
    shutil.copyfile(Path("bench/studio/rust")/name, d/"rust"/name)
'@ | python - $w
        New-Item -ItemType Directory -Force "$w/finalbins" | Out-Null
        foreach ($src in 'bench/studio/Studio', 'bench/studio/Reverse', 'bench/numerics/Bench',
                         'bench/flow/Buffer', 'bench/flow/Linear', "$w/stream/Studio") {
            $name = Split-Path -Leaf $src
            $dest = if ($src.StartsWith("$w/stream/")) { $src } else { "$w/finalbins/$name" }
            $limit = if ($name -eq 'Linear') { 2048 } else { 1024 }
            & ./bin/fhs.exe -O2 -march=native "--recursion-limit=$limit" --json "$src.hs" -o "$dest.exe" > "$dest.json"
        }
        foreach ($pkg in 'bench/numerics', 'bench/studio', "$w/stream") {
            $target = if ($pkg -eq "$w/stream") { "$w/stream/cargo" } else { "$w/cargo" }
            cargo build --release --locked --manifest-path "$pkg/rust/Cargo.toml" --target-dir $target
        }
        clang++ @flags bench/studio/peer.cpp -o "$w/peer.exe"
        clang++ @flags "$w/stream/peer.cpp" -o "$w/stream/peer.exe"
        clang++ @flags bench/flow/linear.cpp -o "$w/eigen.exe"
        clang++ @flags -DUSE_CPPAD "-I$CppAD" bench/studio/reverse.cpp -o "$w/reverse-peer.exe"
        clang++ @flags -DFASTHS_BENCH_NO_GSL -DFASTHS_BENCH_STD_ERFC -c bench/numerics/peers.cpp -o "$w/peers.obj"
        foreach ($vendor in 'mkl', 'open') {
            $dll = if ($vendor -eq 'mkl') { Get-Item $Mkl } else { Get-Item $OpenBlas }
            $prefix = if ($vendor -eq 'mkl') { '' } else { 'scipy_' }
            $defs = @("-Dcblas_dgemm=${prefix}cblas_dgemm", "-Ddgesdd_=${prefix}dgesdd_")
            @("LIBRARY $($dll.Name)",'EXPORTS',"${prefix}cblas_dgemm","${prefix}dgesdd_") |
                Set-Content -Encoding ascii "$w/$vendor.def"
            lib.exe /machine:x64 "/def:$w/$vendor.def" "/out:$w/$vendor.lib"
            clang++ @flags @defs -DFASTHS_BENCH_STD_ERFC bench/numerics/linalg.cpp "$w/peers.obj" "$w/$vendor.lib" -o "$w/$vendor.exe"
        }
    }
    $extra = @()
    if ($Previous) { $extra = @('--previous', $Previous) }
    python bench/windows.py --core $Core --dir $w --rounds $Rounds --out "$w/results.json" @extra
} finally {
    $env:PATH = $oldPath
    $env:RUSTFLAGS = $oldFlags
    Pop-Location
}
