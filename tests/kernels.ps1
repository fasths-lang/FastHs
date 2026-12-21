# Run the same byte and numeric oracles as the Linux sanitizer harnesses.
param([string]$Clang = 'clang')
$ErrorActionPreference = 'Stop'
Push-Location (Join-Path $PSScriptRoot '..')
try {
    New-Item -ItemType Directory -Force build/kernels | Out-Null
    foreach ($mode in 'native', 'scalar') {
        $flag = if ($mode -eq 'scalar') { '-DFASTHS_SIMD_SCALAR' } else { '-DFASTHS_WIN_KERNELS' }
        foreach ($suite in 'media', 'linear', 'simd') {
            $image = "build/kernels/$suite-$mode.exe"
            & $Clang -O2 -fno-inline -fno-builtin -ffunction-sections -fdata-sections -fms-runtime-lib=dll `
                -DFASTHS_SHA2_SCALAR -D_CRT_SECURE_NO_WARNINGS '-Wl,/nodefaultlib:libcmt' '-Wl,/OPT:REF' `
                $flag "tests/${suite}_runtime.c" -o $image
            if ($LASTEXITCODE -ne 0) { throw "Building $image exited with $LASTEXITCODE" }
            & "./$image"
            if ($LASTEXITCODE -ne 0) { throw "$image exited with $LASTEXITCODE" }
        }
    }
} finally {
    Pop-Location
}
