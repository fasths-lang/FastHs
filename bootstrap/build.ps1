# Native x64 Windows build with LLVM clang, the MSVC libraries and the Windows SDK.
# Zero MSYS2 required: auto-discovers LLVM clang and Visual Studio / Windows SDK.
[CmdletBinding()]
param([switch]$Check, [switch]$Test, [switch]$EnvironmentOnly)

$ErrorActionPreference = 'Stop'
$previousFastHsDir = $env:FASTHS_DIR
$previousClang = $env:CLANG
$previousCompat = $env:FASTHS_COMPAT_FLAGS

function Find-VsVars64 {
    $vswhere = Join-Path ${env:ProgramFiles(x86)} 'Microsoft Visual Studio\Installer\vswhere.exe'
    if (Test-Path $vswhere) {
        $inst = & $vswhere -latest -prerelease -products * -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath 2>$null
        if ($inst) {
            $bat = Join-Path $inst 'VC\Auxiliary\Build\vcvars64.bat'
            if (Test-Path $bat) { return $bat }
        }
    }
    foreach ($root in @($env:ProgramFiles, ${env:ProgramFiles(x86)})) {
        if (-not $root) { continue }
        $vsBase = Join-Path $root 'Microsoft Visual Studio'
        if (Test-Path $vsBase) {
            $found = Get-ChildItem -Path $vsBase -Filter 'vcvars64.bat' -Recurse -ErrorAction SilentlyContinue | Select-Object -First 1
            if ($found) { return $found.FullName }
        }
    }
    return $null
}

function Import-VcVarsIfNeeded {
    if ($env:INCLUDE -and $env:LIB) { return }
    $bat = Find-VsVars64
    if (-not $bat) { return }
    $lines = cmd.exe /c "`"$bat`" >nul 2>&1 && set"
    foreach ($line in $lines) {
        $idx = $line.IndexOf('=')
        if ($idx -gt 0) {
            [Environment]::SetEnvironmentVariable($line.Substring(0, $idx), $line.Substring($idx + 1), 'Process')
        }
    }
}

function Find-Clang {
    if ($env:CLANG -and (Test-Path $env:CLANG)) { return $env:CLANG }
    $cmd = Get-Command clang -ErrorAction SilentlyContinue
    if ($cmd) { return $cmd.Source }
    foreach ($cand in @(
        (Join-Path $env:ProgramFiles 'LLVM\bin\clang.exe'),
        (Join-Path ${env:ProgramFiles(x86)} 'LLVM\bin\clang.exe')
    )) {
        if ($cand -and (Test-Path $cand)) { return $cand }
    }
    $vswhere = Join-Path ${env:ProgramFiles(x86)} 'Microsoft Visual Studio\Installer\vswhere.exe'
    if (Test-Path $vswhere) {
        $inst = & $vswhere -latest -prerelease -products * -property installationPath 2>$null
        if ($inst) {
            $vsClang = Join-Path $inst 'VC\Tools\Llvm\x64\bin\clang.exe'
            if (Test-Path $vsClang) { return $vsClang }
        }
    }
    return 'clang'
}

function Get-Sha256Hex([string]$Path) {
    $sha = [System.Security.Cryptography.SHA256]::Create()
    try {
        $fs = [IO.File]::OpenRead((Resolve-Path $Path))
        try {
            $bytes = $sha.ComputeHash($fs)
            return ([BitConverter]::ToString($bytes).Replace('-', '').ToLowerInvariant())
        } finally { $fs.Dispose() }
    } finally { $sha.Dispose() }
}

Push-Location (Join-Path $PSScriptRoot '..')
try {
    Import-VcVarsIfNeeded
    if ($EnvironmentOnly) {
        if (-not ($env:INCLUDE -and $env:LIB)) { throw "MSVC and Windows SDK not found" }
        return
    }
    $clang = Find-Clang
    $env:CLANG = $clang
    $pool = if ($env:POOL) { $env:POOL } else { '4294967296' }
    $env:FASTHS_DIR = '.'
    New-Item -ItemType Directory -Force bin, build | Out-Null
    # Precompile rt/fastrt.o once so every subsequent fhs/fhsi build skips recompiling C runtime (~4x faster).
    & $clang -O2 -fno-stack-protector -fno-builtin -ffunction-sections -fdata-sections -fms-runtime-lib=dll -Irt -c rt/fastrt.c -o rt/fastrt.o
    if ($LASTEXITCODE -ne 0) { throw "Compiling rt/fastrt.o exited with $LASTEXITCODE" }

    & $clang -O2 -fno-stack-protector -fno-builtin -ffunction-sections -fdata-sections -fms-runtime-lib=dll -Irt -c rt/parallel.c -o rt/parallel.o
    if ($LASTEXITCODE -ne 0) { throw "Compiling rt/parallel.o exited with $LASTEXITCODE" }

    foreach ($tool in 'fhs0', 'fhs', 'fhsi', 'fhsfmt', 'fhsls') {
        & python -I -B bootstrap/host.py $tool $pool
        if ($LASTEXITCODE -ne 0) { throw "Building $tool exited with $LASTEXITCODE" }
    }

    if ($Check) {
        & ./bin/fhs.exe --allow-io --legacy-regions -O1 -S "--pool=$pool" -isrc src/Main.hs -o build/fhs-stage3.ll
        if ($LASTEXITCODE -ne 0) { throw "Stage 3 exited with $LASTEXITCODE" }
        foreach ($file in 'build\fhs0.ll', 'build\fhs-stage3.ll') {
            & fc.exe /b bin\fhs.ll $file > $null
            if ($LASTEXITCODE -ne 0) { throw "Bootstrap mismatch between bin/fhs.ll and $file" }
        }
        Write-Output ("Bootstrap fixpoint SHA-256 " + (Get-Sha256Hex 'bin/fhs.ll'))
    }
    if ($Test) {
        & ./tests/kernels.ps1 -Clang $clang
        & python tests/resource_defaults.py
        if ($LASTEXITCODE -ne 0) { throw "Resource defaults failed" }
        $env:FASTHS_COMPAT_FLAGS = '--allow-io --legacy-regions'
        foreach ($suite in 'dependent', 'dependent_differential', 'windows_bench') {
            & python "tests/$suite.py"
            if ($LASTEXITCODE -ne 0) { throw "$suite exited with $LASTEXITCODE" }
        }
        & python tests/run.py
        if ($LASTEXITCODE -ne 0) { throw "Test suite exited with $LASTEXITCODE" }
    }
} finally {
    $env:FASTHS_DIR = $previousFastHsDir
    $env:CLANG = $previousClang
    $env:FASTHS_COMPAT_FLAGS = $previousCompat
    Pop-Location
}
