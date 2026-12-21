# Build the optional Windows x64 DXR 1.1 renderer. Run from the repository root.
$ErrorActionPreference = 'Stop'
& "$PSScriptRoot/../bootstrap/build.ps1" -EnvironmentOnly
$target = "$PSScriptRoot/../build/studio3d"
$native = "$PSScriptRoot/../native"
$artifacts = "$target/dxr"
New-Item -ItemType Directory -Force -Path $artifacts | Out-Null
$dxc = Join-Path $env:WindowsSdkVerBinPath 'x64\dxc.exe'
$clang = if ($env:CLANG) { $env:CLANG } else { "clang.exe" }
& $dxc -T cs_6_5 -E main -WX -O3 -Fh "$artifacts/trace_shader.h" -Vn studioShader "$native/studio_dxr.hlsl"
if ($LASTEXITCODE) { throw 'DXC failed' }
& $clang -c -O3 -ffp-contract=off -fms-runtime-lib=static "$native/pathtrace.c" -o "$artifacts/pathtrace.obj"
if ($LASTEXITCODE) { throw 'CPU validation kernel build failed' }
& cl.exe /nologo /std:c++17 /EHsc /W4 /WX /O2 /MT /LD "/I$artifacts" "$native/studio_dxr.cpp" "/Fo$artifacts/studio_dxr.obj" "$artifacts/pathtrace.obj" /link d3d12.lib dxgi.lib /EXPORT:hs3_graph /EXPORT:hs3_tone /EXPORT:hs3_filter /EXPORT:hs3_prepare "/OUT:$target/studio_dxr.dll" "/IMPLIB:$artifacts/studio_dxr.lib"
if ($LASTEXITCODE) { throw 'DXR library link failed' }
