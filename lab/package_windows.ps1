# Buduje klienta, Lab i instalator w packaging/build/dist.
# Wymaga katalogu lab/runtime (WINDOWS.md), Node.js, Rust i NSIS.
$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $true
$lab = $PSScriptRoot
$makensis = "${env:ProgramFiles(x86)}\NSIS\makensis.exe"

Push-Location "$lab\..\client"
try { npm run build } finally { Pop-Location }

Push-Location $lab
try {
    & .\runtime\Frameworks\python\python.exe -B .\prepare_shared.py
    cargo build --release --locked
    $version = (cargo metadata --no-deps --format-version 1 | ConvertFrom-Json).packages[0].version
    $dist = New-Item -ItemType Directory -Force ..\packaging\build\dist
    $output = Join-Path $dist "LOS-stat-Lab-$version-x64-setup.exe"
    & $makensis /V2 "/DVERSION=$version" "/DOUTPUT=$output" .\installer.nsi
    Get-FileHash $output | Select-Object Hash, Path
} finally { Pop-Location }
