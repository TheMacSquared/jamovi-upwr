# Test natywny kart dokumentow na Windows, odpowiednik test-karty.command.
#   powershell -ExecutionPolicy Bypass -File packaging\tests\karty\test-karty.ps1
# Dziala na kopii packaging\build\dist\LOS-stat (build.ps1) z biezacym electron\app.
#   -Klient   podmienia tez klienta na client\dist (po: cd client; npm run build),
#             gdy build.ps1 byl uruchomiony na starszym kodzie
#   -Recznie  pomija probe automatyczna i otwiera program do prob recznych
# Plik bez polskich znakow: PowerShell 5 czyta skrypty bez BOM jako ANSI.
param([switch]$Klient, [switch]$Recznie)
$ErrorActionPreference = 'Stop'

$Repo = (Resolve-Path (Join-Path $PSScriptRoot '..\..\..')).Path
$Base = Join-Path $Repo 'packaging\build\dist\LOS-stat'
$Work = Join-Path $Repo 'packaging\build\karty'
$App  = Join-Path $Work 'LOS-stat'
$Exe  = Join-Path $App 'bin\LOS-stat.exe'
if (-not (Test-Path "$Base\bin\LOS-stat.exe")) { throw "Brak $Base. Najpierw packaging\scripts\windows\build.ps1" }
if (Get-Process -Name 'LOS-stat' -EA SilentlyContinue) { throw 'Zamknij LOS-stat przed testem.' }

New-Item -ItemType Directory -Force -Path $Work | Out-Null
& robocopy $Base $App /MIR /NFL /NDL /NJH /NJS /MT:8 | Out-Null
if ($LASTEXITCODE -ge 8) { throw "Kopiowanie programu nieudane ($LASTEXITCODE)" }

if ($Klient) {
    if (-not (Test-Path "$Repo\client\dist\index.html")) { throw 'Brak client\dist. Wykonaj: cd client; npm run build' }
    & robocopy "$Repo\client\dist" "$App\Resources\client" /MIR /NFL /NDL /NJH /NJS | Out-Null
    if ($LASTEXITCODE -ge 8) { throw "Kopiowanie klienta nieudane ($LASTEXITCODE)" }
    Copy-Item "$Repo\version" "$App\Resources\client\version" -Force
}

$Asar = Join-Path $Work 'asar'
if (Test-Path $Asar) { Remove-Item $Asar -Recurse -Force }
Copy-Item "$Repo\electron\app" $Asar -Recurse
Copy-Item "$Repo\packaging\tests\karty\karty-main.js","$Repo\packaging\tests\karty\karty-test.js" $Asar
$Package = [System.IO.File]::ReadAllText("$Asar\package.json").Replace('"main": "main.js"', '"main": "karty-main.js"')
if (-not $Package.Contains('karty-main.js')) { throw 'Nie podmieniono punktu startowego w package.json' }
[System.IO.File]::WriteAllText("$Asar\package.json", $Package)
& "$env:WINDIR\System32\cmd.exe" /c "set NoDefaultCurrentDirectoryInExePath=&& npx --yes @electron/asar pack `"$Asar`" `"$App\bin\resources\app.asar`""
if ($LASTEXITCODE -ne 0) { throw 'Pakowanie app.asar nieudane' }
Remove-Item $Asar -Recurse -Force

$env:LOS_KARTY_DOM = Join-Path $Work 'dom'
New-Item -ItemType Directory -Force -Path $env:LOS_KARTY_DOM | Out-Null
if ($Recznie) {
    Remove-Item Env:LOS_KARTY_WYNIKI -EA SilentlyContinue
    Start-Process $Exe
    exit 0
}

$Out = Join-Path $Work ('wyniki-' + (Get-Date -Format 'yyyyMMdd-HHmmss'))
New-Item -ItemType Directory -Force -Path $Out | Out-Null
$env:LOS_KARTY_WYNIKI = $Out
& git -C $Repo rev-parse --short HEAD | Set-Content "$Out\wersja"
& git -C $Repo status --short | Add-Content "$Out\wersja"
Write-Host "Nie uzywaj klawiatury ani myszy w oknach testu. Wyniki: $Out"
$Process = Start-Process $Exe -PassThru -RedirectStandardOutput "$Out\program.log" -RedirectStandardError "$Out\bledy.log"
$null = $Process.Handle    # bez tego ExitCode bywa pusty
$Process.WaitForExit()
Remove-Item Env:LOS_KARTY_WYNIKI
Write-Host "Kod wyjscia programu: $($Process.ExitCode)"
if (Test-Path "$Out\wynik.log") { Get-Content "$Out\wynik.log" -Encoding UTF8 }
# program konczy sie kodem 0 takze przy nieudanych sprawdzeniach
$Code = $Process.ExitCode
$Failed = 1
if (Test-Path "$Out\wynik.json") { $Failed = ([System.IO.File]::ReadAllText("$Out\wynik.json") | ConvertFrom-Json).failed }
if ($Code -eq 0 -and $Failed -ne 0) { $Code = 1 }
Write-Host "Kod wyjscia testu: $Code"
exit $Code
