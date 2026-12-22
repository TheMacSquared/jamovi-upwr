# Test natywny kart dokumentow na Windows, odpowiednik test-karty.command.
#   powershell -ExecutionPolicy Bypass -File packaging\tests\karty\test-karty.ps1
# Dziala na kopii packaging\build\dist\LOS-stat (build.ps1) z biezacym electron\app.
#   -Klient   podmienia tez klienta na client\dist (po: cd client; npm run build),
#             gdy build.ps1 byl uruchomiony na starszym kodzie
#   -Serwer   podmienia tez kod Pythona serwera na server\jamovi\server z repozytorium,
#             gdy build.ps1 byl uruchomiony na starszym kodzie
#   -Recznie  pomija probe automatyczna i otwiera program do prob recznych
# Plik bez polskich znakow: PowerShell 5 czyta skrypty bez BOM jako ANSI.
param([switch]$Klient, [switch]$Serwer, [switch]$Recznie)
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

if ($Serwer) {
    $Files = & git -C $Repo ls-files -- server/jamovi/server | Where-Object { $_ -like '*.py' }
    if (-not $Files) { throw 'Brak kodu serwera w repozytorium' }
    foreach ($File in $Files) {
        $Target = Join-Path "$App\Resources" $File
        New-Item -ItemType Directory -Force -Path (Split-Path $Target) | Out-Null
        Copy-Item (Join-Path $Repo $File) $Target -Force
    }
    # ta sama latka co w build.ps1: na Windows nie ma wtyczek readstat i librdata
    $Formats = "$App\Resources\server\jamovi\server\formatio\__init__.py"
    $Text = [System.IO.File]::ReadAllText($Formats)
    if ($Text -notmatch 'except ImportError') {
        $Text = $Text -replace "(for plugin in plugins:\r?\n)(\s+)module = importlib\.import_module\(plugin, 'jamovi\.server\.formatio'\)", "`$1`$2try:`r`n`$2    module = importlib.import_module(plugin, 'jamovi.server.formatio')`r`n`$2except ImportError:`r`n`$2    continue"
        if ($Text -notmatch 'except ImportError') { throw 'Latka formatio nie pasuje do kodu serwera' }
        [System.IO.File]::WriteAllText($Formats, $Text)
    }
    if (-not (Select-String -Path "$App\Resources\server\jamovi\server\analyses\analysis.py" -Pattern 'def unfinished' -Quiet)) { throw 'Kod serwera nie zostal podmieniony' }
    Write-Host "Podmieniono kod serwera ($(@($Files).Count) plikow)"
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
