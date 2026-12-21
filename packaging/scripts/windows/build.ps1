# build.ps1 — natywny (dockerless) build LOS-stat (dawniej jUPWR) na Windows x64, pod R 4.6.
#
# Toolchain mieszany (jak w packaging/20-build-windows.md):
#   - jamovi.core (Cython)  -> MSVC (VS2022 Build Tools) + Boost 1.84 vc143
#   - silnik C++            -> RTools45 mingw (gcc 14, static.posix) + Boost 1.84 mingw
#   - moduly R              -> R 4.6 (+ user-lib z zaleznosciami), jmc (jamovi-compiler)
#   - Python bundla         -> python-build-standalone 3.12 (relokowalny)
#
# Wymagania na maszynie (zob. sekcja PREREQ ponizej): VS2022 BuildTools (VCTools),
# RTools45, R 4.6.0, Node 20+, cmake, internet (CRAN/posit, GitHub).
#
# Skrypt jest IDEMPOTENTNY tam gdzie to tanie (pomija gotowe kroki). Artefakty:
#   packaging/build/{stage,dist,deps}/   (ignorowane przez git)
# Wynik: packaging/build/dist/LOS-stat/  + (opcjonalnie) LOS-stat-<wersja>-portable-win64.zip
#
# UWAGA — ten skrypt zaklada, ze w drzewie ZRODLOWYM sa juz nasze patche:
#   * jamovi-compiler/index.js  (galaz win32 honoruje --rhome)
#   * jamovi-compiler/snapshots.js  (wpis '4.6.0')
#   * engine/Makefile.in  (blok Windows: nazwy boost layout=system, -std=gnu++17,
#                          zmienne BOOST_LIBDIR/NANOMSG_DIR/PROTOBUF_DIR, $(EXTRA_LIBS))
# Patche do plikow POBIERANYCH/VENDOROWANYCH (nanomsg, formatio) aplikuje sam skrypt.
#
# -InternalModules: dodatkowo .jmo modulow WEWNETRZNYCH (jRol, jPomiar, jWody, kroki
# 4g-4i). Sa zamrozone i poza wydaniem (packaging/MODULES.md), wiec domyslnie,
# takze z release.ps1, sie ich nie buduje.

param([switch]$InternalModules)

$ErrorActionPreference = "Stop"

# ---------------------------------------------------------------------------
# Konfiguracja (DOSTOSUJ do maszyny)
# ---------------------------------------------------------------------------
$RepoRoot   = (Resolve-Path "$PSScriptRoot\..\..\..").Path
$BuildDir   = Join-Path $RepoRoot "packaging\build"
$Stage      = Join-Path $BuildDir "stage"
$Payload    = Join-Path $Stage "jamovi"
$Dist       = Join-Path $BuildDir "dist"
$Deps       = Join-Path $BuildDir "deps"
$Scratch    = Join-Path $BuildDir "dl"          # pobierane archiwa

$AppName    = "LOS-stat"
$JamoviVer  = (Get-Content (Join-Path $RepoRoot "version")).Trim()         # np. 2.7.35.0
$JupwrVer   = ((Select-String -Path (Join-Path $RepoRoot "client\common\jupwr.ts") -Pattern "JUPWR_VERSION\s*=\s*'([0-9.]+)'").Matches.Groups[1].Value)
if (-not $JupwrVer) { $JupwrVer = $JamoviVer }

$RHome      = "C:\Program Files\R\R-4.6.0"                 # R 4.6 (pod ktory budujemy)
# Windows R rejects C.UTF-8 and silently builds broken lazy-load databases
# in the C locale. Use a Windows UTF-8 locale for R and all jmc children.
$env:LC_ALL = $env:LC_CTYPE = $env:LANG = 'en_US.UTF-8'
& "$RHome\bin\x64\Rscript.exe" --vanilla -e 'stopifnot(l10n_info()[["UTF-8"]])'
if ($LASTEXITCODE -ne 0) { throw "R: wymagane srodowisko UTF-8" }
$RHomeShort = (& "$RHome\bin\x64\R.exe" RHOME).Trim()      # krotka sciezka bez spacji (mingw)
$UserLib    = "$env:LOCALAPPDATA\R\win-library\4.6"        # tu sa ciezkie pakiety (ggplot2, car...)
$RtoolsMingw= "C:\rtools45\x86_64-w64-mingw32.static.posix"
$RtoolsUsr  = "C:\rtools45\usr\bin"
$BoostRoot  = "C:\local\boost_1_84_0"                      # zrodla + prebuilt MSVC (lib64-msvc-14.3)
$Vcvars     = "C:\Program Files (x86)\Microsoft Visual Studio\2022\BuildTools\VC\Auxiliary\Build\vcvars64.bat"

# Electron 43 = najstarsza wspierana linia (EOL 2027-01); 32.x poza wsparciem od 03.2025.
# NIE 44+: tam clipboard przeszedl na W3C (Promise, brak readHTML) -> wymaga zmian w main.js
$ElectronVer= "43.4.1"
$PbsUrl     = "https://github.com/astral-sh/python-build-standalone/releases/download/20250612/cpython-3.12.11+20250612-x86_64-pc-windows-msvc-install_only_stripped.tar.gz"
$NanomsgUrl = "https://github.com/nanomsg/nanomsg/archive/refs/tags/1.2.tar.gz"
$CranRepo   = "https://packagemanager.posit.co/cran/latest"
$Modules    = @('jmv','plots','jperm','jCI','jdistrACTION','jDane','jANOVA','jTestyT','jCzest','jEksplor','jRegr')   # opcjonalne (.jmo): jRISK 4e, jSpace 4f; wewnetrzne (-InternalModules): jRol 4g, jPomiar 4h, jWody 4i

$ProgressPreference = 'SilentlyContinue'
function Step($m){ Write-Host "`n==> $m" -ForegroundColor Cyan }
function Info($m){ Write-Host "    $m" -ForegroundColor DarkGray }
# Instalacja zaleznosci npm w biezacym katalogu, gdy brak node_modules ALBO package.json
# lub package-lock.json jest nowszy niz ostatnia instalacja (npm zapisuje
# node_modules\.package-lock.json). Samo Test-Path node_modules nie wylapuje pakietow
# dodanych przez merge upstreamu (marked w 28.11).
# `npm ci`, nie `npm install`: ci instaluje dokladnie lockfile i nigdy go nie zapisuje.
# `npm install` przepisywal package-lock.json (inna wersja npm niz ta, ktora go
# wygenerowala, gubi pola "libc"), wiec po kazdym buildzie drzewo bylo brudne.
function Ensure-NpmDeps {
    $stamp = Join-Path "node_modules" ".package-lock.json"
    $lock  = "package-lock.json"
    if (-not (Test-Path $stamp) -or
        (Get-Item "package.json").LastWriteTime -gt (Get-Item $stamp).LastWriteTime -or
        ((Test-Path $lock) -and (Get-Item $lock).LastWriteTime -gt (Get-Item $stamp).LastWriteTime)) {
        $cmd = if (Test-Path $lock) { 'ci' } else { 'install' }
        Info "npm $cmd ($(Split-Path -Leaf (Get-Location)))"
        npm $cmd | Out-Null
        if ($LASTEXITCODE -ne 0) { throw "npm $cmd nieudany w $(Get-Location)" }
    }
}

# Uruchamia jmc i PRZERYWA build, gdy zwroci blad kodem wyjscia.
# Bez tego `| Out-Null` polykal komunikat jmc, a jedynym straznikiem byl
# `Test-Path` na pliku wyjsciowym — ktory przechodzil na STARYM .jmo z poprzedniego
# buildu. Efekt: build konczyl sie zielono z nieaktualnym artefaktem w dist\.
function Invoke-Jmc {
    param([Parameter(Mandatory)][string[]]$JmcArgs, [Parameter(Mandatory)][string]$What)
    # UWAGA Windows PowerShell 5.1: przy $ErrorActionPreference='Stop' (ustawionym na
    # gorze tego skryptu) `2>&1` zamienia KAZDA linie stderr w blad PRZERYWAJACY — juz
    # przy przypisaniu do $out, zanim dojdziemy do sprawdzenia $LASTEXITCODE. Efekt:
    # wyjatek z pustym komunikatem (jmc zaczyna stderr od pustej linii) zamiast
    # diagnostyki, a udany jmc piszacy ostrzezenie na stderr wywalilby build.
    # Ponizsze przypisanie jest LOKALNE dla funkcji; `throw` nizej przerywa build tak
    # czy tak, bo throw nie podlega ErrorActionPreference. PS 7 dziala tak samo.
    $ErrorActionPreference = 'Continue'
    $out = & node @JmcArgs 2>&1
    if ($LASTEXITCODE -ne 0) {
        # pod 5.1 linie stderr sa obiektami ErrorRecord — bez tego pusta linia
        # wypisalaby sie jako "System.Management.Automation.RemoteException"
        $out | Select-Object -Last 25 | ForEach-Object {
            $line = if ($_ -is [System.Management.Automation.ErrorRecord]) { $_.Exception.Message } else { "$_" }
            Write-Host "    $line" -ForegroundColor Red
        }
        throw "$What — jmc zwrocil kod $LASTEXITCODE (patrz komunikat wyzej)"
    }
}
New-Item -ItemType Directory -Force -Path $Payload,$Dist,$Deps,$Scratch | Out-Null

# Srodowisko mingw (RTools): UWAGA — wyczyscic NoDefaultCurrentDirectoryInExePath,
# bo psuje batniki Boosta/bootstrap (nie znajduja sasiednich .bat w cwd).
function Use-Mingw {
    $env:Path = "$RtoolsMingw\bin;$RtoolsUsr;" + $env:Path
    $env:NoDefaultCurrentDirectoryInExePath = $null
}

# ---------------------------------------------------------------------------
# PREREQ — weryfikacja toolchainu
# ---------------------------------------------------------------------------
Step "Weryfikacja narzedzi"
foreach ($p in @(
    @{n='R 4.6';     t="$RHome\bin\x64\R.exe"},
    @{n='RTools45';  t="$RtoolsMingw\bin\gcc.exe"},
    @{n='protoc';    t="$RtoolsMingw\bin\protoc.exe"},
    @{n='VS2022';    t=$Vcvars},
    @{n='Boost src'; t="$BoostRoot\bootstrap.bat"},
    @{n='Boost MSVC';t="$BoostRoot\lib64-msvc-14.3"},
    # server/setup.py (upstream) linkuje jamovi.core z Boost 1.88 MSVC (filesystem,
    # system, locale) — sciezka zapieczona w setup.py, nie w tym skrypcie
    @{n='Boost 1.88 MSVC (server/setup.py)'; t="C:\local\boost_1_88_0\lib64-msvc-14.3\libboost_locale-vc143-mt-x64-1_88.lib"}
)) { if (-not (Test-Path $p.t)) { throw "BRAK $($p.n): $($p.t)" } ; Info "OK $($p.n)" }
if (-not (Get-Command node -EA SilentlyContinue)) { throw "BRAK node" }
if (-not (Get-Command cmake -EA SilentlyContinue)) { throw "BRAK cmake" }
Info "LOS-stat $JupwrVer (jamovi $JamoviVer)"

# ---------------------------------------------------------------------------
# FAZA 1 — Boost mingw (filesystem/system/nowide) z tych samych zrodel co MSVC
# ---------------------------------------------------------------------------
Step "Boost mingw (layout=system)"
if (-not (Test-Path "$BoostRoot\stage-mingw\lib\libboost_filesystem.a")) {
    Use-Mingw
    if (-not (Test-Path "$BoostRoot\b2.exe")) {
        & "$env:WINDIR\System32\cmd.exe" /c "set NoDefaultCurrentDirectoryInExePath=&& cd /d `"$BoostRoot`" && bootstrap.bat gcc" | Out-Null
    }
    & "$env:WINDIR\System32\cmd.exe" /c "set NoDefaultCurrentDirectoryInExePath=&& cd /d `"$BoostRoot`" && b2.exe toolset=gcc address-model=64 --layout=system variant=release link=static runtime-link=shared threading=multi --with-filesystem --with-system --with-nowide --stagedir=stage-mingw -j4" | Out-Null
}
if (-not (Test-Path "$BoostRoot\stage-mingw\lib\libboost_filesystem.a")) { throw "Boost mingw nieudany" }
Info "OK boost mingw"

# ---------------------------------------------------------------------------
# FAZA 2 — nanomsg (mingw, cmake). GCC14 wymaga -fpermissive (incompatible-pointer-types).
# ---------------------------------------------------------------------------
Step "nanomsg (mingw)"
if (-not (Test-Path "$Deps\nanomsg\lib\libnanomsg.dll.a")) {
    $nm = "$Scratch\nanomsg-1.2"
    if (-not (Test-Path "$nm\CMakeLists.txt")) {
        Invoke-WebRequest $NanomsgUrl -OutFile "$Scratch\nanomsg.tar.gz" -MaximumRedirection 10
        Push-Location $Scratch
        & tar -xzf "nanomsg.tar.gz" -C .
        Pop-Location
    }
    Use-Mingw
    New-Item -ItemType Directory -Force -Path "$nm\build" | Out-Null
    $mk = (Get-Command mingw32-make).Source
    & "$env:WINDIR\System32\cmd.exe" /c "set NoDefaultCurrentDirectoryInExePath=&& cd /d `"$nm\build`" && cmake .. -G `"MinGW Makefiles`" -DCMAKE_BUILD_TYPE=Release -DNN_TESTS=OFF -DNN_TOOLS=OFF -DNN_ENABLE_DOC=OFF `"-DCMAKE_C_FLAGS=-fpermissive -w`" `"-DCMAKE_MAKE_PROGRAM=$($mk -replace '\\','/')`" `"-DCMAKE_INSTALL_PREFIX=$($Deps -replace '\\','/')/nanomsg`" && `"$mk`" -j4 install" | Out-Null
}
if (-not (Test-Path "$Deps\nanomsg\lib\libnanomsg.dll.a")) { throw "nanomsg nieudany" }
Info "OK nanomsg"

# ---------------------------------------------------------------------------
# FAZA 3 — klient (vite)
# ---------------------------------------------------------------------------
Step "Klient (vite)"
Push-Location (Join-Path $RepoRoot "client")
Ensure-NpmDeps
npm run build:coms | Out-Null
node .\node_modules\vite\bin\vite.js build --outDir "$Payload\client" --emptyOutDir | Out-Null
Pop-Location
if (-not (Test-Path "$Payload\client\index.html")) { throw "klient nieudany" }
Info "OK klient"

# ---------------------------------------------------------------------------
# FAZA 4 — moduly R.  KOLEJNOSC: RProtoBuf -> jmvcore (jmvcore pieczetuje
#   RProtoBuf_serialize przy instalacji; bez RProtoBuf binding = NULL).
#   UWAGA Windows vs macOS: na macOS RProtoBuf musial byc ZE ZRODLA (wspolny
#   dynamiczny protobuf, inaczej SIGSEGV). Na Windows binarka (posit) DZIALA —
#   dwie statyczne kopie protobuf wspolistnieja (tak jak w instalce jamovi 2.7.35).
# ---------------------------------------------------------------------------
Step "Moduly R (base/R + jmc)"
$BaseR = "$Payload\modules\base\R"
New-Item -ItemType Directory -Force -Path $BaseR | Out-Null
$R = "$RHome\bin\x64\R.exe"
$env:R_LIBS = $BaseR

# 4a. RInside, Rcpp, RProtoBuf (binarne) — do base/R
if (-not (Test-Path "$BaseR\RInside"))   { & $R --vanilla --slave -e "options(repos=c(CRAN='$CranRepo')); install.packages('RInside', lib='$($BaseR -replace '\\','/')', INSTALL_opts='--no-multiarch')" | Out-Null }
if (-not (Test-Path "$BaseR\Rcpp"))      { & $R --vanilla --slave -e "options(repos=c(CRAN='$CranRepo')); install.packages('Rcpp', lib='$($BaseR -replace '\\','/')', INSTALL_opts='--no-multiarch')" | Out-Null }
if (-not (Test-Path "$BaseR\RProtoBuf")) { & $R --vanilla --slave -e "options(repos=c(CRAN='$CranRepo')); install.packages('RProtoBuf', lib='$($BaseR -replace '\\','/')', INSTALL_opts='--no-multiarch')" | Out-Null }

# 4b. zaleznosci modulow (do user-lib) — jmc oczekuje ich na sciezce
$deps13 = "multcomp emmeans vcd vcdExtra GGally lpSolve BayesFactor psych GPArotation afex mvnormtest lavaan ROCR Hmisc".Split(' ')
$missing = $deps13 | Where-Object { -not (Test-Path "$UserLib\$_") }
if ($missing) { & $R --vanilla --slave -e "options(repos=c(CRAN='$CranRepo')); install.packages(c('$($missing -join "','")'), lib='$($UserLib -replace '\\','/')', dependencies=c('Depends','Imports','LinkingTo'))" | Out-Null }

# 4c. jmvcore PO RProtoBuf (zapieczetuje RProtoBuf_serialize)
& $R CMD INSTALL (Join-Path $RepoRoot "jmvcore") "--library=$BaseR" | Out-Null
$sealed = & "$RHome\bin\x64\Rscript.exe" -e "suppressMessages(library(jmvcore, lib.loc='$($BaseR -replace '\\','/')')); cat(is.function(get('RProtoBuf_serialize', asNamespace('jmvcore'))))"
if ($sealed.Trim() -ne 'TRUE') { throw "jmvcore: RProtoBuf_serialize niezapieczetowany (NULL) — sprawdz RProtoBuf" }
Info "OK jmvcore (RProtoBuf_serialize zapieczetowany)"

# 4d. kompilacja modulow przez jmc (--rhome dziala dzieki patchowi index.js)
Push-Location (Join-Path $RepoRoot "jamovi-compiler")
Ensure-NpmDeps
Pop-Location
$jmc = Join-Path $RepoRoot "jamovi-compiler\index.js"

# jmc przepisuje ZRODLOWY <modul>/jamovi/0000.yaml (index.js:576-593): --patch-version
# podmienia `version` na wersje aplikacji, a sama serializacja YAML zmienia cudzyslowy
# i zawijanie tekstu. To artefakt builda, nie zmiana w kodzie — po krokach 4d-4f
# przywracamy pliki bajt w bajt, zeby `git status` pokazywal tylko swiadome zmiany.
# Bajty (a nie Get-Content/Set-Content), bo skrypt bywa uruchamiany pod Windows
# PowerShell 5.1, gdzie `-Encoding UTF8` dopisuje BOM i psuje pliki.
# Tak samo <modul>\R\00jmv.R (index.js:552-561, kazdy modul z jamovi/00refs.yaml): jmc
# odtwarza w nim cytowania z pakietow R zainstalowanych NA TEJ MASZYNIE, wiec tresc
# zalezy od hosta (odpowiednik src_guard w packaging/scripts/macos/lib.sh).
# Pliki, ktorych przed buildem nie bylo, jmc tworzy od zera — te usuwamy w finally,
# zeby nie zostaly niesledzone w `git status`.
$YamlBackup = @{}
$YamlCreated = @()
foreach ($m in ($Modules + @('jRISK','jSpace','jRol','jPomiar','jWody'))) {   # + kazdy modul opcjonalny z krokow 4e-4i
    foreach ($rel in "jamovi\0000.yaml", "R\00jmv.R") {
        $y = Join-Path $RepoRoot "$m\$rel"
        if (Test-Path $y) { $YamlBackup[$y] = [System.IO.File]::ReadAllBytes($y) }
        else { $YamlCreated += $y }
    }
}

# Przerwany `R CMD INSTALL` zostawia katalog 00LOCK-* w <modul>/build/R<ver>-<platforma>/
# i kazdy kolejny build tego modulu konczy sie "failed to lock directory". To czysty
# artefakt (build/ jest w .gitignore), wiec kasujemy go, zamiast wymagac recznego
# sprzatania po nieudanym przebiegu.
$locks = Get-ChildItem -Path $RepoRoot -Directory -Filter '00LOCK*' -Recurse -Depth 3 -EA SilentlyContinue |
         Where-Object { $_.FullName -like '*\build\*' }
foreach ($l in $locks) { Remove-Item $l.FullName -Recurse -Force -EA SilentlyContinue; Info "usunieto zaschnieta blokade: $($l.FullName)" }

try {

foreach ($m in $Modules) {
    if (-not (Test-Path (Join-Path $RepoRoot $m))) { Info "pomijam $m (brak)"; continue }
    Invoke-Jmc @($jmc, '--install', (Join-Path $RepoRoot $m), '--to', "$Payload\modules",
                 '--rhome', $RHome, '--rlibs', "$BaseR;$UserLib",
                 '--assume-app-version', $JamoviVer, '--patch-version', '--skip-deps') "jmc --install $m"
    Info "jmc $m OK"
}

# 4e. jRISK jako modul OPCJONALNY — nie preinstalowany; budujemy .jmo do sideloadu
#     (Moduly -> Sideload w LOS-stat). .jmo zawiera pakiet R skompilowany pod Windows.
# wersja modulu: jmc czyta ja wylacznie z jamovi/0000.yaml (index.js:299-306)
$JriskVer = ((Select-String -Path (Join-Path $RepoRoot "jRISK\jamovi\0000.yaml") -Pattern "^version:\s*([0-9.]+)").Matches.Groups[1].Value)
$Jmo = "$Dist\jRISK_$JriskVer-win64.jmo"
if (Test-Path $Jmo) { Remove-Item $Jmo -Force }   # stary artefakt nie moze udawac udanego buildu
Invoke-Jmc @($jmc, '--build', (Join-Path $RepoRoot "jRISK"), '--jmo', $Jmo,
             '--rhome', $RHome, '--rlibs', "$BaseR;$UserLib",
             '--assume-app-version', $JamoviVer, '--skip-deps') "jRISK .jmo"
if (-not (Test-Path $Jmo)) { throw "jRISK: plik .jmo nie powstal" }
Info "jRISK .jmo OK ($Jmo)"

# 4f. jSpace jako modul OPCJONALNY — .jmo do sideloadu (kurs statystyki danych
#     satelitarnych). BEZ --skip-deps: jmc doinstalowuje sf/terra/asteRisk (z
#     zaleznosciami) do jSpace\build\R<ver>-win64 z przypietego snapshotu CRAN
#     i pakuje je do .jmo — modul jest samowystarczalny po sideloadzie.
#     Binaria CRAN sf/terra maja wbudowane GDAL/GEOS/PROJ. buildDir jest
#     cache'owany miedzy buildami (instalacja tylko za pierwszym razem).
# wersja modulu: jmc czyta ja wylacznie z jamovi/0000.yaml (index.js:299-306)
$JspaceVer = ((Select-String -Path (Join-Path $RepoRoot "jSpace\jamovi\0000.yaml") -Pattern "^version:\s*([0-9.]+)").Matches.Groups[1].Value)
$JmoS = "$Dist\jSpace_$JspaceVer-win64.jmo"
if (Test-Path $JmoS) { Remove-Item $JmoS -Force }   # stary artefakt nie moze udawac udanego buildu
Invoke-Jmc @($jmc, '--build', (Join-Path $RepoRoot "jSpace"), '--jmo', $JmoS,
             '--rhome', $RHome, '--rlibs', "$BaseR;$UserLib",
             '--assume-app-version', $JamoviVer) "jSpace .jmo"
if (-not (Test-Path $JmoS)) { throw "jSpace: plik .jmo nie powstal" }
Info "jSpace .jmo OK ($JmoS)"

if ($InternalModules) {

# 4g. jRol jako modul WEWNETRZNY (poza wydaniem) — doswiadczalnictwo rolnicze (jeden kurs); .jmo do
#     sideloadu, --skip-deps (mvtnorm i car sa w base\R).
# wersja modulu: jmc czyta ja wylacznie z jamovi/0000.yaml (index.js:299-306)
$JrolVer = ((Select-String -Path (Join-Path $RepoRoot "jRol\jamovi\0000.yaml") -Pattern "^version:\s*([0-9.]+)").Matches.Groups[1].Value)
$JmoR = "$Dist\jRol_$JrolVer-win64.jmo"
if (Test-Path $JmoR) { Remove-Item $JmoR -Force }   # stary artefakt nie moze udawac udanego buildu
Invoke-Jmc @($jmc, '--build', (Join-Path $RepoRoot "jRol"), '--jmo', $JmoR,
             '--rhome', $RHome, '--rlibs', "$BaseR;$UserLib",
             '--assume-app-version', $JamoviVer, '--skip-deps') "jRol .jmo"
if (-not (Test-Path $JmoR)) { throw "jRol: plik .jmo nie powstal" }
Info "jRol .jmo OK ($JmoR)"

# 4h. jPomiar jako modul WEWNETRZNY (poza wydaniem) — pomiary i niepewnosc; zaleznosci w base\R.
$JpomiarVer = ((Select-String -Path (Join-Path $RepoRoot "jPomiar\jamovi\0000.yaml") -Pattern "^version:\s*([0-9.]+)").Matches.Groups[1].Value)
$JpomiarDesc = ((Select-String -Path (Join-Path $RepoRoot "jPomiar\DESCRIPTION") -Pattern "^Version:\s*([0-9.]+)").Matches.Groups[1].Value)
if ($JpomiarVer -ne $JpomiarDesc) { throw "jPomiar: wersje 0000.yaml i DESCRIPTION roznia sie" }
$JmoP = "$Dist\jPomiar_$JpomiarVer-win64.jmo"
if (Test-Path $JmoP) { Remove-Item $JmoP -Force }
Invoke-Jmc @($jmc, '--build', (Join-Path $RepoRoot "jPomiar"), '--jmo', $JmoP,
             '--rhome', $RHome, '--rlibs', "$BaseR;$UserLib",
             '--assume-app-version', $JamoviVer, '--skip-deps') "jPomiar .jmo"
if (-not (Test-Path $JmoP)) { throw "jPomiar: plik .jmo nie powstal" }
Info "jPomiar .jmo OK ($JmoP)"

# 4i. jWody jako modul WEWNETRZNY (poza wydaniem) — hydrologia; zaleznosci w base\R.
$JwodyVer = ((Select-String -Path (Join-Path $RepoRoot "jWody\jamovi\0000.yaml") -Pattern "^version:\s*([0-9.]+)").Matches.Groups[1].Value)
$JwodyDesc = ((Select-String -Path (Join-Path $RepoRoot "jWody\DESCRIPTION") -Pattern "^Version:\s*([0-9.]+)").Matches.Groups[1].Value)
if ($JwodyVer -ne $JwodyDesc) { throw "jWody: wersje 0000.yaml i DESCRIPTION roznia sie" }
$JmoW = "$Dist\jWody_$JwodyVer-win64.jmo"
Remove-Item $JmoW -Force -EA SilentlyContinue
Invoke-Jmc @($jmc, '--build', (Join-Path $RepoRoot "jWody"), '--jmo', $JmoW,
             '--rhome', $RHome, '--rlibs', "$BaseR;$UserLib",
             '--assume-app-version', $JamoviVer, '--skip-deps') "jWody .jmo"
if (-not (Test-Path $JmoW)) { throw "jWody: plik .jmo nie powstal" }
Info "jWody .jmo OK ($JmoW)"

} else { Info "pomijam moduly wewnetrzne jRol, jPomiar, jWody (build.ps1 -InternalModules)" }


}
finally {
    # takze po bledzie — inaczej nieudany build zostawia przepisane zrodla
    foreach ($kv in $YamlBackup.GetEnumerator()) {
        [System.IO.File]::WriteAllBytes($kv.Key, $kv.Value)
    }
    Info "przywrocono zrodlowe 0000.yaml i 00jmv.R ($($YamlBackup.Count) plikow)"
    $removed = 0
    foreach ($y in $YamlCreated) {
        if (Test-Path $y) { Remove-Item -LiteralPath $y -Force; $removed++ }
    }
    if ($removed -gt 0) { Info "usunieto pliki utworzone przez jmc ($removed)" }
}

# ---------------------------------------------------------------------------
# FAZA 5 — i18n
# ---------------------------------------------------------------------------
Step "i18n"
Push-Location (Join-Path $RepoRoot "i18n")
Ensure-NpmDeps
New-Item -ItemType Directory -Force -Path "$Payload\i18n\json" | Out-Null
node (Join-Path $RepoRoot "i18n\index.js") --build src --dest "$Payload\i18n\json" | Out-Null
Pop-Location

# ---------------------------------------------------------------------------
# FAZA 6 — silnik C++ (mingw). Patche w engine/Makefile.in; sciezki przez env.
#   protobuf 29.3 (RTools) wymaga C++17 + abseil (grupa --start-group) + bcrypt/dbghelp.
# ---------------------------------------------------------------------------
Step "Silnik (jamovi-engine.exe)"
# generacja Makefile (odpowiednik configure.bat: zeruje placeholdery)
$mfin = Get-Content (Join-Path $RepoRoot "engine\Makefile.in") -Raw
foreach ($ph in '%PREFIX%','%LIBDIR%','%CFLAGS%','%MFLAGS%','%CXXFLAGS%','%R_PATH%','%BASE_MODULE_PATH%','%R_HOME%') { $mfin = $mfin.Replace($ph,'') }
[System.IO.File]::WriteAllText((Join-Path $RepoRoot "engine\Makefile"), ($mfin -replace "`r`n","`n"))
# lista abseil + utf8 (grupa) z RTools
$absl = (Get-ChildItem "$RtoolsMingw\lib\libabsl_*.a" | ForEach-Object { '-l' + ($_.BaseName -replace '^lib','') }) -join ' '
Use-Mingw
$env:R_HOME          = ($RHomeShort -replace '\\','/')   # backslashe gubi sh przy ekspansji w Makefile
$env:BASE_MODULE_PATH= ($BaseR -replace '\\','/')
$env:BOOST_LIBDIR    = "$($BoostRoot -replace '\\','/')/stage-mingw/lib"
$env:NANOMSG_DIR     = "$($Deps -replace '\\','/')/nanomsg"
$env:PROTOBUF_DIR    = ($RtoolsMingw -replace '\\','/')
$env:INCLUDES        = "-I$($BoostRoot -replace '\\','/') -I$($Deps -replace '\\','/')/nanomsg/include -I$($RtoolsMingw -replace '\\','/')/include"
$env:EXTRA_LIBS      = "-Wl,--start-group $absl -lutf8_range -lutf8_validity -Wl,--end-group -lbcrypt -ldbghelp -lws2_32 -lmswsock -ladvapi32"
Push-Location (Join-Path $RepoRoot "engine")
# make z RTools (usr\bin) + jawne CXX=g++: mingw32-make spoza RTools (np. Strawberry)
# ma zapieczony domyslny CXX ze sciezka buildu, ktora nie istnieje na tej maszynie
# Always rebuild release objects, including ones from older Makefiles.
# A stale executable must never mask a failed compile or link.
try {
    & "$RtoolsUsr\make.exe" -B -j4 CXX=g++ all
    if ($LASTEXITCODE -ne 0) { throw "Blad kompilacji silnika (make: $LASTEXITCODE)" }
} finally {
    Pop-Location
}
if (-not (Test-Path (Join-Path $RepoRoot "engine\jamovi-engine.exe"))) { throw "silnik nieudany" }
Info "OK silnik"

# ---------------------------------------------------------------------------
# FAZA 7 — Python bundla (PBS 3.12) + jamovi.core (MSVC) + server + deps
# ---------------------------------------------------------------------------
Step "Python + core + server"
if (-not (Test-Path "$Payload\python\python.exe")) {
    if (-not (Test-Path "$Scratch\pbs.tar.gz")) { Invoke-WebRequest $PbsUrl -OutFile "$Scratch\pbs.tar.gz" -MaximumRedirection 10 }
    Push-Location $Scratch
    & tar -xzf "pbs.tar.gz" -C .    # -> $Scratch\python
    Pop-Location
    Copy-Item "$Scratch\python" "$Payload\python" -Recurse -Force
}
$Py = "$Payload\python\python.exe"
& $Py -m pip install --upgrade pip wheel setuptools Cython | Out-Null
# requirements BEZ nanomsg (binding ze zrodla vendorujemy nizej; pelny -r urywa sie na nanomsg)
$reqFiltered = "$Scratch\req-no-nanomsg.txt"
Get-Content (Join-Path $RepoRoot "server\requirements.txt") | Where-Object { $_ -notmatch '^\s*nanomsg\b' } | Set-Content $reqFiltered
& $Py -m pip install -r $reqFiltered | Out-Null
& $Py -m pip install --upgrade protobuf | Out-Null
# core (MSVC) + server (protoc) -> Payload\server
$srv = "$Payload\server"; New-Item -ItemType Directory -Force -Path $srv | Out-Null
$cmd = "set NoDefaultCurrentDirectoryInExePath=&& call `"$Vcvars`" && cd /d `"$RepoRoot\server`" && `"$Py`" setup.py install --install-lib=`"$srv`" --single-version-externally-managed --record NUL"
& "$env:WINDIR\System32\cmd.exe" /c $cmd | Out-Null
if (-not (Get-ChildItem "$srv\jamovi\core*.pyd" -EA SilentlyContinue)) { throw "core nieudany" }
Info "OK core+server"

# Runtime MSVC obok python.exe: jamovi.core jest linkowany dynamicznie (/MD) i wymaga
# msvcp140.dll, ktorego PBS nie dostarcza. Bez tego na swiezym Windows (bez VC++
# Redistributable) serwer pada: "ImportError: DLL load failed while importing core".
# Kopiujemy caly zestaw z toolsetu, ktorym zbudowano core (nadpisuje starsze
# vcruntime140*.dll z PBS - runtime jest zgodny wstecz).
$VcRedistRoot = Join-Path (Split-Path (Split-Path (Split-Path $Vcvars))) "Redist\MSVC"
$VcCrt = Get-ChildItem $VcRedistRoot -Directory -EA SilentlyContinue |
    Where-Object { $_.Name -match '^\d+(\.\d+)+$' -and (Test-Path "$($_.FullName)\x64\Microsoft.VC143.CRT\msvcp140.dll") } |
    Sort-Object { [version]$_.Name } -Descending | Select-Object -First 1
if (-not $VcCrt) { throw "BRAK runtime MSVC (Microsoft.VC143.CRT) w $VcRedistRoot - doinstaluj skladnik 'C++ redistributable' w VS Build Tools" }
Copy-Item "$($VcCrt.FullName)\x64\Microsoft.VC143.CRT\*.dll" "$Payload\python\" -Force
if (-not (Test-Path "$Payload\python\msvcp140.dll")) { throw "runtime MSVC: msvcp140.dll nie trafil do bundla" }
Info "OK runtime MSVC $($VcCrt.Name)"

# nanomsg python binding (ctypes) ZE ZRODLA PyPI -> server, z patchami:
#   * bind/connect: str->bytes (inaczej kazda analiza WISI: nn_bind TypeError)
#   * _nanomsg_ctypes: nanoconfig opcjonalny (except OSError -> except (OSError, AttributeError))
Step "nanomsg (binding python, vendored + patch)"
if (-not (Test-Path "$srv\nanomsg")) {
    $meta = Invoke-RestMethod "https://pypi.org/pypi/nanomsg/1.0/json"
    $url = ($meta.urls | Where-Object packagetype -eq 'sdist').url
    Invoke-WebRequest $url -OutFile "$Scratch\nanomsg-py.tar.gz" -MaximumRedirection 10
    Push-Location $Scratch
    & tar -xzf "nanomsg-py.tar.gz" -C .
    Pop-Location
    $root = (Get-ChildItem $Scratch -Directory | Where-Object Name -like 'nanomsg-1.0*' | Select-Object -First 1).FullName
    foreach ($p in 'nanomsg','nanomsg_wrappers','_nanomsg_ctypes') { Copy-Item "$root\$p" "$srv\$p" -Recurse -Force }
}
# patch bind/connect str->bytes
# UWAGA: sdist ma konce linii LF, a here-stringi w tym pliku CRLF — normalizujemy
# wzorce do LF, inaczej .Replace() nic nie podmienia i patch pada
$nmInit = "$srv\nanomsg\__init__.py"; $c = Get-Content $nmInit -Raw
if ($c -notmatch [regex]::Escape("address = address.encode('utf-8')")) {
    $c = $c -replace '(?m)^(    def (?:bind|connect)\(self, address\):\n.*\n.*\n            raise ValueError\("Nanoconfig address must be sole endpoint"\)\n)(        endpoint_id = _nn_check_positive_rtn\()', "`$1        if isinstance(address, str):`n            address = address.encode('utf-8')`n`$2"
}
[System.IO.File]::WriteAllText($nmInit, $c)
if ((Select-String -Path $nmInit -Pattern "address = address.encode\('utf-8'\)").Count -lt 2) {
    throw "nanomsg python binding patch failed: bind/connect still accept str addresses"
}
# patch nanoconfig opcjonalny
$ctInit = "$srv\_nanomsg_ctypes\__init__.py"
(Get-Content $ctInit -Raw).Replace('except OSError:','except (OSError, AttributeError):') | Set-Content $ctInit -NoNewline
# DLL: ctypes szuka 'nanomsg.dll' (Py3.8+ ignoruje PATH) -> obok python.exe ORAZ w bin
Copy-Item "$Deps\nanomsg\bin\libnanomsg.dll" "$Payload\python\nanomsg.dll" -Force

# readstat/librdata sa natywne (wymagaja iconv) — pomijane; formatio musi je tolerowac
$fmt = "$srv\jamovi\server\formatio\__init__.py"
if (Test-Path $fmt) {
    $f = Get-Content $fmt -Raw
    if ($f -notmatch 'except ImportError') {
        $f = $f -replace "(for plugin in plugins:\r?\n)(\s+)module = importlib\.import_module\(plugin, 'jamovi\.server\.formatio'\)", "`$1`$2try:`r`n`$2    module = importlib.import_module(plugin, 'jamovi.server.formatio')`r`n`$2except ImportError:`r`n`$2    continue"
        [System.IO.File]::WriteAllText($fmt, $f)
    }
}

# ---------------------------------------------------------------------------
# FAZA 8 — montaz bundla (uklad jak instalka jamovi 2.7.35)
# ---------------------------------------------------------------------------
Step "Montaz bundla"
$AppDir = "$Dist\$AppName"; $Bin = "$AppDir\bin"
if (Test-Path $AppDir) { Remove-Item $AppDir -Recurse -Force }
New-Item -ItemType Directory -Force -Path $Bin,"$AppDir\Frameworks","$AppDir\Resources\i18n" | Out-Null
# Electron
# wersja w nazwie pliku: po bumpie nie uzyje zcache'owanego starego Electrona
$ElectronZip = "$Scratch\electron-$ElectronVer.zip"
if (-not (Test-Path $ElectronZip)) { Invoke-WebRequest "https://github.com/electron/electron/releases/download/v$ElectronVer/electron-v$ElectronVer-win32-x64.zip" -OutFile $ElectronZip -MaximumRedirection 10 }
Expand-Archive $ElectronZip -DestinationPath $Bin -Force
Rename-Item "$Bin\electron.exe" "$AppName.exe" -Force
Remove-Item "$Bin\resources\default_app.asar" -Force -EA SilentlyContinue
& "$env:WINDIR\System32\cmd.exe" /c "set NoDefaultCurrentDirectoryInExePath=&& npx --yes @electron/asar pack `"$RepoRoot\electron\app`" `"$Bin\resources\app.asar`"" | Out-Null
# silnik + DLL do bin
Copy-Item (Join-Path $RepoRoot "engine\jamovi-engine.exe") "$Bin\jamovi-engine.exe" -Force
Copy-Item "$Deps\nanomsg\bin\libnanomsg.dll" "$Bin\libnanomsg.dll" -Force
# R: payload\R = kopia R 4.6 + scalona user-lib
if (-not (Test-Path "$Payload\R\bin\x64\R.dll")) {
    & robocopy "$RHome" "$Payload\R" /E /NFL /NDL /NJH /NJS /MT:8 | Out-Null
    & robocopy "$UserLib" "$Payload\R\library" /E /XO /NFL /NDL /NJH /NJS /MT:8 | Out-Null
}
foreach ($d in 'R.dll','Rblas.dll','Rgraphapp.dll','Riconv.dll','Rlapack.dll') { Copy-Item "$Payload\R\bin\x64\$d" "$Bin\$d" -Force -EA SilentlyContinue }
# Frameworks / Resources (move = blyskawiczne na tym samym wolumenie)
Move-Item "$Payload\R"       "$AppDir\Frameworks\R"      -Force
Move-Item "$Payload\python"  "$AppDir\Frameworks\python" -Force
Move-Item "$Payload\modules" "$AppDir\Resources\modules" -Force
Move-Item "$Payload\client"  "$AppDir\Resources\client"  -Force
Move-Item "$Payload\server"  "$AppDir\Resources\server"  -Force
Copy-Item "$Payload\i18n\json\*" "$AppDir\Resources\i18n\" -Recurse -Force
Copy-Item (Join-Path $RepoRoot "version") "$AppDir\Resources\version" -Force
# fonty motywow jUPWR - rejestrowane w runtime przez systemfonts::add_fonts(),
# nie instalowane w systemie; jmvcore szuka ich w <Resources>\fonts
Copy-Item (Join-Path $RepoRoot "platform\fonts") "$AppDir\Resources\fonts" -Recurse -Force
# nanomsg.dll obok python.exe (Py3.8+ ctypes)
Copy-Item "$Deps\nanomsg\bin\libnanomsg.dll" "$AppDir\Frameworks\python\nanomsg.dll" -Force
# env.conf (sciezki wzgledem bin; JAMOVI_R_VERSION = rVersion modulu; bez NETWORK_SANDBOX dla portable)
$rVer = (Select-String -Path "$AppDir\Resources\modules\jmv\jamovi-full.yaml" -Pattern "^rVersion:\s*(.+)$").Matches.Groups[1].Value.Trim()
@"
[ENV]

R_HOME=..\\Frameworks\\R
R_LIBS=..\\Resources\\modules\\base\\R
PATH=.;..\\bin;..\\Frameworks\\R\\bin\\x64
JAMOVI_HOME=..
JAMOVI_MODULES_PATH=../Resources/modules
JAMOVI_CLIENT_PATH=../Resources/client
JAMOVI_I18N_PATH=../Resources/i18n
JAMOVI_SERVER_CMD=../Frameworks/python/python -u -Xutf8 -m jamovi.server 0 --stdin-slave
JAMOVI_R_VERSION=$rVer
JAMOVI_VERSION_PATH=../Resources/version
PYTHONPATH=../Resources/server
"@ | ForEach-Object { [System.IO.File]::WriteAllText("$Bin\env.conf", $_) }
Info "OK montaz: $AppDir"

# ---------------------------------------------------------------------------
# FAZA 9 — pakowanie portable .zip
# ---------------------------------------------------------------------------
Step "Pakowanie portable .zip"
$zip = "$Dist\$AppName-$JupwrVer-portable-win64.zip"
if (Test-Path $zip) { Remove-Item $zip -Force }
Compress-Archive -Path $AppDir -DestinationPath $zip
Write-Host "`nGOTOWE: $zip" -ForegroundColor Green
Write-Host "Uruchom: `"$Bin\$AppName.exe`"" -ForegroundColor Green
# NSIS (opcjonalnie, gdy zainstalowany makensis): makensis packaging\scripts\windows\LOS-stat.nsi
