# Rejestr modułów LOS-stat (dawniej jUPWR)

Jedno miejsce z odpowiedzią na pytania: *jakie moduły istnieją, które są wbudowane
w instalator, które doinstalowuje się osobno, w jakiej są wersji i pod którą wersję dystrybucji
zostały ostatnio zbudowane*. Lista wydań: [`../CHANGELOG.md`](../CHANGELOG.md).
Automatyczna kontrola spójności: `packaging/scripts/release-check.sh`.

**LOS-stat 1.6.0 / jamovi 28.17**

2026-12-22 dołączono do 1.6.0 zmiany Notatnika. Paczki dla macOS i Windows
są do ponownego zbudowania z `main`. Opisane niżej zestawy z 2026-12-21 ich nie
zawierają i nie są przeznaczone do dystrybucji. Wersje modułów się nie zmieniły.

2026-12-21 z commita `eee2ca97` zbudowano obraz Dockera, aplikację macOS arm64,
DMG oraz pakiety jRISK 0.4.15 i jSpace 0.3.6 dla macOS. Sprawdzono integralność
DMG i obu plików `.jmo` oraz sumy SHA-256. Na Windows x64 z commita
`30283d55` zbudowano 2026-12-21 instalator NSIS, wersję portable i oba moduły
w wersjach zgodnych z macOS. Sprawdzono integralność ZIP i obu plików
`.jmo` oraz zgodność sześciu plików instalatora z ZIP. Instalatora nie uruchamiano.

Komplet Windows z 21 grudnia (`30283d55`) zastąpi nowy build. Build testowy
z 22 grudnia (`e6217380`) nie obejmował nowego
instalatora ani RELEASE-INFO. Nie łącz plików z tych dwóch przebiegów.

Build macOS poprzedza włączenie zmian w skryptach budowania z `988c28f0`.
Wcześniejszy zestaw z 2026-12-20 (`368218f7`) powstał przed poprawką
zamykania serwera i zmianami Autorecenzji. Nie używać go do dystrybucji.

Wydanie **1.5.1**: obraz Dockera zbudowany 2026-12-02
(commit 73be8a9d); macOS — aplikacja i `.jmo` jRISK 0.4.10 i jSpace 0.3.6 — zbudowane
2026-12-02; Windows — instalator x64, wersja przenośna i `.jmo` jRISK 0.4.10 i jSpace
0.3.6 — zbudowane 2026-12-02. Wszystkie buildy sprawdzone ręcznie 2026-12-02.
Wydanie **1.5.0** (pierwsze pod nową nazwą, do 1.4.3 jUPWR): obraz Dockera oraz Windows — aplikacja i `.jmo` jRISK 0.4.8
i jSpace 0.3.5 — zbudowane 2026-11-30; instalator sprawdzony aktualizacją z jUPWR 1.4.3
(`.jmo` nie instalowane). macOS — aplikacja i `.jmo` jRISK 0.4.8
i jSpace 0.3.5 — zbudowane 2026-11-30. Wydanie 1.4.3 (2026-11-26):
obraz Dockera i Windows zbudowane, macOS do zbudowania. Buildy natywne na R 4.6.0 (nie 4.6.2:
biblioteka modułów jamovi istnieje tylko dla R 4.6.0). Poprzednie wydanie
1.4.2 (2026-11-10) zbudowane na Windows 2026-11-10 i na macOS 2026-11-11.
Wersji modułów nie podnosimy z powodu samej przebudowy.

## Moduły

| Moduł (katalog) | Nazwa w jamovi | Rola | Dystrybucja | Wersja |
|---|---|---|---|---|
| `jmvcore/` | jmvcore | wspólny runtime analiz, motywy i palety | wbudowany runtime | 28.3.9 |
| `jmv/` (submoduł) | jmv | rdzeń analiz jamovi z modyfikacjami forka | wbudowany | 2.8.7 |
| `plots/` (submoduł) | scatr | wykresy (jmvplots; kategorie dydaktyczne, 30 wykresów, w tym 17 wektorowych i 2 ukryte) | wbudowany | 2.9.18 |
| `jdistrACTION/` | distrACTION | rozkłady prawdopodobieństwa (fork, PL, 11 rozkładów) | wbudowany | 1.5.4 |
| `jCI/` | jCI | przedziały ufności: klasyczne (t, Student/Welch, Wilson, Clopper-Pearson, Newcombe, Fisher z) i bootstrapowe (percentylowy, BCa) dla średnich, proporcji, korelacji, regresji; d Cohena z przedziałem; „Jak działa bootstrap”; wchłonął dawny jboot | wbudowany | 0.3.11 |
| `jperm/` | jperm | testy permutacyjne | wbudowany | 0.2.11 |
| `jDane/` | jDane | zbiory danych do zajęć (Biblioteka, bez analiz) | wbudowany | 0.8.3 |
| `jCzest/` | jCzest | częstości: tabela kontyngencji, test zgodności, próby zależne (McNemar, Q Cochrana) | wbudowany | 0.3.1 |
| `jEksplor/` | jEksplor | eksploracja: zmienne ilościowe (rdzeń N/braki/średnia/mediana/kwartyle/SD/min/max/V, miary pozycyjne, Gini i Lorenz, Lilliefors i Anderson-Darling), zmienne jakościowe (tabele liczności, także w grupach), szereg rozdzielczy; zastępuje w menu Eksploracja jmv::descriptives i jmv::qualitative (ukryte w kliencie) | wbudowany | 0.1.14 |
| `jRegr/` | jRegr | regresja: korelacja (para = jeden wiersz, więcej = macierz), regresja liniowa, logistyczna dwumianowa; zastępuje w menu Regresja jmv::simpleCorr, corrMatrix, linReg, logRegBin (ukryte w kliencie) | wbudowany | 0.1.12 |
| `jANOVA/` | jANOVA | ANOVA: ANOVA z blokami i kowariantami, ANOVA powtórzonych pomiarów (format długi), litery (Tukey, Games-Howell, Dunnett); zastępuje w menu ANOVĘ jmv (ukrytą w kliencie) | wbudowany | 0.5.11 |
| `jTestyT/` | jTestyT | testy t (jedna próba, dwie grupy, sparowane) z prostym panelem — tylko testowanie: statystyka, p, różnica i d Cohena jako punkty (przedziały ufności i wykres estymacyjny są w jCI); zastępuje w menu testy t jmv (ukryte w kliencie) | wbudowany | 0.4.10 |
| `jRISK/` | jRISK | ryzyko i niezawodność (jeden kurs) | **opcjonalny — `.jmo` (sideload)** | 0.4.15 |
| `jSpace/` | jSpace | statystyka danych kosmicznych: orbity TLE/SGP4, mapy sf, autokorelacja przestrzenna, rastry terra, klasyfikacja (jeden kurs) | **opcjonalny — `.jmo` (sideload)** | 0.4.0 |
| `jRol/` | jRol | doświadczalnictwo rolnicze: układy CRD/RCBD/kwadrat łaciński/split-plot, porównania wielokrotne z literami i NIR, plan doświadczenia, 2 zbiory danych (jeden kurs) | wewnętrzny — poza wydaniem (zamrożony) | 0.1.3 |
| `jPomiar/` | jPomiar | powtarzane pomiary, budżet niepewności, propagacja z korelacją, kowariancja i elipsy 2D; pilotaż międzykierunkowy | wewnętrzny — poza wydaniem (zamrożony) | 0.3.0 |
| `jWody/` | jWody | hydrologia: kontrola szeregu, reżim, przepływy, trendy i niżówki | wewnętrzny — poza wydaniem (zamrożony) | 0.1.1 |

Zasada: **wbudowane** są moduły używane w większości kursów statystyki; moduł obsługujący
jeden kurs jest **opcjonalny** i trafia do studentów jako plik `.jmo` (Moduły → Sideload).
Dzięki temu poprawka w takim module nie wymaga reinstalacji aplikacji.
**Wewnętrzne** (od 2026-10-18: jRol, jPomiar, jWody) to moduły testowe, nigdzie
niepublikowane i zamrożone: nie trafiają do wydań, nie budujemy ich `.jmo` przy wydaniu
(`release-check.sh` je pomija — lista `INTERNAL`) i nie naprawiamy ich przy okazji zmian
w innych modułach. Kod zostaje w repo; `.jmo` można zbudować na żądanie: macOS
`72-jmo-jrol.sh`, `73-jmo-jpomiar.sh`, `74-jmo-jwody.sh`, Windows
`build.ps1 -InternalModules`, Linux `build-jpomiar-docker.sh` / `build-jwody-docker.sh`.
Ich macierze niżej są historyczne.

Gdzie jest zdefiniowana lista wbudowanych (musi być identyczna w trzech miejscach):
`docker/jamovi-Dockerfile` (bloki `COPY`+`jmc --install`), `packaging/scripts/macos/20-modules.sh`
(`MODULES=`), `packaging/scripts/windows/build.ps1` (`$Modules`).

## Moduły opcjonalne — jak się je buduje

Plik `.jmo` zawiera pakiet R **skompilowany pod platformę hosta**, więc każda platforma
wymaga osobnego builda, na maszynie z tą platformą:

| Moduł | Platforma | Skrypt | Wynik |
|---|---|---|---|
| jRISK | macOS arm64 | `packaging/scripts/macos/70-jmo-jrisk.sh` | `packaging/build/dist/jRISK_<wersja>-macos-arm64.jmo` |
| jRISK | Windows x64 | `packaging/scripts/windows/build.ps1` (krok 4e) | `packaging\build\dist\jRISK_<wersja>-win64.jmo` |
| jSpace | macOS arm64 | `packaging/scripts/macos/71-jmo-jspace.sh` | `packaging/build/dist/jSpace_<wersja>-macos-arm64.jmo` |
| jSpace | Windows x64 | `packaging/scripts/windows/build.ps1` (krok 4f) | `packaging\build\dist\jSpace_<wersja>-win64.jmo` |
| jRol | macOS arm64 | `packaging/scripts/macos/72-jmo-jrol.sh` | `packaging/build/dist/jRol_<wersja>-macos-arm64.jmo` |
| jRol | Windows x64 | `packaging/scripts/windows/build.ps1` (krok 4g) | `packaging\build\dist\jRol_<wersja>-win64.jmo` |
| jPomiar | Linux (Docker) | `packaging/scripts/build-jpomiar-docker.sh` | `packaging/build/dist/jPomiar_<wersja>-linux.jmo` |
| jPomiar | macOS arm64 | `packaging/scripts/macos/73-jmo-jpomiar.sh` | `packaging/build/dist/jPomiar_<wersja>-macos-arm64.jmo` |
| jPomiar | Windows x64 | `packaging/scripts/windows/build.ps1` (krok 4h) | `packaging\build\dist\jPomiar_<wersja>-win64.jmo` |
| jWody | Linux (Docker) | `packaging/scripts/build-jwody-docker.sh` | `packaging/build/dist/jWody_<wersja>-linux.jmo` |
| jWody | macOS arm64 | `packaging/scripts/macos/74-jmo-jwody.sh` | `packaging/build/dist/jWody_<wersja>-macos-arm64.jmo` |
| jWody | Windows x64 | `packaging/scripts/windows/build.ps1` (krok 4i) | `packaging\build\dist\jWody_<wersja>-win64.jmo` |

Nowy moduł opcjonalny = kopia tych dwóch kroków z podmienioną nazwą + wiersz w tabeli wyżej.

**jSpace buduje się BEZ `--skip-deps`** (inaczej niż jRISK): jmc doinstalowuje wtedy
`sf`, `terra` i `asteRisk` (z zależnościami) do `jSpace/build/R<ver>-<platforma>/`
z przypiętego snapshotu CRAN i pakuje je do `.jmo`. Moduł jest przez to samowystarczalny
po sideloadzie (binaria CRAN sf/terra zawierają GDAL/GEOS/PROJ), ale plik `.jmo` jest
dużo większy niż jRISK — to oczekiwane.

## Macierz zgodności (moduły opcjonalne ↔ wydania)

Pierwsza kolumna to wersja dystrybucji: do 1.4.3 jUPWR, od 1.5.0 LOS-stat
(numeracja jest ciągła).

`.jmo` jest budowany tym samym `jmc`/`jmvcore` co aplikacja, więc **przy każdym wydaniu
jUPWR moduły opcjonalne trzeba przebudować i dołączyć do wydania**, nawet gdy ich kod się
nie zmienił. Ta tabela mówi, czy to zrobiono.

Od jUPWR 1.1.0 (jamovi 28.11) `jmc` odrzuca jamovi 28.0–28.3: `.jmo` zbudowany dla 1.1.0
**nie zainstaluje się w 1.0.x** (jamovi 28.2) — studentom 1.0.x dawać `.jmo` z wierszy 1.0.x.

### jRISK

| jUPWR | jamovi | jRISK | `.jmo` macOS | `.jmo` Windows |
|---|---|---|---|---|
| 1.6.0 | 28.17 | 0.4.15 | ⬜ do zbudowania | ⬜ do zbudowania |
| 1.5.2 | 28.17 | 0.4.15 | ⬜ do zbudowania | ⬜ do zbudowania |
| 1.5.1 | 28.17 | 0.4.10 | ✅ 2026-12-02 | ✅ 2026-12-02 |
| 1.5.0 | 28.17 | 0.4.8 | ✅ 2026-11-30 | ✅ 2026-11-30 |
| 1.4.3 | 28.17 | 0.4.7 | ⬜ do zbudowania | ✅ 2026-11-26 |
| 1.4.2 | 28.17 | 0.4.7 | ✅ 2026-11-18 | ⬜ pominięty (zastąpiony przez 1.4.3) |
| 1.4.2 | 28.17 | 0.4.6 | ✅ 2026-11-11 | ✅ 2026-11-10 |
| 1.4.1 | 28.17 | 0.4.5 | ✅ 2026-11-08 | ✅ 2026-11-08 |
| 1.4.0 | 28.17 | 0.4.5 | ✅ 2026-11-05 | ✅ 2026-11-05 |
| 1.3.1 | 28.17 | 0.4.4 | ✅ 2026-11-02 | ✅ 2026-11-02 |
| 1.3.0 | 28.17 | 0.4.4 | ⬜ do zbudowania | ⬜ do zbudowania |
| 1.2.4 | 28.13 | 0.4.4 | ⬜ do zbudowania | ⬜ do zbudowania |
| 1.2.3 | 28.13 | 0.4.4 | ✅ 2026-10-27 | ✅ 2026-10-27 |
| 1.2.2 | 28.13 | 0.4.4 | ✅ 2026-10-26 | ✅ 2026-10-26 |
| 1.2.1 | 28.13 | 0.4.4 | ✅ 2026-10-23 | ✅ 2026-10-23 |
| 1.2.0 | 28.13 | 0.4.4 | ✅ 2026-10-22 | ✅ 2026-10-22 |
| 1.2.0 | 28.13 | 0.4.3 | ✅ 2026-10-22 | ✅ 2026-10-22 |
| 1.1.2 | 28.13 | 0.4.2 | ✅ 2026-10-18 | ✅ 2026-10-18 |
| 1.1.1 | 28.11 | 0.4.2 | ✅ 2026-10-14 | ✅ (odnotowane 2026-10-18) |
| 1.1.1 | 28.11 | 0.4.1 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.1.0 | 28.11 | 0.4.1 | ⬜ do zbudowania | ✅ 2026-10-13 |
| 1.1.0 | 28.11 | 0.4.0 | ✅ 2026-10-12 | ✅ 2026-10-12 |
| 1.0.9 | 28.2 | 0.4.1 | ✅ 2026-10-18 | ⬜ do zbudowania |
| 1.0.8 | 28.2 | 0.4.1 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.0.7 | 28.2 | 0.4.1 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.0.7 | 28.2 | 0.4.0 | ✅ 2026-10-11 | ✅ 2026-10-11 |
| 1.0.6 | 28.2 | 0.4.0 | ✅ 2026-10-03 | ✅ 2026-10-03 |
| 1.0.5 | 28.2 | 0.4.0 | ✅ 2026-10-03 | ✅ 2026-10-03 |
| 1.0.5 | 28.2 | 0.3.4 | ✅ 2026-09-18 | ✅ 2026-09-18 |
| 1.0.4 | 28.2 | 0.3.4 | ✅ 2026-09-09 | ✅ 2026-09-09 |
| 1.0.3 | 28.2 | 0.3.4 | ✅ 2026-09-08 | ✅ 2026-09-08 |
| 1.0.2 | 28.2 | 0.3.3 | ✅ 2026-09-07 | ✅ 2026-09-07 |
| 1.0.1 | 28.2 | 0.3.3 | ✅ 2026-09-07 | ✅ 2026-09-06 |
| 1.0.0 | 28.2 | 0.3.3 | ✅ 2026-09-04 | ✅ 2026-09-04 (z 0.9.5.6, bez zmian) |
| 0.9.5.6 | 28.2 | 0.3.3 | ⬜ do zbudowania | ✅ 2026-09-04 |
| 0.9.5.5 | 28.2 | 0.3.3 | ⬜ do zbudowania | ✅ 2026-09-04 |
| 0.9.5 | 28.2 | 0.3.3 | ⬜ do zbudowania | ✅ 2026-09-04 |
| 0.9.4 | 28.2 | 0.3.3 | ✅ 2026-09-03 | ⬜ do zbudowania |
| 0.9.4 | 28.2 | 0.3.2 | ✅ 2026-09-03 | ✅ 2026-09-03 |
| 0.9.2.2 | 28.2 | 0.3.2 | ✅ 2026-08-31 | ✅ 2026-08-31 |
| 0.9.2.1 | 28.2 | 0.3.2 | ⬜ do zbudowania | ✅ 2026-08-31 |
| 0.9.2 | 28.2 | 0.3.2 | ✅ 2026-08-30 | ✅ 2026-08-30 |
| 0.9.1 | 28.2 | 0.3.2 | ⬜ do zbudowania | ⬜ do zbudowania |
| 0.9.0 | 28.2 | 0.3.2 | ⬜ do zbudowania | ✅ 2026-08-30 |
| 0.8.6 | 28.1 | 0.3.2 | ⬜ do zbudowania | ✅ 2026-08-26 |
| 0.8.5 | 28.1 | 0.3.2 | ⬜ do zbudowania | ⬜ do zbudowania |
| 0.8.0 | 28.1 | 0.3.2 | ✅ 2026-08-23 (z 0.7.8, bez zmian) | ⬜ do zbudowania |
| 0.7.8 | 28.1 | 0.3.2 | ✅ 2026-08-23 | ⬜ do zbudowania |

(Wcześniejsze wydania: jRISK był wbudowany — macierz nie dotyczy.)

### jSpace

| jUPWR | jamovi | jSpace | `.jmo` macOS | `.jmo` Windows |
|---|---|---|---|---|
| 1.6.0 | 28.17 | 0.4.0 | ⬜ do zbudowania | ⬜ do zbudowania |
| 1.5.2 | 28.17 | 0.3.6 | ⬜ do zbudowania | ⬜ do zbudowania |
| 1.5.1 | 28.17 | 0.3.6 | ✅ 2026-12-02 | ✅ 2026-12-02 |
| 1.5.0 | 28.17 | 0.3.5 | ✅ 2026-11-30 | ✅ 2026-11-30 |
| 1.4.3 | 28.17 | 0.3.4 | ⬜ do zbudowania | ✅ 2026-11-26 |
| 1.4.2 | 28.17 | 0.3.4 | ✅ 2026-11-11 | ✅ 2026-11-10 |
| 1.4.1 | 28.17 | 0.3.4 | ✅ 2026-11-08 | ✅ 2026-11-08 |
| 1.4.0 | 28.17 | 0.3.4 | ✅ 2026-11-05 | ✅ 2026-11-05 |
| 1.3.1 | 28.17 | 0.3.3 | ✅ 2026-11-02 | ✅ 2026-11-02 |
| 1.3.0 | 28.17 | 0.3.3 | ⬜ do zbudowania | ⬜ do zbudowania |
| 1.2.4 | 28.13 | 0.3.3 | ⬜ do zbudowania | ⬜ do zbudowania |
| 1.2.3 | 28.13 | 0.3.3 | ✅ 2026-10-27 | ✅ 2026-10-27 |
| 1.2.2 | 28.13 | 0.3.3 | ✅ 2026-10-26 | ✅ 2026-10-26 |
| 1.2.1 | 28.13 | 0.3.3 | ✅ 2026-10-23 | ✅ 2026-10-23 |
| 1.2.0 | 28.13 | 0.3.3 | ✅ 2026-10-22 | ✅ 2026-10-22 |
| 1.1.2 | 28.13 | 0.3.2 | ✅ 2026-10-18 | ✅ 2026-10-18 |
| 1.1.1 | 28.11 | 0.3.2 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.1.0 | 28.11 | 0.3.2 | ✅ 2026-10-12 | ✅ 2026-10-12 |
| 1.0.9 | 28.2 | 0.3.2 | ✅ 2026-10-18 | ⬜ do zbudowania |
| 1.0.8 | 28.2 | 0.3.2 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.0.7 | 28.2 | 0.3.2 | ✅ 2026-10-11 | ✅ 2026-10-11 |
| 1.0.6 | 28.2 | 0.3.2 | ✅ 2026-10-03 | ✅ 2026-10-03 |
| 1.0.5 | 28.2 | 0.3.2 | ✅ 2026-09-18 | ✅ 2026-09-18 |
| 1.0.4 | 28.2 | 0.3.2 | ✅ 2026-09-09 | ✅ 2026-09-09 |
| 1.0.3 | 28.2 | 0.3.1 | ✅ 2026-09-08 | ✅ 2026-09-08 |
| 1.0.2 | 28.2 | 0.3.0 | ✅ 2026-09-07 | ✅ 2026-09-07 |
| 1.0.1 | 28.2 | 0.3.0 | ✅ 2026-09-07 | ✅ 2026-09-06 |
| 1.0.0 | 28.2 | 0.3.0 | ✅ 2026-09-04 | ✅ 2026-09-04 (z 0.9.5.6, bez zmian) |
| 0.9.5.6 | 28.2 | 0.3.0 | ⬜ do zbudowania | ✅ 2026-09-04 |
| 0.9.5.5 | 28.2 | 0.2.2 | ⬜ do zbudowania | ✅ 2026-09-04 |
| 0.9.5 | 28.2 | 0.2.2 | ⬜ do zbudowania | ✅ 2026-09-04 |
| 0.9.4 | 28.2 | 0.2.2 | ✅ 2026-09-03 | ⬜ do zbudowania |
| 0.9.4 | 28.2 | 0.2.1 | ✅ 2026-09-03 (zastąpiony przez 0.2.2) | ⬜ |
| 0.9.4 | 28.2 | 0.2.0 | ✅ 2026-09-03 (wadliwy na macOS — nie ładuje sf/asteRisk) | ✅ 2026-09-03 |
| 0.9.2.2 | 28.2 | 0.2.0 | ✅ 2026-08-31 | ✅ 2026-08-31 |
| 0.9.2.1 | 28.2 | 0.2.0 | ⬜ do zbudowania | ✅ 2026-08-31 |
| 0.9.2 | 28.2 | 0.2.0 | ✅ 2026-08-30 | ✅ 2026-08-30 |
| 0.9.1 | 28.2 | 0.2.0 | ⬜ do zbudowania | ⬜ do zbudowania |
| 0.9.0 | 28.2 | 0.2.0 | ⬜ do zbudowania | ✅ 2026-08-30 |
| 0.8.6 | 28.1 | 0.2.0 | ⬜ do zbudowania | ✅ 2026-08-26 |
| 0.8.5 | 28.1 | 0.2.0 | ⬜ do zbudowania | ⬜ do zbudowania |
| 0.8.0 | 28.1 | 0.2.0 | ⬜ do zbudowania | ⬜ do zbudowania |

### jRol (wewnętrzny — macierz historyczna, poza wydaniem od 2026-10-18)

| jUPWR | jamovi | jRol | `.jmo` macOS | `.jmo` Windows |
|---|---|---|---|---|
| 1.1.1 | 28.11 | 0.1.3 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.1.0 | 28.11 | 0.1.3 | ✅ 2026-10-12 | ✅ 2026-10-12 |
| 1.0.9 | 28.2 | 0.1.3 | ✅ 2026-10-18 | ⬜ do zbudowania |
| 1.0.8 | 28.2 | 0.1.3 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.0.7 | 28.2 | 0.1.3 | ✅ 2026-10-11 | ✅ 2026-10-11 |
| 1.0.6 | 28.2 | 0.1.2 | ✅ 2026-10-03 | ✅ 2026-10-03 |
| 1.0.5 | 28.2 | 0.1.2 | ✅ 2026-09-18 | ✅ 2026-09-18 |
| 1.0.4 | 28.2 | 0.1.2 | ✅ 2026-09-09 | ✅ 2026-09-09 |
| 1.0.3 | 28.2 | 0.1.1 | ✅ 2026-09-08 | ✅ 2026-09-08 |
| 1.0.2 | 28.2 | 0.1.0 | ✅ 2026-09-07 | ✅ 2026-09-07 |
| 1.0.1 | 28.2 | 0.1.0 | ✅ 2026-09-07 | ✅ 2026-09-06 |
| 1.0.0 | 28.2 | 0.1.0 | ✅ 2026-09-04 | ✅ 2026-09-04 (z 0.9.5.6, bez zmian) |
| 0.9.5.6 | 28.2 | 0.1.0 | ⬜ do zbudowania | ✅ 2026-09-04 |
| 0.9.5.5 | 28.2 | 0.1.0 | ⬜ do zbudowania | ✅ 2026-09-04 |
| 0.9.5 | 28.2 | 0.1.0 | ⬜ do zbudowania | ✅ 2026-09-04 |
| 0.9.4 | 28.2 | 0.1.0 | ✅ 2026-09-03 | ✅ 2026-09-03 |
| 0.9.2.2 | 28.2 | 0.1.0 | ⬜ do zbudowania | ⬜ do zbudowania |

### jPomiar (wewnętrzny — macierz historyczna, poza wydaniem od 2026-10-18)

| jUPWR | jamovi | jPomiar | `.jmo` macOS | `.jmo` Windows |
|---|---|---|---|---|
| 1.1.1 | 28.11 | 0.3.0 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.1.0 | 28.11 | 0.3.0 | ✅ 2026-10-12 | ✅ 2026-10-12 |
| 1.0.9 | 28.2 | 0.3.0 | ✅ 2026-10-18 | ⬜ do zbudowania |
| 1.0.8 | 28.2 | 0.3.0 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.0.7 | 28.2 | 0.3.0 | ✅ 2026-10-11 | ✅ 2026-10-11 |
| 1.0.6 | 28.2 | 0.3.0 | ✅ 2026-10-03 | ✅ 2026-10-03 |
| 1.0.5 | 28.2 | 0.3.0 | ✅ 2026-09-18 | ✅ 2026-09-18 |

Pierwsze wydanie z modułem: jUPWR 1.0.5. Testy obliczeń, kompilacja jmc i testy
integracyjne wykonane lokalnie na Linux x64 / R 4.6.0 (`packaging/scripts/test-jpomiar.sh`).
Docker sprawdzony przy wydaniu 1.0.7 (2026-10-11).
Ćwiczenia i założenia: [`jPomiar/README.md`](../jPomiar/README.md).

### jWody (wewnętrzny — macierz historyczna, poza wydaniem od 2026-10-18)

| jUPWR | jamovi | jWody | `.jmo` macOS | `.jmo` Windows |
|---|---|---|---|---|
| 1.1.1 | 28.11 | 0.1.1 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.1.0 | 28.11 | 0.1.1 | ✅ 2026-10-12 | ✅ 2026-10-12 |
| 1.0.9 | 28.2 | 0.1.1 | ✅ 2026-10-18 | ⬜ do zbudowania |
| 1.0.8 | 28.2 | 0.1.1 | ✅ 2026-10-13 | ✅ 2026-10-13 |
| 1.0.7 | 28.2 | 0.1.1 | ✅ 2026-10-11 | ✅ 2026-10-11 |
| 1.0.6 | 28.2 | 0.1.1 | ✅ 2026-10-03 | ✅ 2026-10-03 |
| 1.0.5 | 28.2 | 0.1.1 | ✅ 2026-09-28, arm64; testy artefaktu | ✅ 2026-10-03 |

Nowy moduł opcjonalny; status walidacji i metody: [`jWody/README.md`](../jWody/README.md).
Testy: `packaging/scripts/test-jwody.sh`; referencyjny target Dockera: `jwody-artifact`.
Wersja aplikacji nie jest podbijana przy dodawaniu osobnego modułu do sideloadu.

## Procedura wydania jUPWR — checklist

1. Bump wersji: `client/common/jupwr.ts` i tag w `docker-compose.yaml` (skrypty packagingu
   czytają wersję z `jupwr.ts`); wersje modułów bumpuj tylko tam, gdzie zmienił się kod.
2. Wpis w `CHANGELOG.md` (wersja, data, zmiany, wersje modułów).
3. Docker: `docker compose --profile main build` + smoke test.
4. Build natywny dla bieżącej maszyny (macOS: `00`→`60`, **plus `70-jmo-*` dla każdego modułu
   opcjonalnego**; Windows: `build.ps1`, który robi `.jmo` w krokach 4e–4i).
   Pełna procedura z testami: Windows — [`docs/handouts/build-windows.md`](../docs/handouts/build-windows.md),
   macOS — [`docs/handouts/build-macos.md`](../docs/handouts/build-macos.md).
5. Uzupełnij macierz zgodności wyżej (które `.jmo` zbudowano, na jakiej platformie).
6. `packaging/scripts/release-check.sh` — zero ostrzeżeń.
7. `git status` bez artefaktów builda → commit → push.
