# LOS-stat Lab na Windows · karty w WebView2

## Dla agenta na PC

Uruchom i przetestuj **przykład tabs** z gałęzi `lab/tauri` w interaktywnej sesji Windows x64. Użyj natywnego PowerShella i WebView2. WSL może obsługiwać serwer. Nie uruchamiaj w nim klienta Tauri. Zwykłe `cargo run` uruchamia inny program. Pomiń poprzedni ZIP, benchmarki, instalator i backend natywny Windows. Nie zmieniaj latest, stable, serwera ani silnika. Testuj wyłącznie na fikcyjnych danych i nowych plikach.

Sam sprawdź narzędzia, przygotuj brakujące zależności w granicach uprawnień i wykonaj dostępne testy. Jeśli potrzebna jest zgoda administratora, restart albo ręczne kliknięcie, zapisz stan i podaj użytkownikowi dokładnie ten krok. Nie wyłączaj zabezpieczeń. Po każdym błędzie polecenia zewnętrznego przerwij zależny etap i ustal przyczynę. Nie raportuj sukcesu na podstawie samego uruchomienia procesu.

## 1. Osobny klon i narzędzia

Wykonaj w jednym oknie PowerShell. Poniższe polecenia tworzą nowy katalog testowy przy każdym uruchomieniu. Przy wznawianiu użyj ścieżek z raportu. Jeśli agent już pracuje w czystym klonie Lab, ustaw odpowiednio `$repo` i pomiń klonowanie.

```powershell
$run = Join-Path $env:USERPROFILE ("los-lab-" + (Get-Date -Format yyyyMMdd-HHmmss))
New-Item -ItemType Directory -Path $run -ErrorAction Stop | Out-Null
$repo = Join-Path $run 'repo'
git clone -c core.autocrlf=false --single-branch --branch lab/tauri https://github.com/TheMacSquared/jamovi-upwr.git $repo
if ($LASTEXITCODE) { throw 'Nie udało się pobrać Lab' }
Set-Location $repo
git status -sb
git rev-parse HEAD
git rev-parse origin/lab/tauri
Get-Content AGENTS.md -Encoding UTF8
rustc -vV
cargo --version
rustup show active-toolchain
```

Porównaj oba SHA. Przeczytaj zadania 41–46 w `docs/DECYZJE.md`. Zachowaj katalog `platform` obok `lab`, bo konfiguracja korzysta z `platform/app-icon.ico`. Do testu z działającym serwerem nie trzeba pobierać submodułów.

Sprawdź [wymagania Tauri](https://v2.tauri.app/start/prerequisites/). Potrzebne są Git, Rust stable z hostem `x86_64-pc-windows-msvc`, Visual Studio Build Tools z komponentami C++ dla pulpitu, MSVC x64 i Windows SDK oraz [Microsoft Edge WebView2 Runtime](https://developer.microsoft.com/microsoft-edge/webview2/). Przy braku link.exe użyj Developer PowerShell for VS. Jeśli domyślny Rust jest inny, zainstaluj przez rustup stable-x86_64-pc-windows-msvc i ustaw tylko w tej sesji `$env:RUSTUP_TOOLCHAIN = 'stable-x86_64-pc-windows-msvc'`. Nie aktualizuj Cargo.lock.

## 2. Serwer i kompilacja

Użyj działającego lokalnego serwera LOS-stat. Przykłady wymagają dokładnie localhost i portów 41337–41339. Nie uruchamiaj drugiego serwera na tych portach. Nie zmieniaj montowań, nie restartuj głównego kontenera. Sprawdź z Windows:

```powershell
curl.exe --noproxy localhost -fsS --max-time 5 http://localhost:41337/version
curl.exe --noproxy localhost -fsS --max-time 5 -o NUL -w "%{http_code}" http://localhost:41337/
```

Oczekuj odpowiedzi 200, zapisz wersję (baza Lab 28.17.0.0). Otwórz adres główny w Edge i potwierdź widoczny arkusz. Jeśli serwer nie odpowiada, sprawdź Docker Desktop, profil i dostępność los-control w WSL. Ustal, czy istnieje uprawniona usługa z opublikowanymi portami. Jednorazowy kontener testowy los-control nie udostępnia tych portów. Nie obchodź ograniczeń dostępu. Przy braku backendu wykonaj kompilację i testy Rust, a przed próbami GUI poproś o uruchomienie lokalnego LOS-stat pod wskazanym adresem.

```powershell
Set-Location (Join-Path $repo 'lab')
cargo test --locked --features tauri/unstable --example tabs --test close_tabs
if ($LASTEXITCODE) { throw 'Testy Rust nie przeszły' }
cargo build --locked --features tauri/unstable --example transfer --example tabs
if ($LASTEXITCODE) { throw 'Błąd kompilacji WebView2' }
git status -sb
$target = (cargo metadata --locked --no-deps --format-version 1 | ConvertFrom-Json).target_directory
$bin = Join-Path $target 'debug\examples'
```

Oczekiwane są dwa zestawy testów, 3 i 6. Funkcja Cargo `tauri/unstable` jest potrzebna do wielu WebView w oknie. Nie wymaga kompilatora nightly.

## 3. Automatyczny test przenoszenia

Po potwierdzeniu backendu uruchom dwa okna z pustymi arkuszami. Nie edytuj ich podczas próby. Program ma sam się zamknąć. Jeżeli po 90 sekundach nadal działa, sprawdź log i okna, zakończ wyłącznie własny proces testowy.

```powershell
$log = Join-Path $run 'transfer.log'
$p = Start-Process -FilePath (Join-Path $bin 'transfer.exe') -RedirectStandardError $log -PassThru
if (-not $p.WaitForExit(90000)) { throw "Timeout transfer PID $($p.Id)" }
$lines = Get-Content $log
$expected = foreach ($i in 0..40) { "TEST-$i-137 OK"; "TEST-$i-284 OK" }
$actual = @($lines | Where-Object { $_ -match '^TEST-' })
if ($p.ExitCode -ne 0 -or $lines -notcontains 'PASS 40' -or ($actual -join '|') -ne ($expected -join '|')) {
    Get-Content $log -Tail 15
    throw 'Nie potwierdzono 40 przeniesień i 82 kontroli'
}
```

Program sprawdza m.in. model arkusza, identyfikator instancji, WebSocket, odczyt A1 z serwera, cofanie i ponawianie. Jeśli błąd wystąpi przed pierwszym TEST-0, sprawdź czas inicjalizacji WebView2 i arkusza. Test czeka na start 4 sekundy. Oddziel problem rozruchu od błędu reparent. Przy błędzie transferu nie ryzykuj rzeczywistych dokumentów.

## 4. Interaktywny test kart

```powershell
$uiLog = Join-Path $run 'tabs.log'
$ui = Start-Process -FilePath (Join-Path $bin 'tabs.exe') -RedirectStandardError $uiLog -PassThru
Get-Content $uiLog -Tail 15
```

Alternatywnie z katalogu lab wykonaj `cargo run --locked --features tauri/unstable --example tabs`. Nie uruchamiaj obu kopii naraz. W raporcie oznacz każdą próbę osobno jako OK, błąd albo niesprawdzoną.

1. Potwierdź trzy arkusze i pojedynczy pasek tytułowy. Sprawdź chwytanie pustego miejsca, minimalizację, maksymalizację, przywracanie, zmianę rozmiaru i przyciski Windows. Sprawdź, czy pasek nie zasłania wstążki.
2. W pierwszej karcie wpisz do kolumny A liczby 2, 4, 6, 8. W drugiej 10, 20, 30, 40. Ustaw typ ciągły i wykonaj statystyki opisowe. Średnie mają wynosić 5 i 25. Sprawdź kropki zmian, przełączanie i niezależność cofania.
3. Zmień kolejność, wyciągnij kartę z wynikami poniżej paska, a następnie upuść na widocznym pasku drugiego okna. Sprawdź zniknięcie pustego okna, wartości, wyniki, zaznaczenie i edycję po powrocie. Sprawdź wpisy „Lab: karta” w logu. Powtórz między oknami o różnych szerokościach i, jeśli są dostępne, monitorami o różnym DPI.
4. Dodawaj karty przyciskiem +, zwężaj i rozszerzaj okno. Sprawdź przejścia full → compact → full, dostęp do aktywnej nazwy i przewijanie. Przetestuj Kamień, Papier, Grafit, Steinhaus i Akademię. Na Windows pasek ma 32 jednostki logiczne. Próg zależy od szerokości i przycisków okna.
5. Zamknij czystą kartę bez pytania. Na zmienionej sprawdź × i Anuluj. Przy dwóch zmienionych kartach wybierz zamknięcie okna, Odrzuć i Anuluj. Obie mają zachować dane. Powtórz przez Alt+F4. Osobne okno kontrolne ma pozostać otwarte.
6. Wybierz Zapisz wszystkie i anuluj wybór ścieżki drugiego pliku. Żadna karta nie powinna zniknąć, pierwszy zapis pozostaje na dysku. Sprawdź także Zapisz dla jednego dokumentu oraz dokończenie Zapisz wszystkie dla dwóch zmienionych dokumentów. Użyj unikalnych nazw .omv w testowym podfolderze „Ten komputer → Dokumenty”. Nie nadpisuj istniejących plików. Ponownie otwórz oba i potwierdź wartości oraz średnie. Sprawdź brak fałszywego ostrzeżenia o blokadzie karty. Pobranie do pliku tymczasowego nie jest potwierdzeniem zapisu.
7. Zamknij własne okna, potwierdź zakończenie procesu i sprawdź log. Jeśli agent nie ma dostępu do pulpitu, pozostaw użytkownikowi uruchomione okno i konkretną listę brakujących prób. Nie uznawaj testów symulowanych za testy GUI.

## 5. Wynik i wznowienie

Zapisuj w `$run\LOS-Lab-stan.md` także przed restartem. Podaj ścieżki, SHA, wersje Windows, MSVC, Rust, WebView2 i serwera, wynik 82 kontroli, tabelę testów GUI, logi i pierwszy krok do wznowienia. Dla błędu podaj minimalną reprodukcję, oczekiwany i rzeczywisty wynik. Nie umieszczaj danych użytkownika ani kluczy w raporcie. Do różnic wyglądu Windows służy `lab/src/styles/webview2.css`. Nie zmieniaj webkit.css. Ewentualne poprawki ogranicz do Lab, pokaż diff i powtórz test. Nie publikuj zmian bez odrębnego polecenia.
