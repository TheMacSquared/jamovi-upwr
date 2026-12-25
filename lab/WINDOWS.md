# LOS-stat Lab na Windows x64

Uruchom target/debug/los-stat-lab.exe lub wykonaj w katalogu lab polecenie
`cargo run --locked`. Tryb `cargo run --locked -- --docker` korzysta
z istniejącego serwera http://localhost:41337/ i pomija start Pythona.

## Lokalne pliki środowiska

Program szuka runtime obok pliku EXE, następnie w katalogu lab użytym przy
kompilacji. Katalog runtime jest ignorowany przez Git. Na tym komputerze
pochodzi z paczki Windows LOS-stat 1.6.0 zbudowanej z 744032bd
(packaging/build/dist/LOS-stat, jamovi 28.17.0.0). Z katalogu LOS-stat
potrzebne są Frameworks, Resources oraz z bin pliki env.conf, version,
jamovi-engine.exe, libnanomsg.dll i biblioteki R*.dll.

Nie używaj wcześniejszego ZIP 1.6.0 z commita 729c28bb. Jego silnik ulegał
awarii w protobuf Reflection::Swap. Po dołączeniu zmian serwera, modułów R
lub jmvcore odśwież runtime z nowej paczki, bo shared zawiera tylko klienta
i dwa pliki serwera.

Gdy zmieniły się tylko pliki Pythona, jmvcore lub pojedyncze moduły, wystarczy
odświeżyć je na kopii runtime. Pliki .py skopiuj z server/jamovi/server do
Resources/server/jamovi/server, bez formatio/__init__.py, który build zmienia,
i uruchom na tym katalogu python -m compileall. jmvcore i moduły zbuduj
poleceniami z kroków 4c i 4d w packaging/scripts/windows/build.ps1, podając
Resources/modules jako cel. Potem przywróć jamovi/0000.yaml modułów i usuń
utworzone R/00jmv.R. Obecny runtime odświeżono tak do main 87398c5a.

## Kontrola działania

Serwer nasłuchuje na 127.0.0.1 na portach przydzielonych przy starcie.
Lab uruchamia skrypt server.py osadzony w EXE. Na Windows zachowuje on
kanał sterujący dla Pythona i odłącza go od wejścia procesów potomnych,
aby Rlapack nie czekał na odczyt z tego samego potoku.
Po zamknięciu ostatniego okna sprawdź, czy zakończyły się procesy python.exe
i jamovi-engine.exe pochodzące z tego runtime.

## Ustawienia, okna plików, moduły i PDF

Ustawienia i ostatnie pliki są w
%LOCALAPPDATA%\pl.upwr.losstat.lab\settings.json, oddzielnie od LOS-stat.
Serwer zapisuje je po kilku sekundach i przy zamykaniu.

Przycisk Przeglądaj otwiera okno plików systemu. Klient dostaje ścieżkę,
więc plik trafia na listę ostatnich i zapisuje się w tym samym miejscu.
W trybie --docker zostaje wybór pliku z przeglądarki.

Moduł .jmo instaluje się w Moduły → biblioteka → instalacja z pliku.
Po upuszczeniu pliku na to pole Lab otwiera okno wyboru, bo strona nie zna
ścieżki upuszczonego pliku. Moduły użytkownika są w %APPDATA%\jamovi\modules,
wspólnym katalogu Lab i LOS-stat. Instalacja lub usunięcie modułu
w jednym programie dotyczy obu.

Wyniki do PDF drukuje ukryte okno WebView2 na stronach A4. Próba eksportu

```powershell
cargo run --release --locked --example export -- dokument.omv wynik.pdf
```

## Etap 3b — dokumenty na Windows

W PowerShellu w katalogu lab można przekazać jedną lub kilka ścieżek.

```powershell
.\target\debug\los-stat-lab.exe "..\packaging\tests\manual\los-demo-Woda.omv" "..\packaging\tests\manual\test-znakow.csv"
```

Ścieżki względne są liczone od bieżącego katalogu procesu. Każdy plik
otwiera się w osobnej karcie jednego okna. Wszystkie karty i okna jednej
instancji korzystają z jednego serwera. Sama flaga --docker nadal otwiera localhost:41337.
W trybie Docker pliki Windows wybiera się w oknie programu, ścieżki startowe
nie są przekazywane do kontenera. Nie rejestrowano skojarzeń Windows.

Test regresji na kopiach danych

1. Bez argumentów otwórz CSV przez Ctrl+O → Ten komputer → Przeglądaj.
   Pusty arkusz powinien zostać zastąpiony w tym samym oknie.
2. Zmień komórkę. Otwórz OMV i XLSX bez zamykania CSV. Sprawdź trzy
   karty z nazwami dokumentów oraz zachowanie edycji w CSV.
3. Zamknij pierwszą kartę i zmień wartość w OMV ze statystykami.
   Sprawdź przeliczenie. Po zamknięciu ostatniego okna sprawdź zakończenie
   Pythona i procesów jamovi-engine z tego runtime.
4. Przetestuj także ścieżkę ze spacjami, polskimi znakami, %, + i #,
   dwie ścieżki naraz oraz otwarcie kolejnego pliku z drugiej karty.
5. Powtórz otwarcie dwóch plików w trybie --docker. Zamknięcie okien
   nie powinno zatrzymać kontenera.

## Karty dokumentów

Kod kart jest w src/tabs.rs i src/tabs/. Kliknięcie wybiera kartę,
przeciągnięcie wzdłuż paska zmienia kolejność, poza pasek tworzy nowe okno,
a na pasek innego okna dołącza do niego. Przy zamykaniu Lab pyta o każdy
niezapisany dokument.

Test przenoszenia działa na własnym serwerze Lab. Opcja --docker po `--`
wybiera serwer localhost:41337. Oczekiwany wynik to PASS 40 i 82 wiersze OK.
Podczas próby nie edytuj arkuszy.

```powershell
cargo test --locked
cargo run --release --locked --example transfer
```

Próby ręczne

1. Otwórz dwa pliki z analizami. Przeciągnij kartę wzdłuż paska, wyciągnij
   ją do nowego okna i upuść z powrotem. Dane, wyniki i cofanie mają zostać.
2. Zmień szerokość okna, zminimalizuj je, zmaksymalizuj i przywróć. Sprawdź
   podział danych i wyników oraz zwijanie nieaktywnych kart do numerów.
3. Zmień dwa dokumenty i zamknij okno przyciskiem × oraz Alt+F4. Sprawdź
   Odrzuć → Anuluj oraz Zapisz wszystkie z anulowaniem drugiej ścieżki.
4. Powtórz przeciąganie na monitorach o różnym skalowaniu.

## Wspólny klient i serwer Lab

Z katalogu lab wykonaj w PowerShell

```powershell
Push-Location ../client
npm ci
npm run build
Pop-Location
.\runtime\Frameworks\python\python.exe -B .\prepare_shared.py
.\runtime\Frameworks\python\python.exe -B .\test_shared.py -v
cargo run --release --locked
```

Powtórz budowanie klienta po zmianach w client i przygotowanie shared po
zmianach klienta lub serwera. prepare_windows.py przekazuje wywołanie do
prepare_shared.py. Skrypt nie modyfikuje runtime. Przy przenoszeniu EXE
umieść obok niego foldery shared i runtime. W drzewie źródeł program
korzysta z katalogów w lab. Tryb --docker pomija oba foldery.

Źródła optymalizacji to client/main/resultspanel.ts oraz moduły
enginemanager.py i compute/functions.py w server/jamovi/server. Dołączony jest
też utils/latexify.py, który zapisuje obrazy w paczce LaTeX. Wspólne
moduły są pierwsze na ścieżce Pythona. Pozostałe moduły, w tym obsługa
formatów danych, jamovi.core i protobuf, pochodzą z natywnej dystrybucji.
Serwer dostępny w trybie --docker używa źródeł z obrazu kontenera.

Lab utrzymuje pierwszy silnik R i uruchamia kolejne na żądanie.
Co trzy sekundy sprawdza, czy dodatkowy silnik był wolny przez 30 sekund.
Pierwsze obliczenie kwartylów, rang i parametru Boxa–Coxa może potrwać
dłużej ze względu na import bibliotek. Przy dużych raportach pełny
eksport HTML i tryb edycji mogą załadować także edytory pustych pól.

Pakiet testowy dla Maca przygotuj po zbudowaniu shared. Podaj katalog
zawierający Raport100.omv i pomiar.csv jako argument skryptu
package_macos.py. Archiwum i suma SHA-256 powstaną w tym katalogu.
Instrukcje dla testera znajdują się w MACOS.md.

## Instalator

Wymaga katalogu runtime, Node.js, Rust i NSIS. Wersję ustaw w Cargo.toml.

```powershell
pwsh -File .\package_windows.ps1
```

Plik LOS-stat-Lab-<wersja>-x64-setup.exe powstaje w packaging/build/dist.
