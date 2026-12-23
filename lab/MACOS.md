# LOS-stat Lab · test macOS · etap 7

Pakiet źródłowy do kompilacji na Macu. Zawiera Tauri, klienta zbudowanego
przez Vite, wspólne moduły Pythona i dane testowe. Wymaga zainstalowanego
LOS-stat 1.6.0 (jamovi 28.17.0.0) w /Applications/LOS-stat.app, narzędzi
Xcode Command Line Tools oraz aktualnego stabilnego Rust z Cargo. Pierwsza
kompilacja może pobrać zależności Cargo. Node, npm i Docker nie są wymagane
do testu natywnego. Nie zastępuj plików w aplikacji LOS-stat.

## Start

Rozpakuj ZIP do zapisywalnego folderu. W Terminalu przejdź do katalogu
z tym plikiem i wykonaj

```bash
bash run-macos.sh
```

Skrypt sprawdza wersję i obecność plików, uruchamia trzy testy Pythona,
a następnie kompiluje i otwiera Lab. Oczekiwany wynik testów to OK.
Katalog shared musi pozostać obok Cargo.toml. Własne pliki odzyskiwania
Lab zapisuje w ~/Library/Application Support/pl.upwr.losstat.lab/recovery.

## Scenariusz testowy

1. W menu otwierania wybierz kopię Raport100.omv z tego folderu. Plik
   zawiera 10 000 wierszy, 50 tabel i 50 histogramów. Nie przekazuj
   ścieżki jako argumentu startowego na Macu.
2. Przewiń raport od początku do końca i z powrotem. Sprawdź widoczność
   tabel i wykresów. Najedź wskaźnikiem na puste pole pomiędzy wynikami,
   dopisz notatkę, zapisz pod inną nazwą i sprawdź po ponownym otwarciu.
   Wyeksportuj HTML i sprawdź, czy nie brakuje końcowych wykresów.
3. Zmień pierwsze 1,2 na 1001,2. Średnia powinna zmienić się z 3,01 na
   3,11. W Monitorze aktywności sprawdź procesy jamovi-engine należące
   do tej sesji. Pula może wzrosnąć do czterech procesów.
4. Odczekaj 40 sekund po zakończeniu obliczeń. Powinien pozostać jeden
   silnik. Przywróć 1,2 i sprawdź powrót średniej do 3,01. Zamknij
   program i sprawdź zakończenie procesów. Do nowej analizy użyj pomiar.csv.
5. Opcjonalnie przy już uruchomionym serwerze na localhost:41337 wykonaj
   `bash run-macos.sh --docker`. Ten tryb pomija lokalny backend i
   używa klienta oraz serwera dostarczonych przez kontener.

Zanotuj model Maca, wersję macOS, czas otwarcia, RAM przed zmianą i po
bezczynności oraz ewentualne błędy z Terminala. W starszym WebKit
bez obsługi content-visibility pozostaje standardowe rysowanie wyników.
Pakiet przygotowano na Windows, więc test wykonania na macOS pozostaje
do przeprowadzenia.

## Samodzielna aplikacja

Z katalogu lab na Macu z Node.js i Rust

```bash
(cd ../client && npm ci && npm run build)
bash package_macos_app.sh /ścieżka/do/LOS-stat.app
```

Powstaje target/macos/LOS-stat Lab.app z własnym serwerem, Pythonem i R.
Środowisko pochodzi ze wskazanej aplikacji LOS-stat (domyślnie
/Applications/LOS-stat.app), po 55-relocate.sh i w tej samej wersji jamovi.
Skrypt jej nie zmienia. Program uruchomiony przez cargo run nadal korzysta
z /Applications/LOS-stat.app. Podpis jest lokalny (ad hoc), bez notaryzacji.
Finder pokazuje Lab w menu Otwórz za pomocą, a program domyślny dla
plików .omv się nie zmienia. PDF drukuje WebKit na stronach A4.

Próba PDF i otwierania pliku, po `cargo build --release --example export`:
`bash proba-macos.command`. Wynik trafia do target/macos/proba.log.

Obraz DMG z gotowej aplikacji: `bash package_macos_dmg.sh [folder z aplikacją]`.
Plik LOS-stat-Lab-<wersja>-arm64.dmg i suma SHA-256 powstają obok aplikacji.
