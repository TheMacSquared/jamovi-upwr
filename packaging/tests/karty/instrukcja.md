# Karty dokumentów: próby natywne

Testy jednostkowe (`node --test electron/tests/*.test.js`) sprawdzają reguły na
atrapie Electrona. Przeniesienie prawdziwego dokumentu sprawdza dopiero próba
natywna. Używaj wyłącznie danych testowych.

## macOS

1. Zbuduj klienta: `cd client && npm run build`. Potrzebny jest też
   `packaging/build/dist/LOS-stat.app` z dowolnego wcześniejszego buildu 1.6.0.
2. `packaging/tests/karty/przygotuj.sh` tworzy kopię
   `packaging/build/karty/LOS-stat karty.app` z bieżącym `electron/app`
   i klientem. Kopia ma własne ustawienia, Dokumenty i odzyskiwanie.
   Po każdej zmianie kodu przygotuj ją ponownie.
3. Dwuklik na `packaging/tests/test-karty.command`. Próba automatyczna używa
   prawdziwego programu, serwera i silnika. Nie dotykaj w tym czasie okien testu.
   Wyniki: `packaging/build/karty/wyniki-<data>/` (`wynik.log`, zrzuty PNG).
4. Sukces to `KONTROLE 82/82`, `0 BŁĘDÓW` i kod wyjścia 0.

Próba automatyczna: 40 przeniesień i 82 kontrole, średnie 5 i 25 po zmianie
kolejności, wyciągnięciu i powrocie, niezależne cofanie, układy paska i pięć
motywów, zamykanie i zapis, ponowne otwarcie `.omv`, zakończenie programu.
Gesty są wysyłane do strony paska, a położenie wskaźnika jest podstawione.

### Do sprawdzenia ręcznie

`packaging/tests/test-karty.command --recznie` otwiera sam program.

- [ ] Przeciąganie myszą: zmiana kolejności, wyciągnięcie, upuszczenie na pasku innego okna.
- [ ] Chwytanie okna za wolne miejsce paska, dwuklik, przyciski okna, pełny ekran.
- [ ] ⌘W zamyka kartę, ⇧⌘W okno, ⌘Q pyta o wszystkie okna. Ctrl+Tab przełącza.
- [ ] Polecenia Kopiuj i Wklej z menu działają w karcie po przeniesieniu.
- [ ] Drugi monitor o innej skali: wyciągnięcie i powrót.

## Windows x64

Gałąź nie jest opublikowana. Przenieś ją przez `git bundle` albo po zgodzie
właściciela wypchnij do GitHuba. Testuj wersję latest, nie Lab.

   ```powershell
   git fetch <plik>.bundle claude/project-thread-brstnn
   git checkout -B claude/project-thread-brstnn FETCH_HEAD
   git submodule update --init --recursive
   ```

1. Zbuduj wersję portable zgodnie z `packaging/20-build-windows.md`
   (`packaging/scripts/windows/build.ps1`). Jeżeli w `packaging/build/dist/LOS-stat`
   jest już build 1.6.0, wystarczy `cd client; npm run build` i w kroku 2
   przełącznik `-Klient`, a po zmianach w `server/` także `-Serwer`.
2. Próba automatyczna, na kopii w `packaging/build/karty/LOS-stat`. Zamknij
   wcześniej LOS-stat. Wymaga zalogowanego pulpitu.

   ```powershell
   powershell -ExecutionPolicy Bypass -File packaging\tests\karty\test-karty.ps1
   ```

   Sukces: `KONTROLE 82/82`, `0 BŁĘDÓW` i kod wyjścia testu 0. Wyniki jak na macOS,
   w `packaging/build/karty/wyniki-<data>/`. Na Windows serwer używa zwykłych
   ustawień użytkownika, więc lista ostatnich plików się zmieni. Program do prób
   ręcznych otwiera przełącznik `-Recznie`.
3. Ręcznie, oprócz listy dla macOS (Ctrl+F4 zamyka kartę, Alt+F4 okno):
   - [ ] Jeden pasek, 32 jednostki logiczne, nie zasłania wstążki.
   - [ ] Minimalizacja, maksymalizacja, przywracanie i zmiana rozmiaru za krawędzie, także górną.
   - [ ] Stała proporcja danych i wyników przy zmianie szerokości okna, także po minimalizacji, zwężeniu poniżej 850 px i powrocie oraz po przeniesieniu.
   - [ ] Skale 100%, 125%, 150% i dwa monitory o różnym DPI.
   - [ ] Ekran startowy znika, plik `.omv` podany programowi testowemu otwiera kartę w działającym oknie (dwuklik otwiera wersję zainstalowaną).

## Zgłaszanie błędu

Podaj system, SHA z pliku `wersja`, krok, oczekiwany i rzeczywisty wynik,
`wynik.log` i `program.log`. Po przerwaniu próby w katalogu wyników są zrzuty
`przerwany-*.png`.
