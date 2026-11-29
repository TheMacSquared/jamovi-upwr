# Wykres słupkowy: tryb „Kilka zmiennych” (scatr 2.9.16)

Plik: `Otwórz → Ten komputer → Dokumenty → jupwr-test-audyt → jmvbar-kilka-zmiennych.csv`.
Wykres: `Wykresy → Ranking → Wykres słupkowy`, tryb „Kilka zmiennych”.

Kolumny `przed`, `po`, `po_pol_roku` mają kategorie nie/tak i pojedyncze
braki (`po` w wierszu 4, `po_pol_roku` w wierszu 6, `przed` w wierszu 10).
`ocena_przed` i `ocena_po` mają cztery kategorie.

| Nr | Ustawienia | Oczekiwane |
|---|---|---|
| 1 | Zmienne: przed, po, po_pol_roku | Trzy słupki w kolejności kolumn; kategoria „tak” (druga) wybrana od razu; oś Y „Udział „tak” (%)”; wartości 27,3 / 72,7 / 63,6 %; bez informacji o liczbie obserwacji (każda kolumna ma 11) |
| 2 | Jak 1, kategoria „nie” | Wartości 72,7 / 27,3 / 36,4 % |
| 3 | Jak 1, Pokaż: Liczebność | Wartości 3 / 8 / 7; oś Y „Liczebność „tak”” |
| 4 | Jak 1 + „Wyklucz przypadki” (Ogólne opcje) | Tylko 9 wierszy kompletnych; liczności „tak” 2 / 6 / 7 (Pokaż: Liczebność) |
| 5 | Jak 1 + Zmienna grupująca: grupa | Dwa słupki obok siebie w każdej kolumnie, legenda „grupa”; dla `po`: kontrolna 60 %, szkolenie 83,3 % |
| 6 | Zmienne: ocena_przed, ocena_po; kategoria „bdb” | Lista kategorii z `ocena_przed`; udział „bdb” 1/12 i 4/12 (8,3 / 33,3 %) |
| 7 | Zmienne: przed, po; „Etykiety wartości” | Etykiety nad słupkami |
| 8 | Tryb składni (≡) przy ustawieniu 5 | Kod z `pivot_longer`; wklejony do R rysuje te same słupki |
| 9 | Zapis .omv, zamknięcie, otwarcie | Ten sam wykres i ta sama wybrana kategoria |
| 10 | Pozostałe tryby (Ciągła, Liczebności) na starym pliku | Bez zmian |
