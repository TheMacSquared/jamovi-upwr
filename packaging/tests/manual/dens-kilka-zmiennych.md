# Wykres gęstości: tryb „Kilka zmiennych” (scatr 2.9.17)

Plik: `Otwórz → Ten komputer → Dokumenty → jupwr-test-audyt → dens-kilka-zmiennych.csv`.
Wykres: `Wykresy → Rozkład ilościowe → Wykres gęstości`, format danych „Kilka zmiennych”.

Kolumny `przed`, `po`, `po_pol_roku` to trzy pomiary 40 osób (średnie około
49,5 / 54,7 / 52,7). Braki: `przed` 2, `po_pol_roku` 3.

| Nr | Ustawienia | Oczekiwane |
|---|---|---|
| 1 | Zmienne: przed, po, po_pol_roku | Trzy nałożone krzywe w kolorach palety, legenda z nazwami kolumn (bez tytułu); oś X „Wartość”; informacja „Liczba obserwacji w zmiennych: przed 38, po 40, po_pol_roku 37” |
| 2 | Jak 1 + „Rozdzielone wykresy (facet)” (Opcje ogólne) | Trzy panele jeden pod drugim, w kolejności kolumn; pole aktywne bez zmiennej grupującej |
| 3 | Zmienne: tylko po | Jedna krzywa, bez informacji o liczbie obserwacji |
| 4 | Jak 1 + „Odwróć osie”, ręczny zakres osi X | Działa jak w trybie jednej zmiennej |
| 5 | Przełączenie na „Jedna zmienna”, zmienna przed | Jedna krzywa jak przed zmianą; pole „Rozdzielone wykresy” nieaktywne bez grupującej |
| 6 | Zapis .omv, zamknięcie, otwarcie | Ten sam wykres i ten sam tryb |
| 7 | Stary plik .omv z wykresem gęstości | Otwiera się w trybie „Jedna zmienna” bez zmian |
