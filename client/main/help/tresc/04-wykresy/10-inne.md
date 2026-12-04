# Inne

Grupa **Wykresy → Inne**: wykresy specjalistyczne. Opcje tytułów, osi
i legendy: [Edycja wykresu](02-edycja-wykresu.md).

## Wykres Pareto

Pola: **Oś X** (kategorie, np. rodzaje usterek, przyczyny reklamacji),
**Liczebności (opcjonalne)**. Bez liczebności wysokość słupka to liczba
obserwacji w kategorii; z liczebnościami – suma wartości kolumny
w kategorii.

Słupki uporządkowane są malejąco. Linia przerywana przedstawia
skumulowaną liczebność, odczytywaną na prawej osi jako procent sumy:
$$P_k = 100\cdot\frac{\sum_{i=1}^{k} f_{(i)}}{\sum_{i=1}^{K} f_{(i)}},$$
gdzie $f_{(1)} \ge f_{(2)} \ge \dots \ge f_{(K)}$ – liczebności
uporządkowane malejąco, $K$ – liczba kategorii. Odczyt: kategorie do
punktu, w którym $P_k$ osiąga np. 80%, odpowiadają za 80% wszystkich
przypadków (zasada Pareto).

Opcja **Szerokość** określa szerokość słupków (domyślnie 0,6).

## Wykresy modułów dodatkowych

Moduły dodatkowe (np. jRISK, jSpace) dodają własne wykresy w swoich
analizach. Opis tych wykresów znajduje się w pomocy modułu; wspólne opcje
wyglądu (motyw, paleta, rozmiar, eksport) opisuje strona
[Edycja wykresu](02-edycja-wykresu.md).
