# Rozkład jakościowe

Grupa **Wykresy → Rozkład jakościowe**: liczebności i udziały kategorii
zmiennej jakościowej, także w podziale na grupy. Opcje tytułów, osi
i legendy: [Edycja wykresu](02-edycja-wykresu.md).

| Wykres | Dane | Zastosowanie |
|---|---|---|
| Wykres słupkowy | zmienna X i zmienna segmentów | udziały kategorii w grupach (słupki skumulowane lub obok siebie) |
| Wykres waflowy | jedna zmienna, opcjonalnie grupująca | udziały kategorii jako pola siatki |
| Mapa drzewa | jedna zmienna, opcjonalnie rozmiar i grupa | udziały jako prostokąty o polu proporcjonalnym do wielkości |
| Wykres mozaikowy | dwie zmienne jakościowe | tabela kontyngencji: szerokość i wysokość pól proporcjonalne do udziałów |

Wszystkie wykresy tej grupy przyjmują dane surowe (jeden wiersz = jedna
obserwacja) albo dane zliczone z kolumną w polu **Liczebności
(opcjonalne)**. Program nie zawiera wykresu kołowego: wykres słupkowy
skumulowany i waflowy przedstawiają udziały czytelniej.

## Wykres słupkowy (udziały)

Pola: **Zmienna X** (kategorie na osi), **Zmienna segmentów** (kategorie
w słupku, kolory), **Liczebności (opcjonalne)**.

| Opcja Wysokość słupków | Wykres |
|---|---|
| Proporcje w stosie (100%) (domyślnie) | każdy słupek ma wysokość 100%, segmenty – udziały kategorii w danej kategorii X |
| Proporcje | segmenty obok siebie, wysokość – udział |
| Liczebności | segmenty skumulowane, wysokość – liczba obserwacji |

Pozostałe opcje: **Szerokość słupka**, **Pokaż etykiety procentowe**
z **Położeniem etykiet** (Wewnątrz, Na zewnątrz), **Przerzuć osie**.
Słupki 100% porównują strukturę grup o różnej liczebności; słupki
liczebności pokazują także wielkość grup.

## Wykres waflowy

Pola: **Zmienna**, **Liczebności (opcjonalne)**, **Zmienna grupująca**
(osobny wafel dla każdej grupy). Siatka pól (domyślnie 10 × 10 = 100 pól);
liczba pól w kolorze kategorii odpowiada jej udziałowi w procentach
(zaokrąglonemu do całych pól).

| Opcja | Działanie |
|---|---|
| Wiersze | liczba wierszy siatki (domyślnie 10) |
| Pokaż etykiety procentowe | udziały w procentach; **Położenie etykiet**: W legendzie (domyślnie), Wewnątrz, Na zewnątrz |

## Mapa drzewa

Pola: **Zmienna** (kategorie), **Zmienna rozmiaru (opcjonalnie)**,
**Zmienna grupująca**. Prostokąty wypełniają cały obszar wykresu; pole
prostokąta jest proporcjonalne do liczebności kategorii albo do sumy
zmiennej rozmiaru. Ze zmienną grupującą prostokąty kategorii zagnieżdżone
są w prostokątach grup.

Opcje: **Pokaż etykiety** (domyślnie) z **Rozmiarem czcionki etykiety**,
**Pokaż wartości**. Mapa drzewa nadaje się do wielu kategorii o bardzo
różnej wielkości; porównanie pól jest mniej dokładne niż porównanie
długości słupków.

## Wykres mozaikowy

Pola: **Zmienna X**, **Zmienna Y**, **Liczebności (opcjonalne)**. Graficzna
tabela kontyngencji: szerokość kolumny jest proporcjonalna do udziału
kategorii X w całej próbie, a wysokość pola w kolumnie – do udziału
kategorii Y w tej kategorii X. Pole prostokąta odpowiada liczebności komórki
tabeli.

Przy niezależności zmiennych podziały w pionie są jednakowe we wszystkich
kolumnach; różne wysokości wskazują na związek zmiennych. Opcja **Pokaż
etykiety procentowe** dopisuje udziały w kolumnach. Test χ² niezależności:
[Częstości](../03-analizy/07-czestosci.md#tabela-kontyngencji).
