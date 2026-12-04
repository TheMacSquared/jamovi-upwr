# Zależności

Grupa **Wykresy → Zależności**: związek między dwiema lub więcej
zmiennymi. Opcje tytułów, osi i legendy:
[Edycja wykresu](02-edycja-wykresu.md). Miary związku i testy opisuje
strona [Regresja](../03-analizy/06-regresja.md).

| Wykres | Dane | Zastosowanie |
|---|---|---|
| Wykres rozrzutu | dwie zmienne ilościowe, opcjonalnie grupa | kształt i siła związku, obserwacje odstające |
| Wykres bąbelkowy | dwie zmienne ilościowe i zmienna rozmiaru | trzecia zmienna jako pole punktu |
| Mapa ciepła | dwie zmienne kategorialne, opcjonalnie zmienna wartości | liczebności lub średnie w komórkach tabeli |
| Korelogram | kilka zmiennych ilościowych | macierz współczynników korelacji |
| Wykres heksagonalny | dwie zmienne ilościowe, duża liczba obserwacji | zagęszczenie punktów |

## Wykres rozrzutu

Pola: **Oś X**, **Oś Y**, **Zmienna grupująca** (kolory punktów
i osobne linie dla grup).

| Opcja | Działanie |
|---|---|
| Rozmiar punktu | domyślnie 2 |
| Przerzuć osie | zamiana osi X i Y |
| Pokaż linię | dopasowana linia trendu |
| Metoda | **Liniowa** albo **Wygładzona** |
| Przedział ufności | pasmo 95% przedziału ufności wokół linii (domyślnie włączone) |

Metoda **Liniowa** rysuje prostą regresji metodą najmniejszych kwadratów
$$\hat{y} = b_0 + b_1 x,\qquad b_1 = \frac{\sum (x_i - \bar{x})(y_i - \bar{y})}{\sum (x_i - \bar{x})^2},\qquad b_0 = \bar{y} - b_1\bar{x}.$$
Metoda **Wygładzona** (LOESS) dopasowuje w otoczeniu każdego punktu
lokalną regresję kwadratową z wagami malejącymi wraz z odległością;
otoczenie obejmuje 75% obserwacji. Linia wygładzona pokazuje związki
nieliniowe bez zakładania postaci funkcji.

Pasmo ufności dotyczy położenia linii (średniej wartości $y$ przy danym
$x$), a nie pojedynczych obserwacji. Dla regresji liniowej:
$$\hat{y}(x) \pm t_{0{,}975,\;n-2}\; s_e \sqrt{\frac{1}{n} + \frac{(x - \bar{x})^2}{\sum (x_i - \bar{x})^2}},$$
gdzie $s_e$ – błąd standardowy reszt.

## Wykres bąbelkowy

Pola: **Zmienna X**, **Zmienna Y**, **Zmienna rozmiaru**, **Zmienna
grupująca** (kolory). Pole bąbelka jest proporcjonalne do wartości
zmiennej rozmiaru (promień proporcjonalny do $\sqrt{\text{wartość}}$).
Program pomija wartości niedodatnie zmiennej rozmiaru i informuje o tym
pod wykresem.

| Opcja | Działanie |
|---|---|
| Maksymalny rozmiar bąbelka | rozmiar największego bąbelka (domyślnie 12) |
| Przezroczystość punktów | domyślnie 0,6; nakładające się bąbelki pozostają widoczne |

## Mapa ciepła

Pola: **Zmienna X**, **Zmienna Y** (kategorie wierszy i kolumn),
**Zmienna wartości (opcjonalna)**. Bez zmiennej wartości kolor komórki
oznacza liczbę obserwacji z daną kombinacją kategorii (tabela
kontyngencji); ze zmienną wartości – jej podsumowanie w komórce wybrane
w opcji **Podsumowanie**: **Średnia** (domyślnie), **Suma**, **Mediana**.
Skala barw jest ciągła; legenda przedstawia pasek barw.

| Opcja | Działanie |
|---|---|
| Pokaż wartości w komórkach | wartości liczbowe w komórkach |
| Miejsca dziesiętne | liczba miejsc po przecinku (domyślnie 1) |

## Korelogram

Pole: **Zmienne** (co najmniej 2). Każda komórka macierzy to
współczynnik korelacji pary zmiennych, obliczony z obserwacji
kompletnych w tej parze (usuwanie braków parami). Kolor: skala
rozbieżna od $-1$ do $1$, z bielą przy 0.

| Opcja | Działanie |
|---|---|
| Metoda korelacji | **Pearsona** (domyślnie) – związek liniowy; **Spearmana** – korelacja rang, związek monotoniczny |
| Macierz | **Dolny trójkąt** (domyślnie) – każda para raz; **Pełna macierz** |
| Pokaż współczynniki | wartości $r$ w komórkach (domyślnie włączone) |
| Miejsca dziesiętne | domyślnie 2 |

Korelogram nie podaje istotności; wartości $p$ i przedziały ufności
podaje analiza [Korelacja](../03-analizy/06-regresja.md#korelacja).

## Wykres heksagonalny

W menu: **Hexbin Plot**. Pola: **Oś X**, **Oś Y**. Płaszczyzna dzielona
jest na sześciokąty; kolor sześciokąta oznacza liczbę obserwacji, które
w nim leżą. Opcja **Number of bins** określa liczbę sześciokątów wzdłuż każdej
osi (domyślnie 30); mniejsza wartość daje większe sześciokąty. Wykres
zastępuje wykres rozrzutu przy tysiącach obserwacji, gdy punkty
nakładają się na siebie.
