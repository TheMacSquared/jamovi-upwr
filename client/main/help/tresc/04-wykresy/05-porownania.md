# Porównania

Grupa **Wykresy → Porównania**: rozkład zmiennej ilościowej w kilku
grupach albo rozkłady kilku zmiennych na wspólnej osi. Opcje tytułów, osi
i legendy: [Edycja wykresu](02-edycja-wykresu.md).

| Wykres | Dane | Zastosowanie |
|---|---|---|
| Wykres pudełkowy | zmienna ilościowa i do dwóch zmiennych grupujących | mediana, kwartyle i obserwacje odstające w grupach |
| Wykres skrzypcowy | jak wyżej | kształt rozkładu (gęstość) w grupach |
| Wykres punktowy grup | zmienna ilościowa i zmienna grupująca | wszystkie obserwacje oraz średnia z przedziałem ufności |

Wszystkie trzy wykresy mają opcję **Format danych**: **Jedna zmienna**
(zmienna ilościowa i zmienne grupujące) albo **Kilka zmiennych** (każda
zmienna z listy **Zmienne** jako osobna pozycja na osi, opcjonalnie
z jedną **Zmienną grupującą**); opis w sekcji
[Format danych: kilka zmiennych](02-edycja-wykresu.md#format-danych-kilka-zmiennych).
Opcja **Przerzuć osie** układa grupy na osi pionowej.

## Wykres pudełkowy

Pola: **Zmienna**, **Zmienna grupująca 1** (pozycje na osi), **Zmienna
grupująca 2** (pudełka obok siebie w kolorach, z legendą).

Elementy pudełka:

- linia w środku: mediana;
- krawędzie pudełka: pierwszy i trzeci kwartyl $Q_1$, $Q_3$; wysokość
  pudełka to rozstęp ćwiartkowy $\mathrm{IQR} = Q_3 - Q_1$;
- wąsy: od krawędzi pudełka do najbardziej skrajnej obserwacji leżącej
  w przedziale
  $$\left[\,Q_1 - 1{,}5\cdot\mathrm{IQR};\; Q_3 + 1{,}5\cdot\mathrm{IQR}\,\right];$$
- punkty poza wąsami: obserwacje odstające.

| Opcja | Działanie |
|---|---|
| Wycięcie | wcięcie wokół mediany o szerokości $\pm 1{,}58\cdot\mathrm{IQR}/\sqrt{n}$; niezachodzące na siebie wcięcia dwóch pudełek wskazują na różnicę median |
| Szerokość | szerokość pudełka (domyślnie 0,5) |
| Pokaż przypadki odstające | punkty poza wąsami (domyślnie włączone) |
| Średnia | znacznik średniej arytmetycznej w pudełku |

Statystyki pudełka odpowiadają tabeli statystyk opisowych w
[Eksploracji](../03-analizy/01-eksploracja.md).

## Wykres skrzypcowy

Pola jak w wykresie pudełkowym. Kontur „skrzypiec” to oszacowanie
jądrowe gęstości rozkładu (jądro gaussowskie, szerokość pasma jak
w [wykresie gęstości](03-rozklad-ilosciowe.md#wykres-gestosci) przy
korekcie 1), odbite symetrycznie względem osi grupy. Szerokość skrzypiec
w danym punkcie jest proporcjonalna do gęstości.

| Opcja | Działanie |
|---|---|
| Przytnij ogony | kontur kończy się na najmniejszej i największej obserwacji; bez tej opcji gęstość jest rysowana poza zakresem danych |
| Przezroczystość skrzypiec | od 0 (przezroczyste) do 1 (pełne wypełnienie); domyślnie 0,8 |
| Pokaż pudełko wewnątrz | wąskie pudełko (mediana, kwartyle) wewnątrz skrzypiec; domyślnie włączone |
| Szerokość pudełka | szerokość wewnętrznego pudełka (domyślnie 0,15) |
| Pokaż punkty danych | obserwacje nałożone na skrzypce |
| Układ punktów | **Rozrzut losowy** – punkty przesunięte losowo w poprzek osi; **Rój (beeswarm)** – punkty ułożone bez nakładania się, szerokość roju odwzorowuje zagęszczenie obserwacji |
| Szerokość rozrzutu (jitter) | maksymalne przesunięcie punktów przy rozrzucie losowym (domyślnie 0,1) |
| Przezroczystość punktów | domyślnie 0,4 |

## Wykres punktowy grup

Pola: **Zmienna**, **Zmienna grupująca**. Wykres przedstawia każdą
obserwację jako punkt oraz średnią grupy ze słupkami błędów.

| Opcja | Działanie |
|---|---|
| Układ punktów | **Rozrzut losowy** albo **Rój (beeswarm)**, jak w wykresie skrzypcowym |
| Szerokość rozrzutu (jitter) | domyślnie 0,15 |
| Rozmiar punktu, Przezroczystość punktów | domyślnie 2 i 0,5 |
| Pokaż średnią | znacznik średniej grupy (domyślnie włączone) |
| Słupki błędów | **Przedział ufności** (domyślnie), **Błąd standardowy**, **Odchylenie standardowe**, **Żadne** |
| Przedział | poziom ufności w procentach (domyślnie 95) |

Długość słupka błędu (w każdą stronę od średniej $\bar{x}$) w grupie
o liczebności $n$ i odchyleniu standardowym $s$:

| Słupki błędów | Połowa długości |
|---|---|
| Odchylenie standardowe | $s$ |
| Błąd standardowy | $\mathrm{SE} = s/\sqrt{n}$ |
| Przedział ufności | $t_{1-\alpha/2,\;n-1}\cdot\mathrm{SE}$, gdzie $1-\alpha$ to poziom z pola **Przedział** |

Słupki błędu standardowego i przedziału ufności opisują niepewność
średniej; słupki odchylenia standardowego opisują rozproszenie
obserwacji. Podpis wykresu powinien wskazywać rodzaj słupków.
