# Rozkład ilościowe

Grupa **Wykresy → Rozkład ilościowe**: kształt rozkładu jednej zmiennej
ilościowej – położenie, rozproszenie, skośność, wartości odstające.
Zmienna grupująca (opcjonalna) rysuje rozkłady grup na jednym wykresie.
Opcje tytułów, osi i legendy: [Edycja wykresu](02-edycja-wykresu.md).

| Wykres | Dane | Zastosowanie |
|---|---|---|
| Histogram | zmienna ciągła | liczebności w przedziałach wartości |
| Wykres słupkowy (zmienna dyskretna) | zmienna o wartościach całkowitych (np. liczba dzieci) | liczebność każdej wartości |
| Wykres gęstości | zmienna ciągła, także kilka zmiennych | wygładzony kształt rozkładu, porównanie grup |
| Wykres Q-Q | zmienna ciągła | zgodność z rozkładem normalnym |
| Wykres chmurowy (raincloud) | zmienna ciągła, także kilka zmiennych | gęstość, pudełko i pojedyncze obserwacje razem |

## Histogram

Pola: **Zmienna**, **Zmienna grupująca**. Oś X podzielona jest na przedziały
równej szerokości; wysokość słupka to liczba obserwacji w przedziale.

| Opcja | Działanie |
|---|---|
| Pokaż słupki (domyślnie) | słupki histogramu; **Widoczność słupka** – nieprzezroczystość od 0 do 1 |
| Szerokość słupka: Automatyczny (domyślnie) | szerokość z reguły Freedmana-Diaconisa, zaokrąglona |
| Szerokość słupka: Ręcznie | **Szerokość słupka** i **Początek przedziałów** (granica, od której liczone są przedziały) |
| Pokaż linię | wielobok liczebności (łamana łącząca środki przedziałów); **Rozmiar linii** |
| Pokaż gęstości | krzywa gęstości jądrowej przeskalowana do liczebności; **Przezroczystość gęstości**, **Rozmiar linii** |
| Rozdzielone wykresy (facet) | osobny panel dla każdej grupy zamiast nakładania |
| Przerzuć osie | słupki poziome |

Szerokość automatyczna (reguła Freedmana-Diaconisa):

$$
h = \frac{2\,IQR}{\sqrt[3]{n}}
$$

zaokrąglona do najbliższej wartości $1;\ 2;\ 2{,}5;\ 5 \times 10^k$.
Przy $IQR = 0$ stosowana jest reguła Scotta $h = 3{,}5\,s/\sqrt[3]{n}$.
Kształt histogramu zależy od szerokości przedziałów; przy małej liczbie
obserwacji szerokie przedziały ukrywają szczegóły, a wąskie – tworzą
przypadkowe nierówności.

## Wykres słupkowy (zmienna dyskretna)

Pola: **Zmienna** (wartości liczbowe całkowite), **Zmienna grupująca**.
Każda wartość zmiennej ma własny słupek; wartości niewystępujące w danych
mają słupek zerowy, więc odstępy między wartościami są zachowane (w
odróżnieniu od histogramu, który łączy wartości w przedziały).

| Opcja | Działanie |
|---|---|
| Wysokość słupków | **Liczebności** (domyślnie) albo **Proporcje** (udział w całej próbie lub w grupie) |
| Kształt | **Słupki** (domyślnie) albo **Prążki** (pionowa linia z punktem – czytelna przy wielu wartościach) |
| Osobne panele dla grup | osobny panel dla każdej grupy |
| Przerzuć osie | słupki poziome |

## Wykres gęstości

Pola: **Zmienna** i **Zmienna grupująca** albo – przy **Format danych:
Kilka zmiennych** – **Zmienne**. Krzywa jest jądrowym estymatorem gęstości
(jądro gaussowskie $K$):

$$
\hat{f}(x) = \frac{1}{nh}\sum_{i=1}^{n} K\left(\frac{x - x_i}{h}\right),
\qquad h = c \cdot 0{,}9\,\min\left(s,\ \frac{IQR}{1{,}34}\right) n^{-1/5}
$$

$c$ – opcja **Korekta szerokości pasma** (domyślnie 1). Wartość mniejsza
od 1 daje krzywą bardziej szczegółową, większa – bardziej wygładzoną. Pole
pod krzywą wynosi 1, więc grupy o różnej liczebności mają porównywalną
skalę.

Pozostałe opcje: **Przezroczystość gęstości** (nakładające się grupy),
**Rozmiar linii**, **Rozdzielone wykresy (facet)**, **Przerzuć osie**.

## Wykres Q-Q

Pola: **Zmienna**, **Zmienna grupująca**. Punkty: uporządkowane wartości
zmiennej wobec kwantyli teoretycznych standardowego rozkładu normalnego.
Punkty bliskie prostej odniesienia wskazują na rozkład zbliżony do
normalnego; łuk – na skośność, odchylenia na obu końcach w przeciwnych
kierunkach – na grube lub cienkie ogony.

| Opcja | Działanie |
|---|---|
| Standaryzuj dane (domyślnie) | $z_i = (x_i - \bar{x})/s$ (w każdej grupie osobno); linia odniesienia jest wtedy bliska prostej $y = x$ |
| Pokaż linię odniesienia (domyślnie) | prosta przez punkty kwartyli $Q_1$ i $Q_3$ |
| Rozmiar punktu, Przezroczystość punktów | wygląd punktów |
| Rozdzielone wykresy (facet) | osobny panel dla każdej grupy |

Test normalności z wartością p: **Analizy → Eksploracja → Zmienne
ilościowe** ([Eksploracja](../03-analizy/01-eksploracja.md#normalnosc)).

## Wykres chmurowy (raincloud)

Pola: **Zmienna** i **Zmienna grupująca** albo **Zmienne** (format **Kilka
zmiennych**). Wykres łączy trzy warstwy: „chmurę” – połówkę krzywej gęstości,
wykres pudełkowy i pojedyncze obserwacje („deszcz”).

| Opcja | Działanie |
|---|---|
| Szerokość chmury | skala krzywej gęstości (domyślnie 1) |
| Pokaż wykres pudełkowy (domyślnie) | pudełko od $Q_1$ do $Q_3$ z medianą; **Szerokość pudełka** |
| Pokaż punkty danych (domyślnie) | obserwacje; **Rozmiar punktu**, **Przezroczystość punktów** |
| Układ punktów | **Rozrzut losowy** (przesunięcie w bok o losową wartość; **Szerokość rozrzutu (jitter)**), **Stosy** (punkty o zbliżonych wartościach ułożone obok siebie), **Rój (beeswarm)** (punkty rozsunięte tak, aby się nie nakładały) |
| Przerzuć osie (domyślnie włączona) | układ poziomy: wartości na osi poziomej |
| Wyklucz przypadki listwise | w formacie **Kilka zmiennych** – tylko wiersze kompletne |

Wykres chmurowy pokazuje jednocześnie kształt rozkładu, kwartyle i liczbę
obserwacji – zastępuje histogram i wykres pudełkowy.
