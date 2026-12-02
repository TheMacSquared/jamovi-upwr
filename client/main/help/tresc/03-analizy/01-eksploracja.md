# Eksploracja

Grupa **Analizy → Eksploracja**: statystyki opisowe, tabele liczności
i wykresy rozkładu.

## Wybór analizy

| Analiza | Zmienne | Wyniki |
|---|---|---|
| Zmienne ilościowe | ciągłe i dyskretne | miary położenia, rozproszenia, kształtu, kwantyle, testy normalności, wykresy |
| Zmienne jakościowe | nominalne i porządkowe | tabele liczności i procentów, wykresy słupkowe i mozaikowe |
| Szereg rozdzielczy | jedna ilościowa | podział na klasy, częstości, miary z danych pogrupowanych |

Oznaczenia: $x_1, \dots, x_n$ – obserwacje bez braków, $x_{(i)}$ – $i$-ta
wartość w kolejności rosnącej, $\bar{x}$ – średnia, $s$ – odchylenie
standardowe, $Me$ – mediana, $Q_1$, $Q_3$ – kwartyle.

## Zmienne ilościowe

**Analizy → Eksploracja → Zmienne ilościowe.** Pola: **Zmienne**, **Podziel
według** (statystyki osobno w grupach). **Układ tabeli**: zmienne
w wierszach (domyślnie) albo w kolumnach. Braki danych pomijane są osobno
dla każdej zmiennej.

### Kwantyle

Kwantyl rzędu $q$ wyznaczany jest interpolacją liniową (definicja typu 7,
domyślna w R): dla $h = (n-1)q + 1$

$$
Q(q) = x_{(\lfloor h \rfloor)} + (h - \lfloor h \rfloor)\left(x_{(\lfloor h \rfloor + 1)} - x_{(\lfloor h \rfloor)}\right)
$$

Mediana $= Q(0{,}5)$, kwartyle $Q_1 = Q(0{,}25)$, $Q_3 = Q(0{,}75)$.
Opcja **Percentyle** – wartości podane w polu **Percentyle (oddziel
średnikami)**, domyślnie 25;50;75. **Punkty podziału na równe grupy** –
kwantyle rzędów $1/g, 2/g, \dots$ dla **Liczby grup** $g$ (domyślnie 4).

### Miary położenia

| Opcja | Wzór |
|---|---|
| Średnia (domyślnie) | $\bar{x} = \dfrac{1}{n}\sum_i x_i$ |
| Mediana (domyślnie) | $Q(0{,}5)$ |
| Dominanta | wartość najczęstsza; brak, gdy każda wartość występuje raz; przy kilku równie częstych – najmniejsza |
| Suma | $\sum_i x_i$ |
| Średnia geometryczna | $\left(\prod_i x_i\right)^{1/n}$, tylko dla $x_i > 0$ |
| Średnia harmoniczna | $\dfrac{n}{\sum_i 1/x_i}$, tylko dla $x_i > 0$ |
| Średnia ucięta | średnia po odrzuceniu części $\gamma$ najmniejszych i $\gamma$ największych wartości |
| Średnia winsoryzowana | średnia po zastąpieniu tych wartości skrajnymi wartościami pozostawionymi |

$\gamma$ – opcja **Proporcja ucięcia** (domyślnie 0,1).

### Miary rozproszenia

| Opcja | Wzór |
|---|---|
| Wariancja | $s^2 = \dfrac{1}{n-1}\sum_i (x_i - \bar{x})^2$ |
| Odchylenie standardowe (domyślnie) | $s = \sqrt{s^2}$ |
| Minimum, Maksimum, Rozstęp | $x_{(1)}$, $x_{(n)}$, $R = x_{(n)} - x_{(1)}$ |
| Rozstęp ćwiartkowy (IQR) | $IQR = Q_3 - Q_1$ |
| Odchylenie przeciętne | $\dfrac{1}{n}\sum_i \lvert x_i - \bar{x} \rvert$ |
| Odchylenie medianowe (MAD) | $\operatorname{med}_i \lvert x_i - Me \rvert$ (bez stałej 1,4826) |
| Odchylenie ćwiartkowe | $Q = \dfrac{Q_3 - Q_1}{2}$ |
| Współczynnik zmienności V (%) | $V = \dfrac{s}{\bar{x}} \cdot 100\%$ |
| Współczynnik zmienności pozycyjny V_Q (%) | $V_Q = \dfrac{Q}{Me} \cdot 100\%$ |
| Typowy obszar zmienności | $\bar{x} - s < x_{\text{typ}} < \bar{x} + s$ |

### Miary kształtu

**Skośność** $G_1$ i **Kurtoza** $G_2$ (nadwyżkowa) z poprawką na próbę,
z błędami standardowymi (wzory jak w programach SPSS i jamovi):

$$
G_1 = \frac{\sqrt{n(n-1)}}{n-2}\cdot\frac{\frac{1}{n}\sum_i (x_i - \bar{x})^3}{\left[\frac{1}{n}\sum_i (x_i - \bar{x})^2\right]^{3/2}},
\qquad
SE_{G_1} = \sqrt{\frac{6n(n-1)}{(n-2)(n+1)(n+3)}}
$$

$$
G_2 = \frac{n(n+1)}{(n-1)(n-2)(n-3)}\cdot\frac{\sum_i (x_i - \bar{x})^4}{s^4} - \frac{3(n-1)^2}{(n-2)(n-3)},
\qquad
SE_{G_2} = \sqrt{\frac{4(n^2-1)\,SE_{G_1}^2}{(n-3)(n+5)}}
$$

$G_1$ wymaga $n \ge 3$, $G_2$ – $n \ge 4$.

| Opcja | Wzór |
|---|---|
| Skośność Pearsona | $\dfrac{3(\bar{x} - Me)}{s}$ |
| Skośność kwartylowa | $\dfrac{Q_3 + Q_1 - 2Me}{Q_3 - Q_1}$ (Bowleya) |

### Koncentracja

**Współczynnik Giniego** – dla wartości nieujemnych uporządkowanych rosnąco;
0 – równy rozkład, wartości bliskie 1 – pełna koncentracja:

$$
G = \frac{2\sum_{i=1}^{n} i\,x_{(i)}}{n\sum_{i=1}^{n} x_i} - \frac{n+1}{n}
$$

**Krzywa Lorenza** – skumulowany udział sumy wartości wobec skumulowanego
udziału jednostek; przekątna odpowiada równemu rozkładowi.

### Wartości skrajne

Po $m$ wartości najmniejszych i największych (opcja **Liczba wartości
skrajnych**, domyślnie 5) z numerem wiersza w arkuszu.

### Normalność

| Opcja | Metoda | Warunek |
|---|---|---|
| Shapiro-Wilk | statystyka $W$ (wzór w [Testy t](04-testy-t.md#normalnosc-shapiro-wilk)) | $3 \le n \le 5000$ |
| Lilliefors (K-S) | $D = \sup_x \lvert F_n(x) - \Phi((x - \bar{x})/s) \rvert$, p z przybliżenia Dallala-Wilkinsona | $n \ge 5$ |
| Anderson-Darling | $A^2 = -n - \dfrac{1}{n}\sum_{i=1}^{n}(2i-1)\left[\ln z_{(i)} + \ln(1 - z_{(n+1-i)})\right]$, $z_{(i)} = \Phi\left(\dfrac{x_{(i)} - \bar{x}}{s}\right)$; p z przybliżenia Stephensa | $n \ge 8$ |
| Wykres Q-Q | kwantyle zmiennej wobec kwantyli rozkładu normalnego | – |

$F_n$ – dystrybuanta empiryczna. Hipoteza zerowa wszystkich testów: rozkład
normalny (z parametrami szacowanymi z próby).

### Wykresy zmiennych ilościowych

- **Histogram** – 30 przedziałów; **Gęstość na histogramie** – jądrowy
  estymator gęstości,
- **Pudełkowy** – pudełko od $Q_1$ do $Q_3$, linia – mediana, wąsy do
  najdalszej obserwacji w odległości $1{,}5\,IQR$ od pudełka, punkty poza –
  obserwacje odstające; opcje **Zaznacz średnią** (domyślnie), **Skrzypce na
  pudełkowym**, **Punkty na pudełkowym**,
- **Dystrybuanta empiryczna (ECDF)** – $F_n(x) = \#\{x_i \le x\}/n$.

## Zmienne jakościowe

**Analizy → Eksploracja → Zmienne jakościowe.** Pola: **Zmienne**, **Podziel
według**, **Warstwy**. Kategorie w kolejności poziomów; braki pomijane
osobno dla każdej zmiennej.

| Opcja | Wzór |
|---|---|
| % w kolumnie (domyślnie) | $n_{ij} / n_{\cdot j}$ – rozkład zmiennej w każdej grupie |
| % w wierszu | $n_{ij} / n_{i\cdot}$ – rozkład grup w każdej kategorii |
| % ogółem | $n_{ij} / N$ (w warstwie – $N$ warstwy) |
| Liczności i procenty skumulowane | suma do danej kategorii włącznie (dla kategorii uporządkowanych) |
| Podsumowanie (domyślnie) | $N$, liczba kategorii z obserwacjami, dominanta (najliczniejsza kategoria; przy remisie pierwsza) i jej udział |

Wykresy: **Słupkowy** (liczności; grupy obok siebie, panel dla każdej
warstwy), **Mozaikowy** (szerokość kolumny proporcjonalna do udziału
kategorii, podział w pionie – udziały grup).

## Szereg rozdzielczy

**Analizy → Eksploracja → Szereg rozdzielczy.** Pole **Zmienna** (ilościowa).
Klasy są przedziałami lewostronnie domkniętymi $[a,\ b)$, ostatnia –
domkniętym $[a,\ b]$.

| Opcja Podział na klasy | Liczba klas $k$ i szerokość $h$ |
|---|---|
| Reguła Sturgesa (domyślnie) | $k = \lceil \log_2 n + 1 \rceil$, $h$ = rozstęp / $k$ |
| Liczba klas | $k$ z opcji **Liczba klas** (domyślnie 5) |
| Szerokość klasy | $h$ z opcji **Szerokość klasy**; 0 – rozstęp / $k$ Sturgesa zaokrąglony do 1; 2; 2,5 lub 5 × 10ⁿ |

**Początek pierwszej klasy**: minimum (domyślnie) albo wartość podana.

Tabela: granice klas, środek klasy $\dot{x}_i = (a + b)/2$, liczność $n_i$,
częstość $n_i/N$, liczności i częstości skumulowane.

### Statystyki z szeregu

Miary obliczone z danych pogrupowanych:

$$
\bar{x} = \frac{1}{N}\sum_i \dot{x}_i n_i, \qquad
s^2 = \frac{1}{N-1}\sum_i (\dot{x}_i - \bar{x})^2 n_i
$$

Dominanta interpolowana w klasie modalnej $D$ (o największej liczności,
dolna granica $x_0$):

$$
D_o = x_0 + h\,\frac{n_D - n_{D-1}}{(n_D - n_{D-1}) + (n_D - n_{D+1})}
$$

Mediana interpolowana w klasie zawierającej obserwację $N/2$
($\text{cum}_{-1}$ – liczność skumulowana klas poprzednich):

$$
Me = x_0 + h\,\frac{N/2 - \text{cum}_{-1}}{n_{Me}}
$$

Opcja **Porównaj z wartościami z danych** (domyślnie) – obok te same miary
obliczone z surowych obserwacji.

Wykresy: **Histogram klas** (domyślnie; wysokość słupka – liczność),
**Krzywa częstości skumulowanych** (punkty w górnych granicach klas).

## Literatura

- Anderson, T. W., Darling, D. A. (1954). A test of goodness of fit.
  *Journal of the American Statistical Association*, 49, 765–769.
- Dallal, G. E., Wilkinson, L. (1986). An analytic approximation to the
  distribution of Lilliefors’s test statistic for normality.
  *The American Statistician*, 40, 294–296.
- Hyndman, R. J., Fan, Y. (1996). Sample quantiles in statistical packages.
  *The American Statistician*, 50, 361–365.
- Joanes, D. N., Gill, C. A. (1998). Comparing measures of sample skewness and
  kurtosis. *Journal of the Royal Statistical Society D*, 47, 183–189.
- Lilliefors, H. W. (1967). On the Kolmogorov-Smirnov test for normality with
  mean and variance unknown. *Journal of the American Statistical
  Association*, 62, 399–402.
- Stephens, M. A. (1986). Tests based on EDF statistics. W: R. B. D’Agostino,
  M. A. Stephens (red.), *Goodness-of-Fit Techniques* (s. 97–193). New York:
  Marcel Dekker.
- Sturges, H. A. (1926). The choice of a class interval. *Journal of the
  American Statistical Association*, 21, 65–66.
