# Częstości

Grupa **Analizy → Częstości**: analiza zmiennych jakościowych, porównanie
liczności z oczekiwanymi, związek między dwiema zmiennymi, zmiana cechy
jakościowej w pomiarach powtarzanych.

## Wybór analizy

| Analiza | Dane | Test główny | Wielkość efektu |
|---|---|---|---|
| Jedna zmienna | jedna zmienna jakościowa | χ² zgodności; dla 2 kategorii oraz dla jednej kategorii wobec reszty dokładny test dwumianowy | w Cohena; h Cohena dla jednej kategorii |
| Tabela kontyngencji | dwie zmienne jakościowe | χ² niezależności | V Craméra |
| Próby zależne | ta sama cecha w 2 lub więcej pomiarach | McNemara (2 pomiary), Q Cochrana (3 i więcej) | OR par niezgodnych |

Dane wejściowe: dane surowe (jeden wiersz = jedna obserwacja) albo dane
zliczone z kolumną liczności w polu **Liczności (opcjonalnie)**.
Obserwacje z brakiem danych są pomijane.

Oznaczenia: $O$ – liczność obserwowana, $E$ – liczność oczekiwana przy
hipotezie zerowej, $N$ – liczba obserwacji, $k$ – liczba kategorii.

## Jedna zmienna

**Analizy → Częstości → Jedna zmienna.** Pola: **Zmienna**, **Liczności
(opcjonalnie)**. Przełącznik trybu nad opcjami pokazuje tylko pola
wybranego trybu:

- **Cały rozkład** (domyślnie) – porównanie liczności wszystkich kategorii
  z oczekiwanymi. **Proporcje oczekiwane** – wagi kategorii
  (domyślnie równe), normalizowane do sumy 1; $E_j = N\pi_j$.
- **Jedna kategoria vs reszta** – wybrana kategoria wobec wszystkich
  pozostałych łącznie, z wpisaną wartością hipotezy $p_0$ (opis niżej).

### Udział jednej kategorii (kategoria vs reszta)

Pola: **Kategoria** (domyślnie pierwsza) i **Wartość p₀** (od 0 do 1, bez
końców; domyślnie 0,5); pod przełącznikiem **Hipoteza alternatywna**. Pozostałe kategorie
są łączone w jedną, więc tryb działa dla dowolnej liczby kategorii.
$x$ – liczność wybranej kategorii, $\hat{p} = x/N$.

Test domyślny: dokładny test dwumianowy, $x \sim \operatorname{Bin}(N,\ p_0)$
(`stats::binom.test()`). Opcja **Test z dla proporcji** (Zaawansowane)
dodaje test z przybliżeniem normalnym:

$$
z = \frac{\hat{p} - p_0}{\sqrt{p_0(1 - p_0)/N}}
$$

Tabela **Proporcja** podaje $x$, $N$, $\hat{p}$ i $p_0$. Opcja **Przedział
ufności dla p** (Zaawansowane) dodaje przedział Cloppera-Pearsona (dokładny,
zgodny z testem dwumianowym), a z testem z także przedział Wilsona; poziom
ufności domyślnie 95%. Przy hipotezie jednostronnej przedział jest
jednostronny.

Wielkość efektu – h Cohena i różnica $\hat{p} - p_0$:

$$
h = 2\arcsin\sqrt{\hat{p}} - 2\arcsin\sqrt{p_0}
$$

Progi Cohena dla $\lvert h \rvert$: 0,2 – mały, 0,5 – średni, 0,8 – duży.
Wykres pokazuje $\hat{p}$ i linię $p_0$ (z włączonym przedziałem ufności także przedział).
Opcje **Dokładny test wielomianowy** i **Reszty standaryzowane** dotyczą
tylko trybu **Cały rozkład** (przy jednej kategorii dublowałyby test
dwumianowy), więc w tym trybie są nieaktywne.

### Test χ² zgodności

Dla $k \ge 3$ kategorii:

$$
\chi^2 = \sum_{j=1}^{k} \frac{(O_j - E_j)^2}{E_j}, \qquad df = k - 1
$$

Funkcja R: `stats::chisq.test(x, p = π)`.

### Dokładny test dwumianowy

W trybie **Cały rozkład** dla $k = 2$ kategorii – test domyślny. Statystyka:
liczność pierwszej kategorii $O_1$, $O_1 \sim \operatorname{Bin}(N,\ \pi_0)$, $\pi_0$ – proporcja
oczekiwana pierwszej kategorii. Opcja **Hipoteza alternatywna**: udział
różny od $\pi_0$ (domyślnie), większy, mniejszy. Funkcja R:
`stats::binom.test()`.

Opcja **Poprawka ciągłości (2 kategorie)** dodaje χ² z poprawką Yatesa:

$$
\chi^2_Y = \sum_{j=1}^{2} \frac{\left(\max(0,\ \lvert O_j - E_j \rvert - 0{,}5)\right)^2}{E_j},
\qquad df = 1
$$

### Dokładny test wielomianowy

Opcja **Dokładny test wielomianowy (małe N)**. Wartość p to suma
prawdopodobieństw (z rozkładu wielomianowego) wszystkich układów liczności
o sumie $N$, które nie są bardziej prawdopodobne niż układ obserwowany.
Wykonalny dla małych $N$ i niewielu kategorii.

### Wielkość efektu – w Cohena

$$
w = \sqrt{\frac{\chi^2}{N}} = \sqrt{\sum_j \frac{(O_j - E_j)^2}{E_j N}}
$$

Progi Cohena: 0,1 – słaby, 0,3 – umiarkowany, 0,5 – silny.

### Reszty standaryzowane w teście zgodności

Opcja **Reszty standaryzowane**; w przybliżeniu $N(0, 1)$,
$\lvert z \rvert > 1{,}96$ wskazuje kategorie odbiegające od oczekiwań:

$$
z_j = \frac{O_j - E_j}{\sqrt{E_j(1 - \pi_j)}}
$$

Pozostałe opcje: **Liczebności oczekiwane**, wykres **Obserwowane
i oczekiwane**.

## Tabela kontyngencji

**Analizy → Częstości → Tabela kontyngencji.** Pola: **Wiersze**, **Kolumny**,
**Liczności (opcjonalnie)**, **Warstwy** (osobna tabela dla każdego poziomu).
Tabela ma $r$ wierszy i $c$ kolumn; $n_{i\cdot}$, $n_{\cdot j}$ – sumy
brzegowe. Liczności oczekiwane przy niezależności:

$$
E_{ij} = \frac{n_{i\cdot}\, n_{\cdot j}}{N}
$$

### Test χ² niezależności

Opcja **χ² niezależności** (domyślnie):

$$
\chi^2 = \sum_{i,j} \frac{(O_{ij} - E_{ij})^2}{E_{ij}}, \qquad df = (r-1)(c-1)
$$

Warunek stosowalności sprawdzany automatycznie: w tabeli 2×2 wszystkie
$E_{ij} \ge 5$; w większych tabelach wszystkie $E_{ij} \ge 1$ i najwyżej 20%
komórek z $E_{ij} < 5$. Niespełniony warunek – ostrzeżenie nad wynikami.

| Opcja | Wzór lub metoda |
|---|---|
| Poprawka ciągłości (2×2) | Yatesa: $\sum (\lvert O - E \rvert - 0{,}5)^2 / E$ |
| Iloraz wiarygodności (G²) | $G^2 = 2\sum_{i,j} O_{ij}\ln(O_{ij}/E_{ij})$, df jak w χ² |
| Dokładny test Fishera | p z rozkładu hipergeometrycznego przy ustalonych brzegach; dla tabel większych niż 2×2 – uogólnienie Freemana-Haltona |

Funkcje R: `stats::chisq.test()`, `stats::fisher.test()`.

### V Craméra

Opcja **Wielkość efektu (V Craméra)** (domyślnie):

$$
V = \sqrt{\frac{\chi^2}{N\,(\min(r, c) - 1)}}
$$

Progi interpretacji zależą od $\min(r, c) - 1$ (progi Cohena podzielone
przez $\sqrt{\min(r, c) - 1}$). **Przedział ufności dla V** – z niecentralnego
rozkładu χ²: granice $\lambda_L$, $\lambda_U$ parametru niecentralności
spełniają $P(\chi^2_{df,\lambda} \le \chi^2_{\text{obs}}) = 1 - \alpha/2$
oraz $\alpha/2$, a następnie

$$
V_{L,U} = \sqrt{\frac{\lambda_{L,U}}{N\,(\min(r, c) - 1)}}
$$

### Reszty standaryzowane w tabeli

Skorygowane reszty Habermana, w przybliżeniu $N(0, 1)$;
$\lvert z \rvert > 1{,}96$ wskazuje komórki decydujące o zależności:

$$
z_{ij} = \frac{O_{ij} - E_{ij}}{\sqrt{E_{ij}\,(1 - n_{i\cdot}/N)(1 - n_{\cdot j}/N)}}
$$

### Porównania par wierszy (Holm)

Dla każdej pary wierszy test χ² na podtabeli $2 \times c$; wartości p
skorygowane metodą Holma. Wymagane co najmniej 3 wiersze.

### Miary dla tabeli 2×2

Tabela z komórkami $a, b$ (pierwszy wiersz) i $c, d$ (drugi wiersz).
Opcja **Porównuj**: wiersze (domyślnie) albo kolumny.
$\hat{p}_1 = a/(a+b)$, $\hat{p}_2 = c/(c+d)$; przedziały ufności metodą Walda:

| Opcja | Oszacowanie | Błąd standardowy |
|---|---|---|
| Iloraz szans (OR) | $OR = \dfrac{ad}{bc}$ | $SE(\ln OR) = \sqrt{\dfrac1a + \dfrac1b + \dfrac1c + \dfrac1d}$ |
| Ryzyko względne (RR) | $RR = \hat{p}_1/\hat{p}_2$ | $SE(\ln RR) = \sqrt{\dfrac1a - \dfrac1{a+b} + \dfrac1c - \dfrac1{c+d}}$ |
| Różnica proporcji | $\hat{p}_1 - \hat{p}_2$ | $\sqrt{\dfrac{\hat{p}_1(1-\hat{p}_1)}{a+b} + \dfrac{\hat{p}_2(1-\hat{p}_2)}{c+d}}$ |

Przedział dla OR i RR: $\exp(\ln OR \pm z_{1-\alpha/2} SE)$. Przy zerowej
komórce przedział OR lub RR nie jest wyznaczany. Kierunek miar zależy
od kolejności poziomów: zamiana kolejności grup daje odwrotności OR i RR.

### Zmienne porządkowe

Kategorie uporządkowane według kolejności poziomów. $C$, $D$ – liczby par
obserwacji zgodnych i niezgodnych, $T_r$, $T_c$ – liczby par wiązanych
w wierszach i w kolumnach, $n_0 = N(N-1)/2$:

$$
\gamma = \frac{C - D}{C + D}, \qquad
\tau_b = \frac{C - D}{\sqrt{(n_0 - T_r)(n_0 - T_c)}}
$$

**Test trendu (Cochran-Armitage)** – tabela $2 \times k$ (lub $k \times 2$),
$k \ge 3$; kategoriom przypisuje się wartości $s_j = 1, \dots, k$;
$x_j$ – liczba „sukcesów” w kategorii $j$, $\bar{p} = \sum x_j / N$,
$\bar{s} = \sum n_j s_j / N$:

$$
z = \frac{\sum_j x_j (s_j - \bar{s})}{\sqrt{\bar{p}(1-\bar{p})\sum_j n_j (s_j - \bar{s})^2}}
$$

Wartość p dwustronna z rozkładu normalnego.

### Opcje prezentacji

**Procenty**: wierszami (domyślnie), kolumnami, od ogółu, brak.
**Liczebności oczekiwane**. **Wykres**: słupkowy, mozaikowy, brak (domyślnie).

## Próby zależne

**Analizy → Częstości → Próby zależne.** Cecha jakościowa mierzona
kilkakrotnie na tych samych jednostkach (np. przed i po szkoleniu); jeden
wiersz arkusza = jedna jednostka. Pola: **Pomiary** (2 lub więcej zmiennych),
**Liczności (opcjonalnie, 2 pomiary)**, **Kategoria „wystąpiło”** (domyślnie
druga). Przykładowe dane: zbiór **Szkolenie gospodarstw (przed-po)**
w Bibliotece.

### Test McNemara

Dwa pomiary. Tabela par: $b$ i $c$ – liczby par niezgodnych (zmiana
w jednym i w drugim kierunku):

$$
\chi^2 = \frac{(\lvert b - c \rvert - k)^2}{b + c}, \qquad df = 1
$$

$k = 0$, a z opcją **Poprawka ciągłości** $k = 1$. Warunek stosowalności
($b + c \ge 25$) sprawdzany automatycznie. Opcja **Dokładny test
(dwumianowy na parach)**: $b \sim \operatorname{Bin}(b + c,\ 1/2)$, p dwustronne.

Wielkość efektu – iloraz szans par niezgodnych, 1 = brak zmiany:

$$
OR = \frac{b}{c}, \qquad
\exp\left(\ln OR \pm z_{1-\alpha/2}\sqrt{\frac1b + \frac1c}\right)
$$

### Test Q Cochrana

Trzy i więcej pomiarów; wartości kodowane 0/1 (1 = „wystąpiło”). $G_j$ –
liczba wystąpień w pomiarze $j$, $L_i$ – liczba wystąpień u jednostki $i$,
$k$ – liczba pomiarów:

$$
Q = \frac{(k-1)\left[k\sum_j G_j^2 - \left(\sum_j G_j\right)^2\right]}
{k\sum_i L_i - \sum_i L_i^2}, \qquad df = k - 1
$$

Opcja **Porównania par pomiarów (Holm)** – test McNemara i OR par
niezgodnych dla każdej pary pomiarów, wartości p skorygowane metodą Holma.

### Opcje prezentacji prób zależnych

**Tabela par** (domyślnie; przekątna – pary zgodne), **Udziały w pomiarach**
(domyślnie) – udział kategorii „wystąpiło” w każdym pomiarze, wykres
**Udziały w pomiarach (słupki)**.

## Literatura

- Agresti, A. (2013). *Categorical Data Analysis* (wyd. 3). Hoboken: Wiley.
- Armitage, P. (1955). Tests for linear trends in proportions and frequencies.
  *Biometrics*, 11, 375–386.
- Clopper, C. J., Pearson, E. S. (1934). The use of confidence or fiducial
  limits illustrated in the case of the binomial. *Biometrika*, 26, 404–413.
- Cochran, W. G. (1950). The comparison of percentages in matched samples.
  *Biometrika*, 37, 256–266.
- Cohen, J. (1988). *Statistical Power Analysis for the Behavioral Sciences*
  (wyd. 2). Hillsdale: Lawrence Erlbaum.
- Cramér, H. (1946). *Mathematical Methods of Statistics*. Princeton:
  Princeton University Press.
- Freeman, G. H., Halton, J. H. (1951). Note on an exact treatment of
  contingency, goodness of fit and other problems of significance.
  *Biometrika*, 38, 141–149.
- Haberman, S. J. (1973). The analysis of residuals in cross-classified tables.
  *Biometrics*, 29, 205–220.
- McNemar, Q. (1947). Note on the sampling error of the difference between
  correlated proportions or percentages. *Psychometrika*, 12, 153–157.
- Wilson, E. B. (1927). Probable inference, the law of succession, and
  statistical inference. *Journal of the American Statistical Association*,
  22, 209–212.
