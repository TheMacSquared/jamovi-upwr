# ANOVA

Grupa **Analizy → ANOVA**: porównanie średnich więcej niż dwóch grup,
wpływ kilku czynników i ich interakcji, pomiary powtarzane.

## Wybór analizy

| Analiza | Układ danych | Test parametryczny | Odpowiednik nieparametryczny |
|---|---|---|---|
| ANOVA | grupy niezależne | F (model liniowy), F Welcha | Kruskala-Wallisa (1 czynnik), ART (kilka czynników) |
| ANOVA powtórzonych pomiarów | te same jednostki w kilku warunkach | F z warstwami błędu | Friedmana (1 czynnik powtarzany), ART |

Oznaczenia: $k$ – liczba grup (poziomów czynnika), $n_j$ – liczebność
grupy $j$, $N = \sum_j n_j$, $\bar{x}_j$ i $s_j^2$ – średnia i wariancja
w grupie $j$, $\bar{x}$ – średnia ogólna, SS – suma kwadratów,
df – liczba stopni swobody, $MS = SS/df$ – średni kwadrat.

## ANOVA

**Analizy → ANOVA → ANOVA.** Pola:

- **Zmienna zależna** – zmienna ilościowa,
- **Czynniki** – zmienne grupujące,
- **Czynniki blokujące (addytywne)** – czynniki bez interakcji z pozostałymi
  (np. bloki w doświadczeniu),
- **Kowarianty** – zmienne ilościowe (analiza kowariancji, ANCOVA).

Wiersze z brakiem danych w którejkolwiek z tych zmiennych są pomijane.

| Opcja | Metoda | Wynik |
|---|---|---|
| (zawsze) | model liniowy, test F | tabela ANOVA: SS, df, MS, F, p |
| Interakcje między czynnikami (domyślnie) | model z pełnymi interakcjami czynników | wiersze interakcji w tabeli |
| Sumy kwadratów: Typ III (domyślnie), Typ II, Typ I | sposób rozkładu sum kwadratów | – |
| Nierówne wariancje (Welch) | F Welcha (1 czynnik), Welcha-Jamesa (kilka czynników) | tabela F, df₁, df₂, p |
| Nieparametrycznie (rangi) | Kruskala-Wallisa i Dunna (1 czynnik), ART (kilka) | tabela testu, średnie rangi, litery |
| Wielkość efektu (η²p), η², ω² | miary udziału wariancji | kolumny tabeli ANOVA |

### Test F

Model liniowy z kontrastami sumowymi (`contr.sum`). Dla każdego efektu:

$$
F = \frac{MS_{\text{efekt}}}{MS_{\text{błąd}}} = \frac{SS_{\text{efekt}}/df_{\text{efekt}}}{SS_{\text{błąd}}/df_{\text{błąd}}}
$$

Przy prawdziwej hipotezie zerowej (brak efektu) $F$ ma rozkład F
z $df_{\text{efekt}}$ i $df_{\text{błąd}}$ stopniami swobody. Dla jednego
czynnika:

$$
SS_{\text{między}} = \sum_j n_j (\bar{x}_j - \bar{x})^2, \qquad
SS_{\text{wewn}} = \sum_j \sum_i (x_{ij} - \bar{x}_j)^2,
$$

$$
df_{\text{między}} = k - 1, \qquad df_{\text{wewn}} = N - k
$$

Założenia: niezależne obserwacje, normalność reszt, równe wariancje w grupach.

Funkcje R: `stats::lm()`, `car::Anova()` (typ II i III), `stats::anova()` (typ I).

### Typy sum kwadratów

W układzie zrównoważonym (równe liczebności komórek) wszystkie typy dają
ten sam wynik. W układzie niezrównoważonym:

- **Typ I (sekwencyjne)** – każdy efekt oceniany po efektach wcześniejszych
  w kolejności pól; wynik zależy od kolejności czynników,
- **Typ II** – każdy efekt główny oceniany po pozostałych efektach głównych,
  bez interakcji, które go zawierają,
- **Typ III** – każdy efekt oceniany po wszystkich pozostałych, łącznie
  z interakcjami (wymaga kontrastów sumowych, stosowanych w programie).

### ANOVA Welcha

Opcja **Nierówne wariancje (Welch)**; dostępna dla modelu z samymi
czynnikami (bez bloków i kowariant). Każda komórka musi mieć co najmniej
2 obserwacje. Dla jednego czynnika, z wagami $w_j = n_j / s_j^2$,
$W = \sum_j w_j$, $\bar{x}_w = \sum_j w_j \bar{x}_j / W$:

$$
F = \frac{\dfrac{1}{k-1}\sum_j w_j (\bar{x}_j - \bar{x}_w)^2}
{1 + \dfrac{2(k-2)}{k^2-1}\,\Lambda},
\qquad
\Lambda = \sum_j \frac{(1 - w_j/W)^2}{n_j - 1}
$$

$$
df_1 = k - 1, \qquad df_2 = \frac{k^2 - 1}{3\Lambda}
$$

Dla kilku czynników stosowany jest uogólniony test Welcha-Jamesa
(Johansen, 1980) z osobnymi wariancjami komórek. Przy kilku czynnikach
i włączonej opcji porównania parami nie są wykonywane (tylko średnie
brzegowe).

### Test Kruskala-Wallisa

Opcja **Nieparametrycznie (rangi)** przy jednym czynniku (bez bloków
i kowariant). Wszystkie obserwacje otrzymują wspólne rangi; $R_j$ – suma
rang w grupie $j$:

$$
H = \frac{\dfrac{12}{N(N+1)} \sum_j \dfrac{R_j^2}{n_j} - 3(N+1)}
{1 - \dfrac{\sum_t (t^3 - t)}{N^3 - N}},
\qquad df = k - 1
$$

$t$ – liczebności grup rang wiązanych. Wartość p z rozkładu $\chi^2$
z $k-1$ stopniami swobody. Wielkość efektu:

$$
\varepsilon^2 = \frac{H}{N - 1}
$$

Funkcja R: `stats::kruskal.test()`.

Porównania parami – test Dunna na średnich rangach $\bar{R}_j$,
z poprawką Holma:

$$
z = \frac{\bar{R}_i - \bar{R}_j}
{\sqrt{\left(\dfrac{N(N+1)}{12} - \dfrac{\sum_t (t^3 - t)}{12(N-1)}\right)\left(\dfrac{1}{n_i} + \dfrac{1}{n_j}\right)}}
$$

Tabela grup: liczebność, mediana, średnia ranga i litery grup jednorodnych
(„a” = najniższa średnia ranga).

### ANOVA na rangach wyrównanych (ART)

Opcja **Nieparametrycznie (rangi)** przy kilku czynnikach (Wobbrock i in.,
2011). Dla każdego efektu osobno:

1. z wartości usuwa się wszystkie efekty poza badanym (reszta modelu
   pełnego plus oszacowanie badanego efektu ze średnich komórek),
2. wartości wyrównane zastępuje się rangami,
3. na rangach dopasowuje się pełny model czynnikowy i odczytuje F badanego
   efektu (sumy kwadratów typu III).

Porównania efektów głównych wykonuje się na rangach wyrównanych tą samą
metodą, co porównania parametryczne.

## ANOVA powtórzonych pomiarów

**Analizy → ANOVA → ANOVA powtórzonych pomiarów.** Dane w **formacie
długim**: jeden wiersz = jeden pomiar. Pola:

- **Zmienna zależna**,
- **Jednostka (osoba, poletko)** – identyfikator jednostki,
- **Czynniki wewnątrzobiektowe (powtarzane)** – warunki, w których mierzono
  każdą jednostkę,
- **Czynniki międzyobiektowe** – grupy jednostek,
- **Kowarianty** – centrowane (średnia jednostek = 0), efekty czynników
  oceniane są przy średniej wartości kowarianty.

Jednostki bez pomiaru w którejkolwiek kombinacji czynników
wewnątrzobiektowych są pomijane; kilka pomiarów tej samej jednostki w tej
samej komórce jest uśrednianych.

| Opcja | Metoda | Wynik |
|---|---|---|
| (zawsze) | ANOVA z warstwami błędu | tabela: SS, df₁, df₂, MS błędu, F, p |
| Sferyczność: Bez poprawki (domyślnie), Greenhouse-Geisser, Huynh-Feldt | poprawka stopni swobody | df pomnożone przez $\hat{\varepsilon}$ |
| Test Mauchly'ego (domyślnie) | test sferyczności | W, p, $\hat{\varepsilon}_{GG}$, $\hat{\varepsilon}_{HF}$ |
| Nieparametrycznie (rangi) | Friedmana i Nemenyiego (1 czynnik powtarzany), ART | tabela testu, średnie rangi, litery |
| Wielkość efektu (η²p), η² uogólnione | miary udziału wariancji | kolumny tabeli |
| Sumy kwadratów: Typ III (domyślnie), Typ II | jak w ANOVA | – |

### Test F z warstwami błędu

Każdy efekt testowany jest wobec błędu swojej warstwy: efekt
wewnątrzobiektowy – wobec interakcji jednostka × ten czynnik, efekt
międzyobiektowy – wobec zmienności między jednostkami w grupach:

$$
F = \frac{MS_{\text{efekt}}}{MS_{\text{błąd warstwy}}}
$$

Funkcja R: `afex::aov_ez()`.

### Sferyczność

Założenie: równe wariancje różnic między każdą parą poziomów czynnika
powtarzanego. Test Mauchly’ego (hipoteza zerowa: sferyczność) obliczany
jest dla czynników o co najmniej 3 poziomach. Poprawka mnoży obie liczby
stopni swobody przez $\hat{\varepsilon}$:

$$
df_1' = \hat{\varepsilon}\, df_1, \qquad df_2' = \hat{\varepsilon}\, df_2,
\qquad \frac{1}{k-1} \le \hat{\varepsilon} \le 1
$$

$\hat{\varepsilon}_{GG}$ (Greenhouse-Geisser) wyznacza się z macierzy
kowariancji pomiarów; $\hat{\varepsilon}_{HF}$ (Huynh-Feldt) to jego
poprawiona wersja, obcięta do 1.

### Test Friedmana

Opcja **Nieparametrycznie (rangi)** przy jednym czynniku powtarzanym.
Wartości rangowane są w obrębie każdej jednostki ($n$ jednostek,
$k$ poziomów); $R_j$ – suma rang poziomu $j$:

$$
\chi^2_F = \frac{12}{nk(k+1)} \sum_j R_j^2 - 3n(k+1), \qquad df = k - 1
$$

(z poprawką na rangi wiązane). Wielkość efektu – W Kendalla:

$$
W = \frac{\chi^2_F}{n(k-1)}
$$

Porównania parami – test Nemenyiego na średnich rangach
$\bar{R}_j = R_j / n$, wartość p z rozkładu rozstępu studentyzowanego
($df = \infty$):

$$
q = \frac{\lvert \bar{R}_i - \bar{R}_j \rvert}{\sqrt{k(k+1)/(6n)}}\,\sqrt{2}
$$

Funkcja R: `stats::friedman.test()`. Przy kilku czynnikach stosowana jest
metoda ART z warstwami błędu.

## Wielkość efektu

| Opcja | Wzór | Analiza |
|---|---|---|
| η² | $\eta^2 = \dfrac{SS_{\text{efekt}}}{SS_{\text{ogółem}}}$ | ANOVA |
| Wielkość efektu (η²p) | $\eta^2_p = \dfrac{SS_{\text{efekt}}}{SS_{\text{efekt}} + SS_{\text{błąd}}}$ | obie |
| ω² | $\omega^2 = \max\left(0,\ \dfrac{SS_{\text{efekt}} - df_{\text{efekt}} MS_{\text{błąd}}}{SS_{\text{ogółem}} + MS_{\text{błąd}}}\right)$ | ANOVA |
| η² uogólnione | $\eta^2_G = \dfrac{SS_{\text{efekt}}}{SS_{\text{efekt}} + \sum SS_{\text{błędów}}}$ | powtórzone pomiary |

W ANOVA powtórzonych pomiarów $SS_{\text{błąd}}$ w η²p oznacza błąd warstwy
danego efektu. η² uogólnione (Olejnik i Algina, 2003) w mianowniku
uwzględnia sumy kwadratów wszystkich warstw błędu, łącznie ze zmiennością
między jednostkami; umożliwia porównanie wyników z układów
z powtarzanymi pomiarami i bez nich.

## Porównania wielokrotne

Opcja **Porównania**; poziom istotności – opcja **α** (domyślnie 0,05).
Wyniki: tabela średnich z literami grup jednorodnych i różnicą graniczną;
z opcją **Tabela porównań parami** – tabela par z różnicą, SE, statystyką,
p i przedziałem ufności. **Porównuj komórki interakcji** – porównania
także między komórkami interakcji dwóch czynników.

| Opcja | Warunek | Metoda |
|---|---|---|
| Tukeya (HSD) (domyślnie) | wspólna wariancja | wszystkie pary, rozkład rozstępu studentyzowanego |
| Tukeya (HSD) z opcją Welch | 1 czynnik, osobne wariancje | test Gamesa-Howella |
| Dunnetta (vs kontrola) | wspólna lub osobne wariancje | każda grupa z pierwszym poziomem czynnika |
| Brak (tylko średnie) | – | średnie brzegowe z przedziałami ufności |

Średnie są średnimi brzegowymi z modelu (`emmeans`); w modelu bez kowariant
i w układzie zrównoważonym równają się średnim z próby. Dla pary $(i, j)$:

$$
t_{ij} = \frac{\bar{x}_i - \bar{x}_j}{SE_{ij}}
$$

### Test Tukeya (HSD)

$SE_{ij}$ z modelu (przy jednym czynniku
$SE_{ij} = \sqrt{MS_{\text{błąd}}(1/n_i + 1/n_j)}$). Wartość p z rozkładu
rozstępu studentyzowanego $Q_{k,\,df}$:

$$
p = P\left(Q_{k,\,df} > \sqrt{2}\,\lvert t_{ij} \rvert\right), \qquad
HSD_{ij} = \frac{q_{1-\alpha;\,k,\,df}}{\sqrt{2}}\, SE_{ij}
$$

Przedział ufności pary: różnica $\pm$ HSD.

### Test Gamesa-Howella

Osobne wariancje grup i stopnie swobody Welcha-Satterthwaite’a dla każdej
pary; wartość p jak w teście Tukeya:

$$
SE_{ij} = \sqrt{\frac{s_i^2}{n_i} + \frac{s_j^2}{n_j}}, \qquad
df_{ij} = \frac{\left(s_i^2/n_i + s_j^2/n_j\right)^2}
{\dfrac{(s_i^2/n_i)^2}{n_i - 1} + \dfrac{(s_j^2/n_j)^2}{n_j - 1}}
$$

### Test Dunnetta

Porównania $k-1$ grup z grupą kontrolną (pierwszy poziom czynnika). Wartość
p i wartość graniczna z wielowymiarowego rozkładu t z korelacjami
wynikającymi z macierzy kowariancji średnich, liczone numerycznie
(`mvtnorm`, stałe ziarno generatora). Z opcją Welch – osobne wariancje
grup i stopnie swobody Welcha-Satterthwaite’a (zaokrąglone w dół).

### Litery grup jednorodnych

Litery wyznaczane metodą wstawiania i pochłaniania (insert-absorb): „a” –
najniższa średnia, grupy ze wspólną literą nie różnią się istotnie na
poziomie α.

### d Cohena w tabeli par

$$
d_{ij} = \frac{\bar{x}_i - \bar{x}_j}{\sqrt{MS_{\text{błąd}}}}
$$

### Kontrasty

Opcja **Kontrasty**: zaplanowane porównania kombinacji liniowych średnich
$\psi = \sum_j c_j \mu_j$ dla każdego czynnika, bez poprawki na liczbę
porównań; $t = \hat{\psi}/SE(\hat{\psi})$.

| Wartość opcji | Porównanie |
|---|---|
| Odchylenia (vs średnia ogólna) | każdy poziom ze średnią ogólną |
| Proste (vs pierwszy) / (vs ostatni) | każdy poziom z pierwszym / ostatnim |
| Różnicowe (vs wcześniejsze) | poziom ze średnią poziomów wcześniejszych |
| Helmerta (vs późniejsze) | poziom ze średnią poziomów późniejszych |
| Powtarzane (sąsiednie) | sąsiednie poziomy |
| Wielomianowe | trend liniowy, kwadratowy itd. (poziomy równoodległe) |

Funkcja R: `emmeans::contrast()`.

## Sprawdzenie założeń

- **Jednorodność wariancji** – test Levene’a na odchyleniach od mediany
  (wzór w [Testy t](04-testy-t.md#jednorodnosc-wariancji-levene)) i test
  Bartletta. W ANOVA powtórzonych pomiarów – na średnich jednostek między
  grupami międzyobiektowymi. Statystyka Bartletta ($s_p^2$ – wariancja
  łączona):

$$
K^2 = \frac{(N-k)\ln s_p^2 - \sum_j (n_j - 1)\ln s_j^2}
{1 + \dfrac{1}{3(k-1)}\left(\sum_j \dfrac{1}{n_j - 1} - \dfrac{1}{N-k}\right)},
\qquad df = k - 1
$$

- **Normalność reszt** – test Shapiro-Wilka na resztach modelu
  (od 3 do 5000 reszt),
- **Wykres Q-Q reszt** – kwantyle reszt wobec kwantyli rozkładu normalnego,
- **Wykres reszt** (ANOVA) – reszty wobec wartości dopasowanych.

## Opcje dodatkowe

- **Statystyki opisowe** – $n$, średnia, SD, mediana w każdej komórce
  czynników,
- **Wykres średnich z literami** (domyślnie) – średnie brzegowe z literami
  grup jednorodnych; **Słupki błędów**: błąd standardowy (SE), przedział
  ufności $\bar{x} \pm t_{1-\alpha/2;\,df} \cdot SE$ albo brak,
- **Wykres interakcji** – średnie komórek dwóch pierwszych czynników,
- **Reszty do arkusza** (ANOVA) – reszty modelu jako nowa kolumna
  (puste dla pominiętych wierszy),
- **Opis zastosowanych metod** – opis metod obliczeniowych do części
  metodycznej pracy.

## Literatura

- Bartlett, M. S. (1937). Properties of sufficiency and statistical tests.
  *Proceedings of the Royal Society A*, 160, 268–282.
- Dunn, O. J. (1964). Multiple comparisons using rank sums.
  *Technometrics*, 6, 241–252.
- Dunnett, C. W. (1955). A multiple comparison procedure for comparing several
  treatments with a control. *Journal of the American Statistical Association*,
  50, 1096–1121.
- Friedman, M. (1937). The use of ranks to avoid the assumption of normality
  implicit in the analysis of variance. *Journal of the American Statistical
  Association*, 32, 675–701.
- Games, P. A., Howell, J. F. (1976). Pairwise multiple comparison procedures
  with unequal n’s and/or variances. *Journal of Educational Statistics*, 1,
  113–125.
- Greenhouse, S. W., Geisser, S. (1959). On methods in the analysis of profile
  data. *Psychometrika*, 24, 95–112.
- Huynh, H., Feldt, L. S. (1976). Estimation of the Box correction for degrees
  of freedom from sample data in randomized block and split-plot designs.
  *Journal of Educational Statistics*, 1, 69–82.
- Johansen, S. (1980). The Welch-James approximation to the distribution of the
  residual sum of squares in a weighted linear regression. *Biometrika*, 67,
  85–92.
- Kruskal, W. H., Wallis, W. A. (1952). Use of ranks in one-criterion variance
  analysis. *Journal of the American Statistical Association*, 47, 583–621.
- Mauchly, J. W. (1940). Significance test for sphericity of a normal n-variate
  distribution. *Annals of Mathematical Statistics*, 11, 204–209.
- Olejnik, S., Algina, J. (2003). Generalized eta and omega squared statistics.
  *Psychological Methods*, 8, 434–447.
- Tukey, J. W. (1949). Comparing individual means in the analysis of variance.
  *Biometrics*, 5, 99–114.
- Welch, B. L. (1951). On the comparison of several mean values: an alternative
  approach. *Biometrika*, 38, 330–336.
- Wobbrock, J. O., Findlater, L., Gergle, D., Higgins, J. J. (2011). The aligned
  rank transform for nonparametric factorial analyses using only ANOVA
  procedures. *Proceedings of CHI 2011*, 143–146.
