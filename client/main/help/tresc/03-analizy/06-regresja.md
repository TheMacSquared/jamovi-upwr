# Regresja

Grupa **Analizy → Regresja**: zależności między zmiennymi ilościowymi
oraz modele zmiennej zależnej.

## Wybór analizy

| Analiza | Zmienna zależna | Metoda | Wynik główny |
|---|---|---|---|
| Korelacja | – (dwie lub więcej zmiennych) | r Pearsona, ρ Spearmana, τ-b Kendalla | współczynnik, p, przedział ufności |
| Regresja liniowa | ilościowa | metoda najmniejszych kwadratów | współczynniki, R², test F |
| Regresja logistyczna | dwie kategorie | największa wiarygodność, funkcja logit | ilorazy szans, klasyfikacja, ROC |

Oznaczenia: $n$ – liczba obserwacji bez braków, $p$ – liczba predyktorów
(kolumn modelu poza wyrazem wolnym), $\bar{x}$, $s_x$ – średnia
i odchylenie standardowe.

## Korelacja

**Analizy → Regresja → Korelacja.** Pole **Zmienne**: dwie zmienne – jeden
wiersz wyników; więcej zmiennych – macierz korelacji. Każda para liczona
jest na obserwacjach bez braków w tej parze (co najmniej 3).

| Opcja Współczynnik | Miara | Test |
|---|---|---|
| r Pearsona (domyślnie) | zależność liniowa | t, $df = n - 2$ |
| ρ Spearmana | zależność monotoniczna (korelacja rang) | przybliżenie t |
| τ-b Kendalla | zgodność par obserwacji, z poprawką na wiązania | przybliżenie normalne |

### r Pearsona

$$
r = \frac{\sum_i (x_i - \bar{x})(y_i - \bar{y})}
{\sqrt{\sum_i (x_i - \bar{x})^2 \sum_i (y_i - \bar{y})^2}},
\qquad
t = \frac{r\sqrt{n-2}}{\sqrt{1 - r^2}}, \quad df = n - 2
$$

### ρ Spearmana

Współczynnik r Pearsona obliczony dla rang obu zmiennych (rangi wiązane –
średnie). Wartość p z tego samego przybliżenia t (bez wersji dokładnej).

### τ-b Kendalla

$n_c$, $n_d$ – liczby par zgodnych i niezgodnych,
$n_0 = n(n-1)/2$, $n_1$, $n_2$ – liczby par wiązanych w $x$ i w $y$:

$$
\tau_b = \frac{n_c - n_d}{\sqrt{(n_0 - n_1)(n_0 - n_2)}}
$$

Wartość p z przybliżenia normalnego. Funkcja R dla wszystkich
współczynników: `stats::cor.test(exact = FALSE)`.

### Opcje korelacji

- **Hipoteza alternatywna**: korelacja ≠ 0 (domyślnie), > 0, < 0,
- **Przedział ufności** (r i ρ) – transformacja Fishera, wzór
  w [Przedziały ufności](03-przedzialy-ufnosci.md#korelacja); przedział
  jest zawsze dwustronny; dla τ-b nie jest liczony,
- **N w macierzy**, **Oznacz istotne gwiazdkami** (* p < 0,05,
  ** p < 0,01, *** p < 0,001),
- **Wykres rozrzutu** (domyślnie) – dla dwóch zmiennych jeden wykres, dla
  więcej – panel dla każdej pary.

## Regresja liniowa

**Analizy → Regresja → Regresja liniowa.** Pola:

- **Zmienna zależna** – ilościowa,
- **Predyktory ilościowe**,
- **Predyktory jakościowe** – kodowane zero-jedynkowo; **Poziomy odniesienia**
  ustala poziom, z którym porównywane są pozostałe.

Model bez interakcji:

$$
y_i = \beta_0 + \beta_1 x_{i1} + \dots + \beta_p x_{ip} + \varepsilon_i,
\qquad \varepsilon_i \sim N(0,\ \sigma^2)
$$

### Współczynniki

Estymator najmniejszych kwadratów ($X$ – macierz modelu z kolumną jedynek):

$$
\mathbf{b} = (X^\top X)^{-1} X^\top \mathbf{y}, \qquad
SE(b_j) = \sqrt{MS_{\text{res}}\,\left[(X^\top X)^{-1}\right]_{jj}}
$$

$$
t_j = \frac{b_j}{SE(b_j)}, \qquad df = n - p - 1, \qquad
b_j \pm t_{1-\alpha/2;\,df}\,SE(b_j)
$$

Współczynnik predyktora jakościowego: różnica średnich między danym
poziomem a poziomem odniesienia przy stałych pozostałych predyktorach.
Funkcja R: `stats::lm()`.

### Dopasowanie modelu

$$
R^2 = \frac{SS_{\text{model}}}{SS_{\text{ogółem}}}, \qquad
R^2_{\text{skor}} = 1 - (1 - R^2)\frac{n-1}{n-p-1}, \qquad
RMSE = \sqrt{\frac{SS_{\text{res}}}{n}}
$$

Test F modelu wobec modelu z samym wyrazem wolnym:

$$
F = \frac{SS_{\text{model}}/p}{SS_{\text{res}}/(n-p-1)}, \qquad df_1 = p,\ df_2 = n - p - 1
$$

### Opcje modelu

| Opcja | Wzór lub metoda |
|---|---|
| Współczynniki standaryzowane β | $\beta_j = b_j\,s_{x_j}/s_y$ (dla zmiennych zero-jedynkowych – SD kolumny wskaźnikowej) |
| Tabela ANOVA modelu | sumy kwadratów typu II (`car::Anova`) – wkład predyktora po uwzględnieniu pozostałych |
| AIC i BIC | $AIC = -2\ln L + 2k$, $BIC = -2\ln L + k\ln n$; $k$ – liczba parametrów; mniejsza wartość – lepszy model (na tych samych danych) |
| Wykres rozrzutu z prostą (jeden predyktor) | prosta MNK z pasmem przedziału ufności dla $E(Y \mid x)$ |
| Wartości przewidywane / Reszty do arkusza | $\hat{y}_i$, $e_i = y_i - \hat{y}_i$ jako nowe kolumny |

### Sprawdzenie założeń regresji

- **Normalność reszt (Shapiro-Wilk)** i **Wykres Q-Q reszt** – wzory
  w [Testy t](04-testy-t.md#sprawdzenie-zalozen),
- **Reszty vs dopasowane** – z wygładzeniem loess; ocena liniowości
  i stałości wariancji,
- **Autokorelacja (Durbin-Watson)**:

$$
DW = \frac{\sum_{i=2}^{n} (e_i - e_{i-1})^2}{\sum_{i=1}^{n} e_i^2} \approx 2(1 - r_1)
$$

  $r_1$ – autokorelacja reszt rzędu 1; $DW \approx 2$ – brak autokorelacji.
  Wartość p z symulacji (`car::durbinWatsonTest`, 1000 powtórzeń, ziarno 1).

- **Współliniowość (VIF)** – dla predyktora ilościowego

$$
VIF_j = \frac{1}{1 - R_j^2}
$$

  $R_j^2$ – współczynnik determinacji regresji predyktora $j$ na pozostałe
  predyktory. Dla predyktora jakościowego – uogólniony GVIF (Fox i Monette,
  1992) dla wszystkich jego kolumn naraz ($R$ – macierz korelacji kolumn):

$$
GVIF = \frac{\det R_{11}\,\det R_{22}}{\det R}
$$

  Porównywalna między predyktorami jest wartość $GVIF^{1/(2\,df)}$
  (dla predyktora ilościowego $=\sqrt{VIF}$); wartość powyżej
  $\sqrt{10} \approx 3{,}16$ oznacza silną współliniowość. Tolerancja $= 1/GVIF$.

- **Odległość Cooka** – wpływ obserwacji na dopasowanie
  ($h_{ii}$ – dźwignia, $p' = p + 1$):

$$
D_i = \frac{e_i^2}{p'\,MS_{\text{res}}}\cdot\frac{h_{ii}}{(1 - h_{ii})^2}
$$

  Tabela: średnia, maksimum i liczba obserwacji powyżej progu $4/n$.

## Regresja logistyczna

**Analizy → Regresja → Regresja logistyczna.** Pola:

- **Zmienna zależna (2 poziomy)** i **Kategoria „zdarzenie”** (kodowana 1),
- **Predyktory ilościowe**, **Predyktory jakościowe**, **Poziomy odniesienia**.

Model:

$$
\ln\frac{P_i}{1 - P_i} = \beta_0 + \beta_1 x_{i1} + \dots + \beta_p x_{ip},
\qquad P_i = P(Y_i = 1)
$$

Parametry wyznacza się metodą największej wiarygodności
(`stats::glm(family = binomial)`).

### Test modelu i R²

Test ilorazu wiarygodności wobec modelu z samym wyrazem wolnym
($LL$ – logarytm wiarygodności modelu, $LL_0$ – modelu zerowego):

$$
\chi^2 = 2(LL - LL_0), \qquad df = \text{liczba predyktorów (kolumn)}
$$

$$
R^2_{\text{McF}} = 1 - \frac{LL}{LL_0}, \qquad
R^2_{\text{CS}} = 1 - e^{2(LL_0 - LL)/n}, \qquad
R^2_{\text{N}} = \frac{R^2_{\text{CS}}}{1 - e^{2LL_0/n}}
$$

(McFaddena, Coxa-Snella, Nagelkerkego).

### Współczynniki i ilorazy szans

$$
z_j = \frac{b_j}{SE(b_j)}, \qquad
OR_j = e^{b_j}, \qquad
\left[e^{b_j - z_{1-\alpha/2} SE(b_j)},\ e^{b_j + z_{1-\alpha/2} SE(b_j)}\right]
$$

$OR_j$ – krotność zmiany szans zdarzenia przy wzroście predyktora o jednostkę
(dla predyktora jakościowego – wobec poziomu odniesienia). Przy wykrytej
separacji danych (predyktory całkowicie rozdzielają kategorie) lub braku
zbieżności błędy standardowe, testy Walda i przedziały ilorazów szans są
pomijane.

### Klasyfikacja

Opcja **Próg klasyfikacji** $c$ (domyślnie 0,5): obserwacja zaliczana jest
do zdarzeń, gdy $\hat{P}_i \ge c$. TP, TN, FP, FN – liczby trafnych
i błędnych zaliczeń:

$$
\text{trafność} = \frac{TP + TN}{n}, \qquad
\text{czułość} = \frac{TP}{TP + FN}, \qquad
\text{swoistość} = \frac{TN}{TN + FP}
$$

**Krzywa ROC** – czułość wobec $1 - \text{swoistość}$ dla wszystkich progów.
Pole pod krzywą (AUC) to prawdopodobieństwo, że losowo wybrana obserwacja
ze zdarzeniem ma wyższe $\hat{P}$ niż losowo wybrana obserwacja bez
zdarzenia (statystyka Manna-Whitneya podzielona przez $n_1 n_0$).

### Pozostałe opcje

- **Krzywa logistyczna (jeden predyktor)** – obserwacje 0/1 i krzywa
  $\hat{P}(x)$ z pasmem $\pm 1{,}96\,SE$ na skali logitu,
- **AIC i BIC**, **Współliniowość (VIF)**, **Odległość Cooka** – jak
  w regresji liniowej,
- **Prawdopodobieństwa do arkusza** – $\hat{P}_i$ jako nowa kolumna.

## Inne analizy w grupie

W menu znajdują się także **Korelacja cząstkowa** (korelacja dwóch
zmiennych po usunięciu wpływu zmiennych kontrolnych) oraz regresja
logistyczna **Porządkowa** i **Wielomianowa** dla zmiennej zależnej
o wielu kategoriach. Są to analizy standardowe programu jamovi.

## Literatura

- Durbin, J., Watson, G. S. (1951). Testing for serial correlation in least
  squares regression II. *Biometrika*, 38, 159–178.
- Cook, R. D. (1977). Detection of influential observation in linear
  regression. *Technometrics*, 19, 15–18.
- Fox, J., Monette, G. (1992). Generalized collinearity diagnostics.
  *Journal of the American Statistical Association*, 87, 178–183.
- Hosmer, D. W., Lemeshow, S., Sturdivant, R. X. (2013). *Applied Logistic
  Regression* (wyd. 3). Hoboken: Wiley.
- Kendall, M. G. (1945). The treatment of ties in ranking problems.
  *Biometrika*, 33, 239–251.
- Nagelkerke, N. J. D. (1991). A note on a general definition of the
  coefficient of determination. *Biometrika*, 78, 691–692.
- Spearman, C. (1904). The proof and measurement of association between two
  things. *American Journal of Psychology*, 15, 72–101.
