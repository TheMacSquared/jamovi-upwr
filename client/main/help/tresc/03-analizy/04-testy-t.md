# Testy t

Grupa **Analizy → Testy t**: testowanie hipotez o średniej jednej zmiennej,
o różnicy średnich dwóch grup niezależnych oraz o średniej różnic w parach.
Przedziały ufności i wykresy estymacyjne znajdują się w grupie
[Przedziały ufności](03-przedzialy-ufnosci.md).

## Wybór analizy

| Analiza | Hipoteza zerowa | Testy |
|---|---|---|
| Jedna próba | $\mu = \mu_0$ | t Studenta, Wilcoxona, test znaków |
| Dwie grupy | $\mu_1 = \mu_2$ | t Studenta, t Welcha, U Manna-Whitneya |
| Próby sparowane | $\mu_d = 0$ | t Studenta, Wilcoxona, test znaków |

Oznaczenia stosowane w dalszej części:
$n$ – liczebność próby, $\bar{x}$ – średnia z próby,
$s$ – odchylenie standardowe z próby (z dzielnikiem $n-1$),
$\mu_0$ – wartość testowa.
Obserwacje z brakami danych są pomijane osobno dla każdej zmiennej
(w próbach sparowanych – całe pary).

## Jedna próba

**Analizy → Testy t → Jedna próba.** Pola: **Zmienne** (co najmniej jedna
zmienna liczbowa) i **Wartość testowa** $\mu_0$ (domyślnie 0).
Analiza wymaga co najmniej 2 obserwacji bez braków.

| Opcja | Metoda | Statystyka | Oszacowanie | Wielkość efektu |
|---|---|---|---|---|
| t Studenta (domyślnie) | test t dla jednej próby | $t$, df | $\bar{x} - \mu_0$ | d Cohena |
| Wilcoxona (rangowanych znaków) | test Wilcoxona | $V$ | pseudomediana $- \mu_0$ | r rangowo-dwuseryjne |
| Test znaków | dokładny test dwumianowy | $n_+$ | mediana $- \mu_0$ | $(n_+ - n_-)/n$ |

### Test t Studenta dla jednej próby

$$
t = \frac{\bar{x} - \mu_0}{s/\sqrt{n}}, \qquad df = n - 1
$$

Przy prawdziwej hipotezie zerowej statystyka $t$ ma rozkład t Studenta
z $n-1$ stopniami swobody. Założenia: niezależne obserwacje, rozkład
normalny w populacji (przy dużych próbach wymaganie to słabnie).

Wielkość efektu – d Cohena:

$$
d = \frac{\bar{x} - \mu_0}{s}
$$

Funkcja R: `stats::t.test(x, mu = μ₀)`.

### Test Wilcoxona rangowanych znaków

Dla każdej obserwacji oblicza się różnicę $D_i = x_i - \mu_0$; różnice
równe zeru są pomijane, a $n$ oznacza liczbę pozostałych różnic.
Wartości $|D_i|$ otrzymują rangi $R_i$ (przy wartościach równych – rangi
średnie). Statystyka $V$ to suma rang różnic dodatnich:

$$
V = \sum_{D_i > 0} R_i
$$

Wartość p wyznacza się z przybliżenia normalnego z poprawką ciągłości:

$$
z = \frac{V - n(n+1)/4 - c}{\sigma_V}, \qquad
\sigma_V^2 = \frac{n(n+1)(2n+1)}{24} - \frac{\sum_j (t_j^3 - t_j)}{48}
$$

gdzie $t_j$ – liczebność $j$-tej grupy rang wiązanych, $c = \pm 0{,}5$
(poprawka ciągłości w kierunku zera).

Oszacowanie – estymator Hodgesa-Lehmanna (pseudomediana), czyli mediana
średnich Walsha, pomniejszona o $\mu_0$:

$$
\hat{\theta} = \operatorname{med}_{i \le j} \frac{x_i + x_j}{2} - \mu_0
$$

Wielkość efektu – r rangowo-dwuseryjne, w zakresie od $-1$ do $1$:

$$
r = \frac{2V - S}{S} = \frac{T_+ - T_-}{S}, \qquad S = \frac{n(n+1)}{2}
$$

gdzie $T_+$ i $T_-$ – sumy rang różnic dodatnich i ujemnych.

Funkcja R: `stats::wilcox.test(x, mu = μ₀, exact = FALSE, correct = TRUE, conf.int = TRUE)`.

### Test znaków

Uwzględnia się wyłącznie znaki różnic $x_i - \mu_0$; różnice równe zeru są
pomijane. Przy hipotezie zerowej liczba różnic dodatnich $n_+$ ma rozkład
dwumianowy:

$$
n_+ \sim \operatorname{Bin}(n,\ 0{,}5), \qquad n = n_+ + n_-
$$

Wartość p jest dokładna (z rozkładu dwumianowego). Test nie wymaga
założeń o kształcie rozkładu, ale ma mniejszą moc niż test Wilcoxona.

Oszacowanie: mediana z próby $- \mu_0$. Wielkość efektu:

$$
\frac{n_+ - n_-}{n_+ + n_-} \in [-1,\ 1]
$$

Funkcja R: `stats::binom.test(n₊, n, p = 0.5)`.

## Dwie grupy

**Analizy → Testy t → Dwie grupy.** Pola: **Zmienne zależne** (zmienne
liczbowe) i **Zmienna grupująca** o dokładnie dwóch poziomach; każda grupa
musi zawierać co najmniej 2 obserwacje. Różnica liczona jest jako
pierwszy poziom minus drugi poziom zmiennej grupującej.

| Opcja | Metoda | Statystyka | Oszacowanie | Wielkość efektu |
|---|---|---|---|---|
| t Studenta (domyślnie) | test t, wspólna wariancja | $t$, df | $\bar{x}_1 - \bar{x}_2$ | d Cohena |
| t Welcha (nierówne wariancje) | test t, osobne wariancje | $t$, df | $\bar{x}_1 - \bar{x}_2$ | d Cohena |
| Manna-Whitneya U | test U Manna-Whitneya | $U$ | przesunięcie Hodgesa-Lehmanna | r rangowo-dwuseryjne |

### Test t Studenta dla dwóch grup

Zakłada równość wariancji w obu populacjach. Wariancja łączona:

$$
s_p^2 = \frac{(n_1 - 1)s_1^2 + (n_2 - 1)s_2^2}{n_1 + n_2 - 2}
$$

$$
t = \frac{\bar{x}_1 - \bar{x}_2}{s_p\sqrt{\frac{1}{n_1} + \frac{1}{n_2}}},
\qquad df = n_1 + n_2 - 2
$$

Funkcja R: `stats::t.test(x1, x2, var.equal = TRUE)`.

### Test t Welcha

Nie zakłada równości wariancji. Liczba stopni swobody wynika ze wzoru
Welcha-Satterthwaite’a i zwykle nie jest liczbą całkowitą:

$$
t = \frac{\bar{x}_1 - \bar{x}_2}{\sqrt{\frac{s_1^2}{n_1} + \frac{s_2^2}{n_2}}},
\qquad
df = \frac{\left(s_1^2/n_1 + s_2^2/n_2\right)^2}
{\dfrac{(s_1^2/n_1)^2}{n_1 - 1} + \dfrac{(s_2^2/n_2)^2}{n_2 - 1}}
$$

Funkcja R: `stats::t.test(x1, x2, var.equal = FALSE)`.

### d Cohena dla dwóch grup

Dla obu testów t wielkość efektu oblicza się z odchylenia łączonego $s_p$:

$$
d = \frac{\bar{x}_1 - \bar{x}_2}{s_p}
$$

### Test U Manna-Whitneya

Obserwacje obu grup otrzymują wspólne rangi ($N = n_1 + n_2$; przy
wartościach równych – rangi średnie). $R_1$ – suma rang pierwszej grupy.

$$
U = R_1 - \frac{n_1(n_1 + 1)}{2}
$$

Wartość p wyznacza się z przybliżenia normalnego z poprawką ciągłości:

$$
z = \frac{U - n_1 n_2/2 - c}{\sigma_U}, \qquad
\sigma_U^2 = \frac{n_1 n_2}{12}\left[(N + 1) - \frac{\sum_j (t_j^3 - t_j)}{N(N - 1)}\right]
$$

Oszacowanie – przesunięcie Hodgesa-Lehmanna, czyli mediana wszystkich
różnic między obserwacjami obu grup:

$$
\hat{\Delta} = \operatorname{med}_{i,j}\,(x_{1i} - x_{2j})
$$

Wielkość efektu – r rangowo-dwuseryjne; wartość dodatnia oznacza wyższe
wartości w pierwszej grupie:

$$
r = \frac{2U}{n_1 n_2} - 1
$$

Funkcja R: `stats::wilcox.test(x1, x2, exact = FALSE, correct = TRUE, conf.int = TRUE)`.

## Próby sparowane

**Analizy → Testy t → Próby sparowane.** Pole **Pary zmiennych**: dwa
pomiary tych samych jednostek (np. przed i po). Dla każdej pary oblicza się
różnice

$$
d_i = x_{i1} - x_{i2}
$$

(pierwsza zmienna minus druga) z pominięciem par z brakiem danych
w którejkolwiek zmiennej. Wymagane są co najmniej 2 kompletne pary.
Wszystkie testy są testami dla jednej próby zastosowanymi do różnic
$d_i$ z wartością testową 0 – wzory jak w części
[Jedna próba](#jedna-proba), z $x_i$ zastąpionym przez $d_i$
i $\mu_0 = 0$.

| Opcja | Metoda | Oszacowanie | Wielkość efektu |
|---|---|---|---|
| t Studenta (domyślnie) | test t dla różnic, $df = n - 1$ | $\bar{d}$ | $d_z = \bar{d}/s_d$ |
| Wilcoxona (rangowanych znaków) | test Wilcoxona dla różnic | pseudomediana różnic | r rangowo-dwuseryjne |
| Test znaków | test dwumianowy znaków różnic | mediana różnic | $(n_+ - n_-)/n$ |

$$
t = \frac{\bar{d}}{s_d/\sqrt{n}}, \qquad d_z = \frac{\bar{d}}{s_d}
$$

$s_d$ – odchylenie standardowe różnic.

## Hipoteza alternatywna

Opcja wspólna dla wszystkich trzech analiz. Kierunek hipotezy ustala się
przed analizą danych.

| Wartość opcji | Jedna próba | Dwie grupy | Próby sparowane |
|---|---|---|---|
| Dwustronna (≠) | $\mu \ne \mu_0$ | $\mu_1 \ne \mu_2$ | $\mu_d \ne 0$ |
| Większa (>) | $\mu > \mu_0$ | $\mu_1 > \mu_2$ | $\mu_d > 0$ |
| Mniejsza (<) | $\mu < \mu_0$ | $\mu_1 < \mu_2$ | $\mu_d < 0$ |

W testach nieparametrycznych hipotezy dotyczą odpowiednio położenia
rozkładu (pseudomediany, przesunięcia), a w teście znaków – mediany.

## Sprawdzenie założeń

### Normalność (Shapiro-Wilk)

Test Shapiro-Wilka; hipoteza zerowa: rozkład normalny. Badana jest
zmienna (jedna próba), każda grupa osobno (dwie grupy) albo różnice
(próby sparowane). Test obliczany jest dla prób od 3 do 5000 obserwacji.

$$
W = \frac{\left(\sum_{i=1}^{n} a_i\, x_{(i)}\right)^2}{\sum_{i=1}^{n} (x_i - \bar{x})^2}
$$

$x_{(i)}$ – $i$-ta statystyka pozycyjna, $a_i$ – współczynniki wyznaczane
z wartości oczekiwanych statystyk pozycyjnych rozkładu normalnego
(algorytm Roystona). Funkcja R: `stats::shapiro.test()`.

### Wykres Q-Q

Kwantyle wartości standaryzowanych $z_{(i)} = (x_{(i)} - \bar{x})/s$
wobec kwantyli teoretycznych rozkładu normalnego
$\Phi^{-1}(p_i)$, gdzie $p_i$ wyznacza funkcja `ppoints()`:

$$
p_i = \frac{i - a}{n + 1 - 2a}, \qquad a = \begin{cases} 3/8, & n \le 10 \\ 1/2, & n > 10 \end{cases}
$$

Dla dwóch grup wykres przedstawia reszty w grupach (wartość minus
średnia grupy), dla prób sparowanych – różnice. Punkty leżące blisko
prostej $y = x$ wskazują na zgodność z rozkładem normalnym.

### Jednorodność wariancji (Levene)

Tylko w analizie **Dwie grupy**. Wariant Browna-Forsythe’a: odchylenia
od mediany grupy

$$
z_{ij} = \lvert x_{ij} - \tilde{x}_j \rvert
$$

poddaje się jednoczynnikowej analizie wariancji:

$$
F = \frac{N - k}{k - 1} \cdot
\frac{\sum_j n_j (\bar{z}_j - \bar{z})^2}{\sum_j \sum_i (z_{ij} - \bar{z}_j)^2},
\qquad df_1 = k - 1,\ df_2 = N - k
$$

przy $k = 2$ grupach. Hipoteza zerowa: równe wariancje.
Funkcja R: `car::leveneTest(y, g, center = "median")`.

## Opcje dodatkowe

### Statystyki opisowe

Tabela: $n$, średnia, mediana, odchylenie standardowe $s$ oraz błąd
standardowy średniej

$$
SE = \frac{s}{\sqrt{n}}
$$

W analizie **Dwie grupy** – osobno dla każdej grupy, w analizie
**Próby sparowane** – dla obu zmiennych i dla różnic.

### Wykres pudełkowy z punktami

Opcja domyślnie włączona. Pudełko: mediana i kwartyle; punkty:
pojedyncze obserwacje; romb: średnia. Linia przerywana oznacza wartość
testową (jedna próba) albo zero (próby sparowane – trzecie pudełko
przedstawia różnice).

### Opis zastosowanych metod

Opcja dodaje do wyników opis metod obliczeniowych użytych w analizie
(testy, wielkości efektu, założenia), do wykorzystania w opisie metod
pracy.

## Literatura

- Brown, M. B., Forsythe, A. B. (1974). Robust tests for the equality of
  variances. *Journal of the American Statistical Association*, 69, 364–367.
- Cohen, J. (1988). *Statistical Power Analysis for the Behavioral Sciences*
  (wyd. 2). Hillsdale: Lawrence Erlbaum.
- Hodges, J. L., Lehmann, E. L. (1963). Estimates of location based on rank
  tests. *Annals of Mathematical Statistics*, 34, 598–611.
- Kerby, D. S. (2014). The simple difference formula: an approach to teaching
  nonparametric correlation. *Comprehensive Psychology*, 3, 11.IT.3.1.
- Mann, H. B., Whitney, D. R. (1947). On a test of whether one of two random
  variables is stochastically larger than the other. *Annals of Mathematical
  Statistics*, 18, 50–60.
- Royston, P. (1995). Remark AS R94: A remark on algorithm AS 181: The
  W-test for normality. *Applied Statistics*, 44, 547–551.
- Shapiro, S. S., Wilk, M. B. (1965). An analysis of variance test for
  normality (complete samples). *Biometrika*, 52, 591–611.
- Welch, B. L. (1947). The generalization of “Student’s” problem when several
  different population variances are involved. *Biometrika*, 34, 28–35.
- Wilcoxon, F. (1945). Individual comparisons by ranking methods.
  *Biometrics Bulletin*, 1, 80–83.
