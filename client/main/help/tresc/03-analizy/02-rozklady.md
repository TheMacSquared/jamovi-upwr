# Rozkłady

Grupa **Analizy → Rozkłady**: prawdopodobieństwa i kwantyle rozkładów
teoretycznych (odpowiednik tablic statystycznych) wraz z wykresem
z zaznaczonym obszarem.

## Tryby obliczeń

Opcje wspólne dla wszystkich rozkładów. $F(x) = P(X \le x)$ – dystrybuanta.

### Oblicz prawdopodobieństwo

Dane wejściowe: `x1` (i `x2`). Opcja **Tryb dystrybuanty**:

| Wartość opcji | Wynik | Rozkład ciągły | Rozkład dyskretny |
|---|---|---|---|
| P(X ≤ x1) | dystrybuanta | $F(x_1)$ | $F(\lfloor x_1 \rfloor)$ |
| P(X ≥ x1) | prawy ogon | $1 - F(x_1)$ | $1 - F(\lceil x_1 \rceil - 1)$ |
| P(x1 ≤ X ≤ x2) | przedział | $F(x_2) - F(x_1)$ | $F(\lfloor x_2 \rfloor) - F(\lceil x_1 \rceil - 1)$ |
| P(X = x1) | prawdopodobieństwo punktowe | – | $P(X = x_1)$ |

Dla rozkładów ciągłych $P(X = x) = 0$, więc nierówności ostre i nieostre
dają ten sam wynik. Tryb domyślny: P(X ≤ x1) dla rozkładów ciągłych,
P(X = x1) dla dyskretnych.

### Oblicz kwantyl(e)

Dane wejściowe: prawdopodobieństwo $p$. Opcja **Tryb kwantyli**:

| Wartość opcji | Wynik |
|---|---|
| kwantyle przedziału centralnego (domyślnie) | $x_L = F^{-1}\left(\frac{1-p}{2}\right)$, $x_U = F^{-1}\left(\frac{1+p}{2}\right)$; $P(x_L \le X \le x_U) = p$ |
| kwantyl kumulatywny | $x_p = F^{-1}(p)$, czyli $P(X \le x_p) = p$ |

Przedział centralny daje np. wartości krytyczne testu dwustronnego:
dla rozkładu normalnego standardowego i $p = 0{,}95$ – wartości
$\pm 1{,}96$. Dla rozkładów dyskretnych kwantyl to najmniejsza wartość
$x$, dla której $F(x) \ge p$.

### Momenty

Opcje **Pokaż wartość oczekiwaną E[X]** i **Pokaż wariancję Var[X]** –
wzory w tabelach niżej.

## Rozkłady ciągłe

| Rozkład | Parametry w panelu | Gęstość $f(x)$ | $E[X]$ | $Var[X]$ |
|---|---|---|---|---|
| Normalny | Średnia $\mu$, Odch. std. $\sigma$ | $\dfrac{1}{\sigma\sqrt{2\pi}}\,e^{-\frac{(x-\mu)^2}{2\sigma^2}}$ | $\mu$ | $\sigma^2$ |
| t | df $\nu$, λ | $\dfrac{\Gamma\left(\frac{\nu+1}{2}\right)}{\sqrt{\nu\pi}\,\Gamma\left(\frac{\nu}{2}\right)}\left(1 + \dfrac{x^2}{\nu}\right)^{-\frac{\nu+1}{2}}$ | $0$ ($\nu > 1$) | $\dfrac{\nu}{\nu-2}$ ($\nu > 2$) |
| χ² | df $k$, λ | $\dfrac{x^{k/2-1}e^{-x/2}}{2^{k/2}\,\Gamma(k/2)}$, $x > 0$ | $k$ | $2k$ |
| F | df1 $d_1$, df2 $d_2$, λ | iloraz $\dfrac{\chi^2_{d_1}/d_1}{\chi^2_{d_2}/d_2}$ | $\dfrac{d_2}{d_2-2}$ ($d_2 > 2$) | $\dfrac{2d_2^2(d_1+d_2-2)}{d_1(d_2-2)^2(d_2-4)}$ ($d_2 > 4$) |
| Wykładniczy | Intensywność $\lambda$ | $\lambda e^{-\lambda x}$, $x \ge 0$ | $1/\lambda$ | $1/\lambda^2$ |
| Gamma | Kształt $\alpha$, Intensywność $\lambda$ | $\dfrac{\lambda^\alpha x^{\alpha-1}e^{-\lambda x}}{\Gamma(\alpha)}$, $x > 0$ | $\alpha/\lambda$ | $\alpha/\lambda^2$ |
| Weibulla | Kształt $\beta$, Skala $\eta$ | $\dfrac{\beta}{\eta}\left(\dfrac{x}{\eta}\right)^{\beta-1}e^{-(x/\eta)^\beta}$, $x \ge 0$ | $\eta\,\Gamma(1 + 1/\beta)$ | $\eta^2\left[\Gamma(1 + 2/\beta) - \Gamma^2(1 + 1/\beta)\right]$ |

Parametr **λ** w rozkładach t, χ² i F to parametr niecentralności
(domyślnie 0 – rozkład centralny). Rozkłady niecentralne opisują statystykę
testową przy prawdziwej hipotezie alternatywnej (analiza mocy testu).
Wzory w tabeli dotyczą rozkładów centralnych; przy $\lambda > 0$ program
podaje $E[X]$ i $Var[X]$ rozkładu niecentralnego (wzór w tabeli wyników).

Funkcje R: `dnorm`/`pnorm`/`qnorm`, `dt`/`pt`/`qt`, `dchisq`,
`df`/`pf`/`qf`, `dexp`, `dgamma`, `dweibull` (z odpowiednikami `p…` i `q…`).

## Rozkłady dyskretne

| Rozkład | Parametry w panelu | $P(X = k)$ | Nośnik | $E[X]$ | $Var[X]$ |
|---|---|---|---|---|---|
| Dwumianowy | $n$, Prawdopodb. $p$ | $\binom{n}{k}p^k(1-p)^{n-k}$ | $0, \dots, n$ | $np$ | $np(1-p)$ |
| Poissona | $\lambda$ | $\dfrac{\lambda^k e^{-\lambda}}{k!}$ | $0, 1, \dots$ | $\lambda$ | $\lambda$ |
| Geometryczny (liczba porażek) | Prawdopodb. $p$ | $(1-p)^k p$ | $0, 1, \dots$ | $\dfrac{1-p}{p}$ | $\dfrac{1-p}{p^2}$ |
| Geometryczny (numer próby) | Prawdopodb. $p$ | $(1-p)^{k-1} p$ | $1, 2, \dots$ | $\dfrac{1}{p}$ | $\dfrac{1-p}{p^2}$ |
| Ujemny dwumianowy (numer próby) | Liczba sukcesów $r$, $p$ | $\binom{k-1}{r-1}p^r(1-p)^{k-r}$ | $r, r+1, \dots$ | $\dfrac{r}{p}$ | $\dfrac{r(1-p)}{p^2}$ |
| Ujemny dwumianowy (liczba porażek) | Liczba sukcesów $r$, $p$ | $\binom{k+r-1}{k}p^r(1-p)^{k}$ | $0, 1, \dots$ | $\dfrac{r(1-p)}{p}$ | $\dfrac{r(1-p)}{p^2}$ |

Opcja **Zmienna losowa** (rozkład geometryczny i ujemny dwumianowy)
wybiera definicję $X$: liczba porażek przed (pierwszym lub $r$-tym)
sukcesem albo numer próby, w której pada ten sukces. Obie definicje
różnią się przesunięciem nośnika (o 1 albo o $r$).

Funkcje R: `dbinom`, `dpois`, `dgeom`, `dnbinom` (z odpowiednikami `p…`
i `q…`).

## Dane empiryczne obok rozkładu

Opcja **Dane empiryczne**: zmienna z arkusza na tle rozkładu teoretycznego.
Porównanie jest opisowe (bez testów zgodności):

- rozkłady ciągłe – histogram gęstości; opcja **Liczba klas histogramu**,
  0 – reguła Sturgesa $k = \lceil \log_2 N + 1 \rceil$,
- rozkłady dyskretne – tabela liczności i częstości obserwowanych obok
  prawdopodobieństw modelu; opcja **Tabela liczności** (pojedyncze wartości,
  wszystkie wartości albo automatyczne grupowanie dużych tabel),
- tabela momentów: średnia i wariancja z danych obok $E[X]$ i $Var[X]$ modelu,
- częstość zdarzenia z trybu dystrybuanty w danych obok prawdopodobieństwa
  z modelu.

Dla rozkładu dwumianowego opcja **Zmienna** określa format danych: liczba
sukcesów w $n$ próbach albo zmienna zero-jedynkowa (jedna próba w wierszu,
z wyborem **Kategorii „sukces”**).

Format liczb w wynikach odpowiada ustawieniom programu.

## Literatura

- Johnson, N. L., Kotz, S., Balakrishnan, N. (1994–1995). *Continuous
  Univariate Distributions* (t. 1–2, wyd. 2). New York: Wiley.
- Johnson, N. L., Kemp, A. W., Kotz, S. (2005). *Univariate Discrete
  Distributions* (wyd. 3). Hoboken: Wiley.
