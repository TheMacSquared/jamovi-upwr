# Przedziały ufności

Grupa **Analizy → Przedziały ufności**: estymacja przedziałowa parametrów
populacji. Testowanie hipotez znajduje się w osobnych grupach
(np. [Testy t](04-testy-t.md)).

## Wybór analizy

| Podgrupa | Analiza | Parametr | Metody przedziału |
|---|---|---|---|
| Średnie | Średnia | $\mu$, mediana, średnia ucięta | t-Studenta, bootstrap |
| Średnie | Różnica średnich | $\mu_1 - \mu_2$, d Cohena | Welcha, t-Studenta, bootstrap |
| Średnie | Średnia różnic | $\mu_d$, $d_z$ | t-Studenta, bootstrap |
| Proporcje | Proporcja | $p$ | Wilsona, Cloppera-Pearsona, Walda, bootstrap |
| Proporcje | Różnica proporcji | $p_1 - p_2$ | Newcombe’a, Walda, bootstrap |
| Korelacja i regresja | Korelacja | $\rho$ (Pearsona lub Spearmana) | transformacja Fishera, bootstrap |
| Korelacja i regresja | Regresja liniowa | $\beta_0$, $\beta_1$ | t-Studenta, bootstrap |
| Dydaktyka | Jak działa bootstrap | $\mu$ | bootstrap percentylowy krok po kroku |

Opcje wspólne:

- **Poziom ufności** w procentach (domyślnie 95); $\alpha = 1 - \text{poziom}/100$,
- **Metoda przedziału** – metoda klasyczna (domyślna) albo bootstrap,
- **Wykres** (domyślnie) – obserwacje z oszacowaniem i przedziałem,
- **Opis zastosowanych metod**.

Oznaczenia: $n$ – liczebność, $\bar{x}$ – średnia, $s$ – odchylenie
standardowe, $t_{q;\,df}$ – kwantyl rzędu $q$ rozkładu t, $z_q$ – kwantyl
rzędu $q$ standardowego rozkładu normalnego. Braki danych są pomijane
(w analizach par – całe pary).

## Średnia

**Średnie → Średnia.** Pola: **Zmienna**, **Grupy (opcjonalnie)** – przedział
osobno w każdej grupie. Opcja **Miara**: Średnia (domyślnie), Mediana,
Średnia ucięta.

Przedział t-Studenta dla średniej:

$$
\bar{x} \pm t_{1-\alpha/2;\,n-1}\,\frac{s}{\sqrt{n}}
$$

Średnia ucięta: średnia po odrzuceniu części obserwacji z każdego końca
uporządkowanej próby (opcja **Proporcja ucięcia**, domyślnie 0,1, czyli
po 10%). Dla mediany i średniej uciętej przedział klasyczny nie jest
stosowany – program używa bootstrapu percentylowego.

## Różnica średnich

**Średnie → Różnica średnich.** Pola: **Zmienna**, **Zmienna grupująca**,
**Grupa 1** i **Grupa 2**. Różnica: grupa 1 minus grupa 2.

| Metoda przedziału | Wzór |
|---|---|
| Welcha (domyślnie) | $(\bar{x}_1 - \bar{x}_2) \pm t_{1-\alpha/2;\,df_W}\sqrt{\dfrac{s_1^2}{n_1} + \dfrac{s_2^2}{n_2}}$ |
| t-Studenta (wspólna wariancja) | $(\bar{x}_1 - \bar{x}_2) \pm t_{1-\alpha/2;\,n_1+n_2-2}\; s_p\sqrt{\dfrac{1}{n_1} + \dfrac{1}{n_2}}$ |

$df_W$ – stopnie swobody Welcha-Satterthwaite’a, $s_p$ – odchylenie łączone
(wzory w [Testy t](04-testy-t.md#test-t-welcha)). Bootstrap losuje
obserwacje ze zwracaniem osobno w każdej grupie (losowanie warstwowe).

### d Cohena z przedziałem ufności

$$
d = \frac{\bar{x}_1 - \bar{x}_2}{s_p}
$$

Przedział z rozkładu niecentralnego t. Dla obserwowanej statystyki
$t = d\sqrt{n_1 n_2/(n_1 + n_2)}$ wyznacza się parametry niecentralności
$\lambda_L$ i $\lambda_U$ spełniające

$$
P(T_{df,\,\lambda_L} \le t) = 1 - \frac{\alpha}{2}, \qquad
P(T_{df,\,\lambda_U} \le t) = \frac{\alpha}{2}, \qquad df = n_1 + n_2 - 2
$$

i przelicza je na skalę d: $d_{L,U} = \lambda_{L,U}\sqrt{(n_1 + n_2)/(n_1 n_2)}$.

Wykres estymacyjny (Gardnera-Altmana): obserwacje i średnie grup, różnica
z przedziałem na prawej osi, której zero odpowiada średniej grupy 2.

## Średnia różnic

**Średnie → Średnia różnic.** Pola: **Pomiar 1** i **Pomiar 2** tych samych
jednostek; $d_i = x_{i1} - x_{i2}$.

$$
\bar{d} \pm t_{1-\alpha/2;\,n-1}\,\frac{s_d}{\sqrt{n}}
$$

Opcja **d Cohena z przedziałem ufności**: $d_z = \bar{d}/s_d$, przedział
z rozkładu niecentralnego t jak wyżej, z $t = d_z\sqrt{n}$, $df = n - 1$
i przeliczeniem $d_{L,U} = \lambda_{L,U}/\sqrt{n}$.

## Proporcja

**Proporcje → Proporcja.** Pola: **Zmienna**, **Kategoria „sukces”**.
$x$ – liczba sukcesów, $\hat{p} = x/n$, $z = z_{1-\alpha/2}$.

### Przedział Wilsona

Metoda domyślna:

$$
\frac{\hat{p} + \dfrac{z^2}{2n} \pm z\sqrt{\dfrac{\hat{p}(1-\hat{p})}{n} + \dfrac{z^2}{4n^2}}}{1 + \dfrac{z^2}{n}}
$$

Przy $x = 0$ dolna granica wynosi 0, przy $x = n$ górna granica wynosi 1.

### Przedział Cloppera-Pearsona

Przedział dokładny, z kwantyli rozkładu beta:

$$
p_L = B_{\alpha/2}(x,\ n - x + 1), \qquad
p_U = B_{1-\alpha/2}(x + 1,\ n - x)
$$

($p_L = 0$ przy $x = 0$, $p_U = 1$ przy $x = n$). Poziom ufności jest
nie niższy od nominalnego; przedział jest zwykle szerszy od przedziału
Wilsona.

### Przedział Walda

$$
\hat{p} \pm z\sqrt{\frac{\hat{p}(1-\hat{p})}{n}}
$$

obcięty do $[0,\ 1]$. Przy małych $n$ lub $\hat{p}$ bliskim 0 albo 1
rzeczywisty poziom ufności jest niższy od nominalnego.

Wykres: siatka 100 pól; pola ciemne – udział poniżej dolnej granicy, jasne –
przedział ufności, szare – pozostałe.

## Różnica proporcji

**Proporcje → Różnica proporcji.** Pola: **Zmienna**, **Kategoria „sukces”**,
**Zmienna grupująca**, **Grupa 1**, **Grupa 2**.
$\hat{\Delta} = \hat{p}_1 - \hat{p}_2$.

### Przedział Newcombe’a

Metoda domyślna (hybrydowa metoda score). Z przedziałów Wilsona
$[l_1, u_1]$ i $[l_2, u_2]$ obu proporcji:

$$
\Delta_L = \hat{\Delta} - \sqrt{(\hat{p}_1 - l_1)^2 + (u_2 - \hat{p}_2)^2},
\qquad
\Delta_U = \hat{\Delta} + \sqrt{(u_1 - \hat{p}_1)^2 + (\hat{p}_2 - l_2)^2}
$$

### Przedział Walda dla różnicy

$$
\hat{\Delta} \pm z\sqrt{\frac{\hat{p}_1(1-\hat{p}_1)}{n_1} + \frac{\hat{p}_2(1-\hat{p}_2)}{n_2}}
$$

Granice obcina się do $[-1,\ 1]$. Bootstrap losuje osobno w każdej grupie.

## Korelacja

**Korelacja i regresja → Korelacja.** Pola: **Zmienna 1**, **Zmienna 2**.
Opcja **Współczynnik**: r Pearsona (domyślnie) albo ρ Spearmana
(korelacja Pearsona rang).

Przedział z transformacji Fishera:

$$
\tanh\left(\operatorname{artanh}(r) \pm z_{1-\alpha/2}\,SE\right), \qquad
SE = \begin{cases}
\dfrac{1}{\sqrt{n-3}} & \text{r Pearsona} \\[2ex]
\sqrt{\dfrac{1 + \rho^2/2}{n-3}} & \rho\ \text{Spearmana (Bonett i Wright, 2000)}
\end{cases}
$$

Bootstrap losuje pary obserwacji ze zwracaniem.

## Regresja liniowa

**Korelacja i regresja → Regresja liniowa.** Pola: **Zmienna zależna (Y)**,
**Predyktor (X)**. Prosta MNK $\hat{y} = b_0 + b_1 x$:

$$
b_1 = \frac{\operatorname{cov}(x, y)}{s_x^2}, \qquad b_0 = \bar{y} - b_1\bar{x}
$$

Przedział t-Studenta dla każdego współczynnika:

$$
b \pm t_{1-\alpha/2;\,n-2}\,SE(b)
$$

Bootstrap losuje pary $(x, y)$ ze zwracaniem i dopasowuje prostą ponownie;
wymagana jest co najmniej połowa poprawnych replikacji (nie mniej niż 50).
Pasmo na wykresie: przedział ufności wartości średniej $E(Y \mid x)$ –
klasyczny albo, przy bootstrapie, kwantyle replikowanych prostych
w każdym punkcie $x$.

## Bootstrap

Opcja **Metoda przedziału → Bootstrap percentylowy** albo **Bootstrap BCa**
w każdej analizie. Z próby losuje się ze zwracaniem $B$ prób tej samej
liczebności (opcja **Liczba losowań B**, domyślnie 1000) i w każdej oblicza
statystykę $\hat{\theta}^*_b$. Błąd standardowy bootstrapowy to odchylenie
standardowe replikacji $\hat{\theta}^*_1, \dots, \hat{\theta}^*_B$.

**Ziarno generatora** – liczba dodatnia daje powtarzalny wynik; 0 –
bez ustawiania ziarna (granice zmieniają się nieznacznie między
uruchomieniami). **Histogram rozkładu bootstrapowego** – rozkład replikacji
z oszacowaniem i granicami przedziału.

### Bootstrap percentylowy

Granice to kwantyle rozkładu replikacji:

$$
\left[\hat{\theta}^*_{(\alpha/2)},\ \hat{\theta}^*_{(1-\alpha/2)}\right]
$$

### Bootstrap BCa

Przedział z korektą obciążenia i przyspieszeniem (Efron, 1987). Kwantyle
replikacji rzędu $\alpha_1$ i $\alpha_2$, gdzie

$$
\alpha_{1,2} = \Phi\left(\hat{z}_0 + \frac{\hat{z}_0 + z_{\alpha/2,\ 1-\alpha/2}}{1 - \hat{a}\,(\hat{z}_0 + z_{\alpha/2,\ 1-\alpha/2})}\right)
$$

$$
\hat{z}_0 = \Phi^{-1}\left(\frac{\#\{\hat{\theta}^*_b < \hat{\theta}\} + \tfrac{1}{2}\#\{\hat{\theta}^*_b = \hat{\theta}\}}{B}\right),
\qquad
\hat{a} = \frac{\sum_i L_i^3}{6\left(\sum_i L_i^2\right)^{3/2}}
$$

$L_i$ – wartości wpływu z metody jackknife. Gdy przedziału BCa nie można
wyznaczyć, program podaje przedział percentylowy i zaznacza to w uwadze
pod tabelą. Funkcje R: `boot::boot()`, `boot::boot.ci()`.

## Jak działa bootstrap

**Dydaktyka → Jak działa bootstrap.** Analiza pokazuje kolejne próby
bootstrapowe dla średniej: wylosowane indeksy, wartości i średnią każdej
próby (opcja **Liczba prób (do pokazania)**, domyślnie 10; **Ziarno
generatora** domyślnie 42). Tabela podsumowania:

- średnia z danych i średnia z prób bootstrapowych,
- SE bootstrapowy (odchylenie standardowe średnich z prób),
- obciążenie $= \overline{\hat{\theta}^*} - \hat{\theta}$,
- granice przedziału percentylowego.

Opcja **Zbieżność: wpływ liczby losowań B** – ten sam przedział percentylowy
dla $B$ = 50, 100, 200, 500, 1000, 2000, 5000; wykres granic w funkcji $B$
na osi logarytmicznej.

## Literatura

- Agresti, A., Coull, B. A. (1998). Approximate is better than “exact” for
  interval estimation of binomial proportions. *The American Statistician*, 52,
  119–126.
- Bonett, D. G., Wright, T. A. (2000). Sample size requirements for estimating
  Pearson, Kendall and Spearman correlations. *Psychometrika*, 65, 23–28.
- Clopper, C. J., Pearson, E. S. (1934). The use of confidence or fiducial
  limits illustrated in the case of the binomial. *Biometrika*, 26, 404–413.
- Efron, B. (1987). Better bootstrap confidence intervals. *Journal of the
  American Statistical Association*, 82, 171–185.
- Efron, B., Tibshirani, R. J. (1993). *An Introduction to the Bootstrap*.
  New York: Chapman & Hall.
- Fisher, R. A. (1921). On the “probable error” of a coefficient of correlation
  deduced from a small sample. *Metron*, 1, 3–32.
- Newcombe, R. G. (1998). Interval estimation for the difference between
  independent proportions: comparison of eleven methods. *Statistics in
  Medicine*, 17, 873–890.
- Steiger, J. H., Fouladi, R. T. (1997). Noncentrality interval estimation and
  the evaluation of statistical models. W: L. L. Harlow i in. (red.),
  *What If There Were No Significance Tests?* (s. 221–257). Mahwah: Erlbaum.
- Wilson, E. B. (1927). Probable inference, the law of succession, and
  statistical inference. *Journal of the American Statistical Association*, 22,
  209–212.
