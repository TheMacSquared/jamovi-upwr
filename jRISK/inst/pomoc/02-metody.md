# Metody i wzory modułu jRISK

Wzory stosowane w analizach grupy **Analizy → Ryzyko**. Opis pól i opcji:
[Przegląd modułu jRISK](01-przeglad.md).

## Zdarzenia i warunkowanie

Tabela 2×2 dwóch zdarzeń: $n(A \cap B)$, $n(A \cap B^c)$, $n(A^c \cap B)$,
$n(A^c \cap B^c)$, $n$ – liczba obserwacji (z kolumną **Liczność** – suma
liczności). Prawdopodobieństwa są częstościami względnymi:

$$
P(A) = \frac{n(A)}{n}, \qquad P(A \cap B) = \frac{n(A \cap B)}{n}, \qquad
P(A \cup B) = P(A) + P(B) - P(A \cap B)
$$

**Prawdopodobieństwa warunkowe i reguła iloczynu**:

$$
P(A \mid B) = \frac{P(A \cap B)}{P(B)}, \qquad
P(B \mid A) = \frac{P(A \cap B)}{P(A)}, \qquad
P(A \cap B) = P(A \mid B)\,P(B)
$$

Przy $P(A) = 0$ lub $P(B) = 0$ odpowiednie prawdopodobieństwa warunkowe
są nieokreślone.

**Metryki detektora** (A – stan rzeczywisty, B – alarm lub wynik testu):

| Miara | Wzór |
|---|---|
| Czułość | $P(B \mid A)$ |
| Swoistość | $P(B^c \mid A^c)$ |
| Wartość predykcyjna dodatnia (PPV) | $P(A \mid B)$ |
| Wartość predykcyjna ujemna (NPV) | $P(A^c \mid B^c)$ |

**Porównanie ryzyk**:

$$
RD = P(B \mid A) - P(B \mid A^c), \qquad RR = \frac{P(B \mid A)}{P(B \mid A^c)}
$$

**Częstości naturalne** – tabela przeliczona na najmniejszą podstawę
$10^k$ (od 1000 do 100 000), przy której wszystkie komórki są liczbami
całkowitymi; w przeciwnym razie podstawa 1000 z zaokrągleniem komórek.

## Schemat Bernoulliego

Seria $n$ niezależnych prób z prawdopodobieństwem sukcesu $p$; $k$ – liczba
sukcesów, $\hat{p} = k/n$. Przedział ufności 95% – przedział Wilsona
(wzór w [Przedziały ufności](../03-analizy/03-przedzialy-ufnosci.md#przedzial-wilsona)).

**Jednostronna górna granica p (95%)** – Cloppera-Pearsona:

$$
p_U = B_{0{,}95}(k + 1,\ n - k)
$$

$B_q(a, b)$ – kwantyl rozkładu beta. Przy $k = 0$:
$p_U = 1 - 0{,}05^{1/n}$ (demonstracja braku awarii); przy $k = n$: $p_U = 1$.

**Wykres częstości skumulowanej**: $\hat{p}_j = \frac{1}{j}\sum_{i \le j} x_i$
w kolejności prób.

## Modele czasu życia

$T$ – czas do awarii, $f(t)$ – gęstość, $F(t)$ – dystrybuanta. Funkcje
niezawodnościowe:

$$
R(t) = P(T > t) = 1 - F(t), \qquad
h(t) = \frac{f(t)}{R(t)}, \qquad
MTTF = E[T] = \int_0^\infty R(t)\,dt
$$

Mediana czasu życia $t_{0{,}5}$: $R(t_{0{,}5}) = 0{,}5$.

| Rozkład | $R(t)$ | $h(t)$ | MTTF |
|---|---|---|---|
| Wykładniczy ($\lambda$) | $e^{-\lambda t}$ | $\lambda$ (stały) | $1/\lambda$ |
| Gamma ($\alpha$, $\lambda$) | $1 - \dfrac{\gamma(\alpha,\ \lambda t)}{\Gamma(\alpha)}$ | $f(t)/R(t)$ | $\alpha/\lambda$ |
| Weibulla ($\beta$, $\eta$) | $e^{-(t/\eta)^\beta}$ | $\dfrac{\beta}{\eta}\left(\dfrac{t}{\eta}\right)^{\beta-1}$ | $\eta\,\Gamma(1 + 1/\beta)$ |

$\gamma(\cdot,\cdot)$ – dolna niekompletna funkcja gamma. Hazard Weibulla
maleje przy $\beta < 1$, jest stały przy $\beta = 1$ (rozkład wykładniczy)
i rośnie przy $\beta > 1$.

### Dopasowanie modeli do danych

Tryb **Dane (dopasowanie modeli)**: $t_i$ – czasy, $\delta_i = 1$ dla awarii,
$\delta_i = 0$ dla obserwacji cenzurowanej prawostronnie. Logarytm
wiarygodności:

$$
\ell(\theta) = \sum_i \left[\delta_i \ln f(t_i; \theta) + (1 - \delta_i)\ln R(t_i; \theta)\right]
$$

- rozkład wykładniczy – estymator jawny
  $\hat{\lambda} = \sum_i \delta_i / \sum_i t_i$,
  $SE(\ln\hat{\lambda}) = 1/\sqrt{\sum_i \delta_i}$,
- rozkład gamma i Weibulla – maksymalizacja numeryczna (BFGS) na skali
  logarytmów parametrów; błędy standardowe z odwrotności macierzy
  hesjanu.

Przedział ufności 95% parametru: $\exp\left(\ln\hat{\theta} \pm 1{,}96\,SE(\ln\hat{\theta})\right)$.
Porównanie modeli: $AIC = -2\ell + 2k$, $BIC = -2\ell + k\ln n$
($k$ – liczba parametrów).

Krzywa Kaplana-Meiera ($d_j$ – liczba awarii w czasie $t_j$,
$n_j$ – liczba obiektów pod obserwacją tuż przed $t_j$):

$$
\hat{R}(t) = \prod_{t_j \le t}\left(1 - \frac{d_j}{n_j}\right)
$$

Funkcje R: `stats::optim()`, `survival::survfit()`.

## Niezawodność systemów

System $n$ niezależnych elementów o niezawodnościach $r_i$. Funkcja
struktury $\varphi(\mathbf{x}) \in \{0, 1\}$ wskazuje, czy system działa
przy stanie elementów $\mathbf{x} \in \{0, 1\}^n$. Niezawodność systemu
obliczana jest dokładnie przez przegląd wszystkich $2^n$ stanów ($n \le 8$):

$$
R_S = \sum_{\mathbf{x}:\ \varphi(\mathbf{x}) = 1}\ \prod_{i=1}^{n} r_i^{x_i}(1 - r_i)^{1 - x_i}
$$

| Struktura | Niezawodność |
|---|---|
| Szeregowa | $\prod_i r_i$ |
| Równoległa | $1 - \prod_i (1 - r_i)$ |
| k-z-n | $P(\text{co najmniej } k \text{ sprawnych})$; przy jednakowych $r$: $\sum_{j=k}^{n}\binom{n}{j}r^j(1-r)^{n-j}$ |
| Szeregowo-równoległa | $\prod_{\text{bloki}}\left[1 - \prod_{i \in \text{blok}}(1 - r_i)\right]$ |
| Równoległo-szeregowa | $1 - \prod_{\text{gałęzie}}\left[1 - \prod_{i \in \text{gałąź}} r_i\right]$ |
| Mostek (5 elementów) | ścieżki minimalne $\{1,2\}$, $\{4,5\}$, $\{1,3,5\}$, $\{4,3,2\}$ |

W trybie **Dane** stosowany jest układ dwupoziomowy: połączenie elementów
w podsystemie i połączenie podsystemów (wzory jak wyżej, dla dowolnej
liczby elementów).

**Minimalne ścieżki i przekroje** – minimalne zbiory elementów, których
sprawność zapewnia działanie systemu (ścieżki) albo których awaria powoduje
awarię systemu (przekroje).

**Ważność komponentów (Birnbaum)**:

$$
I_B(i) = R_S(r_i = 1) - R_S(r_i = 0)
$$

**Koherentność systemu**: $\varphi$ jest niemalejąca względem stanu każdego
elementu i każdy element jest istotny (zmiana jego stanu zmienia stan
systemu przy pewnym stanie pozostałych).

**Wspólna przyczyna (element szeregowy)**: dodatkowy element szeregowy
o niezawodności $1 - q$; $R_S' = (1 - q)\,R_S$.

## Drzewo błędów (FTA)

Zdarzenia bazowe niezależne, o prawdopodobieństwach $p_i$. Bramka o wejściach
niezależnych o prawdopodobieństwach $q_1, \dots, q_n$:

$$
P_{\text{AND}} = \prod_{i=1}^{n} q_i, \qquad
P_{\text{OR}} = 1 - \prod_{i=1}^{n} (1 - q_i)
$$

Bramka k/n zachodzi, gdy zachodzi co najmniej $k$ z $n$ wejść;
prawdopodobieństwo liczone jest rekurencyjnie po kolejnych wejściach
(rozkład liczby zaszłych wejść).

Prawdopodobieństwo każdego zdarzenia z bramką liczone jest od zdarzeń
bazowych w górę drzewa, bramka po bramce. W trybie gałęzi drzewo ma dwa
poziomy: bramkę gałęzi i bramkę zdarzenia szczytowego. Gdy to samo zdarzenie
bazowe występuje w kilku miejscach (opcja **Powtórzona etykieta = to samo
zdarzenie**), wejścia bramek nie są niezależne i prawdopodobieństwa liczone
są dokładnie przez przegląd wszystkich $2^m$ stanów $m$ różnych zdarzeń
bazowych:

$$
P(\mathrm{TOP}) = \sum_{x:\ \mathrm{TOP}(x) = 1}\ \prod_{i=1}^{m} p_i^{x_i} (1 - p_i)^{1 - x_i}
$$

**Minimalne przekroje** $K_1, \dots, K_r$ – minimalne zbiory zdarzeń
bazowych, których łączne zajście powoduje zdarzenie szczytowe; **rząd**
przekroju to liczba jego zdarzeń, $P(K_j) = \prod_{i \in K_j} p_i$.
Przybliżenie rzadkich zdarzeń i dolne oszacowanie (nota pod tabelą):

$$
\sum_j P(K_j) - \sum_{j<k} P(K_j \cap K_k) \;\le\; P(\mathrm{TOP}) \;\le\; \sum_j P(K_j),
\qquad P(K_j \cap K_k) = \prod_{i \in K_j \cup K_k} p_i
$$

**Ranking ważności zdarzeń** – istotność Birnbauma i istotność krytyczna
zdarzenia $i$; kolejność według istotności krytycznej:

$$
I_B(i) = P(\mathrm{TOP} \mid p_i = 1) - P(\mathrm{TOP} \mid p_i = 0), \qquad
I_{CR}(i) = \frac{p_i\, I_B(i)}{P(\mathrm{TOP})}
$$

## Literatura

- Barlow, R. E., Proschan, F. (1975). *Statistical Theory of Reliability and
  Life Testing*. New York: Holt, Rinehart and Winston.
- Birnbaum, Z. W. (1969). On the importance of different components in a
  multicomponent system. W: P. R. Krishnaiah (red.), *Multivariate
  Analysis II* (s. 581–592). New York: Academic Press.
- Gigerenzer, G., Hoffrage, U. (1995). How to improve Bayesian reasoning
  without instruction: frequency formats. *Psychological Review*, 102,
  684–704.
- Kaplan, E. L., Meier, P. (1958). Nonparametric estimation from incomplete
  observations. *Journal of the American Statistical Association*, 53,
  457–481.
- Meeker, W. Q., Escobar, L. A. (1998). *Statistical Methods for Reliability
  Data*. New York: Wiley.
- Rausand, M., Høyland, A. (2004). *System Reliability Theory* (wyd. 2).
  Hoboken: Wiley.
