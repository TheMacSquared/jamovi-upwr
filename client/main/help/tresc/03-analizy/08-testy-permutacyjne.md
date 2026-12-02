# Testy permutacyjne

Grupa **Analizy → Testy permutacyjne**: odpowiedniki testów t bez założenia
o kształcie rozkładu danych. Rozkład statystyki przy prawdziwej hipotezie
zerowej wyznacza się przez wielokrotne przestawianie danych (permutacje)
zamiast z rozkładu t.

## Wybór analizy

| Analiza | Hipoteza zerowa | Statystyka testowa $T$ | Przestawianie danych |
|---|---|---|---|
| Jedna próba | rozkład symetryczny wokół $\mu_0$ | $\bar{x} - \mu_0$ | losowa zmiana znaków odchyleń |
| Dwie grupy | wymienialność obserwacji między grupami | $\bar{x}_1 - \bar{x}_2$ | losowe przetasowanie etykiet grup |
| Próby sparowane | rozkład różnic symetryczny wokół 0 | $\bar{d}$ | losowa zmiana znaków różnic |

Pola danych jak w [Testy t](04-testy-t.md): **Zmienne** i **Wartość
testowa** (jedna próba), **Zmienne** i **Zmienna grupująca** o dwóch
poziomach (dwie grupy; różnica: pierwszy poziom minus drugi), **Pary
zmiennych** (próby sparowane; $d_i$ = pierwsza zmienna minus druga, tylko
pary bez braków).

## Jedna próba i próby sparowane

Odchylenia $u_i = x_i - \mu_0$ (dla prób sparowanych $u_i = d_i$,
$\mu_0 = 0$). Przy hipotezie zerowej znak każdego odchylenia jest równie
prawdopodobny, więc każdy układ znaków

$$
T^{*} = \frac{1}{n}\sum_{i=1}^{n} \varepsilon_i\, u_i, \qquad
\varepsilon_i \in \{-1,\ +1\}
$$

jest równie prawdopodobny. Wszystkich układów jest $2^n$.

## Dwie grupy

Przy hipotezie zerowej przydział obserwacji do grup jest dowolny. Każdy
podział $N = n_1 + n_2$ obserwacji na grupy o liczebnościach $n_1$ i $n_2$
daje wartość

$$
T^{*} = \bar{x}^{*}_1 - \bar{x}^{*}_2
$$

Wszystkich podziałów jest $\binom{N}{n_1}$.

## Wartość p

$b$ – liczba układów ze statystyką co najmniej tak skrajną jak obserwowana
$T_{\text{obs}}$, zależnie od opcji **Hipoteza alternatywna**:

| Wartość opcji | Układ skrajny |
|---|---|
| Dwustronna (≠) (domyślnie) | $\lvert T^{*} \rvert \ge \lvert T_{\text{obs}} \rvert$ |
| Większa (>) | $T^{*} \ge T_{\text{obs}}$ |
| Mniejsza (<) | $T^{*} \le T_{\text{obs}}$ |

Porównania wykonuje się z tolerancją numeryczną, aby układy równe
obserwowanemu były zawsze wliczane.

### Monte Carlo

Metoda domyślna. Losuje się $B$ układów (opcja **Liczba permutacji
(Monte Carlo)**, domyślnie 10 000):

$$
p = \frac{b + 1}{B + 1}
$$

Dodanie 1 w liczniku i mianowniku uwzględnia układ obserwowany; wartość p
nigdy nie jest równa 0. **Ziarno generatora** – liczba dodatnia daje
powtarzalny wynik; 0 – wynik zmienia się nieznacznie między uruchomieniami.

### Test dokładny

Opcja **Test dokładny (wszystkie układy, gdy wykonalny)**: wyliczenie
wszystkich $B$ układów (układ obserwowany jest wśród nich):

$$
p = \frac{b}{B}
$$

Wykonalny dla $n \le 20$ (jedna próba, próby sparowane; $2^{20}$ układów)
oraz $\binom{N}{n_1} \le 100\,000$ (dwie grupy). Przy większej liczbie
układów program stosuje Monte Carlo i zaznacza to w uwadze pod tabelą.

## Wykres rozkładu permutacyjnego

Opcja domyślnie włączona. Histogram wartości $T^{*}$; linia przerywana –
wartość obserwowana; wyróżnione słupki – układy co najmniej tak skrajne
(obszar wliczany do wartości p).

## Literatura

- Edgington, E. S., Onghena, P. (2007). *Randomization Tests* (wyd. 4).
  Boca Raton: Chapman & Hall/CRC.
- Good, P. I. (2005). *Permutation, Parametric and Bootstrap Tests of
  Hypotheses* (wyd. 3). New York: Springer.
- Phipson, B., Smyth, G. K. (2010). Permutation p-values should never be zero:
  calculating exact p-values when permutations are randomly drawn.
  *Statistical Applications in Genetics and Molecular Biology*, 9(1), 39.
