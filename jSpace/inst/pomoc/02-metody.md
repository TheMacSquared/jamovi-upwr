# Metody i wzory modułu jSpace

Wzory i algorytmy stosowane w analizach grupy **Analizy → Kosmos**. Opis
pól i opcji: [Przegląd modułu jSpace](01-przeglad.md).

## Orbita satelity (TLE / SGP4)

### Elementy orbitalne

Z elementów TLE odczytywane są: inklinacja $i$, ekscentryczność $e$
i średni ruch $n$ (obiegi na dobę). Wielkości pochodne:

$$
T = \frac{1440}{n}\ \text{[min]}, \qquad
a = \left(\frac{\mu}{\omega^2}\right)^{1/3}, \qquad
\omega = \frac{2\pi n}{86\,400}\ \text{[rad/s]}
$$

$\mu = 398\,600{,}4418\ \text{km}^3/\text{s}^2$ – stała grawitacyjna Ziemi
(III prawo Keplera). Średnia wysokość: $h = a - 6371$ km (średni promień
Ziemi).

### Propagacja

Położenie i prędkość satelity w kolejnych chwilach (co **Krok czasowy**,
przez **Czas propagacji**) wyznacza model SGP4 (orbity bliskie, okres
poniżej 225 min) albo SDP4 (orbity dalekie), z uwzględnieniem współczynnika
oporu $B^*$ z TLE. Funkcja R: `asteRisk::sgdp4()`.

### Współrzędne geograficzne

Położenie $\mathbf{r} = (x, y, z)$ w układzie TEME przelicza się
w przybliżeniu sferycznym:

$$
\varphi = \arcsin\frac{z}{\lvert \mathbf{r} \rvert}, \qquad
\lambda = \operatorname{atan2}(y, x) - \theta_{\text{GMST}}, \qquad
h = \lvert \mathbf{r} \rvert - 6371\ \text{km}
$$

$\theta_{\text{GMST}}$ – średni czas gwiazdowy Greenwich w stopniach, dla
$d$ dni od epoki J2000 i $T_c = d/36\,525$:

$$
\theta_{\text{GMST}} = 280{,}46061837 + 360{,}98564736629\,d + 0{,}000387933\,T_c^2 - \frac{T_c^3}{38\,710\,000}
$$

Długość $\lambda$ sprowadza się do przedziału $[-180°, 180°)$.
**Statystyki opisowe orbity**: $n$, średnia, SD, minimum i maksimum
wysokości $h$ i prędkości $\lvert \mathbf{v} \rvert$.

## Porównanie grup satelitów

$k$ grup, $N$ obserwacji.

- **ANOVA (test F)** – jednoczynnikowa analiza wariancji (wzory
  w [ANOVA](../03-analizy/05-anova.md#test-f)); wielkość efektu
  $\eta^2 = SS_{\text{między}} / SS_{\text{ogółem}}$,
- **Kruskal-Wallis** – test na rangach (wzór w
  [ANOVA](../03-analizy/05-anova.md#test-kruskala-wallisa)); wielkość
  efektu

$$
\varepsilon^2 = \frac{H}{(N^2 - 1)/(N + 1)} = \frac{H}{N - 1}
$$

Funkcje R: `stats::aov()`, `stats::kruskal.test()`.

## Mapa punktowa i statystyki regionalne

**Statystyki według państw** – złączenie przestrzenne: każdy punkt
$(\lambda, \varphi)$ przypisywany jest do państwa, którego wielokąt go
zawiera (granice Natural Earth, geometria płaska; punkt na granicy –
pierwsze pasujące państwo; punkty poza lądem – „(poza lądem)”). Dla każdego
państwa: liczba punktów, średnia i SD wartości. Funkcja R:
`sf::st_intersects()`.

**Korelacja wartości z szerokością geograficzną** – r Pearsona z testem t
(wzór w [Regresja](../03-analizy/06-regresja.md#r-pearsona)).

**Kartogram (państwa)** – państwa wypełnione kolorem według **Agregacji**:
średnia, mediana albo liczba punktów.

## Autokorelacja przestrzenna

$n$ punktów, wartości $x_i$, $z_i = x_i - \bar{x}$. Dla współrzędnych
geograficznych odległość mierzona jest po powierzchni kuli (promień 6371 km),
dla płaskich jest euklidesowa.

**I Morana** z wagami $w_{ij} = 1/k_i$ dla $k_i$ sąsiadów punktu $i$ i 0 dla
pozostałych; $n_0$ – liczba punktów, które mają sąsiadów:

$$
I = \frac{n}{n_0} \cdot \frac{\sum_i \sum_j w_{ij} z_i z_j}{\sum_i z_i^2},
\qquad E(I) = -\frac{1}{n - 1}
$$

Wartości większe od $E(I)$ – sąsiedzi są do siebie podobni; mniejsze – sąsiedzi
różnią się bardziej niż przypadkowe punkty.

**Test permutacyjny** – wartości są $B$ razy losowo przestawiane między
punktami; $z$ to różnica $I - E(I)$ podzielona przez SD z permutacji, a wartość
p jest dwustronna:

$$
p = \frac{1 + \#\{b : \lvert I_b - E(I) \rvert \ge \lvert I - E(I) \rvert\}}{B + 1}
$$

**Zmienne wyjaśniające** – te same obliczenia dla reszt z regresji liniowej.
Przestawiane są reszty, więc wartość p jest przybliżona.

**Wykres Morana** – $z_i$ i średnia $z_j$ u sąsiadów, z prostą regresji. Gdy
każdy punkt ma sąsiadów, nachylenie prostej równa się $I$.

**Wariogram empiryczny** – dla par punktów w klasie odległości $h$, $N(h)$ – ich
liczba:

$$
\hat\gamma(h) = \frac{1}{2 N(h)} \sum_{(i,j) \in h} (x_i - x_j)^2
$$

Klasy mają równą szerokość do **Największej odległości**, domyślnie do jednej
trzeciej największej odległości między punktami. Linia przerywana to wariancja
wartości. Przy ponad 2000 punktów wariogram liczony jest z 2000 wylosowanych.

## Statystyki rastra (NDVI)

Wskaźnik NDVI (znormalizowany różnicowy wskaźnik wegetacji) z odbicia
w bliskiej podczerwieni (NIR) i w czerwieni (RED):

$$
NDVI = \frac{NIR - RED}{NIR + RED} \in [-1,\ 1]
$$

Wartości bliskie 1 – gęsta roślinność, bliskie 0 lub ujemne – brak
roślinności, woda. Raster przykładowy zawiera gotowe wartości NDVI.

**Statystyki opisowe rastra** – dla komórek z wartościami: liczba, średnia,
SD, minimum, kwartyle (kwantyle typu 7), maksimum. **Odsetek komórek
powyżej progu** – $\#\{w > c\}/n$ dla **Progu** $c$ (domyślnie 0,4).

W trybie **Kolumny arkusza** raster budowany jest z punktów
$(x, y, \text{wartość})$ ułożonych w regularnej siatce
(`terra::rast(type = "xyz")`). Mapa rastra w układzie geograficznym
skalowana jest współczynnikiem $1/\cos\bar{\varphi}$, aby zachować proporcje.

## Klasyfikacja pokrycia terenu

**Podział danych** – losowy podział obserwacji: **Procent danych
treningowych** (domyślnie 70) do zbioru treningowego, reszta do testowego;
**Ziarno losowe** zapewnia powtarzalność.

### k najbliższych sąsiadów (k-NN)

Predyktory standaryzowane średnimi i odchyleniami ze zbioru
treningowego (te same parametry stosowane do zbioru testowego):

$$
z_j = \frac{x_j - \bar{x}_j^{\text{tren}}}{s_j^{\text{tren}}}, \qquad
d(\mathbf{z}, \mathbf{z}') = \sqrt{\sum_j (z_j - z_j')^2}
$$

Obserwacja testowa otrzymuje klasę najczęstszą wśród $k$ najbliższych
(w odległości euklidesowej) obserwacji treningowych (remisy rozstrzygane
losowo). Funkcja R: `class::knn()`. Liczba $k$ nie może przekroczyć
liczebności zbioru treningowego; większa jest do niej zmniejszana.

### Drzewo decyzyjne

Drzewo klasyfikacyjne CART: dane dzielone są rekurencyjnie według
predyktora i progu, które najbardziej zmniejszają nieczystość Giniego
węzłów:

$$
G = 1 - \sum_c p_c^2
$$

$p_c$ – udział klasy $c$ w węźle. Wyniki zawierają reguły drzewa. Funkcja
R: `rpart::rpart(method = "class")`.

### Jakość klasyfikacji

Na zbiorze testowym; $m_{cc'}$ – liczba obserwacji klasy $c$ zaliczonych
do klasy $c'$ (macierz pomyłek):

$$
\text{trafność} = \frac{\sum_c m_{cc}}{\sum_{c,c'} m_{cc'}}, \qquad
\text{czułość}_c = \frac{m_{cc}}{\sum_{c'} m_{cc'}}, \qquad
\text{precyzja}_c = \frac{m_{cc}}{\sum_{c'} m_{c'c}}
$$

**Przedział ufności trafności** – 95% przedział Wilsona dla proporcji poprawnych
klasyfikacji w zbiorze testowym.

**Zawsze najczęstsza klasa** – trafność w zbiorze testowym, gdy każdej
obserwacji przypisuje się klasę najczęstszą w zbiorze treningowym.

**Walidacja krzyżowa** – obserwacje dzielone są losowo na **Liczbę części**
o podobnym składzie klas. Każda część jest raz zbiorem testowym dla modelu
z pozostałych, a trafność to odsetek poprawnych klasyfikacji wszystkich
obserwacji.

**Wykres granicy decyzyjnej** – klasyfikator dopasowany ponownie do dwóch
pierwszych predyktorów i zastosowany do regularnej siatki punktów.

## Literatura

- Breiman, L., Friedman, J. H., Olshen, R. A., Stone, C. J. (1984).
  *Classification and Regression Trees*. Belmont: Wadsworth.
- Cover, T. M., Hart, P. E. (1967). Nearest neighbor pattern classification.
  *IEEE Transactions on Information Theory*, 13, 21–27.
- Hoots, F. R., Roehrich, R. L. (1980). *Models for Propagation of NORAD
  Element Sets* (Spacetrack Report No. 3). Colorado Springs: Aerospace
  Defense Command.
- Matheron, G. (1963). Principles of geostatistics. *Economic Geology*, 58,
  1246–1266.
- Moran, P. A. P. (1950). Notes on continuous stochastic phenomena.
  *Biometrika*, 37, 17–23.
- Rouse, J. W., Haas, R. H., Schell, J. A., Deering, D. W. (1974). Monitoring
  vegetation systems in the Great Plains with ERTS. *Third ERTS Symposium*,
  NASA SP-351, 309–317.
- Vallado, D. A., Crawford, P., Hujsak, R., Kelso, T. S. (2006). Revisiting
  Spacetrack Report #3. *AIAA/AAS Astrodynamics Specialist Conference*,
  AIAA 2006-6753.
