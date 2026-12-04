# Profile

Grupa **Wykresy → Profile**: kilka zmiennych ilościowych (albo dwa
pomiary) przedstawionych razem dla grup lub obiektów. Opcje tytułów, osi
i legendy: [Edycja wykresu](02-edycja-wykresu.md).

| Wykres | Dane | Zastosowanie |
|---|---|---|
| Wykres radarowy | co najmniej 3 zmienne ilościowe, opcjonalnie zmienna grupująca | profil średnich na osiach rozłożonych po okręgu |
| Profil średnich | kilka zmiennych ilościowych, opcjonalnie zmienna grupująca | średnie zmiennych jako linie z przedziałami ufności |
| Wykres hantlowy | etykieta obiektu i dwa pomiary | wartość przed i po dla każdego obiektu |
| Wykres nachylenia | dwa pomiary, opcjonalnie etykiety | kierunek i wielkość zmiany każdego obiektu |

## Wykres radarowy

Pola: **Zmienne** (co najmniej 3), **Zmienna grupująca**. Program
uwzględnia obserwacje kompletne we wszystkich zmiennych. Każda zmienna
ma własną oś wychodzącą ze środka; pierwsza oś skierowana jest do góry,
kolejne zgodnie z ruchem wskazówek zegara. Wierzchołki wielokąta to
średnie przeskalowanych wartości – dla całej próby albo dla każdej grupy.

Zmienne mają różne jednostki i zakresy, dlatego przed obliczeniem
średnich każda zmienna $x$ jest sprowadzana do przedziału $[0;\,1]$
(środek wykresu – 0, zewnętrzny pierścień – 1). Sposób wybiera opcja
**Skalowanie osi**:

| Skalowanie osi | Wartość na osi |
|---|---|
| Min–maks obserwacji (domyślnie) | $\dfrac{x - x_{\min}}{x_{\max} - x_{\min}}$ |
| Odporny min–maks (percentyle 5–95) | $\dfrac{x - P_{5}}{P_{95} - P_{5}}$, obcięte do $[0;\,1]$; wartości skrajne nie zmieniają skali |
| Procent największej średniej grupowej | $\bar{x}_g / \max_h \bar{x}_h$ – średnia grupy jako ułamek największej średniej grupowej; wymaga zmiennej grupującej i wartości nieujemnych |
| Rangi percentylowe | $\dfrac{R(x) - 0{,}5}{n}$, gdzie $R(x)$ – ranga obserwacji (rangi wiązane uśrednione); średnia w całej próbie wynosi 0,5 |

Pod wykresem program podaje opis zastosowanej skali. Pole wielokąta
zależy od kolejności zmiennych i od skalowania, dlatego porównuje się
położenie wierzchołków na poszczególnych osiach, a nie pola.

| Opcja | Działanie |
|---|---|
| Przezroczystość wypełnienia | domyślnie 0,25 |
| Grubość linii | domyślnie 0,7 |
| Pokaż pierścienie siatki | pierścienie co 0,25 skali (domyślnie włączone) |
| Osobny radar dla każdej grupy | każda grupa na osobnym wykresie (do 3 w wierszu) zamiast nałożonych wielokątów |

## Profil średnich

Pola: **Zmienne**, **Zmienna grupująca**. Na osi poziomej kolejne
zmienne, na osi pionowej średnie; punkty jednej grupy połączone są linią.
Program uwzględnia obserwacje kompletne we wszystkich zmiennych, tak aby
każdy punkt profilu pochodził od tych samych osób.

| Skala | Wartości |
|---|---|
| Wartości oryginalne (domyślnie) | średnie w jednostkach zmiennych; wymaga wspólnej skali (np. pozycje kwestionariusza 1–5) |
| Standaryzowane (z) | $z = (x - \bar{x})/s$, gdzie $\bar{x}$ i $s$ obliczane są w całej próbie (nie w grupach); średnia 0 oznacza średnią próby |

| Słupki błędów | Połowa długości |
|---|---|
| Żadne | – |
| Błąd standardowy | $\mathrm{SE} = s_g/\sqrt{n_g}$ |
| 95% przedział ufności (domyślnie) | $t_{0{,}975,\;n_g-1}\cdot\mathrm{SE}$ |

$s_g$ i $n_g$ to odchylenie standardowe i liczebność w grupie. Opcje
**Grubość linii** (domyślnie 1) i **Rozmiar punktu** (domyślnie 3).

## Wykres hantlowy

Pola: **Zmienna kategorialna** (etykieta wiersza, np. kraj, oddział),
**Pierwszy pomiar**, **Drugi pomiar**. Każdy wiersz danych to jedna
„hantla”: dwa punkty (kolory według pomiaru) połączone odcinkiem.
Program pomija wiersze bez jednego z pomiarów.

| Kolejność | Porządek wierszy (od góry) |
|---|---|
| Według zmiany (domyślnie) | od największej różnicy $x_2 - x_1$ |
| Według pierwszego pomiaru | od największej wartości $x_1$ |
| Według drugiego pomiaru | od największej wartości $x_2$ |
| Jak w danych | kolejność wierszy w arkuszu |

Opcje: **Rozmiar punktu** (domyślnie 4), **Grubość linii** (domyślnie
1,5). Każda etykieta powinna występować w danych raz; dane z wieloma
obserwacjami na kategorię trzeba najpierw zagregować.

## Wykres nachylenia

Pola: **Pierwszy pomiar**, **Drugi pomiar**, **Etykiety (opcjonalne)**.
Dla każdego wiersza danych odcinek łączy wartość pierwszego pomiaru (lewa
oś) z wartością drugiego (prawa oś). Kolor odcinka oznacza kierunek
zmiany: **Wzrost** ($x_2 > x_1$), **Spadek** ($x_2 < x_1$), **Bez
zmian**.

| Opcja | Działanie |
|---|---|
| Pokaż etykiety | etykiety obiektów przy końcach odcinków (domyślnie włączone; wymaga pola Etykiety) |
| Przezroczystość linii | domyślnie 0,8 |
| Grubość linii | domyślnie 1 |

Przy wielu obiektach odcinki nakładają się; dla dużej próby czytelniejszy
jest [wykres hantlowy](#wykres-hantlowy) z sortowaniem albo wykres
rozrzutu pomiarów.
