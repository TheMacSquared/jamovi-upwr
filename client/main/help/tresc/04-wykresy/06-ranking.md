# Ranking

Grupa **Wykresy → Ranking**: porównanie wartości (liczebności, średnich,
sum) między kategoriami, zwykle uporządkowanymi według wielkości. Opcje
tytułów, osi i legendy: [Edycja wykresu](02-edycja-wykresu.md).

| Wykres | Dane | Zastosowanie |
|---|---|---|
| Wykres słupkowy | zmienna kategorialna, zmienna ciągła z grupami, gotowe liczebności albo kilka zmiennych | liczebności lub średnie w kategoriach |
| Wykres lizakowy | zmienna kategorialna, opcjonalnie zmienna wartości | ranking kategorii; mniej „tuszu” niż słupki |
| Kolisty wykres słupkowy | jak wyżej | ranking w układzie biegunowym |
| Chmura słów | zmienna tekstowa, opcjonalnie liczebności | częstość słów lub kategorii |

## Wykres słupkowy

Opcja **Typ zmiennej** określa rodzaj danych i zestaw pól.

| Typ zmiennej | Pola | Wysokość słupka |
|---|---|---|
| Kategorialne | **Zmienna kategorialna**, **Zmienna grupująca** | liczba obserwacji w kategorii |
| Ciągła (domyślnie) | **Zmienna ciągła**, **Zmienna grupująca 1**, **Zmienna grupująca 2** | średnia zmiennej w grupie |
| Liczebności | **Liczebności** (kolumna z gotowymi wartościami), **Etykiety**, **Zmienna grupująca** | wartość z kolumny |
| Kilka zmiennych | **Zmienne**, **Kategoria**, **Pokaż**, **Zmienna grupująca** | udział lub liczba obserwacji z wybraną kategorią w każdej zmiennej |

Typ **Kilka zmiennych** służy do zestawienia wielu pytań o tej samej
skali odpowiedzi (np. Tak/Nie). Dla każdej zmiennej z listy obliczana
jest wartość dla kategorii wybranej w polu **Kategoria** (domyślnie
druga kategoria pierwszej zmiennej, np. „Tak” przy porządku Nie, Tak):

| Pokaż | Wartość |
|---|---|
| Udział (%) | $100\cdot k/n$, gdzie $k$ – liczba obserwacji z wybraną kategorią, $n$ – liczba obserwacji bez braku danych w tej zmiennej |
| Liczebność | $k$ |

Opcja **Wyklucz przypadki listwise** ogranicza obliczenia do obserwacji
kompletnych we wszystkich zmiennych, dzięki czemu każdy słupek ma ten sam
mianownik $n$.

| Opcja | Działanie |
|---|---|
| Szerokość | szerokość słupka (domyślnie 0,9) |
| Etykiety wartości | wartość nad słupkiem |
| Słupki błędów | tylko typ **Ciągła**: **Żadne** (domyślnie), **Odchylenie standardowe**, **Błąd standardowy**, **Przedział ufności** |
| Szerokość (przedziału) | poziom ufności w procentach (domyślnie 95) |
| Szerokość paska błędu, Rozmiar linii paska błędu | wymiary słupka błędu (domyślnie 0,1 i 0,5) |

Słupki błędów obliczane są tak samo jak w
[wykresie punktowym grup](05-porownania.md#wykres-punktowy-grup):
$s$, $s/\sqrt{n}$ albo $t_{1-\alpha/2,\;n-1}\cdot s/\sqrt{n}$.
Słupek średniej ukrywa rozkład obserwacji; przy małych grupach
[wykres punktowy grup](05-porownania.md#wykres-punktowy-grup) przedstawia
te same średnie razem z danymi.

## Wykres lizakowy

Pola: **Zmienna** (kategorie), **Zmienna wartości (opcjonalna)**. Bez
zmiennej wartości długość „lizaka” to liczba obserwacji w kategorii;
ze zmienną wartości – jej podsumowanie w kategorii wybrane w opcji
**Podsumowanie**: **Średnia** (domyślnie), **Suma**, **Mediana**.

| Opcja | Działanie |
|---|---|
| Sortuj według wartości | kategorie od największej do najmniejszej wartości (domyślnie włączone); bez tej opcji – kolejność poziomów zmiennej |
| Grubość linii | domyślnie 0,7 |
| Rozmiar punktu | domyślnie 3 |
| Przerzuć osie | kategorie na osi pionowej, największa wartość na górze |

## Kolisty wykres słupkowy

Pola i opcja **Podsumowanie** jak w wykresie lizakowym. Słupki
rozchodzą się promieniście od środka; długość słupka jest proporcjonalna
do wartości.

| Opcja | Działanie |
|---|---|
| Sortuj według wartości | kolejność od największej wartości (domyślnie włączone) |
| Szerokość słupka | domyślnie 0,9 |
| Wielkość pustego środka | promień pustego koła w środku jako ułamek największej wartości (domyślnie 0,35) |
| Pokaż etykiety wartości | wartość zaokrąglona do 1 miejsca po przecinku przy końcu słupka |

Słupki zewnętrzne zajmują większe pole niż słupki wewnętrzne o tej samej
długości, a kąt między słupkami utrudnia porównanie długości. Wykres
liniowy układ (słupkowy, lizakowy) pozwala na dokładniejsze porównanie
wartości.

## Chmura słów

Pola: **Zmienna** (słowa lub kategorie), **Liczebności (opcjonalne)**.
Bez liczebności częstość $f$ słowa to liczba jego wystąpień w zmiennej;
z liczebnościami – suma wartości dla danego słowa. Słowa o częstości
niedodatniej są pomijane.

Rozmiar czcionki słowa (w punktach):
$$r = r_{\min} + (r_{\max} - r_{\min})\sqrt{\frac{f}{f_{\max}}},$$
gdzie $r_{\min}$, $r_{\max}$ – najmniejszy i największy rozmiar czcionki,
$f_{\max}$ – największa częstość. Pierwiastek sprawia, że pole zajmowane
przez słowo jest w przybliżeniu proporcjonalne do częstości. Kolory słów
nie niosą informacji.

| Opcja | Działanie |
|---|---|
| Maksymalna liczba słów | liczba najczęstszych słów na wykresie (domyślnie 50) |
| Najmniejszy rozmiar czcionki, Największy rozmiar czcionki | $r_{\min}$ i $r_{\max}$ (domyślnie 8 i 28) |

Chmura słów przedstawia częstości w przybliżeniu; do odczytu wartości
służy [tabela częstości](../03-analizy/07-czestosci.md).
