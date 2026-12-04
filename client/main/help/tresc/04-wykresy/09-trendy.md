# Trendy

Grupa **Wykresy → Trendy**: zmiana wartości wzdłuż uporządkowanej osi
(czas, kolejne pomiary, poziomy dawki). Opcje tytułów, osi i legendy:
[Edycja wykresu](02-edycja-wykresu.md).

| Wykres | Dane | Zastosowanie |
|---|---|---|
| Wykres liniowy | zmienna osi X, zmienna wartości, opcjonalnie grupa | przebieg wartości lub średnich w kolejnych punktach |
| Wykres warstwowy | zmienna osi X, zmienna wartości, opcjonalnie grupa | przebieg sum i udziałów składników |

## Wykres liniowy

Pola: **Oś X**, **Oś Y**, **Zmienna grupująca** (osobna linia dla każdej
grupy). Opcja **Wyświetlanie danych**:

| Wyświetlanie danych | Wykres |
|---|---|
| Poszczególne punkty (domyślnie) | każdy wiersz danych jako punkt; punkty połączone w kolejności wartości X; dla danych z jedną obserwacją na punkt osi (np. szereg czasowy) |
| Dane zagregowane | dla każdej wartości X (i grupy) jeden punkt: średnia albo mediana; dla danych z wieloma obserwacjami na punkt osi (np. pomiary w kolejnych tygodniach) |

| Opcja | Działanie |
|---|---|
| Pokaż linie, Rozmiar linii | linia łącząca punkty (domyślnie włączona, 0,5) |
| Pokaż punkty, Rozmiar punktu | znaczniki punktów (domyślnie włączone, 2) |
| Zagregowany | **Średnia** (domyślnie) albo **Mediana**; tylko dane zagregowane |
| Słupki błędów | **Żadne** (domyślnie), **Odchylenie standardowe**, **Błąd standardowy**, **Przedział ufności**; tylko dane zagregowane |
| Szerokość (przedziału) | poziom ufności w procentach (domyślnie 95) |
| Szerokość paska błędu, Rozmiar linii paska błędu | wymiary słupka błędu |
| Szerokość odstępów | przesunięcie linii grup względem siebie w poziomie (domyślnie 0,5), aby słupki błędów się nie nakładały |
| Różne kolory, Różne typy linii, Różne typy punktów | sposób rozróżnienia grup: kolor (domyślnie), rodzaj linii, kształt punktu; rodzaj linii i kształt punktu pozwalają odczytać wykres w druku czarno-białym |
| Przerzuć osie | zamiana osi X i Y |

Słupki błędów obliczane są ze wzorów dla średniej: $s$, $s/\sqrt{n}$
albo $t_{1-\alpha/2,\;n-1}\cdot s/\sqrt{n}$ (jak w
[wykresie punktowym grup](05-porownania.md#wykres-punktowy-grup)), także
gdy punkt wykresu jest medianą.

## Wykres warstwowy

Pola: **Zmienna X** (liczbowa, np. rok), **Zmienna Y**, **Zmienna
grupująca**. Obszar między linią a osią X jest wypełniony; dane
porządkowane są według X.

| Opcja | Działanie |
|---|---|
| Kumuluj obszary | warstwy grup ułożone jedna na drugiej (domyślnie włączone): górna krawędź to suma grup, grubość warstwy – wartość grupy; bez tej opcji warstwy nakładają się, każda od zera |
| Przezroczystość obszaru | domyślnie 0,6; przy warstwach nakładających się dolne pozostają widoczne |
| Rozmiar linii | grubość krawędzi warstwy (domyślnie 0,5) |

Warstwy skumulowane pokazują sumę i udział składników; zmianę pojedynczej
grupy (poza najniższą) trudno odczytać, ponieważ jej podstawa także się
zmienia. Do porównania przebiegów grup służy wykres liniowy z
**Zmienną grupującą**. Każda grupa powinna mieć wartości w tych samych
punktach osi X.
