# Rozkłady

Grupa **Analizy → Rozkłady**: prawdopodobieństwa i kwantyle rozkładów
teoretycznych (odpowiednik tablic statystycznych) wraz z wykresem
z zaznaczonym obszarem.

| Rozkłady ciągłe | Rozkłady dyskretne |
|---|---|
| normalny, t, χ², F | dwumianowy, Poissona |
| wykładniczy, gamma, Weibulla | geometryczny, ujemny dwumianowy |

## Dwa tryby pracy

- **Oblicz prawdopodobieństwo** (tryb dystrybuanty): dane wejściowe:
  `x1` (i `x2`); wynik: P(X ≤ x1), P(X ≥ x1) albo P(x1 ≤ X ≤ x2).
- **Oblicz kwantyl(e)** (tryb kwantyli): dane wejściowe:
  prawdopodobieństwo `p`; wynik: kwantyl kumulatywny albo kwantyle
  przedziału centralnego (np. wartości krytyczne testu dwustronnego).

Parametry rozkładu (np. średnia i odchylenie standardowe rozkładu
normalnego, liczba stopni swobody rozkładu t) ustawia się w panelu opcji.

## Dane empiryczne obok rozkładu

Opcja **Dane empiryczne**: histogram wybranej zmiennej z arkusza na tle
rozkładu teoretycznego, do oceny dopasowania rozkładu do danych.

Format liczb w wynikach odpowiada ustawieniom programu.
