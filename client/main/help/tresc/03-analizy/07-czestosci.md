# Częstości

Grupa **Analizy → Częstości**: analiza zmiennych jakościowych, porównanie
liczności z oczekiwanymi, związek między dwiema zmiennymi.

Dane wejściowe: dane surowe (jeden wiersz = jedna obserwacja) albo dane
zliczone z kolumną liczności w polu **Liczności (opcjonalnie)**.

## Jedna zmienna

Test zgodności χ²: zgodność rozkładu kategorii z proporcjami oczekiwanymi
(domyślnie równymi albo podanymi). Wielkość efektu: w Cohena.
Sekcja **Zaawansowane**: reszty standaryzowane, poprawka ciągłości,
dokładny test wielomianowy dla małych prób, porównania post-hoc.

## Tabela kontyngencji

Dwie zmienne jakościowe (**Wiersze** i **Kolumny**), opcjonalnie
**Warstwy**. Test χ² niezależności, V Craméra, procenty w wierszach,
kolumnach lub ogółem, wykres. Sekcja **Zaawansowane**:

- liczebności oczekiwane, dokładny test Fishera, poprawka ciągłości,
  iloraz wiarygodności G²,
- reszty standaryzowane i porównania par wierszy (Holm),
- dla zmiennych porządkowych: test trendu, gamma Goodmana-Kruskala,
  tau-b Kendalla,
- dla tabeli 2×2: iloraz szans (OR), ryzyko względne (RR), różnica
  proporcji z przedziałami ufności.

## Próby zależne

Cecha jakościowa mierzona kilkakrotnie na tych samych jednostkach (np.
przed i po szkoleniu). Dwa pomiary: test McNemara; trzy i więcej: test
Q Cochrana. Wielkość efektu: iloraz szans par niezgodnych. Przykładowe
dane: zbiór **Szkolenie gospodarstw (przed-po)** w Bibliotece.
