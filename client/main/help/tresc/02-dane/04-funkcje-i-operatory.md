# Funkcje i operatory

Funkcje i operatory są dostępne w formułach zmiennych wyliczonych
i filtrów oraz w regułach zmiennych przekształconych. Lista funkcji
z opisami jest wyświetlana także po naciśnięciu przycisku **fx** obok pola
formuły.

## Operatory

| Operator | Znaczenie | Przykład |
|---|---|---|
| `+ - * /` | dodawanie, odejmowanie, mnożenie, dzielenie | `(a + b) / 2` |
| `^` lub `**` | potęgowanie | `wzrost^2` |
| `//` | dzielenie całkowite | `minuty // 60` |
| `%` | reszta z dzielenia | `rok % 4` |
| `+` (tekst) | łączenie tekstu | `imie + " " + nazwisko` |
| `== !=` | równe, różne | `plec == "K"` |
| `< <= > >=` | porównania | `wiek >= 18` |
| `and`, `or`, `not` | koniunkcja, alternatywa, negacja | `wiek > 60 and cukrzyca == 1` |

- Dzielenie przez zero daje brak danych.
- Brak danych w działaniu arytmetycznym daje brak danych.
- Logika z brakami danych jest trójwartościowa: `brak or prawda` daje
  prawdę, `brak and fałsz` daje fałsz, `brak or fałsz` i `brak and prawda`
  dają brak.
- `and` wiąże mocniej niż `or`; kolejność zmienia się nawiasami.

## Argumenty nazwane

- `group_by=zmienna`: wartość liczona osobno w każdej grupie
  (funkcje z przedrostkiem V oraz `Z`, `SCALE`, `ABSZ`).
- `ignore_missing=1`: braki danych pomijane zamiast dawać brak wyniku.
- `min_valid=k`: wynik tylko wtedy, gdy co najmniej `k` wartości
  nie jest brakiem.

## Funkcje matematyczne

| Funkcja | Wynik |
|---|---|
| `ABS(x)` | wartość bezwzględna |
| `EXP(x)` | e do potęgi x |
| `LN(x)` | logarytm naturalny |
| `LOG10(x)` | logarytm dziesiętny |
| `SQRT(x)` | pierwiastek kwadratowy |
| `ROUND(x, digits=0)` | zaokrąglenie do `digits` miejsc po przecinku |
| `FLOOR(x)` | zaokrąglenie w dół do liczby całkowitej |
| `CEILING(x)` | zaokrąglenie w górę do liczby całkowitej |
| `INT(x)` | część całkowita liczby |

## Funkcje statystyczne w wierszu

Wynik obliczany z kilku wartości w tym samym wierszu (np. z kilku pytań
ankiety).

| Funkcja | Wynik |
|---|---|
| `MEAN(a, b, …, ignore_missing=0, min_valid=0)` | średnia |
| `SUM(a, b, …, ignore_missing=0, min_valid=0)` | suma |
| `STDEV(a, b, …, ignore_missing=0)` | odchylenie standardowe |
| `VAR(a, b, …, ignore_missing=0)` | wariancja |
| `MIN(a, b, …)`, `MAX(a, b, …)` | najmniejsza, największa wartość (braki pomijane) |
| `COUNT(a, b, …)` | liczba wartości niebędących brakiem |

## Funkcje statystyczne zmiennej

Wynik obliczany z całej kolumny (albo z każdej grupy przy `group_by`)
i powtarzany w każdym wierszu.

| Funkcja | Wynik |
|---|---|
| `VMEAN(x)` | średnia |
| `VMED(x)` | mediana |
| `VMODE(x)` | dominanta |
| `VSUM(x)` | suma |
| `VSTDEV(x)` | odchylenie standardowe |
| `VVAR(x)` | wariancja |
| `VSE(x)` | błąd standardowy średniej |
| `VMAD(x)` | odchylenie medianowe (MAD) |
| `VMADR(x)` | odporne odchylenie medianowe |
| `VMIN(x)`, `VMAX(x)` | wartość najmniejsza, największa |
| `VN(x)` | liczba obserwacji niebędących brakiem |
| `VROWS(x)` | liczba wierszy |

## Standaryzacja, rangi i wartości odstające

| Funkcja | Wynik |
|---|---|
| `Z(x)`, `SCALE(x)` | wartość standaryzowana: (x − średnia) / odchylenie standardowe |
| `ABSZ(x)` | wartość bezwzględna z `Z(x)` |
| `MAXABSZ(x1, x2, …)` | największa z wartości `ABSZ` kilku zmiennych |
| `RANK(x)` | ranga (średnia ranga dla wartości równych) |
| `BOXCOX(x, lambda)` | przekształcenie Boxa-Coxa; bez `lambda` parametr jest szacowany z danych |
| `IQR(x)` | położenie względem pudełka: 0 wewnątrz, poza pudełkiem odległość od kwartyla w jednostkach IQR; wartości bezwzględne powyżej 1,5 leżą poza wąsami wykresu pudełkowego |
| `ABSIQR(x)` | wartość bezwzględna z `IQR(x)` |
| `MAXABSIQR(x1, x2, …)` | największa z wartości `ABSIQR` kilku zmiennych |

## Funkcje logiczne

| Funkcja | Wynik |
|---|---|
| `IF(warunek, wartość, inaczej)` | `wartość`, gdy warunek jest prawdziwy, w przeciwnym razie `inaczej` |
| `IFMISS(x, wartość, inaczej)` | `wartość`, gdy `x` jest brakiem, w przeciwnym razie `inaczej` |
| `NOT(x)` | negacja: 1 dla fałszu, 0 dla prawdy |
| `FILTER(x, warunek)` | `x`, gdy warunek jest prawdziwy, w przeciwnym razie brak |

Funkcje `IF` można zagnieżdżać:
`IF(wynik >= 90, "bdb", IF(wynik >= 70, "db", "dst"))`.

Kategoria zmiennej z etykietami zachowuje etykietę: gdy płeć ma kody
1 = K i 2 = M, `IF(wiek > 60, plec, 9)` daje K, M i 9. Liczba oznacza kod
kategorii, tak jak w `plec == 1`, więc `IF(wiek > 60, plec, 1)` daje K albo M.

## Funkcje tekstowe

| Funkcja | Wynik |
|---|---|
| `TEXT(x)` | wartość jako tekst |
| `VALUE(tekst)` | tekst jako liczba (brak, gdy zamiana jest niemożliwa) |
| `SPLIT(x, sep=',', piece)` | fragment tekstu o numerze `piece` po podziale separatorem `sep` |
| `CONTAINS(element, tekst)` | 1, gdy `element` występuje w `tekst`, w przeciwnym razie 0; dopuszcza kilka elementów i tekstów |

## Data i czas

Rozpoznawane zapisy: godziny `8:15`, `08:15:30`; daty `2026-10-22`,
`22.10.2026`, `22-10-2026`, `22/10/2026` (dzień przed miesiącem); data
z godziną `2026-10-22 08:15`. Zapis nierozpoznany daje brak danych.
Jednostki `unit`: `'s'`, `'min'`, `'h'`, `'d'`.

| Funkcja | Wynik |
|---|---|
| `TIMEDIFF(start, koniec, unit='min')` | czas od `start` do `koniec`; przy samych godzinach koniec wcześniejszy niż początek oznacza następny dzień |
| `TIMEVALUE(x, unit='min')` | czas od północy |
| `TIME(x, unit='min')` | liczba jednostek zamieniona na godzinę, np. 495 → 08:15 |
| `DATEVALUE(x, format)` | liczba dni od 1 stycznia 1970; `format` (np. `'%d/%m/%Y'`) tylko dla innych zapisów |
| `DATETIMEVALUE(x)` | liczba dni od 1 stycznia 1970 z godziną jako ułamkiem doby |
| `DATE(x, format='%Y-%m-%d')` | liczba dni zamieniona na datę |
| `YEAR(x)`, `MONTH(x)`, `DAY(x)` | rok, miesiąc (1–12), dzień miesiąca |
| `WEEKDAY(x)` | dzień tygodnia: 1 = poniedziałek, 7 = niedziela |
| `HOUR(x)`, `MINUTE(x)` | godzina, minuta |

## Odwołania i wiersze

| Funkcja | Wynik |
|---|---|
| `ROW()` | numer wiersza |
| `OFFSET(x, n)` | wartość `x` z wiersza przesuniętego o `n` |
| `MATCH(x, w1, w2, …)` | numer pozycji `x` na liście `w1, w2, …` |
| `HLOOKUP(n, w1, w2, …, ignore_missing=0)` | wartość z pozycji `n` listy `w1, w2, …` |

## Losowanie

Wartości losowe są generowane na nowo przy każdym przeliczeniu.

| Funkcja | Wynik |
|---|---|
| `NORM(średnia, sd)` | wartość z rozkładu normalnego |
| `UNIF(od, do)` | wartość z rozkładu jednostajnego |
| `BETA(alfa, beta)` | wartość z rozkładu beta |
| `GAMMA(kształt, skala)` | wartość z rozkładu gamma |
| `SAMPLE(x, n, otherwise=NA)` | `x` w `n` losowo wybranych wierszach, w pozostałych `otherwise` |

Przykład podziału na zbiór uczący i testowy:
`SAMPLE("uczący", 100, "testowy")`.
