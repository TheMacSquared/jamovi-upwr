# Drzewo błędów (FTA)

Analiza **Analizy → Ryzyko → Drzewo błędów (FTA)** liczy prawdopodobieństwo
zdarzenia szczytowego drzewa błędów z prawdopodobieństw zdarzeń bazowych,
wyznacza minimalne przekroje i ranking ważności zdarzeń oraz rysuje diagram
drzewa. Wzory: [Metody i wzory modułu jRISK](02-metody.md#drzewo-bledow-fta).

Drzewo opisuje się na jeden z dwóch sposobów, wybierany w polu **Opis
drzewa**:

- **Gałęzie (dwa poziomy bramek)**: zdarzenia bazowe pogrupowane w gałęzie,
  jedna bramka wewnątrz każdej gałęzi i jedna bramka zdarzenia szczytowego.
- **Tabela węzłów (dowolna głębokość)**: każdy wiersz danych to jedno
  zdarzenie drzewa z rodzicem i bramką albo prawdopodobieństwem.

## Tryb gałęzi

Pola danych:

| Pole | Zawartość |
|---|---|
| **Etykieta zdarzenia (węzła)** | nazwa zdarzenia bazowego (bez tego pola: E1, E2, …) |
| **Prawdopodobieństwo** | prawdopodobieństwo zdarzenia bazowego, liczba z przedziału [0, 1] |
| **Gałąź (opcjonalnie)** | nazwa gałęzi; bez tego pola każde zdarzenie jest osobną gałęzią |

Sekcja **Bramki**: **Nazwa zdarzenia szczytowego**, **Bramka wewnątrz
gałęzi** (AND albo OR) i **Bramka zdarzenia szczytowego** (OR albo AND).
Gałąź z jednym zdarzeniem podpina to zdarzenie bezpośrednio pod bramkę
zdarzenia szczytowego.

Przykład: zbiór „Ćwiczenia — dwie bariery ze wspólną przyczyną”, gałąź =
`galaz`, wewnątrz gałęzi AND, na górze OR.

## Tryb tabeli węzłów

Pola danych:

| Pole | Zawartość |
|---|---|
| **Etykieta zdarzenia (węzła)** | nazwa zdarzenia: szczytowego, pośredniego albo bazowego |
| **Prawdopodobieństwo** | prawdopodobieństwo zdarzenia bazowego; puste w wierszach z bramką |
| **Rodzic** | nazwa zdarzenia piętro wyżej; puste tylko w wierszu zdarzenia szczytowego |
| **Bramka** | AND, OR albo k/n (np. 2/3) dla zdarzeń z bramką; puste dla zdarzeń bazowych |

Bramka przyjmuje też zapisy **I** (AND) i **LUB** (OR); wielkość liter nie
ma znaczenia. Kolejność wierszy wyznacza kolejność wejść na diagramie.

Przykład (zbiór „Ćwiczenia — drzewo pożaru magazynu (tabela węzłów)”):

| wezel | rodzic | bramka | p |
|---|---|---|---|
| Nieopanowany pożar | | AND | |
| Zapłon | Nieopanowany pożar | OR | |
| Zwarcie w instalacji | Zapłon | | 0.003 |
| Iskra przy ładowaniu | Zapłon | | 0.002 |
| Zabezpieczenia zawiodły | Nieopanowany pożar | OR | |
| Czujka milczy | Zabezpieczenia zawiodły | | 0.05 |
| Gaszenie zawiodło | Zabezpieczenia zawiodły | AND | |
| Instalacja nie gasi | Gaszenie zawiodło | | 0.08 |
| Obsługa nie ugasi | Gaszenie zawiodło | | 0.3 |

Analiza sprawdza tabelę przed obliczeniami i zgłasza błąd, gdy:

- żaden wiersz albo więcej niż jeden wiersz nie ma rodzica,
- rodzic nie ma własnego wiersza z bramką,
- zdarzenie z bramką nie ma żadnego wejścia albo występuje w kilku wierszach,
- ta sama nazwa jest zdarzeniem z bramką i zdarzeniem bazowym,
- łańcuch rodziców tworzy cykl,
- zdarzenie bazowe nie ma prawdopodobieństwa albo bramka ma nieznany zapis,
- bramka k/n ma n różne od liczby wejść.

## Zdarzenie powtórzone

Ta sama etykieta w kilku wierszach (w trybie gałęzi) albo pod kilkoma
rodzicami (w tabeli węzłów) oznacza możliwą wspólną przyczynę. Bez opcji
**Powtórzona etykieta = to samo zdarzenie** analiza zgłasza błąd. Z opcją
wiersze o tej samej etykiecie są jednym zdarzeniem bazowym o jednym
prawdopodobieństwie, a P(TOP) liczone jest dokładnie przez przegląd stanów
(do 16 różnych zdarzeń bazowych).

Przykład: zbiór „Ćwiczenia — drzewo pożaru ze wspólną rozdzielnicą
(tabela węzłów)”, w którym „Brak zasilania” wyłącza czujkę i pompę.

## Wyniki

| Tabela | Zawartość |
|---|---|
| **Zdarzenie szczytowe** | struktura drzewa i P(zdarzenie szczytowe) |
| **Gałęzie** / **Zdarzenia z bramką** | dla każdej gałęzi albo zdarzenia z bramką: bramka, wejścia, prawdopodobieństwo |
| **Minimalne przekroje** | zbiory zdarzeń bazowych, rząd przekroju, P(przekrój); w nocie przybliżenie rzadkich zdarzeń, dolne oszacowanie i wartość dokładna |
| **Ranking ważności zdarzeń** | istotność Birnbauma i istotność krytyczna każdego zdarzenia bazowego, kolejność według istotności krytycznej |

Minimalne przekroje wyznaczane są dla najwyżej 12 różnych zdarzeń
bazowych. Tabele **Minimalne przekroje**, **Ranking ważności zdarzeń**
i **Diagram drzewa** włącza się w sekcji **Wyniki**.

## Diagram drzewa

![Diagram drzewa błędów ze zdarzeniem powtórzonym](obrazy/fta-diagram.png)

Symbole diagramu:

- prostokąt: zdarzenie szczytowe (pogrubione) albo zdarzenie pośrednie;
  pod prostokątem bramka i prawdopodobieństwo zdarzenia po jej prawej
  stronie,
- bramka AND: płaska podstawa i półkole; bramka OR i k/n: kształt tarczy;
  w środku napis AND, OR albo k/n,
- koło: zdarzenie bazowe z symbolem; pod kołem nazwa i prawdopodobieństwo.

Symbol w kole to etykieta, gdy wszystkie etykiety mają najwyżej 3 znaki
(np. I, C, B1); w przeciwnym razie E1, E2, … w kolejności zdarzeń. Zdarzenie
powtórzone ma ten sam symbol w każdym miejscu drzewa.

## Zbiory danych

| Zbiór | Tryb | Zawartość |
|---|---|---|
| Ćwiczenia — dwie bariery ze wspólną przyczyną | gałęzie | drzewo zapisane przez przekroje, zdarzenie I powtórzone |
| Ćwiczenia — drzewo pożaru magazynu (tabela węzłów) | tabela węzłów | trzy poziomy bramek, bez powtórzeń |
| Ćwiczenia — drzewo pożaru ze wspólną rozdzielnicą (tabela węzłów) | tabela węzłów | „Brak zasilania” pod dwiema bramkami |
| Ćwiczenia — dwa wentylatory i jedna rozdzielnica (tabela węzłów) | tabela węzłów | „Rozdzielnica Z” pod dwiema bramkami; przekroje rzędu 1 i 2 (przykład 9.6) |
