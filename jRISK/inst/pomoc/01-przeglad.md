# Przegląd modułu jRISK

Moduł dodaje do wstążki **Analizy** grupę **Ryzyko** z dwiema podgrupami:
**Prawdopodobieństwo** i **Niezawodność**. Moduł nie wchodzi w skład
instalatora; instalację pliku `.jmo` opisuje strona
[Moduły dodatkowe](../03-analizy/09-moduly-dodatkowe.md).

| Analiza | Podgrupa | Zastosowanie |
|---|---|---|
| Zdarzenia i warunkowanie | Prawdopodobieństwo | dwa zdarzenia binarne: tabela 2×2, prawdopodobieństwa warunkowe |
| Schemat Bernoulliego (seria binarna) | Prawdopodobieństwo | seria prób sukces–porażka |
| Modele czasu życia | Niezawodność | rozkłady czasu do awarii, dane z cenzurowaniem |
| Niezawodność systemów | Niezawodność | niezawodność układów szeregowych, równoległych i złożonych |
| Drzewo błędów (FTA) | Niezawodność | prawdopodobieństwo zdarzenia szczytowego, przekroje i ważność zdarzeń w drzewie z bramkami AND i OR |

## Zdarzenia i warunkowanie

Dane: dwie zmienne jakościowe, **A — ekspozycja / warunek** i **B — zdarzenie**,
oraz poziom każdej z nich oznaczający zajście zdarzenia. Zmienna
**Liczność (opcjonalnie)** pozwala podać dane zagregowane.

Wyniki: **Tabela liczebności 2×2** oraz, po zaznaczeniu opcji:

- **Prawdopodobieństwa warunkowe i reguła iloczynu**,
- **Metryki detektora (A = stan rzeczywisty, B = alarm/test)**,
- **Częstości naturalne** i **Drzewo częstości**,
- **Porównanie ryzyk (RD, RR)**.

## Schemat Bernoulliego (seria binarna)

Dane: **Wynik próby (zmienna binarna)** z poziomem oznaczającym sukces;
opcjonalnie **Porządek prób** i **Liczność**.

Wyniki: tabela **Seria prób**; opcja **Jednostronna górna granica p (95%)**;
**Wykres częstości skumulowanej** sukcesów w kolejnych próbach.

## Modele czasu życia

Pole **Tryb**:

- **Parametry (znany model)**: rozkład czasu życia (**Wykładniczy**,
  **Gamma**, **Weibulla**) z podanymi parametrami. Wyniki: funkcje
  niezawodnościowe w czasie **t**, **MTTF (oczekiwany czas życia)**,
  **Mediana czasu życia**, wykresy R(t), h(t) i f(t).
- **Dane (dopasowanie modeli)**: zmienna **Czas** i opcjonalnie **Status
  zdarzenia** z poziomem oznaczającym awarię; obserwacje bez awarii są
  traktowane jako cenzurowane prawostronnie. Opcjonalna **Grupa** dzieli
  dane na podzbiory. Wyniki: dopasowanie modeli metodą największej
  wiarygodności, parametry z 95% CI, krzywa Kaplana–Meiera z dopasowanymi
  modelami.

## Niezawodność systemów

Pole **Tryb**:

- **Ręczny (kanoniczne topologie)**: **Struktura systemu** (szeregowa,
  równoległa, k-z-n, szeregowo-równoległa, równoległo-szeregowa, mostek
  z 5 elementów) i niezawodności elementów, jednakowe albo podane osobno
  (r1–r8).
- **Dane (komponenty z arkusza)**: zmienne **Niezawodność komponentu**,
  opcjonalnie **Etykieta komponentu** i **Podsystem/grupa**; sposób
  połączenia w podsystemie i między podsystemami ustawia się w sekcji
  **Bramki (tryb danych)**.

Wyniki: **Niezawodność systemu**; opcje: **Minimalne ścieżki i przekroje**,
**Tabela stanów systemu**, **Ważność komponentów (Birnbaum)**, **Schemat
blokowy systemu**, **Koherentność systemu**, **Wspólna przyczyna (element
szeregowy)** z prawdopodobieństwem q.

## Drzewo błędów (FTA)

Pole **Opis drzewa**:

- **Gałęzie (dwa poziomy bramek)**: **Etykieta zdarzenia (węzła)**,
  **Prawdopodobieństwo** i opcjonalnie **Gałąź**; w sekcji **Bramki**
  **Nazwa zdarzenia szczytowego**, **Bramka wewnątrz gałęzi** (AND albo OR)
  i **Bramka zdarzenia szczytowego** (OR albo AND).
- **Tabela węzłów (dowolna głębokość)**: jeden wiersz na zdarzenie,
  zmienne **Etykieta zdarzenia (węzła)**, **Prawdopodobieństwo**, **Rodzic**
  i **Bramka** (AND, OR albo k/n).

Opcja **Powtórzona etykieta = to samo zdarzenie** łączy wiersze o tej samej
etykiecie w jedno zdarzenie bazowe.

Wyniki: tabela **Zdarzenie szczytowe** i **Gałęzie** (w tabeli węzłów:
**Zdarzenia z bramką**); opcje: **Minimalne przekroje** z rzędem i
przybliżeniem rzadkich zdarzeń, **Ranking ważności zdarzeń** (istotność
Birnbauma i krytyczna), **Diagram drzewa**. Przygotowanie danych, symbole
diagramu i przykłady: [Drzewo błędów (FTA)](03-drzewo-bledow.md).

## Zbiory danych

Po instalacji moduł dodaje do
[Biblioteki](../02-dane/01-biblioteka.md) zbiory danych syntetycznych:

| Zbiór | Opis | Obserwacje × zmienne |
|---|---|---|
| Bananpol — urządzenia dojrzewalni | czasy pracy urządzeń z cenzurowaniem, kontrole, usterki, wydajność | 150 × 8 |
| Bananpol — wypadki (skórki od banana) | poślizgnięcia pracowników: miejsce, buty antypoślizgowe, ciężkość urazu | 200 × 9 |
| Bananpol — alarmy przegrzania (dziennik zmian) | zmiany w 6 komorach: przegrzanie, alarm, typ czujnika, sekcja | 6000 × 7 |
| Bananpol — linia dojrzewania (komponenty) | komponenty linii z niezawodnościami i prawdopodobieństwami awarii | 8 × 5 |
| Ćwiczenia — układ hamowania | element wspólny szeregowo z dwoma równoległymi przewodami | 3 × 3 |
| Ćwiczenia — dwie bariery ze wspólną przyczyną | drzewo błędów zapisane przez przekroje, zdarzenie powtórzone | 5 × 3 |
| Ćwiczenia — drzewo pożaru magazynu (tabela węzłów) | drzewo błędów z trzema poziomami bramek | 9 × 4 |
| Ćwiczenia — drzewo pożaru ze wspólną rozdzielnicą (tabela węzłów) | drzewo błędów ze zdarzeniem bazowym pod dwiema bramkami | 10 × 4 |
| Ćwiczenia — dwa wentylatory i jedna rozdzielnica (tabela węzłów) | drzewo błędów z powtórzonym zdarzeniem bazowym (przykład 9.6 z wykładu 09) | 7 × 4 |

Okno **O zbiorze** każdego zbioru wskazuje analizę i przypisanie zmiennych.
