# Zmienne przekształcone

Zmienna przekształcona przyjmuje wartości wyznaczane przez listę reguł
„jeżeli … użyj …”. Służy do przekodowania danych, np. łączenia kategorii,
podziału wartości liczbowych na przedziały, tworzenia kategorii na
podstawie kilku zmiennych. Wartości są aktualizowane automatycznie po
zmianie danych źródłowych.

## Tworzenie

- **Dane → Przekształcenie**,
- **Dane → Wstaw → Zmienna przekształcona → Pomiędzy / Na końcu**,
- dwukrotne kliknięcie nagłówka pustej kolumny → **Nowa zmienna
  przekształcona**.

## Reguły

Każda reguła ma postać:

**jeżeli** *zmienna* *operator* *wartość* → **użyj** *wynik*

- **Dodaj regułę**: nowa reguła na końcu listy,
- operatory: `==`, `!=`, `<`, `<=`, `>`, `>=`,
- **+ warunek and / or**: kolejna część warunku połączona przez `and`
  albo `or`,
- **+ nawias**: grupa warunków; `and` wiąże mocniej niż `or`, nawias
  zmienia tę kolejność,
- **w przeciwnym razie użyj**: wynik dla wierszy niespełniających żadnej
  reguły.

Reguły są sprawdzane po kolei; o wyniku decyduje pierwsza spełniona
reguła. Warunki mogą odwoływać się do dowolnych zmiennych zbioru.

## Wartości w regułach

- liczby zapisuje się z symbolem dziesiętnym wybranym w ustawieniach
  programu (np. `125,5` przy przecinku),
- tekst wpisuje się bez cudzysłowu; cudzysłów jest dodawany
  automatycznie; kody takie jak `01` lub `1e5` są traktowane jako tekst,
- wartość równa nazwie zmiennej jest odwołaniem do tej zmiennej,
- `NA` oznacza brak danych.

## Poziom pomiaru wyniku

Lista **Poziom pomiaru**: **Nominalna** (domyślnie), **Porządkowa**,
**Ciągła**. Dla zmiennej porządkowej kolejność poziomów odpowiada
kolejności reguł. Opcja **Zachowaj nieużywane poziomy** pozostawia
w analizach poziomy bez obserwacji.

## Przykład

Podział wieku na kategorie:

| Reguła | Warunek | Wynik |
|---|---|---|
| 1 | `wiek < 18` | `niepełnoletni` |
| 2 | `wiek < 65` | `dorosły` |
| w przeciwnym razie | | `senior` |

## Komunikaty

- **Niepełna reguła: wybierz zmienną i wpisz wartość** — reguła bez
  zmiennej, wartości lub wyniku,
- **Nieprawidłowy symbol dziesiętny** — liczba zapisana z innym symbolem
  dziesiętnym niż w ustawieniach,
- **Nieprawidłowy cudzysłów** — niedomknięty lub niepasujący cudzysłów,
- **Użyj osobnego warunku z or / and** — kilka wartości w jednym polu
  (np. `M or K`),
- **Zaznaczone zmienne mają różne reguły; edytuj je pojedynczo**.

Po zmianie nazwy zmiennej jej nazwa w regułach zmienia się automatycznie.
Zmiana etykiet poziomów nie zmienia reguł; regułę trzeba wtedy poprawić
ręcznie.

## Przekształcenia z wcześniejszych wersji

Pliki utworzone w jamovi lub we wcześniejszych wersjach programu mogą
zawierać przekształcenia w dawnym formacie (warunki z `$source`, przyrostek
nazwy zmiennej, przekształcenie wspólne dla kilku zmiennych). Takie
przekształcenia działają bez zmian. Jeśli nie da się ich przedstawić jako
reguł, edytor wyświetla komunikat: **Bieżącej formuły nie da się pokazać
jako warunków; edycja tutaj ją zastąpi.**
