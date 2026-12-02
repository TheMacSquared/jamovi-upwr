# ANOVA

Grupa **Analizy → ANOVA**: porównanie średnich więcej niż dwóch grup,
wpływ kilku czynników i ich interakcji.

## ANOVA

Jedno- i wieloczynnikowa analiza wariancji dla grup niezależnych.

- **Zmienna zależna**: zmienna ilościowa,
- **Czynniki**: zmienne grupujące; przy kilku czynnikach także interakcje,
- **Zaawansowane**: czynniki blokujące (addytywne, np. bloki w doświadczeniu),
  kowarianty, typ sum kwadratów.

Warianty testu: **nierówne wariancje (Welch)**,
**nieparametryczny (rangi)**: przy jednym czynniku test Kruskala-Wallisa
z porównaniami Dunna, przy kilku czynnikach ANOVA na rangach wyrównanych
(ART).

## ANOVA powtórzonych pomiarów

Pomiary powtarzane na tych samych jednostkach (osobach, poletkach).
Wymagany **format długi**: jeden wiersz = jeden pomiar, osobna kolumna
identyfikuje jednostkę. Pola panelu: zmienna zależna, **Jednostka**,
czynniki wewnątrzobiektowe (powtarzane), czynniki międzyobiektowe.
Sferyczność: test Mauchly’ego i poprawka. Wersja nieparametryczna przy jednym czynniku powtarzanym to test
Friedmana z porównaniami Nemenyiego.

## Porównania wielokrotne

Opcja **Porównania**: Tukeya (HSD), Gamesa-Howella (nierówne wariancje),
Dunnetta (każda grupa z grupą kontrolną). Wyniki: tabela par,
**litery jednorodności** na wykresie średnich (grupy ze wspólną literą
nie różnią się istotnie).

## Wielkość efektu i założenia

- Wielkość efektu: η²p, η², ω² (w ANOVA powtórzonych pomiarów η²
  uogólnione),
- Założenia: jednorodność wariancji, normalność reszt, wykres Q-Q reszt,
  wykres reszt.
