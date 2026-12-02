# Testy t

Grupa **Analizy → Testy t**: **testowanie hipotez** o średnich.
Wyniki: statystyka testowa, wartość p, różnica średnich, d Cohena.
Przedziały ufności i wykresy estymacyjne znajdują się w grupie
[Przedziały ufności](03-przedzialy-ufnosci.md).

## Dostępne analizy

| Analiza | Pytanie | Testy |
|---|---|---|
| Jedna próba | czy średnia różni się od wartości testowej? | t Studenta, Wilcoxona, test znaków |
| Dwie grupy | czy średnie dwóch grup niezależnych się różnią? | t Welcha, t Studenta, U Manna-Whitneya |
| Próby sparowane | czy średnia różnic dwóch pomiarów tych samych jednostek różni się od zera? | t Studenta, Wilcoxona, test znaków |

Test domyślny dla dwóch grup: t Welcha (bez założenia równości wariancji).
Testy nieparametryczne (Wilcoxona, Manna-Whitneya, test znaków) stosuje się,
gdy założenie normalności nie jest spełnione.

## Hipoteza

Opcja **Hipoteza alternatywna**: test dwustronny albo jednostronny
(większa, mniejsza). Kierunek hipotezy ustala się przed analizą danych.

## Sprawdzenie założeń

- **Normalność (Shapiro-Wilk)** i **Wykres Q-Q**,
- **Jednorodność wariancji (Levene)** dla dwóch grup.

Opcje dodatkowe: statystyki opisowe, wykres pudełkowy z punktami.
