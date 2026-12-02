# Zmienne i ich rodzaje

Każda kolumna arkusza jest zmienną. Dostępność analiz i wykresów zależy od
**poziomu pomiaru** zmiennej.

## Poziom pomiaru

| Poziom pomiaru | Przykłady | Typowe analizy |
|---|---|---|
| Nominalna | gatunek, płeć, wyspa | tabele liczności, test χ² |
| Porządkowa | wykształcenie, ocena w skali 1–5 | mediana, testy rangowe |
| Ciągła | masa ciała, długość dzioba | średnia, testy t, regresja |
| ID | numer osoby | identyfikacja obserwacji |

Ustawienia zmiennej otwiera dwukrotne kliknięcie nagłówka kolumny albo
polecenie **Dane → Edytuj**. Ustawienia obejmują poziom pomiaru, typ danych
(liczba całkowita, dziesiętny, tekst), etykiety poziomów i kody braków
danych.

> Liczby zapisane jako tekst (np. z przecinkiem dziesiętnym w pliku CSV)
> mogą zostać odczytane jako zmienna nominalna. Analizy ilościowe nie
> przyjmują takiej zmiennej. Rozwiązanie: zmiana poziomu pomiaru na
> **Ciągła** i kontrola wartości po zmianie.

## Nowe zmienne

Zakładka **Dane**:

- **Oblicz**: [zmienna wyliczona](../02-dane/02-zmienne-wyliczone.md)
  ze wzoru, np. `body_mass_g / 1000`.
- **Przekształcenie**: [zmienna przekształcona](../02-dane/03-zmienne-przeksztalcone.md)
  według reguł „jeżeli … użyj …”.
- **Filtry**: [wyłączenie z analiz](../02-dane/05-filtry.md) wierszy
  niespełniających warunku.
