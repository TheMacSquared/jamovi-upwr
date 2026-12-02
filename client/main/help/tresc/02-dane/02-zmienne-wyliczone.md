# Zmienne wyliczone

Zmienna wyliczona przyjmuje wartości obliczane ze wzoru (formuły). Wartości
są aktualizowane automatycznie po każdej zmianie danych, od których zależą.
Komórek zmiennej wyliczonej nie edytuje się ręcznie.

## Tworzenie

- **Dane → Oblicz**,
- **Dane → Wstaw → Zmienna wyliczona → Pomiędzy / Na końcu**,
- dwukrotne kliknięcie nagłówka pustej kolumny → **Nowa zmienna wyliczona**.

## Ustawienia

- nazwa zmiennej i opis,
- pole formuły,
- przycisk **fx**: lista **Funkcje** (z opisem wybranej funkcji)
  i **Zmienne**; dwukrotne kliknięcie wstawia element do formuły,
- **Poziom pomiaru** wyniku,
- **Zachowaj nieużywane poziomy** (dla wyników jakościowych).

## Składnia formuły

- nazwy zmiennych wpisuje się bezpośrednio, np. `body_mass_g / 1000`;
  nazwy zawierające spacje lub znaki specjalne ujmuje się w grawisy:
  `` `masa ciała` / 1000 ``,
- tekst ujmuje się w cudzysłów: `"tak"` lub `'tak'`,
- `NA` oznacza brak danych,
- operatory i funkcje: [Funkcje i operatory](04-funkcje-i-operatory.md).

## Przykłady

| Formuła | Wynik |
|---|---|
| `body_mass_g / 1000` | masa w kilogramach |
| `(waga / wzrost^2) * 10000` | wskaźnik BMI (masa w kg, wzrost w cm) |
| `MEAN(p1, p2, p3)` | średnia trzech pomiarów w wierszu |
| `MEAN(p1, p2, p3, min_valid=2)` | średnia z co najmniej dwóch niebrakujących pomiarów |
| `Z(wynik)` | wartość standaryzowana |
| `wynik - VMEAN(wynik, group_by=grupa)` | odchylenie od średniej grupy |
| `IF(wiek >= 18, "dorosły", "niepełnoletni")` | kategoria wieku |
| `TIMEDIFF(start, koniec, unit='h')` | czas trwania w godzinach |
| `ROW()` | numer wiersza |

## Uwagi

- Formuła nie może odwoływać się do własnej zmiennej.
- Pojedynczy znak `=` jest błędem; równość zapisuje się jako `==`.
- Zmiana nazwy zmiennej użytej w formule powoduje błąd „kolumna nie
  istnieje”; formułę trzeba poprawić ręcznie.
- Funkcje losujące (`NORM`, `UNIF`, `SAMPLE` itd.) dają nowe wartości przy
  każdym przeliczeniu.
