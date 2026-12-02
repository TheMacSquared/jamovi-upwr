# Filtry

Filtr wyłącza z analiz wiersze, które nie spełniają warunku. Wiersze
odfiltrowane pozostają w arkuszu (wyszarzone), a pasek stanu wyświetla ich
liczbę (**Odfiltrowano**). Wyniki analiz są przeliczane automatycznie po
każdej zmianie filtra.

## Tworzenie

**Dane → Filtry**. Każdy filtr ma:

- formułę warunku (pole formuły z przyciskiem **fx**),
- pole **Opis**,
- przełącznik **aktywny / nieaktywny**: filtr nieaktywny nie wyłącza
  żadnych wierszy, ale pozostaje zapisany.

Filtr jest kolumną na początku arkusza z wartością prawda/fałsz dla
każdego wiersza. Przycisk **Ukryj kolumny filtra** / **Pokaż kolumny
filtra** zmienia widoczność tych kolumn.

## Formuła filtra

Formuła filtra zwraca prawdę dla wierszy pozostających w analizach.
Składnia jest taka sama jak w [zmiennych wyliczonych](02-zmienne-wyliczone.md).

| Formuła | Wiersze pozostające w analizach |
|---|---|
| `species == "Adelie"` | osobniki gatunku Adelie |
| `wiek >= 18 and wiek < 65` | osoby w wieku 18–64 lat |
| `plec == "K" or plec == "M"` | osoby z określoną płcią |
| `NOT(IFMISS(waga, 1, 0))` | wiersze bez braku w zmiennej `waga` |
| `ROW() <= 100` | pierwsze 100 wierszy |

Wiersz, dla którego formuła zwraca brak danych, jest wyłączany.

## Kilka filtrów

- **Dodaj nowy filtr**: kolejny filtr (Filtr 2, Filtr 3 …). Aktywne filtry
  łączą się koniunkcją: w analizach pozostają wiersze spełniające
  wszystkie aktywne filtry.
- **Dodaj kolejny filtr zagnieżdżony**: dodatkowy warunek w obrębie tego
  samego filtra, również łączony koniunkcją (**i**). Filtr zagnieżdżony
  jest obliczany tylko dla wierszy spełniających warunki wcześniejsze.

## Ograniczenia

Formuła filtra nie może zawierać funkcji obliczanych z całej kolumny
(funkcji z przedrostkiem V, `Z`, `SCALE`, `RANK`, `IQR` i pokrewnych) ani
odwołań do zmiennych wyjściowych analiz.
