# O programie

**LOS-stat** (Laboratorium Obliczeniowe im. Steinhausa) to program do analizy
statystycznej przeznaczony do zajęć ze statystyki na Uniwersytecie
Przyrodniczym we Wrocławiu. Program jest oparty na jamovi. Zachowuje jego
sposób pracy i rozszerza go o polskie moduły analiz, uporządkowany zestaw
wykresów oraz zbiory danych do ćwiczeń.

Obliczenia wykonuje język R. Znajomość R nie jest wymagana: analizy wybiera
się z menu, a opcje ustawia w panelu, który przelicza wyniki po każdej
zmianie.

## Układ okna

- **Pasek zakładek**: **Zmienne**, **Dane**, **Analizy**, **Wykresy**,
  **Edytuj**. Obok zakładek znajduje się przycisk **Pomoc**. Ikona ☰
  otwiera menu pliku (otwieranie, zapisywanie, eksport).
- **Wstążka**: polecenia wybranej zakładki. W zakładce **Analizy** są to
  grupy analiz: Eksploracja, Rozkłady, Przedziały ufności, Testy t, ANOVA,
  Regresja, Częstości, Testy permutacyjne.
- **Arkusz danych** (lewa część okna): wiersze to obserwacje, kolumny to
  zmienne.
- **Wyniki** (prawa część okna): tabele i wykresy kolejnych analiz.
  Kliknięcie wyniku otwiera panel jego opcji.

## Kolejność wyników

Gdy raport zawiera co najmniej dwie analizy, użyj strzałek **↑** i **↓**
obok tytułu. Możesz też kliknąć prawym przyciskiem tabelę lub wykres
i wybrać **Analiza**.
Polecenia **Przenieś wyżej** i **Przenieś niżej** przesuwają cały wynik
razem z komentarzami. Przy dłuższej liście możesz też przenieść wynik
na początek lub koniec. Zapisz dokument **.omv**, aby zachować kolejność.

## Notatnik

Wybierz **Notatnik** obok Pomocy. Kliknij tytuł w spisie treści, aby
przejść do wyniku i rozwinąć pod tytułem pole na wniosek oraz pozostałe
opcje. Ponowne kliknięcie je zwija. Analizy możesz przeciągać lub przesuwać strzałkami.
Pod tytułem widać zmienne użyte w analizie. Znak ✓ oznacza, że analiza ma komentarz,
a ✎, że ma szkic niedopisany do raportu.

Aby zachować wniosek, kliknij **Dopisz do raportu** i zapisz dokument.
Szkic pozostaje w otwartej karcie. Wybierz **Standardowy**, aby wrócić
do pracy z danymi.

### Analizy między blokami tekstu

1. W **Notatniku** kliknij **Dodaj tekst** i wklej treść, na przykład listę zadań.
   Każda linia może być osobnym blokiem. Bez tej opcji bloki rozdziela pusta linia.
2. Kliknij blok w spisie treści i wybierz **Dodaj analizę poniżej**. Następna analiza
   wybrana z menu trafi pod ten blok.
3. Istniejące analizy i bloki przeciągnij w spisie lub przesuń strzałkami.

Komentarz pod analizą przesuwa się razem z nią, a bloki tekstu zostają na miejscu.
Tekst wpisany w wynikach podzielisz przyciskiem **Podziel na bloki**
lub, pod analizą, **Zamień komentarz na bloki tekstu**.

## Autorecenzja

W nagłówku **Wyniki** wybierz **Autorecenzja**. W skórce **Kamień** ten
przycisk jest obok **Pomocy**. Wybierz analizę z listy lub kliknij jej
wynik. Pytania dotyczą wybranej analizy i mogą się zmienić po zmianie opcji.
Program nie ocenia odpowiedzi.

Autorecenzja jest dostępna także w **Notatniku**. Pytania dotyczą wtedy
analizy wybranej w spisie treści.

Odpowiedzi są szkicami w bieżącym oknie. Aby je zachować, wybierz
**Dopisz odpowiedzi do raportu** i zapisz dokument w formacie **.omv**.
Tekst pojawi się pod tytułem analizy. Jeśli później zmienisz metodę,
sprawdź, czy zapisane odpowiedzi nadal pasują do wyników.

## Wygląd interfejsu

W **Ustawieniach** (ikona suwaków w prawym górnym rogu) lista **Wygląd
interfejsu** zawiera pięć wariantów. Domyślny **Papier** ma jasne karty.
**Grafit** przyciemnia tło i łagodzi biel kart. **Kamień** zachowuje
klasyczny układ jamovi.
Pozostałe warianty to **Steinhaus** i **Akademia**. Program zapamiętuje wybór.
Paletę kolorów wykresów ustawia się osobno.

## Zakładki

| Zakładka | Zawartość |
|---|---|
| Zmienne | lista zmiennych z opisami i poziomem pomiaru |
| Dane | edycja arkusza, obliczanie i przekształcanie zmiennych, filtry |
| Analizy | analizy statystyczne |
| Wykresy | wykresy pogrupowane według zastosowania |
| Edytuj | formatowanie wyników, komentarze, wzory i symbole |

## Okno pomocy

Okno pomocy otwiera przycisk **Pomoc** albo klawisz **F1**. Lewa część
okna zawiera spis treści i pole wyszukiwania; wyszukiwanie obejmuje tytuły
i treść wszystkich stron. Okno zamyka klawisz **Esc**, przycisk × lub
kliknięcie poza oknem.
