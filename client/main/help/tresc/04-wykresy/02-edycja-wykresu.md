# Edycja wykresu

Elementy wspólne dla wykresów zakładki **Wykresy**. Panel opcji każdego
wykresu ma, poza polami danych i sekcją **Opcje ogólne** (opcje danego
wykresu), zwijane sekcje **Tytuły wykresów i osi**, **Osie** i **Legenda**.
Zmiana dowolnej opcji od razu odświeża wykres.

## Tytuły wykresów i osi

Lista u góry sekcji wybiera edytowany napis; pola pod listą dotyczą
wybranego napisu.

| Pozycja listy | Element wykresu | Domyślnie |
|---|---|---|
| Tytuł wykresu | tytuł nad wykresem | brak |
| Podtytuł wykresu | drugi wiersz pod tytułem | brak |
| trzecia pozycja (podpis) | napis pod wykresem, np. źródło danych | brak |
| Tytuł osi X | opis osi poziomej | nazwa zmiennej |
| Tytuł osi Y | opis osi pionowej | nazwa zmiennej lub miary (np. liczebność) |

Pola dla każdego napisu:

- **Tekst tytułu** – treść; puste pole oznacza napis domyślny,
- **Rozmiar czcionki** – w punktach (tytuły domyślnie 16, podpis 12),
- **Czcionka** – Zwykła, Pogrubiona, Kursywa, Pogrubiona kursywa,
- **Wyrównaj** – Z lewej, Centrum, Z prawej (tytuł i tytuły osi domyślnie
  wyśrodkowane, podtytuł z lewej, podpis z prawej).

Przy opcji **Przerzuć osie** tytuł osi X opisuje oś pionową i odwrotnie –
tytuły podążają za zmienną, nie za kierunkiem osi.

## Osie

Sekcja **Osie** (wykresy z osiami współrzędnych), osobno dla osi X i Y:

- **Rozmiar czcionki etykiety** – wielkość opisów podziałki (domyślnie 12),
- **Obrót etykiety** – kąt obrotu opisów podziałki w stopniach (domyślnie 0;
  np. 45 lub 90 przy długich nazwach kategorii),
- **Zakres osi** – **Automatyczny** (z danych) albo **Ręcznie** z polami
  **Minimum** i **Maksimum**. Zakres ręczny ogranicza widoczny obszar
  bez usuwania danych (statystyki, np. średnie i przedziały ufności, liczone
  są ze wszystkich obserwacji). W programie nagłówek tej opcji to
  **Rozstęp**.

Zakres ręczny jest dostępny tylko dla osi liczbowych; oś kategorii (np.
grupy na wykresie pudełkowym) nie ma tej opcji.

## Orientacja wykresu

Opcja **Przerzuć osie** (sekcja **Opcje ogólne**) zamienia osie miejscami:
np. słupki i pudełka stają się poziome. Orientacja pozioma ułatwia
odczyt długich nazw kategorii.

## Legenda

Sekcja **Legenda** (wykresy z legendą, zwykle przy zmiennej grupującej):

- **Tytuł legendy** – **Tekst tytułu** (domyślnie nazwa zmiennej
  grupującej), **Rozmiar czcionki tytułu**, **Czcionka tytułu**,
  **Rozmiar czcionki etykiety**, **Czcionka etykiety**,
- **Styl legendy** – **Szerokość klucza** i **Wysokość klucza**: wymiary
  znacznika koloru w centymetrach (domyślnie 0,6),
- **Położenie legendy**:

| Wartość | Opcje dodatkowe |
|---|---|
| Na zewnątrz (domyślnie) | **Pozycja**: Na górze, Z prawej (domyślnie), Na dole, Z lewej; **Ułożenie**: wyrównanie legendy wzdłuż tej krawędzi |
| Wewnątrz | **Pozycja X** i **Pozycja Y**: położenie środka legendy we współrzędnych względnych obszaru wykresu (0 – lewa / dolna krawędź, 1 – prawa / górna; domyślnie 0,8 i 0,5); **Kierunek**: Poziomo, Pionowy |
| Ukryj | legenda nie jest rysowana |

Legenda wewnątrz obszaru wykresu oszczędza miejsce; jej położenie ustawia
się tak, aby nie zasłaniała danych.

## Format danych: kilka zmiennych

Wykres pudełkowy, skrzypcowy, chmurowy, punktowy grup i gęstości mają
opcję **Format danych** (wykres słupkowy – wartość **Kilka zmiennych**
opcji **Typ zmiennej**):

- **Jedna zmienna** (domyślnie) – jedna kolumna wartości i opcjonalna
  zmienna grupująca (dane w formacie długim),
- **Kilka zmiennych** – kilka kolumn arkusza (np. pomiary w kolejnych
  latach) jako kolejne kategorie osi (dane w formacie szerokim).

W formacie **Kilka zmiennych** braki danych pomijane są osobno w każdej
kolumnie, więc liczebności kolumn mogą się różnić (uwaga pod wykresem).
Opcja **Wyklucz przypadki listwise** usuwa cały wiersz arkusza, jeśli
brakuje w nim wartości w którejkolwiek z wybranych zmiennych – wszystkie
elementy wykresu dotyczą wtedy tych samych obserwacji.

## Rozmiar wykresu

- przeciągnięcie prawego dolnego rogu wykresu w wynikach zmienia jego
  rozmiar,
- polecenie **Ustaw rozmiar** w menu kontekstowym wykresu (prawy przycisk
  myszy) ustala **Szerokość** i **Wysokość** liczbowo; **Jednostka
  rozmiaru**: px, cale (in), cm, mm (1 cal = 96 px = 2,54 cm).

Rozmiar zapisywany jest w pliku `.omv` razem z wykresem. Wielkość czcionek
podana jest w punktach, więc przy powiększeniu wykresu napisy pozostają tej
samej wielkości.

## Kopiowanie i eksport

Menu kontekstowe wykresu (prawy przycisk myszy). Pierwsze cztery polecenia
to ikony w jednym rzędzie; nazwa pojawia się po wskazaniu ikony myszą:

- **Kopiuj** – wykres do schowka (do wklejenia w edytorze tekstu lub
  prezentacji), na białym tle,
- **Kopiuj bez tła** (ikona **Kopiuj** z szachownicą) – wykres
  z przezroczystym tłem, np. na kolorowy slajd,
- **Eksportuj…** (strzałka w dół) – zapis do pliku: PNG (grafika rastrowa), SVG, EPS, PDF
  (grafika wektorowa, bez utraty jakości przy powiększaniu),
- **Eksportuj bez tła…** (strzałka w dół z szachownicą) – zapis do pliku
  w tych samych formatach, z przezroczystym tłem,
- **Ustaw rozmiar** – jak wyżej,
- **Dodaj notatkę** – komentarz pod wykresem.

**Kopiuj bez tła** i **Eksportuj bez tła…** pomijają białe tło pod
wykresem. Kolory napisów, osi i danych się nie zmieniają, więc czarny tekst
na ciemnym slajdzie będzie słabo widoczny. Motyw LOS-stat — ciemny zachowuje
swoje ciemne tło. Zapis do pliku jest pewniejszy niż schowek, bo nie zależy
od tego, jaki format przyjmie program docelowy. Przed skopiowaniem wykres
z pliku `.omv` zapisanego we wcześniejszej wersji programu trzeba przeliczyć,
np. zmieniając dowolną opcję; eksport tego nie wymaga.

Wszystkie wyniki razem z wykresami zapisuje **Menu → Eksportuj**
(np. PDF, HTML, DOCX).

## Motyw i paleta kolorów

Ustawienia programu (ikona z suwakami w prawym górnym rogu), sekcja
**Wykresy**:

- **Schemat kolorów wykresów** (motyw: tło, siatka, krój pisma) – APA,
  Minimalizm, Siatka, Prezentacja, LOS-stat — jasny, LOS-stat — ciemny,
  Czarno-biały,
- **Paleta kolorów** (kolory grup) – m.in. jmv, Okabe-Ito (rozróżnialna
  przy zaburzeniach widzenia barw), LOS-stat — jasny, LOS-stat — ciemny,
  Catppuccin Latte, Catppuccin Mocha, Skala szarości (do druku
  czarno-białego).

Motyw i paleta dotyczą wszystkich wykresów, łącznie z wykresami w wynikach
analiz.
