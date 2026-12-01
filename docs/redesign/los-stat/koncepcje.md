# LOS-stat: osiem logotypów (runda 1)

LOS to skrót nazwy Laboratorium Obliczeniowe im. Steinhausa, a zarazem polskie słowo
„los”, czyli przypadek. Każdy logotyp ma wersję na bordo i na jasnym tle oraz
pasującą ikonę aplikacji (`viewBox="0 0 64 64"`). Litery są zamienione na
krzywe. Kolory bez zmian: bordo `#832034`, krem `#FBF8F6`, złoty `#E6AC41`.

![Podgląd](podglad.png)

| Nr | Logotyp | Kroje | Co mówi | Ryzyka |
|---|---|---|---|---|
| L1 | złoty łącznik | IBM Plex Sans Bold + Regular | Najprostszy: mocne „LOS”, lekkie „stat”, złoty łącznik jako jedyny akcent. | Mało własny; ikona to same litery. |
| L2 | szeryfowy ze złotym paskiem | Libre Baskerville Bold + IBM Plex Sans Medium | Ciągłość z obecną ikoną „jU”: szeryfowe litery i złoty pasek. Akademicki, spokojny. | „-stat” wygląda jak dopisek; przy 16 px trzy litery szeryfowe są ciasne. |
| L3 | „O” jako kostka | IBM Plex Sans Bold + Regular | Los jako rzut kostką; ikona bez liter, bardzo czytelna przy 16 px. | Hazard, gry planszowe; program może wyglądać niepoważnie. |
| L4 | „O” z losowym punktem | IBM Plex Sans Bold + Regular | Punkt wylosowany wewnątrz zbioru: los bez kostki. Ikona prosta i mocna. | Oko, tarcza, przycisk nagrywania. |
| L5 | maszynowy z kursorem | IBM Plex Mono SemiBold | „Laboratorium obliczeń”: wiersz poleceń ze złotym kursorem. | Sugeruje pisanie kodu, a program jest okienkowy. |
| L6 | z rozwinięciem skrótu | IBM Plex Sans Bold + Regular + Medium | Jak L1, z pełną nazwą pod spodem. Na ekran startowy i do cytowań. | Drobny tekst znika poniżej około 40 px wysokości. |
| L7 | łącznik jako przedział | IBM Plex Sans Bold + Regular | Łącznik staje się przedziałem ufności z estymatą punktową: statystyka wpisana w zapis nazwy. | Przy małych rozmiarach przedział czyta się jak zwykły łącznik. |
| L8 | deska Galtona | IBM Plex Sans Bold + Regular | Los, z którego powstaje rozkład: trójkąt punktów z jednym złotym. Ikona bez liter. | Kręgle, bilard; punkty zlewają się przy 16 px. |

## Uwagi

- Zapis jest wszędzie „LOS-stat”: wielkie „LOS”, łącznik, małe „stat”.
- L6 można połączyć z każdym innym wariantem jako wersję rozszerzoną.
- Ikony L3, L4 i L8 nie zawierają liter, więc najlepiej znoszą 16 px;
  ikony z napisem „LOS” są przy 16 px na granicy czytelności.
- Złoty na jasnym tle ma niski kontrast: w L1 i L7 łącznik na jasnym tle
  jest słabiej widoczny niż na bordo.

## Pliki

`L1-bordo.svg`, `L1-jasny.svg`, `L1-ikona.svg` i analogicznie dla L2–L8.

---

# Runda 2: ikona jako grafika w miejscu „O”

Użytkownik wybrał kierunek L3 i L4: ikona jest grafiką bez liter, a ta sama
grafika zastępuje „O” w logotypie. Dwanaście pomysłów, pliki w `runda2/`
(`A1-bordo.svg`, `A1-jasny.svg`, `A1-ikona.svg` i analogicznie).

![Runda 2](runda2/podglad.png)

| Nr | Grafika | Co mówi | Ryzyka |
|---|---|---|---|
| A1 | kostka: piątka | rzut kostką; złote oczko w środku | hazard, gry |
| A2 | kostka: kontur i jedno oczko | kostka i litera „O” naraz; w logotypie nadal czyta się „LOS” | przycisk nagrywania, gniazdo |
| A3 | kostka w rzucie | obrót dodaje ruch: los w trakcie | hazard; przy 16 px krawędzie się strzępią |
| A4 | same oczka | piątka bez ramki, lekka; też pięć punktów danych | w logotypie „L::S” traci literę „O” |
| A5 | kostka w przestrzeni | sześcian z jedną złotą ścianą | paczka, ikona „3D”; mało „losu” |
| A6 | pierścień z losowym punktem | punkt wylosowany w zbiorze | oko, tarcza |
| A7 | pierścień z próbą | kilka wylosowanych punktów, jeden złoty | twarz, gniazdko elektryczne |
| A8 | obszar ufności | punkty w obszarze, złoty punkt poza nim: przypadek, który chybia | bomba z lontem, planeta z księżycem |
| A9 | pierścień z rozkładem | „O” z krzywą gęstości w środku | przycisk „wysuń”, góra w kole |
| A10 | „O” z punktów | litera z losowo różnych punktów | wskaźnik ładowania |
| A11 | siedem punktów | skupienie danych, złoty środek | kwiatek |
| A12 | pełne koło z punktem | odwrócone A6, najmocniejsza sylwetka | oko, jajko sadzone |

W logotypie literę „O” najlepiej zachowują A2, A6, A9 i A12; w A1, A3, A4,
A5 i A11 nazwę czyta się dopiero po chwili.

---

# Runda 3: kostka w rzucie (wybrany A3)

Pliki w `runda3/`.

## Warianty

![Warianty](runda3/warianty.png)

| Nr | Wariant | Uwagi |
|---|---|---|
| B1 | wybrany A3, obrót 14° | punkt odniesienia |
| B2 | mniejszy obrót, 8° | spokojniejsza; przy 16 px ostrzejsza |
| B3 | większy obrót, 22° | więcej ruchu; zbliża się do rombu |
| B4 | obrót w prawo | kierunek zgodny z kierunkiem czytania |
| B5 | ostrzejsze rogi | bardziej techniczna |
| B6 | obłe rogi | miększa; w logotypie bliżej litery „O” |
| B7 | większe oczka | lepsza przy 16 i 32 px |
| B8 | trójka po skosie | najprostsza, najczytelniejsza w małym rozmiarze; mniej „kostkowa” |
| B9 | szóstka | gęsta, przy 16 px oczka się zlewają |
| B10 | złote oczko w narożniku | akcent poza środkiem: mniej symetrii |
| B11 | złota kostka | mocno widoczna; złoty staje się kolorem głównym |
| B12 | kontur | lekka; przy 16 px nieczytelna |

## Wersje odwrócone i zastosowania

![Zastosowania](runda3/zastosowania.png)

- `app-icon.svg`: ikona podstawowa; `app-icon-small.svg`: wariant na 16 px
  bez obrotu (krawędzie trafiają w siatkę pikseli);
- `app-icon-jasna.svg`, `app-icon-zlota.svg`: ikony odwrócone;
- `logo-bordo.svg`, `logo-jasny.svg`, `logo-zloty.svg`: logotyp poziomy;
- `logo-pelny-*.svg`: z rozwinięciem „Laboratorium Obliczeń Steinhausa” (dawne rozwinięcie; w `final/` od 2026-12-01 nowe);
- `logo-pion-*.svg`: układ pionowy (znak nad napisem);
- `logo-mono-*.svg`, `znak-mono-*.svg`: wersje jednobarwne;
- makiety paska tytułu, paska zadań, karty przeglądarki i ekranu startowego
  są tylko na podglądzie. Logo UPWr jest zaznaczone ramką zastępczą.

Uwagi: w wersji jednobarwnej złote oczko nie odróżnia się od pozostałych.
Na złotym tle kontrast napisu jest wystarczający dla dużych rozmiarów, ale
nie dla drobnego tekstu.

---

# Runda 4: miks B2 + B7

Kostka obrócona o 8° (B2) z większymi oczkami (B7). Pliki w `runda4/`:
ten sam zestaw co w rundzie 3 (`app-icon.svg`, `app-icon-small.svg`,
ikony odwrócone, logotypy poziome, pełne, pionowe i jednobarwne).

![Porównanie](runda4/porownanie.png)

![Zastosowania](runda4/zastosowania.png)

Parametry znaku: kwadrat o boku 0,9 pola, promień rogów 0,2 boku, obrót −8°,
pięć oczek o promieniu 0,118 boku, środkowe złote. Wariant na 16 px: bez
obrotu, bok 1,02 pola.

---

# Decyzja

Ostateczny projekt: **miks B2 + B7** (kostka obrócona o 8°, większe oczka,
środkowe złote). Komplet plików jest w `final/`:

- `app-icon.svg` (64×64) i `app-icon-small.svg` (wariant na 16 px, bez obrotu);
- `app-icon-jasna.svg`, `app-icon-zlota.svg`: ikony odwrócone;
- `logo-bordo.svg`, `logo-jasny.svg`, `logo-zloty.svg`: logotyp poziomy;
- `logo-pelny-bordo.svg`, `logo-pelny-jasny.svg`: z rozwinięciem skrótu;
- `logo-pion-bordo.svg`, `logo-pion-jasny.svg`: układ pionowy;
- `logo-mono-*.svg`, `znak-mono-*.svg`: wersje jednobarwne;
- `podglad.png`: arkusz zastosowań.

Wszystkie pliki to same kształty (bez `<text>`). Kroje napisu: IBM Plex Sans
Bold („L”, „S”) i Regular („-stat”), rozwinięcie skrótu IBM Plex Sans Medium.

Do zrobienia przy wdrożeniu: wstawić prawdziwe logo UPWr do ekranu startowego
i wygenerować z `app-icon.svg` pliki `.ico`, `.icns` i `.png`, z wariantem
`app-icon-small.svg` dla rozmiaru 16 px.
