# Przegląd modułu jSpace

Moduł dodaje do wstążki **Analizy** grupę **Kosmos** z trzema podgrupami:
**Orbity**, **Dane przestrzenne** i **Uczenie maszynowe**. Moduł nie wchodzi
w skład instalatora; instalację pliku `.jmo` opisuje strona
[Moduły dodatkowe](../03-analizy/09-moduly-dodatkowe.md). Plik `.jmo`
zawiera pakiety R do danych przestrzennych (sf, terra) i do obliczeń
orbitalnych (asteRisk), dlatego jest większy od plików innych modułów.

| Analiza | Podgrupa | Zastosowanie |
|---|---|---|
| Orbita satelity (TLE / SGP4) | Orbity | propagacja orbity jednego satelity z elementów TLE |
| Porównanie grup satelitów | Orbity | porównanie zmiennej ilościowej między grupami satelitów |
| Mapa punktowa i statystyki regionalne | Dane przestrzenne | punkty o współrzędnych geograficznych na mapie, statystyki według państw |
| Statystyki rastra (NDVI) | Dane przestrzenne | statystyki opisowe wartości komórek rastra |
| Klasyfikacja pokrycia terenu (k-NN / drzewo) | Uczenie maszynowe | klasyfikacja pikseli na zbiorze treningowym i testowym |

## Orbita satelity (TLE / SGP4)

Dane nie pochodzą z arkusza. Pole **Źródło danych TLE**:

- **Przykładowy satelita**: wybór z listy (ISS, NOAA-20, Sentinel-3A,
  Teleskop Hubble'a, GPS BIII-1, Galileo PFM, Meteosat-10, GOES-16),
- **Własne TLE (dwie linie)**: pola **Linia 1 TLE** i **Linia 2 TLE**.

Propagację określają **Czas propagacji [h]** i **Krok czasowy [min]**.

Wyniki: tabela **Elementy orbitalne (z TLE)**; opcje: **Statystyki opisowe
orbity**, **Trasa naziemna na mapie**, **Profil wysokości**.

## Porównanie grup satelitów

Dane: **Zmienna** (ilościowa) i **Zmienna grupująca**.

Wyniki: **Statystyki opisowe według grup**; testy różnic między grupami:
**ANOVA (test F)** i **Kruskal-Wallis**; **Wykres pudełkowy** z opcją
**Średnie na wykresie**.

## Mapa punktowa i statystyki regionalne

Dane: **Długość geograficzna (lon)**, **Szerokość geograficzna (lat)**,
opcjonalnie **Wartość** i **Grupa**. Pole **Zakres mapy**: **Dopasuj do
danych**, **Europa**, **Cały świat**.

Wyniki: mapa punktowa; opcje: **Statystyki według państw**, **Korelacja
wartości z szerokością geograficzną**, **Kartogram (państwa)**
z **Agregacja na kartogramie** (**Średnia**, **Mediana**, **Liczba punktów**).

## Statystyki rastra (NDVI)

Pole **Źródło rastra**:

- **NDVI — okolice Wrocławia (przykład)** i **Elewacja — przykład
  z pakietu terra**: rastry wbudowane w moduł,
- **Kolumny arkusza (x, y, wartość)**: raster zapisany jako tabela;
  zmienne **Kolumna x (lon)**, **Kolumna y (lat)**, **Kolumna wartości**;
  współrzędne spoza zakresu stopni (np. w metrach) mają na mapie osie x i y.

Wyniki: **Statystyki opisowe rastra**; opcje: **Odsetek komórek powyżej
progu** z polem **Próg**, **Histogram wartości** z **Liczba klas
histogramu**, **Mapa rastra**.

## Klasyfikacja pokrycia terenu (k-NN / drzewo)

Dane: **Klasa (zmienna celu)** i **Predyktory**. Pole **Metoda**: **k
najbliższych sąsiadów (k-NN)** z **Liczba sąsiadów (k)** albo **Drzewo
decyzyjne**. Podział na zbiór treningowy i testowy ustawiają **Procent
danych treningowych** i **Ziarno losowe**.

Wyniki: **Podział danych**, **Macierz pomyłek (zbiór testowy)**, **Jakość
klasyfikacji (zbiór testowy)**, przy drzewie decyzyjnym jego reguły; opcja
**Wykres granicy decyzyjnej (2 pierwsze predyktory)**.

## Zbiory danych

Po instalacji moduł dodaje do
[Biblioteki](../02-dane/01-biblioteka.md) zbiory danych:

| Zbiór | Opis | Obserwacje × zmienne |
|---|---|---|
| Satelity — konstelacje i orbity | satelity z 11 konstelacji: inklinacja, ekscentryczność, wysokość, okres | 562 × 9 |
| Stacje pomiarowe Europy | stacje naziemne w miastach Europy: współrzędne i pomiary (temperatura, AOD, NDVI) | 150 × 8 |
| Landsat — próbki pikseli | piksele Landsat: 4 pasma, NDVI i klasa pokrycia terenu | 1500 × 6 |
| NDVI — okolice Wrocławia (tabela) | symulowany raster NDVI (siatka 200×200) jako tabela x, y, ndvi | 40000 × 3 |

Okno **O zbiorze** każdego zbioru opisuje zmienne i źródło danych.
