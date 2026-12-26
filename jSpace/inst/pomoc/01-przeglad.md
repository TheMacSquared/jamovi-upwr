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
| Mapa punktowa i statystyki regionalne | Dane przestrzenne | punkty o współrzędnych geograficznych na mapie, statystyki według państw |
| Autokorelacja przestrzenna | Dane przestrzenne | I Morana i wariogram dla punktów lub komórek rastra |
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

Analizy nie ma już w menu, ale zapisane pliki nadal ją uruchamiają. Do nowych
porównań służy [ANOVA](../03-analizy/05-anova.md): zmienna zależna, np.
`wysokosc_km`, i czynnik, np. `konstelacja`.

## Mapa punktowa i statystyki regionalne

Dane: **Długość geograficzna (lon)**, **Szerokość geograficzna (lat)**,
opcjonalnie **Wartość** i **Grupa**. Pole **Zakres mapy**: **Dopasuj do
danych**, **Europa**, **Cały świat**.

Wyniki: mapa punktowa; opcje: **Statystyki według państw**, **Korelacja
wartości z szerokością geograficzną**, **Kartogram (państwa)**
z **Agregacja na kartogramie** (**Średnia**, **Mediana**, **Liczba punktów**).

## Autokorelacja przestrzenna

Sprawdza, czy wartości w pobliskich punktach są do siebie podobne. Dane:
**Współrzędna x (lon)**, **Współrzędna y (lat)**, **Wartość** i opcjonalnie
**Zmienne wyjaśniające**. Z tymi ostatnimi analiza bada także reszty z regresji
liniowej, czyli to, czego te zmienne nie wyjaśniają.

Pole **Sąsiedzi**: **k najbliższych punktów** z **Liczba sąsiadów (k)** albo
**Punkty w promieniu** z polem **Promień** (w km dla stopni, w jednostkach
współrzędnych dla układu płaskiego).

Wyniki: tabela **I Morana**; opcje: **Wykres Morana**, **Wariogram**, **Opis
zastosowanych metod**. W sekcji **Zaawansowane**: **Współrzędne** (stopnie albo
układ płaski), **Liczba permutacji**, **Ziarno losowe**, **Liczba klas
odległości** i **Największa odległość** wariogramu.

Przykłady: zbiór stacji Europy z wartością `temperatura` i zmiennymi
wyjaśniającymi `lat` i `wysokosc`; zbiór NDVI z wartością `ndvi` i największą
odległością wariogramu 5000 (metrów).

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
klasyfikacji (zbiór testowy)**, **Trafność** z przedziałem ufności i trafnością
przy wskazywaniu zawsze najczęstszej klasy, przy drzewie decyzyjnym jego reguły; opcje **Walidacja krzyżowa** z polem **Liczba części**
i **Wykres granicy decyzyjnej (2 pierwsze predyktory)**.

## Zbiory danych

Po instalacji moduł dodaje do
[Biblioteki](../02-dane/01-biblioteka.md) zbiory danych:

| Zbiór | Opis | Obserwacje × zmienne |
|---|---|---|
| Satelity — konstelacje i orbity | satelity z 11 konstelacji: inklinacja, ekscentryczność, wysokość, okres | 562 × 9 |
| Stacje meteorologiczne Europy | średnia temperatura w 2023 r., współrzędne i wysokość stacji (NOAA GHCN-Monthly) | 462 × 8 |
| Stacje IMGW — Polska 2023 | średnia temperatura i suma opadów w 2023 r., współrzędne i wysokość stacji (IMGW-PIB) | 95 × 7 |
| Landsat — próbki pikseli | piksele Landsat: 4 pasma, NDVI i klasa pokrycia terenu | 1500 × 6 |
| NDVI — okolice Wrocławia (tabela) | obraz Sentinel-2 z 14.08.2026: pasma czerwone i NIR oraz NDVI, siatka 200×160 | 32000 × 5 |

Okno **O zbiorze** każdego zbioru opisuje zmienne i źródło danych.
