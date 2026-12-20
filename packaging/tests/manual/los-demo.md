# Notatnik i Przewodnik w Dockerze

Z katalogu głównego repozytorium (Compose z obsługą `!override`)

```sh
docker compose -p los-tryby -f docker-compose.yaml -f docker/tryby.compose.yaml --profile main build jamovi
docker compose -p los-tryby -f docker-compose.yaml -f docker/tryby.compose.yaml --profile main up -d jamovi
docker exec los-tryby sh -c 'mkdir -p /root/Documents/jupwr-test-audyt && cp --update=none /usr/lib/jamovi/test-data/los-demo-*.omv /root/Documents/jupwr-test-audyt/'
```

W [instancji testowej](http://localhost:41437/) przycisk **Tryby pracy** obok
**Pomocy** otwiera okno wyboru. Dolne przyciski otwierają przykłady w nowych
kartach jako kopie tymczasowe. Pliki można też otworzyć bezpośrednio przez
**Otwórz → Ten komputer → Dokumenty → jupwr-test-audyt**. W tym przypadku
pracuje się na kopii z Dokumentów. Oryginały w obrazie zachowują dane symulowane.

## Notatnik — los-demo-Pszenica.omv

1. W 72 obserwacjach są trzy odmiany po 24 poletka. Pierwszy blok zawiera
   plon (t/ha), tabelę i wykres pudełkowy. Średnie wynoszą 4,58, 5,30 i 5,85.
2. W spisie wybierz wysokość roślin (cm). Włącz wykres pudełkowy obok
   histogramu. Pierwszy blok powinien zachować swoje ustawienia.
3. Wpisz wniosek i kliknij **Dopisz pod tabelą**. Wybierz inny blok,
   a następnie wróć. Tekst powinien pozostać przy drugiej tabeli.
4. W sekcji **Nowy blok opisowy** wybierz pomiar bez podziału i dodaj
   analizę. W nowej tabeli powinno być 72 obserwacji.

## Przewodnik — los-demo-Woda.omv

1. Gotowy wynik dotyczy tlenu rozpuszczonego (mg/l) na dwóch stanowiskach
   po 30 obserwacji. Wybierz **Różnice między grupami**, pozostaw Tlen
   i Stanowisko, kliknij **Pokaż wynik**. Tabela nie powinna się powielić.
2. Cofnij się, wybierz Temperatura (°C) i **Dodaj analizę**. W nowej
   tabeli średnie wynoszą około 18,4 i 17,0. Wcześniejszy wynik pozostaje.
3. Dopisz wniosek, zapisz jako nowy plik OMV i otwórz go ponownie.
   Sprawdź obecność obu analiz oraz tekstu pod tabelą temperatury.
4. Wybierz **Tryby pracy → Przewodnik** i **Całą próbę**. Dodana analiza
   powinna obejmować wszystkie 60 pomiarów bez podziału.

Panel boczny służy do prostych analiz ilościowych. Kliknięcie wyniku
otwiera standardowy edytor. Wniosek trafia do raportu dopiero po użyciu
**Dopisz pod tabelą**. Przełącznik trybu nie jest zapisywany w pliku OMV.
