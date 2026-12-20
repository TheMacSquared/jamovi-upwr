# Autorecenzja w standardowym widoku

W katalogu repozytorium (Compose z obsługą `!override`)

```sh
LOS_PORT_PREFIX=415 docker compose -p los-review -f docker-compose.yaml -f docker/tryby.compose.yaml --profile main build jamovi
LOS_PORT_PREFIX=415 docker compose -p los-review -f docker-compose.yaml -f docker/tryby.compose.yaml --profile main up -d jamovi
docker exec los-review sh -c 'mkdir -p /root/Documents/jupwr-test-audyt && cp --update=none /usr/lib/jamovi/test-data/los-review-*.omv /root/Documents/jupwr-test-audyt/'
```

W [wersji testowej](http://localhost:41537/) wybierz **Tryby pracy** i jeden
z dwóch przykładów Autorecenzji. To kopie tymczasowe z danymi symulowanymi.
Pliki dostępne są również przez **Otwórz → Ten komputer → Dokumenty →
jupwr-test-audyt**. W tym przypadku pracujesz na plikach z Dokumentów.

1. **los-review-Pszenica.omv** zawiera ANOVA dla plonu i korelację Spearmana.
   W ANOVA włącz η². Porównaj pytanie o praktyczną wielkość różnicy przed
   zmianą i po niej. Wpisz szkic. Wybierz korelację i wyłącz wykres rozrzutu.
   Wróć do ANOVA i sprawdź, czy szkic nadal jest przy właściwym pytaniu.
2. **los-review-Woda.omv** zawiera test t dla dwóch grup i korelację Pearsona.
   Oceń, czy dwie próbki z tego samego dnia można traktować jako niezależne.
   W korelacji włącz wykres rozrzutu. Drugie pytanie powinno się zmienić.
3. Zamknij panel, dodaj **Analizy → Eksploracja → Zmienne ilościowe**.
   Przenieś Tlen do pola Zmienne. Włącz **Autorecenzję** i zaznacz histogram.
   Sprawdź zmianę pytania o rozkład oraz licznika po usunięciu analizy.
4. Dopisz odpowiedzi do raportu, zapisz kopię .omv i otwórz ponownie.
   Sprawdź, czy pod tytułem pozostał pierwotny opis i odpowiedzi. Szkice
   niewłączone do raportu znikają po zamknięciu karty.
