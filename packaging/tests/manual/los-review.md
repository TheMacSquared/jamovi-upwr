# Autorecenzja

W katalogu repozytorium (Compose z obsługą `!override`)

```sh
LOS_PORT_PREFIX=415 docker compose -p los-review -f docker-compose.yaml -f docker/tryby.compose.yaml --profile main build jamovi
LOS_PORT_PREFIX=415 docker compose -p los-review -f docker-compose.yaml -f docker/tryby.compose.yaml --profile main up -d jamovi
docker exec los-review sh -c 'mkdir -p /root/Documents/jupwr-test-audyt && cp --update=none /usr/lib/jamovi/test-data/los-review-*.omv /root/Documents/jupwr-test-audyt/'
```

W [wersji testowej](http://localhost:41537/) otwórz jeden z poniższych plików
przez **Otwórz → Ten komputer → Dokumenty → jupwr-test-audyt**.
Wybierz **Autorecenzja** w nagłówku Wyników lub obok Pomocy w skórce Kamień.

1. **los-review-Pszenica.omv** zawiera ANOVA dla plonu i korelację Spearmana.
   W ANOVA włącz η². Porównaj pytanie o praktyczną wielkość różnicy przed
   zmianą i po niej. Wpisz szkic. Wybierz korelację i wyłącz wykres rozrzutu.
   Wróć do ANOVA i sprawdź, czy szkic nadal jest przy właściwym pytaniu.
2. **los-review-Woda.omv** zawiera test t dla dwóch grup i korelację Pearsona.
   Oceń, czy dwie próbki z tego samego dnia można traktować jako niezależne.
   W korelacji włącz wykres rozrzutu. Drugie pytanie powinno się zmienić.
3. Zamknij panel, dodaj **Analizy → Eksploracja → Zmienne ilościowe**.
   Przenieś Tlen do pola Zmienne. Włącz **Autorecenzję** i zaznacz histogram.
   Sprawdź zmianę pytania o rozkład oraz listy po usunięciu analizy.
4. Dopisz odpowiedzi do raportu, zapisz kopię .omv i otwórz ponownie.
   Sprawdź, czy pod tytułem pozostał pierwotny opis i odpowiedzi. Szkice
   niewłączone do raportu znikają po zamknięciu karty.

## Przełączanie widoków

1. W pustym dokumencie sprawdź, czy obok Pomocy widnieje **Standardowy ▾**.
   W nagłówku **Wyniki** otwórz i zamknij **Autorecenzję**. Przycisk zmienia
   kolor, a po dodaniu dwóch analiz nadal ma tę samą etykietę bez licznika.
2. Przy otwartym panelu wybierz **Notatnik**. Panel powinien pozostać po prawej,
   a spis treści pojawić się po lewej. Kliknij inny tytuł w spisie, a potem wybierz
   analizę z listy w Autorecenzji. Oba panele powinny wskazywać tę samą analizę,
   a Notatnik pozostać otwarty. Dopisz odpowiedź: przy tytule w spisie pojawi się ✓.
   Wróć do trybu standardowego. Sprawdź nazwę trybu po każdej zmianie.
3. W skórce Kamień otwórz **Autorecenzję** obok Pomocy. Wróć do skórki Papier
   i sprawdź, czy podświetlony przycisk wrócił do nagłówka Wyników.
