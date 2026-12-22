# Notatnik w Dockerze

Z katalogu głównego repozytorium (Compose z obsługą `!override`)

```sh
docker compose -p los-tryby -f docker-compose.yaml -f docker/tryby.compose.yaml --profile main build jamovi
docker compose -p los-tryby -f docker-compose.yaml -f docker/tryby.compose.yaml --profile main up -d jamovi
docker exec los-tryby sh -c 'mkdir -p /root/Documents/jupwr-test-audyt && cp --update=none /usr/lib/jamovi/test-data/los-demo-*.omv /root/Documents/jupwr-test-audyt/'
```

W [instancji testowej](http://localhost:41437/) otwórz plik przez
**Otwórz → Ten komputer → Dokumenty → jupwr-test-audyt**.
Kliknij obok Pomocy **Notatnik**.
Zapisuj zmiany w kopii.

## Zmiana kolejności i wnioski

1. Otwórz **los-review-Pszenica.omv**. W Notatniku kliknij ANOVA. Opcje
   powinny rozwinąć się bezpośrednio pod tytułem, a po ponownym kliknięciu
   zwinąć. Pod tytułami widać nazwy zmiennych. Rozwiń je, zmień tytuł i dopisz wniosek do raportu. Przy korelacji zostaw szkic
   i sprawdź znak ✎ przy jej tytule.
2. Przeciągnij korelację nad ANOVA. Sprawdź spis i raport. Wybierz ponownie
   korelację i sprawdź szkic. Przetestuj także strzałki oraz powrót do ustawień.
3. W trybie standardowym kliknij tabelę prawym przyciskiem, wybierz
   **Analiza → Przenieś niżej**. Sprawdź kolejność w Autorecenzji.
4. Zapisz kopię .omv i otwórz ją ponownie. Zweryfikuj kolejność, tytuł,
   wykresy i wniosek przy ANOVA. Szkic nie powinien się zapisać.
5. Powtórz z **los-demo-Pszenica.omv**, gdzie obie analizy są tego samego
   typu. W **los-demo-Woda.omv** przy jednym wyniku strzałki są nieaktywne.
