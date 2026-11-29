# Test znaków w testach t (jTestyT 0.4.9)

Plik: `Otwórz → Ten komputer → Dokumenty → jupwr-test-audyt → test-znakow.csv`.
Analizy: `Analizy → Testy t → Próby sparowane` oraz `→ Jedna próba`.

30 osób, pomiary `przed` i `po`. Różnice przed − po są skośne: 21 małych
dodatnich, 7 dużych ujemnych, 2 równe zeru (osoby 4 i 18).

| Nr | Ustawienia | Oczekiwane |
|---|---|---|
| 1 | Próby sparowane, para przed – po, ustawienia domyślne | Tylko wiersz t Studenta; sekcja „Zaawansowane” zwinięta |
| 2 | Jak 1 + „Zaawansowane → Test znaków” | Drugi wiersz „Znaków”: statystyka 21, p ≈ 0,0125, oszacowanie 0,65 (mediana różnic), wielkość efektu 0,500 |
| 3 | Jak 2 + Wilcoxona | Trzy wiersze w kolejności t, Wilcoxon, znaków; p testu znaków wyraźnie inne niż p testu t |
| 4 | Jak 2, hipoteza „Większa (>)” | Statystyka nadal 21, p ≈ 0,0063 (połowa dwustronnego) |
| 5 | Jak 2 + „Opis zastosowanych metod” | Opis testu znaków (dwumianowy, zera pomijane) i jego wielkości efektu; bez liczb z wyników |
| 6 | Odznaczenie testu znaków | Wiersz znika, tabela bez powtórzonych wierszy |
| 7 | Jedna próba, zmienna przed, wartość testowa 60, test znaków | Wiersz „Znaków”: statystyka = liczba wartości > 60, oszacowanie = mediana − 60 |
| 8 | Jedna próba, wartość testowa równa każdej wartości (np. nowa kolumna stała) | Nota „wszystkie różnice są równe zeru” zamiast wiersza |
| 9 | Zapis .omv, zamknięcie, otwarcie | Test znaków zaznaczony, ten sam wiersz |
| 10 | Dwie grupy | Brak opcji testu znaków (bez zmian w panelu) |
