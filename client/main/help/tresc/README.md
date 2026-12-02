# Treść pomocy LOS-stat

Ten katalog zawiera strony okna **Pomoc** (przycisk obok zakładek, klawisz F1).
Pliki są dołączane do programu podczas budowania klienta, więc pomoc działa
bez dostępu do sieci. Ten plik (`README.md` w katalogu głównym) nie jest
wyświetlany w programie.

## Układ

```
tresc/
  01-pierwsze-kroki/      dział (numer ustala kolejność)
    _sekcja.md            tytuł działu: pierwszy nagłówek „# …”
    01-o-programie.md     strona: tytuł to pierwszy nagłówek „# …”
    obrazy/               zrzuty ekranu i rysunki stron tego działu
```

- Kolejność działów i stron wyznaczają przedrostki liczbowe nazw plików.
- Nowy dział: nowy katalog `NN-nazwa/` z plikiem `_sekcja.md`.
- Nowa strona: nowy plik `NN-nazwa.md` w katalogu działu.
- Łącza do innych stron to zwykłe łącza względne do plików,
  np. `[Testy t](../02-analizy/04-testy-t.md)` lub `[Hipotezy](#hipotezy)`
  w obrębie strony. Kotwice nagłówków tworzy się z tekstu bez polskich znaków,
  małymi literami, ze spacjami zamienionymi na łączniki.
- Obrazy: `![Opis](obrazy/panel.png)` (PNG, JPG, SVG, GIF, WebP).
- Łącza do stron internetowych otwierają się w przeglądarce systemowej.

## Pomoc w modułach

Moduł instalowany z pliku `.jmo` może dostarczać własny dział pomocy:

```
<moduł>/inst/pomoc/
  _sekcja.md          tytuł działu, np. „# jRISK — Ryzyko i niezawodność”
  01-przeglad.md      strony działu (jeden poziom, bez podkatalogów)
  obrazy/             rysunki stron
```

- Po instalacji pliki trafiają do `R/<moduł>/pomoc` w katalogu modułu
  (nie `help`: tę nazwę R zajmuje na własną dokumentację pakietu).
  Serwer udostępnia je pod `/modules/<moduł>/help` (JSON: nazwa pliku →
  treść) i `/modules/<moduł>/help/obrazy/<plik>`.
- Okno pomocy pobiera je przy otwarciu i po każdej zmianie listy modułów.
  Dział modułu stoi po działach wbudowanych, ma identyfikator
  `modul-<moduł>` i znika po odinstalowaniu modułu.
- Pomijane są moduły wbudowane w program (opisuje je ten katalog), moduły
  niezgodne z wersją programu i moduły bez katalogu `pomoc`.
- Łącza do stron wbudowanych zapisuje się tak jak między działami:
  `[Biblioteka](../02-dane/01-biblioteka.md)`. Test
  `helpcontent.test.ts` sprawdza łącza w `inst/pomoc` modułów z repozytorium.
- Styl jak w pozostałych stronach (sekcja niżej).

## Styl

- Styl dokumentacyjny: suchy, bezosobowy, bez zwracania się do czytelnika
  („Opcja X: …”, „Wyniki: …”, „ustawia się w …”), bez porad i ocen
  („najlepiej”, „warto”, „lepiej”), bez języka reklamowego i anglicyzmów.
- Kroki procedur: bezokolicznik („Wybrać…”, „Włączyć…”).
- Rzeczowo i krótko.
- Nazwy elementów interfejsu dokładnie tak, jak w programie,
  wytłuszczone: **Analizy → Testy t → Dwie grupy**.
- Strona modułu odpowiada na pytania: do czego służy, jakie dane są potrzebne,
  co pokazują wyniki, gdzie szukać opcji dodatkowych.

## Wzory

- Wzory zapisuje się w notacji TeX: `$…$` w tekście, `$$…$$` jako osobny
  blok (w osobnych wierszach, z pustym wierszem przed i po). Okno pomocy
  składa je biblioteką KaTeX (`helpmath.ts`); obsługiwane polecenia:
  <https://katex.org/docs/supported.html>.
- Wzór w tekście zaczyna się i kończy znakiem innym niż spacja
  (`$x$`, nie `$ x $`); samotny znak `$` pozostaje zwykłym tekstem.
  Wewnątrz `` `…` `` wzory nie są składane.
- Przecinek dziesiętny: `0{,}5`. Wartość bezwzględna: `\lvert x \rvert`.
- Oznaczenia wspólne dla strony objaśnia się raz, na początku.

## Strony analiz (opis metod)

Wzorzec: `03-analizy/04-testy-t.md`. Dla każdej analizy:

1. Ścieżka w menu, pola danych, wymagania (minimalna liczebność, liczba grup).
2. Tabela opcji: **Opcja** (nazwa z programu) | metoda | statystyka |
   oszacowanie | wielkość efektu.
3. Dla każdej metody podrozdział: wzór statystyki i liczby stopni swobody,
   rozkład przy hipotezie zerowej, założenia, wzór wielkości efektu,
   funkcja R użyta w module (`stats::t.test(…)`).
4. Opcje wspólne (hipoteza, założenia, wykresy) – raz, w osobnych rozdziałach.
5. Literatura na końcu strony.

Wzory i funkcje R przepisuje się z kodu modułu (`R/*.R`), nie z podręczników:
opis ma odpowiadać temu, co program faktycznie liczy.
