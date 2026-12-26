# Historia decyzji i kolejka zadań jUPWR

Pełne opisy zadań dydaktycznych i technicznych, przeniesione z `AGENTS.md`.
Bieżące zasady pracy są w [AGENTS.md](../AGENTS.md); tam też jest spis zadań
ze statusem. Przed pracą nad modułem przeczytaj tutaj jego zadanie: zawiera
decyzje, świadome pominięcia i pułapki.

## Kolejka dydaktyczna i historia decyzji

Numerację zachowano dla odsyłaczy do wcześniejszych decyzji. Opisy zrealizowanych
zadań dokumentują stan z czasu prac. Bieżące wydania opisują rejestr modułów
i [CHANGELOG.md](../CHANGELOG.md). Nowe zadania wpisuj do odpowiedniej kolejki
w tym pliku i podawaj pliki docelowe oraz oczekiwane zachowanie.

### Mapa drogowa jUPWR 1.0.0 (decyzja 2026-09-04, wariant „kurs podstawowy")
Definicja 1.0.0: każde menu kursu podstawowego ma analizy jUPWR (rdzeń →
„Zaawansowane") i KAŻDA analiza jUPWR ma „Opis zastosowanych metod"
(zadanie 19). Analizy poza kursem zostają jmv, widoczne (precedens: MANCOVA,
logLinear), ewentualnie na końcu podmenu przez `JUPWR_MENU_LAST`.
Kolejność prac:
1. Opisy metod w istniejących modułach: jTestyT → jANOVA (razem
   z zadaniem 16: przycinanie not to ta sama robota).
2. jCI, jboot, jperm (własne moduły, starsze): najpierw przegląd panelu
   wg obecnego schematu „krytyczne → opcjonalne → do usunięcia", potem opisy.
   Decyzje z przeglądu (2026-09-04):
   - jperm 0.2.0 ZROBIONE: konwencje jTestyT (`vars`/`pairs`/`group`,
     `hypothesis` different/greater/less jako ComboBox, `testValue`, `plot`),
     wiele zmiennych naraz, rdzeń = Hipoteza/Wykres/Opis metod, Zaawansowane =
     liczba permutacji, ziarno, test dokładny; opis metod; podpisy w menu.
     Permutacje zostają osobnym menu (dydaktycznie oddzielone od klasycznych).
   - jCI ZOSTAJE osobnym modułem i ma nieść ciężar przedziałów ufności
     (dydaktycznie CI przed testami): rozbudować CI w jCI, a w testach
     (jTestyT) CI tylko w prostej postaci albo wcale — podział obowiązków
     jako osobne zadanie. Błędy do naprawy w jCI: CI Spearmana wzorem
     Fishera dla Pearsona (i wstęga OLS na wykresie), wykres różnicy
     proporcji bez przedziału, „Newcombe" z podwójnym z; „Error bar plot"
     po angielsku; brak menuSubtitle.
   - jCI 0.2.0 ZROBIONE = jCI + jboot SCALONE (decyzja 2026-09-04): jboot
     usunięty z drzewa i skryptów builda (Dockerfile, build.ps1,
     20-modules.sh, MODULES.md, groupOrder klienta). W każdej analizie jCI
     lista „Metoda przedziału": klasyczna (t / Welch / Wilson /
     Clopper-Pearson / Wald / Newcombe / Fisher z / t dla lm) albo
     bootstrap percentylowy / BCa (pakiet boot; „Zaawansowane": B, ziarno,
     histogram replikacji). Nowe analizy: `ciregression` (wyraz wolny
     i nachylenie, pasmo klasyczne z predict() albo bootstrapowe)
     i `cibootstrap` „Jak działa bootstrap" (podgrupa Dydaktyka, próby krok
     po kroku + zbieżność). Średnia jednej próby ma listę miary
     (średnia/mediana/ucięta; mediana i ucięta wymuszają bootstrap
     percentylowy z notą). Naprawione: CI Spearmana (Bonett-Wright),
     Newcombe bez podwójnego z (zwalidowany z Newcombe 1998), wykres
     różnicy proporcji rysuje przedział (Gardner-Altman na skali udziału).
     Silnik: `jCI/R/utils.R` (`bootCI` — jedno losowanie daje wszystkie
     statystyki, np. oba współczynniki regresji; BCa z fallbackiem do
     percentyli, gdy boot.ci zwraca NULL). Świadomie bez: showClassical
     (testy są w jTestyT), metody „basic", CI per poziom w proporcji
     (jCzest zgodność). Stare .omv z jboot i jCI 0.1.0 nie otwierają tych
     analiz.
3. Eksploracja: moduł `jEksplor` zamiast rozszerzania jmv descriptives
   z zadania 9 — zakres z zadania 9 przechodzi do niego; jmv::descriptives
   ukryte. STAN: `ilosciowe` ZROBIONE (0.1.0; decyzje 2026-09-04: kwartyle
   w rdzeniu, „Podziel według" jak w jmv — wiele zmiennych, kombinacje
   poziomów; łodyga-liście pominięte; bez CI średniej i bez wag). Rdzeń:
   N, braki, średnia, mediana, Q1/Q3, SD, min, max, V; układ tabeli
   wiersze/kolumny (kolumny budowane w .init z opcji, `clearWith` na
   wszystkich statystykach); Zaawansowane: położenie (dominanta, suma,
   geometryczna, harmoniczna, ucięta, winsoryzowana), rozproszenie
   (wariancja, rozstęp, IQR, odch. przeciętne, MAD bez stałej, ćwiartkowe,
   V_Q, typowy obszar), kształt (G1/G2 z SE jak SPSS/jmv, Pearsona,
   kwartylowa), kwantyle i punkty podziału, wartości skrajne, koncentracja
   (Gini, Lorenz), wykresy (histogram+gęstość, pudełkowy+skrzypce+punkty+
   średnia, ECDF); Założenia: Shapiro, Lilliefors i Anderson-Darling
   w czystym R (zwalidowane z nortest, p wg Dallala-Wilkinsona/Stephensa),
   Q-Q. `szereg` ZROBIONE: klasy wg Sturgesa / liczby / szerokości
   (lewostronnie domknięte, opcjonalny początek), tabela z środkami,
   licznościami, częstościami i skumulowanymi, miary interpolowane
   z szeregu (średnia, mediana, dominanta, wariancja, SD) obok wartości
   z danych, histogram klas i ogiwa. `jakosciowe` ZROBIONE: własna
   implementacja (nie port jmv qualitative): tabela liczności z % i
   skumulowanymi albo tabela krzyżowa z jedną zmienną grupującą (% w
   kolumnie/wierszu/ogółem), podsumowanie (N, braki, kategorie, dominanta
   z udziałem), słupkowy i mozaikowy. jmv::descriptives i jmv::qualitative
   ukryte w kliencie (kod jmv nietknięty). ETAP 3 ZAMKNIĘTY.
4. Regresja: moduł `jRegr` tylko z korelacją, regresją liniową (prostą
   i wieloraką) i logistyczną dwumianową; wielomianowa i porządkowa
   zostają jmv (widoczne, później — po 1.0.0). Decyzje 2026-09-04:
   ukryć jmv::linReg całkowicie (bez bloków, średnich brzegowych, wag,
   interakcji), jmv::simpleCorr i jmv::corrMatrix też; jmv::corrPart,
   logRegMulti, logRegOrd widoczne na końcu menu (JUPWR_MENU_LAST).
   Predyktory jakościowe z WYBOREM poziomu odniesienia (deklaratywnie jak
   `refLevels` w jmv linReg: Array items (factors) + ListBox z
   LevelSelector). Korelacja: przy DOKŁADNIE 2 zmiennych tabela jednego
   wiersza (r, CI, p, N) i rozrzut, przy >2 macierz — bez macierzy 2×2
   z polami redundantnymi. Kolejność: korelacja → liniowa → logistyczna.
   STAN: jRegr 0.1.0 ZROBIONE — `korelacja` (para: jeden wiersz z CI
   i rozrzut; ≥3: dolny trójkąt macierzy jako komórki tekstowe r/p/N
   z gwiazdkami, macierz rozrzutów jako panele par), `liniowa` (lm; R²,
   R² skoryg., F, RMSE; b, SE, t, p, CI; β; ANOVA typu II przez car;
   AIC/BIC; Shapiro reszt, Q-Q, reszty vs dopasowane, Durbin-Watson
   z p przez car (ziarno 1), VIF liczony ręcznie na kolumnach macierzy
   modelu, Cook; rozrzut z prostą tylko przy jednym predyktorze
   ilościowym; zapis przewidywanych i reszt), `logistyczna` (glm logit;
   wybór kategorii „zdarzenie" opcją Level, domyślnie DRUGI poziom;
   dewiancja, test LR, R² McFaddena i Nagelkerkego; b, SE, z, p, OR z CI;
   tabela klasyfikacji i trafność/czułość/swoistość/AUC przy progu;
   ROC w czystym R; krzywa logistyczna przy jednym predyktorze; VIF,
   Cook; zapis prawdopodobieństw). Poziomy odniesienia: opcja Array
   `refLevels` z `items: (factors)` + ListBox z LevelSelector, JS
   `jamovi/js/<analiza>.js` ustawia `variable` selektora (wzór jmv).
   Ukryte: jmv::simpleCorr, corrMatrix, linReg, logRegBin. Kolejność menu
   Regresja (2026-09-04): Korelacja → Korelacja cząstkowa → Regresja liniowa,
   belka „Regresja logistyczna" (jRegr logistyczna ma `menuSubgroup: Logistic
   Regression` — klucz NIEtłumaczony jak w jmv, tytuł tłumaczy i18n jmv) →
   dwupoziomowa → Porządkowa → Wielomianowa. Mechanizm: `JUPWR_MENU_ORDER`
   w `client/common/jupwr.ts` (stabilne sortowanie w podmenu; nienotowane =
   500, `JUPWR_MENU_LAST` = 1000). ETAP 4 ZAMKNIĘTY — mapa drogowa
   1.0.0 w części „moduły" wykonana; do wydania 1.0.0 zostaje bump wersji
   jUPWR, CHANGELOG, MODULES.md, .jmo modułów opcjonalnych i buildy
   natywne.
5. Podział obowiązków jCI ↔ jTestyT (decyzja 2026-09-04, wariant A —
   ścisły): jTestyT = tylko testowanie (statystyka, df, p, różnica i d
   Cohena jako punkty, bez przedziałów, bez opcji poziomu ufności, wykres
   tylko pudełkowy); jCI = estymacja (przedziały klasyczne i bootstrap,
   Gardner-Altman, d Cohena z przedziałem niecentralnego t w różnicy
   średnich i parach, wybór Student/Welch). Opis metod jTestyT odsyła do
   jCI. Wersje: jTestyT 0.4.0, jCI 0.3.0. ZROBIONE: w jTestyT usunięte
   `ciWidth`, `plotType`, kolumny CI różnicy i d, `estimationPlot`
   i `dInterval`; wykres = `boxPlotTests` (pudełka + punkty + średnia,
   linia odniesienia dla wartości testowej / zera; w parach trzecie
   pudełko różnic). W jCI: `ciTwoMeansStudent` (metoda `student`
   w różnicy średnich), `dInterval` przeniesiony z jTestyT, opcja
   `effSize` (d Cohena z przedziałem niecentralnego t) w różnicy średnich
   i parach. Stare .omv z jTestyT ≤ 0.3.0 tracą kolumny CI.
WYDANIE 1.0.0 (2026-09-04): numer nadany zamiast 0.9.5.7 (ten sam dzień, bez
dystrybucji natywnej); wszystkie moduły mapy drogowej gotowe; do zrobienia na
maszynach docelowych: build Windows (build.ps1) i macOS (skrypty packaging),
przebudowa .jmo modułów opcjonalnych oznaczonych w MODULES.md „do zbudowania".
Poza zakresem 1.0.0: opisy metod dla wykresów scatr (świadomie nie),
regresja wielomianowa/porządkowa, jRol oraz moduły opcjonalne (jRISK,
jSpace) — te dostają opisy później, w miarę potrzeby.
Zasada (decyzja 2026-09-04, „by design"): opis metod mówi „co" i „jak"
(np. „poziomy w kolejności alfabetycznej — odwrotna kolejność odwraca OR"),
NIGDY „dlaczego" (np. dlaczego ART zamiast rang na surowych danych). Opis
porządkuje to, co zrobiono; nie jest materiałem dydaktycznym — wyniki mają
nie być przeładowane treścią. Objaśnienia „dlaczego" wypadają z aplikacji
razem z przycinaniem not (zadanie 16).

### Zadanie 8: jRol — doświadczalnictwo rolnicze — ZREALIZOWANE 0.1.0 (obecnie moduł wewnętrzny)
Katalog `jRol/` (wzór: jCI; pierwotnie jDosw, przemianowany i zmieniony na opcjonalny,
bo to moduł jednego kursu; budowa: macOS 72-jmo-jrol.sh, Windows build.ps1 krok 4g), wspólny silnik w `R/utils.R`. Menu „Doświadczalnictwo":
układ całkowicie losowy (crd), losowanych bloków (rcbd), kwadrat łaciński (latin),
split-plot (splitplot) — każdy z tabelą ANOVA (SS sekwencyjne, w split-plot błąd (a)
z `blok:A` i błąd (b) resztowy), porównaniami wielokrotnymi (Tukey HSD domyślnie,
NIR/LSD, Scheffé, Dunnett przez mvtnorm, Holm; świadomie BEZ Duncana i SNK),
grupami jednorodnymi CLD (insert-absorb; konwencja R: „a" = najniższa średnia),
różnicą graniczną per para (jedna NIR w nocie, gdy liczebności równe), wykresem
średnich z literami (SE/CI/SD), interakcji, reszt, testami Levene'a/Bartletta
i Shapiro reszt. W split-plot porównania A przy różnych B używają błędu łączonego
z df Satterthwaite'a (klasyczne wzory). Analiza `plan`: randomizacja układu +
mapa pola. Zależności: base R + mvtnorm + car (w modules/base/R). Zbiory
w bibliotece jRol (`jRol/data`, `data-raw/datasets.R`): oats (Yates, split-plot),
pszenica_latin (syntetyczny kwadrat łaciński) — przeniesione z jDane.
Testy: `jRol/tests/testthat` (silnik vs aov/TukeyHSD/multcomp + integracyjne).

### Zadanie 9: Eksploracja — rozszerzenia statystyk opisowych (wariant B) — ZREALIZOWANE w jEksplor (mapa drogowa, etap 3; bez łodygi-liści)
Pliki `jmv/jamovi/descriptives.{a,u,r}.yaml`, `jmv/R/descriptives.b.R`: nowe
checkboxy: średnia geometryczna/harmoniczna/ucięta/winsoryzowana; odchylenie
przeciętne, MAD, odchylenie ćwiartkowe, V_Q, typowy obszar zmienności; skośność
Pearsona i kwartylowa; sekcja „Koncentracja": Gini + krzywa Lorenza; normalność:
Lilliefors, Anderson-Darling; wykresy: ECDF, łodyga-liście. Osobna nowa analiza
w menu Eksploracja: „Szereg rozdzielczy" (klasy wg Sturgesa/liczby/szerokości,
tabela liczności i częstości skumulowanych, średnia/dominanta/mediana
interpolowane z szeregu). Nie przywracać CI dla średniej (jest w jCI).

### Zadanie 10: testy nieparametryczne (wariant C — hybryda) — ZROBIONE (zakres zawężony 2026-11-29)
Część ANOVA (Kruskal-Wallis z ε² i Dunnem, Jonckheere-Terpstra, test mediany
Mooda, Friedman z W Kendalla, Nemenyi/Conover, test Page'a oraz ART — aligned
rank transform dla układów czynnikowych, własna implementacja zwalidowana
z ARTool) jest w jANOVA jako przełączniki w panelach „ANOVA" i „ANOVA
powtórzonych pomiarów"; jmv::anovanp i jmv::anovarmnp ukryte w kliencie.

Zawężenie 2026-11-29. Testy t jmv są ukryte, więc dodatki trafiają do jTestyT,
nie do jmv. Zbyt wiele testów przeładowuje panel, a studenci i tak pomijają
większość opcji. Każda analiza jTestyT ma już parę test parametryczny + rangowy
oraz Shapiro-Wilka, Q-Q i Levene'a. Dodany jest tylko test znaków:
- jTestyT 0.4.9, `ttestone` i `ttestpaired`, opcja `sign` (domyślnie false)
  w zwiniętej sekcji „Zaawansowane”; wiersz „Znaków” w tabeli testów;
- dokładny `binom.test` liczby różnic dodatnich (p = 0,5), różnice równe zeru
  pomijane; statystyka = n₊, oszacowanie = mediana − wartość testowa (albo
  mediana różnic), wielkość efektu (n₊ − n₋) / (n₊ + n₋); same zera dają notę;
- powód: nie zakłada symetrii rozkładu różnic jak Wilcoxon, a dydaktycznie
  łączy się z rozkładem dwumianowym.

Świadomie pominięte (nie wdrażać bez nowej decyzji):
- mediana Mooda dla dwóch grup: jest w jANOVA (działa dla k = 2), mała moc;
- K-S dwóch prób: bada cały rozkład, a studenci czytają go jako test średnich;
- Q Cochrana: jest w jCzest (`zalezne`);
- K-S/Lilliefors jednej próby: normalność sprawdza Shapiro-Wilk; ewentualny
  test zgodności z zadanym rozkładem pasowałby do distrACTION (zadanie 28);
- Fligner-Killeen, Ansari-Bradley: niszowe, jednorodność pokrywa Levene;
- test serii: losowość kolejności, miejsce w zadaniu 11 (`jSzereg`), jeśli w ogóle.
Moduł `jNiepar/` nie powstaje.

### Zadanie 11: jSzereg — szeregi czasowe (moduł wbudowany)
Nowy katalog `jSzereg/`. Menu „Szeregi czasowe": indeksy dynamiki (łańcuchowe,
jednopodstawowe, średnie tempo), średnie ruchome, dekompozycja addytywna/
multiplikatywna i wskaźniki sezonowości, wygładzanie wykładnicze (Holt-Winters),
trend liniowy/wielomianowy z prognozą. Base R (`decompose`, `HoltWinters`).

### Zadanie 12: jMoc — moc testu i liczebność próby (moduł wbudowany)
Nowy katalog `jMoc/` (wzór: jpower z biblioteki jamovi, ale po polsku, jak fork
distrACTION). Menu „Moc testu": test t (jedna/dwie/pary), proporcje, korelacja,
ANOVA jednoczynnikowa, χ²; tryby: moc / n / wykrywalny efekt; wykresy krzywych
mocy. Czyste R (`power.t.test` i własne) lub `pwr` bundlowany.

### Zadanie 13: jML — wstęp do uczenia maszynowego (moduł wbudowany)
Nowy katalog `jML/`. Menu „Uczenie maszynowe": bez nadzoru (k-średnich z łokciem
i silhouette, hierarchiczne z dendrogramem, zapis klastra do zmiennej), z nadzorem
(k-NN, drzewo decyzyjne z rysunkiem własną geometrią, naiwny Bayes, regresja
logistyczna jako klasyfikator z ROC/AUC, bagging drzew), dydaktyka (przeuczenie
na żywo: błąd trening vs test w funkcji złożoności; walidacja krzyżowa; kompromis
obciążenie-wariancja). Wspólne: podział trening/test z ziarnem, macierz pomyłek,
metryki (dokładność, precyzja, czułość, F1, kappa; RMSE, MAE, R²). Zależności:
class, rpart, cluster, MASS, nnet (recommended, w R jamovi). Analiza klasyfikacji
w jSpace zostaje bez zmian (kontekst kosmiczny). Biplot PCA jako opcja w jmv pca.

### Zadanie 14: jANOVA — ANOVA jUPWR zamiast ANOVY jmv (wariant D) — ZREALIZOWANE 0.3.0
Katalog `jANOVA/` (wbudowany), menuGroup ANOVA (pozycje lądują w menu ANOVA obok
testów nieparametrycznych jmv). Analizy: `anova` (zależna, czynniki, czynniki
blokujące addytywne, kowarianty; SS typu I/II/III przez car::Anova z contr.sum;
Welch dla jednego czynnika; η², η²p, ω²; post-hoc na średnich brzegowych emmeans:
Tukey/Dunnett vs pierwszy poziom/Brak z literami CLD i różnicą graniczną
(od 0.5.0; przy Welchu i jednym czynniku Games-Howell i Dunnett z osobnymi
wariancjami, lista podmieniana w `js/anova.js`, a R decyduje sam przez
`phEffectiveMethod`; przy Welchu i ≥ 2 czynnikach średnie bez liter z notą;
`nonpar` przy jednym czynniku ukrywa porównania parametryczne i wykres
średnich); kontrasty przez emmeans::contrast; Levene/Bartlett/Shapiro,
Q-Q, reszty do arkusza) i `anovarm` (format DŁUGI: zależna, jednostka, czynniki
wewnątrz- i międzyobiektowe, kowarianty; afex::aov_ez z include_aov; Mauchly,
poprawki GG/HF; emmeans model="univariate", poziomy wewnątrzobiektowe mapowane
z make.names). Silnik wspólny w `R/utils.R` (wywodzi się z jRol).
Panel „streamline" (decyzja 2026-09-02): rdzeń = zmienne, „Nierówne wariancje
(Welch)", „Nieparametrycznie (rangi)", „Wielkość efektu (η²p)", metoda porównań,
α, tabela par, wykresy; „Założenia" i „Zaawansowane" (bloki, kowarianty, typ SS,
interakcje, η²/ω², komórki interakcji, d Cohena, kontrasty, opisowe, słupki
błędów, reszty do arkusza) zwinięte. Jeden przełącznik `nonpar` sam wybiera:
1 czynnik → Kruskal-Wallis z ε² i Dunnem-Holmem (litery); ≥ 2 czynniki → ART
(Wobbrock 2011: inkluzja-ekskluzja średnich komórkowych, rangi, ANOVA typu III
lub afex na rangach, zgodne z ARTool) z porównaniami efektów głównych na
wyrównanych rangach; w RM 1 czynnik wewnątrz → Friedman z W Kendalla i Nemenyim.
`welch` = Welch (1 czynnik, = oneway.test) lub Welch-James (Johansen 1980:
kontrasty Kroneckera, Σ = diag(s²/n), F = T/(q+2A−6A/(q+2)), df2 = q(q+2)/(3A);
walidacja z welchADF, na CRAN brak wydania dla R 4.6 — instalować z archiwum).
Usunięte świadomie: test mediany, Jonckheere, Page, Bonferroni, Conover, HC3;
w 0.5.0 NIR, Holm i Scheffé z post-hoc (NIR zostaje w jRol).
UI warunkowe: `jamovi/js/anova.js`, `anovarm.js` (jus 3.0: handlery
`<kontrolka>_changed`, `view_updated`, `ui.x.setPropertyValue('enable', …)`).
PUŁAPKA: wrapper analizy `anova()` zasłania `stats::anova` — w kodzie modułu
zawsze `stats::anova(...)`. Ukrywanie analiz jmv: `JUPWR_HIDDEN_ANALYSES`
w `client/common/jupwr.ts` (jmv::anovaOneW, anova, ancova, anovaRM, …) filtrowane
w `client/main/ribbon/analysetab.ts` (a `JUPWR_MENU_LAST` przesuwa np. jmv::mancova
na koniec podmenu); UWAGA: klucze to `ns::name` z pola `name:`
w .a.yaml jmv, czyli camelCase (anovaOneW, anovaRM, anovaNP, anovaRMNP, ttestIS,
ttestPS, ttestOneS), nie nazwy plików. Kod jmv nietknięty, stare pliki .omv
otwierają się. MANCOVA jmv zostaje widoczna (jANOVA jej nie obsługuje).

### Zadanie 15: jTestyT — testy t jUPWR zamiast testów t jmv — ZREALIZOWANE 0.2.0
Katalog `jTestyT/` (wbudowany, menuGroup T-Tests): `ttestone`, `ttesttwo`,
`ttestpaired` z PŁASKIM panelem w stylu jmv (decyzja: testy t są zbyt proste
na podział rdzeń/zaawansowane; każdy test to osobny checkbox, żeby dało się
odznaczyć Studenta i zostawić Wilcoxona): „Testy" (t Studenta, t Welcha [dwie
grupy], Mann-Whitney / Wilcoxon), „Hipoteza" (wartość
testowa + lista), „Dodatkowe statystyki" (poziom ufności, opisowe), „Wykres",
„Sprawdzenie założeń" (Shapiro, Q-Q, Levene). Zawsze: różnica z CI i d Cohena
z CI (niecentralny t, `dInterval`). Wykresy: grup i różnicy (Gardner-Altman,
oś różnicy po prawej zakotwiczona w średniej drugiej grupy), par i różnicy,
średniej z H₀. Usunięte świadomie: czynnik Bayesa (osobny moduł w planach),
permutacje i bootstrap (są w jperm/jCI), test znaków, K-S. Ukryte w kliencie:
jmv::ttestis, ttestps, ttestones.

### Zadanie 16: przegląd podpisów (not) pod tabelami w jANOVA, jTestyT, jRol — ZROBIONE dla jCzest, jTestyT, jANOVA (zadanie 19); zostaje jRol
Noty pod tabelami (setNote) rozrosły się: po kilka zdań o metodzie, konwencji liter,
różnicy granicznej, poziomie CI. Przejrzeć gruntownie: każda nota ma mieć jedno
zdanie z tym, co niezbędne do odczytania tabeli; objaśnienia metod przenieść do
dokumentacji/handoutu. Sprawdzić też długość podtytułów wykresów (obcinane przy
długich nazwach zmiennych/poziomów).

### Zadanie 17: jCzest — częstości jUPWR zamiast analiz częstości jmv (wzór jANOVA) — ZREALIZOWANE (0.2.3; wszystkie 6 punktów „do dodania”, bez Mantela-Haenszela; warstwy w `tabela` od 0.2.6 — testy i miary osobno w każdej warstwie + „Ogółem”, wykres w panelach; tak samo „Warstwy” w jEksplor `jakosciowe` 0.1.7 — osobna tabela na warstwę + łączna)
Katalog `jCzest/` (wbudowany, menuGroup „Częstości"). Diagnoza kategorii jmv
(2026-09-03): problem odwrotny niż w ANOVIE — panel nie jest przeładowany, tylko
PUSTY. `contTables` ma 40 opcji, wszystkie w zwiniętych sekcjach; po wrzuceniu
zmiennych widać samą tabelę liczności i χ². Domyślnie wyłączone jest wszystko,
czego trzeba do interpretacji: procenty wierszami, liczebności oczekiwane,
V Craméra. Sprawdzone w kodzie: jedyny `Notice` w `jmv/R/conttables.b.R:38`
dotyczy ważenia danych — **nie ma żadnej kontroli założenia E ≥ 5**; tabela `nom`
ma dla V Craméra wyłącznie kolumnę `Value` (bez CI); tabela `chiSq` nie ma
kolumny z wielkością efektu.

Trzy analizy zamiast pięciu:
- `tabela` (← `contTables`) — RDZEŃ: wiersze, kolumny, liczności, χ²,
  **V Craméra domyślnie ON**, procenty jako radio (brak/wierszami/kolumnami),
  α, wykres (słupkowy/mozaikowy). „Założenia": liczebności oczekiwane
  + **automatyczne ostrzeżenie, gdy E < 5 w > 20 % komórek, z sugestią Fishera**.
  „Zaawansowane": iloraz wiarygodności, poprawka ciągłości, z dla różnicy
  proporcji, miary 2×2 (OR, RR, różnica proporcji + CI, `compare`, `hypothesis`),
  miary porządkowe (gamma, tau-b, Mantel-Haenszel), reszty standaryzowane
  („które komórki decydują"), warstwy.
- `zgodnosc` (← `propTestN` + `propTest2` SCALONE) — jeden panel, metoda dobierana
  automatycznie jak przełącznik `nonpar` w jANOVIE: 2 kategorie → test dwumianowy,
  N kategorii → χ² zgodności. Dziś to dwie pozycje w menu, a dla studenta jedno
  pytanie.
- `zalezne` (← `contTablesPaired` + Q COCHRANA) — McNemar dla 2 pomiarów,
  Q Cochrana dla k pomiarów. Daje Q Cochrana naturalny dom (zadanie 10 wymienia
  go jako test „bez naturalnego miejsca", planowany do `jNiepar` — stamtąd usunąć).

Usunięte świadomie: `contCoef` (zdominowany przez V Craméra, zależy od wymiaru
tabeli), `logOdds` (szczegół techniczny, OR wystarczy), `resU` (reszty surowe,
nieporównywalne między komórkami), `resA`/`hlresA` (reszty dewiancji z Poisson GLM),
oraz w `propTest2` czynnik Bayesa z priorami i wykresami posterior (`bf`, `priorA`,
`priorB`, `ciBayes`, `ciBayesWidth`, `postPlots` — 6 z 13 opcji; ta sama decyzja
co w jTestyT: Bayes to osobny moduł w planach).

Do dodania (nie ma tego w jmv):
1. ostrzeżenie o E < 5 z sugestią Fishera — najważniejsze, dziś wybór testu
   jest niewspierany,
2. porównania wielokrotne dla tabel r×c (które pary kategorii się różnią,
   poprawka Holma) — dziś tylko reszty, które trzeba umieć czytać,
3. V Craméra z przedziałem ufności (bootstrap),
4. test trendu Cochrana-Armitage'a dla uporządkowanych kategorii
   (Mantel-Haenszel to nie to samo),
5. w Cohena jako wielkość efektu testu zgodności,
6. wykres mozaikowy wprost w analizie (dziś tylko w zakładce Wykresy jako
   `scatr::mosaic`, więc nie łączy się z tabelą).

`logLinear` ZOSTAJE jako jmv, widoczne — jedyne narzędzie do tabel 3+-wymiarowych,
poziomem poza kursem podstawowym; casus MANCOVY (nie zastępujemy, ewentualnie
`JUPWR_MENU_LAST`). CI dla pojedynczej proporcji świadomie NIE dublujemy — jest
w jCI (`ciproportion`).

Kolejność prac: `tabela` najpierw (≈80 % użycia kategorii; ostrzeżenie o E < 5
daje najwięcej wartości przy najmniejszym nakładzie), potem `zgodnosc`, `zalezne`.
Ukrywanie jmv w `JUPWR_HIDDEN_ANALYSES`: `jmv::contTables`, `jmv::contTablesPaired`,
`jmv::propTest2`, `jmv::propTestN` (UWAGA: klucze to `ns::name` z pola `name:`
w .a.yaml jmv, czyli camelCase). Grupa „Częstości" w `groupOrder`
(`client/main/ribbon/analysetab.ts`) w miejscu dzisiejszego `Frequencies: 70`.

### Zadanie 18: wykresy — tryb „szeroki" (kilka zmiennych) w scatr — ZROBIONE (etapy 1–4, ostatni 2026-11-29)
Diagnoza (2026-09-04): z 26 wykresów w `plots/` tylko trzy przyjmują kilka zmiennych
naraz (`parcoord`, `radar`, `corrgram` — pole `vars`); reszta wymaga jednej zmiennej
plus grupującej, czyli formatu DŁUGIEGO. Danych z powtórzonymi pomiarami w formacie
SZEROKIM (kolumny `przed`, `po`, `po_pol_roku` — jak w zbiorze jDane `szkolenie`)
nie da się więc niczym narysować. `mode` (ModeSelector) mają dziś tylko `jmvbar`
(Kategorialne/Ciągła/Liczebności) i `jmvline` (Punkty indywidualne/Zagregowane),
ale żaden tryb nie dotyczy formatu danych.

Mechanizm do powielenia: opcja `mode` typu List w `.a.yaml` + `type: ModeSelector`
z `Content` na tryb w `.u.yaml` (wzór: `plots/jamovi/jmvbar.u.yaml`).

Priorytet 1 (tam, gdzie brak najbardziej boli):
- `jmvbar` — tryb „Kilka zmiennych": każda kolumna to jeden pomiar, słupki
  liczności albo udziału wybranej kategorii,
- `jmvbox`, `violin`, `raincloud` — rozkłady kilku pomiarów obok siebie
  (przed-po na zmiennych ciągłych),
- `jmvline` — pomiary na osi X, profil średnich.

Priorytet 2: `stripmean`, `ridge`, `dens` — te same argumenty, rzadsze użycie.

PUŁAPKA: dla zmiennych BINARNYCH tryb szeroki wymaga dodatkowego pytania, która
kategoria jest „zdarzeniem" (inaczej wykres nie wie, czy rysować udział „tak", czy
„nie"). Dla zmiennych ciągłych problem nie występuje. W jCzest `zalezne`
ROZWIĄZANE 2026-10-18 (jCzest 0.2.4): opcja Level `event` bez `variable`,
zmienną selektora ustawia `jamovi/js/zalezne.js` na pierwszy pomiar,
domyślnie druga kategoria (`defaultLevelIndex: 1`, w R `.eventLevel`) —
wzór do powtórzenia w trybie szerokim scatr.

Bez sensu: `scat`, `hexbin`, `bubble`, `heatmap` (z natury x–y), `mosaic`,
`stackbar`, `waffle`, `treemap`, `pareto`, `wordcloud` (liczności kategorii),
`qq` (z definicji jedna zmienna). Już działają w wide i warto to tylko
udokumentować: `parcoord` (najlepszy wykres przed-po: każda linia to jednostka),
`radar`, `corrgram`.

UWAGA: `plots/` to submoduł (fork scatr) — zmiany idą osobnym commitem w submodule
i bumpem wskaźnika w superprojekcie.
STAN 2026-10-22: format szeroki obsługują nowe wykresy kategorii Profile —
`meanprofile` (średnie kilku kolumn na osi X z SE/CI; pokrywa punkt
`jmvline` — profil średnich), `dumbbell` i `slope` (dwa pomiary przed–po).
`parcoord` jest UKRYTY w menu (nieczytelny), więc jego rola „najlepszego
wykresu przed–po” przeszła na `slope`.
ETAP 1–2 ZROBIONE 2026-10-22 (scatr 2.9.9): `violin`, `jmvbox`, `raincloud`,
`stripmean` mają opcję `mode` (long = jedna zmienna, domyślnie / wide =
kilka zmiennych) i pole `vars`; `violin` i `jmvbox` także `wideGroup`
(kolor w obrębie kolumny). Wspólne `wideToLong()` i `insertWideCountsNotice()`
w `plots/R/utils.R`: braki usuwane osobno w każdej kolumnie (decyzja),
„Wyklucz przypadki” (`naOmit`) = tylko wiersze kompletne we wszystkich
kolumnach; nota z liczbą obserwacji, gdy kolumny różnią się licznością.
W `violin`/`jmvbox` `.groupVars()` podstawia kolumny pod group1, a `wideGroup`
pod group2. Składnia `jmvbox`: `tidyr::pivot_longer` w `generateDataPrepCode`.
Bez linii łączących tę samą osobę (decyzja; tę rolę pełni `slope`). PUŁAPKA:
wrappery scatr rozwiązują argumenty przez NSE — `vars = cols` szuka kolumny
„cols”; w testach podawać wektor wprost. Testy: `tests/testthat/testwide.R`.
ETAP 3 ZROBIONY 2026-11-29 (scatr 2.9.16, niewydane): `jmvbar` ma tryb
`wide` („Kilka zmiennych”, czwarty w ModeSelectorze obok ukrytego
Kategorialne) z opcjami `vars` (kolumny jakościowe), `wideEvent` (Level bez
`variable`; `jamovi/js/jmvbar.js` ustawia selektor na pierwszą kolumnę,
`defaultLevelIndex: 1`), `wideStat` (`percent` domyślnie / `count`)
i `wideGroup` (słupki obok siebie, udział w obrębie kolumny i grupy).
Decyzje: jeden słupek na kolumnę = udział albo liczność WYBRANEJ kategorii
(nie wszystkich kategorii, tę rolę pełni stackbar); braki osobno w każdej
kolumnie, „Wyklucz przypadki” = wiersze kompletne we wszystkich kolumnach
i w grupującej (jak `wideToLong()`); kategoria spoza wszystkich kolumn →
domyślna (`wideEventLevel()` w `utils.R`, wzór `.eventLevel` z jCzest); bez
słupków błędu (wykres prosty). Wspólne `wideCategoriesToLong()` w `utils.R`,
składnia w `generateDataPrepCode(..., wideEvent =)` (`pivot_longer`, potem
`100 * mean(value == …)` — ta sama arytmetyka co w `.b.R`, żeby porównanie
`layer_data` było dokładne). Testy: `testwide.R`; dane ręczne
`packaging/tests/manual/jmvbar-kilka-zmiennych.{csv,md}`.
PUŁAPKA: przy rysowaniu `self$data` jest puste, więc wybraną kategorię
(tytuł osi Y) niesie kolumna `.event` stanu wykresu; `.run` liczy ją zawsze
z danych, nie ze starego stanu.
PUŁAPKA środowiska: WSL ma R 4.6.2, a jmc zna tylko migawkę 4.6.0
(`compilerr.js` → „reading 'arch_urls'”), więc `test-statistics.sh` pada
lokalnie przed testami; obejście = kopia jmc w /tmp z fallbackiem na 4.6.0.
ETAP 4 ZROBIONY 2026-11-29 (scatr 2.9.17, niewydane): `dens` ma `mode`
(long / wide, ModeSelector jak violin) i `vars`; kolumny zastępują zmienną
grupującą (krzywa na kolumnę, `densFacet` = panel na kolumnę, pole aktywne
przez `enable: (group || mode:wide)`), legenda bez tytułu, oś X „Wartość”.
Braki osobno w każdej kolumnie (`wideToLong()`), nota z licznościami.
Świadomie bez „Wyklucz przypadki” (dens nie miał tej opcji) i bez
grupującej w trybie szerokim. `var` dostało `default: null` (inaczej wrapper R
wymaga `var` także w trybie szerokim). ZADANIE 18 ZAMKNIĘTE.

### Zadanie 19: „Opis zastosowanych metod" — dynamiczne podsumowanie per analiza (ZREALIZOWANE: jCzest 0.2.0, jTestyT 0.3.0, jANOVA 0.4.0)
Diagnoza (2026-09-04): noty pod tabelami i teksty UI w przebudowanych modułach
(jANOVA, jTestyT, jCzest) rozrosły się. Zamiast tego: na końcu wyników KAŻDEJ
analizy element `metody` (`type: Html`, `visible: (metody)`) z checkboxem
`metody` („Opis zastosowanych metod", default false — w eksploracji ogląda się
więcej analiz, niż się używa; włącza się w tych, które idą do raportu).
Treść: CO policzono, z JAKIMI parametrami, JAK przedstawiono (kierunek OR,
poziom „wystąpiło", mianownik procentów, orientacja tabeli, progi Cohena,
warunek stosowalności i czy spełniony) — NIGDY wyniki liczbowe. Sekcje w stałej
kolejności: Dane, Model, Testy, Wielkość efektu, Post-hoc, Wykres (nieznane
przed Wykres). Noty pod tabelami zostają tylko tam, gdzie bez nich tabeli nie da
się odczytać (błąd, brak wiersza, N); orientację tabel rozwiązywać strukturalnie
(title/superTitle), nie notą.
Mechanizm (decyzja 2026-09-04: w forku jmvcore, jak motywy w `themes.R`):
`jmvcore/R/metody.R` — `jmvcore::metodyNew()` (`add(sekcja, fmt, ...)` jak
sprintf z htmlEscape argumentów tekstowych, `addIf`, `render(element)`) i
`jmvcore::metodyCyt()`; eksporty dopisane ręcznie do NAMESPACE (roxygen
6.1.1 nie jest przeganiany); testy `jmvcore/tests/testthat/test-metody.R`.
Odrzucone: globalny przełącznik w kliencie (bibliografia jamovi jest JEDNYM
blokiem na końcu dokumentu — `client/main/references.ts`) i osobny pakiet
w modules/base (nowy krok w trzech pipeline'ach builda dla jednego pliku).
Wzorce z wdrożeń: wspólne fragmenty opisu per moduł w `R/utils.R`
(`metodyWspolne` w jTestyT, `metodyAnovaWspolne` w jANOVA); opcje, których
analiza nie ma, przekazywać argumentem, bo `o$brak` rzuca błąd; w .b.R
akumulator nazywać `md`, gdy `m` jest zajęte przez macierze/średnie;
UI: osobna sekcja „Opis metod" w rdzeniu panelu. Noty przycięte do jednego
zdania (zadanie 16 zrobione dla jCzest, jTestyT, jANOVA; zostaje jRol).
jANOVA testować w obrazie Dockera (`docker run --entrypoint
/opt/R/4.6.0/bin/Rscript -v $PWD/jANOVA:/mod:ro jupwr/jupwr:<ver> …`),
bo lokalnie brak afex.
Etykiet opcji z `.a.yaml` nie da się odczytać w R (kompilator wycina `title`),
więc nazwy metod trzeba pisać w `.b.R`. Kolejne moduły po akceptacji pilotażu:
jTestyT, jANOVA, jRol, jCI.

### Zadanie 20: bibliografia — cytowania pakietów R używanych przez analizy (PO 1.0.0) — ZROBIONE 2026-10-22 (pakiety bez literatury metod + zbiory danych)
Dziś bibliografia ma trzy stałe pozycje (jUPWR, jamovi, R — `client/main/
references.ts`). Dodać cytowania pakietów, na których faktycznie opierają się
analizy jUPWR: mechanizm upstreamu to `refs:` przy elemencie wyniku w `.r.yaml`
wskazujące klucz z `jamovi/00refs.yaml` modułu (wzór: `jmv/jamovi/00refs.yaml`
i `refs: car` w `jmv/jamovi/ttestis.r.yaml`); jmvcore rozwija klucze przy
serializacji (`analysis.R`), klient numeruje i deduplikuje. Kandydaci: car
(Levene, Durbin-Watson, Anova II — jTestyT, jANOVA, jRegr), emmeans i afex
(jANOVA), mvtnorm (jRol, Dunnett), boot (jCI), ggplot2 (wykresy wszędzie),
nortest jako źródło przybliżeń p (jEksplor, bez zależności), ARTool/Wobbrock
2011 i Johansen 1980 jako literatura metod (jANOVA), Newcombe 1998 i
Bonett-Wright 2000 (jCI). Cytować tylko wtedy, gdy dana tabela/wykres
naprawdę z pakietu korzysta (refs na elemencie, nie na całej analizie).
STAN 2026-10-22 (decyzje: pakiety bez literatury metod — wariant A3;
cytowanie warunkowe; polski APA; zbiory danych — wariant B2):
- Wspólne wpisy pakietów w `packaging/refs.yaml` (źródło prawdy: pakiet jako
  oprogramowanie, autorzy z rolą „aut” z DESCRIPTION, rok wydania CRAN,
  wersja z migawki CRAN 2026-05-11); każdy moduł ma KOPIĘ potrzebnych kluczy
  w `jamovi/00refs.yaml` (11 modułów + scatr) — przy bumpie pakietu zmieniać
  w obu miejscach. jmvcore pomija bez komunikatu klucz nieobecny w 00refs.
- Warunkowość: refs zbiera się tylko z WIDOCZNYCH elementów, więc statyczne
  `refs:` na elemencie, którego widoczność = użycie pakietu; `setRefs()`
  w `.b.R` tam, gdzie użycie zależy od opcji w zawsze widocznej tabeli
  (typ SS w jANOVA, metoda przedziału w jCI, metoda klasyfikacji w jSpace,
  separacja w jRegr). ggplot2 na każdym Image. Pakietów pomocniczych
  (jmvcore, R6, dplyr, rlang, scales) nie cytujemy.
- Zbiory z biblioteki: pole `documentation.citations` (format jak 00refs)
  obok tekstowego `references`; klient (`client/main/datasetdocs.ts`,
  wspólne z oknem „O zbiorze”) rozpoznaje zbiór po ścieżce
  `{{Examples}}/<moduł>/<plik>` i dopisuje pozycje po jUPWR/jamovi/R.
  Eksport/schowek (`resultspanel._hydrateAll`) bierze tę samą listę,
  duplikaty usuwa po treści, nie po kluczu.
- Zbiór zapisany jako własny .omv: zob. zadanie 44.
- Ograniczenia: pozycje jmv (angielskie) i nasze (polskie) tego
  samego pakietu pojawiają się dwa razy; literatura metod (Wobbrock,
  Johansen, Newcombe, Bonett-Wright) — nie dodana.


### Zadanie 21: nowe elementy wyników jamovi 28.4+ (Text, Svg, vector, File) — PLAN, DECYZJE OTWARTE
Stan 2026-10-12: tylko plan, nic nie wdrożone; decyzje niepodjęte (wszystkie opcje
poniżej). Dotyczy wyłącznie linii latest — gałąź `main` (jUPWR 1.1.x, baza jamovi
28.11). Moduły używające tych elementów wymagają jamovi ≥ 28.4 — `.jmo` z nimi nie
zainstaluje się w 1.0.x (odnotować w macierzy `packaging/MODULES.md`).
Rekomendacja ogólna (do decyzji): 1.1.0 wydać jako SAM merge 28.11 (eksport
.docx/.odt/LaTeX już działa), nowe elementy dopiero w 1.1.x/1.2.0 — wtedy regresja
jest jednoznacznie przypisana do merge'a albo do nowej funkcji.

Elementy (źródła: `jmvcore/R/text.R`, `svg.R`, `image.R`, `analysis.R`;
`jamovi-compiler/schemas/*.yaml`; `client/resultsview/text.ts`, `svg.ts`):
- `Text` (`.r.yaml`): markdown renderowany przez klienta, `setContent()` przyjmuje
  tekst lub dowolny obiekt (capture.output); linki otwierane zewnętrznie; dobra
  postać tekstowa w eksporcie/kopiowaniu.
- `Svg` (`.r.yaml`): znaczniki SVG + skrypty/style modułu wykonywane w panelu
  wyników; klient zapisuje narysowany SVG do .omv (path), silnik R nie umie go
  zapisać (`saveAs` odrzuca).
- `Image` z `mode: vector`: ggplot renderowany przez `grDevices::svg` (cairo)
  zamiast PNG przez ragg; bez zmian w kodzie wykresu.
- `File` (`.a.yaml`, `extensions`, `multiple`, `hidden`): plik wybrany w panelu,
  zapisywany WEWNĄTRZ .omv; w R domyślnie NULL (gałąź w `header.template`).

Skala (moduły wbudowane): 50 wykresów Image (jANOVA 7, jTestyT 6, jCI 15, jCzest 3,
jEksplor 9, jRegr 7, jperm 3) + scatr 26; `metody` (Html) w 27 analizach
wbudowanych + 4 w jPomiar.

Etap 1 — wykresy wektorowe.
1a. PUŁAPKA fontów: cairo szuka fontów przez fontconfig, a motywy jUPWR rejestrują
    fonty tylko przez `systemfonts::add_fonts()` (`jmvcore/R/themes.R`, fonty w
    `/usr/lib/jamovi/fonts/`) — widzi je ragg, nie cairo. Opcje:
    A) instalacja fontów jUPWR systemowo (fontconfig) w Dockerze, macOS, Windows —
       cairo zamienia glify na krzywe, SVG wygląda identycznie wszędzie (także
       w Wordzie bez naszych fontów); zostajemy na ścieżce kodu upstreamu; wada:
       trzy pipeline'y, niezweryfikowane jak cairo w R na Windows szuka fontów.
       (rekomendowane; najpierw kilkunastominutowy test w Dockerze)
    B) w forku jmvcore renderować SVG przez `svglite` (widzi systemfonts) — jedna
       zmiana w `analysis.R`; wady: tekst w SVG jako tekst z nazwą fontu (inna
       czcionka bez fontu u odbiorcy), nowy pakiet, rozjazd z upstreamem przy
       każdym merge'u.
    C) akceptować czcionkę zastępczą — zero pracy, wykresy różnią się od PNG
       i motywów wykładowych.
    TEST 2026-10-18 (Docker, obraz 1.1.1): bez zmian `fc-match "IBM Plex Sans"`
    → DejaVu Sans, `svg()` rysuje DejaVu. Po skopiowaniu
    `/usr/lib/jamovi/fonts/*.ttf` do `/usr/local/share/fonts/jupwr/` + `fc-cache -f`
    cairo rysuje IBM Plex Sans/Mono z polskimi znakami, glify jako krzywe
    (0 elementów `<text>` w SVG). Wariant A w Dockerze WDROŻONY
    (`docker/jamovi-Dockerfile`, RUN po `COPY … /usr/lib/jamovi/fonts/`).
    macOS (2026-10-18): w jUPWR.app `svg()` NIE DZIAŁA — „failed to load cairo
    DLL”: `grDevices/libs/cairo.so` z R CRAN linkuje `/opt/X11/lib/lib{Xrender,
    SM,ICE,X11,Xext}` (XQuartz), a `55-relocate.sh` sprawdza tylko ścieżki
    Homebrew/R.framework. Upstream jamovi.app pakuje libX11, libXrender, libSM,
    libICE, libXext, libxcb, libXau do `R.framework/.../Resources/lib`
    i przepina ścieżki. Test z tymi bibliotekami (DYLD_FALLBACK_LIBRARY_PATH)
    + `FONTCONFIG_FILE` z `<include>` configu R i `<dir>` z fontami jUPWR:
    cairo rysuje IBM Plex Sans/Mono jak w Dockerze. WDROŻONE 2026-10-18:
    (1) `00-prereqs.sh` instaluje libx11/libxrender/libxext/libsm/libice
    z Homebrew, `55-relocate.sh` wbudowuje je (z libxcb/libXau/libXdmcp) TYLKO
    dla `grDevices/libs/cairo.so` i kontroluje, że cairo.so nie wskazuje
    `/opt/X11` (R_X11.so, R_de.so, tcltk, rgl zostają z XQuartz — jamovi ich
    nie ładuje); (2) jmvcore 28.3.2 `jupwrFontconfig()` (themes.R): na macOS,
    gdy brak `FONTCONFIG_FILE`, zapisuje w tempdir config z `<include>` configu R
    i `<dir>` fontów jUPWR; wołane z `jupwrRegisterFonts()` i w gałęzi vector
    w `analysis.R` przed `svg()` (cairo czyta fontconfig leniwie, przy pierwszym
    tekście). Sprawdzone w zbudowanej jUPWR.app bez XQuartz: `svg()` + motyw
    jUPWR = IBM Plex. Nie sprawdzone: Image mode: vector w silniku (brak
    jeszcze takiego wykresu — pilot jEksplor) i Windows (do testu natywnie).
1b. Pilot na jEksplor (9 wykresów): wygląd w aplikacji, eksport .docx/.odt,
    rozmiar .omv, wydajność przy N ~ 10 000 (ECDF, punkty na boxplocie).
    STAN 2026-11-05 (jEksplor 0.1.8): 7 wykresów `mode: vector`, pudełkowy
    i Q-Q jawnie `mode: raster` (decyzja: wariant A). Pomiar lokalny (WSL,
    ścieżka `.createImage`): czas jak PNG; SVG 35–190 KB, ECDF ~420 KB przy
    N = 10 000, ale pudełkowy z punktami i Q-Q ~4,2 MB na wykres (węzeł SVG
    na obserwację; PNG ~25–57 KB). Odrzucone: przełączanie trybu wg N
    w `.b.R` (`image$setMode`) i wszystko wektorowe. Do sprawdzenia
    w Dockerze: wygląd z IBM Plex, eksport .docx/.odt, rozmiar .omv.
    REGUŁA dla kolejnych modułów: wykres z punktem na obserwację
    (rozrzut, Q-Q, punkty na pudełkach) zostaje rastrowy.
1c. Zakres:
    A) wszystkie 50 + scatr z wyjątkami (hexbin, scat, bubble przy dużym N
       rastrowe) — spójność, ryzyko ciężkich SVG.
    B) tylko wykresy z małą liczbą elementów (średnie z CI, słupki, krzywe,
       diagnostyczne) — bezpieczne, ocena per wykres. (rekomendowane na start,
       potem rozszerzenie do A po pilocie)
    C) globalny przełącznik „Wykresy wektorowe" w ustawieniach — wybór
       użytkownika; upstream ma `mode` statycznie w `.r.yaml`, więc zmiany
       w kliencie, serwerze i jmvcore. (nierekomendowane)

Etap 2 — „Opis zastosowanych metod" jako Text:
    A) zostawić Html — eksport .docx wygląda dobrze (sprawdzone 2026-10-12),
       zero ryzyka dla zapisanych .omv. (rekomendowane)
    B) `metodyNew()` generuje markdown, typ `Text` w 31 `.r.yaml` — prostszy kod
       (bez ręcznego HTML/escapowania), kopiowanie jako markdown; wady: bump
       wszystkich modułów, sprawdzić otwieranie starych .omv z elementem Html;
       pilot na jednej analizie (np. jTestyT `ttestone`) + test starego .omv.

Etap 3 — opcja File:
    A) nie teraz, czekać na potrzebę z zajęć. (rekomendowane)
    B) pilot jSpace: własny plik TLE / GeoJSON granic / raster.
    C) pilot jPomiar: plik z danymi wzorcowania.
    Przy pilocie sprawdzić: limit rozmiaru (upstream ma limit wielkości żądania),
    zapis .omv z dużym plikiem, jak R dostaje ścieżkę.

Etap 4 — interaktywne Svg:
    A) odłożyć po 1.1.0, najwyżej jeden pilot. (rekomendowane)
    B) pilot `jCI::cibootstrap` (animacja kolejnych prób bootstrapowych).
    C) pilot jdistrACTION (zaznaczanie obszaru pod gęstością).
    D) zrezygnować.
    Koszt: stały kod JavaScript w module, tłumaczenia, testy w przeglądarce,
    zapis/odtworzenie z .omv, eksport .docx.

Kolejność (proponowana): 1.1.0 = sam merge → test fontów w Dockerze → pilot
vector na jEksplor → rozszerzenie → ewentualnie File i Svg. Każdy etap osobnym
commitem z bumpem zmienionych modułów. Testy per etap: analizy w obrazie Dockera
porównane z poprzednią wersją (klasy `*Options`/`*Class`, w obrazie brak
wrapperów; urządzenie `png(type = "cairo")`, bo domyślny pdf daje „invalid font
type"), eksport .docx/.odt ręcznie, otwarcie starego .omv, `release-check.sh`.

### Zadanie 22: audyt 2026-10-14 (Codex) — pozostałe punkty i zgłoszenia do upstreamu — ZROBIONE 2026-12-10 (zgłoszenia czekają na wysłanie)
Naprawione w ramach 1.1.1 i 1.0.8 (bez bumpu — nieopublikowane; na
`release/1.0` cherry-pick bez importu .omv, który dotyczy tylko 28.11):
import z .omv/.omt (`formatio/__init__.py` `read_dataset`,
`omv.read(..., dataset=)`), cudzysłowy w builderze reguł (`displayValue`
z nazwami kolumn), krotki kategorii w `_rule_levels`, ostrzeżenie dla starych
przekształceń (`setUnrepresentable`, `lastRepresentable`). Testy:
`server/jamovi/tests/test_jupwr_fixes.py`, `client/main/vareditor/tests/
conditionsbuilder.test.ts`.
Pozostaje:
- ~~(P2) `recodedvarwidget._applyFormula` i zmiana poziomu pomiaru nadpisują
  przekształcenie współdzielone przez inne kolumny~~ — ZROBIONE 2026-10-18
  (`isTransformShared`, kopia jako własne przekształcenie zmiennej; tylko latest).
- ~~(P2) builder zapisuje wyrażenie (`2 + 3`) w „użyj” i w wartości warunku
  jako tekst~~ — ZROBIONE 2026-10-18 (`roundTrips` w `formulaToChain`; tylko latest).
- ~~(marginalne) `transform.is_rules` szuka `$source` także w tekstach
  w cudzysłowie~~ — ZROBIONE 2026-10-18 (`_QUOTED` w `transform.py`).
- ~~IF z kategorią kolumny nominalnej z kodami i liczbą całkowitą daje typ
  całkowity i kody zamiast etykiet~~ — ZROBIONE 2026-12-10, BEZ zmiany
  wnioskowania typu: typ i kody w komórkach zostają, zmieniają się tylko
  poziomy. `Call._labelled_integer_levels` (`compute/nodes.py`) dla wyniku
  całkowitego nominalnego/porządkowego funkcji z `@levels` (IF, RECODE,
  HLOOKUP, transformacje `_RECODE_*`) bierze etykiety z poziomów argumentów
  (kolumn i zagnieżdżonych wywołań). Decyzje: liczba to kod kategorii
  (`IF(x > 3, plec, 1)` → 1 = „K”, jak w `plec == 1`); kod z różnymi
  etykietami w dwóch kolumnach → etykietą jest kod (obie zasady zatwierdził Maciek 2026-12-10); poziomy rosnąco wg kodu
  (wcześniej w kolejności pojawienia się); bez żadnej etykiety innej niż kod
  zwraca `[ ]` jak dawniej. Świadomie bez zmian: IFMISS (bez `@levels`),
  wynik tekstowy (już dawał etykiety), `_RULES*` (osobne
  `_rule_integer_levels`, etykieta z pierwszej wartości). Testy:
  `tests/test_jupwr_if_labels.py` i migawka 100 formuł
  `tests/test_jupwr_formula_regression.py` (+ `tests/data/
  jupwr_formula_snapshot.json`, wygenerowana STARYM kodem; lista `CHANGED`
  = 13 formuł, w których zmieniły się wyłącznie poziomy). Migawkę
  przepisywać tylko świadomie: `JUPWR_WRITE_SNAPSHOT=1`.
- Zgłoszenia do jamovi: szkice 3 zgłoszeń (read_dataset bez .omv/.omt,
  import zerujący dane przed odczytem źródeł, jsonlines) w
  `docs/audits/2026-12-10-zgloszenia-upstream.md`, sprawdzone na upstream
  28.21 — Maciek przegląda i wysyła je sam (decyzja 2026-12-10; agenci
  ich NIE wysyłają). `set_svg` i trzy
  padające testy klienta są już naprawione w upstreamie / przechodzą
  (sprawdzone 2026-12-10), więc bez zgłoszeń. Opis pierwotny:
  Zgłosić do jamovi (upstream, PÓŹNIEJ): `read_dataset` bez .omv/.omt
  i `import_from` zerujący wiersze przed odczytem źródła (błąd czytania
  dowolnego pliku nadal czyści dane — NAPRAWIONE lokalnie 2026-11-01:
  wszystkie źródła wczytywane przed podmianą, testy `test_safe_import.py`);
  `Analysis.set_svg` używa
  `self.dataset.instance_path` (jest w `Project`; padają upstreamowe testy
  SVG w `test_analyses.py`); `client/main/utils/jsonlines.ts` nie buforuje
  niedokończonej linii między fragmentami i dekoduje UTF-8 bez `stream: true`
  — NAPRAWIONE lokalnie 2026-11-01 (bufor linii, strumieniowy UTF-8, błąd
  dla uciętej odpowiedzi, `client/main/utils/tests/jsonlines.test.ts`).
  Padające testy klienta upstreamu (28.13, także u nich; nie poprawiamy
  lokalnie): `resultsview/test/svg.test.ts` — cykl importów `element.ts` →
  `create.ts` (`AnalysisStatus` używany w runtime) → `table.ts` → `element.ts`;
  `common/tests/formatio.test.ts` (eksport HTML z SVG dubluje `<rect>`);
  `common/tests/htmlelementcreator.test.ts` (marked 18 sam dekoduje encje
  liczbowe `&#8212;` przed ponownym kodowaniem w `richMarkdown`).
- ~~Testy składni scatr (`expect_plot_equivalent`, 14 testów) padają na
  rozjeździe kolorów (`colour`)~~ — ZROBIONE 2026-12-10 (scatr 2.9.18).
  Przyczyna: `getSyntaxThemeColors` (`plots/R/syntax.R`) kopiował
  `jmvcore::getTheme()` sprzed motywów jUPWR, które mają własny kolor
  obrysu (`ink_soft`) i panelu. Teraz bierze kolory z `jmvcore:::getTheme`
  (z dawną kopią jako zapasem dla jmvcore z CRAN). Świadomie NIE zmieniono
  funkcji motywu w kodzie (`jmvcore::theme_default`): `theme_jupwr_*` nie ma
  w jmvcore z CRAN, więc kod wyeksportowany do R by nie działał. Nowy test
  `test-syntax-themes.R` (5 motywów × słupkowy i pudełkowy). Testy w obrazie:
  `packaging/scripts/test-docker.sh` (pytest serwera + testthat scatr).


### Zadanie 23: jCzest — wykresy bez motywu i palety aplikacji — ZROBIONE 2026-10-18 (jCzest 0.2.4)
Zgłoszone 2026-10-18 (test 28.13): wykresy w analizach jCzest (tabela kontyngencji,
także zgodność i zależne) mają domyślne kolory ggplot zamiast palety ustawionej
w aplikacji. Przyczyna: `.plot = function(image, ...)` w `jCzest/R/tabela.b.R`,
`zgodnosc.b.R`, `zalezne.b.R` ignoruje przekazywane `ggtheme` i `theme`, kończy
na `ggplot2::theme_minimal()` i nie dodaje skali palety (`zalezne` ma na sztywno
`fill = "grey60"`). Naprawa wg wzoru jEksplor (`R/utils.R`, `jakosciowe.b.R`):
sygnatura `function(image, ggtheme, theme, ...)`, `+ ggtheme` zamiast
`theme_minimal()`, kolory z `theme$fill`/`theme$color`, a dla zmiennej grupującej
`fill` skala z palety aplikacji (jak w pozostałych modułach: `theme$palette` /
`jmvcore::colorPalette`). Bump jCzest (patch), sprawdzić motyw jasny/ciemny
i palety UPWr/CVD.
Przegląd wszystkich modułów (2026-10-18) przy okazji: jperm 0.2.5 (obszar
odrzucenia w drugim kolorze palety), jCI 0.3.5 (kafelki: `scale_fill_manual`
stało PRZED `ggtheme` i było nadpisywane). jWody ma ten sam błąd (gradient przed
`ggtheme` → „Continuous value supplied to a discrete scale”, mapy się nie rysują),
ale jest modułem wewnętrznym — świadomie NIE naprawiany. PUŁAPKA: `ggtheme` niesie dyskretne skale `fill`/`colour` palety —
każdą własną skalę kolorów (manual, gradient) dodawać PO `+ ggtheme`.
Celowo bez zmian: szare linie odniesienia, `theme_void()` w diagramach jRISK;
kolory na sztywno w jPomiar i jWody (moduły wewnętrzne).

### Zadanie 24: audyt zmiennej przekształconej (2026-10-18) — ZROBIONE (1.1.2 i 1.6.0)
Trzy przeglądy (builder `conditionsbuilder.ts`, widget `recodedvarwidget.ts`,
serwer `transform.py`/`compute/nodes.py`/`.omv`), kluczowe potwierdzone skryptami
w obrazie Dockera. Ciche błędne wyniki / utrata reguł:
1. ~~przecinek dziesiętny („125,5" zapisywane jako tekst)~~ — ZROBIONE 2026-10-18:
   ŚCIŚLE wg `decSymbol` z ustawień (decyzja dydaktyczna: zapis wynika
   z ustawień — inaczej niż arkusz, który przyjmuje oba): `formatValue`
   zamienia przecinek tylko przy ustawionym przecinku, `wrongDecimal`
   wykrywa ułamek z drugim symbolem → pole `.invalid` i komunikat słowny
   w `$errorMessage` widgetu (`validationMessage`, `onValidity`),
   `_commit` nic nie zapisuje (nie cichy tekst). `VariableModel.settings`
   ustawiane w `VariableEditor.init`, cache `setFormula` z symbolem.
   Spójność w całej aplikacji (arkusz, schowek) świadomie NIE — kod upstreamu.
~~2. `== NA`~~, ~~3. `"M" or "K"`~~, ~~5. kilka zmiennych~~, ~~6. filtry~~,
~~8. poziomy porządkowe~~, ~~9. cudzysłów/ukośnik~~ — ZROBIONE 2026-10-18:
2 — `parseClause` pokazuje „NA”; 3 — ścisły `isQuoted` (bez cudzysłowu
w środku) + `badQuotes` → „Nieprawidłowy cudzysłów” (jak symbol dziesiętny:
`chainProblem`/`valueProblem`, `_commit` nic nie zapisuje), a `M or K` bez
cudzysłowów (słowo or/and w wartości) → „Użyj osobnego warunku z or / and”; 5 — `_isMixed`
w widgecie (kilka id, `transform` null): builder zablokowany z komunikatem;
6 — `_rule_levels(row_count, filt, …)` z tym samym filtrem co komórki;
8 — `_rule_constants` zbiera wartości łańcucha IF w kolejności reguł, także
liczby; 9 — `Parser.escape` (compute/parser.py) bierze tekst w cudzysłowie
DOSŁOWNIE (escapuje `\` i `"` przed `ast.parse`; wcześniej `\b` = escape
Pythona, a `'a"b'` łamało składnię), klient cytuje tekst z `"` apostrofami,
`_QUOTED` w transform.py bez escape'ów. Pozostają (świadomie po 1.1.2):
4. tekst równy nazwie kolumny zapisuje się jako odwołanie do kolumny; model
   `Clause` nie pamięta, czy wartość jest tekstem czy kolumną (średnie).
7. zmiana nazwy kolumny użytej w regule → „kolumna nie istnieje" (stare
   przekształcenie z `$source` to przeżywało; nic nie przepisuje nazw w formułach).
Widoczne na co dzień: 10. automatyczne nazwy „wiek - T1"/„? - T1"
(`datasetcontroller._calc_column_name` + `_ensureParent`); 11. wartość „else"
z nawiasem albo samo „else" bez reguł → nie otwiera się jako reguły
(ZROBIONE 2026-10-18: bez testu nawiasów, `roundTrips` wystarcza);
12. kody z zerem na początku („01") i `1e5` → błąd składni (ZROBIONE
2026-10-18: `isNumeric` = to, co serwer czyta jako liczbę; „01”, „1e5”,
„1.” → tekst); 13. wydajność (20 reguł × 10 tys. wierszy) — ZROBIONE
2026-10-22: pomiar w Dockerze pokazał koszt LINIOWY, nie kwadratowy
(0,89 s na przeliczenie kolumny; 3,3 s z audytu to pełna ścieżka z klientem,
niezmierzona). Przyczyny: IF liczył obie gałęzie (cały łańcuch reguł na
każdy wiersz) i `Column.recalc` przechodził wiersze dwa razy (poziomy +
komórki). Poprawki: leniwe IF w `Call.fvalue` (`compute/nodes.py`, jak
specjalny przypadek OFFSET) i jedno przejście (`column.py`: wartości raz,
poziomy z nich przez `Node._precomputed`) → 0,29 s (~3×). Wyniki 20 formuł
× (bez filtra / z filtrem / po edycji) identyczne bajt w bajt. JEDYNA zmiana
zachowania: błąd w niewybranej gałęzi IF (np. `IF(x > 0, LN(x), 0)` przy
x ≤ 0) nie robi już z wiersza braku. Testy: `tests/test_jupwr_recalc.py`.
PUŁAPKA testów: `DataSetModel` w testach ma `NullLog` bez `exception()` —
wiersz z błędem formuły wywraca test; podstawić `logging.getLogger`.
Drobniejsze: podwójne tworzenie przekształcenia przy szybkiej edycji
i podwójne przerysowanie buildera; osierocone przekształcenia w pliku;
Ctrl+Z pomija edycje reguł (semantyka upstreamu); stary plik bez kolumny
źródłowej po zmianie typu liczy się z przypadkowej kolumny (`_ensureParent`
tylko dla reguł); kolumny `NA`/`and`/`or`; możliwa pętla parentów;
`_updateChannelList`/`_updateTransformColour` bez osłon; `_QUOTED` a backtick
z apostrofem; `lastFormula` przenosi niedokończone wiersze między zmiennymi.
Sprawdzone i poprawne: zapis/odczyt .omv, odwołania cykliczne, zależności,
kolejność poziomów tekstowych, nawiasy i pierwszeństwo and/or, nazwy ze
spacjami/polskimi literami.
DOMKNIĘTE 2026-12-26 (1.6.0):
- 4: bez zmian, decyzja z zadania 30.
- 7: zmiana nazwy kolumny przepisuje nazwę w formułach przekształceń
  (`Transform.rename_column`, `Parser.rename_column`; reguły i stare przekształcenia,
  także przy cofaniu). Świadomie NIE w zmiennych obliczanych i filtrach: tam zostaje
  zachowanie upstreamu. Etykiety poziomów dalej bez przepisywania (zadanie 30).
- 10: kolumna z regułami zachowuje nazwę; przyrostek źródła dostają tylko
  przekształcenia ze starego edytora (`_calc_column_name`).
- Znalezione przy okazji: reguły wysłane razem z nowym przekształceniem nie były
  parsowane, więc kolumna miała same braki do następnej edycji.
- Drobniejsze: zapis reguł idzie kolejką (`_save` w `recodedvarwidget.ts`: jedno
  utworzenie, potem ostatni stan, dla kolumny, w której edycję zaczęto);
  nieużywane przekształcenia z regułami nie trafiają do `.omv`; `chooseSource`
  nigdy nie bierze innej zmiennej przekształconej, a `is_parent_of` nie zapętla się;
  zmiana samego typu w starym przekształceniu nie dobiera źródła; osłony w widgecie;
  `Parser.QUOTED` obejmuje grawisy, a białe znaki w cudzysłowach zostają;
  `setOwner` w kreatorze nie przenosi niedokończonych wierszy; kolumny `and`/`or`/`not`
  i nazwy liczbowe działają w grawisach.
- Świadomie bez zmian: Ctrl+Z pomija edycje reguł (semantyka upstreamu); kolumna
  o nazwie `NA` jest czytana jako brak.
- Testy: `server/jamovi/tests/test_jupwr_rule_names.py`,
  `client/main/vareditor/tests/recodedvarwidget.test.ts`.


### Zadanie 25: jRISK — częstości naturalne w „Zdarzenia i warunkowanie" — ZROBIONE 2026-10-22 (jRISK 0.4.4)
Zgłoszone 2026-10-21 (lista 2, zad. 2 z analizy ryzyka): tabela „Częstości
naturalne (na 1000 przypadków)" pokazuje 16 incydentów, a P(B) = 0,0165 daje 16,5.
Przyczyna (`jRISK/R/eventtables.b.R`, blok `showNaturalFreq`): każda komórka
i każda suma osobno przez `round()`. R zaokrągla połówki do parzystej
(4,5 → 4, 16,5 → 16, ale 895,5 → 896), a kolumny `type: number` dostają cyfry
znaczące („12.00", „88.0"), więc liczby zaokrąglone wyglądają na dokładne.
Sumy brzegowe zaokrąglane niezależnie od komórek mogą się rozjechać (12 + 4 ≠ 17).
Praktyka dziedzinowa (komunikowanie ryzyka, Gigerenzer): częstości naturalne
są liczbami CAŁKOWITYMI; podstawę (100/1000/10 000/…) dobiera się tak, by
wyszły dokładnie, a zaokrągla się tylko w ostateczności.
Naprawa (do decyzji szczegółów):
- automatyczny dobór najmniejszej podstawy 10^k (≥ 1000?), przy której
  wszystkie komórki są całkowite (w zadaniu N = 20 000 → na 10 000: 120, 45,
  165, 880, 8955, 9835), ewentualnie opcja wyboru podstawy; tytuł tabeli
  ustawiany z kodu,
- gdy całkowite się nie da (limit podstawy): zaokrąglać tylko komórki łączne
  (połówki w górę, nie `round()`), sumy jako sumy zaokrąglonych komórek,
  nota „wartości zaokrąglone"; wartości < 1 jako „< 1",
- kolumny `type: integer` (bez „12.00"),
- spójnie z drzewem częstości (`treePlot`), jeśli pokazuje skalę na 1000.
Bump jRISK 0.4.2 → 0.4.3, przebudowa `.jmo` (moduł opcjonalny), MODULES.md.
Cytowanie (PÓŹNIEJ, zweryfikować w bazie literatury przed wpisaniem): Gigerenzer
i Hoffrage (1995, Psychological Review — częstości naturalne), Hoffrage i in.
(2000, Science — komunikowanie informacji statystycznej), fact boxes Harding
Center — do opisu metod / `00refs.yaml` jRISK (por. zadanie 20).
STAN 2026-10-22: `riskNaturalFreq` (`R/utils.R`): najmniejsza podstawa 10^k
od 1000 do 100 000 z całkowitymi komórkami, inaczej 1000 z zaokrągleniem
połówek w górę i sumami z zaokrąglonych komórek (nota); tytuł z kodu
(„na 1000”, „na 10 000”), kolumny `integer`. Bez „< 1” (kolumny liczbowe).
Drzewo częstości bez zmian (pokazuje liczności surowe). Cytowania — dalej
PÓŹNIEJ. PUŁAPKA: jmvcore przesłania `format()` (bez `big.mark`) — w .b.R
używać `formatC` albo `base::format`.

### Zadanie 26: jRISK — RD i RR w „Zdarzenia i warunkowanie" — ZROBIONE 2026-10-22 (jRISK 0.4.4)
Zgłoszone 2026-10-21 (lista 2, zad. 7c: buty antypoślizgowe a poślizgnięcia,
RD i RR „w butach względem bez butów"). `eventtables` liczy P(B | A), ale nie
P(B | Aᶜ), RD ani RR — student liczy je ręcznie albo w jCzest. W jCzest
(`twoByTwo`, `tabela.b.R`) kierunek zależy od KOLEJNOŚCI poziomów (zdarzenie =
pierwsza kolumna, po imporcie alfabetycznie „nie" przed „tak"): domyślnie
wychodzi RR = 0,80 dla BRAKU poślizgnięcia zamiast 0,31; RD = −0,19 zgadza się
tylko przypadkiem (RD zdarzenia przeciwnego przy zamienionych grupach). Wynik
wzorcowy dopiero po przestawieniu „tak" na pierwsze miejsce w obu zmiennych.
W jRISK kierunek jest jednoznaczny, bo A (`levelA`, ekspozycja) i B (`levelB`,
zdarzenie) to wybrane poziomy — przy tej opcji trzeba to wprost wykorzystać.
Do zrobienia (`jRISK/jamovi/eventtables.{a,u,r}.yaml`, `R/eventtables.b.R`):
- nowa opcja (np. `showRiskMeasures`, default false) i tabela „Porównanie
  ryzyk": P(B | A), P(B | Aᶜ), RD = P(B | A) − P(B | Aᶜ), RR = P(B | A) / P(B | Aᶜ)
  z kolumnami Wzór/Wartość jak w `probTable` (konwencja modułu); ewentualnie
  OR i NNT/NNH = 1/|RD| (do decyzji — zad. 7d pyta o „zapobiegnięte
  poślizgnięcia na osobę", czyli wprost RD);
- przypadki brzegowe: P(B | Aᶜ) = 0 → RR nieokreślone (nota), puste A lub Aᶜ;
- przedziały ufności raczej NIE (estymacja jest w jCzest/jCI; jRISK to
  rachunek prawdopodobieństwa) — do potwierdzenia;
- „Opis zastosowanych metod" jeśli jRISK go dostanie; w nocie/tytule
  jednoznacznie „A względem Aᶜ, zdarzenie B";
- nazwy w panelu (zgłoszone 2026-10-21): „Zdarzenie A"/„Zdarzenie B" →
  „Ekspozycja"/„Zdarzenie" (`eventtables.a.yaml` `title` varA/levelA/varB/levelB,
  `.u.yaml` `label` 12 i 19). PUŁAPKA: ta sama analiza służy metrykom detektora
  (A = stan rzeczywisty, B = alarm, nota w `detectorTable`) i rachunkowi zdarzeń
  (P(A ∩ B), P(A ∪ B)), gdzie „ekspozycja" nie pasuje — rozważyć etykiety
  z symbolem, np. „A — ekspozycja / warunek" i „B — zdarzenie", a symbole A, B
  zostawić we wzorach i nagłówkach tabel (`labA`, kolumna „B: …"); nota
  detektora do uzgodnienia z nowymi nazwami;
- warstwy („Podziel według", zad. 7b — rozbicie na miejsca pracy) poza
  zakresem, dalej filtr.
Bump jRISK patch (razem z zadaniem 25 → 0.4.3), `.jmo`, MODULES.md; na liście
zadań (`analiza-ryzyka/listy`, zad. 2.7 i `jrisk-pokrycie-zadan.md`) zmienić
wskazanie z jCzest na `eventtables`.
STAN 2026-10-22: opcja `showRisk` („Porównanie ryzyk (RD, RR)”), tabela
`riskTable` (P(B | A), P(B | Aᶜ), RD, RR ze wzorami; `riskCompare` w utils),
bez OR, NNT i CI; noty dla pustej grupy i P(B | Aᶜ) = 0. Etykiety panelu:
„A — ekspozycja / warunek”, „B — zdarzenie”; symbole A/B we wzorach bez
zmian. Testy: `tests/testthat/test-utils-03.R`, `test-analyses-03.R`
(Bananpol: RR 0,31, RD −0,19). Do zrobienia poza repo: lista 2.7
i `jrisk-pokrycie-zadan.md` (wskazanie na `eventtables`), klucz zad. 2.2
(częstości na 10 000).

### Zadanie 27: audyt kodu 2026-11-05 — pozostałe punkty — ZROBIONE (1.4.1 i 1.6.0)
Audyt 10 agentami (moduły kursu, klient/serwer, scatr, opcjonalne). Grupy 1–3
(błędne wyniki, awarie, wydajność) ZROBIONE 2026-11-05 i wypchnięte; poprawki
błędnych wyników przeniesione na `release/1.0` (wersje `x.y.z.1`, GVIF
`jRegr 0.1.4.2`). Dane i listy testów ręcznych:
`packaging/tests/manual/audyt-2026-11-05/` (LISTA-KONTROLNA.md, LISTA-GRUPA3.md).
Świadomie bez zmian: wykres interakcji jANOVA przy wyłączonych interakcjach
(równoległe linie = wartość dydaktyczna); kopia odzyskiwania NIE jest usuwana
przy zamknięciu (close() woła się też po zerwaniu połączenia).
Naprawione w 1.4.1 (zadanie 29): percentyle i ich symbol dziesiętny;
clearWith jCI/jTestyT/jperm; niecałkowite liczności i granice OR/RR w jCzest;
heatmapa z samymi brakami; q Nemenyiego; F przy p = 1 i df1 < 2, zakres F
z niecentralnością i liczba etykiet osi; bardzo mały kształt Weibulla;
awaryjny PNG dla niedostępnego urządzenia SVG/cairo.
Naprawione po 1.4.1 (2026-11-10, niewydane): notacja naukowa dużych liczb
(`base::format(..., scientific = FALSE)` w jperm, jCzest, jCI, jRISK — przyczyną
był sam `format()`, nie przesłanianie przez jmvcore); Anderson-Darling w ogonie
(logarytmy ogonów przez `pnorm(log.p = TRUE)`); Wilson przy 0 i n (dokładnie
0 i 1); Q Cochrana z pomiarem o jednej kategorii (`measurementLevels`, suma
poziomów; różne etykiety pomiarów dają notę jak w McNemarze); Dunnett w jANOVA
(decyzja: stałe ziarno 1 przez `withFixedSeed`, stan generatora przywracany,
dokładność mvtnorm bez zmian). Wersje: jANOVA 0.5.8, jCzest 0.2.9, jCI 0.3.10,
jEksplor 0.1.12, jperm 0.2.10, jRISK 0.4.6. Na `release/1.0` przeniesione ręcznie
cztery poprawki błędnych wyników (bez notacji naukowej, która jest tylko
wyświetlaniem): jANOVA 0.5.1.2, jCzest 0.2.3.2, jCI 0.3.4.2, jEksplor 0.1.4.2.
Druga tura (2026-11-10, niewydane; moduły kursu, scatr, distrACTION, jmvcore):
jEksplor — zmienna bez obserwacji nie przerywa analizy (stan wykresu tylko przy
N > 0; PUŁAPKA: `factor(v)` nie da się przypisać do zera wierszy), skośność od
n = 3, nota o kilku dominantach (`modeCount`), `fmtNum` zamiast `format(signif())`
w szeregu; jCI — `fallback = NA` w `bootCI` = wszystkie replikacje równe (osobna
nota), komunikaty dla stałych danych w `citwomeans` i `cicorrelation`; jTestyT
i jperm — `.validPairs` (para zmiennej z nią samą pomijana, duplikaty raz);
jCzest — zdanie o OR/RR w opisie metod; scatr 2.9.15 — stackbar/pareto/
meanprofile z komunikatem przy braku danych, dumbbell bez sklejania etykiet,
domyślny podpis słupków błędu w stripmean; distrACTION 1.5.2 — zakres i etykiety
osi χ² przy λ > 0, literówki `QuantAlpha*` (dwumianowy) i `LoweSegment` (χ²);
jmvcore 28.3.5 — `metody$add()` łączy wektor. Te punkty na liście niżej są
nieaktualne. DECYZJE 2026-11-10: jCzest — miary 2×2 w warstwach tylko, gdy
tabela łączna jest 2×2 (`ref` w `.fillMeasures`); jRegr 0.1.10 — przedział
korelacji zostaje dwustronny przy hipotezie jednostronnej (zdanie w opisie
metod), panele macierzy rozrzutów z par kompletnych; jANOVA — w powtórzonych
pomiarach jednostki bez pomiaru w każdej komórce są pomijane i liczone w nocie
(wcześniej błąd „Dane niekompletne”). Poza zakresem tej tury: jSpace, klient/serwer.
Trzecia tura (2026-12-26, 1.6.0) domyka listę:
- jSpace 0.3.7 — `clearWith` ze wszystkimi opcjami w tabelach z `addRow`; raster
  z kolumn dostaje EPSG:4326 tylko przy x w ±180 i y w ±90 (siatka lokalna o małych
  liczbach nadal wygląda jak stopnie); nota o k ograniczonym do zbioru treningowego;
  komunikat kartogramu przy samych brakach. SGP4 na każdy krok ZMIERZONE i zostaje:
  4321 punktów to 0,19 s (ISS) i 1,15 s (GOES-16).
- Serwer — `Project.revision`: kopia odzyskiwania pomijana, gdy nic się nie
  zmieniło i plik istnieje (wszystko, co zmienia dokument poza danymi, musi wołać
  `touch()`); `websocketqueue.py` przepuszcza pojedynczą wiadomość ponad limit,
  jedną naraz.
- Klient — `datasetFinder` odrzuca spóźnione odpowiedzi, nieudane pobranie modułu
  nie jest pamiętane; „Ustaw rozmiar” tylko przy `getResizeTarget() !== null`;
  blokada przewijania tylko po zmianie rozmiaru.
- Stable — 3 błędy testów jEksplor 0.1.4.2 potwierdzone na źródłach `release/1.0`:
  test zakłada domyślnie włączone `missing` i `v`, a od 0.1.3 są wyłączone. Wyniki
  modułu są poprawne; wystarczy dopisać `missing = TRUE, v = TRUE` w teście, jak na
  latest. Na `release/1.0` nic nie zmieniono.
Lista sprzed napraw (wszystkie punkty zamknięte, zachowana dla historii):
- Wspólne: `format(x, big.mark = " ")` trafia w `jmvcore::format` i ignoruje
  separator („N = 1e+05”) — jperm `utils.R:195`, jCzest (tabela/zgodnosc/
  zalezne), jRISK (eventtables, relsystem, utils, fta); zamienić na `formatC`.
- jCzest: Q Cochrana odrzuca pomiar z jedną kategorią
  (wziąć sumę poziomów jak `pairedTable`); opis metod „odwrotna kolejność
  odwraca OR i RR” — dla zamiany kolumn RR liczy się dla drugiej kategorii;
  miary 2×2 w warstwie, która stała się 2×2 po usunięciu pustych kolumn.
- jEksplor: Anderson-Darling traci ogon dla z > 8 (`pnorm(..., log.p = TRUE)`); wykresy
  Lorenza/słupkowy/mozaikowy wysypują się na pustej zmiennej; brak informacji
  o kilku dominantach; skośność nieliczona dla n = 3.
- jCI: Wilson daje 2,8e-17 zamiast 0 (i 1 − 1e-16);
  nota „fallback” przy zdegenerowanym bootstrapie (stałe replikacje) myląca;
  stałe dane → NaN bez wyjaśnienia (citwomeans, cicorrelation).
- jRegr: test jednostronny korelacji z przedziałem dwustronnym; panele
  macierzy rozrzutów na wierszach kompletnych we wszystkich zmiennych, a tytuły
  z korelacji parami.
- jTestyT/jperm: ta sama zmienna dwa razy w parze → błąd wykresu i zdublowane klucze.
- jANOVA: Dunnett (mvtnorm) daje nieznacznie różne p między uruchomieniami
  (ziarno lub `GenzBretz`); brak jednego
  pomiaru blokuje całą ANOVA powtórzonych pomiarów (może świadome — do decyzji).
- scatr: dumbbell bez kontroli duplikatów po `wrapLabels`; stackbar i pareto wysypują się na
  pustej zmiennej; stripmean nie podpisuje rodzaju słupków błędu; meanprofile
  bez komunikatu, gdy brak wierszy kompletnych.
- distrACTION: zakres χ² ignoruje duże λ i przy małych df daje setki etykiet;
  literówki `LoweSegment`, `QuantAlpha*` w pozostałych rozkładach.
- jmvcore: `metody$add()` z wektorem (np. pusta zmienna opcjonalna) wysypuje się
  dopiero przy renderowaniu.
- jSpace: luki w `clearWith` (geomap, tleorbit, satgroups, satclassify);
  `rasterstats` w trybie kolumn zawsze EPSG:4326 (metry jako stopnie);
  k w k-NN po cichu obcinane do wielkości zbioru uczącego; kartogram przy samych
  brakach; `tleorbit` inicjuje SGP4 na każdy krok (zmierzyć w Dockerze).
- Klient/serwer: kopia odzyskiwania zapisywana co 5 min także bez zmian
  (licznik modyfikacji); pojedyncza wiadomość > 64 MiB zamyka WebSocket (1013);
  `findDataset()` bez ochrony przed kolejnością odpowiedzi, `loadModule`
  zapamiętuje nieudane pobranie; „Ustaw rozmiar” w menu elementów Svg nic nie
  robi (`getResizeTarget` tylko w image.ts); blokada auto-przewijania włącza
  się przy zwykłym kliknięciu w wykres (`manualImageResize`).
- Stable: 3 testy `test-analyses.R` jEksplor 0.1.4.x padają także na kodzie
  sprzed poprawek (oczekują nowszego układu tabeli) — sprawdzić.

### Zadanie 28: distrACTION — dane empiryczne obok rozkładu — ZROBIONE (distrACTION 1.5.0, 2026-11-07; 8 rozkładów)
Inspiracja: lista z analizy ryzyka, zad. 4.3 (Bananpol, `kontrole_niezaliczone`,
Bin(12; 0,15): 19 obserwowanych wobec 21,3 oczekiwanych). Decyzja: TRYB w istniejącej
analizie, nie nowa pozycja menu — zwinięta sekcja „Dane empiryczne” (zmienna `empVar`);
bez zmiennej kalkulator działa jak dotąd. ZASADA (decyzja 2026-11-07): model (słupki /
krzywa) ZAWSZE z parametrów panelu, dane rysowane NA nim; porównanie TYLKO OPISOWE —
bez testów, przedziałów i zakresów losowych (przerabiane przed testami i CI; testy są
w modułach testów). Usunięte w 1.5.0: `empParams` (p̂ zamiast p z panelu), `empBand`
(zakres 95%), `empChiSq` (χ² zgodności) — stare .omv liczą z p z panelu.
Rozkład dwumianowy: `empType` = `counts` (wiersz = X sukcesów w n próbach; kolumna
„Częstość w danych” obok P — to samo zdarzenie i zaokrąglanie x1/x2; tabela obserwowane
/ oczekiwane N·P: wiersze = obserwowane wartości i każda z N·P ≥ 1, reszta nośnika
w „≤ k” / „≥ k”, wiersz Razem; momenty z danych obok modelu, wariancja z n − 1; punkty =
częstość względna; nota, gdy same 0/1 przy n > 1) albo `binary` (wiersz = jedna próba,
kategoria „sukces” `empLevel`, domyślnie druga; punkty = Bin(n, p̂), p̂ = udział sukcesów;
tabela momentów p, E[X], Var[X] „Z danych (p̂)” / „Z parametrów (p)”; kolumna „Przy p̂
z danych”; tabela liczności ukryta). Rozkład normalny: histogram gęstości (pole = 1,
półprzezroczysty, NAD polem P) pod krzywą, klasy jak jEksplor „Szereg rozdzielczy”
(Sturges ⌈log₂ N + 1⌉, równa szerokość od minimum, lewostronnie domknięte, ostatnia
obustronnie; `empBins` > 0 = liczba ręcznie), momenty średnia / wariancja / odch. std.,
„Częstość w danych” bez zaokrąglania x1/x2. Zła zawartość zmiennej (tekst jako liczby,
> 2 kategorie jako 0/1) → krótki błąd „Nieprawidłowy format zmiennej.” (decyzja:
komunikaty nierozgadane). Silnik wspólny: `jdistrACTION/R/empirical.R`; testy
`tests/testthat/test-empirical.R` (klucz 4.3). PUŁAPKI: (1) po błędzie w `.run` jamovi
i tak woła `.plot` z pustym stanem — `.plot` musi zaczynać od `if (is.null(state))
return(FALSE)`, inaczej błąd wykresu („colnames…”) zasłania komunikat `.run` (dodane też
w F i normalnym); testy wrapperem tego nie łapią (nie renderują), błąd widać w `docker
logs jamovi`; (2) w `.r.yaml` wyrażenie `(empVar && x)` rzuca „Could not resolve” przy
pustej zmiennej — w r.yaml tylko pojedyncza opcja, resztę widoczności w `.b.R`; (3) stan
wykresu to lista, `.plot` czyta też stary stan (data.frame). Dane testowe (poza repo):
`~/Documents/jupwr-test-dwumianowy/` (kontrola_partii, kontrola_sztuk, masa_produktow).
Poisson ZROBIONY (2026-11-07): jak dwumianowy `counts` (wiersz = liczba zdarzeń),
momenty średnia / wariancja obok λ / λ, oś X do największej obserwacji. Na wykres trafiają
tylko pojedyncze wartości tabeli, nie klasy końcowe „≤ k” / „≥ k” (nawet gdy obejmują
jedną wartość nośnika). Geometryczny ZROBIONY (2026-11-07): dane w konwencji
`RandomVariable` z panelu (porażki od 0 / numer próby od 1), momenty z modelu tej
konwencji; wartość spoza nośnika → „ma wartości mniejsze niż 1 (X = …)”. Ujemny
dwumianowy ZROBIONY (2026-11-07) tak samo (konwencja z panelu, nośnik od 0 albo od r).
Wykładniczy ZROBIONY (2026-11-07) wg wzoru normalnego: momenty 1/λ, 1/λ², 1/λ;
wartości < 0 → „ma wartości mniejsze niż 0 (rozkład wykładniczy: X ≥ 0)”
(`empReadContinuous(lower =)`), krzywa sięga największej obserwacji; legenda pola
„P (Pole)” zamiast angielskiego „P (Area)”. Gamma i Weibull ZROBIONE (2026-11-07) tak
samo (momenty α/λ, α/λ²; η·Γ(1 + 1/β), η²·[Γ(1 + 2/β) − Γ(1 + 1/β)²]; zakres rozszerzany
PRZED wyznaczeniem początku siatki dla kształtu < 1). ZADANIE 28 ZAMKNIĘTE dla rozkładów
z planu; t, χ², F — świadomie bez danych empirycznych. „Podziel według” (grupy na jednym
modelu, nadmierna dyspersja) — decyzja 2026-11-07: NIE robimy.


### Zadanie 29: stabilizacja przed jUPWR 1.4.1 — 2026-11-08
- distrACTION 1.5.1: duże tabele automatycznie grupowane tylko z możliwością
  przełączenia na pełną tabelę; dodatkowy tryb pytania, walidacja Inf.
- CI obejmuje distrACTION, jEksplor, jTestyT i jCzest obok jperm/jCI/jRegr;
  kopiuje źródłowy NAMESPACE. Testy cache protobuf i eksportu ośmiu rozkładów.
- Z zadania 27 naprawione: percentyle z przecinkiem; clearWith w jCI/jTestyT/jperm;
  obcinanie niecałkowitych liczności w jCzest; nieokreślone granice OR/RR przy zerach;
  heatmapa z samymi brakami (scatr). Pozostałe punkty zadania 27 nadal otwarte.
- Zgodność .omv: fixture z prawdziwego distrACTION 1.4.0 (źródła b2090c5c),
  `packaging/tests/manual/distrACTION-1.4.0.omv`; generowanie i weryfikacja:
  `packaging/scripts/test-release-141.py`. W 1.5.x model używa p z panelu,
  zgodnie z decyzją zadania 28. Dane audytu w repo, nie tylko w Dokumentach hosta.
- Protokół: `packaging/tests/manual/release-1.4.1.md`. Paczki natywne Windows/macOS
  i `.jmo` jRISK/jSpace wymagają builda na właściwych maszynach; nie oznaczać ich
  jako wykonane na podstawie testów Dockera/Linux.

- Rozszerzenie zadania 29: 17 wykresów scatr używa `mode: vector` (jak jEksplor),
  z weryfikacją zasobów SVG, eksportów PNG/SVG/PDF i zapisu/odczytu OMV.
  Dane: `packaging/tests/manual/plots-vector-1.4.1.csv`; test: `test-release-141.py --plots-only`.

- Doprecyzowanie percentyli: parser i podpisy respektują `self$options$decSymbol`;
  separator listy `;` działa w obu trybach, dawne listy z przecinkami tylko
  przy kropce dziesiętnej. `clearWith: decSymbol` unieważnia stare percentyle.

- Dalsza stabilizacja 1.4.1: jmvcore 28.3.4 (fallback SVG → PNG), jANOVA 0.5.7
  (q Nemenyiego na skali rozstępu studentyzowanego; p bez zmian), F (p = 0/1,
  gęstość dla df1 < 2 i zakres z λ), Weibull (bardzo mały kształt, stabilne
  momenty i komunikat przy niereprezentowalnym zakresie wykresu).
  Testy: `test-vector-fallback.R`, `test-boundaries.R`, `test-nemenyi.R`;
  silnik C++/R: `test-release-141.py --boundaries-only`, dane `nemenyi-1.4.1.csv`.

### Zadanie 30: audyt zmiennej przekształconej (2026-11-10) — ZROBIONE (punkty 3 i 4; 1 i 2 świadomie bez zmian)
Audyt po przeglądzie 17 commitów funkcji: 46 formuł na modelu serwera w obrazie
1.4.1, 63 przypadki zapisu/odczytu reguł w kreatorze, scenariusz w aplikacji.
Potwierdzone jako działające: ukryta kolumna źródłowa nie jest zależnością
(reguła zależy tylko od kolumn z formuły), logika trójwartościowa braków
(brak or prawda = prawda), porównanie z NA, cudzysłowy/przecinki/nawiasy
w tekście, kody „01”/„1e5” jako tekst, etykieta i kod kolumny z etykietami.
ZROBIONE (niewydane): (3) niepełna reguła zgłaszana zamiast pomijana
(`rowIncomplete`, `chainProblem` w `conditionsbuilder.ts`; reguła rozpoczęta =
cokolwiek wpisane w warunku albo w „użyj”; pusty wiersz po „Dodaj regułę” nie
jest regułą); (4) poziomy wyników całkowitych rosnąco
(`Call._rule_integer_levels`, `compute/nodes.py`; wcześniej `get_levels` zwracał
[] dla typu INTEGER i poziomy powstawały przy `set_value` w kolejności wierszy;
gałąź „same liczby rosnąco” w `_rule_levels` dotyczyła tylko dziesiętnych).
DECYZJA 2026-11-10 — ZOSTAJE BEZ ZMIAN (kultura pracy jak w R, nie błąd):
(1) wartość równa nazwie kolumny jest odwołaniem do kolumny (`formatValue`;
punkt 4 zadania 24 zamknięty tą decyzją) — nazwy kolumn pisze się bez niczego,
a gdyby kiedyś to zmieniać, to raczej wymuszając cudzysłów przy tekście, nie
grawisy przy kolumnach; (2) zmiana etykiety poziomu w kolumnie użytej w regule
wymaga ręcznego poprawienia reguły przez użytkownika (reguła ma starą etykietę
i wszystko trafia do „w przeciwnym razie”) — bez przepisywania reguł i bez
ostrzeżeń.
(Od 1.6.0 nieaktualne są punkty o białych znakach, zmianie nazwy kolumny,
automatycznej nazwie i kolumnach `and`/`or`/`not` — zadanie 24.)
Otwarte, słabsze: porównanie niezgodnych typów nigdy nie pasuje i nie ostrzega
(kolumna liczbowa z tekstem, np. „1 000”; tekstowa z liczbą); poziom „ciągła”
z wartością tekstową daje braki bez komunikatu; `Transform.formula` zwija
białe znaki także wewnątrz cudzysłowów („M  K” → „M K”); brak w kolumnie
tekstowej spełnia `!=` (w liczbowej daje brak); wyrażenie w „użyj” staje się
tekstem; zmiana nazwy kolumny z reguły → błąd i same braki (zadanie 24, pkt 7);
automatyczna nazwa „A - A (2)” po pierwszym zapisie reguł (pkt 10); kolumny
`and`/`or`/`not` nie działają nawet w grawisach (`Parser.escape_chunk`),
kolumna `NA` czytana jako brak, nazwa z grawisem; stare jednoelementowe
przekształcenie bez `$source` liczone jako reguły. Niesprawdzone: cofanie,
zapis/odczyt .omv, edycja kilku zmiennych naraz, otwarcie w zwykłym jamovi.
Sondy były skryptami tymczasowymi; wzorzec pełnej ścieżki RECODED + Transform
na modelu: `append_transform`, `column.transform = t.id`, `set_needs_parse`,
`parse_formula`, `_recalc_all`.

### Zadanie 31: zmiana nazwy jUPWR → LOS-stat — WDROŻONE W 1.5.0 (2026-11-29/30)
ZMIANA (2026-12-01): rozwinięcie „Laboratorium Obliczeń Steinhausa” zastąpione
przez „Laboratorium Obliczeniowe im. Steinhausa” w dokumentacji, cytowaniu
i tekście alternatywnym ekranu startowego; wchodzi w 1.5.1. Logo pełne
(`final/logo-pelny-*.svg`, `client/assets/logo-losstat-splash.svg`)
przerysowane: IBM Plex Sans Medium, krzywe, te same krawędzie co „LOS-stat”,
rozmiar 5,3 zamiast 6,3 i światło 0,035 em zamiast 0,059 em, bo napis jest
dłuższy. Rundy projektowe (`L6-*`, `runda3/`, `runda4/`) i podglądy PNG
zostają z dawnym rozwinięciem jako zapis historii.
DECYZJA (2026-11-29): nazwa **LOS-stat**, skrót nazwy Laboratorium Obliczeniowe
im. Steinhausa (Hugo Steinhaus wykładał we Wrocławiu do 1972 r.), a zarazem polskie
„los”, czyli przypadek. Zapis: wielkie „LOS”, łącznik, małe „stat”. W programie,
instalatorze, nazwach plików i cytowaniu zawsze „LOS-stat”; w tekstach i mowie
można krótko „LOS”. Logo: kostka do gry obrócona o 8°, pięć oczek, środkowe
złote (projekt i źródła: `docs/redesign/los-stat/`, wybrany komplet
w `final/`). Wersja 1.5.0, numeracja ciągła: nowa nazwa nie łamie zgodności,
a reset do 1.0 kolidowałby z linią stable jUPWR 1.0.x i z macierzą `.jmo`.
Poniższa lista kandydatów to historia wyboru.

Powód: „jUPWR” trudno wymówić, a na zajęciach nazwa pada wiele razy. Nowa
nazwa: 2–3 sylaby, łatwa w wymowie po polsku i po angielsku, kojarzy się ze
statystyką. Ma brzmieć jak narzędzie do dydaktyki i do pracy naukowej, nie
tylko do dydaktyki.

Odrzucone:
- jDelta (wybrana 2026-11-16, odrzucona przez zespół 2026-11-26): kojarzy się
  z pomiarami, nie ze statystyką. Koncepcje logo w `docs/redesign/jdelta/`
  i brief `docs/redesign/handoff-jdelta-logo.md` dotyczą tej nazwy;
- nazwy z członem „stat” (np. NeyStat): banalne;
- Student / jStudent: kojarzy się wyłącznie z dydaktyką;
- Steinhaus: twardy i dłuższy w wymowie niż Neyman czy Oktaba, mimo związku
  z Wrocławiem (wykładał na UWr do śmierci w 1972) i z k-średnimi (1956);
- Fisher (eugenika), Sigma (SigmaPlot, Six Sigma), Gauss (program GAUSS firmy
  Aptech): kolizje albo kłopotliwy patron.

Kandydaci (stan sprawdzenia 2026-11-26; domeny sprawdzone tylko w DNS: brak
wpisu NS sugeruje, że domena jest wolna, ale tego nie gwarantuje; TMview
dla UPRP i EUIPO, klasy 9 i 42, jeszcze niesprawdzony):
- **Oktaba** („ok-ta-ba”). Wiktor Oktaba (1920–2009) założył w 1952 r. Katedrę
  Statystyki Matematycznej WSR w Lublinie (dziś UP Lublin) i kierował nią do
  1990 r.; planowanie doświadczeń, współorganizator Polskiego Towarzystwa
  Biometrycznego. Nie znaleziono programu, firmy ani znaku o tej nazwie.
  Domeny: oktaba.pl i .com zajęte; oktaba.org, .app, .io, .dev wolne. Najładniej
  brzmi i dobrze się odmienia („w Oktabie”); bez „j” („jOktaba” czyta się
  „jok-taba”). Minusy: patron z Lublina, nie z Wrocławia; poza Polską nieznany.
  Przed wyborem zapytać PTB albo Katedrę Zastosowań Matematyki UP Lublin.
- **Neyman / jNeyman** („nej-man”). Jerzy Neyman: przedziały ufności (oś jCI),
  testowanie hipotez Neymana–Pearsona; zaczynał w instytucie rolniczym
  w Bydgoszczy (1921–22), doktorat z 1924 r. o doświadczeniach rolniczych.
  Precedensy nazw po naukowcach: JASP (Jeffreys), Stan (Ulam). Nie znaleziono
  programu ani znaku o tej nazwie. Domeny: neyman.pl (wygląda na wystawioną na
  sprzedaż), .com, .org, .dev zajęte; neyman.app, .io oraz jneyman.pl, .org
  wolne. Podobieństwo do „Neymar” (piłkarz) zespół uznaje za zaletę: ułatwia
  zapamiętanie. Minus: „j” prawie konieczne (domeny).
- **Tau / jTau** (τ Kendalla): nie znaleziono programu statystycznego o tej
  nazwie, ale TAU Performance System® (University of Oregon, profilowanie
  programów równoległych) to zarejestrowany w USA znak dla oprogramowania.
  „Tau” bez „j” odpada. Domeny: tau.pl, .org, .app, .io zajęte; jtau.com na
  sprzedaż (Afternic); jtau.pl, .org, .app wolne. Wymowa: „tau”, po angielsku
  „taw” albo „tao”.
- **Theta / jTheta** (θ, szacowany parametr): nie znaleziono programu
  statystycznego o tej nazwie (najbliżej mały ThetaWin, Schrausser), ale „Theta”
  to zatłoczona marka (z pamięci: Theta Network, kamery Ricoh Theta). „Theta”
  bez „j” odpada. Domeny: theta.pl, .org, .io zajęte; theta.app na sprzedaż;
  jtheta.pl, .org, .com, .app wolne. Wymowa niejednolita: po polsku „teta”,
  po angielsku „ti-ta” albo „sej-ta”. Spośród symboli preferowana (2026-11-26),
  bo θ to dowolny parametr, a nie jedna konkretna statystyka. Zapis zostaje
  „Theta”: „Teta” po hiszpańsku i portugalsku to wulgaryzm.

Symbole rozważone i odrzucone (2026-11-26, kolizje z pamięci, niesprawdzone):
Tau (znak TAU w oprogramowaniu), Kappa i Omega (κ Cohena i ω² to wąskie
znaczenia), Gamma (Gamma.app), Alfa/Beta (zatłoczone; „beta” = wersja
niedokończona), Eta (ETA), Epsilon (firma od danych), Lambda (AWS),
Chi/Rho/Phi/Mu (różna wymowa PL/EN).

Dla LOS-stat nie sprawdzono jeszcze kolizji, znaków towarowych (TMview)
ani domen.

ZASADA: zmienia się tylko nazwa widoczna. Identyfikatory wewnętrzne zostają:
`jupwr.ts`, `JUPWR_*`, `--jupwr-*`, klasy `jupwr-*`, `theme_jupwr_*` w jmvcore,
nazwy plików i testów. Klucze palet i motywów `jupwrJasny`/`jupwrCiemny`
NIE MOGĄ się zmienić, bo trafiają do opcji `theme`/`palette` analiz zapisanych
w .omv (`instance.py`) i do ustawień użytkownika (`settings.ts`). Zmieniają się
tylko ich etykiety („LOS-stat — jasny”).

Decyzje:
- logo i ikony: ROZSTRZYGNIĘTE (kostka, `docs/redesign/los-stat/final/`). Logo
  UPWr zostaje na ekranie startowym i w ustawieniach; ekran startowy pokazuje
  pod nim logotyp LOS-stat z rozwinięciem skrótu. Briefy
  `handoff-jdelta-logo.md` i `handoff-logo-kandydaci.md` są historyczne;
- numer wersji: ROZSTRZYGNIĘTE, 1.5.0;
- OTWARTE: czy zmieniamy nazwę repozytorium GitHub (`jamovi-upwr`; GitHub przekierowuje
  stary adres, ale cytowanie w `references.ts` podaje URL);
- OTWARTE: czy zmieniamy obraz Dockera `jupwr/jupwr` (wewnętrzny; zmiana wymaga
  poprawek w `release-check.sh` i `release.ps1`). Propozycja: zostaje.

Linie wydań: tylko latest (`main`). Stable `release/1.0` zostaje jUPWR 1.0.x
(to nie jest poprawka krytyczna), podobnie zamrożona linia `legacy/win81`.
W pracowniach przez jakiś czas będą obie nazwy; w CHANGELOG i na ekranie
startowym przez jedno wydanie dopisać „dawniej jUPWR”.

Etap 1 — klient i Electron (widoczna nazwa):
- `client/common/jupwr.ts`: nowa stała `APP_NAME = 'LOS-stat'` jako jedyne
  źródło nazwy w kliencie; literały „jUPWR” w kodzie zastąpić tą stałą;
- `client/index.html`: `<title>`, `aria-label`, napis „uruchamianie …”,
  `#header-text`;
- `client/main/jupwrsplash.ts` i `ribbon/appmenu.ts`: tekst wersji
  („LOS-stat 1.5.0 (jamovi …)”, od 1.6.0 samo „LOS-stat 1.6.0”); etykiety palet w `appmenu.ts` i `i18n/src/pl.po`
  („jUPWR — jasny/ciemny”) — tylko etykiety, nie klucze;
- `client/main/main.ts`: `document.title`;
- `client/main/references.ts`: cytowanie (`name`, `title`: „LOS-stat: dystrybucja
  jamovi do dydaktyki statystyki”), klucz `jupwr` zostaje;
- `client/main/datasetinfo.ts`: sekcja „Zmiany w jUPWR”;
- `electron/app/main.js`: `app.setName('LOS-stat')`, ale ścieżka `userData`
  ZOSTAJE `…/jUPWR`, żeby nie stracić preferencji (komentarz w kodzie dlaczego);
  `preload.js` `APP_NAME`; `splash.html` napis; `package.json` `productName`.
  Kopie odzyskiwania idą do `Dirs.app_data_dir()` silnika, nie do katalogu
  nazwanego po produkcie — sprawdzić przy wdrożeniu, że po zmianie nadal się
  odnajdują.

Etap 2 — instalatory (najwięcej pułapek):
- Windows: `jUPWR.nsi` → `LOS-stat.nsi`, `APPNAME "LOS-stat"`. Klucz deinstalacji
  `…\Uninstall\${APPNAME}` zmienia się razem z nazwą, więc nowy instalator nie
  zobaczy starej instalacji i zostałyby dwie aplikacje i dwa skróty. Dlatego
  `.onInit` sprawdza też `…\Uninstall\jUPWR` (stała `LEGACY_APPNAME`)
  i proponuje odinstalowanie starej wersji tą samą ścieżką co dziś.
  Katalog instalacji zmienia się na `$LOCALAPPDATA\Programs\LOS-stat`.
  `build.ps1`: `$AppName = "LOS-stat"` (plik `bin\LOS-stat.exe`, katalog dist,
  nazwa ZIP); `release.ps1` i `release-check.sh`: ścieżka do `.nsi` i wzorce
  nazw artefaktów; AGENTS.md i `packaging/*.md` wymieniają `jUPWR.nsi`.
- macOS: `lib.sh` `APP_NAME="LOS-stat"` (aplikacja `LOS-stat.app`, DMG,
  `CFBundleName`/`CFBundleDisplayName`). `CFBundleIdentifier pl.upwr.jupwr`
  ZOSTAJE, bo jest niewidoczny, a jego zmiana robi z programu nową aplikację
  dla systemu. Stary `jUPWR.app` w Programach nie zniknie sam: instrukcja
  instalacji mówi, żeby go usunąć. Weryfikacja tylko na macOS.
- Test aktualizacji na Windows: zainstalowany jUPWR 1.4.x → instalator LOS-stat
  → jedna aplikacja, jeden skrót, preferencje (paleta, styl interfejsu,
  interwał odzyskiwania) zachowane, stare .omv otwierają się z tą samą paletą.

Etap 3 — moduły (osobno, z podbiciem wersji każdego zmienionego modułu):
tytuły w `jamovi/0000.yaml` i `DESCRIPTION` („Eksploracja jUPWR”, „… jUPWR
dla jamovi”) oraz autor „jUPWR Team”. Widać je w menedżerze modułów, więc
zmiana jest widoczna, ale niepilna; można ją połączyć z najbliższymi zmianami
modułów.

Etap 4 — dokumentacja: README, `packaging/*.md` (z MODULES.md: „jUPWR <wersja>”
w macierzy zgodności — `release-check.sh` szuka wiersza z wersją, nie z nazwą),
handouty, AGENTS.md (nazwa dystrybucji, nie identyfikatory), wpis w CHANGELOG.
Historycznych wpisów CHANGELOG i DECYZJE nie przepisujemy.

Gotowe, gdy: w aplikacji, oknie, ekranie startowym, ustawieniach, cytowaniu,
instalatorze, skrótach i „Dodaj/usuń programy” widać „LOS-stat”; `grep -i jupwr`
w tekstach widocznych dla użytkownika (index.html, pl.po, splash, napisy
w .ts) nic nie zwraca; aktualizacja z jUPWR na Windows przechodzi test
z etapu 2; `release-check.sh` bez ostrzeżeń.

Stan wdrożenia (2026-11-29, 1.5.0):
- Etap 1 zrobiony: `APP_NAME` w `jupwr.ts`, index.html (także logotyp LOS-stat
  z rozwinięciem na ekranie startowym: `client/assets/logo-losstat-splash.svg`),
  splash, menu ustawień, `icon.ts`, tytuł okna, cytowanie, „Zmiany w LOS-stat”,
  Electron (`userData` zostaje „jUPWR”, komentarz w `main.js`), etykiety palet
  w `appmenu.ts` i `i18n/src/pl.po` (submoduł). Katalog kopii odzyskiwania
  i modułów (`Dirs.app_data_dir()`) ma na stałe nazwę „jamovi”, więc zmiana
  nazwy go nie dotyczy.
- Etap 2 zrobiony w skryptach: `LOS-stat.nsi` z wykrywaniem jUPWR
  (`LEGACY_APPNAME`), `build.ps1`, `release.ps1`, `release-check.sh` (dla
  commitów ze stable akceptuje oba pliki `.nsi`), macOS `lib.sh`; komentarz
  przy `CFBundleIdentifier`. Ikony `.ico`/`.icns`/iconset/`app-icon.png`
  i `client/public/favicon.ico` wygenerowane z `final/app-icon.svg`
  (16 i 24 px z `app-icon-small.svg`); logotyp w nagłówku Otwórz/Zapisz
  i w sklepie modułów: `client/assets/logo-jupwr.svg` (nazwa pliku zostaje).
  Build Windows zrobiony 2026-11-30 (release.ps1). Test aktualizacji na
  Windows 2026-11-30 (instalator w trybie /S na jUPWR 1.4.3): klucz
  deinstalacji jUPWR, katalog `Programs\jUPWR` i oba skróty usunięte;
  jeden wpis „LOS-stat 1.5.0”, skrót w menu Start i na pulpicie; plik
  `%APPDATA%\jamovi\settings.json` bajt w bajt ten sam (wygląd A, paleta
  jupwrJasny), kopie odzyskiwania i moduły użytkownika zostały; aplikacja
  startuje z ikoną kostki. Build macOS (aplikacja, `.jmo` jRISK i jSpace)
  zrobiony 2026-11-30 na macOS. NIESPRAWDZONE: aktualizacja jUPWR.app →
  LOS-stat.app (stary jUPWR.app trzeba usunąć ręcznie).
  PUŁAPKA: LOS-stat i jUPWR mają wspólny katalog `userData` („jUPWR”), więc
  i wspólną blokadę jednej instancji Electrona. Gdy działa jUPWR, uruchomiony
  LOS-stat (np. wersja portable) od razu się zamyka, a jUPWR otwiera nowe
  okno. Po aktualizacji instalatorem nie ma to znaczenia, ale przy testach
  trzeba najpierw zamknąć jUPWR.
- Etap 3 zrobiony 2026-11-30 dla modułów wydania: tytuły bez dopisku
  („ANOVA”, „Częstości”, „Eksploracja”, „Regresja”, „Testy t”, jak jCI
  i jperm), autor i opiekun „LOS-stat Team”, opisy zbiorów w jDane, jRISK
  i jSpace. Wersje podniesione o poprawkę: jANOVA 0.5.9, jCI 0.3.11, jCzest
  0.2.10, jDane 0.8.3, jEksplor 0.1.13, jRegr 0.1.11, jperm 0.2.11,
  distrACTION 1.5.4, jRISK 0.4.8, jSpace 0.3.5; jTestyT 0.4.9 bez drugiego
  podbicia (nowa wersja tego samego wydania). Komentarze w `.a.yaml`
  i moduły wewnętrzne (jRol, jPomiar, jWody) bez zmian.
- Etap 4 częściowo: CHANGELOG, MODULES.md, AGENTS.md, nazwy plików w
  `packaging/*.md` i `docs/handouts/build-macos.md`. README do przejrzenia.

### Zadanie 32: wyniki rozkładów jako liczby — ZROBIONE (distrACTION 1.5.3, 2026-11-18)
- Problem: „Format liczb” i „Symbol dziesiętny” nie działały w rozkładach, bo
  wyniki były tekstem (`round(..., 3)` + `paste("P = ", ...)`), a klient
  formatuje tylko komórki liczbowe (`client/resultsview/table.ts`); format nie
  jest wysyłany do R.
- Decyzja (wariant A): komórki liczbowe zamiast przekazywania formatu do R.
  W R nic nie zaokrąglamy. Zapis tabeli „Wyniki” wyłącznie przez
  `fillOutputs()` / `fillOutputsEmpirical()` w `jdistrACTION/R/outputs.R`.
- Układ: `QuantileLabelColumn` („x1”/„x2”) obok `QuantileResultColumn`
  (χ² i F mają jeden kwantyl, bez kolumny etykiety); `EmpiricalResultColumn`
  liczbowa + `EmpiricalCountColumn` („12 z 30”); przy danych binarnych
  w dwumianowym („Przy p̂ z danych”) kolumna liczności jest ukryta.
  Kwantyle rozkładów dyskretnych jako integer. Momenty nieokreślone (t, F)
  zostają tekstem w kolumnie liczbowej.
- Pułapka: nie wracać do tekstu z prefiksem „P = ” — testy sprawdzają wartości
  liczbowe (`test-analyses.R`, ostatni test).

### Zadanie 33: paleta symboli w karcie „Edytuj” — ZROBIONE (klient, 2026-12-01)
- Źródło: prośba studentów o litery greckie i znaki matematyczne przy pisaniu
  interpretacji w wynikach.
- Pliki: `client/common/jupwr-symbols.ts` (lista znaków, kodowanie nazw),
  `client/main/ribbon/annotationtab.{ts,css}` (przycisk „Symbole” po „Linku”,
  paleta jak wybór koloru), `client/main/results.ts` (akcja `insert`),
  `client/resultsview/annotation.ts` (wstawianie w Quill),
  `client/resultsview/heading.ts` (wstawianie w nagłówku), `i18n/src/pl.po`.
- Decyzja: znaki jako zwykły Unicode, nie formuła KaTeX. Przejmują formaty
  inline z miejsca kursora, zastępują zaznaczenie, eksport i `.omv` bez zmian.
  Podpowiedź = polecenie LaTeX (to samo działa w „Formule”).
- Zakres: tylko tekst w wynikach (uwagi i nagłówki analiz). Pola danych
  (nazwy zmiennych, etykiety poziomów, opisy) świadomie pominięte.
- Pułapka: nazwy przycisków wstążki muszą być identyfikatorami, więc znak
  jedzie w nazwie jako kody szesnastkowe (`textSymbol_3b1`; znaki ze
  znakiem łączącym, np. x̄, mają kilka kodów). Główny przycisk wysyła
  `authentication`, żeby edytor nie stracił zaznaczenia przy otwarciu palety.

### Zadanie 34: wbudowana pomoc — ETAP 1 ZROBIONY (klient, 2026-12-02)
- Źródło: po wielu zmianach w forku brakuje dokumentacji w programie; miejsce
  na nią wskazane na pasku zakładek, w wolnym polu po prawej od „Edytuj”.
- Pliki: `client/main/help/helpcontent.ts` (spis, łącza, wyszukiwanie; czyste
  funkcje), `client/main/help/helpfiles.ts` (dołączanie plików przez
  `import.meta.glob`), `client/main/help/helpviewer.{ts,css}` (okno),
  `client/main/help/tresc/` (treść, opis w `tresc/README.md`),
  `client/main/help/tests/helpcontent.test.ts`, `client/main/ribbon.ts`
  (przycisk „Pomoc”, skrót klawiszowy H w podpowiedziach Alt),
  `client/main/main.ts` (F1), `client/main/main.css`, `client/assets/jupwr-help.svg`.
- Decyzje: przycisk, nie szósta zakładka wstążki (otwarcie pomocy nie zmienia
  zakładki ani wstążki). Okno nakładane na program: spis treści z wyszukiwarką
  po lewej, strona po prawej; Esc, × lub kliknięcie obok zamyka. Treść
  w Markdown dołączana przy budowaniu klienta: działa bez sieci i bez serwera,
  nowa strona = nowy plik `.md` (kolejność z przedrostków liczbowych, tytuł
  z pierwszego nagłówka, dział z `_sekcja.md`). Łącza między stronami są
  zwykłymi łączami względnymi do plików, więc działają też w edytorze i na
  GitHubie. Napisy okna po polsku na stałe (treść i tak jest tylko po polsku);
  z `pl.po` tylko istniejące „Help”/„Close”, bez zmiany submodułu i18n.
- Wygląd: w stylu A przycisk stoi zaraz za zakładkami (wolne miejsce przesuwa
  się za niego); w stylu Classic na końcu paska, przed ustawieniami. To
  świadomy wyjątek od zasady „Classic = jamovi”, bo pomoc ma być dostępna
  w obu wyglądach.
- Treść etapu 1: Pierwsze kroki (o programie, dane, zmienne, analizy
  i wyniki), Dane (Biblioteka zbiorów i okno „O zbiorze”, zmienne wyliczone,
  zmienne przekształcone, funkcje i operatory formuł, filtry), Analizy
  (8 grup wstążki + moduły dodatkowe), Wykresy (wybór kategorii). Styl
  dokumentacyjny: bezosobowy, bez porad (zasady w `tresc/README.md`).
  Samouczki usunięte do czasu przygotowania pełnych materiałów (decyzja
  2026-12-02).
- Pomoc w modułach (próba na jRISK, 2026-12-02): moduł `.jmo` może mieć
  dział pomocy w `inst/pomoc/` (`_sekcja.md` + strony, `obrazy/`). Serwer:
  `GET /modules/<moduł>/help` (JSON nazwa pliku → treść, pusty bez katalogu)
  i `GET /modules/<moduł>/help/obrazy/<plik>` w `server/jamovi/server/server.py`.
  Klient: `client/main/help/modulehelp.ts` pobiera pomoc modułów
  zainstalowanych przez użytkownika (bez `isSystem`, bez niezgodnych) przy
  otwarciu okna i po `modulesChanged`; dział `modul-<moduł>` po działach
  wbudowanych, błąd lub brak pomocy = brak działu bez komunikatu. Zasady
  w `tresc/README.md`, sekcja „Pomoc w modułach”. Opisy jRISK i jSpace
  są w `jRISK/inst/pomoc` i `jSpace/inst/pomoc`; strona „Moduły dodatkowe”
  opisuje tylko instalację i zarządzanie modułami (decyzja 2026-12-02).
  Do wydania: bump wersji i przebudowa `.jmo` obu modułów.
- Dalej (otwarte): samouczki ze zrzutami ekranu, przycisk pomocy w panelu
  opcji analizy, aktualizacja stron przy zmianach modułów; poprawki
  w `i18n/src/pl.po` zauważone przy opisie funkcji: COUNT (odwrócony sens),
  ROW (numery, nie liczba wierszy), literówka SAMLE, „Pokaż filtr kolumny”,
  nieprzetłumaczone nazwy grup funkcji (Math, Statistical, Logical,
  Reference, Misc, Simulation), terminologia „wyliczona/wyliczana”. Test
  `helpcontent.test.ts` wykrywa zerwane łącza między stronami.

### Zadanie 35: warianty interfejsu LOS-stat — ZROBIONE
- Wybór w `client/main/ribbon/appmenu.ts` zapisuje istniejące ustawienie
  `uiStyle`. Klucze `steinhaus` i `academia` w
  `client/common/uistyle.ts` korzystają z układu kart A. Domyślny pozostaje
  `a`. Klucze `classic` i `a-dim` zachowują swoje znaczenie.
- `client/main/los-themes.css` korzysta z ikon `assets/jupwr-line` i logo
  z `docs/redesign/los-stat/final` bez prostokąta tła. Kolory definiuje
  `common/jupwr-colors.css`. Style opcji i wyników są w
  `analysisui/jupwr-ui-a.css` i `resultsview/main.css`.
- Steinhaus łączy bordo ze złotym podkreśleniem zakładki. Akademia ma
  kremowe tło i szeryfowe nagłówki.
- Laboratorium wycofano z powodu kontrastu z białymi elementami analiz.
  Zapisany klucz `laboratorium` wybiera domyślny Papier.
- Nazwy Classic, Light (A) i Light dimmed zmieniono na Kamień, Papier
  i Grafit w ustawieniach i pomocy. Klucze pozostają bez zmian.

### Zadanie 36 — Notatnik (1.6.0)
- `client/main/main.ts` włącza `client/main/workflows.ts` we wszystkich
  kompilacjach. Tryb pracy i skórka to niezależne ustawienia.
  Wybór trybu dotyczy bieżącego widoku.
- Notatnik pokazuje spis analiz, umożliwia przejście do wyniku, zmianę tytułu,
  przenoszenie wierszy i dopisywanie wniosków. Znak ✓ oznacza obecność komentarza,
  a ✎ niedopisany szkic.
  Wniosek trafia do adnotacji po analizie, a gdy starszy dokument jej nie ma,
  pod nagłówek wyniku. Szkice pozostają przy analizie do zamknięcia karty.
  Opcje analizy (tytuł, wniosek, ustawienia) rozwijają się pod klikniętym
  tytułem, najwyżej dla jednej analizy naraz; ponowne kliknięcie je zwija.
  Panel przewija się tak, aby kliknięty tytuł pozostał widoczny.
  Przeniesienie innej analizy zwija opcje, szkic zostaje.
  Pod tytułem są zmienne z opcji analizy (`getAssignedColumns` bez kolumn
  wynikowych), w jednym wierszu; pełna lista w podpowiedzi.
  Tworzenie analiz i zmiana ich ustawień pozostają w widoku standardowym.
  Przewodnik wycofano.
- 2026-12-22: przycisk „Pisz w wynikach” usunięty jako powielający Notatnik
  i zakładkę Edytuj. Pole „+ dopisz tekst” pod analizą i tryb Edytuj zostają.
- 2026-12-22: wspólny wygląd Notatnika i Autorecenzji w `client/main/workflows.css`.
  Panel ma stały nagłówek (`.los-panel-header`) i przewijaną treść
  (`.los-panel-body`). Kolory pochodzą z tokenów `--jupwr-*`. Przełącznik trybu
  naśladuje zakładki skórki przez zmienne `--los-launch-*`; nowa skórka z innym
  paskiem zakładek ustawia tylko te zmienne. Aktywny przycisk Autorecenzji ma
  tło `--jupwr-bordo-tint`, a w skórce Kamień wygląda jak wybrana zakładka.
- Dane symulowane i instrukcja testu w `packaging/tests/manual/los-demo*`.
  Przykłady otwiera się z Dokumentów. Przełącznik obok Pomocy pozwala jednym kliknięciem
  wybrać tryb Standardowy lub Notatnik. Panele korzystają z kolorów i typografii aktywnej skórki.

### Zadanie 37 — Autorecenzja (od 1.6.0)
- Panel w `client/main/review/panel.ts` działa w trybie standardowym i w Notatniku,
  niezależnie od skórki. Reaguje na wybór, dodanie,
  usunięcie i zmianę ustawień analizy. Przełącznik obok Pomocy pokazuje
  bieżący tryb. Autorecenzja bez licznika jest w nagłówku Wyników, a w skórce Kamień
  obok Pomocy. Otwarcie panelu wyróżnia przycisk.
- `review/questions.ts` dobiera pytania na podstawie klucza modułu, analizy
  i opcji. Wraz z `review/readiness.ts` sprawdza wymagane zmienne. Tryby
  parametryczne działają bez kolumn. Pytania dotyczą jednej analizy.
  Zestaw ogólny obowiązuje wyłącznie przy braku własnego zestawu.
  ANOVA rozróżnia Dunna, ART, Welcha, bloki i kowarianty. Interakcje nie
  wyłączają pytań o wykonywane porównania. Warunki dotyczą też miary
  w jCI, predyktorów w regresji, modeli czasu życia, układu i rodzaju wykresu.
  Panele używają odstępów, obramowania i promienia narożników kart skórki.
  Panel nie ocenia odpowiedzi ani nie interpretuje wartości p.
- Szkice żyją w karcie. Świadome dopisanie odpowiedzi w obsługiwanej analizie
  rozszerza jej adnotację `results//topText`. Wpisy pozostają w raporcie
  po zmianie opcji. Przykłady i test w `packaging/tests/manual/los-review*`.

- 2026-12-22: panel dostępny także w Notatniku (wcześniej przejście do Notatnika
  zamykało go i ukrywało przycisk). Spis treści jest wtedy po lewej, wyniki
  w środku, Autorecenzja po prawej. Zmiana trybu nie zamyka panelu.
  Oba panele wskazują tę samą analizę: `workflows.ts` przekazuje wybór przez
  `ReviewPanel.follow`, a wybór z listy w panelu wraca przez `onPick`. W Notatniku
  lista nie ustawia `selectedAnalysis`, bo to otwiera opcje i zamyka Notatnik.
  Odpowiedzi trafiają pod tytuł analizy, a wniosek z Notatnika pod jej wynik.

### Zadanie 38 — Edycja pytań Autorecenzji w Markdown
- Źródłem pytań jest [PYTANIA.md](../client/main/review/PYTANIA.md).
  Przy dodaniu analizy dopisz jej nagłówek z kluczem `ns::name`. Sekcje bez
  własnych pytań korzystają z zestawu ogólnego. Wyjątkiem jest `jmv::empty`,
  czyli pole adnotacji pomijane przez panel.
- `client/main/review/questions.ts` czyta tekst dołączany przez Vite i dobiera
  wiersze z etykietami zależnymi od opcji. Zmiana tekstu, kolejności lub
  dodanie zwykłego pytania wymaga tylko edycji Markdown i przebudowy klienta.
  Własne pytania pozwalają dopisać odpowiedzi do raportu także w kolejnych
  analizach. Zestaw ogólny pozostaje szkicownikiem.
- `questions.test.ts` sprawdza poprawność etykiet i spis na podstawie
  plików `.a.yaml` w repozytorium. Testy reguł używają osobnych pytań
  testowych, aby nie ograniczać redakcji właściwej treści.

### Zadanie 39 — Dodatkowe poziomy autorecenzji (TODO, poza 1.6.0)
- Obecny zakres to pojedyncza analiza. W przyszłości rozważyć osobny poziom
  dla grupy powiązanych analiz oraz dla całego raportu. Przed wdrożeniem
  sprawdzić ze studentami, czy rozróżnienie poziomów jest czytelne.
- Przykładowe tematy to spójność analiz z pytaniem badawczym, zbędne
  analizy i granice wnioskowania. Nie powtarzać tych pytań przy każdej metodzie.
- Miejsce ewentualnych zmian to `client/main/review/` (panel i bank pytań).

### Zadanie 40 — Kolejność analiz w raporcie (1.6.0)
- Strzałki obok tytułów (od dwóch analiz), menu kontekstowe wyników
  w `client/main/resultspanel.ts` i spis w
  `workflows.ts` używają tej samej operacji `Instance.moveAnalysis`.
- `AnalysisRequest.MOVE` przenosi wynik na pozycję liczoną od 1 wśród analiz.
  Serwer w `analyses/analyses.py` zachowuje nagłówek i wagi, przenosi
  adnotacje z analizą i zwraca kolejność identyfikatorów. Bez ponownego
  uruchamiania obliczeń. Zapis i odczyt OMV sprawdza `test_instance.py`.
- Po zmianie protokołu trzeba przebudować klienta i serwer razem.

### Zadanie 41 — Kopiowanie i eksport wykresu bez tła (1.6.0)
- `copyTransparent` („Kopiuj bez tła”) w menu elementów Image i Svg
  (`client/resultsview/element.ts`); `resultspanel.ts` przekazuje
  `transparent` do `exportElem` (`client/common/utils/formatio.ts`), które
  pomija wtedy białe tło w PNG i SVG. Zwykłe Kopiuj bez zmian.
- Kopiuj, Kopiuj bez tła, Eksportuj i Eksportuj bez tła to rząd ikon
  (`splitType: 'icons'` w `contextmenus.ts`), dla oszczędności miejsca.
  Ustaw rozmiar i Dodaj notatkę zostają tekstem.
- Silnik rysuje na przezroczystym tle, więc motyw nie może malować własnego:
  w `jmvcore/R/themes.R` wariant `jasny` ma `bg` i `ground` równe `NA`
  (`panel` zostaje biały, bo analizy wypełniają nim puste punkty).
- Świadomie bez zmian: motyw ciemny zachowuje tło (jasne napisy bez niego
  znikają na białej stronie), zwykły eksport ma białe tło.
- `exportTransparent` („Eksportuj bez tła…”): dla Image klient dopisuje do
  adresu segment `?transparent`, a `Analysis$.savePart` (jmvcore) zdejmuje go
  i woła `Image$saveAs(transparent=TRUE)`. Dzięki temu serwer, silnik
  i protokół są bez zmian. Element Svg zapisuje klient, jak przy zwykłym
  eksporcie.

### Zadanie 42 — Karty dokumentów na pasku tytułowym (zrobione w 1.6.0)

Numer 42 w gałęzi lab/tauri oznacza inne zadanie. Wzorcem zachowania
i wyglądu był przykład `tabs` z Lab (commit 03566a92); Tauri nie wchodzi
do latest.

- Pliki: `electron/app/tabs/` (`manager.js` rejestr dokumentów i okien,
  `closeplan.js` kolejka decyzji przy zamykaniu, `logic.js` reguły wspólne
  dla paska i procesu głównego, `bar.*` strona paska, `strings.js` napisy
  pl/en), `electron/app/{main,preload}.js`, w kliencie `main.ts`, `host.ts`,
  `backstage.ts`, `dataset.ts`, `splitpanel.ts`. Bez zmian w `server/`
  i `engine/`.
- Mechanizm: dokument to osobny `WebContentsView`. Przełączenie zmienia
  widoczność, a przeniesienie przekazuje ten sam widok przez
  `contentView.addChildView()` okna docelowego. Strona nie jest przeładowywana.
  Przenoszenie widoku między oknami obsługuje Electron 43.4.1 z obu paczek.
- Okno dokumentu ustala wyłącznie `TabManager.windowOf()`.
  `BrowserWindow.fromWebContents` nie dotyczy już dokumentów.
- Nieaktywne karty czekają poza obszarem okna w swoim rozmiarze. Ukryty
  widok zachowuje obszary `app-region: drag` (wniosek z kodu Electrona,
  niesprawdzony osobną próbą), a zmiana rozmiaru przesuwałaby podział danych
  i wyników.
- Pasek jest stroną z pliku, bez dostępu do dokumentów. Zastępuje pasek
  systemowy na macOS i nagłówek klienta na Windows (klasa `body.windows`
  nie jest nadawana, gdy `host.hasTabBar`).
- Zamykanie: `ClosePlan` pyta kolejno i niczego nie zamyka, dopóki wszystkie
  dokumenty z zakresu nie są czyste, zapisane albo odrzucone. Po każdej
  decyzji czyta stan wszystkich od nowa. Zapis potwierdza klient: pobranie
  pliku oraz zmiana w trakcie zapisu (`DataSetModel.editCount`) nie są zapisem.
- Karta, której proces nie odpowiada, wymaga osobnego potwierdzenia
  w oknie systemowym. Prototyp nie pozwalał jej zamknąć.
- Otwieranie: z menu Plik w tym samym oknie, plik z systemu lub drugiej
  instancji w ostatnio używanym oknie, ponowne uruchomienie programu bez pliku
  w nowym oknie. `host.openWindow` czeka na wczytanie karty, więc błąd trafia
  do dokumentu źródłowego, a fałszywy alarm z Lab nie ma skąd powstać.
  Kilka plików otwartych naraz przed startem serwera otwiera się w kartach
  (wcześniej tylko ostatni).
- Skróty: ⌘W karta, ⇧⌘W okno, ⌘Q program, Ctrl+F4 karta, Alt+F4 okno,
  Ctrl+Tab i Ctrl+Shift+Tab przełączają karty.
- Podział dane/wyniki (decyzja właściciela 2026-12-22): przy zmianie szerokości
  okna wyniki zachowują stały udział, w każdym systemie i skórce, także
  w przeglądarce. jamovi trzyma szerokość danych w pikselach. Udział ustala
  przeciągnięcie granicy (`SplitPanel._resultsShare`), więc nie zmienia go
  zwężenie poniżej 850 px ani przeniesienie karty. Przy otwartych opcjach
  w wąskim oknie wyniki ustępują miejsca opcjom, a potem wracają.
  Zastąpiło to `keepSplit()`, które działało tylko na Windows.
- Przeglądarka i Docker: bez zmian, każdy dokument w karcie przeglądarki.
  Własny pasek z `iframe` nie dałby przenoszenia między oknami, bo ramka
  wstawiona do innego dokumentu ładuje się od nowa. Karty przeglądarki można
  odłączać i łączyć, a robi to sama przeglądarka.
- Testy: `node --test electron/tests/*.test.js` (reguły i rejestr na atrapie
  Electrona). Próba natywna: `packaging/tests/test-karty.command`, opis
  i kroki dla Windows w `packaging/tests/karty/instrukcja.md`.
- Wynik na macOS arm64, Electron 43.4.1, 2026-12-22, commit a4ae5517: 40 OK,
  0 błędów, w tym 40 przeniesień i 82/82 kontrole ciągłości dokumentu.
  Położenie wskaźnika było podstawione, więc przeciąganie prawdziwą myszą,
  przyciski okna i drugi monitor zostają do prób ręcznych.
- Włączone do main dla 1.6.0 decyzją właściciela 2026-12-22, przed próbami
  ręcznymi.
- Windows x64, skala 150%, cztery próby 2026-12-22: przeniesienia 82/82, stan po
  powrocie karty zgodny. Nowe okno rosło o 2–3 jednostki przez zaokrąglenie
  systemu; `TabManager._matchSize()` mierzy różnicę i ją odejmuje. Ostatnia
  próba (commit 1765ed9d): 0 błędów według właściciela. Próby ręczne na d035c267,
  w tym stała proporcja podziału: zaliczone według właściciela.
- macOS, commit d035c267: 43 OK i 1 błąd, przeniesienia 82/82, próby ręczne
  zaliczone według właściciela. Błąd był w samym teście: mierzył proporcję
  podziału przy otwartej karcie opcji, gdy w wąskim oknie wyniki celowo jej
  ustępują. Test zamyka teraz opcje przed pomiarem (niepowtórzony natywnie).
- Próba wykryła, że edycja komórki przerwana utratą fokusu (np. zamykaniem
  karty) zapisywała się dwa razy i wymagała dwóch cofnięć.
  `TableView._endEditing()` zwraca teraz trwającą obietnicę. Dotyczy też
  przeglądarki.
- Pasek ma `focusOnNavigation: false`. Bez tego po wczytaniu w nowym oknie
  przejmował fokus klawiatury od dokumentu.

### Zadanie 43 — Analizy między blokami tekstu (1.6.0)
- Prośba użytkownika z 2026-12-23: analizy między punktami wklejonej listy, ale
  mechanizm niezwiązany z listą, tylko z blokami tekstu.
- `client/main/flow.ts` traktuje raport jako jeden ciąg analiz i bloków. Tekst nadal
  leży w adnotacjach (nagłówek i pole po każdej analizie), bez zmian w serwerze
  i formacie `.omv`. Bloki wyróżnia format akapitu `los-block`
  (`client/common/textblocks.ts`); nie zmieniać nazwy, bo jest zapisana w plikach.
- Akapity bez oznaczenia bezpośrednio pod analizą to jej komentarz i przesuwają się
  z nią. Nieoznaczone akapity pod blokiem należą do bloku.
- Wszystkie zmiany układu idą przez `Instance.arrange` (kolejka): najpierw
  `AnalysisRequest.MOVE`, potem teksty adnotacji. Jeśli trwa pisanie w wynikach,
  operacja czeka na zapis pola, żeby nie zdublować ani nie zgubić tekstu.
- „Dodaj analizę poniżej” ustawia `insertBelow` dla jednej następnej analizy. Trafia
  ona na miejsce, gdy serwer utworzy jej adnotację. Bez wyboru analiza jest na końcu.
- Podział listy zamienia numery na tekst, bo numeracja zaczynałaby się od nowa.
- Lab ma osobny serwer: po przeniesieniu sprawdzić tam obsługę `MOVE`.

### Zadanie 44 — Źródła zbioru znikają z bibliografii (1.6.0)
- Zauważone 2026-12-25: po zapisaniu Pingwinów z Biblioteki jako `.omv`
  i ponownym otwarciu brakowało w bibliografii źródeł zbioru.
- Przyczyna: `findDataset` (`client/main/datasetdocs.ts`) rozpoznawał zbiór po
  ścieżce z Biblioteki, a w jDane także po tytule. Zapisany plik ma własne.
- Teraz własny plik jest rozpoznawany po nazwach zmiennych z chwili importu
  (`importName`, zapisane w .omv, odporne na zmianę nazwy w arkuszu). Format .omv
  i serwer bez zmian, więc działa to też dla plików zapisanych wcześniej.
- Warunek: są wszystkie opisane zmienne (co najmniej 3) albo co najmniej 6
  i 75% z nich. Przy remisie zbiorów nie dodajemy źródeł, bo błędne cytowanie
  jest gorsze niż brak. Pod uwagę brane są tylko zbiory, które mają źródła.
- W takim pliku działa też „O zbiorze”, ale nagłówek danych pokazuje nazwę
  pliku, nie zbioru (`ownFile`). Test: `client/main/tests/datasetdocs.test.ts`.

### Zadanie 45 — Ucięta etykieta osi na histogramie (1.6.0)
- Zauważone 2026-12-25: histogram masy ciała według gatunku (Pingwiny) miał
  uciętą ostatnią etykietę osi, „6500”.
- Przyczyna: motywy LOS-stat miały z prawej margines 8 pt, a połowa etykiety
  przy krawędzi osi wystaje bardziej. Dotyczyło to wykresów bez legendy po prawej,
  we wszystkich modułach.
- Prawy margines w `jmvcore/R/themes.R` to teraz 1,5 rozmiaru pisma: mieści
  5 cyfr nawet na samej krawędzi. Test: `test-themes.R`; jmvcore 28.3.8.

### Zadanie 46 — Rozmiar obrazów wklejonych do tekstu
- Prośba Maćka 2026-12-25: zrzuty wklejane do wyników były przycinane, bez
  możliwości zmiany rozmiaru.
- Pliki: `client/resultsview/annotation.ts` (`ImageResizer`), `annotation.css`,
  `main.ts`, `test/resize.test.ts`. Format .omv bez zmian.
- Obraz szerszy od tekstu jest zmniejszany w CSS (`max-width: 100%`), także
  w starszych plikach. Mniejszych nie powiększamy, żeby się nie rozmywały.
- Kliknięcie obrazu pokazuje uchwyt w rogu. W treści zapisywana jest tylko
  szerokość (atrybut `width` Quilla), więc proporcje są zawsze zachowane.
  Obraz z zapisaną szerokością może być szerszy od tekstu (do 2000 px, prośba
  Maćka 2026-12-25); ramka wyników rozszerza się wtedy jak przy szerokim wykresie
  (`_reallyNotifyResize` w `main.ts`). Szerokość większa od tekstu, przyniesiona
  ze schowka, jest pomijana, więc po wytnij–wklej taki obraz wraca do dopasowania.
  Dwukrotne kliknięcie uchwytu usuwa ją, Ctrl+strzałki zmieniają ją o 10 px.
- Eksport i kopiowanie (decyzja Maćka 2026-12-25): `hydrate.ts` przenosi obraz jako
  `ITextChunk.image`, a `measureTextImages` przed zapisem ustala rozmiar i zamienia
  nietypowe formaty na PNG. W Wordzie i ODT przelicznik jest taki jak dla wykresów,
  a obraz szerszy od strony jest do niej zmniejszany.
- PDF drukuje powłoka programu (Electron lub Tauri w Lab). W przeglądarce nikt nie
  odpowiadał na żądanie serwera i eksport czekał bez końca, także bez obrazów.
  `printsToPdf` w `client/main/host.ts` pokazuje tam komunikat zamiast czekać.
- LaTeX (zmiana serwera na polecenie Maćka 2026-12-25): klient wpisuje dane obrazu
  w `\includegraphics`, a `server/jamovi/server/utils/latexify.py` zapisuje je
  w paczce jako `image_N.png` lub `.jpg`. Test: `server/jamovi/tests/test_latexify.py`.
  W Lab plik ten dołącza `lab/prepare_shared.py` (Lab 53).
- Markdown (schowek jako zwykły tekst) ma w miejscu obrazu napis `[Image]`.

### Zadanie 47 — jSpace: autokorelacja przestrzenna i prawdziwe dane (jSpace 0.4.0)
Decyzja Maćka z 2026-12-26.
- `jSpace::autokorelacja` (`R/autokorelacja.b.R`, `R/przestrzen.R`): I Morana
  z testem permutacyjnym, wykres Morana, wariogram empiryczny; ze zmiennymi
  wyjaśniającymi także dla reszt. Czysty R, bez spdep i gstat. Własne szukanie
  sąsiadów, bo `terra::nearby` dla 32 000 komórek trwa ok. 90 s, a własne 0,1 s.
  Duże dane: wariogram z 2000 wylosowanych punktów, wykres Morana z 5000.
- Dane: `ndvi_*` z Sentinel-2 (S2A_33UXS_20260814_1_L2A, komórki 150 m, UTM 33N),
  `stacje_pomiarowe.csv` z GHCN-Monthly v4 (te same nazwy plików), nowy
  `stacje_imgw.csv`. Regulamin IMGW-PIB wymaga dwóch zdań o źródle
  i przetworzeniu danych; są w polu `source` w `0000.yaml` i muszą tam zostać.
- `satclassify`: tabela „Trafność” (Wilson, najczęstsza klasa) i opcja
  `walidacja`. Losowania do walidacji są po podziale głównym, więc nie zmieniają
  dotychczasowych wyników.
- `jSpace::satgroups` ukryte w `JUPWR_HIDDEN_ANALYSES`; kod zostaje dla starych `.omv`.
- Świadomie pominięte: dopasowanie modelu wariogramu, kriging, LISA, kalkulator
  przelotów. Możliwe później: własny GeoTIFF, zapis trasy orbity do arkusza.
- Testy: `packaging/scripts/test-jspace.sh`.

## Zadania techniczne

### Zadanie techniczne 8: Niezawodność obsługi analiz po merge 28.17
- Pliki: `server/jamovi/server/{clientconnection,engine,enginemanager,scheduler,pool,session,server}.py`,
  `server/jamovi/server/analyses/`, `server/jamovi/tests/test_analysis_lifecycle.py`,
  `docker-compose.yaml`, `docker/jamovi-Dockerfile`.
- Żądania WebSocket i eksporty kończą się wynikiem, błędem albo anulowaniem;
  stara analiza nie nadpisuje statusu swojego nowszego żądania.
- Start, restart i zamknięcie czekają na zadania silników; awaria i timeout
  pozwalają odbudować proces R, a zamknięcie nie pozostawia procesów i wątków.
- Testy automatyczne obejmują także prawdziwy proces C++/R w Dockerze oraz
  nieudane odtwarzanie stanu i usunięcie analizy podczas eksportu.

### Zadanie techniczne 9: Instalacja modułów przez przeciąganie
- Pliki: `client/main/store/pagesideload.ts`,
  `client/main/store/tests/pagesideload.test.ts`.
- Upuszczenie pliku w panelu instalacji modułów w Electronie uruchamia ten sam
  instalator co wybór pliku strzałką i zatrzymuje otwieranie go jako danych.
- Kilka plików jest instalowanych kolejno; błąd pozostawia panel otwarty,
  a udana instalacja zamyka go i pokazuje powiadomienie.

### Zadanie techniczne 10: Bezpieczna instalacja i aktualizacja modułów
- Pliki: `server/jamovi/server/modules/modules.py`,
  `server/jamovi/tests/test_module_installation.py`.
- Rozpakowanie i walidacja struktury archiwum, metadanych, obecności deklarowanego
  kodu R/danych i zgodności R/jamovi poprzedzają podmianę katalogu. Instalacje i odinstalowania są serializowane.
- Poprzednia wersja jest zachowywana do odświeżenia rejestru; błąd lub anulowanie
  przywraca jej pliki i metadane. Gdy system uniemożliwi przywrócenie lub usunięcie
  kopii zapasowej, kopia pozostaje w ukrytym katalogu `.install-*/previous`.

### Zadanie techniczne 11: Kolejki i kontrola obciążenia
- Pliki: `server/jamovi/server/{clientconnection,engine,session}.py`,
  `server/jamovi/server/utils/{websocketqueue,conf}.py`,
  `server/jamovi/tests/test_backpressure.py`, `packaging/BACKEND.md`.
- Jedna ograniczona kolejka wysyłania na połączenie, scalanie postępu oraz
  bezpieczne rozłączenie przeciążonego klienta. Liczba R konfigurowalna;
  anulowanie zwalnia zajęty proces i umożliwia następne obliczenia.

### Zadanie techniczne 12: Zapis i odzyskiwanie dokumentów
- Pliki: `server/jamovi/server/formatio/{__init__,omv}.py`,
  `server/jamovi/server/{instance,session}.py`, `docker-compose.yaml`,
  `server/jamovi/tests/test_document_recovery.py`, `packaging/BACKEND.md`.
- Unikalny plik tymczasowy, synchronizacja i atomowa podmiana dokumentu;
  anulowanie nie zwalnia danych, dopóki wątek zapisujący ich używa.
- Nieudany zapis na plik „tylko do odczytu” usuwa plik tymczasowy także na
  Windows, a błąd sprzątania trafia do logu i nie zastępuje przyczyny błędu
  zapisu (2026-12-22, zgoda właściciela na zmianę w `server/`).
- Zapis nie czeka na trwające obliczenia. Niedokończona analiza dostaje w `.omv`
  status `INITED` i przelicza się po otwarciu (`Analysis.unfinished`), bo
  wcześniej stary albo pusty wynik wyglądał na gotowy. Otwarcie nie oznacza
  dokumentu jako zmienionego. Analizy z dowolnym kodem nie uruchamiają się same
  (2026-12-22, zgoda właściciela; `test_save_unfinished_analysis.py`).
- Kopie zmienionych i nowych dokumentów domyślnie co 5 minut oraz przy kończeniu
  sesji, oddzielne od zwykłego zapisu, dostępne przez `{{Recovery}}`.
- Wolumen `jupwr-recovery` przechowuje kopie Dockera; nie umieszczaj w nim danych
  testowych ani nie usuwaj kopii użytkownika podczas testów. Usługa `test`
  korzysta z osobnego katalogu `/tmp/jupwr-test-recovery`.

### Zadanie techniczne 13: Potwierdzenie usunięcia wszystkich wyników
- Pliki: `client/main/resultspanel.ts`, `client/main/utils/confirmdeleteall.ts`,
  `client/main/utils/tests/confirmdeleteall.test.ts`, `i18n/src/pl.po`.
- „Wszystko → Usuń” ostrzega o nieodwracalnym usunięciu analiz, wyników,
  uwag i kolumn wynikowych; anulowanie pozostawia także bieżące zaznaczenie.
- Electron: domyślny przycisk i Escape anulują; w przeglądarce natywne
  potwierdzenie. Usuwanie pojedynczej analizy zachowuje dotychczasowe zachowanie.

### Zadanie techniczne 14: Wybór interwału odzyskiwania w preferencjach
- Pliki: `client/main/ribbon/appmenu.ts`, `client/main/settings.ts`,
  `server/jamovi/server/{session,instance}.py`, testy preferencji w kliencie
  i `server/jamovi/tests/test_recovery_preferences.py`.
- „Dokumenty → Kopie odzyskiwania”: wyłączone, 1, 2, 5, 10, 15 minut,
  domyślnie 5 minut. Ustawienie `recoveryInterval` jest zapisywane w profilu
  i działa od razu; zmienna środowiskowa wyznacza domyślną wartość nowego profilu.

### Zadanie techniczne 15: Odpowiedzi JSON Lines dzielone przez sieć
- Pliki: `client/main/utils/jsonlines.ts`,
  `client/main/utils/tests/jsonlines.test.ts`.
- Buforuj niepełne linie i dekoduj UTF-8 strumieniowo; zwracaj ostatni poprawny
  komunikat dopiero po poprawnym końcu odpowiedzi. Błędny/ucięty JSON i UTF-8
  zgłaszają błąd, a reader jest zwalniany również przy niepowodzeniu.

### Zadanie techniczne 16: Ochrona danych przy nieudanym odczycie importu
- Pliki: `server/jamovi/server/{instance,datasetmodel}.py`,
  `server/jamovi/tests/test_safe_import.py`, `packaging/tests/manual/import-*`.
- Najpierw odczytaj wszystkie źródła do niezależnych buforów i sprawdź łączną
  liczbę wierszy. Dopiero potem zastępuj dane i czyść historię cofania.
- Odczyt kolejnego pliku nie zamyka poprzedniego bufora przed kopiowaniem;
  anulowanie czeka na wątek czytający, zanim zamknie bufory i usunie pliki.

### Zadanie techniczne 17 — zamykanie serwera na macOS i Windows

Po ⌘Q w LOS-stat 1.6.0 liczba silników pozostała o cztery wyższa niż przed
startem. Electron zamyka stdin serwera. Python nasłuchuje końca strumienia
tylko z flagą `--stdin-slave`. W latest oba skrypty zapisujące env.conf
(`packaging/scripts/macos/50-assemble-app.sh` i `55-relocate.sh`) przekazują
tę flagę. `packaging/scripts/release-check.sh` kontroluje oba polecenia
oraz JAMOVI_SERVER_CMD w `packaging/scripts/windows/build.ps1` (LF i CRLF),
również w trybie `--metadata-only`.
Test natywny macOS po przebudowie latest przeszedł w 5/5 cykli.
Po 20 s od zakończenia Electrona w każdym cyklu zniknęły PID serwera
i wszystkich czterech silników. Liczba silników wracała z 5 do 1.
Istniejąca sesja jUPWR pozostała bez zmian.

### Zadanie techniczne 18: Duże wyniki analiz i zbędne rysowanie wykresów
- Pliki: `server/jamovi/server/engine.py`,
  `server/jamovi/tests/test_analysis_lifecycle.py`,
  `{jANOVA,jEksplor,jTestyT}/jamovi/*.r.yaml`,
  `{jANOVA,jEksplor,jTestyT}/tests/testthat/test-cache.R`.
- nanomsg odrzuca komunikat większy niż `RCVMAXSIZE` bez błędu po żadnej
  stronie, dlatego limit gniazda jest wyłączony, a rozmiar sprawdza serwer
  (`MAX_RESULTS_SIZE`, 64 MB). Za duży wynik końcowy kończy analizę błędem,
  za duży wynik częściowy jest pomijany. Silnik R działa dalej bez restartu.
- Tablica wykresów potrzebuje `clearWith` także w `template`: bez niego Image
  ma domyślnie `*` i jest rysowany po każdej zmianie. Lista zawiera tylko to,
  od czego zależy stan wykresu i funkcja rysująca. Nową opcję wpływającą na
  wykres trzeba do niej dopisać, inaczej zostanie nieaktualny obraz.
- Świadomie bez zmian: jperm i wykresy bootstrapu w jCI. Przy ziarnie 0 każde
  przeliczenie losuje nową próbę, więc wykres musi powstać razem z tabelą.
  jRol jest zamrożony.

### Zadanie techniczne 19: Klawisze naciśnięte podczas zapisu komórki
- Pliki: `client/main/tableview.ts`, `client/main/utils/typeahead.ts`,
  `client/main/utils/tests/typeahead.test.ts`, `client/main/main.ts`.
- Zatwierdzenie komórki czeka na odpowiedź serwera, a potem przesuwa kursor
  i czyści pole. Klawisze z tego czasu są wstrzymywane (`TypeAhead`)
  i obsługiwane po przesunięciu kursora. Kolejność zapisów, cofanie
  i komunikaty o błędnych wartościach zostają bez zmian.
- Świadomie nie zapisujemy z wyprzedzeniem w oknie: odrzucona wartość musiałaby
  wracać do komórki, z której kursor już wyszedł.
- Po odrzuceniu wartości wstrzymane klawisze przepadają, bo były przeznaczone
  dla dalszych komórek. Skróty z Ctrl/⌘/Alt i metody wprowadzania (IME) działają
  jak dotąd; litery z AltGr są tekstem.
- Przed zamknięciem dokumentu `finishEditing()` zapisuje także komórki
  rozpoczęte wstrzymanymi klawiszami.

### Zadanie techniczne 20: Silniki R na żądanie, puste notatki i późne ładowanie numpy
- Pliki: `server/jamovi/server/enginemanager.py`, `server/jamovi/server/compute/functions.py`,
  `client/main/resultspanel.ts`, `server/jamovi/tests/test_analysis_lifecycle.py`.
  Zmiany pochodzą z LOS-stat Lab; części zależnej od Tauri nie przeniesiono.
- `EngineManager.start()` uruchamia tylko silnik 0. Pozostałe są w `_deferred`
  i startują przy pierwszej analizie, która na nie trafi. Po 30 s bez pracy
  `_trim_idle` je zatrzymuje; silnik 0 działa zawsze. Nowa analiza czeka
  na koniec zatrzymywania. Ponowne uruchomienie silników (np. po instalacji
  modułu) pomija te, które nie działają; tym różni się od wersji z Lab.
- Pusta notatka bez tytułu i opcji ma pojemnik o wysokości 24 px bez ramki.
  Ramka powstaje przy najechaniu, fokusie, kliknięciu, w trybie edycji
  i przed eksportem. Notatka wczytana w trybie edycji ma 26 px zamiast 24,
  bo edytor w tym trybie jest wyższy; dotąd jego dół był przycinany.
- Wyniki poza ekranem mają `content-visibility: auto`.
- `numpy` i `scipy` ładują się przy pierwszym użyciu Q1, Q3, RANK
  lub VBOXCOXLAMBDA, a nie na starcie serwera.
- Pomiar w kontenerze Linux (4 rdzenie), przed i po: silniki po starcie
  581 i 158 MB, serwer 139 i 82 MB, start serwera 1,2 i 0,5 s, raport
  z 20 analizami 41 i 21 ramek oraz 590 i 484 MB w przeglądarce. Pierwsze cztery
  analizy naraz: 2,2 i 2,8 s; następne bez różnicy.

### Zadanie techniczne 21: Szybsze pakowanie tabel w jmvcore
- Pliki: `jmvcore/R/wire.R`, `jmvcore/R/column.R`, `jmvcore/R/table.R`,
  `jmvcore/tests/testthat/test-wire.R`; jmvcore 28.3.7.
- Tabela powstawała z osobnego obiektu RProtoBuf na każdą komórkę, a po zmianie
  opcji wyniki pakowane są około pięciu razy. Teraz `Column$asWire()` zapisuje
  bajty wprost w formacie protobuf, a RProtoBuf wczytuje całą tabelę naraz.
- Gdy wartość nie mieści się w obsługiwanych przypadkach, `Table$asProtoBuf()`
  buduje tabelę po staremu, komórka po komórce.
- Numery pól w `wire.R` i `asWire()` są przepisane z `inst/jamovi.proto`. Po zmianie
  `ResultsCell`, `ResultsColumn` lub `ResultsTable` trzeba je poprawić;
  pilnuje tego `test-wire.R`.
- Sprawdzenie: tabele z testów 12 modułów kursu i z 23 analiz jmv mają w obu
  wersjach identyczne bajty.
- Pomiar: jedno pakowanie na Windows 75 i 31 ms (korelacje 10 zmiennych),
  17 i 11 ms (test t). W całym programie w kontenerze Linux zmiana opcji w korelacjach
  trwa 1,7 i 1,4 s, a w teście t bez różnicy.
- Zysk jest niewielki, a jmvcore bardziej odbiega od jamovi. Mimo to Maciek
  zdecydował o dołączeniu.

### Zadanie techniczne 22: Kliknięcie pustej notatki ginęło
- Objaw: po kliknięciu pustego miejsca pod analizą notatka się otwierała, ale nie
  przyjmowała tekstu, a widok potrafił przeskoczyć.
- Przyczyna 1: puste notatki wczytują edytor dopiero przy użyciu (zadanie
  techniczne 20). Kliknięcie docierało do ramki o zerowej wysokości,
  `elementFromPoint` zwracało `null` i kliknięcie przepadało z błędem.
- Przyczyna 2: Chromium 159 nie pozwala ramce z innego adresu samej przejąć
  fokusu. Ramki wyników mają teraz `allow: focus-without-user-activation`.
- Teraz `_noteReady` w `resultspanel.ts` czeka, aż notatka zostanie narysowana,
  a `resultsview/main.ts` kieruje kliknięcie w dowolne miejsce notatki do pola
  tekstu. Podwójne kliknięcie nie odznacza notatki.
- Notatka traci fokus, gdy w tej samej chwili powstaje nowa analiza, bo program
  ją zaznacza i do niej przewija. Zostawione bez zmian.

### Zadanie techniczne 23: Pusty arkusz po powiększeniu okna
- Objaw: w wąskim oknie widać tylko opcje i wyniki, a po powiększeniu okna miejsce
  arkusza jest puste, dopóki nie przesunie się separatora.
- Przyczyna: `checkDockConditions` w `splitpanel.ts` ustawia panelowi węższemu niż
  40 px `opacity: 0`. Po zmianie rozmiaru okna `_applyShare` przywracało arkuszowi
  szerokość, ale nie widoczność.
- Teraz widoczność obu skrajnych paneli ustala `_updateOpacity`, wywoływane także
  po zmianie rozmiaru okna i po każdym podziale szerokości.
- Test: `client/main/tests/splitpanel.test.ts`.

## LOS-stat Lab

Zadania Lab mają własną numerację z przedrostkiem „Lab”, bo numery 41 i 42
są w wydaniu 1.6.0 zajęte przez inne zadania.

### Zadanie Lab 41 — LOS-stat Lab w Tauri

W worktree jamovi-upwr-lab skrypt lab/start.command uruchamia okno Tauri 2
z lab/tauri.conf.json na serwerze latest (localhost:41337). Wymaga Rust
i działającego kontenera jamovi z obrazem wskazanym w Compose.
Lab ma osobny identyfikator i nie udostępnia stronie poleceń natywnych.
Dokumenty i odzyskiwanie pozostają wspólne z Dockerem latest.
Do sprawdzenia na macOS pozostają kompilacja, arkusz, panel opcji i wyniki.

Aktualizacja Lab 41 — macOS. Domyślne lab/start.command i cargo run uruchamiają
Python z /Applications/LOS-stat.app 1.6.0 przez src/native.rs, na portach
przydzielonych przez system. Zamknięcie Lab zamyka stdin serwera.
Ustawienia sesji są tymczasowe, odzyskiwanie ma osobny katalog,
moduły użytkownika pozostają wspólne. Poprzedni tryb obsługuje
lab/docker.command lub cargo run -- --docker. Do testu poza piaskownicą
pozostaje połączenie z silnikiem i analiza w oknie WebKit.

Test macOS potwierdził uruchomienie bez Dockera. W lab/src/startup.js
przyciski zastępcze WebKit we wstążce kart A mają box-sizing: border-box,
aby padding mieścił się w wysokości 24 px. Sprawdzić oba rzędy w Edytuj,
Dane i Zmienne po ponownym uruchomieniu.

Lab wybiera podczas kompilacji arkusz lab/src/styles/webkit.css dla macOS
lub webview2.css dla Windows. W WebKit małe przyciski tekstowe w Edytuj
centrują SVG bez ujemnego marginesu. WebView2 zachowuje style klienta.

### Zadanie Lab 42 — przenoszenie dokumentu w Lab

lab/transfer.command uruchamia na macOS osobny przykład Cargo z tauri/unstable
i serwerem localhost:41337. Dwa nowe arkusze, jeden widok przenoszony
40 razy między oknami, drugi kontrolny. lab/examples/transfer.rs i transfer.js
sprawdzają obiekt arkusza, model, połączenie, identyfikator, stan edycji,
historię i odczyt A1 z serwera, na końcu cofnięcie i ponowienie.
Oczekiwany wynik PASS 40. To próba reparent, bez gestów i paska kart.
Kompilacja macOS działa. Sesja agenta bez dostępu do GUI, wynik otwarty.

Wynik zadania Lab 42 na macOS z serwerem Docker: PASS 40, 82 kontrole OK.

### Zadanie Lab 43 — prototyp kart Lab na macOS

lab/tabs.command uruchamia osobny przykład Cargo (tauri/unstable) z trzema
pustymi dokumentami na localhost:41337. lab/examples/tabs.html obsługuje
pasek, a lab/examples/tabs.rs zarządza oknami i przenosi WebView przez
reparent. Kliknięcie wybiera kartę, przeciąganie wzdłuż paska zmienia
kolejność, poza paskiem odłącza kartę z grupy, na pasek innego okna
przenosi do tej grupy. Puste okno znika. Plus dodaje arkusz.
Krzyżyk i zamknięcie okna proszą o odrzucenie aktywnej karty.
Tylko dane testowe. Zakończenie aplikacji nie sprawdza zapisu dokumentów.
Test ręczny: wpisać odmienne wartości w A1, przełączyć karty, odłączyć,
połączyć przez upuszczenie na widocznym pasku, sprawdzić A1 i cofanie.
Do sprawdzenia w sesji graficznej także otwieranie plików i różne monitory.

### Zadanie Lab 44 — karty dokumentów na pasku tytułowym Lab

W lab/tabs.command działa przykład Cargo tabs. lab/examples/tabs.rs używa
nakładki na macOS (28 punktów) i własnych kontrolek na Windows (32 jednostki
logiczne). lab/examples/sheet-state.js przekazuje przez tytuł nazwę, stan
edycji i motyw dokumentu. lab/examples/tabs.html numeruje dokumenty według
kolejności w oknie. Gdy po odliczeniu przycisków i miejsca do chwytania
okna zostaje mniej niż 145 px na kartę, rozwinięta pozostaje tylko aktywna.
Przy przepełnieniu pasek przewija się w poziomie. Miejsce upuszczenia
wyznaczają pozycje kart w oknie docelowym. Raport target/tabs.* zawiera
tryb, motyw, rozmiary, liczby kart oraz identyfikatory przeniesień.

Testy Rust i kompilacja macOS oraz symulacja DOM dla pięciu motywów
przeszły. Do weryfikacji graficznej na macOS i Windows pozostają przyciski,
chwytanie okna, wysokość arkusza, zmiana szerokości i motywu oraz przesuwanie
kart między oknami o różnych szerokościach. Testować na danych roboczych.
Zakończenie aplikacji nadal nie chroni wszystkich niezapisanych zmian.

Zadanie Lab 44 — otwarcie dokumentu w karcie powodowało fałszywy alarm
o zablokowanym oknie. Po udanym dodaniu karty tabs.rs potwierdza adres
w źródłowym WebView. sheet-state.js zamyka tylko odpowiadający mu alert
bez oczekującego Future. Sprawdzić powrót do karty źródłowej po otwarciu.

### Zadanie Lab 45 — niezapisane zmiany przy zamykaniu w Lab

lab/examples/tabs.rs oraz tabs/close.rs obsługują zamykanie karty, okna
i polecenie Zakończ w menu aplikacji macOS. W lab/examples/tabs.html krzyżyk
karty dotyczy jednego dokumentu, kontrolka okna wszystkich jego kart.
tabs/close-sheet.js odczytuje stan arkusza i wywołuje zapis klienta przez
model #backstage. Zapisz dotyczy bieżącej karty. Zapisz wszystkie pojawia się
od dwóch dokumentów do rozpatrzenia i zapisuje po kolei pozostałe zmienione
dokumenty w zakresie polecenia. Odrzuć dotyczy jednej karty. Anuluj wycofuje
zamknięcie, także poprzednie decyzje o odrzuceniu, ale nie cofa zapisu na dysk.
Przy braku ścieżki wymagany jest wybór miejsca zapisu. Niepotwierdzone
pobranie pliku nie pozwala zamknąć karty przez zapis.

Testy lab/tests/close_tabs.rs symulują decyzje i odpowiedzi WebView.
Test ręczny z dwiema zmienionymi kartami i drugim oknem: Odrzuć, Anuluj,
sprawdzić zawartość obu. Następnie Zapisz wszystkie, wybrać dwa różne pliki
.omv przez Ten komputer, otworzyć ponownie i sprawdzić dane. Drugie okno
ma pozostać otwarte. Osobno sprawdzić anulowanie Zapisz jako i ⌘Q.

### Zadanie Lab 46 — przekazanie kart Lab do testu Windows WebView2

Stan macOS po zadaniach Lab 41–45. Test transfer zakończył się PASS 40.
Użytkownik potwierdził odłączanie i ponowne łączenie karty z analizami,
zachowanie wyników, zniknięcie fałszywego alertu, zamykanie okna i skrótem,
zapis pojedynczy i zbiorczy, odrzucanie kolejnych zmian i oba warianty
anulowania. W logach tryb Papier przełączał się przy 5/6 kartach na szerokości
1080. Pełny przegląd wizualny pięciu motywów pozostaje otwarty.

Instrukcja lab/WINDOWS.md zastępuje dla tego testu wcześniejszy ZIP.
lab/tauri.conf.json używa platform/app-icon.ico z repozytorium. Przykłady
transfer i tabs dobierają styl WebView2 na Windows. Zweryfikować na PC
kompilację, transfer i rzeczywiste zachowanie okien oraz zapisu. Pomiary
wydajności, instalator i modyfikacje kanałów wydań pozostają poza zakresem.

### Zadanie Lab 47 — połączenie dwóch linii Lab (2026-12-22)

Karty z gałęzi lab/tauri (zadania Lab 42–45) są teraz głównym programem Lab.
Lab uruchamia własny serwer także na Windows. Przykład tabs przeniesiono do
lab/src/tabs.rs i lab/src/tabs/, a adres serwera przekazuje main.rs.
Pliki z wiersza poleceń otwierają się jako karty jednego okna. Usunięto
lab/src/documents.js, które otwierało dokumenty w osobnych oknach.
Tryb --docker nadal korzysta z localhost:41337.

Z linii Windows pozostały wspólny katalog shared, silniki R uruchamiane na
żądanie, puste pola notatek ładowane przy użyciu i odłożone importy numpy
oraz scipy. Test transfer domyślnie używa własnego serwera Lab.

Windows x64, 2026-12-22. Testy Rust 10/10, test_shared.py 4/4, PASS 40
i 82 kontrole. Sterowany automatycznie program otworzył dwa pliki ze startu
i trzeci z karty, zapisał dokument i zamknął kartę po pytaniu o zmiany.
Po wyjściu nie zostały procesy Pythona ani silnika. Zmiana danych
przeliczyła analizy. Próba puli z prawdziwymi procesami jamovi-engine
i zastępczymi obliczeniami dała 1 silnik po starcie, 4 przy czterech
analizach naraz, 1 po bezczynności i 0 po zamknięciu.

Użytkownik potwierdził ręcznie przeciąganie kart, zamykanie z zapisem
i zmianę rozmiaru okna. Otwarte są monitory o różnym DPI i macOS.

### Zadanie Lab 48 — wydanie 1.6.0 w Lab (2026-12-22)

Do Lab dołączono main 744032bd. Klient, serwer i moduły R pochodzą z tego
wydania. Zostały karty z zadania Lab 47 oraz optymalizacje w resultspanel.ts,
enginemanager.py i compute/functions.py. Proporcję danych i wyników pilnuje
splitpanel.ts z 1.6.0, dlatego z lab/src/tabs/sheet-state.js usunięto
rememberSplit. Karty z zadania 42 działają tylko w Electronie, Lab ma własne.
Katalog runtime powstał z paczki Windows 744032bd, razem z jej silnikiem.

Poprawiono błąd optymalizacji Lab w resultspanel.ts. Druga deklaracja iframe
w obsłudze kliknięcia powodowała, że kliknięcie pola notatki kończyło się
wyjątkiem.

Windows x64: testy klienta 452/452, Rust 10/10, test_shared.py 4/4, transfer
PASS 40 i 82 kontrole, pula silników 1, 4, 1, 0. Na serwerze i kliencie Lab
otwartych w przeglądarce sprawdzono przeliczenie po zmianie danych, notatkę,
eksport wykresu z tłem i bez tła, zapis .omv oraz proporcję paneli po zwężeniu
do 800 i poszerzeniu do 1400 px. Samego okna programu po dołączeniu 1.6.0
nie sprawdzano ręcznie. macOS nie był testowany.

### Zadanie Lab 49 — ustawienia, moduły z pliku i PDF (2026-12-23)

Uzupełniono trzy braki okna Lab względem LOS-stat. Katalog server/ pozostał
bez zmian.

- Ustawienia i ostatnie pliki. lab/src/server.py wskazuje serwerowi osobny
  plik settings.json w folderze pl.upwr.losstat.lab. Lab i LOS-stat nie
  nadpisują sobie ustawień.
- Okna plików. lab/src/tabs/dialogs.js i dialogs.rs pokazują okna systemu
  i oddają klientowi ścieżki (host.opensPaths). Działają przy własnym serwerze
  Lab, tryb --docker ich nie używa. Nie użyto tauri-plugin-dialog, bo
  podmienia window.confirm na wersję asynchroniczną i klient uznałby każde
  pytanie za potwierdzone.
- Moduły .jmo. Okno wyboru pliku działa jak w LOS-stat. Upuszczenie pliku
  otwiera okno wyboru. Katalog modułów użytkownika jest wspólny z LOS-stat.
- PDF. lab/src/pdf.rs odpowiada na żądania convert-to-pdf serwera i drukuje
  wyniki w ukrytym oknie WebView2 na A4. LOS-stat używa domyślnego rozmiaru
  Electrona. Na macOS eksport zwraca czytelny błąd.

Ścieżki od klienta mają ukośniki /, a okno Windows ignoruje taki folder
początkowy bez komunikatu. dialogs.rs przywraca separatory systemu.

Windows x64: testy klienta 454/454, Rust 14/14, test_shared.py 4/4, transfer
PASS 40 i 82 kontrole. Przykład export utworzył PDF z tabelami, wykresami
i polskimi znakami. Okna otwarcia, anulowania i zapisu sprawdzono w programie
testowym. Instalację, odrzucenie złego pliku i usunięcie modułu jRISK oraz
ustawienia po ponownym starcie sprawdzono na serwerze Lab w przeglądarce,
z osobnym katalogiem modułów. Całej ścieżki kliknięć w oknie Lab nie
sprawdzano ręcznie. macOS nie był kompilowany ani testowany.

### Zadanie Lab 50 — instalator Lab dla Windows (2026-12-23)

lab/package_windows.ps1 buduje klienta, Lab i instalator NSIS
(lab/installer.nsi) w packaging/build/dist.

- Instalacja bez uprawnień administratora, domyślnie w
  %LOCALAPPDATA%\Programs\LOS-stat Lab, obok LOS-stat. Wersja Lab pochodzi
  z lab/Cargo.toml. Pliki .omv nie są kojarzone z Lab.
- Instalator i deinstalator nie ruszają działającego programu. Usuwają tylko
  pliki Lab, a ustawienia, kopie odzyskiwania i moduły użytkownika zostają.
- Katalogi __pycache__ są w paczce celowo. Lab nie zapisuje ich sam.
- Program ma statyczne biblioteki C (lab/.cargo/config.toml).
- Działa jedna kopia Lab. Ponowne uruchomienie pokazuje otwarte okno, a podane
  pliki otwiera w nowych kartach. Dwie kopie nadpisywałyby sobie ustawienia.
- Błąd startu i brak WebView2 pokazuje okno z komunikatem.

Windows x64: paczka 531 MB, po instalacji 1,3 GB. W folderze ze spacjami
i polskimi znakami sprawdzono instalację, otwarcie dokumentu, drugą kopię,
obliczenia R, blokadę przy otwartym programie, komunikat o błędzie, ponowną
instalację i usunięcie. Rust 14/14. Instalator nie jest podpisany i nie był
sprawdzany na drugim komputerze.

### Zadanie Lab 51 — zmiany z main po wydaniu 1.6.0 (2026-12-23)

Do Lab dołączono main 87398c5a, w tym zadania techniczne 18–21 i puste pola
zamiast NaN. Pula silników, notatki i późne importy numpy pochodzą teraz
z main, bo tamta wersja jest nowsza. Kod Lab w lab/ pozostał bez zmian poza
usunięciem ostrzeżenia kompilatora na Windows.

Katalog runtime na Windows odświeżono bez pełnej paczki. Skopiowano pliki
serwera, zainstalowano jmvcore 28.3.7 i zbudowano przez jmc moduły jANOVA,
jCzest, jEksplor, jRegr i jTestyT. Sposób opisuje lab/WINDOWS.md. Lab na Macu
dostanie zmiany serwera i modułów dopiero z aplikacją LOS-stat zbudowaną
z tego samego main.

Windows x64: testy klienta 459/459, Rust 15/15, test_shared.py 4/4, transfer
PASS 40 i 82 kontrole, silniki 1, 4, 1, 0, eksport PDF. Okno z dokumentem
zamyka się w 0,5 s. W przeglądarce na serwerze Lab sprawdzono 12 liczb
wpisanych bez przerw oraz puste F, p i wielkości efektu w wierszu błędu ANOVA.
test_analysis_lifecycle.py: 49 testów przeszło, 1 pominięty. Nie przechodzi
test_start_failure_after_spawn_cleans_process, bo podstawia uruchamianie
procesu używane tylko poza Windows. Limitu 64 MB nie sprawdzano na żywo.
Instalator 0.1.0 powstał wcześniej i tych zmian nie ma.

### Zadanie Lab 52 — analizy między blokami tekstu w Lab (2026-12-25)

Do Lab dołączono main 1d2575c7 (zadanie 43). Zmienia się tylko klient.
Serwer Lab ma już przenoszenie analiz (`MOVE`) i pole `analysisOrder`,
dlatego katalogu runtime nie trzeba odświeżać. Wystarczy zbudować klienta,
przygotować shared i skompilować Lab.

Windows x64: testy klienta 473/473, Rust 15/15, test_shared.py 4/4. W oknie
WebView2 na Pingwinach sprawdzono (skryptem przez port debugowania) podział
tekstu na bloki, wstawienie analizy pod blok, strzałki, przeciąganie, zapis
i ponowne otwarcie .omv oraz przeniesienie karty do nowego okna. Nie
sprawdzano systemowego okna zapisu ani przykładu transfer. Na macOS nie budowano.
Zadanie 45 (ucięta etykieta osi) występuje też w Lab.

### Zadanie Lab 53 — obrazy w tekście wyników w Lab (2026-12-25)

Do Lab dołączono main 6a8ac2dc (zadanie 46): dopasowanie i zmianę rozmiaru
obrazów oraz ich eksport. Zapis obrazów w paczce LaTeX wymaga serwera, dlatego
`lab/prepare_shared.py` dołącza do shared także `utils/latexify.py` i pakiet
`utils`. Katalogu runtime nie trzeba odświeżać.

Windows x64 (13db7d41): testy klienta 490/490, Rust 15/15, test_shared.py 5/5.
W oknie WebView2 skryptem sprawdzono dopasowanie obrazu, uchwyt, zapis i ponowne
otwarcie .omv oraz eksport do PDF, HTML, DOCX i LaTeX. Nie sprawdzano wklejania
z systemowego schowka ani okna zapisu. Na macOS nie budowano.
Później dołączono z main poprawkę układu dużych obrazów w LaTeX.

### Zadanie Lab 54 — bibliografia, etykieta osi i pusta notatka w Lab

Do Lab dołączono main 84ddfb29 (zadania 44 i 45, zadanie techniczne 22).
Dwie poprawki są w kliencie. Etykieta osi wymaga jmvcore 28.3.8 w runtime,
którego nie odświeża `prepare_shared.py` (zob. lab/WINDOWS.md).

Windows x64 (9e1c5b6c): jmvcore 28.3.8 w runtime, testy klienta 496/496,
Rust 15/15, test_shared.py 5/5. W oknie Lab sprawdzono źródła Pingwinów po
ponownym otwarciu .omv, etykietę „6500” i pisanie po jednym kliknięciu notatki.
Nie sprawdzano eksportu wykresu ani instalatora. Na macOS nie budowano.

### Zadanie Lab 55 — pusty arkusz po powiększeniu okna w Lab (2026-12-25)

Dołączono main do d901bba (zadanie techniczne 23). Zmiana dotyczy tylko klienta
(`client/main/splitpanel.ts`), runtime bez zmian. Usterka występowała też w Lab
na Windows. Do sprawdzenia w oknie Lab: wąskie okno z opcjami analizy,
potem powiększenie bez ruszania separatora.

Windows x64 (41749068): testy klienta 498/498, Rust 15/15, test_shared.py 5/5.
W zbudowanym Lab okno 950 px z nową ANOVA dwukrotnie powiększono do 1850 px:
arkusz pojawiał się od razu, z wartościami w komórkach. Nie sprawdzano
przeciągania krawędzi myszą ani maksymalizacji. Na macOS nie budowano.
Wersja Lab podniesiona potem do 0.2.0; instalatory 0.1.0 tej zmiany nie mają.
