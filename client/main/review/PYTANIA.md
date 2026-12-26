# Autorecenzja w LOS-stat

Ten plik zawiera pytania dla studenta. Program pobiera je podczas budowania klienta.

## Jak edytować

1. Wyszukaj nazwę analizy lub jej klucz, np. `jRegr::korelacja`. Nie zmieniaj klucza w nagłówku.
2. Pod nagłówkiem dopisz pytanie w osobnym wierszu, zaczynając od myślnika i spacji. Przykład poniżej.
3. Zmień brzmienie pytania, przestaw wiersze lub usuń cały wiersz. Kolejność na liście jest kolejnością w panelu.
4. Pusta sekcja korzysta z pytań ogólnych. Pierwsze własne pytanie zastępuje zestaw ogólny dla tej analizy.

> - Jak oceniasz dokładność oszacowania na podstawie szerokości przedziału ufności?

Pytaj o konkretny wynik, sprawdzenie ustawień lub możliwe przeoczenie w wykonanej analizie.
Nie zakładaj, że wynik jest istotny lub ma określony znak. Unikaj poleceń, pytań o definicje
i wymyślonych scenariuszy. Warianty pytań do opcjonalnych wyników oznaczaj etykietami.

Pytanie bez etykiety pojawia się zawsze po skonfigurowaniu analizy. Etykieta w nawiasach kwadratowych
ogranicza pytanie do wskazanego ustawienia. Skopiuj ją z innego wiersza **tej samej analizy**.
Możesz użyć jej wielokrotnie. Nowy rodzaj warunku wymaga zmiany w [questions.ts](questions.ts).
Własne uwagi zaczynaj od `>`. Student widzi wyłącznie tekst pytań, bez formatowania Markdown.

Warunki znajdziesz m.in. przy ANOVA, przedziałach dla średniej, regresji i wykresach.
Analizy oparte na samych parametrach mogą pokazać pytania bez wyboru kolumn. Dalsze sekcje obejmują wykresy, moduły opcjonalne,
moduły wewnętrzne i analizy ukryte. Umieszczenie modułu w spisie nie instaluje go w programie.

## Zestaw wspólny

### Pytania ogólne `ogólne`

- Który wynik odpowiada na Twoje pytanie i jak go interpretujesz?
- Które obserwacje zostały pominięte w obliczeniach i z jakiego powodu?
- Które ustawienie tej analizy warto jeszcze sprawdzić przed zapisaniem wniosku?

## Eksploracja

### Zmienne ilościowe `jEksplor::ilosciowe`

- [grupy] Jak różnią się grupy pod względem rozrzutu wyników?
- [cała próba] Jak sprawdzisz, czy skrajne wyniki nie zniekształcają opisu danych?
- [histogram] Co kształt histogramu mówi o symetrii rozkładu?
- [pudełkowy bez histogramu] Co położenie mediany i długość wąsów mówią o symetrii rozkładu?
- [bez wykresów] Jak na podstawie obliczonych statystyk oceniasz symetrię rozkładu?
- Jak dobrze wybrana miara opisuje typowy wynik w tych danych?
- [braki] Ilu pomiarów brakuje dla każdej zmiennej?

### Zmienne jakościowe `jEksplor::jakosciowe`

- Które obserwacje stanowią 100% przy obliczaniu podanych odsetków?
- Ile odpowiedzi brakuje i jak uwzględniono te braki przy obliczaniu odsetków?

### Szereg rozdzielczy `jEksplor::szereg`

- Jak dobrze wybrane przedziały pokazują, gdzie skupia się najwięcej wyników?
- Do którego przedziału zaliczasz pomiar leżący dokładnie na granicy dwóch klas?

## Rozkłady

### Rozkład dwumianowy `distrACTION::BinomialDistribution`

- Co w tych obliczeniach liczysz jako pojedynczą próbę, a co jako sukces?
- [prawdopodobieństwo] Jakie liczby sukcesów obejmuje obliczone prawdopodobieństwo?
- [kwantyle] Jak zinterpretujesz otrzymane kwantyle w liczbie sukcesów?
- [dane empiryczne] Dla jakich liczb sukcesów obserwowane częstości najbardziej odbiegają od modelu?

### Rozkład χ² `distrACTION::Chi2Distribution`

- Jak wyznaczono liczbę stopni swobody użytą w obliczeniach χ²?
- [prawdopodobieństwo] Jakie wartości statystyki χ² obejmuje zaznaczony obszar pod krzywą?
- [kwantyle] Jak sprawdzisz, czy wyznaczone granice rozkładu χ² odpowiadają wybranemu poziomowi prawdopodobieństwa?

### Rozkład wykładniczy `distrACTION::ExponentialDistribution`

- Jakiej liczbie zdarzeń na jednostkę czasu odpowiada podana intensywność λ?
- [prawdopodobieństwo] Jakiego czasu oczekiwania dotyczy obliczone prawdopodobieństwo?
- [kwantyle] Jaki czas oczekiwania odpowiada każdej z wyznaczonych granic?
- [dane empiryczne] W którym zakresie czasów oczekiwania histogram najbardziej odbiega od modelu?

### Rozkład F `distrACTION::FDistribution`

- Którą liczbę stopni swobody przypisujesz licznikowi, a którą mianownikowi statystyki F?
- [prawdopodobieństwo] Jakim wartościom statystyki F odpowiada obliczone prawdopodobieństwo?
- [kwantyle] Jak zinterpretujesz wyznaczone wartości graniczne F przy podanych stopniach swobody?

### Rozkład gamma `distrACTION::GammaDistribution`

- Jaką średnią otrzymujesz z podanych parametrów kształtu i intensywności?
- Jak sprawdzisz, czy w polu λ podano intensywność, a nie skalę rozkładu gamma?
- [prawdopodobieństwo] Jaki zakres wartości badanej cechy obejmuje obliczone prawdopodobieństwo?
- [kwantyle] Jak zinterpretujesz otrzymane kwantyle gamma w jednostkach badanej cechy?
- [dane empiryczne] Jak dobrze krzywa gamma opisuje największe wartości widoczne na histogramie?

### Rozkład geometryczny `distrACTION::GeometricDistribution`

- Co liczysz w wybranym trybie — porażki przed sukcesem czy wszystkie próby do pierwszego sukcesu?
- [prawdopodobieństwo] W których próbach może wystąpić pierwszy sukces, żeby zaszło opisane zdarzenie?
- [kwantyle] Jak przeliczysz otrzymany kwantyl na liczbę prób do pierwszego sukcesu?
- [dane empiryczne] Jak w danych i w modelu liczysz próby do pierwszego sukcesu? Od jakiej liczby zaczynasz?

### Rozkład ujemny dwumianowy `distrACTION::NegBinomialDistribution`

- Ile sukcesów kończy serię i co w wybranym trybie oznacza wartość X?
- [prawdopodobieństwo] Jak przeliczysz podane granice na łączną liczbę prób, wliczając sukcesy?
- [kwantyle] Jak odczytasz z wyznaczonych granic liczbę prób potrzebnych do uzyskania wymaganej liczby sukcesów?
- [dane empiryczne] Gdzie częstości w danych najbardziej odbiegają od obliczonych prawdopodobieństw?

### Rozkład normalny `distrACTION::Normaldistribution`

- Czego dotyczy wpisane odchylenie standardowe — pojedynczych pomiarów czy ich średniej? Dlaczego?
- [prawdopodobieństwo] Jakie wartości obejmuje zaznaczony obszar i jakiemu odsetkowi wyników odpowiada?
- [kwantyle] Jaki odsetek wyników leży poniżej każdej z obliczonych granic w tym rozkładzie normalnym?
- [dane empiryczne] W których miejscach histogram najbardziej odbiega od krzywej normalnej?

### Rozkład Poissona `distrACTION::PoissonDistribution`

- Jak przeliczasz średnią liczbę zdarzeń λ na okres lub obszar użyty w obliczeniach?
- [prawdopodobieństwo] Które liczby zdarzeń wliczasz do wyniku? Jak traktujesz wartość graniczną?
- [kwantyle] Jak zinterpretujesz otrzymany kwantyl jako liczbę zdarzeń w rozpatrywanym okresie lub obszarze?
- [dane empiryczne] Jak często w danych występuje zero zdarzeń w porównaniu z przewidywaniem modelu?

### Rozkład t `distrACTION::TDistribution`

- Skąd wynika liczba stopni swobody użyta w obliczeniach dla rozkładu t?
- [prawdopodobieństwo] Jak sprawdzisz, czy wybrane pole pod krzywą odpowiada kierunkowi Twojego testu?
- [kwantyle] Jak sprawdzisz, czy wartości krytyczne t odpowiadają wybranemu poziomowi ufności lub istotności?

### Rozkład Weibulla `distrACTION::WeibullDistribution`

- Co wybrany parametr kształtu mówi o zmianie ryzyka awarii w czasie?
- [prawdopodobieństwo] Jakiego przedziału czasu dotyczy obliczone prawdopodobieństwo awarii?
- [kwantyle] Jak zinterpretujesz wyznaczone kwantyle w jednostkach czasu pracy urządzenia?
- [dane empiryczne] Jak dobrze model opisuje czasy pracy widoczne na histogramie?

## Przedziały ufności

### Jak działa bootstrap `jCI::cibootstrap`

- Które obserwacje powtarzają się w pokazanych losowaniach i jak wpływają na obliczoną średnią?
- Jak oceniasz, czy kolejne losowania nadal wyraźnie zmieniają granice przedziału?

### Korelacja `jCI::cicorrelation`

- Jak oceniasz dokładność oszacowania korelacji na podstawie szerokości przedziału?
- Co położenie przedziału względem zera mówi o kierunku związku?

### Różnica proporcji `jCI::cidiffprop`

- Jak kolejność grup w obliczeniach wpływa na interpretację znaku różnicy odsetków?
- Jak zinterpretujesz obie granice przedziału dla różnicy odsetków w punktach procentowych?

### Średnia `jCI::cionemean`

- [średnia] Z ilu pomiarów obliczono średnią po pominięciu braków danych?
- [mediana] Jak oceniasz wybór mediany na podstawie rozkładu swoich wyników?
- [mediana] Jak dokładnie udało się oszacować medianę według granic przedziału ufności?
- [średnia ucięta] Ile wyników z każdej strony pomijasz przy wybranym stopniu obcięcia?
- [średnia ucięta] Jak oceniasz precyzję oszacowania średniej uciętej po pominięciu skrajnych wyników?
- [średnia] Jak oceniasz dokładność oszacowania średniej na podstawie szerokości przedziału?

### Średnia różnic `jCI::cipairedmeans`

- Który pomiar odjęto od którego i co w tej kolejności oznacza znak wyniku?
- Co położenie przedziału względem zera mówi o kierunku średniej zmiany?

### Proporcja `jCI::ciproportion`

- Którą kategorię liczysz jako sukces i do jakiej liczby obserwacji odnosisz jej liczebność?
- Ile punktów procentowych wynosi szerokość przedziału? Jak oceniasz taką dokładność oszacowania?

### Regresja liniowa `jCI::ciregression`

- Jak zinterpretujesz nachylenie prostej w jednostkach obu zmiennych?
- Co granice przedziału dla nachylenia mówią o kierunku i wielkości zmiany średniej wartości Y?

### Różnica średnich `jCI::citwomeans`

- Jak zinterpretujesz znak różnicy średnich przy tej kolejności grup?
- Jakie znaczenie w praktyce mają różnice średnich mieszczące się w tym przedziale?

## Testy t

### Jedna próba `jTestyT::ttestone`

- Dlaczego porównujesz wyniki właśnie z tą wartością odniesienia?
- Jak opiszesz wynik porównania z wartością odniesienia w jednostkach badanej cechy?
- [test t] Jak oceniasz rozkład pomiarów pod kątem zastosowania testu t?
- [Wilcoxon] Jak oceniasz symetrię odchyleń od wartości odniesienia w teście Wilcoxona?
- [test znaków] Ile wyników równych wartości odniesienia pominięto w teście znaków?

### Próby sparowane `jTestyT::ttestpaired`

- Co uzasadnia połączenie tych pomiarów w pary?
- Jak zinterpretujesz kierunek zmiany przy tej kolejności pomiarów?
- [test t] Jak oceniasz normalność rozkładu różnic w parach?
- [Wilcoxon] Jak oceniasz symetrię rozkładu różnic w parach przed zastosowaniem testu Wilcoxona?
- [test znaków] Ile par pozostało w teście znaków po pominięciu par bez zmiany?

### Dwie grupy `jTestyT::ttesttwo`

- Na jakiej podstawie uznajesz porównywane grupy za niezależne?
- [normalność] Jak sprawdzisz, na ile rozkład wyników w każdej grupie przypomina rozkład normalny?
- [Shapiro–Wilk] Jak liczebności grup wpływają na Twoją ocenę wyników testu Shapiro–Wilka?
- [Q–Q] Jak duże odstępstwa od prostej widać na wykresie Q–Q reszt w grupach?
- [oba testy t] Który z dwóch testów t lepiej pasuje do Twoich danych? Dlaczego?
- [jednorodność włączona] Jak wynik testu Levene’a wpływa na wybór między testem Studenta a testem Welcha?
- [jednorodność wyłączona] Jak oceniasz, czy rozrzut wyników w obu grupach jest podobny?
- [tylko Welch] Co w liczebnościach grup i rozrzucie wyników przemawia za wyborem testu Welcha?
- [Mann–Whitney] Jak kształt rozkładów w obu grupach wpływa na interpretację wyniku testu Manna–Whitneya?
- [jednostronny] W której grupie spodziewasz się wyższych wyników? Jak to się zgadza z wybraną hipotezą jednostronną?
- [test t] Jak duża jest różnica średnich w jednostkach pomiaru i jakie ma znaczenie w praktyce?
- [wykres grup] W jakim zakresie wyniki obu grup nakładają się na wykresie?

## ANOVA

### ANOVA `jANOVA::anova`

- Na jakiej podstawie uznajesz pomiary w tej analizie za niezależne?
- [rangowy] Jak zinterpretujesz wynik testu Kruskala–Wallisa na tle rozkładów w grupach?
- [Dunn] Jak rozpoznasz w tabeli Dunna, które różnice są istotne po poprawce Holma?
- [rangowy] Co obliczone ε² mówi o sile związku między grupą a wynikiem?
- [ART] Jak zinterpretujesz wynik testu ART dla badanego czynnika?
- [porównania ART] Co porównania na rangach mówią o różnicach między poszczególnymi grupami?
- [Welch] Dlaczego do porównania średnich w tych grupach wybierasz test Welcha?
- [jednorodność włączona] Jak wynik testu jednorodności wariancji wpływa na wybór sposobu porównania grup?
- [jednorodność wyłączona] Jak porównasz rozrzut wyników w poszczególnych grupach?
- [interakcje] Jak zmienia się różnica między grupami na kolejnych poziomach drugiego czynnika?
- [bez porównań] Które grupy chcesz porównać bezpośrednio? Jakich porównań brakuje w wynikach?
- [porównania] Jak zinterpretujesz wyniki porównań dla pary grup, która Cię interesuje?
- [miara efektu] Jak oceniasz znaczenie badanego czynnika na podstawie obliczonej wielkości efektu?
- [bez miary efektu] Jak duże są różnice między grupami w porównaniu z rozrzutem wyników w grupach?

### ANOVA powtórzonych pomiarów `jANOVA::anovarm`

- Co w Twoim badaniu uzasadnia zastosowanie analizy z powtarzanymi pomiarami?
- Jak oceniasz wielkość zmian między kolejnymi pomiarami?

### MANCOVA `jmv::mancova`

- Jak zinterpretujesz wynik wspólnego testu dla badanych zmiennych?
- Jak sprawdzisz, dla których zmiennych różnice między grupami są największe?

## Regresja

### Korelacja `jRegr::korelacja`

- [Pearson] Jak opiszesz kierunek i siłę związku liniowego na podstawie r Pearsona?
- [Kendall] Co wartość τ-b Kendalla mówi o tym, na ile obie zmienne porządkują obserwacje tak samo?
- [Spearman] Co wartość współczynnika Spearmana mówi o tym, jak zmienia się jedna cecha, gdy rośnie druga?
- [wykres] Jak układają się punkty na wykresie rozrzutu? Na ile ten układ przypomina linię prostą?
- [bez wykresu] Jak sprawdzisz, czy pojedyncze obserwacje nie wpływają nadmiernie na wartość korelacji?
- [macierz] Jak uwzględnisz liczbę sprawdzonych par przy interpretacji małych wartości p w macierzy?
- [para z przedziałem] Jak oceniasz dokładność oszacowania korelacji na podstawie szerokości przedziału ufności?
- [para bez przedziału] Na jakiej podstawie oceniasz dokładność oszacowania korelacji?
- Według jakiej cechy warto podzielić dane, żeby sprawdzić, czy kierunek związku jest taki sam w każdej grupie?
- [wykres] Które punkty warto sprawdzić pod kątem ich wpływu na wartość korelacji?

### Regresja liniowa `jRegr::liniowa`

- [ilościowe] O ile według modelu zmienia się średni wynik, gdy tylko jedna wybrana zmienna rośnie o jednostkę?
- [jakościowe] Co znak współczynnika mówi o różnicy między wybraną grupą a grupą odniesienia?
- [kilka predyktorów] Jak sprawdzisz, czy po uwzględnieniu pozostałych zmiennych zmienia się znak wybranego współczynnika?
- [tylko jakościowe] Jak odczytasz z modelu przewidywany wynik dla grupy odniesienia?
- [tylko ilościowe] Dla jakich wartości X przewidywanie wyniku wymaga już wyjścia poza zakres pomiarów?
- Jaką część zmienności wyników wyjaśnia model według R²?
- Jak zinterpretujesz jakość modelu na podstawie RMSE? Co błąd tej wielkości oznacza w praktyce?
- Jak sprawdzisz na nowych danych, czy model nie jest przeuczony?
- [wykres reszt] Jak zmienia się rozrzut reszt wraz ze wzrostem wartości przewidywanych?
- [VIF] Co wyniki w tabeli VIF mówią o współliniowości predyktorów?
- [AIC i BIC] Jak sprawdzisz, czy oba modele dopasowano do tej samej zmiennej zależnej i tych samych obserwacji?
- [AIC i BIC] Jak zinterpretujesz różnice w AIC i BIC przy wyborze modelu?

### Regresja logistyczna — dwie kategorie `jRegr::logistyczna`

- Dla której kategorii model oblicza prawdopodobieństwo? Po czym to poznajesz?
- Jak zinterpretujesz iloraz szans dla wybranej zmiennej przy jej obecnym kodowaniu?
- Jakie błędy model popełnia częściej przy wybranym progu klasyfikacji — fałszywe alarmy czy przeoczenia?
- [AIC i BIC] Jak sprawdzisz, czy oba modele dopasowano do tej samej zmiennej zależnej i tych samych obserwacji?
- [AIC i BIC] Jak zinterpretujesz różnice w AIC i BIC przy wyborze modelu?

### Korelacja cząstkowa `jmv::corrPart`

- Które zmienne uwzględniasz przy obliczaniu korelacji cząstkowej i dlaczego właśnie te?
- Jak zmieniły się siła i kierunek związku po uwzględnieniu dodatkowych zmiennych?

### Wielomianowa `jmv::logRegMulti`

- Jakie dwie kategorie wyniku porównuje wybrany współczynnik modelu?
- Jak zinterpretujesz znak tego współczynnika przy wybranej kategorii odniesienia?
- [tylko AIC] Z jakim modelem możesz porównać obliczone AIC i jak zinterpretujesz różnicę?
- [tylko BIC] Z jakim modelem możesz porównać obliczone BIC i jak zinterpretujesz różnicę?
- [AIC i BIC] Z jakim modelem możesz porównać te wartości i jak ocenisz różnice w AIC i BIC?

### Porządkowa `jmv::logRegOrd`

- W jakiej kolejności model uwzględnia kategorie i jak wpływa to na interpretację wyniku?
- Co znak wybranego współczynnika mówi o szansach uzyskania wyższej kategorii odpowiedzi?
- [tylko AIC] Z jakim modelem możesz porównać obliczone AIC i jak zinterpretujesz różnicę?
- [tylko BIC] Z jakim modelem możesz porównać obliczone BIC i jak zinterpretujesz różnicę?
- [AIC i BIC] Z jakim modelem możesz porównać te wartości i jak ocenisz różnice w AIC i BIC?

## Częstości

### Tabela kontyngencji `jCzest::tabela`

- [procenty] Co stanowi 100% przy wybranym sposobie obliczania procentów w tabeli?
- Ile przypadków obejmuje tabela i które obserwacje pominięto?
- [oczekiwane] W której komórce liczebność obserwowana najbardziej odbiega od oczekiwanej?
- [chi-kwadrat] Jak oceniasz, czy liczebności oczekiwane są wystarczające do zastosowania testu χ²?
- [Fisher] Co w liczebnościach tej tabeli uzasadnia wybór dokładnego testu Fishera?
- [V Craméra] Jak oceniasz siłę związku między zmiennymi na podstawie V Craméra?

### Próby zależne `jCzest::zalezne`

- Co łączy pomiary, które porównujesz w tej analizie?
- Które zmiany kategorii między pomiarami występują najczęściej?

### Jedna zmienna `jCzest::zgodnosc`

- Na jakiej podstawie ustalasz oczekiwany udział każdej kategorii?
- Dla której kategorii różnica między obserwowanym a oczekiwanym odsetkiem jest największa?

### Analiza log-liniowa `jmv::logLinear`

- Jakie zależności między zmiennymi uwzględnia wybrany model?
- Dla których kombinacji kategorii warto porównać liczebności obserwowane z przewidywanymi przez model?

## Czynnik

### Konfirmacyjna analiza czynnikowa `jmv::cfa`

- Jak ocenisz dopasowanie modelu do danych na podstawie obliczonych wskaźników?
- Które zmienne są najsłabiej związane ze swoim czynnikiem? Po czym to poznajesz w tabeli ładunków?

### Eksploracyjna analiza czynnikowa `jmv::efa`

- Na podstawie jakich wyników oceniasz, ile czynników warto zachować?
- Które zmienne trudno przypisać do jednego czynnika na podstawie ich ładunków?

### Analiza głównych składowych `jmv::pca`

- Jaką część zmienności danych wyjaśniają łącznie zachowane składowe?
- Jak nazwiesz pierwszą składową na podstawie zmiennych, które najsilniej się z nią wiążą?

### Analiza rzetelności `jmv::reliability`

- W których pytaniach wyższa liczba punktów oznacza mniejsze nasilenie badanej cechy? Jak uwzględniono to w obliczeniach?
- Na jakiej podstawie oceniasz wpływ poszczególnych pytań na rzetelność skali?

## Testy permutacyjne

### Jedna próba `jperm::permtestone`

- Jaką różnicę między średnią a wartością odniesienia porównujesz z wynikami losowań?
- Jak oceniasz symetrię odchyleń od wartości odniesienia przed losową zmianą ich znaków?

### Próby sparowane `jperm::permtestpaired`

- Dlaczego w tym teście zamieniasz wyniki w obrębie pary?
- Co oznacza znak obliczonej średniej różnicy przy tej kolejności pomiarów?

### Dwie grupy `jperm::permtesttwo`

- Na jakiej podstawie zakładasz, że przy hipotezie zerowej można zamieniać etykiety grup?
- Które wyniki permutacji uwzględniasz w wartości p przy wybranym kierunku testu?

## Wykresy — Rozkład ilościowe

### Wykres gęstości `scatr::dens`

- W jakich zakresach wartości wyniki skupiają się najbardziej?
- Jak sprawdzisz, które szczegóły krzywej zależą od ustawionego wygładzania?

### Wykres słupkowy (zmienna dyskretna) `scatr::discbar`

- Które wartości występują najczęściej i jak odczytujesz ich częstość z osi?
- Jak na osi rozpoznasz możliwe wartości, które nie wystąpiły w danych?

### Histogram `scatr::jmvhist`

- Co położenie szczytów i długość ogonów histogramu mówią o kształcie rozkładu?
- Jak sprawdzisz, czy widoczny kształt rozkładu zależy od szerokości przedziałów?

### Wykres Q-Q `scatr::qq`

- Jak oceniasz zgodność rozkładu wyników z rozkładem odniesienia na podstawie wykresu Q–Q?
- W której części wykresu punkty najbardziej odbiegają od prostej i jakich wartości to dotyczy?

### Wykres chmurowy (raincloud) `scatr::raincloud`

- W jakim zakresie skupia się większość wyników na wykresie?
- Jak sprawdzisz, ile pojedynczych obserwacji kryje się za widocznymi na wykresie skupieniami?

## Wykresy — Rozkład jakościowe

### Wykres mozaikowy `scatr::mosaic`

- Która kombinacja kategorii występuje najczęściej i jaki ma udział w całości?
- Jak po układzie prostokątów oceniasz, czy udziały kategorii różnią się między grupami?

### Wykres słupkowy (zmienna jakościowa) `scatr::stackbar`

- [liczebności] Jaką liczbę obserwacji przedstawia wybrany słupek?
- [procenty] Które obserwacje stanowią 100% przy obliczaniu pokazanych udziałów?
- [obok siebie] Co lepiej pozwala porównać te grupy — liczebności czy odsetki? Dlaczego?
- [segmenty] Jak obliczysz udział kategorii z wartości na początku i na końcu jej segmentu?

### Mapa drzewa `scatr::treemap`

- Które kategorie zajmują największą część wykresu i jaki mają udział w całości?
- Jak sprawdzisz różnicę między kategoriami, których pola mają podobną powierzchnię?

### Wykres waflowy `scatr::waffle`

- Jaki odsetek odpowiada liczbie kratek zajętych przez wybraną kategorię?
- Jak sprawdzisz, czy zaokrąglenie do pełnych kratek nie ukryło małych kategorii?

## Wykresy — Porównania

### Wykres pudełkowy `scatr::jmvbox`

- Między jakimi wartościami mieści się środkowa połowa wyników na wykresie pudełkowym?
- Którym pomiarom warto przyjrzeć się bliżej ze względu na ich położenie na wykresie pudełkowym?

### Wykres punktowy grup `scatr::stripmean`

- Jak dobrze średnia oddaje położenie większości punktów na wykresie?
- Jak sprawdzisz, czy nakładające się punkty nie ukrywają wielu podobnych wyników?

### Wykres skrzypcowy `scatr::violin`

- W jakich zakresach wartości skrzypce są najszersze i co to mówi o rozkładzie?
- Które szczegóły kształtu skrzypiec warto zweryfikować na podstawie pojedynczych pomiarów?

## Wykresy — Ranking

### Kolisty wykres słupkowy `scatr::circbar`

- Według jakiej wielkości uporządkowano słupki na okręgu?
- Jak duża jest różnica między najwyższymi słupkami według skali wykresu?

### Wykres słupkowy (ranking) `scatr::jmvbar`

- Jaką wartość przedstawia każdy słupek i w jakich jednostkach ją odczytujesz?
- Jak początek skali wpływa na ocenę różnic między słupkami na tym wykresie?

### Wykres lizakowy `scatr::lollipop`

- O ile różnią się wartości dwóch sąsiednich pozycji w rankingu?
- Które pozycje mają tak zbliżone wyniki, że sama kolejność może wprowadzać w błąd?

### Chmura słów `scatr::wordcloud`

- Jakie liczebności odpowiadają największym napisom w chmurze słów?
- Które formy tego samego słowa zostały policzone osobno i jak wpływa to na wynik?

## Wykresy — Profile

### Wykres hantlowy `scatr::dumbbell`

- Jaką zmianę między pierwszym a drugim pomiarem pokazuje wybrany odcinek?
- Dla której pozycji różnica między pomiarami jest największa w jednostkach badanej cechy?

### Profil średnich `scatr::meanprofile`

- Między którymi punktami profilu średnie różnią się najbardziej?
- Jak uwzględniono różne skale pomiaru przy porównywaniu średnich na profilu?

### Wykres radarowy `scatr::radar`

- Jaką wartość oznacza ten sam odstęp od środka na różnych osiach wykresu?
- Które cechy najbardziej wyróżniają się w tym profilu po uwzględnieniu skali każdej osi?

### Wykres nachylenia `scatr::slope`

- Dla których obserwacji zmiana między pomiarami jest największa?
- Jak zmieniła się kolejność obserwacji między pierwszym a drugim pomiarem?

## Wykresy — Zależności

### Wykres bąbelkowy `scatr::bubble`

- Jakie wartości trzech zmiennych odczytujesz z położenia i rozmiaru największego bąbelka?
- Jak sprawdzisz, czy duże bąbelki nie zasłaniają innych obserwacji?

### Korelogram `scatr::corrgram`

- Dla której pary różnych zmiennych korelacja jest najsilniejsza bez względu na znak?
- Jak sprawdzisz, czy najsilniejsza korelacja na wykresie nie wynika z pojedynczej obserwacji?

### Mapa ciepła `scatr::heatmap`

- Jaką wartość przedstawia kolor wybranej komórki według legendy?
- Które obserwacje uwzględniono przy obliczaniu wartości dla tej komórki?

### Wykres sześciokątny (hexbin) `scatr::hexbin`

- Jak odczytasz z legendy liczbę obserwacji w najbardziej zagęszczonym miejscu wykresu?
- Jak sprawdzisz, czy wybrana wielkość sześciokątów nie łączy osobnych skupień?

### Wykres rozrzutu `scatr::scat`

- Jak zmienia się wartość na osi pionowej wraz ze wzrostem wartości na osi poziomej?
- Jak sprawdzisz, czy widoczny kierunek związku utrzymuje się w różnych grupach obserwacji?

## Wykresy — Trendy

### Wykres warstwowy `scatr::area`

- [jedna seria] Jaką wartość odczytujesz z górnej krawędzi wypełnienia w wybranym miejscu wykresu?
- [jedna seria] Jak sprawdzisz, czy wypełnienie nie ukrywa przerw w pomiarach?
- [nakładany] Gdzie nałożone na siebie obszary utrudniają porównanie wartości obu serii?
- [nakładany] W którym miejscu różnica między seriami jest największa i ile wynosi?
- [skumulowany] Jaką wartość ma wybrana warstwa po odjęciu jej dolnej granicy od górnej?
- [skumulowany] Która seria najbardziej przyczyniła się do zmiany łącznej wartości? Po czym to poznajesz?

### Wykres liniowy `scatr::jmvline`

- Co decyduje o kolejności połączenia punktów na tym wykresie?
- Jak sprawdzisz, czy linia nie łączy punktów rozdzielonych luką w danych?

## Wykresy — Inne

### Wykres Pareto `scatr::pareto`

- Ile pierwszych kategorii odpowiada za co najmniej połowę łącznej wartości?
- Która kategoria ma największy udział w sumie i ile wynosi ten udział?

## Moduł opcjonalny — jRISK

### Schemat Bernoulliego (seria binarna) `jRISK::bernoulli`

- Który wynik oznacza sukces i ile takich wyników uwzględniono w obliczeniach?
- Jak dokładnie udało się oszacować częstość sukcesów według przedziału ufności?

### Zdarzenia i warunkowanie `jRISK::eventtables`

- Jakie liczebności z tabeli 2 × 2 wykorzystujesz do obliczenia prawdopodobieństwa B pod warunkiem A?
- O ile punktów procentowych różni się częstość B między grupą, w której zaszło A, a pozostałymi przypadkami?

### Drzewo błędów (FTA) `jRISK::fta`

- Które kombinacje awarii w Twoim drzewie wystarczają do wystąpienia zdarzenia szczytowego?
- Jak sprawdzisz, czy powtarzające się oznaczenia w gałęziach dotyczą tej samej awarii?

### Modele czasu życia `jRISK::lifetime`

- Jaką jednostkę czasu przyjęto w obliczeniach i jak przeliczono na nią dane wejściowe?
- [parametry] Jak zinterpretujesz obliczoną niezawodność dla wybranego czasu t?
- [dane] Jak uwzględniono w obliczeniach urządzenia, które nadal działały pod koniec obserwacji?

### Niezawodność systemów `jRISK::relsystem`

- Jak zinterpretujesz obliczone prawdopodobieństwo awarii całego układu?
- Jak sprawdzisz, czy połączenia elementów w modelu odpowiadają rzeczywistemu układowi?

## Moduł opcjonalny — jSpace

### Autokorelacja przestrzenna `jSpace::autokorelacja`

- Co znak i wielkość I Morana mówią o podobieństwie wartości w sąsiednich punktach?
- Jak wybrana liczba sąsiadów lub promień wpływa na otrzymaną wartość I Morana?
- Czy obserwacje można uznać za niezależne i co z tego wynika dla zwykłych testów na tych danych?

### Mapa punktowa i statystyki regionalne `jSpace::geomap`

- Jak oceniasz zgodność położenia punktów na mapie ze znanymi miejscami pomiarów?
- Jak rozpoznasz obszary, dla których masz za mało punktów, by porównać je z resztą mapy?

### Statystyki rastra (NDVI) `jSpace::rasterstats`

- Ile komórek rastra uwzględniono w obliczeniach po pominięciu braków danych?
- Jak oceniasz rozrzut wartości w rastrze na podstawie obliczonych statystyk?

### Klasyfikacja pokrycia terenu (k-NN / drzewo) `jSpace::satclassify`

- Które klasy model najczęściej ze sobą myli według macierzy pomyłek?
- Jak blisko siebie leżą piksele użyte do uczenia i testowania modelu? Jak to wpływa na ocenę trafności?

### Porównanie grup satelitów `jSpace::satgroups`

- Jak różnią się liczebności i rozrzut wyników w porównywanych grupach satelitów?
- Jak sprawdzisz, czy na porównanie grup nie wpływa głównie jedna liczna konstelacja?

### Orbita satelity (TLE / SGP4) `jSpace::tleorbit`

- Ile czasu dzieli datę danych TLE od chwili, dla której obliczasz położenie satelity?
- Jak sprawdzisz, czy zakres wysokości obliczonej orbity jest zgodny z danymi TLE?

## Moduł wewnętrzny — jRol

### Układ całkowicie losowy `jRol::crd`

- Ile niezależnych powtórzeń uwzględniono dla każdego wariantu doświadczenia?
- Jak duże są różnice między wariantami w porównaniu ze zmiennością wewnątrz wariantów?

### Kwadrat łaciński `jRol::latin`

- Ile razy każdy wariant występuje w poszczególnych wierszach i kolumnach?
- Jak oceniasz wpływ wierszy i kolumn na wyniki na podstawie tabeli ANOVA?

### Plan doświadczenia (randomizacja) `jRol::plan`

- Ile poletek przydzielono każdemu wariantowi i jak to odpowiada planowanej liczbie powtórzeń?
- Które przydziały na planie warto sprawdzić pod kątem ograniczeń terenowych?

### Układ losowanych bloków `jRol::rcbd`

- Co uzasadnia połączenie tych poletek w jeden blok?
- Co w tabeli ANOVA pokazuje, jak duże są różnice między blokami?

### Split-plot (zależny) `jRol::splitplot`

- Które poletka traktujesz jako niezależne powtórzenia dla czynnika A, a które dla czynnika B?
- Jak różnice między wariantami czynnika B zależą od poziomu czynnika A?

## Moduł wewnętrzny — jPomiar

### Budżet niepewności `jPomiar::budzet`

- Jak przeliczono składniki budżetu na niepewności standardowe przed ich połączeniem?
- Który składnik ma największy udział w niepewności wyniku i jak duży jest ten udział?

### Kowariancja i elipsa 2D `jPomiar::elipsa`

- Ile par pomiarów pozostało po pominięciu niepełnych wierszy?
- Jak zinterpretujesz nachylenie elipsy w świetle obliczonej kowariancji?

### Powtarzane pomiary `jPomiar::powtorzenia`

- Ile powtórzeń uwzględniono przy obliczaniu średniej po pominięciu braków?
- Jak odróżnisz w wynikach rozrzut pojedynczych pomiarów od niepewności średniej?

### Propagacja niepewności `jPomiar::propagacja`

- Która z mierzonych wielkości wnosi największy wkład do wariancji wyniku?
- Jak sprawdzisz, czy w obliczeniach uwzględniono zależności między wielkościami wejściowymi?

## Moduł wewnętrzny — jWody

### Kontrola szeregu `jWody::hydrocheck`

- Jak odróżnisz brakujące daty od dat zapisanych bez wyniku pomiaru?
- Jak najdłuższa luka wpływa na wybór okresu do dalszej analizy?

### Przepływy charakterystyczne `jWody::hydroflow`

- Które lata uwzględniono w obliczeniach po sprawdzeniu kompletności danych?
- Jak zinterpretujesz różnicę między najniższym przepływem NNQ a średnią z rocznych minimów SNQ?

### Niżówki `jWody::hydrolow`

- Na jakiej podstawie wyznaczono próg niżówki dla tej stacji i okresu?
- Które niżówki mogły zostać skrócone przez lukę w danych lub granicę okresu obserwacji?

### Reżim i sezonowość `jWody::hydroregime`

- W których okresach roku przepływy są najwyższe według Twojego zestawienia?
- Jak różni się kompletność danych w porównywanych częściach roku?

### Trendy i zmiany `jWody::hydrotrend`

- Jak zinterpretujesz nachylenie Sena w jednostkach badanej cechy na rok?
- Jak oceniasz kierunek i dokładność oszacowania trendu na podstawie granic przedziału ufności?

## Ukryte na wstążce — jmv

### ANCOVA `jmv::ancova`

- W jakim zakresie wartości współzmiennej masz pomiary we wszystkich porównywanych grupach?
- Jak zinterpretujesz różnicę między grupami po uwzględnieniu współzmiennej?

### ANOVA `jmv::anova`

- Jak zinterpretujesz wynik testu F dla wybranego czynnika?
- Które porównania grup są potrzebne, żeby odpowiedzieć na Twoje pytanie?

### Jednoczynnikowa ANOVA (Kruskal–Wallis) `jmv::anovaNP`

- Jak opiszesz różnice w położeniu wyników w grupach na podstawie ich rang?
- Jak sprawdzisz, czy kształty rozkładów pozwalają opisać wynik testu jako różnicę median?

### Jednoczynnikowa ANOVA `jmv::anovaOneW`

- Ile niezależnych obserwacji uwzględniono w każdej grupie?
- Jak różnice liczebności i rozrzutu w grupach wpłynęły na wybór wersji testu?

### ANOVA dla powtarzanych pomiarów `jmv::anovaRM`

- Dlaczego dla tych danych wybierasz analizę wariancji z powtarzanymi pomiarami?
- Jak zinterpretujesz różnicę między wynikami w porównywanych warunkach?

### ANOVA dla powtarzanych pomiarów (Friedman) `jmv::anovaRMNP`

- Ile pełnych zestawów pomiarów weszło do testu Friedmana?
- Jak duże są różnice między warunkami w pierwotnych jednostkach pomiaru?

### Próby niezależne `jmv::contTables`

- Na jakiej podstawie uznajesz obserwacje w tej tabeli za niezależne?
- Jak oceniasz liczebności oczekiwane w komórkach pod kątem zastosowania testu χ²?

### Próby zależne `jmv::contTablesPaired`

- W ilu parach kategoria zmieniła się między pomiarami? Jak odczytujesz to z tabeli?
- O ile częściej obserwujesz zmianę w jednym kierunku niż w przeciwnym?

### Macierz korelacji `jmv::corrMatrix`

- Które dwie różne zmienne mają najsilniejszy związek według wybranego współczynnika?
- Jak sprawdzisz, czy wszystkie korelacje obliczono na podstawie tych samych obserwacji?

### Zmienne ilościowe `jmv::descriptives`

- Która z obliczonych miar najlepiej opisuje typowy wynik? Dlaczego?
- Jak oceniasz rozrzut wyników na podstawie obliczonych statystyk?

### Regresja liniowa `jmv::linReg`

- Jak zinterpretujesz współczynnik wybranej zmiennej przy pozostałych zmiennych bez zmian?
- [R²] Jaką część zmienności wyników wyjaśnia model według R²?
- [RMSE] Jak oceniasz dokładność przewidywań na podstawie RMSE w jednostkach badanej cechy?
- Jak sprawdzisz, w jakim zakresie model systematycznie zawyża lub zaniża wyniki?
- [tylko AIC] Z jakim modelem możesz porównać obliczone AIC i jak zinterpretujesz różnicę?
- [tylko BIC] Z jakim modelem możesz porównać obliczone BIC i jak zinterpretujesz różnicę?
- [AIC i BIC] Z jakim modelem możesz porównać te wartości i jak ocenisz różnice w AIC i BIC?

### Dwie wartości `jmv::logRegBin`

- Dla której kategorii odczytujesz przewidywane prawdopodobieństwo?
- Jak oceniasz przydatność modelu do rozpoznawania badanego zdarzenia?
- [tylko AIC] Z jakim modelem możesz porównać obliczone AIC i jak zinterpretujesz różnicę?
- [tylko BIC] Z jakim modelem możesz porównać obliczone BIC i jak zinterpretujesz różnicę?
- [AIC i BIC] Z jakim modelem możesz porównać te wartości i jak ocenisz różnice w AIC i BIC?

### Dwie wartości `jmv::propTest2`

- Której kategorii dotyczy odsetek porównywany z wartością odniesienia?
- O ile punktów procentowych zaobserwowany odsetek różni się od wartości odniesienia?

### N wartości `jmv::propTestN`

- Jak wyznaczysz oczekiwane liczebności z podanych proporcji i liczby obserwacji?
- W których kategoriach obserwowane liczebności najbardziej odbiegają od oczekiwanych?

### Zmienne jakościowe `jmv::qualitative`

- Które odpowiedzi uwzględniono przy obliczaniu odsetków dla poszczególnych kategorii?
- Jak sprawdzisz, czy różne zapisy tej samej odpowiedzi nie tworzą osobnych kategorii?

### Prosta korelacja `jmv::simpleCorr`

- Jak zinterpretujesz znak i wartość obliczonego współczynnika korelacji?
- Jak sprawdzisz, czy kształt związku odpowiada wybranemu współczynnikowi?

### Test t dla prób niezależnych `jmv::ttestIS`

- Na jakiej podstawie uznajesz porównywane grupy za niezależne?
- Jak duża jest różnica między grupami w jednostkach pomiaru i co oznacza w praktyce?

### Test t dla jednej próby `jmv::ttestOneS`

- Skąd pochodzi wartość hipotezy wpisana w ustawieniach testu?
- O ile wynik odbiega od wartości hipotezy w jednostkach pomiaru?

### Test t dla prób zależnych `jmv::ttestPS`

- Co uzasadnia połączenie tych pomiarów w pary?
- Jakie cechy rozkładu różnic w parach wpłynęły na wybór testu?

## Ukryte na wstążce — scatr

### Wykres współrzędnych równoległych `scatr::parcoord`

- Jakie wartości ma ta sama obserwacja na kolejnych osiach wykresu?
- Między którymi sąsiednimi osiami najczęściej zmienia się kolejność obserwacji?

### Ridgeline Plot `scatr::ridge`

- Które grupy mają najbardziej zbliżone rozkłady pod względem położenia i rozrzutu?
- Jak sprawdzisz, czy różnice w kształcie krzywych nie wynikają ze sposobu wygładzania?

## Techniczne elementy jamovi

> `jmv::empty` jest polem adnotacji. Panel pomija je przy wyborze analizy.

### Wagi `jmv::weights`

- Które wiersze mają największą wagę i jak wpływają na wynik obliczeń?
- Jak suma użytych wag ma się do liczby wierszy uwzględnionych w obliczeniach?

## Sprawdzenie i zastosowanie zmian

W katalogu głównym repozytorium wykonaj kolejno poniższe polecenia. Po pomyślnym teście
zapisz otwarte dokumenty przed ponownym uruchomieniem kontenera.

```sh
(cd client && node_modules/.bin/vitest run main/review)
LOS_PORT_PREFIX=415 docker compose -p los-review -f docker-compose.yaml -f docker/tryby.compose.yaml --profile main build jamovi
LOS_PORT_PREFIX=415 docker compose -p los-review -f docker-compose.yaml -f docker/tryby.compose.yaml --profile main up -d jamovi
```

Otwórz [wersję testową](http://localhost:41537/) i wybierz **Autorecenzja** w nagłówku wyników lub obok Pomocy w skórce Kamień.
Zmiany nie aktualizują odpowiedzi już dopisanych do raportów.
