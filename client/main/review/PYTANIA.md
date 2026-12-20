# Autorecenzja w LOS-stat

Ten plik zawiera pytania dla studenta. Program pobiera je podczas budowania klienta.

## Jak edytować

1. Wyszukaj nazwę analizy lub jej klucz, np. `jRegr::korelacja`. Nie zmieniaj klucza w nagłówku.
2. Pod nagłówkiem dopisz pytanie w osobnym wierszu, zaczynając od myślnika i spacji. Przykład poniżej.
3. Zmień brzmienie pytania, przestaw wiersze lub usuń cały wiersz. Kolejność na liście jest kolejnością w panelu.
4. Pusta sekcja korzysta z pytań ogólnych. Pierwsze własne pytanie zastępuje zestaw ogólny dla tej analizy.

> - Co zmieniłoby się w Twojej interpretacji po usunięciu jednej obserwacji?

Pytanie bez etykiety pojawia się zawsze po skonfigurowaniu analizy. Etykieta w nawiasach kwadratowych
ogranicza pytanie do wskazanego ustawienia. Skopiuj ją z innego wiersza **tej samej analizy**.
Możesz użyć jej wielokrotnie. Nowy rodzaj warunku wymaga zmiany w [questions.ts](questions.ts).
Własne uwagi zaczynaj od `>`. Student widzi wyłącznie tekst pytań, bez formatowania Markdown.

Warunki znajdziesz m.in. przy ANOVA, przedziałach dla średniej, regresji i wykresach.
Analizy oparte na samych parametrach mogą pokazać pytania bez wyboru kolumn. Dalsze sekcje obejmują wykresy, moduły opcjonalne,
moduły wewnętrzne i analizy ukryte. Umieszczenie modułu w spisie nie instaluje go w programie.

## Zestaw wspólny

### Pytania ogólne `ogólne`

- Jakie pytanie badawcze ma rozstrzygnąć ta analiza?
- Jakie założenia wynikają ze sposobu zebrania danych?
- Jakiego wniosku nie można wyciągnąć z tych wyników?

## Eksploracja

### Zmienne ilościowe `jEksplor::ilosciowe`

- [grupy] Jak liczebność i rozrzut w grupach wpływają na porównanie?
- [cała próba] Czy wspólny opis całej próby może ukrywać różnice między grupami?
- [histogram] Jak zmiana szerokości klas histogramu mogłaby zmienić obraz rozkładu?
- [pudełkowy bez histogramu] Co oznaczają punkty poza wąsami i jak sprawdzisz ich pochodzenie?
- [bez wykresów] Jakie cechy rozkładu mogą pozostać niewidoczne w tabeli?
- Która miara najlepiej opisuje typową obserwację i dlaczego?

### Zmienne jakościowe `jEksplor::jakosciowe`

- Kogo uwzględniasz w mianowniku przy obliczaniu odsetków?
- Jak zmieniłby się wniosek, gdyby wszystkie braki odpowiedzi przypadały na najmniej liczną kategorię?

### Szereg rozdzielczy `jEksplor::szereg`

- Co tracisz, zastępując dokładne wartości przedziałami?
- Które obserwacje zmieniłyby klasę po niewielkim przesunięciu granic i jak wpłynęłoby to na obraz rozkładu?

## Rozkłady

### Rozkład dwumianowy `distrACTION::BinomialDistribution`

- Co w tym doświadczeniu jest jedną próbą, a co sukcesem?
- Co mogłoby sprawić, że po pierwszym sukcesie szansa kolejnego się zmieni?

### Rozkład χ² `distrACTION::Chi2Distribution`

- Skąd bierze się liczba stopni swobody w Twoim przykładzie?
- Jak zmieni się pole na prawo od ustalonej dodatniej wartości, gdy zwiększysz liczbę stopni swobody?

### Rozkład wykładniczy `distrACTION::ExponentialDistribution`

- W jakiej jednostce mierzysz czas i jak wyrażasz w niej intensywność zdarzeń?
- Co model przewiduje dla dalszego czasu oczekiwania po godzinie bez zdarzenia i na ile to realistyczne?

### Rozkład F `distrACTION::FDistribution`

- Któremu składnikowi ilorazu odpowiada każda z dwóch liczb stopni swobody?
- Jak po odwróceniu ilorazu zapiszesz to samo zdarzenie za pomocą nierówności?

### Rozkład gamma `distrACTION::GammaDistribution`

- Jaką wielkość opisujesz i dlaczego ujemne wartości są wykluczone?
- Jak zmieni się typowa wartość zmiennej po podwojeniu parametru intensywności przy stałym kształcie?

### Rozkład geometryczny `distrACTION::GeometricDistribution`

- Jaką wartość przyjmie zmienna, jeśli sukces nastąpi od razu?
- Jak zapiszesz zdarzenie „pierwsze trzy próby zakończyły się porażką” w wybranej konwencji liczenia?

### Rozkład ujemny dwumianowy `distrACTION::NegBinomialDistribution`

- Co ustalasz przed rozpoczęciem doświadczenia i kiedy kończysz próby?
- Jaka jest najmniejsza możliwa wartość licznika w Twoim przykładzie i jaki przebieg prób ją daje?

### Rozkład normalny `distrACTION::Normaldistribution`

- Ile odchyleń standardowych od średniej leży wybrany próg i w którą stronę?
- Jakie wartości model dopuszcza mimo ich fizycznej niemożliwości i czy ma to znaczenie dla obliczanego prawdopodobieństwa?

### Rozkład Poissona `distrACTION::PoissonDistribution`

- Na jaki czas lub obszar przypada oczekiwana liczba zdarzeń?
- Co w badanym procesie mogłoby powodować występowanie zdarzeń seriami i jak wpłynęłoby to na ocenę modelu?

### Rozkład t `distrACTION::TDistribution`

- Jak liczba stopni swobody wiąże się z danymi w Twoim przykładzie?
- Dlaczego przy małej liczbie stopni swobody ta sama odległość od zera daje inne prawdopodobieństwo w ogonie niż w standardowym rozkładzie normalnym?

### Rozkład Weibulla `distrACTION::WeibullDistribution`

- Jak przy wybranym parametrze kształtu zmienia się z wiekiem chwilowe ryzyko awarii sprawnego urządzenia?
- Jaki mechanizm zużycia lub wczesnych usterek mógłby wyjaśnić taki przebieg ryzyka?

## Przedziały ufności

### Jak działa bootstrap `jCI::cibootstrap`

- Co losujesz ze zwracaniem i dlaczego ta sama obserwacja może pojawić się kilka razy?
- Którego problemu z doborem pierwotnej próby nie rozwiąże nawet milion powtórzeń?

### Korelacja `jCI::cicorrelation`

- Jak różni się interpretacja zależności na obu krańcach przedziału ufności?
- Czy przedział obejmuje korelacje na tyle słabe, że zmieniłyby Twój wniosek praktyczny?

### Różnica proporcji `jCI::cidiffprop`

- Od której proporcji odejmujesz którą i co oznacza ujemny wynik?
- Jak oba krańce przedziału przełożysz na różnicę liczby zdarzeń na 100 osób w każdej grupie?

### Średnia `jCI::cionemean`

- [średnia] Średnią jakiej populacji próbujesz oszacować na podstawie tej próby?
- [mediana] Co oznacza mediana w badanej populacji i dlaczego chcesz oszacować właśnie ją?
- [mediana] Jak przesunięcie kilku największych wyników jeszcze wyżej wpłynęłoby na medianę próby?
- [średnia ucięta] Które obserwacje pomijasz przy wybranym stopniu obcięcia i jak uzasadniasz ten wybór?
- [średnia ucięta] Jak zmienia się interpretacja oszacowania po odrzuceniu skrajnych wartości z obu końców próby?
- [średnia] Dlaczego przedział dla średniej może być wąski mimo dużych różnic między pojedynczymi wynikami?

### Średnia różnic `jCI::cipairedmeans`

- Jak definiujesz różnicę w parze i co w tej kolejności oznacza poprawa?
- Czy na obu krańcach przedziału dla średniej zmiany decyzja o zastosowaniu metody byłaby taka sama?

### Proporcja `jCI::ciproportion`

- Jak określasz zbiorowość w mianowniku i które osoby z tej zbiorowości trafiają do licznika?
- Jaką decyzję podejmiesz przy dolnej, a jaką przy górnej granicy przedziału dla proporcji?

### Regresja liniowa `jCI::ciregression`

- Jak zinterpretujesz nachylenie w jednostkach obu zmiennych?
- Jakie zmiany średniej odpowiedzi przy wzroście predyktora o jednostkę są zgodne z przedziałem dla nachylenia?

### Różnica średnich `jCI::citwomeans`

- Co oznacza dodatnia różnica przy przyjętej kolejności grup?
- Jaką najmniejszą różnicę uznasz za ważną w praktyce i gdzie ten próg leży względem przedziału?

## Testy t

### Jedna próba `jTestyT::ttestone`

- Skąd pochodzi wartość odniesienia i dlaczego jest właściwa dla tej populacji?
- Jaki parametr porównujesz z wartością odniesienia w wybranym teście?

### Próby sparowane `jTestyT::ttestpaired`

- Co łączy wyniki w każdej parze i co zapewnia niezależność różnych par?
- Jak pojedyncza para z bardzo dużą zmianą może wpłynąć na wynik wybranego testu?

### Dwie grupy `jTestyT::ttesttwo`

- Co stanowi jedną niezależną obserwację? Czy pomiary można połączyć w pary lub serie?
- [oba testy t] Pokazano dwa testy t. Który wynik uznasz za główny i kiedy podjęto tę decyzję?
- [jednorodność włączona] Włączono ocenę jednorodności wariancji. Co poza wartością p mówi o rozrzucie w grupach?
- [jednorodność wyłączona] Na jakiej podstawie oceniasz, czy rozrzut w grupach jest podobny?
- [tylko Welch] Jak test Welcha uwzględnia nierówne wariancje? Czy uwzględnia też zależność między pomiarami?
- [Mann–Whitney] Co oznacza wynik testu Manna–Whitneya, jeśli rozkłady różnią się kształtem?
- [jednostronny] Kiedy ustalono kierunek hipotezy? Co oznaczałby efekt o przeciwnym znaku?
- Jak kolejność grup wpływa na znak efektu? Co wynik oznacza w praktyce?

## ANOVA

### ANOVA `jANOVA::anova`

- Co stanowi jedną niezależną obserwację? Czy pomiary można połączyć w pary lub serie?
- [rangowy] Co porównuje wybrany test rangowy? Jak na interpretację wpływają różne kształty rozkładów?
- [Dunn] Które różnice między grupami można uzasadnić porównaniami Dunna po poprawce Holma?
- [rangowy] Co o sile związku mówi ε² i jak oceniasz jego znaczenie w tym badaniu?
- [ART] Co w tej analizie oznacza efekt czynnika po wyrównaniu danych i zastąpieniu ich rangami?
- [porównania ART] Jakie wnioski o parach grup uzasadniają porównania na rangach i czego nie mówią o różnicach w jednostkach pomiaru?
- [Welch] Dlaczego wybrano wariant Welcha? Którego problemu w projekcie badania on nie rozwiąże?
- [jednorodność włączona] Włączono ocenę jednorodności wariancji. Co poza wartością p mówi o rozrzucie w grupach?
- [jednorodność wyłączona] Na jakiej podstawie oceniasz, czy rozrzut w grupach jest podobny?
- [interakcje] Jak zmieni się interpretacja efektów głównych, jeśli występuje interakcja?
- [bez porównań] Czy sam test F pozwala wskazać konkretne pary różniących się grup?
- [porównania] Które różnice można uzasadnić porównaniami po teście F? Jak uwzględniono liczbę porównań?
- [miara efektu] Co oznacza wybrana miara wielkości efektu? Jak oceniasz praktyczne znaczenie tej wartości?
- [bez miary efektu] Jak duża jest różnica w jednostkach pomiaru? Jaka różnica miałaby znaczenie w tym badaniu?

### ANOVA powtórzonych pomiarów `jANOVA::anovarm`

- Które pomiary pochodzą od tej samej jednostki i jak rozpoznajesz ją w danych?
- Jakie różne przebiegi indywidualne mogłyby dać ten sam układ średnich w kolejnych pomiarach?

### MANCOVA `jmv::mancova`

- Dlaczego warto rozpatrywać te zmienne zależne łącznie?
- Jakiego wniosku o pojedynczej zmiennej nie da się uzasadnić samym wynikiem testu wielowymiarowego?

## Regresja

### Korelacja `jRegr::korelacja`

- [Pearson] Co przemawia za opisem zależności liniowej współczynnikiem Pearsona?
- [Kendall] Jak interpretujesz zgodność i niezgodność par w τ-b Kendalla?
- [Spearman] Dlaczego porównujesz rangi metodą Spearmana? Czy związek jest monotoniczny?
- [wykres] Spójrz na wykres. Czy skupiska punktów lub pojedyncze obserwacje mogą zmieniać interpretację?
- [bez wykresu] Wykres rozrzutu jest wyłączony. Jakie układy punktów mogą dać podobną wartość współczynnika?
- [macierz] Ile par porównujesz? Co to zmienia przy interpretacji małych wartości p?
- [para z przedziałem] Jakie siły związku są zgodne z przedziałem ufności?
- [para bez przedziału] Jak oceniasz niepewność oszacowania siły związku?
- Jaka trzecia zmienna mogłaby wyjaśnić związek? Na co pozwala wnioskować schemat badania?

### Regresja liniowa `jRegr::liniowa`

- [ilościowe] Jaką zmianę średniego wyniku przewiduje model przy wzroście wybranego predyktora ilościowego o jednostkę i co pozostaje stałe?
- [jakościowe] Które kategorie porównuje wybrany współczynnik i co oznacza jego znak?
- [tylko jakościowe] Jak zmiana kategorii odniesienia wpłynie na współczynniki i przewidywane wartości dla poszczególnych grup?
- [tylko ilościowe] Dla jakich wartości predyktora przewidywanie wymaga już ekstrapolacji?

### Regresja logistyczna — dwie kategorie `jRegr::logistyczna`

- Które zdarzenie modelujesz i jak odwrócenie kodowania zmieni znak współczynnika?
- Dlaczego ten sam iloraz szans może oznaczać różne zmiany prawdopodobieństwa u dwóch osób?

### Korelacja cząstkowa `jmv::corrPart`

- Co uzasadnia kontrolowanie właśnie tej zmiennej w badanym związku?
- Jak wyjaśnisz różnicę między korelacją prostą a cząstkową bez przypisywania zmiennym roli przyczynowej?

### Wielomianowa `jmv::logRegMulti`

- Która kategoria jest punktem odniesienia i jakie dwie kategorie porównujesz w wybranym współczynniku?
- Co po zmianie kategorii odniesienia stanie się z przewidywanymi prawdopodobieństwami?

### Porządkowa `jmv::logRegOrd`

- Co uzasadnia przyjętą kolejność kategorii odpowiedzi?
- Jak w tym badaniu rozumiesz założenie proporcjonalnych szans dla kolejnych progów odpowiedzi?

## Częstości

### Tabela kontyngencji `jCzest::tabela`

- Na jakie dwa różne pytania odpowiadają procenty liczone wierszami i kolumnami?
- W której komórce obserwowana liczebność najbardziej odbiega od oczekiwanej przy niezależności i w którą stronę?

### Próby zależne `jCzest::zalezne`

- Co oznaczają dwie przeciwne zmiany kategorii u tych samych osób?
- Jak to możliwe, że wiele osób zmieniło kategorię, a odsetki w obu pomiarach są identyczne?

### Jedna zmienna `jCzest::zgodnosc`

- Skąd pochodzą oczekiwane proporcje i dlaczego pasują do badanego zjawiska?
- Która kategoria najbardziej przyczynia się do rozbieżności z oczekiwanym rozkładem i jak to oceniasz?

### Analiza log-liniowa `jmv::logLinear`

- Jaką zależność między kategoriami dopuszcza wybrany składnik modelu?
- Jak zmieni się interpretacja związku dwóch zmiennych, jeśli zależy on od poziomu trzeciej?

## Czynnik

### Konfirmacyjna analiza czynnikowa `jmv::cfa`

- Jakie założenie teoretyczne uzasadnia przypisanie pozycji do konkretnych czynników?
- Który element modelu najtrudniej obronić na podstawie danych i jak sprawdzisz proponowaną zmianę na nowej próbie?

### Eksploracyjna analiza czynnikowa `jmv::efa`

- Co przemawia za zachowaniem właśnie tylu czynników?
- Którą pozycję najtrudniej przypisać do jednego czynnika i co w jej treści może to tłumaczyć?

### Analiza głównych składowych `jmv::pca`

- Co stanie się z pierwszą składową, jeśli wszystkie wartości jednej zmiennej pomnożysz przez 100, jak przy zamianie metrów na centymetry? Jak to uzasadnisz na podstawie macierzy użytej w analizie?
- Które cechy obserwacji najtrudniej będzie odtworzyć po ograniczeniu liczby składowych?

### Analiza rzetelności `jmv::reliability`

- Które pozycje wymagają odwrócenia punktacji i z czego to wynika?
- Jak usunięcie pozycji może poprawić współczynnik rzetelności, a jednocześnie zawęzić treść skali?

## Testy permutacyjne

### Jedna próba `jperm::permtestone`

- Wokół jakiej wartości odwracasz znaki odchyleń?
- Co uzasadnia przyjęcie, że pod hipotezą zerową oba znaki odchylenia o danej wielkości są równie prawdopodobne?

### Próby sparowane `jperm::permtestpaired`

- Co wolno zamienić miejscami w obrębie pary przy hipotezie zerowej i dlaczego?
- Jaką informację stracisz, mieszając wyniki między parami?

### Dwie grupy `jperm::permtesttwo`

- Co uzasadnia wymienność etykiet grup przy hipotezie zerowej?
- Jak rozpoznajesz wynik co najmniej tak skrajny jak obserwowany przy wybranej hipotezie alternatywnej?

## Wykresy — Rozkład ilościowe

### Wykres gęstości `scatr::dens`

- Które szczegóły kształtu krzywej mogą wynikać z siły wygładzania?
- Jak odczytasz udział obserwacji w przedziale z pola pod krzywą?

### Wykres słupkowy (zmienna dyskretna) `scatr::discbar`

- Które wartości między minimum a maksimum są możliwe, choć nie wystąpiły w próbie?
- Jak zmieni się porównanie nierównych grup po przejściu od liczebności do udziałów?

### Histogram `scatr::jmvhist`

- Która cecha rozkładu może zniknąć po podwojeniu szerokości przedziałów?
- Jak przesunięcie granic klas mogłoby zmienić liczbę widocznych szczytów?

### Wykres Q-Q `scatr::qq`

- Jakie dwie wartości porównuje pojedynczy punkt na tym wykresie?
- Gdzie odchylenia od prostej są największe i co sugerują o tej części rozkładu?

### Wykres chmurowy (raincloud) `scatr::raincloud`

- Które szczegóły widoczne w pojedynczych punktach giną w wygładzonej części wykresu?
- Jak odróżnisz skupisko wielu wyników od kilku powtarzających się wartości?

## Wykresy — Rozkład jakościowe

### Wykres mozaikowy `scatr::mosaic`

- Co oznacza powierzchnia wybranego prostokąta w odniesieniu do całej próby?
- Jak wyglądałyby granice segmentów przy niezależności zmiennych?

### Wykres słupkowy (zmienna jakościowa) `scatr::stackbar`

- [liczebności] Co dokładnie zlicza każdy słupek i jak wielkość próby wpływa na porównanie kategorii?
- [procenty] Co stanowi całość, do której odnosisz udział wybranej kategorii?
- [obok siebie] Jak zmieniłby się wniosek z porównania słupków, gdyby zamiast liczebności pokazać odsetki lub odwrotnie?
- [segmenty] Jak odczytasz udział wybranego segmentu, jeśli jego początek nie leży na zerze osi?

### Mapa drzewa `scatr::treemap`

- Jaki udział w całości przedstawia wybrane pole?
- Które dwie kategorie trudno uporządkować według powierzchni i jak dokładnej odpowiedzi wymaga Twoje pytanie?

### Wykres waflowy `scatr::waffle`

- Jakiej części zbiorowości odpowiada jedna kratka?
- Co po zaokrągleniu do pełnych kratek może się stać z najmniejszą kategorią?

## Wykresy — Porównania

### Wykres pudełkowy `scatr::jmvbox`

- Co o zróżnicowaniu środkowej połowy wyników mówi długość pudełka?
- Jak odróżnisz błąd pomiaru od wiarygodnej obserwacji leżącej poza wąsami?

### Wykres punktowy grup `scatr::stripmean`

- Jak mocno nakładają się wyniki poszczególnych grup mimo różnic między średnimi?
- Które przesunięcia punktów odzwierciedlają pomiar, a które służą czytelności?

### Wykres skrzypcowy `scatr::violin`

- Co oznacza większa szerokość skrzypiec na wybranym poziomie osi?
- Na ile przekonuje Cię dodatkowy szczyt, jeśli grupa liczy tylko kilka obserwacji?

## Wykresy — Ranking

### Kolisty wykres słupkowy `scatr::circbar`

- Jakie znaczenie ma sąsiedztwo pierwszej i ostatniej kategorii na okręgu?
- Jak krzywizna wykresu wpływa na porównanie słupków po przeciwnych stronach?

### Wykres słupkowy (ranking) `scatr::jmvbar`

- Jaką wielkość porządkujesz i dlaczego nadaje się do porównania tych kategorii?
- Jak początek osi wpływa na wrażenie różnicy między dwoma najwyższymi słupkami?

### Wykres lizakowy `scatr::lollipop`

- Co oznacza odległość między końcami dwóch sąsiednich pozycji w rankingu?
- Które miejsca mogłyby się zamienić po niewielkiej zmianie danych?

### Chmura słów `scatr::wordcloud`

- Co mierzy wielkość napisu i jak ma się to do znaczenia danego słowa w badaniu?
- Jak połączenie różnych form tego samego słowa mogłoby zmienić obraz częstości?

## Wykresy — Profile

### Wykres hantlowy `scatr::dumbbell`

- Co łączy dwa końce jednego odcinka?
- Czy największa zmiana bezwzględna jest też największą zmianą względem wartości początkowej?

### Profil średnich `scatr::meanprofile`

- Co uzasadnia połączenie tych średnich w tej kolejności?
- Jakie różnice między jednostkami mogą pozostać niewidoczne w profilu średnich?

### Wykres radarowy `scatr::radar`

- Jak zakresy poszczególnych osi wpływają na kształt profilu?
- Jak zmieniłoby się pole wielokąta po przestawieniu osi bez zmiany wyników?

### Wykres nachylenia `scatr::slope`

- Co oznacza linia opadająca w kontekście mierzonej cechy?
- Jak odróżnisz zmianę miejsca w rankingu od zmiany samej wartości?

## Wykresy — Zależności

### Wykres bąbelkowy `scatr::bubble`

- Jakie trzy wielkości odczytujesz z położenia i rozmiaru bąbelka?
- Które obserwacje mogą być zasłonięte przez największe bąbelki i jak wpływa to na wniosek?

### Korelogram `scatr::corrgram`

- Jak legenda pozwala odróżnić kierunek związku od jego siły?
- Która para zmiennych wymaga obejrzenia pojedynczych obserwacji przed interpretacją korelacji i dlaczego?

### Mapa ciepła `scatr::heatmap`

- Jakie wartości reprezentują oba krańce skali barw i co oznaczają w tych danych?
- Które widoczne skupienia kolorów zależą od kolejności wierszy lub kolumn?

### Wykres sześciokątny (hexbin) `scatr::hexbin`

- Co wiadomo o obserwacjach wewnątrz jednego sześciokąta, a czego nie da się już odczytać?
- Jak zwiększenie rozmiaru komórek może wpłynąć na widoczność lokalnych skupień?

### Wykres rozrzutu `scatr::scat`

- Jaki kształt zależności najlepiej opisuje chmurę punktów?
- Która obserwacja najbardziej wpływa na Twoją ocenę kierunku związku i dlaczego?

## Wykresy — Trendy

### Wykres warstwowy `scatr::area`

- [jedna seria] Jaką wielkość przedstawia wysokość wypełnienia w wybranym punkcie osi poziomej?
- [jedna seria] Jakie założenie o zmianach między pomiarami sugeruje ciągłe wypełnienie wykresu?
- [nakładany] W których miejscach jedna seria może zasłaniać drugą i jak to wpływa na odczyt?
- [nakładany] Co oznacza przecięcie górnych granic dwóch obszarów?
- [skumulowany] Jaką wielkość odczytujesz z grubości wybranej warstwy?
- [skumulowany] Jak odróżnisz wzrost tej warstwy od przesunięcia jej przez warstwy poniżej?

### Wykres liniowy `scatr::jmvline`

- Co uzasadnia łączenie kolejnych punktów odcinkami?
- Co mogło wydarzyć się między dwoma pomiarami mimo pozornie płynnej zmiany?

## Wykresy — Inne

### Wykres Pareto `scatr::pareto`

- Ile kategorii odpowiada za połowę łącznej wartości i jak to odczytujesz?
- Jak zmieniłyby się priorytety, gdyby każde zdarzenie miało inny koszt?

## Moduł opcjonalny — jRISK

### Schemat Bernoulliego (seria binarna) `jRISK::bernoulli`

- Co w tej serii oznacza sukces i co przemawia za stałym prawdopodobieństwem sukcesu?
- Jak dwie serie z tym samym odsetkiem sukcesów mogą różnić się pod względem kolejności zdarzeń?

### Zdarzenia i warunkowanie `jRISK::eventtables`

- Która grupa pozostaje w mianowniku po uwzględnieniu warunku?
- Jak zmieni się sens pytania, gdy zamienisz miejscami zdarzenie i warunek?

### Drzewo błędów (FTA) `jRISK::fta`

- Które awarie muszą wystąpić łącznie, aby doszło do zdarzenia szczytowego?
- Jaka wspólna przyczyna mogłaby podważyć założenie niezależności zdarzeń podstawowych?

### Modele czasu życia `jRISK::lifetime`

- Od jakiego momentu liczysz czas życia i co uznajesz za awarię?
- [parametry] Jakie założenie o zmianie ryzyka awarii w czasie wynika z wybranego rozkładu i jego parametrów?
- [dane] Co wiesz o czasie życia obiektu, który nadal działał w chwili zakończenia obserwacji?

### Niezawodność systemów `jRISK::relsystem`

- Awaria którego pojedynczego elementu wystarczyłaby do zatrzymania systemu, jeśli taki element istnieje?
- Jak wspólne źródło zasilania wpływa na korzyść z zastosowania elementu zapasowego?

## Moduł opcjonalny — jSpace

### Mapa punktowa i statystyki regionalne `jSpace::geomap`

- Gdzie rozmieszczenie punktów może odzwierciedlać dostępność pomiarów zamiast natężenia zjawiska?
- Jak zmiana granic regionów mogłaby wpłynąć na porównanie wyników?

### Statystyki rastra (NDVI) `jSpace::rasterstats`

- Które piksele wchodzą do obliczeń i jak potraktowano brak danych?
- Jak dwa obszary o podobnej średniej NDVI mogą różnić się przestrzennym rozmieszczeniem roślinności?

### Klasyfikacja pokrycia terenu (k-NN / drzewo) `jSpace::satclassify`

- Które klasy pokrycia terenu najłatwiej pomylić na podstawie użytych cech?
- Jak bliskość przestrzenna pikseli treningowych i testowych może wpłynąć na ocenę trafności?

### Porównanie grup satelitów `jSpace::satgroups`

- Co decyduje o przynależności satelity do grupy i jak wiąże się to z porównywaną cechą?
- Na ile różnicę między grupami mogą tłumaczyć satelity z jednej licznej konstelacji?

### Orbita satelity (TLE / SGP4) `jSpace::tleorbit`

- Ile czasu dzieli epokę danych TLE od chwili prognozy i dlaczego to ważne?
- Jakie zdarzenie po wyznaczeniu TLE mogłoby sprawić, że obliczona pozycja satelity będzie błędna?

## Moduł wewnętrzny — jRol

### Układ całkowicie losowy `jRol::crd`

- Jakiej jednostce losowo przypisano wariant doświadczenia?
- Dlaczego kilka pomiarów na tej samej jednostce nie daje tylu niezależnych powtórzeń?

### Kwadrat łaciński `jRol::latin`

- Jakie dwa źródła zmienności reprezentują wiersze i kolumny kwadratu?
- Jak sprawdzisz rozmieszczenie każdego wariantu względem obu tych źródeł?

### Plan doświadczenia (randomizacja) `jRol::plan`

- Na którym poziomie doświadczenia losujesz przydział wariantów?
- Jakie ograniczenia terenowe trzeba uwzględnić przed losowaniem, żeby plan dało się wykonać?

### Układ losowanych bloków `jRol::rcbd`

- Co sprawia, że jednostki w jednym bloku są do siebie podobne?
- Dlaczego porównanie wariantów w obrębie bloku może być dokładniejsze niż porównanie bez blokowania?

### Split-plot (zależny) `jRol::splitplot`

- Który czynnik losowano na całych poletkach, a który na podpoletkach?
- Co stanowi niezależne powtórzenie dla czynnika A (duże poletka), a co dla czynnika B (podpoletka)?

## Moduł wewnętrzny — jPomiar

### Budżet niepewności `jPomiar::budzet`

- Jak sprowadzasz składowe podane w różnych postaciach do niepewności standardowych?
- Ograniczenie której składowej najbardziej zmniejszyłoby niepewność wyniku i dlaczego?

### Kowariancja i elipsa 2D `jPomiar::elipsa`

- Jak orientacja elipsy wiąże się ze znakiem kowariancji?
- Jakie kombinacje zmian obu wielkości odpowiadają dłuższej osi elipsy?

### Powtarzane pomiary `jPomiar::powtorzenia`

- Jakie warunki pozostawały stałe między powtórzeniami pomiaru?
- Którego źródła błędu nie ograniczysz przez uśrednienie kolejnych powtórzeń?

### Propagacja niepewności `jPomiar::propagacja`

- Na zmianę której wielkości wejściowej wynik jest najbardziej wrażliwy w punkcie pomiaru?
- Jak zależność między wielkościami wejściowymi może zwiększyć lub zmniejszyć niepewność wyniku?

## Moduł wewnętrzny — jWody

### Kontrola szeregu `jWody::hydrocheck`

- Jak odróżnisz brak pomiaru od rzeczywistego zerowego przepływu?
- Którą nietypową wartość warto porównać z zapisami z sąsiednich dni lub stacji i dlaczego?

### Przepływy charakterystyczne `jWody::hydroflow`

- Jaki okres reprezentuje wybrany przepływ charakterystyczny i jak został wyznaczony?
- Jak brak danych z okresu wezbrań wpłynąłby na różne przepływy charakterystyczne?

### Niżówki `jWody::hydrolow`

- Co uzasadnia wybrany próg niżówki dla tej rzeki?
- Jak krótki wzrost przepływu ponad próg może zmienić liczbę i długość rozpoznanych epizodów?

### Reżim i sezonowość `jWody::hydroregime`

- W której części roku przepływy są zwykle najwyższe i jaki proces mógłby to wyjaśnić?
- Jak rozpoznasz, czy sezonowy szczyt powtarza się co roku, czy wynika z kilku wyjątkowych wezbrań?

### Trendy i zmiany `jWody::hydrotrend`

- Jak wybór roku początkowego i końcowego może wpłynąć na ocenę trendu?
- Jak odróżnisz stopniową zmianę przepływów od jednorazowego przesunięcia po zmianie warunków pomiaru?

## Ukryte na wstążce — jmv

### ANCOVA `jmv::ancova`

- Dla jakiej wartości współzmiennej porównujesz grupy i czy każda grupa ma w jej pobliżu obserwacje?
- Jak zmieni się sens tego porównania, jeśli proste w grupach mają różne nachylenia?

### ANOVA `jmv::anova`

- Jakie średnie porównujesz w wybranym teście F?
- Którego wniosku o różnicy między konkretnymi grupami nie uzasadnia sam wynik testu ogólnego?

### Jednoczynnikowa ANOVA (Kruskal–Wallis) `jmv::anovaNP`

- Co oznacza wysoka średnia ranga w jednej z grup?
- Kiedy różne kształty rozkładów utrudniają interpretację wyniku jako różnicy median?

### Jednoczynnikowa ANOVA `jmv::anovaOneW`

- Co jest niezależnym powtórzeniem w każdej grupie?
- Jak połączenie nierównych liczebności i różnych wariancji wpływa na wybór wersji testu?

### ANOVA dla powtarzanych pomiarów `jmv::anovaRM`

- Jak rozpoznajesz kolejne pomiary tej samej jednostki?
- Które porównanie warunków najlepiej odpowiada na pytanie badawcze i dlaczego?

### ANOVA dla powtarzanych pomiarów (Friedman) `jmv::anovaRMNP`

- W obrębie jakiej jednostki nadajesz rangi w teście Friedmana?
- Jaką informację o wielkości zmian tracisz, zastępując wyniki rangami?

### Próby niezależne `jmv::contTables`

- Co gwarantuje, że jedna jednostka nie trafia do tabeli wielokrotnie?
- Jak małe liczebności oczekiwane wpływają na wiarygodność przybliżenia rozkładem chi-kwadrat?

### Próby zależne `jmv::contTablesPaired`

- Które komórki opisują zmianę kategorii między pomiarami?
- Co oznacza przewaga zmian w jednym kierunku nad zmianami w przeciwnym kierunku?

### Macierz korelacji `jmv::corrMatrix`

- Które pary zmiennych zamierzasz interpretować na podstawie pytania badawczego?
- Jak liczba przejrzanych korelacji wpływa na ryzyko znalezienia przypadkowo silnego związku?

### Zmienne ilościowe `jmv::descriptives`

- Która miara najlepiej opisuje typową obserwację przy tym kształcie rozkładu?
- Jak zmieni się opis rozproszenia po pominięciu najbardziej skrajnej wartości?

### Regresja liniowa `jmv::linReg`

- Jakie znaczenie w tym badaniu ma przewidywana wartość przy wszystkich predyktorach równych zero?
- Jaki układ reszt podważyłby przyjętą postać zależności?

### Dwie wartości `jmv::logRegBin`

- Dla której kategorii odpowiedzi model wyznacza prawdopodobieństwo?
- Jakie konsekwencje ma fałszywy alarm w porównaniu z przeoczeniem zdarzenia przy wyborze progu klasyfikacji?

### Dwie wartości `jmv::propTest2`

- Którą z dwóch kategorii traktujesz jako sukces i dlaczego?
- Jak zmienisz proporcję odniesienia i kierunek hipotezy po zamianie kategorii?

### N wartości `jmv::propTestN`

- Jakie liczebności wynikają z zakładanych proporcji przy tej wielkości próby?
- Co uzasadnia przyjęcie właśnie takiego rozkładu odniesienia dla tych kategorii?

### Zmienne jakościowe `jmv::qualitative`

- Czy jedna obserwacja może należeć do kilku kategorii i co to oznacza dla sumy odsetków?
- Jakie różnice ukryłoby połączenie rzadkich kategorii w jedną grupę?

### Prosta korelacja `jmv::simpleCorr`

- Jaki rodzaj zależności mierzy wybrany współczynnik?
- Jaki kształt związku mógłby dać współczynnik bliski zeru mimo wyraźnej zależności?

### Test t dla prób niezależnych `jmv::ttestIS`

- Co w schemacie badania uzasadnia traktowanie grup jako niezależnych?
- Jaką różnicę średnich otrzymujesz w jednostkach pomiaru i jakie ma ona znaczenie praktyczne?

### Test t dla jednej próby `jmv::ttestOneS`

- Jak uzasadnisz wybór średniej hipotetycznej bez odwoływania się do wyników tej próby?
- Jak zmieni się statystyka t, jeśli podwoisz liczebność próby, zachowując średnią, odchylenie standardowe i wartość odniesienia?

### Test t dla prób zależnych `jmv::ttestPS`

- Dlaczego kolejność odejmowania pomiarów ma znaczenie dla znaku statystyki t?
- Dlaczego przy ocenie założenia normalności interesuje Cię rozkład różnic w parach?

## Ukryte na wstążce — scatr

### Wykres współrzędnych równoległych `scatr::parcoord`

- Co reprezentuje jedna linia przechodząca przez wszystkie osie?
- Które zależności staną się trudniejsze do zauważenia po zmianie kolejności osi?

### Ridgeline Plot `scatr::ridge`

- Które rozkłady różnią się głównie położeniem, a które kształtem?
- Jak kolejność grup może sugerować trend, którego nie uzasadnia charakter zmiennej grupującej?

## Techniczne elementy jamovi

> `jmv::empty` jest polem adnotacji. Panel pomija je przy wyborze analizy.

### Wagi `jmv::weights`

- Co oznacza waga równa 3 dla pojedynczego wiersza w Twoich danych?
- Jak wyjaśnisz różnicę między sumą wag a liczbą niezależnie zbadanych jednostek?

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
