# Przedziały ufności

Grupa **Analizy → Przedziały ufności**: **estymacja** przedziałowa
parametrów populacji. Testowanie hipotez znajduje się w osobnych grupach
(np. [Testy t](04-testy-t.md)).

## Dostępne analizy

| Podgrupa | Analiza | Zastosowanie |
|---|---|---|
| Średnie | Średnia | jedna próba, także osobno w grupach; także mediana i średnia ucięta |
| Średnie | Różnica średnich | dwie grupy niezależne; d Cohena z przedziałem |
| Średnie | Średnia różnic | dwa pomiary tych samych jednostek |
| Proporcje | Proporcja | udział jednej kategorii (Wilsona, Cloppera-Pearsona) |
| Proporcje | Różnica proporcji | dwie grupy niezależne (Newcombe’a) |
| Korelacja i regresja | Korelacja | r Pearsona lub ρ Spearmana |
| Korelacja i regresja | Regresja liniowa | wyraz wolny i nachylenie |
| Dydaktyka | Jak działa bootstrap | losowanie prób krok po kroku, zbieżność |

## Metoda przedziału

Metody domyślne są klasyczne (np. przedział t-Studenta dla średniej).
Sekcja **Zaawansowane → Bootstrap**: przedział **bootstrapowy**
(percentylowy, BCa), liczba losowań B, ziarno generatora (powtarzalność
wyników), histogram rozkładu bootstrapowego.

## Jak działa bootstrap

Analiza dydaktyczna: kolejne próby losowane ze zwracaniem, rozkład
otrzymanych statystyk oraz stabilizacja przedziału wraz ze wzrostem liczby
losowań.
