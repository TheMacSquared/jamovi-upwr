# Regresja

Grupa **Analizy → Regresja**: zależności między zmiennymi ilościowymi
oraz modele zmiennej zależnej.

## Korelacja

Dwie zmienne: jeden wiersz ze współczynnikiem, wartością p i przedziałem
ufności. Więcej zmiennych: macierz korelacji. Współczynniki: r Pearsona,
ρ Spearmana, τ-b Kendalla. Opcje: wykres rozrzutu, gwiazdki przy wynikach
istotnych.

**Korelacja cząstkowa** (przy kontroli innych zmiennych) znajduje się
w tym samym menu.

## Regresja liniowa

Regresja prosta i wieloraka. Predyktory **ilościowe** i **jakościowe**
(dla jakościowych: poziom odniesienia). Wyniki: współczynniki
z przedziałami ufności, R², test modelu; opcje: współczynniki
standaryzowane β, tabela ANOVA modelu, AIC i BIC. Przy jednym predyktorze:
wykres rozrzutu z prostą regresji.

**Założenia**: normalność reszt, wykres Q-Q, reszty względem wartości
dopasowanych, autokorelacja (Durbin-Watson), współliniowość (VIF),
odległość Cooka. Zapis do arkusza: wartości przewidywane, reszty.

## Regresja logistyczna

Podgrupa **Regresja logistyczna**:

- **Dwie kategorie**: zmienna zależna dwupoziomowa z wybraną kategorią
  „zdarzenie”. Wyniki: ilorazy szans, tabela klasyfikacji (z ustawianym
  progiem), krzywa ROC.
- **Porządkowa** i **Wielomianowa**: modele dla zmiennej zależnej
  o wielu kategoriach.
