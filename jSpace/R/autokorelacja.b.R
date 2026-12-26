#' @importFrom jmvcore .
autokorelacjaClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "autokorelacjaClass",
    inherit = autokorelacjaBase,
    private = list(
        .run = function() {
            o <- self$options
            if (is.null(o$x) || is.null(o$y) || is.null(o$wartosc))
                return()

            zmienne <- c(o$x, o$y, o$wartosc, unlist(o$trend))
            d <- lapply(zmienne, function(v)
                jmvcore::toNumeric(self$data[[v]]))
            d <- do.call(cbind, d)
            ok <- rowSums(!is.finite(d)) == 0
            pominiete <- sum(!ok)
            d <- d[ok, , drop = FALSE]
            n <- nrow(d)
            if (n < 10)
                stop(sprintf("Za mało danych: kompletnych obserwacji: %d, wymagane co najmniej 10.", n), call. = FALSE)
            x <- d[, 1]
            y <- d[, 2]
            w <- d[, 3]
            if (stats::sd(w) == 0)
                stop(sprintf("«%s» ma tę samą wartość we wszystkich punktach, więc autokorelacji nie da się obliczyć.", o$wartosc), call. = FALSE)

            wStopniach <- all(abs(x) <= 180) && all(abs(y) <= 90)
            if (o$uklad == "geo" && !wStopniach)
                stop(sprintf("Współrzędne «%s» i «%s» wykraczają poza zakres stopni. Wybierz współrzędne płaskie.", o$x, o$y), call. = FALSE)
            geo <- o$uklad == "geo" || (o$uklad == "auto" && wStopniach)
            xyz <- wspDoOdleglosci(x, y, geo)
            jedn <- if (geo) "km" else "jednostki współrzędnych"

            # residuals of a linear regression: the spatial structure that is
            # left after the explanatory variables
            serie <- list(list(klucz = "wartosc", nazwa = o$wartosc, x = w))
            if (length(o$trend) > 0) {
                X <- cbind(1, d[, -(1:3), drop = FALSE])
                dop <- stats::lm.fit(X, w)
                if (n - dop$rank < 5)
                    stop("Za mało obserwacji w stosunku do liczby zmiennych wyjaśniających.", call. = FALSE)
                reszty <- dop$residuals
                if (stats::sd(reszty) < 1e-9 * stats::sd(w))
                    stop("Zmienne wyjaśniające opisują wartości bezbłędnie, więc nie ma reszt do zbadania.", call. = FALSE)
                serie[[2]] <- list(klucz = "reszty",
                                   nazwa = paste("Reszty:", o$wartosc),
                                   x = reszty)
            }

            tab <- self$results$moran
            if (o$sasiedztwo == "knn") {
                k <- min(o$k, n - 1)
                if (k < o$k)
                    tab$setNote("k", sprintf(
                        "Użyto k = %d, bo tyle innych punktów jest w danych.", k))
                s <- sasiedziKnn(xyz, k)
            } else {
                if (o$promien <= 0)
                    stop("Promień musi być większy od zera.", call. = FALSE)
                s <- paryWPromieniu(xyz,
                    if (geo) lukNaCieciwe(o$promien) else o$promien)
                if (is.null(s))
                    stop("W tym promieniu jest zbyt wiele par punktów. Podaj mniejszy promień.", call. = FALSE)
                if (length(s$i) == 0)
                    stop(sprintf("Żaden punkt nie ma sąsiada w promieniu %s (%s). Podaj większy promień.", base::format(o$promien), jedn), call. = FALSE)
                bez <- n - length(unique(s$i))
                if (bez > 0)
                    tab$setNote("bez", sprintf(
                        "Punkty bez sąsiadów w promieniu: %d.", bez))
            }

            set.seed(o$ziarno)
            for (sr in serie) {
                m <- moranTest(sr$x, s, o$permutacje)
                tab$addRow(rowKey = sr$klucz, values = list(
                    zmienna = sr$nazwa, n = n, I = m$I, EI = m$EI, sd = m$sd,
                    z = m$z, p = m$p))
            }

            ost <- serie[[length(serie)]]
            if (o$wykresMorana) {
                z <- ost$x - mean(ost$x)
                lag <- srednieSasiadow(z, s)
                maSasiada <- which(!is.na(lag))
                nach <- stats::coef(stats::lm(lag ~ z))[[2]]
                # at most 5000 points in the state: it is saved in the .omv
                pkt <- if (length(maSasiada) > 5000)
                    sort(sample(maSasiada, 5000)) else maSasiada
                self$results$wykresM$setState(list(
                    z = z[pkt], lag = lag[pkt], nach = nach,
                    srLag = mean(lag, na.rm = TRUE) -
                        nach * mean(z[maSasiada]),
                    nazwa = ost$nazwa,
                    podpis = if (length(pkt) < length(maSasiada))
                        sprintf("Losowe %d z %d punktów",
                                length(pkt), length(maSasiada)) else NULL))
            }

            if (o$wykresWariogram) {
                # own seed: the plot must not depend on the other options
                set.seed(o$ziarno)
                pkt <- if (n > 2000) sort(sample.int(n, 2000)) else seq_len(n)
                para <- t(utils::combn(length(pkt), 2))
                od <- sqrt(rowSums((xyz[pkt[para[, 1]], , drop = FALSE] -
                                    xyz[pkt[para[, 2]], , drop = FALSE])^2))
                if (geo)
                    od <- cieciwaNaLuk(od)
                maks <- if (o$maksOdl > 0) o$maksOdl else max(od) / 3
                if (!any(od > 0 & od <= maks))
                    stop(sprintf("Brak par punktów w odległości do %s (%s). Podaj większą największą odległość wariogramu.", base::format(maks), jedn), call. = FALSE)
                wg <- do.call(rbind, lapply(serie, function(sr)
                    cbind(wariogram(od, sr$x[pkt], para, o$klasy, maks),
                          seria = sr$nazwa, war = stats::var(sr$x))))
                self$results$wykresW$setState(list(
                    wg = wg, serie = vapply(serie, `[[`, "", "nazwa"),
                    jedn = jedn, podpis = if (length(pkt) < n)
                        sprintf("Losowe %d z %d punktów", length(pkt), n)
                        else NULL))
            }

            if (o$metody) {
                me <- jmvcore::metodyNew()
                me$add("Dane", "Wartość: „%s”; współrzędne: „%s”, „%s” (%s); N = %d, pominięte niekompletne obserwacje: %d.",
                       o$wartosc, o$x, o$y,
                       if (geo) "geograficzne, odległości po powierzchni kuli w km"
                       else "płaskie, odległości euklidesowe", n, pominiete)
                if (length(o$trend) > 0)
                    me$add("Model", "Reszty z regresji liniowej zmiennej „%s” względem: %s.",
                           o$wartosc, paste(unlist(o$trend), collapse = ", "))
                if (o$sasiedztwo == "knn")
                    me$add("Testy", "Sąsiedzi: %d najbliższych punktów, wagi 1/k.", k)
                else
                    me$add("Testy", "Sąsiedzi: punkty w promieniu %s (%s), wagi równe w obrębie sąsiadów punktu (suma 1).",
                           base::format(o$promien), jedn)
                me$add("Testy", "I Morana z testem permutacyjnym: %d losowych przestawień wartości między punktami, ziarno %d, wartość p dwustronna.",
                       o$permutacje, o$ziarno)
                me$addIf(length(o$trend) > 0, "Testy",
                         "Dla reszt przestawiane są reszty, dlatego wartość p jest przybliżona.")
                me$addIf(o$wykresMorana, "Wykres", "Wykres Morana: odchylenie wartości od średniej i średnia tych odchyleń u sąsiadów, z prostą regresji.")
                me$addIf(o$wykresWariogram, "Wykres", "Wariogram: połowa średniego kwadratu różnicy wartości w parach punktów, w %d klasach odległości; linia przerywana: wariancja.", o$klasy)
                me$render(self$results$metody)
            }
        },

        .moranPlot = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s))
                return(FALSE)
            ggplot2::ggplot(data.frame(z = s$z, lag = s$lag),
                            ggplot2::aes(x = z, y = lag)) +
                ggplot2::geom_hline(yintercept = 0, linetype = "dashed",
                                    color = theme$color[1], alpha = 0.5) +
                ggplot2::geom_vline(xintercept = 0, linetype = "dashed",
                                    color = theme$color[1], alpha = 0.5) +
                ggplot2::geom_point(color = theme$color[1],
                                    alpha = if (length(s$z) > 1000) 0.2 else 0.6,
                                    size = 1.6) +
                ggplot2::geom_abline(slope = s$nach, intercept = s$srLag,
                                     color = theme$color[2], linewidth = 0.9) +
                ggplot2::labs(x = paste0(s$nazwa, " (odchylenie od średniej)"),
                              y = "Średnie odchylenie u sąsiadów",
                              caption = s$podpis) +
                ggtheme
        },

        .wariogramPlot = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s))
                return(FALSE)
            wg <- s$wg
            wg$seria <- factor(wg$seria, levels = s$serie)
            linie <- unique(wg[c("seria", "war")])
            p <- ggplot2::ggplot(wg, ggplot2::aes(x = odl, y = gamma)) +
                ggplot2::geom_hline(data = linie, linetype = "dashed",
                    ggplot2::aes(yintercept = war), color = theme$color[1]) +
                ggplot2::geom_line(color = theme$color[2], linewidth = 0.7) +
                ggplot2::geom_point(color = theme$color[2], size = 2.4)
            # the residuals vary much less than the values: separate scales
            if (length(s$serie) > 1)
                p <- p + ggplot2::facet_wrap(~ seria, scales = "free_y")
            p + ggplot2::expand_limits(x = 0, y = 0) +
                ggplot2::labs(x = sprintf("Odległość (%s)", s$jedn),
                              y = "Semiwariancja",
                              caption = s$podpis) +
                ggtheme
        }
    )
)
