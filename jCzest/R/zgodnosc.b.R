#' @importFrom jmvcore .
zgodnoscClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "zgodnoscClass",
    inherit = zgodnoscBase,
    private = list(

        # opis zastosowanych metod (jmvcore::metodyNew, wspólny mechanizm jUPWR) — zbierany po drodze, renderowany na końcu .run
        .metody = NULL,

        .counts = function() {
            o <- self$options
            x <- self$data[[o$var]]
            cnt <- if (optNonEmpty(o$counts)) jmvcore::toNumeric(self$data[[o$counts]]) else NULL
            gofCounts(x, cnt)
        },

        .run = function() {
            o <- self$options
            if (!optNonEmpty(o$var)) return()
            obs <- private$.counts()
            obs <- obs[!is.na(names(obs))]
            if (length(obs) < 2) {
                self$results$tests$setNote("k", "Zmienna musi mieć co najmniej 2 kategorie.")
                return()
            }
            if (sum(obs) == 0) {
                self$results$tests$setNote("n", "Brak obserwacji.")
                return()
            }

            k <- length(obs)
            one <- identical(o$mode, "oneCategory")
            if (one) {
                # one category vs the rest: collapse to two cells, chosen first,
                # so the k = 2 machinery below (binomial, Yates) applies as is
                lev <- if (optNonEmpty(o$level)) o$level else names(obs)[1]
                obs <- oneVsRest(obs, lev)
                if (is.null(obs)) {
                    self$results$tests$setNote("lv", sprintf(
                        "Kategorii „%s” nie ma w danych (mogła zostać odfiltrowana).", lev))
                    return()
                }
                p0 <- o$p0
                if (is.null(p0) || !is.finite(p0) || p0 <= 0 || p0 >= 1) {
                    self$results$tests$setNote("p0", "Wartość p₀ musi leżeć między 0 a 1 (bez końców).")
                    return()
                }
                e <- stats::setNames(sum(obs) * c(p0, 1 - p0), names(obs))
                self$results$tests$setTitle("Test dla jednej proporcji")
            } else {
                e <- gofExpected(obs, o$ratio)
                if (is.null(e)) {
                    self$results$tests$setNote("r", paste(
                        "Proporcje oczekiwane muszą być nieujemne, nie wszystkie zerowe",
                        "i podane dla każdej kategorii."))
                    return()
                }
            }

            private$.metody <- jmvcore::metodyNew()
            private$.describeData(obs, e, k)
            private$.fillProps(obs, e)
            private$.assumptionNotice(obs, e)
            private$.fillTests(obs, e)
            ci <- if (one) private$.fillEstimate(obs, e) else NULL
            private$.fillEffSize(obs, e)

            if (isTRUE(o$plot)) {
                if (one) {
                    self$results$plot$setTitle(if (is.null(ci)) "Proporcja"
                                               else "Proporcja z przedziałem ufności")
                    self$results$plot$setState(list(
                        type = "one", level = names(obs)[1], est = obs[[1]] / sum(obs),
                        lower = if (is.null(ci)) NA_real_ else ci[["lower"]],
                        upper = if (is.null(ci)) NA_real_ else ci[["upper"]],
                        p0 = o$p0, var = o$var))
                    private$.metody$add("Wykres",
                        "Udział wybranej kategorii (p̂)%s; linia przerywana oznacza p₀.",
                        if (is.null(ci)) "" else " z przedziałem ufności Cloppera-Pearsona")
                } else {
                    self$results$plot$setState(list(obs = obs, e = e, var = o$var))
                    private$.metody$add("Wykres", "Słupki obserwowane obok oczekiwanych dla każdej kategorii (liczności).")
                }
            }
            private$.metody$render(self$results$metody)
        },

        # k = number of categories of the variable (before collapsing)
        .describeData = function(obs, e, k = length(obs)) {
            o <- self$options
            m <- private$.metody
            n <- sum(obs)
            m$add("Dane", "Zmienna „%s”, liczba kategorii: %d, w kolejności poziomów; N = %s (braki pominięte).",
                  o$var, k, base::format(n, big.mark = " ", scientific = FALSE))
            m$addIf(optNonEmpty(o$counts), "Dane",
                    "Dane zagregowane: liczności z kolumny „%s”.", o$counts)
            if (identical(o$mode, "oneCategory"))
                m$add("Dane", paste(
                    "Udział jednej kategorii: „%s” (%s z %s) wobec pozostałych kategorii łącznie;",
                    "wartość hipotetyczna p₀ = %.3f."),
                    jmvcore::htmlEscape(names(obs)[1]),
                    base::format(obs[[1]], big.mark = " ", scientific = FALSE),
                    base::format(n, big.mark = " ", scientific = FALSE), o$p0)
            else
                m$add("Dane", "Proporcje oczekiwane (wagi z panelu znormalizowane do 1): %s.",
                      paste(sprintf("„%s” %.3f", jmvcore::htmlEscape(names(obs)), e / n), collapse = ", "))
        },

        .fillProps = function(obs, e) {
            t <- self$results$props
            n <- sum(obs)
            res <- gofResiduals(obs, e)
            for (i in seq_along(obs))
                t$addRow(rowKey = names(obs)[i], values = list(
                    level = names(obs)[i],
                    obs = obs[[i]], obsProp = obs[[i]] / n,
                    expCount = e[[i]], expProp = e[[i]] / n,
                    resid = res[[i]]))
            if (isTRUE(self$options$resid) && !identical(self$options$mode, "oneCategory"))
                private$.metody$add("Post-hoc", paste(
                    "Skorygowane reszty standaryzowane: (O − E) / √(E (1 − p)), w przybliżeniu N(0, 1);",
                    "|z| &gt; 1.96 (α = 0.05) wskazuje kategorie odstające od oczekiwań."))
        },

        # ten sam warunek co przy teście niezależności — przybliżenie χ² wymaga E >= 5
        .assumptionNotice = function(obs, e) {
            if (length(obs) == 2) return()   # dla 2 kategorii liczymy test dokładny
            a <- checkAssumptionE(e)
            private$.metody$add("Testy", paste(
                "Warunek stosowalności χ² sprawdzany automatycznie: wszystkie E ≥ 1",
                "i najwyżej 20%% kategorii z E &lt; 5 (Cochran) — tu %s."),
                if (isTRUE(a$ok)) "spełniony" else "niespełniony (ostrzeżenie nad wynikami)")
            if (isTRUE(a$ok)) return()
            msg <- sprintf(paste(
                "%d z %d kategorii (%.0f%%) ma liczebność oczekiwaną < 5,",
                "a najmniejsza wynosi %.2f — przybliżenie χ² jest zawodne.",
                "Rozważ połączenie kategorii%s."),
                a$nBelow5, a$nCells, a$pctBelow5, a$minExpected,
                if (!is.null(multinomExact(obs, e))) " albo dokładny test wielomianowy" else "")
            self$results$insert(1, jmvcore::Notice$new(
                self$options, name = ".assumption",
                type = jmvcore::NoticeType$WARNING, content = msg))
        },

        .fillTests = function(obs, e) {
            o <- self$options
            t <- self$results$tests
            k <- length(obs); n <- sum(obs)
            m <- private$.metody

            if (k == 2) {
                # dwie kategorie: test dwumianowy jest DOKŁADNY, więc jest domyślny
                p0 <- e[[1]] / n
                b <- binomGof(obs, p0, o$hypothesis)
                t$addRow(rowKey = "bin", values = list(
                    test = "Test dwumianowy (dokładny)", stat = obs[[1]], df = NA_integer_, p = b$p))
                # ktora kategoria jest testowana i wobec jakiego p0 — bez tego
                # wartosc statystyki (licznosc) nie ma odniesienia
                one <- identical(o$mode, "oneCategory")
                m$add("Testy", paste(
                    "%s → dokładny test dwumianowy: statystyka = liczba obserwacji",
                    "w kategorii „%s” (%s) wobec p₀ = %.3f; hipoteza alternatywna: %s."),
                    if (one) "Jedna kategoria wobec reszty" else "Dwie kategorie",
                    names(obs)[1], if (one) "wybranej" else "pierwszej", p0,
                    switch(o$hypothesis, greater = "udział większy niż p₀",
                           less = "udział mniejszy niż p₀", "udział różny od p₀ (dwustronna)"))
                if (isTRUE(o$chiSqCorr)) {
                    # chisq.test applies Yates only to 2×2 matrices, never to a
                    # goodness-of-fit vector (correct = TRUE was silently ignored)
                    x2y <- sum(pmax(0, abs(as.vector(obs) - e) - 0.5)^2 / e)
                    t$addRow(rowKey = "cc", values = list(
                        test = "χ² z poprawką ciągłości", stat = x2y,
                        df = 1L, p = stats::pchisq(x2y, 1, lower.tail = FALSE)))
                    m$add("Testy", "χ² zgodności z poprawką ciągłości Yatesa, df = 1.")
                }
                if (identical(o$mode, "oneCategory") && isTRUE(o$zTest)) {
                    z <- propZ(obs[[1]], n, p0, o$hypothesis)
                    t$addRow(rowKey = "z", values = list(
                        test = "Test z dla proporcji", stat = z$z, df = NA_integer_, p = z$p))
                    m$add("Testy", paste(
                        "Test z dla jednej proporcji: z = (p̂ − p₀) / √(p₀(1 − p₀) / N),",
                        "przybliżenie normalne bez poprawki ciągłości."))
                }
            } else {
                r <- chiSqGof(obs, e)
                t$addRow(rowKey = "chi", values = list(
                    test = "χ² zgodności", stat = r$stat, df = r$df, p = r$p))
                t$setNote("N", sprintf("N = %s.", base::format(n, big.mark = " ", scientific = FALSE)))
                m$add("Testy", "Liczba kategorii: %d → χ² zgodności Pearsona, df = k − 1 = %d.", k, r$df)
                if (isTRUE(o$chiSqCorr))
                    t$setNote("cc", "Poprawka ciągłości dotyczy wyłącznie dwóch kategorii.")
            }

            # in one-category mode the multinomial test duplicates the binomial one
            if (isTRUE(o$exact) && !identical(o$mode, "oneCategory")) {
                me <- multinomExact(obs, e)
                if (is.null(me))
                    t$setNote("ex", "Dokładny test wielomianowy jest wykonalny tylko dla małych N i niewielu kategorii.")
                else {
                    # exact test: no statistic and no df by definition, blank cells (a numeric NA is shown as NaN)
                    t$addRow(rowKey = "mx", values = list(
                        test = "Dokładny test wielomianowy", stat = "", df = "", p = me$p))
                    m$add("Testy", paste(
                        "Dokładny test wielomianowy: p = suma prawdopodobieństw wszystkich układów",
                        "liczności nie bardziej prawdopodobnych niż obserwowany (%s układów)."),
                        base::format(me$nStates, big.mark = " ", scientific = FALSE))
                }
            }
        },

        # one-category mode: p-hat, with confidence interval(s) only when
        # requested; returns the Clopper-Pearson interval for the plot (or NULL)
        .fillEstimate = function(obs, e) {
            o <- self$options
            t <- self$results$estimate
            x <- obs[[1]]; n <- sum(obs)
            lvl <- o$ciWidth / 100
            for (col in c("ciLower", "ciUpper"))
                t$getColumn(col)$setSuperTitle(sprintf("%s%% przedział ufności", o$ciWidth))
            if (!isTRUE(o$ci)) {
                t$addRow(rowKey = "est", values = list(
                    level = names(obs)[1], x = as.integer(x), n = as.integer(n),
                    est = x / n, p0 = o$p0))
                return(NULL)
            }
            methods <- c(clopperPearson = "Cloppera-Pearsona")
            if (isTRUE(o$zTest)) methods <- c(methods, wilson = "Wilsona")
            out <- NULL
            for (mth in names(methods)) {
                ci <- propCI(x, n, lvl, o$hypothesis, mth)
                if (is.null(out)) out <- ci
                t$addRow(rowKey = mth, values = list(
                    level = names(obs)[1], x = as.integer(x), n = as.integer(n),
                    est = x / n, p0 = o$p0, method = methods[[mth]],
                    ciLower = ci[["lower"]], ciUpper = ci[["upper"]]))
            }
            private$.metody$add("Przedział ufności",
                "%s%% przedział ufności dla p: Cloppera-Pearsona (dokładny, zgodny z testem dwumianowym)%s.%s",
                o$ciWidth,
                if (isTRUE(o$zTest)) " oraz Wilsona (zgodny z testem z)" else "",
                if (o$hypothesis == "notequal") ""
                else " Przy hipotezie jednostronnej przedział jest jednostronny.")
            out
        },

        .fillEffSize = function(obs, e) {
            if (!isTRUE(self$options$effSize)) return()
            t <- self$results$effsize
            if (identical(self$options$mode, "oneCategory")) {
                p <- obs[[1]] / sum(obs); p0 <- self$options$p0
                h <- cohensH(p, p0)
                interp <- if (!is.finite(h)) "" else if (abs(h) < 0.2) "poniżej małego"
                          else if (abs(h) < 0.5) "mały" else if (abs(h) < 0.8) "średni" else "duży"
                t$addRow(rowKey = "h", values = list(measure = "h Cohena", value = h, interp = interp))
                t$addRow(rowKey = "d", values = list(measure = "Różnica p̂ − p₀", value = p - p0, interp = ""))
                private$.metody$add("Wielkość efektu", paste(
                    "h Cohena = 2·asin(√p̂) − 2·asin(√p₀); interpretacja |h| wg progów Cohena:",
                    "mały 0.20, średni 0.50, duży 0.80. Różnica p̂ − p₀ w jednostkach proporcji."))
                return()
            }
            w <- cohensW(obs, e)
            interp <- if (!is.finite(w)) "" else if (w < 0.1) "poniżej słabego"
                      else if (w < 0.3) "słaby" else if (w < 0.5) "umiarkowany" else "silny"
            t$addRow(rowKey = "w", values = list(measure = "w Cohena", value = w, interp = interp))
            private$.metody$add("Wielkość efektu",
                "w Cohena = √(χ² / N); interpretacja wg progów Cohena: słaby 0.10, umiarkowany 0.30, silny 0.50.")
        },

        .plot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st)) return(FALSE)
            if (identical(st$type, "one")) {
                df <- data.frame(kategoria = st$level, p = st$est,
                                 lo = st$lower, hi = st$upper, stringsAsFactors = FALSE)
                p <- ggplot2::ggplot(df, ggplot2::aes(x = kategoria, y = p)) +
                    ggplot2::geom_col(fill = theme$fill[2], colour = theme$color[1], width = 0.5)
                if (is.finite(st$lower))
                    p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0.15,
                                                    colour = theme$color[1])
                p <- p +
                    ggplot2::geom_hline(yintercept = st$p0, linetype = "dashed", colour = theme$color[1]) +
                    ggplot2::annotate("text", x = 0.5, y = st$p0, label = sprintf("p₀ = %.3f", st$p0),
                                      hjust = 0, vjust = -0.5) +
                    ggplot2::scale_y_continuous(limits = c(0, 1)) +
                    ggplot2::labs(x = st$var, y = "Udział (p̂)") +
                    ggtheme
                print(p)
                return(TRUE)
            }
            df <- data.frame(
                kategoria = rep(names(st$obs), 2),
                typ = rep(c("Obserwowane", "Oczekiwane"), each = length(st$obs)),
                n = c(as.vector(st$obs), as.vector(st$e)),
                stringsAsFactors = FALSE)
            df$kategoria <- factor(df$kategoria, levels = names(st$obs))
            df$typ <- factor(df$typ, levels = c("Obserwowane", "Oczekiwane"))
            p <- ggplot2::ggplot(df, ggplot2::aes(x = kategoria, y = n, fill = typ)) +
                ggplot2::geom_col(colour = theme$color[1], position = ggplot2::position_dodge(width = 0.8), width = 0.7) +
                ggplot2::labs(x = st$var, y = "Liczność", fill = NULL) +
                ggtheme + ggplot2::theme(legend.position = "bottom")
            print(p)
            TRUE
        }
    )
)
