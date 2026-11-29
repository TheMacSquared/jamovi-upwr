skip_if_not_installed("jTestyT")

test_that("one-sample analysis fills tables and plots", {
    res <- jTestyT:::ttestone(data = sleep, vars = "extra", testValue = 0, nonpar = TRUE, desc = TRUE)
    tt <- res$ttest$asDF
    expect_equal(nrow(tt), 2)
    expect_equal(tt$p[1], t.test(sleep$extra)$p.value)
    only <- jTestyT:::ttestone(data = sleep, vars = "extra", student = FALSE, nonpar = TRUE)$ttest$asDF
    expect_equal(nrow(only), 1)
    expect_equal(only$test, "Wilcoxona (rangowanych znaków)")
})

test_that("two-group analysis: Welch, Mann-Whitney, Levene, plots", {
    res <- jTestyT:::ttesttwo(data = sleep, vars = "extra", group = "group", welch = TRUE, nonpar = TRUE,
                             homog = TRUE)
    tt <- res$ttest$asDF
    expect_equal(tt$test, c("t Studenta", "t Welcha", "Manna-Whitneya U"))
    expect_equal(tt$p[2], t.test(extra ~ group, sleep)$p.value)
    expect_equal(tt$p[1], t.test(extra ~ group, sleep, var.equal = TRUE)$p.value)
    expect_equal(nrow(res$homog$asDF), 1)
})

test_that("paired analysis on wide data", {
    w <- data.frame(przed = sleep$extra[sleep$group == 1], po = sleep$extra[sleep$group == 2])
    res <- jTestyT:::ttestpaired(data = w, pairs = list(list(i1 = "przed", i2 = "po")), nonpar = TRUE)
    tt <- res$ttest$asDF
    expect_equal(tt$p[1], t.test(w$przed, w$po, paired = TRUE)$p.value)
    expect_equal(tt$est[1], mean(w$przed - w$po))
})

test_that("opis metod: ukryty domyslnie, po wlaczeniu opisuje testy i wykres bez wynikow", {
    res <- jTestyT:::ttesttwo(data = sleep, vars = "extra", group = "group")
    expect_false(res$metody$visible)
    res <- jTestyT:::ttesttwo(data = sleep, vars = "extra", group = "group", welch = TRUE, nonpar = TRUE,
                             homog = TRUE, qq = TRUE, metody = TRUE)
    h <- res$metody$content
    expect_true(res$metody$visible)
    expect_true(grepl("„1” i „2”", h))
    expect_true(grepl("t Welcha", h) && grepl("Manna-Whitneya", h) && grepl("Levene", h))
    expect_true(grepl("Pudełkowy", h) && grepl("Przedziały ufności", h))
    expect_lt(regexpr("<b>Dane</b>", h), regexpr("<b>Testy</b>", h))
    expect_lt(regexpr("<b>Założenia</b>", h), regexpr("<b>Wykres</b>", h)); expect_false(any(c("lower", "esLower") %in% names(res$ttest$asDF)))
    expect_false(grepl(sprintf("%.3f", res$ttest$asDF$stat[1]), h))
    # nota pod tabela zostala jednozdaniowa
    expect_true(grepl("Różnica = 1 − 2\\.", paste(capture.output(print(res$ttest)), collapse = "\n")))

    one <- jTestyT:::ttestone(data = sleep, vars = "extra", testValue = 1, metody = TRUE)$metody$content
    expect_true(grepl("μ₀ = 1", one) && grepl("jednej próby", one))
    w <- data.frame(przed = sleep$extra[sleep$group == 1], po = sleep$extra[sleep$group == 2])
    pr <- jTestyT:::ttestpaired(data = w, pairs = list(list(i1 = "przed", i2 = "po")), nonpar = TRUE, metody = TRUE)$metody$content
    expect_true(grepl("„przed” − „po”", pr) && grepl("pseudomediana", pr) && grepl("SD różnic", pr))
})

test_that("a variable paired with itself and a repeated pair do not break the analysis", {
    w <- data.frame(przed = c(5, 6, 7, 8, 9, 7), po = c(6, 6, 9, 9, 11, 8))
    res <- jTestyT:::ttestpaired(data = w, pairs = list(list(i1 = "przed", i2 = "przed"), list(i1 = "przed", i2 = "po"),
                                                        list(i1 = "przed", i2 = "po")), nonpar = FALSE)
    expect_equal(nrow(res$ttest$asDF), 1)
    expect_true(grepl("Pominięto parę zmiennej z nią samą", paste(capture.output(print(res$ttest)), collapse = "\n"), fixed = TRUE))
    only <- jTestyT:::ttestpaired(data = w, pairs = list(list(i1 = "po", i2 = "po")))
    expect_equal(nrow(only$ttest$asDF), 0)
})

test_that("test znakow: dwumianowy na znakach, zera pomijane, wylaczony domyslnie", {
    x <- c(1.2, 3.4, -0.5, 2.0, 0, 5.1, 2.2, -1.0, 4.4, 0.3)
    expect_equal(nrow(jTestyT:::ttestone(data = data.frame(x = x), vars = "x")$ttest$asDF), 1)
    tt <- jTestyT:::ttestone(data = data.frame(x = x), vars = "x", student = FALSE, sign = TRUE)$ttest$asDF
    expect_equal(tt$test, "Znaków")
    expect_equal(tt$stat, 7)
    expect_equal(tt$p, binom.test(7, 9)$p.value)
    expect_equal(tt$est, median(x))
    expect_equal(tt$es, (7 - 2) / 9)
    # one-sided and the test value: differences from mu, not the raw values
    g <- jTestyT:::ttestone(data = data.frame(x = x), vars = "x", student = FALSE, sign = TRUE,
                            testValue = 1, hypothesis = "greater")$ttest$asDF
    expect_equal(g$stat, sum(x > 1))
    expect_equal(g$p, binom.test(sum(x > 1), sum(x != 1), alternative = "greater")$p.value)
    expect_equal(g$est, median(x) - 1)

    w <- data.frame(przed = sleep$extra[sleep$group == 1], po = sleep$extra[sleep$group == 2])
    pr <- jTestyT:::ttestpaired(data = w, pairs = list(list(i1 = "przed", i2 = "po")), sign = TRUE, metody = TRUE)
    tp <- pr$ttest$asDF
    d <- w$przed - w$po
    expect_equal(tp$test, c("t Studenta (pary)", "Znaków"))
    expect_equal(tp$p[2], binom.test(sum(d > 0), sum(d != 0))$p.value)
    expect_equal(tp$est[2], median(d))
    expect_match(pr$metody$content, "Test znaków")
})

test_that("test znakow: same zera daja note zamiast bledu", {
    tt <- jTestyT:::ttestone(data = data.frame(x = c(2, 2, 2)), vars = "x", testValue = 2, student = FALSE, sign = TRUE)$ttest
    expect_equal(nrow(tt$asDF), 0)
    expect_match(paste(unlist(lapply(tt$notes, function(n) n$note)), collapse = " "), "równe zeru")
})
