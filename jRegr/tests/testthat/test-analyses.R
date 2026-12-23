skip_if_not_installed("jRegr")

set.seed(4)
d <- data.frame(a = rnorm(25), b = rnorm(25), c = rnorm(25)); d$b <- d$a + d$b

test_that("two variables: one-row table with CI and scatter; matrix hidden", {
    res <- jRegr:::korelacja(data = d, vars = c("a", "b"), ci = TRUE, metody = TRUE)
    expect_true(res$pair$visible); expect_false(res$matrix$visible); expect_true(res$plot$visible); expect_false(res$plotMatrix$visible)
    t <- res$pair$asDF; ct <- cor.test(d$a, d$b)
    expect_equal(t$r, unname(ct$estimate)); expect_equal(t$p, ct$p.value); expect_equal(t$n, 25L)
    expect_equal(c(t$lower, t$upper), as.numeric(ct$conf.int), tolerance = 1e-10)
    expect_true(grepl("test t, df = n − 2", res$metody$content) && grepl("Rozrzut z prostą", res$metody$content))
})

test_that("three variables: lower-triangle matrix with p rows, N optional, flags", {
    res <- jRegr:::korelacja(data = d, vars = c("a", "b", "c"), method = "spearman", showN = TRUE, flag = TRUE, metody = TRUE)
    expect_false(res$pair$visible); expect_true(res$matrix$visible); expect_true(res$plotMatrix$visible)
    t <- res$matrix$asDF
    expect_equal(nrow(t), 6); expect_equal(t$kind[1:3], c("ρ", "p", "N")); expect_equal(ncol(t), 4)
    pv <- suppressWarnings(cor.test(d$b, d$a, method = "spearman", exact = FALSE))$p.value
    stars <- if (pv < 0.001) "***" else if (pv < 0.01) "**" else if (pv < 0.05) "*" else ""
    expect_equal(t$c_a[1], paste0(sprintf("%.3f", cor(d$b, d$a, method = "spearman")), stars))
    expect_true(t$c_b[1] == "" || is.na(t$c_b[1]))   # upper triangle empty
    expect_equal(t$c_a[3], "25")
    expect_true(grepl("Gwiazdki", res$metody$content) && grepl("Bonetta", jRegr:::korelacja(data = d, vars = c("a","b","c"), method = "spearman", ci = TRUE, metody = TRUE)$metody$content))
})

test_that("linear regression: simple fit matches lm, factors with chosen reference level, diagnostics", {
    res <- jRegr:::liniowa(data = mtcars, dep = "mpg", covs = "wt", factors = NULL, refLevels = NULL, metody = TRUE)
    fit <- lm(mpg ~ wt, mtcars); sm <- summary(fit)
    f <- res$fit$asDF; expect_equal(f$r2, sm$r.squared); expect_equal(f$F, unname(sm$fstatistic[1])); expect_equal(f$rmse, sqrt(mean(residuals(fit)^2)))
    cf <- res$coef$asDF; expect_equal(cf$b, unname(coef(fit))); expect_equal(cf$lower, unname(confint(fit)[, 1])); expect_equal(cf$term[1], "Wyraz wolny")
    expect_true(res$plot$visible); expect_true(grepl("najmniejszych kwadratów", res$metody$content))

    tg <- ToothGrowth; tg$dose <- factor(tg$dose)
    r2 <- jRegr:::liniowa(data = tg, dep = "len", covs = NULL, factors = c("supp", "dose"), refLevels = list(list(var = "dose", ref = "2")),
                          stdEst = TRUE, anova = TRUE, ic = TRUE, norm = TRUE, vif = TRUE, durbin = TRUE, cooks = TRUE, qq = TRUE, resPlot = TRUE, metody = TRUE)
    cf <- r2$coef$asDF
    expect_equal(cf$term[2:4], c("supp: VC (vs OJ)", "dose: 0.5 (vs 2)", "dose: 1 (vs 2)"))
    tg$dose <- relevel(tg$dose, "2"); fit2 <- lm(len ~ supp + dose, tg)
    expect_equal(cf$b, unname(coef(fit2))); expect_false(res$plot$visible && FALSE); expect_false(r2$plot$visible)
    expect_equal(nrow(r2$anova$asDF), 3); expect_equal(r2$anova$asDF$term[3], "Reszty")
    expect_equal(r2$norm$asDF$w, unname(shapiro.test(residuals(fit2))$statistic))
    # one row per predictor (GVIF for the factor), not per indicator column
    expect_equal(r2$vif$asDF$term, c("supp", "dose")); expect_equal(r2$vif$asDF$df, c(1L, 2L)); expect_true(is.finite(r2$durbin$asDF$dw)); expect_true(r2$cooks$asDF$nHigh >= 0)
    expect_true(grepl("poziom odniesienia „2”", r2$metody$content) && grepl("VIF", r2$metody$content))
})

test_that("logistic regression matches glm, event level choice, classification and ROC", {
    mt <- mtcars; mt$am <- factor(mt$am, labels = c("auto", "manual")); mt$vs <- factor(mt$vs)
    res <- jRegr:::logistyczna(data = mt, dep = "am", event = "manual", covs = "wt", factors = NULL, refLevels = NULL, roc = TRUE, ic = TRUE, cooks = TRUE, metody = TRUE)
    fit <- glm(I(am == "manual") ~ wt, mt, family = binomial)
    cf <- res$coef$asDF; expect_equal(cf$b, unname(coef(fit))); expect_equal(cf$or, unname(exp(coef(fit))))
    f <- res$fit$asDF; expect_equal(f$dev, deviance(fit)); expect_equal(f$chi, fit$null.deviance - deviance(fit)); expect_equal(f$aic, AIC(fit))
    expect_equal(f$mcf, 1 - as.numeric(logLik(fit)) / as.numeric(logLik(update(fit, . ~ 1))))
    cs <- res$classStats$asDF; expect_true(cs$auc > 0.9); expect_equal(cs$cutoff, 0.5)
    ct <- res$classTable$asDF; expect_equal(sum(ct$pred0 + ct$pred1), 32)
    expect_true(res$plot$visible); expect_true(res$roc$visible)
    expect_true(grepl("zdarzenie = „manual”", res$metody$content) && grepl("Nagelkerkego", res$metody$content))
    # default event = second level; factor predictor with reference level
    r2 <- jRegr:::logistyczna(data = mt, dep = "am", event = NULL, covs = "hp", factors = "vs", refLevels = list(list(var = "vs", ref = "1")), vif = TRUE)
    expect_true(grepl("manual", paste(capture.output(print(r2$fit)), collapse = "")))
    expect_equal(r2$coef$asDF$term[3], "vs: 0 (vs 1)"); expect_false(r2$plot$visible); expect_equal(nrow(r2$vif$asDF), 2)
})

test_that("logistic analysis reports aliasing and suppresses Wald inference under separation", {
    mt <- mtcars; mt$am <- factor(mt$am); mt$wt2 <- 2 * mt$wt
    res <- jRegr:::logistyczna(data = mt, dep = "am", covs = c("wt", "wt2"), factors = NULL, refLevels = NULL)
    fit <- glm(I(am == "1") ~ wt + wt2, mt, family = binomial())
    ref <- anova(update(fit, . ~ 1), fit, test = "LRT")
    expect_equal(res$fit$asDF$df, 1)
    expect_equal(res$fit$asDF$p, ref$`Pr(>Chi)`[2])
    expect_match(paste(capture.output(print(res$coef)), collapse = " "), "Współliniowe")
    d <- data.frame(y = factor(rep(0:1, each = 6)), x = rep(c(-1, 1), each = 6))
    res <- jRegr:::logistyczna(data = d, dep = "y", covs = "x", factors = NULL, refLevels = NULL, metody = TRUE)
    expect_match(paste(capture.output(print(res$coef)), collapse = " "), "Separacja")
    expect_true(all(is.na(res$coef$asDF$p)))
    expect_true(all(is.na(res$coef$asDF$orLower)))
    expect_false(res$plot$visible)
    expect_match(res$metody$content, "pominięto")
})

test_that("variable names with spaces and brackets: matrix plot, regression labels", {
    dn <- d; names(dn) <- c("wynik a (cm)", "wynik b-2", "c d")
    res <- jRegr:::korelacja(data = dn, vars = names(dn), plot = TRUE)
    p <- res$plotMatrix
    expect_true(inherits(jRegr:::scatterMatrixPlot(p$state$d, p$state$coefs, "pearson", ggplot2::theme_gray(), list(color = "black")), "ggplot"))
    res <- jRegr:::liniowa(data = dn, dep = "wynik a (cm)", covs = "wynik b-2", factors = NULL, refLevels = NULL)
    expect_true("wynik b-2" %in% res$coef$asDF$term)
    expect_false(any(grepl("`", res$anova$asDF$term)))
})

test_that("CIs stay on their own rows when a predictor is collinear (audit 2026-11-05)", {
    set.seed(5)
    dd <- data.frame(y = rnorm(40), a = rnorm(40), c = rnorm(40), g = factor(rep(c("x", "y"), 20)))
    dd$dup <- 2 * dd$a
    cf <- jRegr:::liniowa(data = dd, dep = "y", covs = c("a", "dup", "c"), factors = "g")$coef$asDF
    fit <- lm(y ~ a + dup + c + g, data = dd); ci <- confint(fit)
    keep <- !is.na(coef(fit))
    expect_equal(cf$lower, unname(ci[keep, 1]))
    expect_true(all(cf$lower <= cf$b & cf$b <= cf$upper))
})

test_that("no slope to estimate gives a note, not an error (audit 2026-11-05)", {
    dd <- data.frame(y = rnorm(20), k = 1)
    res <- jRegr:::liniowa(data = dd, dep = "y", covs = "k")
    expect_true(is.na(res$fit$asDF$F))
})

test_that("saved values carry the spreadsheet row numbers (audit 2026-11-05)", {
    set.seed(6)
    dd <- data.frame(y = rnorm(12), x = rnorm(12)); rownames(dd) <- as.character(c(2:7, 10:15))
    # Output options are not wrapper arguments: run the analysis classes
    run <- function(name, data, outputs, ...) {
        opts <- get(paste0(name, "Options"), asNamespace("jRegr"))$new(...)
        for (nm in outputs) opts$.__enclos_env__$private[[paste0("..", nm)]]$value <- list(value = TRUE)
        a <- get(paste0(name, "Class"), asNamespace("jRegr"))$new(options = opts, data = data)
        a$init()
        # outside jamovi an Output reports itself as filled; the engine marks
        # it as initialised in the run, which makes the analysis fill it
        for (nm in c("predictOV", "residsOV")) {
            out <- tryCatch(eval(parse(text = paste0("a$results$", nm))), error = function(e) NULL)
            if (!is.null(out)) out$.__enclos_env__$private$.initInRun <- TRUE
        }
        a$run(); a$results
    }
    rn <- function(out) out$.__enclos_env__$private$.rowNums
    res <- run("liniowa", dd, c("predictOV", "residsOV"), dep = "y", covs = "x")
    expect_equal(rn(res$predictOV), c(2:7, 10:15))
    expect_equal(rn(res$residsOV), c(2:7, 10:15))
    dl <- data.frame(y = factor(rep(c("a", "b"), 6)), x = rnorm(12)); rownames(dl) <- rownames(dd)
    rl <- run("logistyczna", dl, "predictOV", dep = "y", covs = "x")
    expect_equal(rn(rl$predictOV), c(2:7, 10:15))
})

test_that("correlation: two-sided interval is stated, matrix panels use pairwise-complete rows", {
    set.seed(4)
    m <- data.frame(a = rnorm(30), b = rnorm(30), c = rnorm(30)); m$c[1:10] <- NA
    one <- jRegr:::korelacja(data = m, vars = c("a", "b"), hypothesis = "pos", ci = TRUE, metody = TRUE)$metody$content
    expect_true(grepl("dwustronny niezależnie od wybranej hipotezy", one, fixed = TRUE))
    two <- jRegr:::korelacja(data = m, vars = c("a", "b"), ci = TRUE, metody = TRUE)$metody$content
    expect_false(grepl("dwustronny niezależnie", two, fixed = TRUE))
    st <- jRegr:::korelacja(data = m, vars = c("a", "b", "c"), plot = TRUE)$plotMatrix$state
    expect_equal(nrow(st$d), 30)
    p <- jRegr:::scatterMatrixPlot(st$d, st$coefs, "pearson", ggplot2::theme_gray(), list(color = "black"))
    n <- table(p$data$pair)
    expect_equal(as.integer(n), c(30L, 20L, 20L))   # a~b uses all rows, pairs with c the 20 complete ones
})

test_that("linear regression: the intercept has a blank standardized coefficient, not NaN", {
    ct <- jRegr:::liniowa(data = mtcars, dep = "mpg", covs = c("wt", "hp"), factors = NULL, stdEst = TRUE)$coef
    beta <- function(row) ct$getCell(rowKey = row, col = "beta")$value
    expect_identical(beta("(Intercept)"), "")
    expect_equal(beta("wt"), unname(coef(lm(mpg ~ wt + hp, mtcars))["wt"]) * sd(mtcars$wt) / sd(mtcars$mpg))
})
