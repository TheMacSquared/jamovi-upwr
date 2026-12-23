skip_if_not_installed("jANOVA")

test_that("plots of means are redrawn only when the means or bars change", {
    jmvcore:::initProtoBuf()
    d <- transform(ToothGrowth, dose = factor(dose))
    run <- function() jANOVA:::anova(data = d, dep = "len", factors = c("supp", "dose"), plotMeans = TRUE)
    status <- jamovi.coms.AnalysisStatus$ANALYSIS_COMPLETE
    restored <- function(option) {
        old <- run()
        old$plotMeans$get(key = "dose")$.setPath("old.png")
        fresh <- run()
        fresh$plotMeans$fromProtoBuf(old$plotMeans$asProtoBuf(status = status), option, character())
        isTRUE(fresh$plotMeans$get(key = "dose")$isFilled())
    }
    for (option in c("eta", "omega", "norm", "homog", "desc", "qq", "showPairs", "metody"))
        expect_true(restored(option), info = option)
    for (option in c("dep", "factors", "ss", "alpha", "postHoc", "welch", "errorBars", "palette"))
        expect_false(restored(option), info = option)
})
