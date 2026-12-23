skip_if_not_installed("jTestyT")

test_that("turning off Student discards the previous test rows", {
    jmvcore:::initProtoBuf()
    old <- jTestyT:::ttestone(data = sleep, vars = "extra", student = TRUE, nonpar = TRUE)
    fresh <- jTestyT:::ttestone(data = sleep, vars = "extra", student = FALSE, nonpar = TRUE)
    fresh$ttest$fromProtoBuf(old$ttest$asProtoBuf(), "student", character())
    expect_equal(nrow(fresh$ttest$asDF), 1)
    expect_match(fresh$ttest$asDF$test, "Wilcoxona")
})

test_that("plots are redrawn only when their data or test value change", {
    jmvcore:::initProtoBuf()
    run <- function() jTestyT:::ttestone(data = sleep, vars = "extra", plot = TRUE, qq = TRUE)
    restore <- function(option) {
        old <- run()
        for (name in c("plots", "qq")) old[[name]]$get(key = "extra")$.setPath("old.png")
        fresh <- run()
        for (name in c("plots", "qq")) fresh[[name]]$fromProtoBuf(old[[name]]$asProtoBuf(status = jamovi.coms.AnalysisStatus$ANALYSIS_COMPLETE), option, character())
        vapply(c(plots = "plots", qq = "qq"), function(name) isTRUE(fresh[[name]]$get(key = "extra")$isFilled()), NA)
    }
    for (option in c("student", "nonpar", "sign", "hypothesis", "desc", "norm", "metody"))
        expect_equal(restore(option), c(plots = TRUE, qq = TRUE), info = option)
    expect_equal(restore("testValue"), c(plots = FALSE, qq = TRUE))
    for (option in c("vars", "theme", "palette", "decSymbol"))
        expect_equal(restore(option), c(plots = FALSE, qq = FALSE), info = option)
})
