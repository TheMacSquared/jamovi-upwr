skip_if_not_installed("jEksplor")

# TRUE where the image restored after a change of `option` is not redrawn
restored <- function(run, arrays, key, option) {
    old <- run()
    for (name in arrays) old[[name]]$get(key = key)$.setPath("old.png")
    fresh <- run()
    status <- jamovi.coms.AnalysisStatus$ANALYSIS_COMPLETE
    for (name in arrays) fresh[[name]]$fromProtoBuf(old[[name]]$asProtoBuf(status = status), option, character())
    vapply(stats::setNames(arrays, arrays), function(name) isTRUE(fresh[[name]]$get(key = key)$isFilled()), NA)
}

test_that("plots of quantitative variables are redrawn only for their own options", {
    jmvcore:::initProtoBuf()
    arrays <- c("hist", "box", "qq", "ecdf", "lorenz")
    run <- function() jEksplor:::ilosciowe(data = ToothGrowth, vars = "len", splitBy = "supp",
        hist = TRUE, box = TRUE, qq = TRUE, ecdf = TRUE, lorenz = TRUE)
    for (option in c("sd", "skew", "sw", "layout", "metody"))
        expect_true(all(restored(run, arrays, "len", option)), info = option)
    expect_equal(names(which(!restored(run, arrays, "len", "dens"))), "hist")
    for (option in c("violin", "dot", "boxMean"))
        expect_equal(names(which(!restored(run, arrays, "len", option))), "box", info = option)
    for (option in c("vars", "splitBy", "theme", "palette", "decSymbol"))
        expect_false(any(restored(run, arrays, "len", option)), info = option)
})

test_that("plots of qualitative variables are redrawn only for their variables", {
    jmvcore:::initProtoBuf()
    d <- data.frame(a = factor(rep(c("x", "y"), 10)), b = factor(rep(c("p", "q"), each = 10)))
    run <- function() jEksplor:::jakosciowe(data = d, vars = "a", splitBy = "b", bar = TRUE, mosaic = TRUE)
    for (option in c("pcCol", "pcRow", "summary", "metody"))
        expect_true(all(restored(run, c("bars", "mosaics"), "a", option)), info = option)
    for (option in c("vars", "splitBy", "layer"))
        expect_false(any(restored(run, c("bars", "mosaics"), "a", option)), info = option)
})
