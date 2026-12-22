# exporting a plot, with and without its background (see Analysis$.savePart())

makeAnalysis <- function() {
    options <- jmvcore::Options$new(requiresData = FALSE)
    results <- jmvcore::Group$new(options = options, name = "results")
    results$add(jmvcore::Image$new(options = options, name = "plot",
        width = 400, height = 300, renderFun = ".plot"))
    TestAnalysis <- R6::R6Class(inherit = jmvcore::Analysis,
        private = list(.plot = function(image, ...) {
            graphics::plot.new()
            graphics::points(0.5, 0.5)
            TRUE
        }))
    TestAnalysis$new(package = "jmvcore", name = "transparent-test",
        version = c(1, 0, 0), options = options, results = results)
}

export <- function(part, ext) {
    path <- tempfile(fileext = ext)
    makeAnalysis()$.savePart(path = path, part = part, format = "", silent = TRUE)
    path
}

cornerAlpha <- function(path) {
    img <- png::readPNG(path)
    if (dim(img)[3] < 4) 1 else img[1, 1, 4]
}

test_that("a png is exported on white, or transparent when asked for", {
    skip_if_not_installed("png")
    expect_equal(cornerAlpha(export("plot", ".png")), 1)
    expect_equal(cornerAlpha(export("plot/?transparent", ".png")), 0)
})

test_that("an svg is exported on white, or transparent when asked for", {
    skip_if_not(capabilities("cairo"))
    background <- function(path)
        any(grepl("<rect[^>]*(100%, 100%, 100%|rgb\\(255)", readLines(path)))
    expect_true(background(export("plot", ".svg")))
    expect_false(background(export("plot/?transparent", ".svg")))
})
