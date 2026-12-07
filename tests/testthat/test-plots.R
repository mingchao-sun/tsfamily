suppressMessages(library(ggplot2))
draw <- function(d, ...) {
    o <- tsdescOptions$new(...)
    a <- tsdescClass$new(options = o, data = d)
    a$run()
    a
}

test_that("both plots are drawn", {
    d <- read.csv(datafile("seatbelts.csv"), stringsAsFactors = TRUE)
    a <- draw(d, series = c("drivers", "front"), time = "month", acfPlot = TRUE)
    f <- tempfile(fileext = ".png"); grDevices::png(f, 640, 480); on.exit(grDevices::dev.off())
    p <- a$.__enclos_env__$private
    expect_true(p$.plotSeries(a$results$tsPlot, theme_bw(), NULL))
    expect_true(p$.plotAcf(a$results$acfFig, theme_bw(), NULL))
})

test_that("text time columns of jamovi's ID type can be moved into the time box", {
    for (a in c("tsdesc", "tsunit", "tsreg", "tsits", "tsvar", "tscoint")) {
        f <- testthat::test_path("..", "..", "jamovi", paste0(a, ".u.yaml"))
        skip_if_not(file.exists(f))
        skip_if_not_installed("yaml")
        u <- yaml::read_yaml(f)
        supplier <- u$children[[1]]
        expect_identical(supplier$type, "VariableSupplier")
        expect_true("id" %in% supplier$permitted)
    }
})
