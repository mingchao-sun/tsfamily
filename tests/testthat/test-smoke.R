rd <- function(f) read.csv(datafile(f), stringsAsFactors = TRUE)

test_that("series check counts values and reads time labels", {
    d <- rd("seatbelts.csv")
    d$drivers[1] <- NA
    r <- tsdesc(data = d, series = c("drivers", "front"), time = "month")
    tab <- r$overview$asDF
    expect_equal(tab$n, c(191L, 192L))
    expect_equal(tab$missing, c(0L, 0L))
    expect_equal(tab$first, c("1969-02", "1969-01"))
    expect_equal(tab$last, c("1984-12", "1984-12"))
    expect_equal(r$timeInfo$asDF$value, c("Monthly", "1969-01", "1984-12", "192", "0"))
    expect_equal(r$lb$asDF$q[2], unname(Box.test(d$front, 24, "Ljung-Box")$statistic))
})

test_that("series check reports gaps and interior missing values", {
    d <- rd("seatbelts.csv")[-c(10, 11), ]
    d$front[30] <- NA
    r <- tsdesc(data = d, series = "front", time = "month")
    g <- r$gaps$asDF
    expect_equal(nrow(g), 2)
    expect_match(g$what[1], "2 period")
    expect_true(all(is.na(r$lb$asDF$q)))
})

test_that("transformations, table of autocorrelations and plots", {
    d <- rd("denmark.csv")
    r <- tsdesc(data = d, series = c("LRM", "LRY"), time = "quarter", diff = 1, seasonalDiff = TRUE, acfTable = TRUE, acfPlot = TRUE, acfLags = 6)
    expect_equal(r$overview$asDF$n, c(50L, 50L))
    a <- r$acf$asDF
    expect_equal(nrow(a), 12)
    x <- diff(diff(d$LRM, 4))
    expect_equal(a$ac[1:6], drop(acf(x, 6, plot = FALSE)$acf)[-1])
})

test_that("unit root analysis runs with all tests and all deterministic terms", {
    d <- rd("nelson_plosser.csv")
    for (det in c("none", "constant", "trend")) {
        r <- tsunit(data = d, series = c("realgnp", "unemploy"), time = "year", det = det, adf = TRUE, dfgls = TRUE, pp = TRUE, kpss = TRUE, za = TRUE)
        tab <- r$tests$asDF
        expect_equal(nrow(tab), 2 * 2 * if (det == "none") 2 else 5)
        expect_false(anyNA(tab$stat))
        expect_equal(nrow(r$summary$asDF), 2)
    }
    expect_true(all(nzchar(tab$brk[tab$test == "Zivot-Andrews"])))
})

test_that("gaps stop the unit root tests", {
    d <- rd("denmark.csv")[-20, ]
    expect_error(tsunit(data = d, series = "LRM", time = "quarter"), "missing from the data")
})

test_that("every sample data set can be read", {
    for (f in list.files(file.path(root, "data"), "[.]csv$", full.names = TRUE))
        expect_gt(nrow(read.csv(f)), 50)
})
