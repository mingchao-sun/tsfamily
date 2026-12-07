frame <- function(time, y = seq_along(time)) data.frame(time = time, y = y, stringsAsFactors = TRUE)
prep <- function(time, ..., y = seq_along(time)) ts_prepare(frame(time, y), "y", "time", ...)

test_that("every supported label format is recognised", {
    expect_equal(prep(c("2020", "2021", "2022"))$freq, "annual")
    expect_equal(prep(c(2020, 2021, 2022))$freq, "annual")
    expect_equal(prep(c("2020Q4", "2021Q1"))$freq, "quarterly")
    expect_equal(prep(c("2020-12", "2021-01"))$freq, "monthly")
    expect_equal(prep(c("2020M12", "2021M01"))$freq, "monthly")
    expect_equal(prep(c("2020-01-31", "2020-02-29", "2020-03-31"))$freq, "monthly")
    expect_equal(prep(c("2020/1/6", "2020/1/13", "2020/1/20"))$freq, "weekly")
    expect_equal(prep(c("2020-01-02", "2020-01-03", "2020-01-06"))$freq, "daily")
    expect_equal(prep(1:5)$freq, "other")
    expect_equal(nrow(prep(c(1990, 1995, 2000))$gaps), 0)
})

test_that("labels are ordered by time, not as strings", {
    p <- prep(c("2020/1/10", "2020/1/9", "2020/1/8"))
    expect_equal(p$label, c("2020/1/8", "2020/1/9", "2020/1/10"))
    expect_true(p$sorted)
    expect_equal(unname(p$y[, 1]), c(3, 2, 1))
})

test_that("gaps, duplicates and bad values are found", {
    expect_equal(prep(c("2020Q1", "2020Q4"))$gaps$missing, 2L)
    expect_error(prep(c("2020-01", "2020-01")), "more than once")
    expect_error(prep(c(2020.01, 2020.02)), "Decimal")
    expect_error(prep(c("2020-01", "2020Q1")), "mixes formats")
    expect_error(prep(c("Jan 2020", "Feb 2020")), "not recognised")
    expect_error(prep(c("2020-13", "2020-14")), "not a valid")
    expect_error(prep(c("2020Q1", "2020Q2"), freq = "monthly"), "does not fit")
    expect_error(prep(c(NA, "2020"), y = c(1, 2)), "empty in row 1")
})

test_that("leading and trailing missing values are trimmed, interior ones reported", {
    p <- prep(2000:2009, y = c(NA, 2, 3, NA, 5, 6, 7, 8, NA, NA))
    s <- ts_one(p, "y")
    expect_equal(c(s$label[1], s$label[length(s$label)]), c("2001", "2007"))
    expect_equal(s$interior, "2003")
    expect_error(ts_require_complete(p, "y"), "inside the series")
})

test_that("transformations", {
    s <- list(y = exp(1:8), label = as.character(1:8))
    expect_equal(ts_transform(s, log = TRUE, d = 1)$y, rep(1, 7))
    expect_equal(ts_transform(s, log = TRUE, seasonal = TRUE, season = 4)$y, rep(4, 4))
    expect_error(ts_transform(list(y = c(0, 1), label = c("a", "b")), log = TRUE), "positive")
    expect_error(ts_transform(s, seasonal = TRUE, season = 1), "seasonal")
})
