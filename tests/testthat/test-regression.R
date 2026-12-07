rd <- function(f) read.csv(datafile(f), stringsAsFactors = TRUE)
dk <- rd("denmark.csv")
n <- nrow(dk)
# ADL(1,1) with trend, built by hand
adl <- data.frame(y = dk$LRM[-1], x = dk$LRY[-1], x1 = dk$LRY[-n], y1 = dk$LRM[-n], trend = 2:n)
m <- lm(y ~ x + x1 + y1 + trend, adl)

test_that("coefficients and classical errors equal lm", {
    r <- tsreg(data = dk, dep = "LRM", regs = "LRY", time = "quarter", yLags = 1, xLags = 1, trend = TRUE, se = "classical")
    tab <- r$coef$asDF
    expect_equal(tab$term, c("Intercept", "LRY", "LRY (lag 1)", "LRM (lag 1)", "Trend"))
    expect_equal(tab$est, unname(coef(m)), tolerance = 1e-8)
    expect_equal(tab$se, unname(sqrt(diag(vcov(m)))), tolerance = 1e-8)
    expect_equal(r$model$asDF$n, n - 1)
    expect_equal(r$model$asDF$first, "1974Q2")
    expect_equal(r$model$asDF$r2, summary(m)$r.squared)
})

test_that("Newey-West and HC1 errors equal sandwich", {
    skip_if_not_installed("sandwich")
    X <- model.matrix(m)
    for (q in c(1, 4))
        expect_equal(unname(ts_vcov(X, residuals(m), "hac", q)),
                     unname(sandwich::NeweyWest(m, lag = q, prewhite = FALSE, adjust = TRUE)), tolerance = 1e-8)
    expect_equal(unname(ts_vcov(X, residuals(m), "hc1")), unname(sandwich::vcovHC(m, "HC1")), tolerance = 1e-8)
})

test_that("diagnostics equal lmtest and direct formulas", {
    skip_if_not_installed("lmtest")
    X <- model.matrix(m); e <- unname(residuals(m))
    for (p in c(1, 4)) expect_equal(ts_bg(e, X, p)$stat, unname(lmtest::bgtest(m, order = p)$statistic), tolerance = 1e-8)
    expect_equal(ts_bp(e, X)$stat, unname(lmtest::bptest(m)$statistic), tolerance = 1e-8)
    expect_equal(ts_dw(e), unname(lmtest::dwtest(m)$statistic), tolerance = 1e-8)
    z <- e^2; k <- length(z)
    expect_equal(ts_arch(e, 1)$stat, (k - 1) * summary(lm(z[-1] ~ z[-k]))$r.squared)
})

test_that("long-run multiplier and its delta method error", {
    r <- tsreg(data = dk, dep = "LRM", regs = "LRY", time = "quarter", yLags = 1, xLags = 1, trend = TRUE, se = "classical")
    b <- coef(m)
    lr <- (b["x"] + b["x1"]) / (1 - b["y1"])
    f <- function(v) (v[2] + v[3]) / (1 - v[4])
    g <- vapply(1:5, function(i) { h <- replace(numeric(5), i, 1e-6); (f(b + h) - f(b - h)) / 2e-6 }, numeric(1))
    expect_equal(r$longrun$asDF$est, unname(lr))
    expect_equal(r$longrun$asDF$se, sqrt(drop(t(g) %*% vcov(m) %*% g)), tolerance = 1e-6)
})

test_that("recursive residuals reproduce the residual sum of squares", {
    cs <- ts_cusum(adl$y, model.matrix(m))
    expect_equal(sum(cs$w^2), sum(residuals(m)^2), tolerance = 1e-6)
    sb <- rd("seatbelts.csv")
    r <- tsreg(data = sb, dep = "drivers", regs = "PetrolPrice", time = "month", seasonal = TRUE, cusum = TRUE)
    expect_equal(nrow(r$coef$asDF), 13)
})

test_that("seasonal dummies follow the calendar", {
    sb <- rd("seatbelts.csv")[-(1:3), ]      # starts in April
    r <- tsreg(data = sb, dep = "drivers", regs = NULL, time = "month", seasonal = TRUE, se = "classical")
    month <- factor(substr(sb$month, 6, 7))
    expect_equal(r$coef$asDF$est, unname(coef(lm(sb$drivers ~ month))), tolerance = 1e-8)
})

test_that("saved residuals go back to the original rows", {
    shuffled <- dk[c(30:n, 1:29), ]
    o <- tsregOptions$new(dep = "LRM", regs = "LRY", time = "quarter", yLags = 1, resid = TRUE)
    a <- tsregClass$new(options = o, data = shuffled)
    a$run()
    full <- rep(NA_real_, n)
    expected <- unname(residuals(lm(dk$LRM[-1] ~ dk$LRY[-1] + dk$LRM[-n])))
    ordered <- c(NA, expected)
    p <- ts_prepare(shuffled, c("LRM", "LRY"), "quarter")
    full[p$row[-1]] <- expected
    expect_equal(full, ordered[c(30:n, 1:29)])
    expect_s3_class(a$results$resid, "Output")
})

sb <- rd("seatbelts.csv")
t0 <- which(sb$month == "1983-02")
tt <- seq_len(nrow(sb)); D <- as.numeric(tt >= t0); S <- D * (tt - t0); month <- factor(substr(sb$month, 6, 7))

test_that("interrupted time series equals the hand-built segmented regression", {
    expect_equal(sb$law, D)
    r <- tsits(data = sb, dep = "drivers", control = "rear", time = "month", start = "1983-2", seasonal = TRUE, errors = "classical")
    mm <- lm(sb$drivers ~ tt + D + S + month)
    tab <- r$coef$asDF
    expect_equal(tab$est[tab$series == "drivers"], unname(coef(mm)), tolerance = 1e-8)
    expect_equal(tab$se[tab$series == "drivers"], unname(sqrt(diag(vcov(mm)))), tolerance = 1e-8)
    # the difference series equals the interactions of a pooled regression
    both <- data.frame(y = c(sb$drivers, sb$rear), g = rep(c(1, 0), each = 192), tt = rep(tt, 2), D = rep(D, 2), S = rep(S, 2), month = rep(month, 2))
    pooled <- coef(lm(y ~ g * (tt + D + S + month), both))
    expect_equal(tab$est[tab$series == "Difference" & tab$term %in% c("Level change", "Slope change")], unname(pooled[c("g:D", "g:S")]), tolerance = 1e-8)
    e <- r$effects$asDF
    expect_equal(e$when[1:3], c("At the start", "After 12 periods", "At the end"))
    expect_equal(e$est[2], unname(coef(mm)["D"] + 12 * coef(mm)["S"]))
    expect_equal(e$period[1], "1983-02")
})

test_that("Prais-Winsten recovers the simulated effect and is close to GLS", {
    s <- rd("sim_its.csv")
    r <- tsits(data = s, dep = "y", control = NULL, time = "month", start = "2020-01", errors = "ar1", diagnostics = TRUE)
    tab <- r$coef$asDF
    expect_true(abs(tab$est[3] - (-5)) < 3 * tab$se[3])
    expect_true(abs(tab$est[4] - 0.2) < 3 * tab$se[4])
    expect_true(r$diag$asDF$rho > 0.1 && r$diag$asDF$rho < 0.7)
    skip_if_not_installed("nlme")
    s$D <- as.numeric(s$t >= 61); s$S <- s$D * (s$t - 61)
    g <- nlme::gls(y ~ t + D + S, s, correlation = nlme::corAR1(form = ~t), method = "REML")
    expect_equal(tab$est, unname(coef(g)), tolerance = 0.02)
})

test_that("interventions outside the data or badly written are rejected", {
    expect_error(tsits(data = sb, dep = "drivers", control = NULL, time = "month", start = "1990-01"), "after the last")
    expect_error(tsits(data = sb, dep = "drivers", control = NULL, time = "month", start = "1983Q1"), "same format")
    expect_error(tsits(data = sb, dep = "drivers", control = NULL, time = "month", start = "1969-02"), "At least 3")
    r <- tsits(data = sb, dep = "drivers", time = NULL, start = "170", control = NULL, level = TRUE, slope = FALSE)
    expect_equal(r$effects$asDF$when, "All periods after")
})

test_that("plots of the regression analyses are drawn", {
    suppressMessages(library(ggplot2))
    f <- tempfile(fileext = ".png"); grDevices::png(f, 640, 480); on.exit(grDevices::dev.off())
    a <- tsitsClass$new(options = tsitsOptions$new(dep = "drivers", control = "rear", time = "month", start = "1983-02"), data = sb)
    a$run()
    expect_true(a$.__enclos_env__$private$.plotIts(a$results$itsPlot, theme_bw(), NULL))
    b <- tsregClass$new(options = tsregOptions$new(dep = "LRM", regs = "LRY", time = "quarter", cusum = TRUE), data = dk)
    b$run()
    expect_true(b$.__enclos_env__$private$.plotCusum(b$results$cusumPlot, theme_bw(), NULL))
})
