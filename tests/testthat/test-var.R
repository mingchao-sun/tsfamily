cd <- read.csv(datafile("canada.csv"), stringsAsFactors = TRUE)
Y <- as.matrix(cd[, c("e", "prod", "rw", "U")])
run <- function(...) tsvar(data = cd, series = c("e", "prod", "rw", "U"), exog = NULL, time = "quarter", ...)

test_that("estimates, roots, impulse responses and variance shares equal the vars package", {
    skip_if_not_installed("vars")
    for (det in c("constant", "trend", "none")) {
        v <- vars::VAR(Y, p = 2, type = c(constant = "const", trend = "both", none = "none")[[det]])
        f <- ts_var_fit(Y, 2, det)
        for (eq in colnames(Y)) {
            co <- summary(v)$varresult[[eq]]$coefficients
            expect_equal(sort(unname(f$B[, eq])), sort(unname(co[, 1])), tolerance = 1e-8)
            expect_equal(sort(unname(sqrt(f$sigma[eq, eq] * diag(f$XtXi)))), sort(unname(co[, 2])), tolerance = 1e-8)
        }
        expect_equal(ts_var_roots(f), vars::roots(v), tolerance = 1e-8)
        a <- ts_var_irf(f$A, f$sigma, 8)
        b <- vars::irf(v, n.ahead = 8, ortho = TRUE, boot = FALSE)$irf
        for (imp in colnames(Y)) expect_equal(unname(t(a[, imp, ])), unname(b[[imp]]), tolerance = 1e-8)
        d <- ts_var_fevd(f, 8)
        w <- vars::fevd(v, n.ahead = 8)
        for (r in colnames(Y)) expect_equal(unname(t(d[r, , ])), unname(w[[r]]), tolerance = 1e-8)
    }
})

test_that("Granger F test equals the comparison of nested regressions", {
    f <- ts_var_fit(Y, 3, "constant")
    X <- f$X
    drop_ <- grep("^(rw|U) [(]lag", colnames(X))
    full <- lm.fit(X, f$y[, "e"]); small <- lm.fit(X[, -drop_], f$y[, "e"])
    stat <- ((sum(small$residuals^2) - sum(full$residuals^2)) / 6) / (sum(full$residuals^2) / (nrow(X) - ncol(X)))
    expect_equal(ts_var_granger(f, "e", c("rw", "U"))$f, stat, tolerance = 1e-8)
})

test_that("lag order selection uses a common sample and generalised responses match the first Cholesky shock", {
    s <- ts_var_select(Y, 4)
    expect_equal(nrow(s), 5)
    expect_equal(s$ll[3], { f <- ts_var_fit(Y, 2, start = 4); -f$T / 2 * (log(det(f$sigmaML)) + 4 * log(2 * pi) + 4) })
    f <- ts_var_fit(Y, 2)
    g <- ts_var_irf(f$A, f$sigma, 5, "gen"); o <- ts_var_irf(f$A, f$sigma, 5, "orth")
    expect_equal(g[, 1, ], o[, 1, ])
    expect_equal(ts_var_irf(f$A, f$sigma, 5, cumulative = TRUE)[2, 3, 6], sum(o[2, 3, ]))
})

test_that("bootstrap intervals are reproducible and bracket most responses", {
    f <- ts_var_fit(Y, 2)
    a <- ts_var_boot(Y, f, 6, B = 100, seed = 5)
    b <- ts_var_boot(Y, f, 6, B = 100, seed = 5)
    expect_equal(a, b)
    est <- unname(ts_var_irf(f$A, f$sigma, 6))
    expect_true(all(a$lo <= a$hi))
    expect_gt(mean(est >= a$lo - 1e-12 & est <= a$hi + 1e-12), 0.8)
})

test_that("a simulated one-way causal system is recovered", {
    set.seed(11)
    n <- 600; x <- y <- numeric(n)
    for (t in 2:n) { x[t] <- 0.5 * x[t - 1] + rnorm(1); y[t] <- 0.3 * y[t - 1] + 0.6 * x[t - 1] + rnorm(1) }
    r <- tsvar(data = data.frame(x = x, y = y), series = c("x", "y"), exog = NULL, time = NULL, lagMethod = "sbic", irfPlot = FALSE)
    g <- r$granger$asDF
    expect_lt(g$p[g$eq == "y"], 0.001)
    expect_gt(g$p[g$eq == "x"], 0.01)
    expect_equal(r$equations$asDF$k, c(3, 3))
})

test_that("the analysis runs with every option", {
    r <- run(lagMethod = "fixed", lags = 2, det = "trend", seasonal = TRUE, irfTable = TRUE, irfPlot = TRUE, fevdPlot = TRUE, horizon = 4, boot = 60)
    expect_equal(nrow(r$stab$asDF), 8)
    expect_equal(nrow(r$irf$asDF), 4 * 4 * 5)
    expect_equal(nrow(r$fevd$asDF), 16)
    expect_equal(nrow(r$granger$asDF), 16)
    expect_equal(nrow(r$lm$asDF), 2)
    expect_equal(unname(rowSums(r$fevd$asDF[, 3:6])), rep(1, 16))
    r <- run(logs = TRUE, difference = TRUE, irfCI = FALSE, irfType = "gen", irfTable = TRUE, cumulative = TRUE, horizon = 3)
    expect_equal(r$equations$asDF$n[1] + 0, r$equations$asDF$n[4] + 0)
    ex <- tsvar(data = cd, series = c("e", "U"), exog = "rw", time = "quarter", irfPlot = FALSE)
    expect_true("rw" %in% ex$coef$asDF$term)
})

test_that("unsuitable input is rejected", {
    d <- cd; d$copy <- d$e * 2
    expect_error(tsvar(data = d, series = c("e", "copy"), exog = NULL, time = "quarter"), "collinear|singular")
    expect_error(tsvar(data = cd, series = c("e", "U"), exog = "e", time = "quarter"), "both endogenous")
})

test_that("VAR plots are drawn", {
    suppressMessages(library(ggplot2))
    a <- tsvarClass$new(options = tsvarOptions$new(series = c("e", "prod", "rw", "U"), time = "quarter", boot = 60, fevdPlot = TRUE), data = cd)
    a$run()
    f <- tempfile(fileext = ".png"); grDevices::png(f, 800, 600); on.exit(grDevices::dev.off())
    p <- a$.__enclos_env__$private
    expect_true(p$.plotIrf(a$results$irfFig, theme_bw(), NULL))
    expect_true(p$.plotFevd(a$results$fevdFig, theme_bw(), NULL))
})
