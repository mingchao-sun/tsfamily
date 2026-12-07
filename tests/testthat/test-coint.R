dk <- read.csv(datafile("denmark.csv"), stringsAsFactors = TRUE)
sc <- read.csv(datafile("sim_coint.csv"))
Y <- as.matrix(dk[, c("LRM", "LRY", "IBO", "IDE")])
run <- function(d, vars, ...) do.call(tscoint, list(data = d, series = vars, time = if ("quarter" %in% names(d)) "quarter" else "t", ...))

test_that("Johansen statistics and cointegrating vectors equal urca::ca.jo", {
    skip_if_not_installed("urca")
    for (tr in c(constant = "none", rconstant = "const", rtrend = "trend")) for (p in c(2, 3)) {
        mine <- names(which(c(constant = "none", rconstant = "const", rtrend = "trend") == tr))
        j <- ts_jo(Y, p, mine)
        u <- urca::ca.jo(Y, type = "trace", ecdet = tr, K = p, spec = "transitory")
        expect_equal(j$lambda, u@lambda[1:4], tolerance = 1e-8)
        expect_equal(rev(j$trace), unname(u@teststat), tolerance = 1e-8)
        e <- urca::ca.jo(Y, type = "eigen", ecdet = tr, K = p, spec = "transitory")
        expect_equal(rev(j$max), unname(e@teststat), tolerance = 1e-8)
        if (mine != "constant") expect_equal(rev(j$trace05), unname(u@cval[, "5pct"]))
        beta <- urca::cajorls(u, r = 1)$beta
        v <- ts_vecm(j, 1)$beta
        expect_equal(unname(v[seq_len(nrow(beta)), 1]), unname(beta[, 1]), tolerance = 1e-8)
    }
})

test_that("VECM equations are the least squares regression on the error correction term", {
    j <- ts_jo(Y, 2, "constant")
    m <- ts_vecm(j, 1)
    dY <- diff(Y); n <- nrow(Y)
    fit <- lm(dY[2:(n - 1), "LRM"] ~ m$ect[, 1] + dY[1:(n - 2), ])
    expect_equal(unname(coef(fit)[c(2:6, 1)]), unname(m$B[, "LRM"]), tolerance = 1e-8)
    expect_equal(length(ts_var_roots(m)), 8)
    expect_equal(ts_var_roots(m)[1:3], c(1, 1, 1), tolerance = 1e-6)
})

test_that("Engle-Granger statistic equals ADF on the regression residuals", {
    skip_if_not_installed("urca")
    e <- ts_eg(sc$y, sc[, "x", drop = FALSE], "constant", "fixed", 2)
    u <- residuals(lm(y ~ x, sc))
    expect_equal(e$stat, urca::ur.df(u, type = "none", lags = 2)@teststat[1], tolerance = 1e-8)
    expect_lt(e$p, 0.01)
    expect_equal(unname(e$coef["x"]), 2, tolerance = 0.05)
    for (det in c("constant", "trend")) for (N in 2:6)
        expect_equal(vapply(ts_eg_cv(1e7, N, det), ts_eg_p, numeric(1), N = N, det = det), c(0.01, 0.05, 0.10), tolerance = 0.04)
})

test_that("ARDL bounds statistics equal the error correction regression", {
    y <- dk$LRM; x <- as.matrix(dk[, c("LRY", "IBO")]); n <- length(y)
    r <- ts_ardl(y, x, 2, c(1, 2), 3, yname = "LRM")
    i <- 3:n
    dy <- c(NA, diff(y)); d1 <- rbind(NA, diff(x))
    U <- data.frame(dy = dy[i], y1 = y[i - 1], a = x[i - 1, 1], b = x[i - 1, 2], dy1 = dy[i - 1], da = d1[i, 1], db = d1[i, 2], db1 = d1[i - 1, 2])
    full <- lm(dy ~ ., U); small <- lm(dy ~ dy1 + da + db + db1, U)
    expect_equal(r$F, anova(small, full)$F[2], tolerance = 1e-8)
    expect_equal(r$t, summary(full)$coefficients["y1", "t value"], tolerance = 1e-8)
    expect_equal(r$ec$est[match(c("LRM (lag 1)", "LRY (lag 1)", "IBO (lag 1)", "D LRM (lag 1)", "D LRY", "D IBO", "D IBO (lag 1)", "Intercept"), r$ec$term)],
                 unname(coef(full)[c("y1", "a", "b", "dy1", "da", "db", "db1", "(Intercept)")]), tolerance = 1e-8)
    expect_equal(r$longrun$LRY$est, unname(-coef(full)["a"] / coef(full)["y1"]), tolerance = 1e-8)
    # restricted constant and trend cases include the deterministic term in the F test
    r2 <- ts_ardl(y, x, 2, c(1, 2), 2, yname = "LRM")
    U0 <- U
    expect_equal(r2$F, { s0 <- lm(dy ~ dy1 + da + db + db1 - 1, U0); anova(s0, full)$F[2] }, tolerance = 1e-8)
    r4 <- ts_ardl(y, x, 2, c(1, 2), 4, yname = "LRM")
    U$trend <- i
    expect_equal(r4$F, anova(small, lm(dy ~ ., U))$F[2], tolerance = 1e-8)
})

test_that("ARDL lag selection returns the minimum over the grid", {
    y <- dk$LRM; x <- as.matrix(dk[, c("LRY", "IBO")])
    s <- ts_ardl_select(y, x, 3, 3, "bic")
    ic <- function(p, q) { d <- ts_ardl_design(y, x, p, q, 3, start = 3); f <- lm.fit(d$X, d$y); n <- length(d$y)
        n * log(sum(f$residuals^2) / n) + log(n) * ncol(d$X) }
    g <- expand.grid(p = 1:3, a = 0:3, b = 0:3)
    all <- mapply(function(p, a, b) ic(p, c(a, b)), g$p, g$a, g$b)
    expect_equal(ic(s$p, s$q), min(all))
})

test_that("simulated bounds critical values are close to the published ones", {
    f <- ts_pss_cv("F", 3, 1); t <- ts_pss_cv("t", 3, 1)
    expect_equal(c(f$i0[2], f$i1[2]), c(4.94, 5.73), tolerance = 0.02)
    expect_equal(c(t$i0[2], t$i1[2]), c(-2.86, -3.22), tolerance = 0.02)
    expect_equal(ts_pss_cv("F", 3, 2)$i1[2], 4.85, tolerance = 0.02)
    expect_null(ts_pss_cv("t", 2, 1))
    expect_null(ts_pss_cv("F", 3, 9))
    expect_true(all(ts_pss_table$p10[ts_pss_table$stat == "F"] < ts_pss_table$p05[ts_pss_table$stat == "F"]))
})

test_that("the analysis finds the simulated cointegration and runs every option", {
    r <- run(sc, c("y", "x"), ardl = TRUE, plot = TRUE)
    expect_lt(r$egTest$asDF$p, 0.01)
    expect_gt(r$joRank$asDF$trace[1], r$joRank$asDF$trace05[1])
    b <- r$beta$asDF
    expect_equal(b$est[b$term == "x"], -2, tolerance = 0.05)
    expect_equal(r$bounds$asDF$result[1], "Level relationship")
    lr <- r$longrun$asDF
    expect_equal(lr$est[lr$term == "x"], 2, tolerance = 0.05)
    for (tr in c("none", "rconstant", "rtrend")) expect_equal(nrow(run(dk, c("LRM", "LRY", "IBO", "IDE"), joTrend = tr, rank = 2)$joRank$asDF), 4)
    for (case in c("c2", "c4", "c5")) expect_false(anyNA(run(dk, c("LRM", "LRY", "IBO"), ardl = TRUE, ardlCase = case, eg = FALSE, johansen = FALSE)$bounds$asDF$value))
    expect_equal(nrow(run(dk, c("LRM", "LRY"), ardl = TRUE, ardlLags = "fixed", ardlP = 1, ardlQ = 0)$longrun$asDF), 2)
    expect_error(run(dk, c("LRM", "LRY"), rank = 2), "below the number")
})

test_that("cointegration plot is drawn", {
    suppressMessages(library(ggplot2))
    a <- tscointClass$new(options = tscointOptions$new(series = c("y", "x"), time = "t", plot = TRUE), data = sc)
    a$run()
    f <- tempfile(fileext = ".png"); grDevices::png(f, 640, 480); on.exit(grDevices::dev.off())
    expect_true(a$.__enclos_env__$private$.plotEct(a$results$ectPlot, theme_bw(), NULL))
})

test_that("Johansen critical values with restricted terms equal urca up to eight series", {
    skip_if_not_installed("urca")
    set.seed(4)
    W <- apply(matrix(rnorm(8 * 200), 200, 8), 2, cumsum)
    colnames(W) <- paste0("v", 1:8)
    for (k in c(rconstant = "const", rtrend = "trend")) {
        mine <- if (k == "const") "rconstant" else "rtrend"
        for (type in c("trace", "eigen")) {
            u <- urca::ca.jo(W, type = type, ecdet = k, K = 2, spec = "transitory")
            j <- ts_jo(W, 2, mine)
            stem <- if (type == "trace") "trace" else "max"
            expect_equal(rev(j[[paste0(stem, "05")]]), unname(u@cval[, "5pct"]))
            expect_equal(rev(j[[paste0(stem, "01")]]), unname(u@cval[, "1pct"]))
        }
    }
})
