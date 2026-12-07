# Own base R engine against urca (bundled with jmv) on the Nelson-Plosser series.
skip_if_not_installed("urca")
d <- read.csv(datafile("nelson_plosser.csv"))
series <- lapply(c("realgnp", "unemploy", "cpi", "interest"), function(v) as.numeric(na.omit(d[[v]])))
kind <- c(none = "none", constant = "drift", trend = "trend")

test_that("ADF statistic equals urca::ur.df", {
    for (y in series) for (det in names(kind)) for (p in c(0, 1, 4))
        expect_equal(ts_adf(y, det, "fixed", p)$stat, urca::ur.df(y, type = kind[[det]], lags = p)@teststat[1], tolerance = 1e-8)
})

test_that("DF-GLS statistic and critical values equal urca::ur.ers", {
    for (y in series) for (det in c("constant", "trend")) for (p in c(1, 3)) {
        a <- ts_dfgls(y, det, "fixed", p)
        b <- urca::ur.ers(y, type = "DF-GLS", model = det, lag.max = p)
        expect_equal(a$stat, b@teststat[1], tolerance = 1e-8)
        expect_equal(round(a$cv, 2), unname(b@cval[1, ]), tolerance = 1e-8)
    }
})

test_that("KPSS statistic equals urca::ur.kpss", {
    for (y in series) for (det in c("constant", "trend")) for (q in c(2, 6))
        expect_equal(ts_kpss(y, det, q)$stat, urca::ur.kpss(y, type = c(constant = "mu", trend = "tau")[[det]], use.lag = q)@teststat[1], tolerance = 1e-8)
})

test_that("Phillips-Perron is close to stats::PP.test (trend)", {
    for (y in series) {
        q <- trunc(4 * ((length(y) - 1) / 100)^0.25)
        expect_equal(ts_pp(y, "trend", q)$stat, unname(PP.test(y)$statistic), tolerance = 1e-3)  # PP.test centres the trend and scales slightly differently
    }
})

test_that("Zivot-Andrews equals urca::ur.za over the same candidate breaks", {
    for (y in series[1:2]) for (brk in c("intercept", "trend", "both")) for (p in c(0, 2)) {
        n <- length(y)
        a <- ts_za(y, brk, "fixed", p, trim = 0.15)
        b <- urca::ur.za(y, model = brk, lag = p)
        ntrim <- floor(0.15 * n + 0.49)
        cand <- max(ntrim + p, p + 2):min(n - ntrim - 1, n - 2)
        expect_equal(a$stat, min(b@tstats[cand]), tolerance = 1e-7)
        expect_equal(a$after, cand[which.min(b@tstats[cand])])
    }
})

test_that("MacKinnon p-values agree with the critical values", {
    for (det in names(kind)) {
        cv <- ts_mackinnon_cv(1e6, det)
        expect_equal(vapply(cv, ts_mackinnon_p, numeric(1), det = det), c(0.01, 0.05, 0.10), tolerance = 0.03)
    }
})
