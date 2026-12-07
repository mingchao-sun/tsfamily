# Unit root and stationarity tests in base R: ADF, DF-GLS, Phillips-Perron, KPSS, Zivot-Andrews.
# det: "none", "constant" or "trend" (constant and linear trend).

ts_ols <- function(y, X) {
    q <- qr(X)
    if (q$rank < ncol(X)) ts_stop("The regression is singular: a variable is constant or repeats other variables.")
    b <- qr.coef(q, y)
    e <- y - drop(X %*% b)
    n <- length(y); k <- ncol(X); rss <- sum(e^2)
    V <- chol2inv(qr.R(q)) * rss / (n - k)
    list(coef = b, se = sqrt(diag(V)), resid = e, rss = rss, n = n, k = k)
}

# Approximate p-value of a Dickey-Fuller t statistic, MacKinnon (1994), one series.
# Coefficients as in statsmodels/tsa/adfvalues.py (see NOTICE.md).
ts_mackinnon_p <- function(stat, det) {
    t <- list(none     = list(star = -1.04, min = -19.04, max = Inf,  small = c(0.6344, 1.2378, 3.2496), large = c(0.4797, 9.3557, -0.6999, 3.3066)),
              constant = list(star = -1.61, min = -18.83, max = 2.74, small = c(2.1659, 1.4412, 3.8269), large = c(1.7339, 9.3202, -1.2745, -1.0368)),
              trend    = list(star = -2.89, min = -16.18, max = 0.7,  small = c(3.2512, 1.6047, 4.9588), large = c(2.5261, 6.1654, -3.7956, -6.0285)))[[det]]
    if (stat > t$max) return(1)
    if (stat < t$min) return(0)
    cf <- if (stat <= t$star) t$small * c(1, 1, 1e-2) else t$large * c(1, 1e-1, 1e-1, 1e-2)
    stats::pnorm(sum(cf * stat^(seq_along(cf) - 1)))
}

# Finite-sample critical values (1%, 5%, 10%), MacKinnon (2010), one series.
ts_mackinnon_cv <- function(n, det) {
    m <- switch(det,
        none = rbind(c(-2.56574, -2.2358, -3.627, 0), c(-1.94100, -0.2686, -3.365, 31.223), c(-1.61682, 0.2656, -2.714, 25.364)),
        constant = rbind(c(-3.43035, -6.5393, -16.786, -79.433), c(-2.86154, -2.8903, -4.234, -40.040), c(-2.56677, -1.5384, -2.809, 0)),
        trend = rbind(c(-3.95877, -9.0531, -28.428, -134.155), c(-3.41049, -4.3904, -9.036, -45.374), c(-3.12705, -2.5856, -3.925, -22.380)))
    drop(m %*% c(1, 1 / n, 1 / n^2, 1 / n^3))
}

# Regression of the Dickey-Fuller test with p lagged differences, using observations of the differenced series from 'start' + 1 on.
ts_adf_reg <- function(y, det, p, start = p) {
    dy <- diff(y)
    i <- (start + 1):length(dy)
    if (length(i) < p + 5) ts_stop("Too few observations for %d lag(s).", p)
    X <- cbind(level = y[i])
    if (det != "none") X <- cbind(X, const = 1)
    if (det == "trend") X <- cbind(X, trend = i)
    for (j in seq_len(p)) X <- cbind(X, dy[i - j])
    ts_ols(dy[i], X)
}

ts_max_lag <- function(n) min(floor(12 * (n / 100)^0.25), max(0, floor((n - 1) / 2) - 5))

# method "fixed": use 'lag'; "aic"/"bic": choose 0..maxlag on a common sample, then re-estimate on all usable observations.
ts_select_lag <- function(y, det, method, lag, maxlag) {
    if (method == "fixed") return(lag)
    pen <- function(f) if (method == "aic") 2 * f$k else log(f$n) * f$k
    ic <- vapply(0:maxlag, function(p) { f <- ts_adf_reg(y, det, p, start = maxlag); f$n * log(f$rss / f$n) + pen(f) }, numeric(1))
    which.min(ic) - 1L
}

ts_adf <- function(y, det = "constant", method = "aic", lag = 1, maxlag = ts_max_lag(length(y))) {
    p <- ts_select_lag(y, det, method, lag, maxlag)
    f <- ts_adf_reg(y, det, p)
    stat <- unname(f$coef[1] / f$se[1])
    list(stat = stat, cv = ts_mackinnon_cv(f$n, det), p = ts_mackinnon_p(stat, det), lag = p, n = f$n)
}

# Elliott, Rothenberg and Stock (1996): GLS detrending, then an ADF regression without deterministic terms.
ts_dfgls <- function(y, det = "constant", method = "aic", lag = 1, maxlag = ts_max_lag(length(y))) {
    if (det == "none") ts_stop("DF-GLS needs a constant or a trend.")
    n <- length(y)
    a <- 1 + (if (det == "constant") -7 else -13.5) / n
    Z <- if (det == "constant") matrix(1, n, 1) else cbind(1, seq_len(n))
    qd <- function(m) rbind(m[1, , drop = FALSE], m[-1, , drop = FALSE] - a * m[-n, , drop = FALSE])
    b <- ts_ols(drop(qd(matrix(y))), qd(Z))$coef
    yd <- y - drop(Z %*% b)
    p <- ts_select_lag(yd, "none", method, lag, maxlag)
    f <- ts_adf_reg(yd, "none", p)
    cv <- if (det == "constant") {
        c(-2.5658 - 1.96 / n - 10.04 / n^2, -1.9393 - 0.398 / n, -1.6156 - 0.181 / n)
    } else {
        # table of Elliott, Rothenberg and Stock for n < 50, < 100, <= 200, > 200 (the values used by urca::ur.ers)
        rbind(c(-3.77, -3.19, -2.89), c(-3.58, -3.03, -2.74), c(-3.46, -2.93, -2.64), c(-3.48, -2.89, -2.57))[
            if (n < 50) 1 else if (n < 100) 2 else if (n <= 200) 3 else 4, ]
    }
    list(stat = unname(f$coef[1] / f$se[1]), cv = cv, p = NA_real_, lag = p, n = f$n)
}

# Newey-West long-run variance with Bartlett weights (residuals have mean zero).
ts_lrvar <- function(e, q) {
    n <- length(e)
    s <- sum(e^2) / n
    for (j in seq_len(q)) s <- s + 2 * (1 - j / (q + 1)) * sum(e[(j + 1):n] * e[1:(n - j)]) / n
    s
}

# Phillips-Perron Z(t) (formulas as in Hamilton 1994, ch. 17, and Stata's pperron).
ts_pp <- function(y, det = "constant", bandwidth = 0) {
    n <- length(y) - 1
    if (n < 10) ts_stop("Too few observations for the Phillips-Perron test.")
    X <- cbind(level = y[1:n])
    if (det != "none") X <- cbind(X, const = 1)
    if (det == "trend") X <- cbind(X, trend = seq_len(n))
    f <- ts_ols(y[-1], X)
    q <- if (bandwidth > 0) bandwidth else floor(4 * (n / 100)^(2 / 9))
    g0 <- f$rss / n
    l2 <- ts_lrvar(f$resid, q)
    s <- sqrt(f$rss / (n - f$k))
    rho <- unname(f$coef[1]); se <- unname(f$se[1])
    zt <- sqrt(g0 / l2) * (rho - 1) / se - 0.5 * (l2 - g0) / sqrt(l2) * n * se / s
    zrho <- n * (rho - 1) - 0.5 * n^2 * se^2 / s^2 * (l2 - g0)
    list(stat = zt, zrho = zrho, cv = ts_mackinnon_cv(n, det), p = ts_mackinnon_p(zt, det), lag = q, n = n)
}

# KPSS: H0 is stationarity around a level (det "constant") or a trend. Critical values of Kwiatkowski et al. (1992).
ts_kpss <- function(y, det = "constant", bandwidth = 0) {
    if (det == "none") ts_stop("KPSS needs a constant or a trend.")
    n <- length(y)
    X <- if (det == "constant") matrix(1, n, 1) else cbind(1, seq_len(n))
    e <- ts_ols(y, X)$resid
    q <- if (bandwidth > 0) bandwidth else floor(4 * (n / 100)^0.25)
    stat <- sum(cumsum(e)^2) / n^2 / ts_lrvar(e, q)
    tab <- if (det == "constant") c(0.347, 0.463, 0.574, 0.739) else c(0.119, 0.146, 0.176, 0.216)
    p <- stats::approx(tab, c(0.10, 0.05, 0.025, 0.01), stat, rule = 2)$y      # bounded to [0.01, 0.10]
    list(stat = stat, cv = tab[c(4, 2, 1)], p = p, lag = q, n = n)
}

# Zivot and Andrews (1992): one break at an unknown date. brk: "intercept", "trend" or "both"; the trend is always included.
# 'after' is the number of observations before the break; the new regime starts with observation after + 1.
ts_za <- function(y, brk = "intercept", method = "aic", lag = 1, maxlag = ts_max_lag(length(y)), trim = 0.15) {
    n <- length(y)
    p <- ts_select_lag(y, "trend", method, lag, maxlag)
    dy <- diff(y)
    i <- (p + 1):length(dy)                 # observation i + 1 of y is explained
    if (length(i) < p + 10) ts_stop("Too few observations for the Zivot-Andrews test.")
    base <- cbind(level = y[i], const = 1, trend = i + 1)
    for (j in seq_len(p)) base <- cbind(base, dy[i - j])
    # candidate breaks as in Stata's zandrews: the new regime starts between observations ntrim + p + 1 and n - ntrim
    ntrim <- floor(trim * n + 0.49)
    cand <- seq(max(ntrim + p, p + 2), min(n - ntrim - 1, n - 2))
    stat <- vapply(cand, function(tb) {
        du <- as.numeric(i + 1 > tb)
        X <- switch(brk, intercept = cbind(base, du), trend = cbind(base, du * (i + 1 - tb)), both = cbind(base, du, du * (i + 1 - tb)))
        f <- ts_ols(dy[i], X)
        unname(f$coef[1] / f$se[1])
    }, numeric(1))
    k <- which.min(stat)
    cv <- switch(brk, intercept = c(-5.34, -4.80, -4.58), trend = c(-4.93, -4.42, -4.11), both = c(-5.57, -5.08, -4.82))
    list(stat = stat[k], cv = cv, p = NA_real_, lag = p, n = length(i), after = cand[k])
}

