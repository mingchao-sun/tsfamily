# Regression engine for time series: OLS with classical, HC1 or Newey-West covariance, Prais-Winsten AR(1),
# long-run multipliers, residual diagnostics and recursive CUSUM. Base R only.

ts_hac_lags <- function(n) floor(4 * (n / 100)^(2 / 9))

# se: "classical", "hc1" or "hac" (Bartlett weights, n/(n-k) adjustment, as Stata's newey).
ts_vcov <- function(X, e, se = "classical", q = 0) {
    n <- nrow(X); k <- ncol(X)
    B <- chol2inv(qr.R(qr(X)))
    if (se == "classical") return(B * sum(e^2) / (n - k))
    u <- X * e
    S <- crossprod(u)
    if (se == "hac") for (j in seq_len(q)) {
        G <- crossprod(u[(j + 1):n, , drop = FALSE], u[1:(n - j), , drop = FALSE])
        S <- S + (1 - j / (q + 1)) * (G + t(G))
    }
    B %*% S %*% B * n / (n - k)
}

# X must have column names and its own constant.
ts_fit <- function(y, X, se = "classical", q = 0) {
    n <- length(y); k <- ncol(X)
    if (n < k + 3) ts_stop("Too few observations (%d) for %d coefficients.", n, k)
    f <- ts_ols(y, X)
    if (se == "hac" && q <= 0) q <- ts_hac_lags(n)
    V <- ts_vcov(X, f$resid, se, q)
    dimnames(V) <- list(colnames(X), colnames(X))
    b <- stats::setNames(drop(f$coef), colnames(X))
    tss <- sum((y - mean(y))^2)
    r2 <- 1 - f$rss / tss
    list(coef = b, V = V, resid = f$resid, fitted = y - f$resid, innov = f$resid, n = n, df = n - k, q = q, rho = NA_real_,
         r2 = r2, adjr2 = 1 - (1 - r2) * (n - 1) / (n - k), sigma = sqrt(f$rss / (n - k)), X = X, y = y, Xt = X)
}

# Prais-Winsten estimator with AR(1) errors, iterated (the default of Stata's prais).
ts_prais <- function(y, X, tol = 1e-8, maxit = 200) {
    n <- length(y); k <- ncol(X)
    if (n < k + 4) ts_stop("Too few observations (%d) for %d coefficients.", n, k)
    b <- drop(ts_ols(y, X)$coef)
    rho <- 0
    tr <- function(m, r) rbind(sqrt(1 - r^2) * m[1, , drop = FALSE], m[-1, , drop = FALSE] - r * m[-n, , drop = FALSE])
    for (it in seq_len(maxit)) {
        e <- y - drop(X %*% b)
        new <- sum(e[-1] * e[-n]) / sum(e[-n]^2)
        if (abs(new) >= 1) ts_stop("The estimated autocorrelation of the errors is outside (-1, 1); the series may have a unit root.")
        ys <- drop(tr(matrix(y), new)); Xs <- tr(X, new)
        f <- ts_ols(ys, Xs)
        b <- drop(f$coef)
        done <- abs(new - rho) < tol
        rho <- new
        if (done) break
    }
    V <- ts_vcov(Xs, f$resid, "classical")
    dimnames(V) <- list(colnames(X), colnames(X))
    fitted <- drop(X %*% b)
    list(coef = stats::setNames(b, colnames(X)), V = V, resid = y - fitted, fitted = fitted, innov = f$resid, n = n, df = n - k, q = 0,
         rho = rho, X = X, y = y, Xt = Xs)
}

# Table of estimates with t-based p-values and intervals.
ts_coef_table <- function(est, se, df, level = 95) {
    t <- est / se
    h <- stats::qt(1 - (1 - level / 100) / 2, df) * se
    data.frame(est = unname(est), se = unname(se), t = unname(t), p = unname(2 * stats::pt(-abs(t), df)),
               lo = unname(est - h), hi = unname(est + h))
}

# Linear combination w'b of the coefficients of a fit.
ts_lincom <- function(fit, w, level = 95) ts_coef_table(sum(w * fit$coef), sqrt(drop(t(w) %*% fit$V %*% w)), fit$df, level)

# Long-run multiplier sum(b of the x terms) / (1 - sum of the lagged dependent variable), delta method standard error.
ts_longrun <- function(fit, xterms, yterms, level = 95) {
    num <- sum(fit$coef[xterms]); den <- 1 - sum(fit$coef[yterms])
    g <- stats::setNames(numeric(length(fit$coef)), names(fit$coef))
    g[xterms] <- 1 / den
    g[yterms] <- num / den^2
    ts_coef_table(num / den, sqrt(drop(t(g) %*% fit$V %*% g)), fit$df, level)
}

# R squared of a regression of y on X (X contains a constant).
ts_r2 <- function(y, X) {
    q <- qr(X)
    1 - sum(qr.resid(q, y)^2) / sum((y - mean(y))^2)
}

ts_chisq <- function(stat, df) list(stat = stat, df = df, p = stats::pchisq(stat, df, lower.tail = FALSE))

# Breusch-Godfrey LM test; missing lagged residuals before the sample are set to zero.
ts_bg <- function(e, X, lags = 1) {
    n <- length(e)
    L <- vapply(seq_len(lags), function(j) c(rep(0, j), e[1:(n - j)]), numeric(n))
    ts_chisq(n * (1 - sum(qr.resid(qr(cbind(X, L)), e)^2) / sum((e - mean(e))^2)), lags)
}

# Engle's LM test for ARCH effects.
ts_arch <- function(e, lags = 1) {
    z <- e^2; n <- length(z)
    L <- cbind(1, vapply(seq_len(lags), function(j) z[(lags + 1 - j):(n - j)], numeric(n - lags)))
    ts_chisq((n - lags) * ts_r2(z[(lags + 1):n], L), lags)
}

# Breusch-Pagan test, Koenker's studentised version.
ts_bp <- function(e, X) ts_chisq(length(e) * ts_r2(e^2, X), ncol(X) - 1)

ts_jb <- function(e) {
    z <- e - mean(e); n <- length(z); m2 <- mean(z^2)
    ts_chisq(n / 6 * ((mean(z^3) / m2^1.5)^2 + (mean(z^4) / m2^2 - 3)^2 / 4), 2)
}

ts_dw <- function(e) sum(diff(e)^2) / sum(e^2)

# Recursive residuals and the CUSUM process of Brown, Durbin and Evans (1975) with its 5% boundary.
ts_cusum <- function(y, X) {
    n <- length(y); k <- ncol(X)
    first <- k
    while (first < n && qr(X[seq_len(first), , drop = FALSE])$rank < k) first <- first + 1
    if (n - first < 3) return(NULL)
    w <- vapply((first + 1):n, function(i) {
        q <- qr(X[seq_len(i - 1), , drop = FALSE])
        b <- qr.coef(q, y[seq_len(i - 1)])
        x <- X[i, ]
        R <- qr.R(q)
        z <- backsolve(R, x[q$pivot], transpose = TRUE)
        (y[i] - sum(x * b)) / sqrt(1 + sum(z^2))
    }, numeric(1))
    m <- length(w)
    j <- seq_len(m)
    list(w = w, pos = (first + 1):n, cusum = cumsum(w) / stats::sd(w), bound = 0.948 * (sqrt(m) + 2 * j / sqrt(m)))
}
