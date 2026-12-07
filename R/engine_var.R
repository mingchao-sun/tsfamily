# Vector autoregression in base R: estimation, lag order selection, stability, tests, impulse responses,
# forecast error variance decomposition and residual bootstrap.
# Y is a T x K matrix with column names; p lags; det "none", "constant" or "trend"; Z optional extra regressors (T rows).

# Regressors for the observations start + 1, ..., T (start >= p, so that models with different p share a sample).
ts_var_design <- function(Y, p, det = "constant", Z = NULL, start = p) {
    n <- nrow(Y); K <- ncol(Y)
    use <- (start + 1):n
    cols <- list()
    for (j in seq_len(p)) {
        L <- Y[use - j, , drop = FALSE]
        colnames(L) <- sprintf("%s (lag %d)", colnames(Y), j)
        cols <- c(cols, list(L))
    }
    if (det != "none") cols <- c(cols, list(matrix(1, length(use), 1, dimnames = list(NULL, "Intercept"))))
    if (det == "trend") cols <- c(cols, list(matrix(use, dimnames = list(NULL, "Trend"))))
    if (!is.null(Z)) cols <- c(cols, list(Z[use, , drop = FALSE]))
    X <- if (length(cols)) do.call(cbind, cols) else matrix(0, length(use), 0)
    list(Y = Y[use, , drop = FALSE], X = X, use = use)
}

ts_var_fit <- function(Y, p, det = "constant", Z = NULL, start = p) {
    d <- ts_var_design(Y, p, det, Z, start)
    T_ <- nrow(d$Y); K <- ncol(d$Y); m <- ncol(d$X)
    if (T_ < m + K + 2) ts_stop("Too few observations (%d) for %d coefficients in each equation.", T_, m)
    if (m == 0) {
        B <- matrix(0, 0, K); E <- d$Y; XtXi <- matrix(0, 0, 0)
    } else {
        q <- qr(d$X)
        if (q$rank < m) ts_stop("The regressors of the VAR are collinear: check for constant or duplicated series.")
        B <- qr.coef(q, d$Y); E <- d$Y - d$X %*% B
        XtXi <- chol2inv(qr.R(q))
    }
    dimnames(B) <- list(colnames(d$X), colnames(Y))
    sml <- crossprod(E) / T_
    s <- crossprod(E) / (T_ - m)
    if (inherits(try(chol(s), silent = TRUE), "try-error") || rcond(stats::cov2cor(s)) < 1e-12)
        ts_stop("The residual covariance matrix is singular: some series are exact combinations of others.")
    A <- lapply(seq_len(p), function(j) { M <- t(B[(j - 1) * K + seq_len(K), , drop = FALSE]); dimnames(M) <- list(colnames(Y), colnames(Y)); M })
    list(B = B, E = E, X = d$X, y = d$Y, XtXi = XtXi, sigma = s, sigmaML = sml, A = A, p = p, K = K, T = T_, m = m, use = d$use, det = det, Z = Z)
}

ts_logdet <- function(M) as.numeric(determinant(M, logarithm = TRUE)$modulus)

# Lag order statistics for p = 0..pmax on a common sample, defined as in Stata's varsoc.
ts_var_select <- function(Y, pmax, det = "constant", Z = NULL) {
    K <- ncol(Y)
    out <- lapply(0:pmax, function(p) {
        f <- ts_var_fit(Y, p, det, Z, start = pmax)
        T_ <- f$T
        ld <- ts_logdet(f$sigmaML)
        ll <- -T_ / 2 * (ld + K * log(2 * pi) + K)
        tp <- K * f$m
        data.frame(lag = p, ll = ll, fpe = exp(ld) * ((T_ + f$m) / (T_ - f$m))^K, aic = (-2 * ll + 2 * tp) / T_,
                   hqic = (-2 * ll + 2 * log(log(T_)) * tp) / T_, sbic = (-2 * ll + log(T_) * tp) / T_)
    })
    s <- do.call(rbind, out)
    s$lr <- c(NA, 2 * diff(s$ll))
    s$df <- c(NA, rep(K^2, pmax))
    s$p <- stats::pchisq(s$lr, K^2, lower.tail = FALSE)
    s
}

# Moduli of the eigenvalues of the companion matrix, largest first.
ts_var_roots <- function(f) {
    K <- f$K; p <- f$p
    if (p == 0) return(numeric(0))
    C <- matrix(0, K * p, K * p)
    C[seq_len(K), ] <- do.call(cbind, f$A)
    if (p > 1) C[(K + 1):(K * p), seq_len(K * (p - 1))] <- diag(K * (p - 1))
    sort(Mod(eigen(C, only.values = TRUE)$values), decreasing = TRUE)
}

# Wald F test that the lags of the variables 'excluded' have zero coefficients in the equation of 'eq'.
ts_var_granger <- function(f, eq, excluded) {
    names_ <- unlist(lapply(excluded, function(v) sprintf("%s (lag %d)", v, seq_len(f$p))))
    i <- match(names_, rownames(f$B))
    b <- f$B[i, eq]
    V <- f$sigma[eq, eq] * f$XtXi[i, i, drop = FALSE]
    df1 <- length(i); df2 <- f$T - f$m
    stat <- drop(t(b) %*% solve(V, b)) / df1
    list(f = stat, df1 = df1, df2 = df2, p = stats::pf(stat, df1, df2, lower.tail = FALSE))
}

# Lagrange multiplier test for residual autocorrelation at lag s (Johansen 1995; Stata's varlmar).
ts_var_lm <- function(f, s) {
    E <- f$E; T_ <- f$T
    L <- rbind(matrix(0, s, f$K), E[seq_len(T_ - s), , drop = FALSE])
    X <- cbind(f$X, L)
    R <- qr.resid(qr(X), f$y)
    stat <- (T_ - ncol(X) - 0.5) * (ts_logdet(f$sigmaML) - ts_logdet(crossprod(R) / T_))
    list(stat = stat, df = f$K^2, p = stats::pchisq(stat, f$K^2, lower.tail = FALSE))
}

# Moving average matrices Phi_0 .. Phi_H as an array [response, impulse, horizon + 1].
ts_var_ma <- function(A, K, H) {
    Phi <- array(0, c(K, K, H + 1))
    Phi[, , 1] <- diag(K)
    for (h in seq_len(H)) for (j in seq_len(min(h, length(A))))
        Phi[, , h + 1] <- Phi[, , h + 1] + Phi[, , h - j + 1] %*% A[[j]]
    Phi
}

# type "orth": Cholesky responses to a one standard deviation shock in the order of the variables;
# type "gen": generalised responses of Pesaran and Shin (1998).
ts_var_irf <- function(A, sigma, H, type = "orth", cumulative = FALSE) {
    K <- nrow(sigma)
    Phi <- ts_var_ma(A, K, H)
    P <- if (type == "orth") t(chol(sigma)) else sigma %*% diag(1 / sqrt(diag(sigma)), K)
    out <- Phi
    for (h in seq_len(H + 1)) out[, , h] <- Phi[, , h] %*% P
    if (cumulative && H > 0) for (h in 2:(H + 1)) out[, , h] <- out[, , h] + out[, , h - 1]
    dimnames(out) <- list(colnames(sigma), colnames(sigma), 0:H)
    out
}

# Share of the h-step forecast error variance of each response due to each orthogonal shock: [response, impulse, h = 1..H].
ts_var_fevd <- function(f, H) {
    theta <- ts_var_irf(f$A, f$sigma, H - 1, "orth")
    K <- f$K
    acc <- matrix(0, K, K)
    out <- array(0, c(K, K, H), dimnames = list(colnames(f$sigma), colnames(f$sigma), seq_len(H)))
    for (h in seq_len(H)) {
        acc <- acc + matrix(theta[, , h], K)^2
        out[, , h] <- acc / rowSums(acc)
    }
    out
}

# Residual bootstrap percentile intervals for the impulse responses (Runkle 1987).
# The starting values and the deterministic and exogenous regressors are held fixed.
ts_var_boot <- function(Y, f, H, type = "orth", cumulative = FALSE, B = 500, level = 95, seed = 1, tick = function() NULL) {
    K <- f$K; p <- f$p; T_ <- f$T
    E <- sweep(f$E, 2, colMeans(f$E))
    det_part <- if (ncol(f$X) > p * K) f$X[, (p * K + 1):ncol(f$X), drop = FALSE] %*% f$B[(p * K + 1):nrow(f$B), , drop = FALSE] else matrix(0, T_, K)
    coefs <- f$B[seq_len(p * K), , drop = FALSE]
    set.seed(seed)
    draws <- array(NA_real_, c(K, K, H + 1, B))
    for (b in seq_len(B)) {
        if (b %% 25 == 1) tick()
        e <- E[sample.int(T_, T_, replace = TRUE), , drop = FALSE]
        Ys <- Y
        for (t in seq_len(T_)) {
            r <- f$use[t]
            lags <- if (p) as.vector(t(Ys[r - seq_len(p), , drop = FALSE])) else numeric(0)
            Ys[r, ] <- det_part[t, ] + (if (p) drop(lags %*% coefs) else 0) + e[t, ]
        }
        g <- tryCatch(ts_var_fit(Ys, p, f$det, f$Z, start = f$use[1] - 1), error = function(err) NULL)
        if (!is.null(g)) draws[, , , b] <- ts_var_irf(g$A, g$sigma, H, type, cumulative)
    }
    a <- (1 - level / 100) / 2
    q <- apply(draws, 1:3, stats::quantile, probs = c(a, 1 - a), na.rm = TRUE, names = FALSE)
    list(lo = array(q[1, , , ], c(K, K, H + 1)), hi = array(q[2, , , ], c(K, K, H + 1)))
}
