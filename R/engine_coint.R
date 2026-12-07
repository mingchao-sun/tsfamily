# Cointegration in base R: Engle-Granger two-step test, Johansen rank tests and VECM (conventions of Stata's vecrank and vec),
# ARDL models with the bounds test of Pesaran, Shin and Smith (2001) and their error correction form.

# ---- Engle-Granger ----------------------------------------------------------------------------------------------

# MacKinnon (1994) p-value and MacKinnon (2010) critical values for N = number of variables in the cointegrating
# regression (2 to 6); det "constant" or "trend". Coefficients as in statsmodels/tsa/adfvalues.py (see NOTICE.md).
ts_eg_tables <- list(
    constant = list(star = c(-2.62, -3.13, -3.47, -3.78, -3.93), min = c(-18.86, -23.48, -28.07, -25.96, -23.27), max = c(0.92, 0.55, 0.61, 0.79, 1),
        small = rbind(c(2.92, 1.5012, 3.9796), c(3.4699, 1.4856, 3.164), c(3.9673, 1.4777, 2.6315), c(4.5509, 1.5338, 2.9545), c(5.1399, 1.6036, 3.4445)),
        large = rbind(c(2.1945, 6.4695, -2.9198, -4.2377), c(2.5893, 4.5168, -3.6529, -5.0074), c(3.0387, 4.5452, -3.3666, -4.1921),
                      c(3.5049, 5.2098, -2.9158, -3.3468), c(3.9489, 5.8933, -2.5359, -2.721)),
        cv = list(rbind(c(-3.89644, -10.9519, -33.527, 0), c(-3.33613, -6.1101, -6.823, 0), c(-3.04445, -4.2412, -2.720, 0)),
                  rbind(c(-4.29374, -14.4354, -33.195, 47.433), c(-3.74066, -8.5632, -10.852, 27.982), c(-3.45218, -6.2143, -3.718, 0)),
                  rbind(c(-4.64332, -18.1031, -37.972, 0), c(-4.09600, -11.2349, -11.175, 0), c(-3.81020, -8.3931, -4.137, 0)),
                  rbind(c(-4.95756, -21.8883, -45.142, 0), c(-4.41519, -14.0405, -12.575, 0), c(-4.13157, -10.7417, -3.784, 0)),
                  rbind(c(-5.24568, -25.6688, -57.737, 88.639), c(-4.70693, -16.9178, -17.492, 60.007), c(-4.42501, -13.1875, -5.104, 27.877)))),
    trend = list(star = c(-3.19, -3.50, -3.65, -3.80, -4.36), min = c(-21.15, -25.37, -26.63, -26.53, -26.18), max = c(0.63, 0.71, 0.93, 1.19, 1.42),
        small = rbind(c(3.6646, 1.5419, 3.6448), c(4.0983, 1.5173, 2.9898), c(4.5844, 1.5338, 2.8796), c(5.0722, 1.5634, 2.9472), c(5.53, 1.5914, 3.0392)),
        large = rbind(c(2.85, 5.272, -3.6622, -5.1695), c(3.221, 5.255, -3.2685, -4.1501), c(3.652, 5.9758, -2.7483, -3.2081),
                      c(4.0712, 6.6428, -2.3464, -2.546), c(4.4735, 7.1757, -2.0681, -2.1196)),
        cv = list(rbind(c(-4.32762, -15.4387, -35.679, 0), c(-3.78057, -9.5106, -12.074, 0), c(-3.49631, -7.0815, -7.538, 21.892)),
                  rbind(c(-4.66305, -18.7688, -49.793, 104.244), c(-4.11890, -11.8922, -19.031, 77.332), c(-3.83511, -9.0723, -8.504, 35.403)),
                  rbind(c(-4.96940, -22.4694, -52.599, 51.314), c(-4.42871, -14.5876, -18.228, 39.647), c(-4.14633, -11.2500, -9.873, 54.109)),
                  rbind(c(-5.25276, -26.2183, -59.631, 50.646), c(-4.71537, -17.3569, -22.660, 91.359), c(-4.43422, -13.6078, -10.238, 76.781)),
                  rbind(c(-5.51727, -29.9760, -75.222, 202.253), c(-4.98228, -20.3050, -25.224, 132.03), c(-4.70233, -16.1253, -9.836, 94.272)))))

ts_eg_p <- function(stat, N, det) {
    t <- ts_eg_tables[[det]]; i <- N - 1
    if (stat > t$max[i]) return(1)
    if (stat < t$min[i]) return(0)
    cf <- if (stat <= t$star[i]) t$small[i, ] * c(1, 1, 1e-2) else t$large[i, ] * c(1, 1e-1, 1e-1, 1e-2)
    stats::pnorm(sum(cf * stat^(seq_along(cf) - 1)))
}

ts_eg_cv <- function(n, N, det) drop(ts_eg_tables[[det]]$cv[[N - 1]] %*% c(1, 1 / n, 1 / n^2, 1 / n^3))

# y on x (matrix) with a constant (and trend), then an ADF regression without deterministic terms on the residuals.
ts_eg <- function(y, x, det = "constant", method = "aic", lag = 1, maxlag = ts_max_lag(length(y))) {
    x <- as.matrix(x)
    N <- ncol(x) + 1
    if (N > 6) ts_stop("The Engle-Granger test allows at most 5 regressors.")
    n <- length(y)
    X <- cbind("Intercept" = 1, if (det == "trend") cbind("Trend" = seq_len(n)), x)
    f <- ts_ols(y, X)
    u <- f$resid
    p <- ts_select_lag(u, "none", method, lag, maxlag)
    a <- ts_adf_reg(u, "none", p)
    stat <- unname(a$coef[1] / a$se[1])
    # critical values for n - 1 observations whatever the number of lags, as Stata's egranger
    list(stat = stat, p = ts_eg_p(stat, N, det), cv = ts_eg_cv(n - 1, N, det), lag = p, n = a$n,
         coef = stats::setNames(drop(f$coef), colnames(X)), resid = u)
}

# ---- Johansen ---------------------------------------------------------------------------------------------------

# Osterwald-Lenum (1992) critical values for n - r = 1..8 common trends, in the layout of Stata's vecrank.
ts_jo_tables <- list(
    none = list(trace05 = c(3.84, 12.53, 24.31, 39.89, 59.46, 82.49, 109.99, 141.20), max05 = c(3.84, 11.44, 17.89, 23.80, 30.04, 36.36, 41.51, 47.99),
                trace01 = c(6.51, 16.31, 29.75, 45.58, 66.52, 90.45, 119.80, 152.32), max01 = c(6.51, 15.69, 22.99, 28.82, 35.17, 41.00, 47.15, 53.90)),
    rconstant = list(trace05 = c(9.24, 19.96, 34.91, 53.12, 76.07, 102.14, 131.70, 165.58), max05 = c(9.24, 15.67, 22.00, 28.14, 34.40, 40.30, 46.45, 52.00),
                trace01 = c(12.97, 24.60, 41.07, 60.16, 84.45, 111.01, 143.09, 177.20), max01 = c(12.97, 20.20, 26.81, 33.24, 39.79, 46.82, 51.91, 57.95)),
    constant = list(trace05 = c(3.76, 15.41, 29.68, 47.21, 68.52, 94.15, 124.24, 156.00), max05 = c(3.76, 14.07, 20.97, 27.07, 33.46, 39.37, 45.28, 51.42),
                trace01 = c(6.65, 20.04, 35.65, 54.46, 76.07, 103.18, 133.57, 168.36), max01 = c(6.65, 18.63, 25.52, 32.24, 38.77, 45.10, 51.57, 57.69)),
    rtrend = list(trace05 = c(12.25, 25.32, 42.44, 62.99, 87.31, 114.90, 146.76, 182.82), max05 = c(12.25, 18.96, 25.54, 31.46, 37.52, 43.97, 49.42, 55.50),
                trace01 = c(16.26, 30.45, 48.45, 70.05, 96.58, 124.75, 158.49, 196.08), max01 = c(16.26, 23.65, 30.34, 36.65, 42.36, 49.51, 54.71, 62.46)))

# Y: T x K; p: lags of the VAR in levels (the VECM has p - 1 lagged differences).
# trend: "none", "rconstant", "constant" or "rtrend".
ts_jo <- function(Y, p, trend = "constant") {
    n <- nrow(Y); K <- ncol(Y)
    if (p < 1) ts_stop("The VECM needs at least one lag in levels.")
    use <- (p + 1):n
    T_ <- length(use)
    dY <- rbind(NA, diff(Y))
    Z0 <- dY[use, , drop = FALSE]
    Z1 <- Y[use - 1, , drop = FALSE]
    if (trend == "rconstant") Z1 <- cbind(Z1, "_cons" = 1)
    # the restricted trend is 0 in the first period of the estimation sample; this only moves the constant of the relation (as Stata)
    if (trend == "rtrend") Z1 <- cbind(Z1, "_trend" = use - (p + 1))
    Z2 <- NULL
    for (j in seq_len(p - 1)) {
        L <- dY[use - j, , drop = FALSE]
        colnames(L) <- sprintf("D %s (lag %d)", colnames(Y), j)
        Z2 <- cbind(Z2, L)
    }
    if (trend %in% c("constant", "rtrend")) Z2 <- cbind(Z2, "Intercept" = rep(1, T_))
    if (T_ < ncol(Z1) + (if (is.null(Z2)) 0 else ncol(Z2)) + K + 3) ts_stop("Too few observations for this number of series and lags.")
    partial <- function(M) if (is.null(Z2)) M else qr.resid(qr(Z2), M)
    R0 <- partial(Z0); R1 <- partial(Z1)
    S00 <- crossprod(R0) / T_; S11 <- crossprod(R1) / T_; S01 <- crossprod(R0, R1) / T_
    C <- tryCatch(chol(S11), error = function(e) ts_stop("The levels of the series are collinear."))
    Ci <- backsolve(C, diag(ncol(C)))
    M <- t(Ci) %*% t(S01) %*% solve(S00, S01) %*% Ci
    e <- eigen((M + t(M)) / 2, symmetric = TRUE)
    lambda <- pmin(pmax(e$values[seq_len(K)], 0), 1 - 1e-12)
    V <- Ci %*% e$vectors
    r <- 0:(K - 1)
    trace <- vapply(r, function(i) -T_ * sum(log(1 - lambda[(i + 1):K])), numeric(1))
    maxe <- -T_ * log(1 - lambda)
    tab <- ts_jo_tables[[trend]]
    cv <- function(name) if (K <= 8) tab[[name]][K - r] else rep(NA_real_, K)
    list(rank = r, lambda = lambda, trace = trace, max = maxe, trace05 = cv("trace05"), trace01 = cv("trace01"), max05 = cv("max05"), max01 = cv("max01"),
         V = V, Z0 = Z0, Z1 = Z1, Z2 = Z2, T = T_, K = K, p = p, trend = trend, use = use, names = colnames(Y))
}

# Rank chosen by the sequential trace test at 5%.
ts_jo_rank <- function(j) {
    ok <- which(j$trace < j$trace05)
    if (length(ok)) j$rank[ok[1]] else j$K
}

# VECM of rank r with Johansen's normalisation (the first r series have an identity block in beta).
ts_vecm <- function(j, r) {
    K <- j$K; T_ <- j$T
    if (r < 1 || r >= K) ts_stop("The cointegrating rank must be between 1 and %d.", K - 1)
    V <- j$V[, seq_len(r), drop = FALSE]
    top <- V[seq_len(r), , drop = FALSE]
    beta <- V %*% solve(top)
    dimnames(beta) <- list(colnames(j$Z1), paste0("ce", seq_len(r)))
    ect <- j$Z1 %*% beta
    X <- cbind(ect, j$Z2)
    colnames(X)[seq_len(r)] <- sprintf("Error correction %d", seq_len(r))
    q <- qr(X)
    B <- qr.coef(q, j$Z0); E <- j$Z0 - X %*% B
    alpha <- t(B[seq_len(r), , drop = FALSE])
    rho <- NULL
    XtXi <- chol2inv(qr.R(q))
    if (j$trend %in% c("constant", "rtrend")) {
        # split the constant: the part in the span of alpha belongs to the cointegrating equation (as Stata does)
        v <- B["Intercept", ]
        rho <- drop(solve(crossprod(alpha), crossprod(alpha, v)))
        X2 <- X
        for (i in seq_len(r)) X2[, i] <- X2[, i] + rho[i]
        q2 <- qr(X2)
        B <- qr.coef(q2, j$Z0); E <- j$Z0 - X2 %*% B
        XtXi <- chol2inv(qr.R(q2))
        ect <- sweep(ect, 2, rho, "+")
    }
    dimnames(B) <- list(colnames(X), j$names)
    # parameters per equation used for the degrees of freedom (Stata: (free parameters of the whole system) / K)
    n1 <- ncol(j$Z1)
    d <- (K * ncol(X) + (n1 - r) * r) %/% K
    Omega <- crossprod(E) / T_
    se <- sqrt(outer(diag(XtXi), diag(Omega) * T_ / (T_ - d)))
    dimnames(se) <- dimnames(B)
    # standard errors of the free elements of beta
    H <- rbind(matrix(0, r, n1 - r), diag(n1 - r))
    R1 <- if (is.null(j$Z2)) j$Z1 else qr.resid(qr(j$Z2), j$Z1)
    S11 <- crossprod(R1) / T_
    info <- kronecker(t(alpha) %*% solve(Omega, alpha), t(H) %*% S11 %*% H)
    Vb <- kronecker(diag(r), H) %*% solve(info) %*% t(kronecker(diag(r), H)) / (T_ - d)
    beta_se <- matrix(sqrt(pmax(diag(Vb), 0)), n1, r, dimnames = dimnames(beta))
    if (!is.null(rho)) {
        beta <- rbind(beta, "_cons" = rho)
        beta_se <- rbind(beta_se, "_cons" = rep(NA_real_, r))
    }
    # levels representation, for the stability of the system
    Pi <- alpha %*% t(beta[seq_len(K), , drop = FALSE])
    G <- lapply(seq_len(j$p - 1), function(i) t(B[sprintf("D %s (lag %d)", j$names, i), , drop = FALSE]))
    A <- lapply(seq_len(j$p), function(i) {
        M <- if (i == 1) diag(K) + Pi else matrix(0, K, K)
        if (i <= j$p - 1) M <- M + G[[i]]
        if (i > 1) M <- M - G[[i - 1]]
        dimnames(M) <- list(j$names, j$names)
        M
    })
    list(beta = beta, beta_se = beta_se, B = B, se = se, df = T_ - d, d = d, E = E, ect = ect, A = A, K = K, p = j$p, T = T_, r = r)
}

# ---- ARDL and bounds test ---------------------------------------------------------------------------------------

# case: 2 restricted constant, 3 unrestricted constant, 4 restricted trend, 5 unrestricted trend.
ts_ardl_design <- function(y, x, p, q, case, Z = NULL, start = max(p, q), yname = "y") {
    n <- length(y)
    use <- (start + 1):n
    cols <- list("Intercept" = rep(1, length(use)))
    if (case >= 4) cols[["Trend"]] <- use
    yterms <- character(0); xterms <- list()
    for (i in seq_len(p)) {
        nm <- sprintf("%s (lag %d)", yname, i)
        cols[[nm]] <- y[use - i]; yterms <- c(yterms, nm)
    }
    for (v in seq_len(ncol(x))) for (i in 0:q[v]) {
        nm <- if (i == 0) colnames(x)[v] else sprintf("%s (lag %d)", colnames(x)[v], i)
        cols[[nm]] <- x[use - i, v]; xterms[[colnames(x)[v]]] <- c(xterms[[colnames(x)[v]]], nm)
    }
    X <- do.call(cbind, cols)
    if (!is.null(Z)) X <- cbind(X, Z[use, , drop = FALSE])
    list(y = y[use], X = X, use = use, yterms = yterms, xterms = xterms)
}

# Lags chosen over p = 1..maxlag and q_j = 0..maxlag on a common sample.
ts_ardl_select <- function(y, x, maxlag, case, criterion = "aic", Z = NULL, tick = function() NULL) {
    k <- ncol(x)
    grid <- as.matrix(expand.grid(c(list(seq_len(maxlag)), rep(list(0:maxlag), k))))
    if (nrow(grid) > 20000) ts_stop("Too many lag combinations (%d). Reduce the maximum lag.", nrow(grid))
    full <- ts_ardl_design(y, x, maxlag, rep(maxlag, k), case, Z, start = maxlag)
    n <- length(full$y)
    if (n < ncol(full$X) + 5) ts_stop("Too few observations for a maximum lag of %d.", maxlag)
    fixed <- setdiff(colnames(full$X), c(full$yterms, unlist(full$xterms)))
    ic <- vapply(seq_len(nrow(grid)), function(g) {
        if (g %% 500 == 1) tick()
        cols <- c(fixed, full$yterms[seq_len(grid[g, 1])], unlist(lapply(seq_len(k), function(v) full$xterms[[v]][seq_len(grid[g, v + 1] + 1)])))
        rss <- sum(.lm.fit(full$X[, cols, drop = FALSE], full$y)$residuals^2)
        n * log(rss / n) + (if (criterion == "aic") 2 else log(n)) * length(cols)
    }, numeric(1))
    best <- grid[which.min(ic), ]
    list(p = unname(best[1]), q = unname(best[-1]))
}

ts_ardl <- function(y, x, p, q, case, Z = NULL, yname = "y") {
    x <- as.matrix(x)
    d <- ts_ardl_design(y, x, p, q, case, Z, yname = yname)
    fit <- ts_fit(d$y, d$X, "classical")
    b <- fit$coef; nm <- names(b)
    unit <- function(terms) { w <- numeric(length(b)); w[match(terms, nm)] <- 1; w }
    # restrictions of the bounds F test, written for the levels regression
    R <- rbind(unit(d$yterms), t(vapply(d$xterms, unit, numeric(length(b)))))
    rhs <- c(1, rep(0, length(d$xterms)))
    if (case == 2) { R <- rbind(R, unit("Intercept")); rhs <- c(rhs, 0) }
    if (case == 4) { R <- rbind(R, unit("Trend")); rhs <- c(rhs, 0) }
    g <- drop(R %*% b) - rhs
    Fstat <- drop(t(g) %*% solve(R %*% fit$V %*% t(R), g)) / length(g)
    a <- unit(d$yterms)
    adj <- sum(a * b) - 1
    adj_se <- sqrt(drop(t(a) %*% fit$V %*% a))
    longrun <- lapply(d$xterms, function(terms) ts_longrun(fit, terms, d$yterms))
    for (term in intersect(c("Intercept", "Trend"), nm)) longrun[[term]] <- ts_longrun(fit, term, d$yterms)

    # error correction form: D y = c + adj * y(-1) + theta' x(-1) + lagged differences, as linear functions of the levels coefficients
    W <- list(); level <- list()
    keep <- setdiff(nm, c(d$yterms, unlist(d$xterms)))
    for (term in keep) W[[term]] <- unit(term)
    level[[sprintf("%s (lag 1)", yname)]] <- a
    for (v in names(d$xterms)) level[[sprintf("%s (lag 1)", v)]] <- unit(d$xterms[[v]])
    short <- list()
    if (p > 1) for (i in seq_len(p - 1)) short[[sprintf("D %s (lag %d)", yname, i)]] <- -unit(d$yterms[(i + 1):p])
    for (v in seq_along(d$xterms)) {
        terms <- d$xterms[[v]]; name <- names(d$xterms)[v]
        short[[sprintf("D %s", name)]] <- unit(terms[1])
        if (q[v] > 1) for (i in seq_len(q[v] - 1)) short[[sprintf("D %s (lag %d)", name, i)]] <- -unit(terms[(i + 2):(q[v] + 1)])
    }
    W <- c(level, short, W)
    M <- do.call(rbind, W)
    est <- drop(M %*% b)
    est[1] <- est[1] - 1                                    # coefficient of y(-1) is sum(lags of y) - 1
    ec <- data.frame(term = names(W), ts_coef_table(est, sqrt(diag(M %*% fit$V %*% t(M))), fit$df), stringsAsFactors = FALSE)
    list(fit = fit, F = Fstat, t = adj / adj_se, adj = adj, adj_se = adj_se, longrun = longrun, ec = ec, p = p, q = q,
         k = ncol(x), case = case, use = d$use, X = d$X)
}

# Critical values (10%, 5%, 1%) of the bounds tests for the I(0) and I(1) cases, or NULL when not tabulated.
ts_pss_cv <- function(stat, case, k) {
    if (stat == "t" && !case %in% c(3, 5)) return(NULL)
    s <- ts_pss_table[ts_pss_table$stat == stat & ts_pss_table$case == case & ts_pss_table$k == k, ]
    if (nrow(s) != 2) return(NULL)
    s <- s[order(s$bound), ]
    list(i0 = unname(unlist(s[1, c("p10", "p05", "p01")])), i1 = unname(unlist(s[2, c("p10", "p05", "p01")])))
}
