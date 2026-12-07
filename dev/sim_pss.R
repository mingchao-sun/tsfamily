# Simulates the asymptotic critical values of the bounds tests of Pesaran, Shin and Smith (2001) following their design:
# y is a random walk; the k regressors are random walks (upper, I(1) bound) or white noise (lower, I(0) bound);
# the regression has no lagged differences. Writes R/engine_pss.R.  Run from the module folder (about 10 to 20 minutes).
reps <- 50000L
n <- 1000L
levels_ <- c(0.10, 0.05, 0.01)
set.seed(20261208)

rss <- function(xx, xy, yy) {
    R <- chol(xx)
    z <- backsolve(R, xy, transpose = TRUE)
    yy - sum(z^2)
}

one <- function(k, i1) {
    F_ <- matrix(NA_real_, reps, 4, dimnames = list(NULL, 2:5))
    t_ <- matrix(NA_real_, reps, 2, dimnames = list(NULL, c(3, 5)))
    trend <- seq_len(n) / n
    for (r in seq_len(reps)) {
        dy <- rnorm(n)
        ylag <- c(0, cumsum(dy)[-n])
        e <- matrix(rnorm(n * k), n, k)
        x <- if (i1) apply(e, 2, cumsum) else e
        x <- rbind(0, x[-n, , drop = FALSE])
        Z <- cbind(1, trend, ylag, x)              # columns: constant, trend, y(-1), x(-1)
        A <- crossprod(Z); b <- crossprod(Z, dy); yy <- sum(dy^2)
        lev <- 3:(3 + k)
        S <- function(i) if (length(i)) rss(A[i, i, drop = FALSE], b[i], yy) else yy
        u3 <- c(1, lev); u5 <- c(1, 2, lev)
        s3 <- S(u3); s5 <- S(u5); s1 <- S(1); s12 <- S(c(1, 2))
        v3 <- s3 / (n - length(u3)); v5 <- s5 / (n - length(u5))
        F_[r, "2"] <- (yy - s3) / (k + 2) / v3
        F_[r, "3"] <- (s1 - s3) / (k + 1) / v3
        F_[r, "4"] <- (s1 - s5) / (k + 2) / v5
        F_[r, "5"] <- (s12 - s5) / (k + 1) / v5
        for (cs in c("3", "5")) {
            u <- if (cs == "3") u3 else u5
            Ai <- chol2inv(chol(A[u, u]))
            j <- match(3, u)
            t_[r, cs] <- sum(Ai[j, ] * b[u]) / sqrt((if (cs == "3") v3 else v5) * Ai[j, j])
        }
    }
    list(F = apply(F_, 2, quantile, probs = 1 - levels_, names = FALSE),
         t = apply(t_, 2, quantile, probs = levels_, names = FALSE))
}

out <- list()
for (k in 1:6) for (i1 in c(FALSE, TRUE)) {
    started <- Sys.time()
    r <- one(k, i1)
    for (cs in colnames(r$F)) out[[length(out) + 1]] <- data.frame(stat = "F", case = as.integer(cs), k = k, bound = as.integer(i1), t(r$F[, cs]))
    for (j in 1:2) out[[length(out) + 1]] <- data.frame(stat = "t", case = c(3L, 5L)[j], k = k, bound = as.integer(i1), t(r$t[, j]))
    cat("k", k, "I", as.integer(i1), "done in", round(as.numeric(difftime(Sys.time(), started, units = "secs"))), "s\n")
}
tab <- do.call(rbind, out)
names(tab)[5:7] <- c("p10", "p05", "p01")
tab <- tab[order(tab$stat, tab$case, tab$k, tab$bound), ]
con <- file("R/engine_pss.R", "w")
writeLines(c(sprintf("# Written by dev/sim_pss.R (%d replications, %d observations); do not edit.", reps, n),
             "# Bounds test critical values: bound 0 = all regressors I(0), bound 1 = all I(1).",
             "ts_pss_table <- data.frame("), con)
cols <- list(stat = sprintf("\"%s\"", tab$stat), case = tab$case, k = tab$k, bound = tab$bound,
             p10 = sprintf("%.3f", tab$p10), p05 = sprintf("%.3f", tab$p05), p01 = sprintf("%.3f", tab$p01))
txt <- vapply(names(cols), function(nm) paste0("    ", nm, " = c(", paste(cols[[nm]], collapse = ", "), ")"), character(1))
writeLines(paste(paste(txt, collapse = ",\n"), ", stringsAsFactors = FALSE)"), con)
close(con)
print(tab[tab$case == 3 & tab$k <= 3, ], row.names = FALSE)
