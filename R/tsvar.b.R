# jamovi analysis class: vector autoregression.

tsvarClass <- R6::R6Class(
    "tsvarClass",
    inherit = tsvarBase,
    private = list(
        .init = function() {
            ts_tr_set(self)
            o <- self$options
            k <- length(o$series)
            for (v in o$series) self$results$fevd$addColumn(name = paste0("s_", v), title = v, type = "number", superTitle = xl("Share due to a shock in"), format = "zto")
            for (v in o$series) self$results$equations$addRow(rowKey = v, values = list(eq = v))
            self$results$irf$getColumn("lo")$setVisible(o$irfCI)
            self$results$irf$getColumn("hi")$setVisible(o$irfCI)
            if (o$irfCI) ts_ci_titles(self$results$irf, o$ciWidth)
            self$results$irfFig$setSize(max(500, 210 * k), max(360, 160 * k))
            self$results$fevdFig$setSize(640, max(300, 150 * k))
        },

        .run = function() {
            ts_tr_set(self)
            o <- self$options
            if (length(o$series) < 2) return()
            if (length(o$series) > 8) jmvcore::reject(xl("At most 8 endogenous series."))
            if (any(o$exog %in% o$series)) jmvcore::reject(xl("A variable cannot be both endogenous and exogenous."))
            vars <- c(o$series, o$exog)
            p <- ts_prepare(self$data, vars, o$time, o$freq)
            ok <- ts_common(p, vars)
            d <- private$.sample(p, ok)
            Y <- d$Y; Z <- d$Z
            notes <- ts_time_notes(p)

            n <- nrow(Y); K <- ncol(Y)
            detn <- c(none = 0, constant = 1, trend = 2)[[o$det]] + if (is.null(Z)) 0 else ncol(Z)
            limit <- max(1, floor((n - detn - K - 3) / (K + 1)))
            pmax <- if (o$maxLag > 0) o$maxLag else max(4, min(p$season, 12))
            pmax <- min(pmax, limit)
            if (o$lagMethod == "fixed") pmax <- max(pmax, min(o$lags, limit))
            sel <- ts_var_select(Y, pmax, o$det, Z)
            best <- vapply(c(aic = "aic", hqic = "hqic", sbic = "sbic", fpe = "fpe"), function(k) sel$lag[which.min(sel[[k]])], numeric(1))
            lags <- if (o$lagMethod == "fixed") o$lags else best[[o$lagMethod]]
            if (lags == 0) {
                lags <- 1
                notes <- c(notes, list(ts_note(".zero", xl("The criterion chose no lags; a VAR(1) is estimated."), "warning")))
            }

            if (o$selectTable) {
                for (i in seq_len(nrow(sel))) {
                    v <- as.list(sel[i, c("lag", "ll", "lr", "df", "p", "fpe", "aic", "hqic", "sbic")])
                    if (i == 1) v[c("lr", "df", "p")] <- list("", "", "")
                    self$results$select$addRow(rowKey = i, values = v)
                }
                self$results$select$setNote("best", sprintf(xl("Smallest value at lag: FPE %d, AIC %d, HQIC %d, SBIC %d. All lags use the same %d observations."),
                    best[["fpe"]], best[["aic"]], best[["hqic"]], best[["sbic"]], n - pmax))
            }

            f <- ts_var_fit(Y, lags, o$det, Z)
            for (v in o$series) {
                tss <- sum((f$y[, v] - mean(f$y[, v]))^2)
                self$results$equations$setRow(rowKey = v, values = list(n = f$T, k = f$m, rmse = sqrt(f$sigma[v, v]), r2 = 1 - sum(f$E[, v]^2) / tss))
            }
            self$results$equations$setNote("p", sprintf(xl("VAR(%d), estimated equation by equation from %s to %s. Standard errors and the residual covariance use T - m degrees of freedom."),
                lags, d$label[f$use[1]], d$label[n]))

            if (o$coefTable) {
                i <- 0
                for (v in o$series) {
                    tab <- ts_coef_table(f$B[, v], sqrt(f$sigma[v, v] * diag(f$XtXi)), f$T - f$m)
                    for (j in seq_len(nrow(tab))) {
                        i <- i + 1
                        self$results$coef$addRow(rowKey = i, values = c(list(eq = v, term = ts_term(rownames(f$B)[j])), as.list(tab[j, c("est", "se", "t", "p")])))
                    }
                }
            }

            roots <- ts_var_roots(f)
            if (o$stability) {
                for (i in seq_along(roots)) self$results$stab$addRow(rowKey = i, values = list(i = i, modulus = roots[i]))
                self$results$stab$setNote("s", if (max(roots) < 1) xl("All moduli are below one: the VAR is stable.") else xl("A modulus is one or more: the VAR is not stable."))
            }
            if (max(roots) >= 1 - 1e-6)
                notes <- c(notes, list(ts_note(".unstable", xl("The VAR is not stable. Impulse responses and variance shares are unreliable: consider differences or the cointegration analysis."), "warning")))

            if (o$lmTest) {
                bad <- FALSE
                for (s in seq_len(min(o$testLags, f$T - f$m - K - 2))) {
                    r <- ts_var_lm(f, s)
                    self$results$lm$addRow(rowKey = s, values = c(list(lag = s), r))
                    bad <- bad || isTRUE(r$p < 0.05)
                }
                self$results$lm$setNote("h0", xl("H0: no autocorrelation of the residuals at this lag."))
                if (bad) notes <- c(notes, list(ts_note(".lm", xl("The residuals are autocorrelated: consider more lags."), "warning")))
            }

            if (o$granger) {
                i <- 0
                for (eq in o$series) {
                    others <- setdiff(o$series, eq)
                    sets <- c(as.list(others), if (length(others) > 1) list(others))
                    for (j in seq_along(sets)) {
                        i <- i + 1
                        r <- ts_var_granger(f, eq, sets[[j]])
                        self$results$granger$addRow(rowKey = i, values = c(list(eq = eq, excluded = if (length(sets[[j]]) > 1) xl("All others") else sets[[j]]), r))
                    }
                }
                self$results$granger$setNote("h0", xl("H0: the lags of the excluded variable do not help to predict the equation's variable. This is predictive causality only."))
            }

            if (o$irfPlot || o$irfTable) private$.irf(Y, f)

            if (o$fevdTable || o$fevdPlot) {
                v <- ts_var_fevd(f, o$horizon)
                if (o$fevdTable) {
                    i <- 0
                    for (r in o$series) for (h in seq_len(o$horizon)) {
                        i <- i + 1
                        vals <- list(response = r, h = h)
                        for (s in o$series) vals[[paste0("s_", s)]] <- v[r, s, h]
                        self$results$fevd$addRow(rowKey = i, values = vals)
                    }
                    self$results$fevd$setNote("order", paste(xl("Cholesky order:"), paste(o$series, collapse = ", ")))
                }
                if (o$fevdPlot) {
                    long <- expand.grid(response = o$series, impulse = o$series, h = seq_len(o$horizon), stringsAsFactors = FALSE)
                    long$share <- as.vector(v)
                    self$results$fevdFig$setState(long)
                }
            }

            ts_notices(self, notes)
        },

        # endogenous matrix, exogenous regressors (with seasonal dummies) and time labels of the analysed sample
        .sample = function(p, ok) {
            o <- self$options
            Y <- p$y[ok, o$series, drop = FALSE]
            if (o$logs) {
                bad <- o$series[colSums(Y <= 0) > 0]
                if (length(bad)) ts_stop("The logarithm needs positive values; '%s' has values of zero or less.", bad[1])
                Y <- log(Y)
            }
            Z <- if (length(o$exog)) p$y[ok, o$exog, drop = FALSE] else NULL
            if (o$seasonal) Z <- cbind(Z, ts_season_dummies(p$cycle[ok], p$season))
            label <- p$label[ok]
            if (o$difference) {
                Y <- diff(Y); label <- label[-1]
                if (!is.null(Z)) Z <- Z[-1, , drop = FALSE]
            }
            rownames(Y) <- NULL
            list(Y = Y, Z = Z, label = label)
        },

        .irf = function(Y, f) {
            o <- self$options
            H <- o$horizon
            est <- ts_var_irf(f$A, f$sigma, H, o$irfType, o$cumulative)
            ci <- if (o$irfCI) ts_var_boot(Y, f, H, o$irfType, o$cumulative, o$boot, o$ciWidth, o$seed, function() private$.checkpoint())
            long <- expand.grid(response = o$series, impulse = o$series, h = 0:H, stringsAsFactors = FALSE)
            long$value <- as.vector(est)
            long$lo <- if (o$irfCI) as.vector(ci$lo) else NA_real_
            long$hi <- if (o$irfCI) as.vector(ci$hi) else NA_real_
            if (o$irfTable) {
                s <- long[order(match(long$impulse, o$series), match(long$response, o$series), long$h), ]
                for (i in seq_len(nrow(s)))
                    self$results$irf$addRow(rowKey = i, values = list(impulse = s$impulse[i], response = s$response[i], h = s$h[i], value = s$value[i],
                        lo = if (o$irfCI) s$lo[i] else "", hi = if (o$irfCI) s$hi[i] else ""))
                self$results$irf$setNote("type", if (o$irfType == "orth")
                    sprintf(xl("One standard deviation shocks, Cholesky order: %s."), paste(o$series, collapse = ", "))
                    else xl("Generalised responses to one standard deviation shocks; they do not depend on the order."))
            }
            if (o$irfPlot) self$results$irfFig$setState(long)
        },

        .plotIrf = function(image, ggtheme, theme, ...) {
            ts_tr_set(self)
            d <- image$state
            if (is.null(d)) return(FALSE)
            o <- self$options
            d$impulse <- factor(paste(xl("Shock:"), d$impulse), levels = paste(xl("Shock:"), o$series))
            d$response <- factor(d$response, levels = o$series)
            g <- ggplot2::ggplot(d, ggplot2::aes(x = h, y = value)) +
                ggplot2::geom_hline(yintercept = 0, colour = "grey50")
            if (!all(is.na(d$lo))) g <- g + ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), alpha = 0.2)
            g <- g + ggplot2::geom_line() +
                ggplot2::facet_grid(response ~ impulse, scales = "free_y") +
                ts_x_integer() +
                ggplot2::labs(x = xl("Horizon"), y = NULL)
            print(g + ggtheme)
            TRUE
        },

        .plotFevd = function(image, ggtheme, theme, ...) {
            ts_tr_set(self)
            d <- image$state
            if (is.null(d)) return(FALSE)
            o <- self$options
            d$response <- factor(d$response, levels = o$series)
            d$impulse <- factor(d$impulse, levels = o$series)
            g <- ggplot2::ggplot(d, ggplot2::aes(x = h, y = share, fill = impulse)) +
                ggplot2::geom_col(width = 0.8) +
                ggplot2::facet_wrap(~response, ncol = 1) +
                ts_x_integer() +
                ggplot2::labs(x = xl("Horizon"), y = xl("Share of forecast error variance"), fill = xl("Shock"))
            print(g + ggtheme)
            TRUE
        }
    )
)
