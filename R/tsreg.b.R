# jamovi analysis class: time series regression (static, distributed lag and ADL models).

tsregClass <- R6::R6Class(
    "tsregClass",
    inherit = tsregBase,
    private = list(
        .init = function() {
            ts_tr_set(self)
            o <- self$options
            ts_ci_titles(self$results$coef, o$ciWidth)
            ts_ci_titles(self$results$longrun, o$ciWidth)
            self$results$longrun$setVisible(o$longRun && length(o$regs) > 0 && (o$yLags > 0 || o$xLags > 0))
            if (o$diagnostics) {
                items <- list(bg = c(xl("Breusch-Godfrey (autocorrelation)"), sprintf(xl("No autocorrelation up to lag %d"), o$testLags)),
                              arch = c(xl("ARCH LM"), sprintf(xl("No ARCH effects up to lag %d"), o$testLags)),
                              bp = c(xl("Breusch-Pagan (Koenker)"), xl("Constant error variance")),
                              jb = c(xl("Jarque-Bera"), xl("Normal errors")))
                for (k in names(items)) self$results$diag$addRow(rowKey = k, values = list(test = items[[k]][1], h0 = items[[k]][2]))
            }
        },

        .run = function() {
            ts_tr_set(self)
            o <- self$options
            if (is.null(o$dep) || (length(o$regs) == 0 && o$yLags == 0 && !o$trend && !o$seasonal)) return()
            if (o$dep %in% o$regs) jmvcore::reject(xl("The dependent variable cannot also be a regressor; use lags of the dependent variable instead."))
            vars <- c(o$dep, o$regs)
            p <- ts_prepare(self$data, vars, o$time, o$freq)
            ok <- ts_common(p, vars)
            d <- private$.design(p, ok)
            fit <- ts_fit(d$y, d$X, o$se, o$hacLags)
            n <- fit$n
            label <- p$label[ok][d$use]
            notes <- ts_time_notes(p)

            self$results$model$setRow(rowNo = 1, values = list(n = n, first = label[1], last = label[n], r2 = fit$r2, adjr2 = fit$adjr2, sigma = fit$sigma))

            tab <- ts_coef_table(fit$coef, sqrt(diag(fit$V)), fit$df, o$ciWidth)
            for (i in seq_len(nrow(tab)))
                self$results$coef$addRow(rowKey = i, values = c(list(term = ts_term(names(fit$coef)[i])), as.list(tab[i, ])))
            self$results$coef$setNote("se", switch(o$se,
                classical = xl("Classical standard errors; they are too small when the errors are autocorrelated."),
                hc1 = xl("Heteroskedasticity-robust (HC1) standard errors; they do not allow for autocorrelation."),
                hac = sprintf(xl("Newey-West standard errors with %d lag(s), Bartlett weights and n/(n - k) adjustment."), fit$q)))

            if (self$results$longrun$visible) {
                total <- sum(fit$coef[d$yterms])
                for (x in o$regs) {
                    r <- ts_longrun(fit, d$xterms[[x]], d$yterms, o$ciWidth)
                    self$results$longrun$addRow(rowKey = x, values = c(list(term = x), as.list(r)))
                }
                self$results$longrun$setNote("lr", xl("Sum of the coefficients of the variable divided by one minus the sum of the lagged dependent variable; delta method."))
                if (total >= 1)
                    notes <- c(notes, list(ts_note(".explosive", xl("The coefficients of the lagged dependent variable sum to one or more: there is no stable long-run effect."), "warning")))
            }

            if (o$diagnostics) {
                e <- fit$resid
                res <- list(bg = ts_bg(e, d$X, o$testLags), arch = ts_arch(e, o$testLags), jb = ts_jb(e))
                if (ncol(d$X) > 1) res$bp <- ts_bp(e, d$X)
                for (k in names(res)) self$results$diag$setRow(rowKey = k, values = res[[k]])
                if (res$bg$p < 0.05 && o$se != "hac")
                    notes <- c(notes, list(ts_note(".autocorr", xl("The residuals are autocorrelated: consider Newey-West standard errors or more lags."), "warning")))
                if (res$bg$p < 0.05 && o$yLags > 0)
                    notes <- c(notes, list(ts_note(".lagdep", xl("With lags of the dependent variable, autocorrelated errors make the coefficients inconsistent: add lags."), "warning")))
            }

            if (o$cusum) {
                private$.checkpoint()
                cs <- ts_cusum(d$y, d$X)
                if (!is.null(cs)) self$results$cusumPlot$setState(list(pos = cs$pos, cusum = cs$cusum, bound = cs$bound, labels = label))
            }

            rows <- p$row[ok][d$use]
            ts_save(self, "resid", rows, fit$resid)
            ts_save(self, "fitted", rows, fit$fitted)
            ts_notices(self, notes)
        },

        # y, X and the names of the terms that belong to each variable
        .design = function(p, ok) {
            o <- self$options
            Y <- p$y[ok, , drop = FALSE]
            n <- nrow(Y)
            L <- max(o$yLags, if (length(o$regs)) o$xLags else 0)
            if (n - L < 5) jmvcore::reject(xl("Too few observations for the requested lags."))
            use <- (L + 1):n
            cols <- list("Intercept" = rep(1, length(use)))
            xterms <- list(); yterms <- character(0)
            for (x in o$regs) for (j in 0:o$xLags) {
                name <- if (j == 0) x else sprintf("%s (lag %d)", x, j)
                cols[[name]] <- Y[use - j, x]
                xterms[[x]] <- c(xterms[[x]], name)
            }
            for (j in seq_len(o$yLags)) {
                name <- sprintf("%s (lag %d)", o$dep, j)
                cols[[name]] <- Y[use - j, o$dep]
                yterms <- c(yterms, name)
            }
            if (o$trend) cols[["Trend"]] <- use
            X <- do.call(cbind, cols)
            if (o$seasonal) X <- cbind(X, ts_season_dummies(p$cycle[ok][use], p$season))
            list(y = unname(Y[use, o$dep]), X = X, use = use, xterms = xterms, yterms = yterms)
        },

        .plotCusum = function(image, ggtheme, theme, ...) {
            ts_tr_set(self)
            st <- image$state
            if (is.null(st)) return(FALSE)
            d <- data.frame(pos = st$pos, cusum = st$cusum, bound = st$bound)
            g <- ggplot2::ggplot(d, ggplot2::aes(x = pos)) +
                ggplot2::geom_hline(yintercept = 0) +
                ggplot2::geom_line(ggplot2::aes(y = cusum)) +
                ggplot2::geom_line(ggplot2::aes(y = bound), linetype = "dashed") +
                ggplot2::geom_line(ggplot2::aes(y = -bound), linetype = "dashed") +
                ts_x_scale(st$labels) +
                ggplot2::labs(x = NULL, y = xl("CUSUM (5% bounds)"))
            print(g + ggtheme)
            TRUE
        }
    )
)
