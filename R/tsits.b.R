# jamovi analysis class: interrupted time series (segmented regression), optionally controlled.

tsitsClass <- R6::R6Class(
    "tsitsClass",
    inherit = tsitsBase,
    private = list(
        .init = function() {
            ts_tr_set(self)
            o <- self$options
            ts_ci_titles(self$results$coef, o$ciWidth)
            ts_ci_titles(self$results$effects, o$ciWidth)
            self$results$itsPlot$setSize(640, if (is.null(o$control)) 360 else 720)
            self$results$diag$getColumn("rho")$setVisible(o$errors == "ar1")
        },

        .run = function() {
            ts_tr_set(self)
            o <- self$options
            if (is.null(o$dep)) return()
            start <- trimws(o$start)
            if (start == "") {
                ts_notices(self, list(ts_note(".start", xl("Type the first period of the intervention (as written in the time variable, or the row number without one)."))))
                return()
            }
            if (!o$level && !o$slope) jmvcore::reject(xl("Select a level change, a slope change or both."))
            if (!is.null(o$control) && o$control == o$dep) jmvcore::reject(xl("The control series must differ from the outcome."))
            vars <- c(o$dep, o$control)
            p <- ts_prepare(self$data, vars, o$time, o$freq)
            ok <- ts_common(p, vars)
            label <- p$label[ok]
            n <- length(ok)
            t0 <- private$.startPosition(p, ok, start)
            pre <- t0 - 1; post <- n - t0 + 1
            if (pre < 3 || post < 3) jmvcore::reject(sprintf(xl("At least 3 periods are needed before and after the intervention (found %d and %d)."), pre, post))

            time <- seq_len(n); D <- as.numeric(time >= t0)
            X <- cbind("Intercept" = 1, "Time" = time)
            if (o$level) X <- cbind(X, "Level change" = D)
            if (o$slope) X <- cbind(X, "Slope change" = D * (time - t0))
            if (o$seasonal) X <- cbind(X, ts_season_dummies(p$cycle[ok], p$season))

            series <- list(unname(p$y[ok, o$dep])); names(series) <- o$dep
            if (!is.null(o$control)) {
                series[[o$control]] <- unname(p$y[ok, o$control])
                series[["Difference"]] <- series[[1]] - series[[2]]
            }

            notes <- ts_time_notes(p)
            plotData <- list()
            for (i in seq_along(series)) {
                private$.checkpoint()
                s <- names(series)[i]
                show <- function(n) if (i == 3) xl("Difference") else n
                y <- series[[i]]
                fit <- if (o$errors == "ar1") ts_prais(y, X) else ts_fit(y, X, o$errors, o$hacLags)

                tab <- ts_coef_table(fit$coef, sqrt(diag(fit$V)), fit$df, o$ciWidth)
                for (j in seq_len(nrow(tab)))
                    self$results$coef$addRow(rowKey = paste(i, j), values = c(list(series = show(s), term = ts_term(names(fit$coef)[j])), as.list(tab[j, ])))

                when <- stats::setNames(list(0), xl("At the start"))
                if (o$slope) {
                    if (t0 + o$horizon <= n) when[[sprintf(xl("After %d periods"), o$horizon)]] <- o$horizon
                    when[[xl("At the end")]] <- n - t0
                } else names(when) <- xl("All periods after")
                for (w in names(when)) {
                    k <- when[[w]]
                    a <- stats::setNames(numeric(length(fit$coef)), names(fit$coef))
                    if (o$level) a["Level change"] <- 1
                    if (o$slope) a["Slope change"] <- k
                    r <- ts_lincom(fit, a, o$ciWidth)
                    self$results$effects$addRow(rowKey = paste(i, w), values = list(
                        series = show(s), when = w, period = if (o$slope) label[t0 + k] else "", est = r$est, se = r$se, p = r$p, lo = r$lo, hi = r$hi))
                }

                bg <- ts_bg(fit$innov, fit$Xt, o$testLags)
                if (o$diagnostics)
                    self$results$diag$addRow(rowKey = i, values = list(series = show(s), n = n, pre = pre, post = post,
                        rho = if (is.na(fit$rho)) "" else fit$rho, dw = ts_dw(fit$innov), bg = bg$stat, p = bg$p))
                if (i == 1 && bg$p < 0.05 && o$errors == "classical")
                    notes <- c(notes, list(ts_note(".autocorr", xl("The residuals are autocorrelated: standard errors for independent errors are not reliable."), "warning")))

                X0 <- X
                for (term in intersect(c("Level change", "Slope change"), colnames(X0))) X0[, term] <- 0
                cf <- drop(X0 %*% fit$coef); cf[time < t0] <- NA
                plotData[[i]] <- data.frame(series = show(s), pos = time, y = y, fitted = fit$fitted, cf = cf, after = D, stringsAsFactors = FALSE)

                if (i == 1) {
                    ts_save(self, "resid", p$row[ok], fit$resid)
                    ts_save(self, "fitted", p$row[ok], fit$fitted)
                }
                q <- fit$q
            }

            self$results$coef$setNote("se", switch(o$errors,
                classical = xl("Standard errors for independent errors."),
                hac = sprintf(xl("Newey-West standard errors with %d lag(s)."), q),
                ar1 = xl("Prais-Winsten estimates with AR(1) errors.")))
            self$results$coef$setNote("time", sprintf(xl("Time counts the periods from 1; the intervention starts at %s (period %d). Slope change counts from 0 at that period."), label[t0], t0))
            if (!is.null(o$control))
                self$results$coef$setNote("diff", xl("Difference is the outcome minus the control series; its level and slope changes are the controlled estimates."))
            if (o$horizon + t0 > n && o$slope)
                notes <- c(notes, list(ts_note(".horizon", sprintf(xl("The data end before %d periods after the start."), o$horizon))))
            notes <- c(notes, list(ts_note(".causal",
                xl("The change is an effect of the intervention only if nothing else changed at that time and the earlier trend would have continued."))))
            if (o$plot) self$results$itsPlot$setState(list(d = do.call(rbind, plotData), labels = label, t0 = t0))
            ts_notices(self, notes)
        },

        # position (in the common sample) of the first period of the intervention
        .startPosition = function(p, ok, start) {
            label <- p$label[ok]
            if (!p$has_time) {
                k <- suppressWarnings(as.integer(start))
                at <- which(as.integer(label) >= k)
            } else {
                key <- tryCatch(ts_index(c(label, start), self$options$freq)$order, error = function(e) NULL)
                if (is.null(key))
                    jmvcore::reject(sprintf(xl("'%s' is not a time value in the same format as the time variable (for example %s)."), start, label[1]))
                at <- which(key[seq_along(label)] >= key[length(key)])
            }
            if (!length(at) || is.na(at[1])) jmvcore::reject(sprintf(xl("'%s' is after the last period of the data (%s)."), start, label[length(label)]))
            at[1]
        },

        .plotIts = function(image, ggtheme, theme, ...) {
            ts_tr_set(self)
            st <- image$state
            if (is.null(st)) return(FALSE)
            d <- st$d
            d$series <- factor(d$series, levels = unique(d$series))
            g <- ggplot2::ggplot(d, ggplot2::aes(x = pos)) +
                ggplot2::geom_vline(xintercept = st$t0 - 0.5, colour = "grey50") +
                ggplot2::geom_point(ggplot2::aes(y = y), size = 1, colour = "grey40") +
                ggplot2::geom_line(ggplot2::aes(y = fitted, group = after), linewidth = 0.8) +
                ggplot2::geom_line(ggplot2::aes(y = cf), linetype = "dashed", na.rm = TRUE) +
                ggplot2::facet_wrap(~series, ncol = 1, scales = "free_y") +
                ts_x_scale(st$labels) +
                ggplot2::labs(x = NULL, y = NULL, caption = xl("Solid: fitted. Dashed: counterfactual without the intervention."))
            print(g + ggtheme)
            TRUE
        }
    )
)
