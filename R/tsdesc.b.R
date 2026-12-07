# jamovi analysis class: series check and description.

tsdescClass <- R6::R6Class(
    "tsdescClass",
    inherit = tsdescBase,
    private = list(
        .init = function() {
            ts_tr_set(self)
            o <- self$options
            ti <- self$results$timeInfo
            items <- c(freq = xl("Frequency"), first = xl("First period"), last = xl("Last period"), rows = xl("Periods in the data"), gaps = xl("Missing periods"))
            for (k in names(items)) ti$addRow(rowKey = k, values = list(item = items[[k]]))
            k <- max(1, length(o$series))
            self$results$tsPlot$setSize(640, 80 + 200 * k)
            self$results$acfFig$setSize(640, 80 + 200 * k)
        },

        .run = function() {
            ts_tr_set(self)
            o <- self$options
            if (length(o$series) == 0) return()
            p <- ts_prepare(self$data, o$series, o$time, o$freq)
            n <- length(p$label)
            vals <- list(freq = xl(ts_freq_title[[p$freq]]), first = p$label[1], last = p$label[n], rows = as.character(n),
                         gaps = if (p$freq %in% c("daily", "other") || !p$has_time) xl("Not checked") else as.character(sum(p$gaps$missing)))
            for (k in names(vals)) self$results$timeInfo$setRow(rowKey = k, values = list(value = vals[[k]]))

            notes <- ts_time_notes(p)
            problems <- list()
            for (i in seq_len(nrow(p$gaps)))
                problems <- c(problems, list(list(where = xl("All series"), what = sprintf(xl("%d period(s) absent between %s and %s"),
                                                                                      p$gaps$missing[i], p$gaps$after[i], p$gaps$before[i]))))
            plotData <- list(); acfData <- list(); usedLabels <- p$label
            for (v in o$series) {
                private$.checkpoint()
                s <- ts_one(p, v)
                if (!length(s$y)) {
                    notes <- c(notes, list(ts_note(paste0(".empty", length(notes)), sprintf(xl("'%s' has no values."), v), "warning")))
                    next
                }
                if (length(s$interior))
                    problems <- c(problems, list(list(where = v, what = sprintf(xl("%d missing value(s), at %s%s"), length(s$interior),
                        paste(utils::head(s$interior, 5), collapse = ", "), if (length(s$interior) > 5) ", ..." else ""))))
                x <- ts_transform(s, o$logs, o$diff, o$seasonalDiff, p$season, v)
                z <- x$y[!is.na(x$y)]
                self$results$overview$setRow(rowKey = v, values = list(
                    n = length(z), missing = length(s$interior), first = x$label[1], last = x$label[length(x$label)],
                    mean = mean(z), sd = stats::sd(z), min = min(z), max = max(z)))
                plotData[[v]] <- data.frame(series = v, pos = match(x$label, p$label), y = x$y, stringsAsFactors = FALSE)

                # autocorrelations need consecutive observations
                if (nrow(p$gaps) || anyNA(x$y) || length(x$y) < 8 || stats::sd(x$y) == 0) next
                N <- length(x$y)
                lbL <- if (o$lbLags > 0) o$lbLags else max(1, min(if (p$season > 1) 2 * p$season else 10, floor(N / 5)))
                lbL <- min(lbL, N - 2)
                bt <- stats::Box.test(x$y, lag = lbL, type = "Ljung-Box")
                self$results$lb$setRow(rowKey = v, values = list(lags = lbL, q = unname(bt$statistic), p = bt$p.value))
                if (o$acfTable || o$acfPlot) {
                    L <- if (o$acfLags > 0) o$acfLags else max(1, min(max(20, 2 * p$season), floor(N / 4)))
                    L <- min(L, N - 2)
                    ac <- drop(stats::acf(x$y, lag.max = L, plot = FALSE)$acf)[-1]
                    pac <- drop(stats::pacf(x$y, lag.max = L, plot = FALSE)$acf)
                    q <- N * (N + 2) * cumsum(ac^2 / (N - seq_len(L)))
                    acfData[[v]] <- data.frame(series = v, lag = seq_len(L), ac = ac, pac = pac, q = q,
                                               p = stats::pchisq(q, seq_len(L), lower.tail = FALSE), band = 1.96 / sqrt(N), stringsAsFactors = FALSE)
                }
            }
            if (nrow(p$gaps) || any(vapply(problems, function(z) z$where != xl("All series"), logical(1))))
                notes <- c(notes, list(ts_note(".gaps", xl("Periods or values are missing (see the table). Autocorrelations are not computed for the affected series, and the other time series analyses will not run on them."), "warning")))

            if (length(problems)) {
                g <- self$results$gaps
                for (i in seq_along(problems)) g$addRow(rowKey = i, values = problems[[i]])
                g$setVisible(TRUE)
            }
            if (o$acfTable) {
                a <- do.call(rbind, acfData)
                for (i in seq_len(NROW(a))) self$results$acf$addRow(rowKey = i, values = as.list(a[i, c("series", "lag", "ac", "pac", "q", "p")]))
            }
            if (o$seriesPlot && length(plotData))
                self$results$tsPlot$setState(list(d = do.call(rbind, unname(plotData)), labels = usedLabels))
            if (o$acfPlot && length(acfData))
                self$results$acfFig$setState(do.call(rbind, unname(acfData)))
            ts_notices(self, notes)
        },

        .plotSeries = function(image, ggtheme, theme, ...) {
            ts_tr_set(self)
            st <- image$state
            if (is.null(st)) return(FALSE)
            d <- st$d
            d$series <- factor(d$series, levels = unique(d$series))
            g <- ggplot2::ggplot(d, ggplot2::aes(x = pos, y = y)) +
                ggplot2::geom_line(na.rm = TRUE) +
                ggplot2::facet_wrap(~series, ncol = 1, scales = "free_y") +
                ts_x_scale(st$labels) +
                ggplot2::labs(x = NULL, y = NULL)
            print(g + ggtheme)
            TRUE
        },

        .plotAcf = function(image, ggtheme, theme, ...) {
            ts_tr_set(self)
            a <- image$state
            if (is.null(a)) return(FALSE)
            one <- function(col, name) data.frame(series = a$series, lag = a$lag, value = a[[col]], band = a$band, type = name, stringsAsFactors = FALSE)
            d <- rbind(one("ac", "ACF"), one("pac", "PACF"))
            d$series <- factor(d$series, levels = unique(a$series))
            g <- ggplot2::ggplot(d, ggplot2::aes(x = lag, y = value)) +
                ggplot2::geom_col(width = 0.3) +
                ggplot2::geom_hline(yintercept = 0) +
                ggplot2::geom_hline(ggplot2::aes(yintercept = band), linetype = "dashed") +
                ggplot2::geom_hline(ggplot2::aes(yintercept = -band), linetype = "dashed") +
                ggplot2::facet_grid(series ~ type) +
                ts_x_integer() +
                ggplot2::labs(x = xl("Lag"), y = NULL)
            print(g + ggtheme)
            TRUE
        }
    )
)
