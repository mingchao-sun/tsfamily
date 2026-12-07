# jamovi analysis class: cointegration and error correction.

tscointClass <- R6::R6Class(
    "tscointClass",
    inherit = tscointBase,
    private = list(
        .init = function() {
            ts_tr_set(self)
            o <- self$options
            self$results$beta$setVisible(o$johansen && o$vecm)
            self$results$alpha$setVisible(o$johansen && o$vecm)
            self$results$ec$setVisible(o$ardl && o$ecTable)
            ts_ci_titles(self$results$longrun, 95)
            ts_ci_titles(self$results$ec, 95)
            if (o$ardl) {
                self$results$bounds$addRow(rowKey = "F", values = list(test = xl("F (levels jointly zero)")))
                if (o$ardlCase %in% c("c3", "c5")) self$results$bounds$addRow(rowKey = "t", values = list(test = xl("t (adjustment zero)")))
            }
        },

        .run = function() {
            ts_tr_set(self)
            o <- self$options
            if (length(o$series) < 2) return()
            if (length(o$series) > 8) jmvcore::reject(xl("At most 8 series."))
            p <- ts_prepare(self$data, o$series, o$time, o$freq)
            ok <- ts_common(p, o$series)
            Y <- p$y[ok, o$series, drop = FALSE]
            if (o$logs) {
                bad <- o$series[colSums(Y <= 0) > 0]
                if (length(bad)) ts_stop("The logarithm needs positive values; '%s' has values of zero or less.", bad[1])
                Y <- log(Y)
            }
            rownames(Y) <- NULL
            label <- p$label[ok]
            if (nrow(Y) < 30) jmvcore::reject(xl("Cointegration analysis needs at least 30 observations."))
            notes <- ts_time_notes(p)
            notes <- c(notes, list(ts_note(".order", xl("These methods assume series that are I(1) (ARDL: I(0) or I(1), never I(2)): check them with the unit root tests."))))
            relations <- list()

            if (o$eg) {
                if (ncol(Y) > 6) notes <- c(notes, list(ts_note(".egk", xl("The Engle-Granger test allows at most 6 series and was left out."), "warning")))
                else relations <- c(relations, list(private$.engle(Y, label)))
            }
            if (o$johansen) {
                r <- private$.johansen(Y, label)
                notes <- c(notes, r$notes)
                relations <- c(relations, r$relations)
            }
            if (o$ardl) notes <- c(notes, private$.ardl(Y, label))

            if (o$plot && length(relations)) {
                d <- do.call(rbind, relations)
                self$results$ectPlot$setState(list(d = d, labels = label))
                self$results$ectPlot$setSize(640, 100 + 180 * length(unique(d$name)))
            }
            ts_notices(self, notes)
        },

        .engle = function(Y, label) {
            o <- self$options
            r <- ts_eg(Y[, 1], Y[, -1, drop = FALSE], o$egDet, o$lagMethod, o$lag, ts_max_lag(nrow(Y)))
            tb <- self$results$egCoef
            for (i in seq_along(r$coef)) tb$addRow(rowKey = i, values = list(term = ts_term(names(r$coef)[i]), est = unname(r$coef[i])))
            tb$setNote("dep", sprintf(xl("Dependent variable: %s. The usual standard errors are not valid in this regression and are not shown."), o$series[1]))
            self$results$egTest$setRow(rowNo = 1, values = list(stat = r$stat, cv1 = r$cv[1], cv5 = r$cv[2], cv10 = r$cv[3], p = r$p, lags = r$lag, n = r$n))
            self$results$egTest$setNote("h0", xl("H0: no cointegration. Critical values and p of MacKinnon for cointegration tests."))
            data.frame(name = xl("Engle-Granger residual"), pos = seq_along(r$resid), value = r$resid, stringsAsFactors = FALSE)
        },

        .johansen = function(Y, label) {
            o <- self$options
            notes <- list(); relations <- list()
            j <- ts_jo(Y, o$lags, o$joTrend)
            for (i in seq_len(j$K)) {
                v <- list(rank = j$rank[i], lambda = j$lambda[i], trace = j$trace[i], trace05 = j$trace05[i], trace01 = j$trace01[i],
                          max = j$max[i], max05 = j$max05[i], max01 = j$max01[i])
                self$results$joRank$addRow(rowKey = i, values = v)
            }
            chosen <- ts_jo_rank(j)
            self$results$joRank$setNote("rank", sprintf(xl("H0 in each row: at most this many cointegrating relations. The sequential trace test at 5%% gives rank %d. %d observations, VAR(%d) in levels."),
                chosen, j$T, o$lags))
            if (!o$vecm) return(list(notes = notes, relations = relations))
            r <- if (o$rank > 0) o$rank else chosen
            if (r == 0)
                return(list(notes = c(notes, list(ts_note(".rank0", xl("The trace test finds no cointegration, so no error correction model is estimated. A VAR in first differences fits this case.")))), relations = relations))
            if (r >= j$K) {
                if (o$rank > 0) jmvcore::reject(sprintf(xl("The cointegrating rank must be below the number of series (%d)."), j$K))
                return(list(notes = c(notes, list(ts_note(".full", xl("The trace test indicates full rank: the series look stationary in levels, and no error correction model is estimated."), "warning"))), relations = relations))
            }
            m <- ts_vecm(j, r)
            zrow <- function(est, se) {
                z <- est / se
                list(est = unname(est), se = if (is.na(se) || se == 0) "" else unname(se),
                     z = if (is.na(se) || se == 0) "" else unname(z), p = if (is.na(se) || se == 0) "" else unname(2 * stats::pnorm(-abs(z))))
            }
            k <- 0
            for (c_ in seq_len(r)) for (i in seq_len(nrow(m$beta))) {
                k <- k + 1
                term <- rownames(m$beta)[i]
                term <- ts_term(switch(term, "_cons" = "Constant", "_trend" = "Trend", term))
                self$results$beta$addRow(rowKey = k, values = c(list(ce = sprintf(xl("Relation %d"), c_), term = term), zrow(m$beta[i, c_], m$beta_se[i, c_])))
            }
            self$results$beta$setNote("norm", sprintf(xl("Normalisation: the first %d series have coefficient one or zero. Each relation is the sum of coefficient times term and is stationary."), r))
            k <- 0
            for (eq in j$names) for (i in seq_len(nrow(m$B))) {
                k <- k + 1
                self$results$alpha$addRow(rowKey = k, values = c(list(eq = paste("D", eq), term = ts_term(rownames(m$B)[i])), zrow(m$B[i, eq], m$se[i, eq])))
            }
            roots <- ts_var_roots(m)
            free <- roots[-seq_len(min(j$K - r, length(roots)))]
            self$results$alpha$setNote("stab", sprintf(xl("The model imposes %d unit root(s); the largest other modulus of the companion matrix is %.3f."),
                j$K - r, if (length(free)) max(free) else 0))
            if (length(free) && max(free) >= 1)
                notes <- c(notes, list(ts_note(".unstable", xl("The error correction model is not stable beyond the imposed unit roots: check the rank and the lags."), "warning")))
            for (c_ in seq_len(r))
                relations <- c(relations, list(data.frame(name = sprintf(xl("Johansen relation %d"), c_), pos = j$use, value = unname(m$ect[, c_]), stringsAsFactors = FALSE)))
            list(notes = notes, relations = relations)
        },

        .ardl = function(Y, label) {
            o <- self$options
            case <- as.integer(substr(o$ardlCase, 2, 2))
            y <- Y[, 1]; x <- Y[, -1, drop = FALSE]
            lags <- if (o$ardlLags == "fixed") list(p = o$ardlP, q = rep(o$ardlQ, ncol(x))) else
                ts_ardl_select(y, x, o$maxLag, case, o$ardlLags, tick = function() private$.checkpoint())
            r <- ts_ardl(y, x, lags$p, lags$q, case, yname = o$series[1])
            notes <- list()
            for (s in c("F", "t")) {
                if (s == "t" && !case %in% c(3, 5)) next
                value <- r[[s]]
                cv <- ts_pss_cv(s, case, r$k)
                row <- list(value = value)
                if (!is.null(cv)) {
                    row <- c(row, list(a10 = cv$i0[1], b10 = cv$i1[1], a05 = cv$i0[2], b05 = cv$i1[2], a01 = cv$i0[3], b01 = cv$i1[3]))
                    beyond <- function(bound) if (s == "F") value > bound else value < bound
                    row$result <- if (beyond(cv$i1[2])) xl("Level relationship") else if (!beyond(cv$i0[2])) xl("No level relationship") else xl("Inconclusive")
                }
                self$results$bounds$setRow(rowKey = s, values = row)
            }
            self$results$bounds$setNote("model", sprintf(xl("ARDL(%s), dependent variable %s, %d observations from %s. Asymptotic critical values simulated after Pesaran, Shin and Smith."),
                paste(c(r$p, r$q), collapse = ", "), o$series[1], r$fit$n, label[r$use[1]]))
            if (r$k > 6) self$results$bounds$setNote("k", xl("Critical values are tabulated for at most 6 regressors."))

            lr <- self$results$longrun
            i <- 0
            for (term in names(r$longrun)) {
                i <- i + 1
                lr$addRow(rowKey = i, values = c(list(term = ts_term(if (term == "Intercept") "Constant" else term)), as.list(r$longrun[[term]])))
            }
            lr$setNote("adj", sprintf(xl("Adjustment coefficient: %.4f (SE %.4f). The long-run coefficients are meaningful only if there is a level relationship."), r$adj, r$adj_se))
            if (o$ecTable) {
                for (i in seq_len(nrow(r$ec))) self$results$ec$addRow(rowKey = i, values = utils::modifyList(as.list(r$ec[i, ]), list(term = ts_term(r$ec$term[i]))))
                self$results$ec$setNote("dep", sprintf(xl("Dependent variable: first difference of %s. The t value of the lagged level has the bounds distribution, not the usual one."), o$series[1]))
            }
            if (r$adj >= 0)
                notes <- c(notes, list(ts_note(".adj", xl("The ARDL adjustment coefficient is not negative: the model does not return to a long-run relation."), "warning")))
            e <- r$fit$resid
            if (ts_bg(e, r$X, 1)$p < 0.05)
                notes <- c(notes, list(ts_note(".ardlbg", xl("The ARDL residuals are autocorrelated, which invalidates the bounds test: use more lags."), "warning")))
            notes
        },

        .plotEct = function(image, ggtheme, theme, ...) {
            ts_tr_set(self)
            st <- image$state
            if (is.null(st)) return(FALSE)
            d <- st$d
            d$name <- factor(d$name, levels = unique(d$name))
            g <- ggplot2::ggplot(d, ggplot2::aes(x = pos, y = value)) +
                ggplot2::geom_hline(yintercept = 0, colour = "grey50") +
                ggplot2::geom_line() +
                ggplot2::facet_wrap(~name, ncol = 1, scales = "free_y") +
                ts_x_scale(st$labels) +
                ggplot2::labs(x = NULL, y = NULL)
            print(g + ggtheme)
            TRUE
        }
    )
)

# Shown through variables (listed so that the catalogue tool finds them): xl("Intercept") xl("Trend") xl("Time") xl("Level change") xl("Slope change") xl("Constant")
# xl("Annual") xl("Quarterly") xl("Monthly") xl("Weekly") xl("Daily (trading days)") xl("Other")
