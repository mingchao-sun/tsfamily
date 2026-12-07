# jamovi analysis class: unit root and stationarity tests.

tsunitClass <- R6::R6Class(
    "tsunitClass",
    inherit = tsunitBase,
    private = list(
        .titles = c(adf = "ADF", dfgls = "DF-GLS", pp = "Phillips-Perron Z(t)", kpss = "KPSS", za = "Zivot-Andrews"),

        # selected tests that exist for the chosen deterministic terms
        .tests = function() {
            o <- self$options
            sel <- names(private$.titles)[c(o$adf, o$dfgls, o$pp, o$kpss, o$za)]
            if (o$det == "none") sel <- setdiff(sel, c("dfgls", "kpss", "za"))
            sel
        },

        .forms = function() if (self$options$difference) c(level = "Level", diff = "First difference") else c(level = "Level"),

        .init = function() {
            ts_tr_set(self)
            o <- self$options
            tb <- self$results$tests
            for (v in o$series) for (f in names(private$.forms())) for (tt in private$.tests())
                tb$addRow(rowKey = paste(v, f, tt, sep = "\r"),
                          values = list(series = v, form = xl(private$.forms()[[f]]), test = xl(private$.titles[[tt]])))
            tb$getColumn("brk")$setVisible("za" %in% private$.tests())
            tb$getColumn("p")$setVisible(any(c("adf", "pp", "kpss") %in% private$.tests()))
            self$results$summary$getColumn("diff")$setVisible(o$difference)
        },

        .run = function() {
            ts_tr_set(self)
            o <- self$options
            tests <- private$.tests()
            if (length(o$series) == 0 || !length(tests)) {
                if (length(o$series) && !length(tests))
                    ts_notices(self, list(ts_note(".notest", xl("Select at least one test. DF-GLS, KPSS and Zivot-Andrews need a constant or a trend."), "warning")))
                return()
            }
            p <- ts_prepare(self$data, o$series, o$time, o$freq)
            ts_require_complete(p, o$series)
            notes <- ts_time_notes(p)
            skipped <- c(o$dfgls, o$kpss, o$za) & o$det == "none"
            if (any(skipped))
                notes <- c(notes, list(ts_note(".none", xl("DF-GLS, KPSS and Zivot-Andrews are not defined without deterministic terms and were left out."), "warning")))

            for (v in o$series) {
                s <- ts_transform(ts_one(p, v), log = o$logs, name = v)
                if (length(s$y) < 20) jmvcore::reject(sprintf(xl("'%s' has %d values; unit root tests need at least 20."), v, length(s$y)))
                if (stats::sd(diff(s$y)) == 0) jmvcore::reject(sprintf(xl("'%s' has no variation around a straight line; it cannot be tested."), v))
                verdict <- list()
                for (f in names(private$.forms())) {
                    y <- if (f == "level") s$y else diff(s$y)
                    label <- if (f == "level") s$label else s$label[-1]
                    # a trend in the level becomes a constant in the first difference
                    det <- if (f == "diff" && o$det == "trend") "constant" else o$det
                    for (tt in tests) {
                        private$.checkpoint()
                        r <- private$.one(tt, y, det)
                        stationary <- r$stat < r$cv[2]
                        result <- if (tt == "kpss") { if (stationary) xl("Stationarity not rejected") else xl("Stationarity rejected") } else
                            { if (stationary) xl("Unit root rejected") else xl("Unit root not rejected") }
                        if (tt != "za") verdict[[f]] <- c(verdict[[f]], stationary)
                        self$results$tests$setRow(rowKey = paste(v, f, tt, sep = "\r"), values = list(
                            stat = r$stat, cv1 = r$cv[1], cv5 = r$cv[2], cv10 = r$cv[3], p = if (is.na(r$p)) "" else r$p,
                            lags = r$lag, n = r$n, brk = if (tt == "za") label[r$after + 1] else "", result = result))
                    }
                }
                self$results$summary$setRow(rowKey = v, values = private$.summary(verdict))
            }

            tb <- self$results$tests
            tb$setNote("h0", xl("H0 of ADF, DF-GLS, Phillips-Perron and Zivot-Andrews: unit root. H0 of KPSS: stationarity."))
            if (o$det == "trend" && o$difference) tb$setNote("diff", xl("The first differences are tested with a constant only."))
            if ("kpss" %in% tests) tb$setNote("kpss", xl("KPSS p-values are interpolated from four critical values and limited to the range 0.01 to 0.10."))
            if ("za" %in% tests) tb$setNote("za", xl("Zivot-Andrews always includes a trend; Break is the first period of the new regime. Its H0 has no break."))
            sm <- self$results$summary
            sm$setNote("rule", paste0(xl("I(0): every selected test points to stationarity in levels. I(1): every test points to a unit root in levels and to stationarity in first differences. Otherwise the tests disagree."),
                                      if ("za" %in% tests) paste0(" ", xl("Zivot-Andrews is not counted.")) else ""))
            ts_notices(self, notes)
        },

        .one = function(test, y, det) {
            o <- self$options
            n <- length(y)
            maxlag <- if (o$maxLag > 0) min(o$maxLag, floor((n - 1) / 2) - 5) else ts_max_lag(n)
            maxlag <- max(0, maxlag)
            switch(test,
                adf = ts_adf(y, det, o$lagMethod, o$lag, maxlag),
                dfgls = ts_dfgls(y, det, o$lagMethod, o$lag, maxlag),
                pp = ts_pp(y, det, o$bandwidth),
                kpss = ts_kpss(y, det, o$bandwidth),
                za = ts_za(y, o$zaBreak, o$lagMethod, o$lag, maxlag, o$zaTrim))
        },

        .summary = function(verdict) {
            say <- function(v) if (is.null(v)) "" else if (all(v)) "Stationary" else if (!any(v)) "Unit root" else "Tests disagree"
            level <- say(verdict$level); d <- say(verdict$diff)
            hint <- if (level == "") "" else if (level == "Stationary") "I(0)" else if (level == "Unit root" && d == "Stationary") "I(1)" else
                if (level == "Unit root" && d == "Unit root") "I(2) or higher" else if (level == "Unit root" && d == "") "Unit root" else "No clear answer"
            show <- function(s) if (s == "") "" else xl(s)
            list(level = show(level), diff = show(d), hint = show(hint))
        }
    )
)

# Verdict words built in .summary (listed so that the catalogue tool finds them):
# xl("Stationary") xl("Unit root") xl("Tests disagree") xl("I(0)") xl("I(1)") xl("I(2) or higher") xl("No clear answer")
# xl("Level") xl("First difference") xl("ADF") xl("DF-GLS") xl("Phillips-Perron Z(t)") xl("KPSS") xl("Zivot-Andrews")
