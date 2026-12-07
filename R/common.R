# Helpers shared by the analysis classes.

# jmvcore's .() only works inside an R6 method; the engines and helpers are plain functions, so every analysis
# entry point and plot method stores a translator here first (ts_tr_set(self)). Without one, text stays English.
.ts_i18n <- new.env()
ts_tr_set <- function(self) {
    .ts_i18n$f <- function(text) tryCatch(self$options$translate(text), error = function(e) text)
    invisible(NULL)
}
xl <- function(text) {
    f <- .ts_i18n$f
    if (is.null(f)) text else f(text)
}

# Names of regression terms as shown to the user. The English names stay the keys inside the analyses.
ts_term <- function(x) {
    vapply(as.character(x), function(s) {
        if (s %in% c("Intercept", "Trend", "Time", "Level change", "Slope change", "Constant")) return(xl(s))
        if (grepl("^Error correction [0-9]+$", s)) return(sprintf(xl("Error correction %s"), sub("^Error correction ", "", s)))
        if (grepl("^Season [0-9]+$", s)) return(sprintf(xl("Season %s"), sub("^Season ", "", s)))
        if (grepl(" [(]lag [0-9]+[)]$", s))
            return(sprintf(xl("%1$s (lag %2$s)"), ts_term(sub(" [(]lag [0-9]+[)]$", "", s)), sub("^.*[(]lag ([0-9]+)[)]$", "\\1", s)))
        s
    }, character(1), USE.NAMES = FALSE)
}

# Messages about the state of the results are jmvcore Notices at the top of the results.
# items: list of list(name =, text =, type = "info" | "warning").
ts_notices <- function(self, items) {
    for (it in rev(items)) {
        ty <- if (identical(it$type, "warning")) jmvcore::NoticeType$WARNING else jmvcore::NoticeType$INFO
        self$results$insert(1, jmvcore::Notice$new(self$options, name = it$name, type = ty, content = it$text))
    }
    invisible(NULL)
}

ts_note <- function(name, text, type = "info") list(name = name, text = text, type = type)

# Notices about how the time variable was used.
ts_time_notes <- function(p) {
    out <- list()
    if (!p$has_time) out <- c(out, list(ts_note(".notime", xl("No time variable: the rows are taken as consecutive periods in their current order."))))
    if (p$sorted) out <- c(out, list(ts_note(".sorted", xl("The rows were not in time order; they were sorted by the time variable for the analysis (the data set is unchanged)."))))
    if (p$has_time && p$freq %in% c("daily", "other"))
        out <- c(out, list(ts_note(".sequence", xl("The observations are treated as one sequence; calendar gaps are not checked for this frequency."))))
    out
}

ts_freq_title <- c(annual = "Annual", quarterly = "Quarterly", monthly = "Monthly", weekly = "Weekly", daily = "Daily (trading days)", other = "Other")

# x axis of a series plot: positions with time labels at a few of them.
ts_x_scale <- function(labels) {
    at <- unique(round(pretty(seq_along(labels), 6)))
    at <- at[at >= 1 & at <= length(labels)]
    ggplot2::scale_x_continuous(breaks = at, labels = labels[at])
}

# x axis in whole periods (lags, horizons).
ts_x_integer <- function() ggplot2::scale_x_continuous(breaks = function(l) { b <- pretty(l, 5); b[b == round(b)] })

# Super-title "95% Confidence Interval" over the two interval columns of a table.
ts_ci_titles <- function(tbl, level) {
    for (cn in c("lo", "hi")) tbl$getColumn(cn)$setSuperTitle(sprintf(xl("%s%% Confidence Interval"), format(level)))
    invisible(NULL)
}

# Writes values back to the data set: 'rows' are the row numbers of the values in the analysed data.
ts_save <- function(self, name, rows, values) {
    out <- self$results[[name]]
    if (!isTRUE(self$options[[name]]) || !out$isNotFilled()) return(invisible(NULL))
    full <- rep(NA_real_, nrow(self$data))
    full[rows] <- values
    out$setRowNums(rownames(self$data))
    out$setValues(full)
    invisible(NULL)
}

# Seasonal dummy columns "Season 2", ... from the position of each observation in the cycle.
ts_season_dummies <- function(cycle, season) {
    if (season < 2) ts_stop("Seasonal dummies need quarterly, monthly, weekly or daily data (set the frequency).")
    m <- vapply(2:season, function(s) as.numeric(cycle == s), numeric(length(cycle)))
    m <- matrix(m, nrow = length(cycle), dimnames = list(NULL, paste("Season", 2:season)))
    m[, colSums(m) > 0, drop = FALSE]
}
