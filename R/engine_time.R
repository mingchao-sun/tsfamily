# Time engine: parses time labels, orders the observations, finds duplicates, gaps and missing values, and transforms series.
# Base R only. Time columns are read through their labels (never factor codes), because jamovi has no date type.

# The format string is translated when a translator has been stored (see ts_tr_set in common.R).
ts_stop <- function(fmt, ...) stop(sprintf(if (exists("xl", mode = "function")) xl(fmt) else fmt, ...), call. = FALSE)

ts_season <- c(annual = 1L, quarterly = 4L, monthly = 12L, weekly = 52L, daily = 5L, other = 1L)

# Column of the data set to character labels; whole numbers are written without exponent or decimals.
ts_labels <- function(x) {
    if (is.numeric(x) && !is.factor(x)) {
        v <- as.numeric(x)
        out <- ifelse(is.na(v), NA_character_, ifelse(v == round(v), sprintf("%.0f", v), as.character(v)))
    } else {
        out <- trimws(as.character(x))
    }
    out[!is.na(out) & out == ""] <- NA_character_
    out
}

# Which format do the (non-missing) labels have? All of them must have the same one.
ts_format <- function(lab) {
    patterns <- c(quarterly = "^[0-9]{4}[-: ]?[Qq][1-4]$",
                  monthly = "^[0-9]{4}([Mm]|[-/])[0-9]{1,2}$",
                  date = "^[0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}([ T].*)?$",
                  integer = "^-?[0-9]+$")
    for (k in names(patterns)) {
        hit <- grepl(patterns[[k]], lab)
        if (hit[1]) {
            if (!all(hit))
                ts_stop("The time variable mixes formats: '%s' does not look like '%s'.", lab[!hit][1], lab[1])
            return(k)
        }
    }
    if (grepl("^-?[0-9]*[.][0-9]+$", lab[1]))
        ts_stop("Decimal time values such as '%s' are not supported. Use labels like 2020-01, 2020Q1 or 2020-01-31.", lab[1])
    ts_stop("The time value '%s' is not recognised. Supported: 2020, 2020-01, 2020M01, 2020Q1, 2020-01-31, 2020/1/31.", lab[1])
}

# labels (no missing values) -> list(order = sort key, index = period number used to find gaps or NULL, step, freq)
ts_index <- function(lab, freq = "auto") {
    kind <- ts_format(lab)
    num <- function(pattern, i) as.integer(sub(pattern, paste0("\\", i), lab))
    clash <- function() ts_stop("The frequency '%s' does not fit time values like '%s'. Choose Automatic.", freq, lab[1])
    if (kind %in% c("quarterly", "monthly")) {
        p <- "^([0-9]{4})[^0-9]*([0-9]{1,2})$"
        y <- num(p, 1); s <- num(p, 2); m <- if (kind == "quarterly") 4L else 12L
        if (any(s < 1 | s > m)) ts_stop("'%s' is not a valid time value.", lab[s < 1 | s > m][1])
        if (!freq %in% c("auto", kind, "other")) clash()
        key <- y * m + s - 1
        return(list(order = key, index = if (freq == "other") NULL else key, step = 1, freq = if (freq == "other") "other" else kind))
    }
    if (kind == "integer") {
        key <- as.numeric(lab)
        if (freq == "auto") freq <- if (all(key >= 1000 & key <= 2999)) "annual" else "other"
        d <- diff(sort(unique(key)))
        return(list(order = key, index = key, step = if (length(d)) min(d) else 1, freq = freq))
    }
    date <- as.Date(sub("[ T].*$", "", gsub("/", "-", lab)), format = "%Y-%m-%d")
    if (anyNA(date)) ts_stop("'%s' is not a valid date.", lab[is.na(date)][1])
    key <- as.numeric(date)
    if (freq == "auto") {
        d <- diff(sort(unique(key))); m <- if (length(d)) stats::median(d) else 0
        freq <- if (m > 0 && m <= 4) "daily" else if (m >= 6 && m <= 8) "weekly" else if (m >= 27 && m <= 32) "monthly" else
            if (m >= 85 && m <= 95) "quarterly" else if (m >= 360 && m <= 370) "annual" else "other"
    }
    y <- as.integer(format(date, "%Y")); mo <- as.integer(format(date, "%m"))
    index <- switch(freq, annual = y, quarterly = y * 4 + (mo - 1) %/% 3, monthly = y * 12 + mo - 1,
                    weekly = round((key - min(key)) / 7), NULL)      # daily and other: the observations form the sequence
    list(order = key, index = index, step = 1, freq = freq)
}

# data: data frame; vars: names of the series; time: name of the time variable or NULL.
# Returns the series ordered by time: list(y = numeric matrix, label, freq, season, sorted, gaps, has_time)
#   gaps: data frame(after, before, missing) of absent periods.
ts_prepare <- function(data, vars, time = NULL, freq = "auto") {
    y <- vapply(vars, function(v) as.numeric(jmvcore::toNumeric(data[[v]])), numeric(nrow(data)))
    y <- matrix(y, nrow = nrow(data), dimnames = list(NULL, vars))
    empty <- rowSums(!is.na(y)) == 0
    gaps <- data.frame(after = character(0), before = character(0), missing = integer(0), stringsAsFactors = FALSE)
    if (is.null(time)) {
        if (!any(!empty)) ts_stop("The series have no values.")
        keep <- seq_len(max(which(!empty)))
        f <- if (freq == "auto") "other" else freq
        return(list(y = y[keep, , drop = FALSE], label = as.character(keep), freq = f, season = ts_season[[f]],
                    sorted = FALSE, gaps = gaps, has_time = FALSE, row = keep, cycle = (keep - 1) %% ts_season[[f]] + 1))
    }
    lab <- ts_labels(data[[time]])
    if (any(is.na(lab) & !empty))
        ts_stop("The time variable is empty in row %d although the series have values there.", which(is.na(lab) & !empty)[1])
    row <- which(!is.na(lab))
    y <- y[row, , drop = FALSE]
    lab <- lab[row]
    if (!length(lab)) ts_stop("The time variable has no values.")
    ix <- ts_index(lab, freq)
    o <- order(ix$order)
    sorted <- is.unsorted(ix$order)
    y <- y[o, , drop = FALSE]; lab <- lab[o]; row <- row[o]
    key <- if (is.null(ix$index)) ix$order[o] else ix$index[o]
    dup <- which(duplicated(key))
    if (length(dup))
        ts_stop("The time period '%s' occurs more than once. Each period may appear only once (panel data are not supported).", lab[dup[1]])
    if (!is.null(ix$index) && length(key) > 1) {
        d <- diff(key) / ix$step
        if (any(abs(d - round(d)) > 1e-8)) ts_stop("The time values are not evenly spaced. Set the frequency to Other.")
        at <- which(d > 1.5)
        if (length(at)) gaps <- data.frame(after = lab[at], before = lab[at + 1], missing = as.integer(round(d[at]) - 1), stringsAsFactors = FALSE)
    }
    season <- ts_season[[ix$freq]]
    position <- if (is.null(ix$index)) seq_along(lab) - 1 else round((key - key[1]) / ix$step) + if (ix$freq %in% c("quarterly", "monthly")) key[1] %% season else 0
    list(y = y, label = lab, freq = ix$freq, season = season, sorted = sorted, gaps = gaps, has_time = TRUE,
         row = row, cycle = position %% season + 1)
}

# One series with leading and trailing missing values removed: list(y, label, interior = labels of missing values inside).
ts_one <- function(p, var) {
    y <- p$y[, var]
    ok <- which(!is.na(y))
    if (!length(ok)) return(list(y = numeric(0), label = character(0), interior = character(0)))
    r <- ok[1]:ok[length(ok)]
    list(y = unname(y[r]), label = p$label[r], interior = p$label[r][is.na(y[r])])
}

# Stops when a series cannot be used by an analysis that needs consecutive observations.
ts_require_complete <- function(p, vars) {
    if (nrow(p$gaps))
        ts_stop("Periods are missing from the data: %d after '%s'. Add the rows or check the frequency.", p$gaps$missing[1], p$gaps$after[1])
    for (v in vars) {
        s <- ts_one(p, v)
        if (length(s$interior))
            ts_stop("'%s' has %d missing value(s) inside the series, the first at '%s'. They cannot be skipped without changing the lags.",
                    v, length(s$interior), s$interior[1])
    }
    invisible(TRUE)
}

# Rows (positions in the ordered data) where all the variables are observed; they must be consecutive.
ts_common <- function(p, vars) {
    ts_require_complete(p, vars)
    ok <- which(rowSums(is.na(p$y[, vars, drop = FALSE])) == 0)
    if (!length(ok)) ts_stop("The variables have no period in common.")
    ok
}

# log, then seasonal difference, then d ordinary differences.
ts_transform <- function(s, log = FALSE, d = 0, seasonal = FALSE, season = 1, name = "series") {
    y <- s$y; label <- s$label
    if (log) {
        if (any(y <= 0, na.rm = TRUE)) ts_stop("The logarithm needs positive values; '%s' has values of zero or less.", name)
        y <- base::log(y)
    }
    cut_first <- function(k) {
        if (length(y) <= k) ts_stop("'%s' is too short for the requested differences.", name)
        label <<- label[-seq_len(k)]
        y <<- diff(y, lag = k)
    }
    if (seasonal) {
        if (season < 2) ts_stop("A seasonal difference needs quarterly, monthly, weekly or daily data (set the frequency).")
        cut_first(season)
    }
    for (i in seq_len(d)) cut_first(1)
    list(y = y, label = label)
}
