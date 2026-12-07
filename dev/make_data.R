# Writes the sample data sets of the module into data/ (run from the module folder with the local R).
e <- new.env()
data("npext", "denmark", package = "urca", envir = e)
save_csv <- function(d, f) write.csv(d, file.path("data", f), row.names = FALSE, na = "")

save_csv(e$npext, "nelson_plosser.csv")

d <- e$denmark
q <- sprintf("%dQ%d", 1974 + (seq_len(nrow(d)) - 1) %/% 4, (seq_len(nrow(d)) - 1) %% 4 + 1)
save_csv(data.frame(quarter = q, d[, c("LRM", "LRY", "LPY", "IBO", "IDE")]), "denmark.csv")

s <- datasets::Seatbelts
m <- sprintf("%d-%02d", floor(time(s) + 1e-8), cycle(s))
save_csv(data.frame(month = m, as.data.frame(s)), "seatbelts.csv")

eu <- datasets::EuStockMarkets
save_csv(data.frame(day = seq_len(nrow(eu)), as.data.frame(eu)), "eustock.csv")

set.seed(20261208)
n <- 96; t <- seq_len(n); post <- as.integer(t > 60)
err <- as.numeric(arima.sim(list(ar = 0.4), n, sd = 2))
save_csv(data.frame(month = sprintf("%d-%02d", 2015 + (t - 1) %/% 12, (t - 1) %% 12 + 1), t = t, post = post,
                    y = round(50 + 0.1 * t - 5 * post + 0.2 * post * (t - 61) + err, 3)), "sim_its.csv")

n <- 200; x <- cumsum(rnorm(n))
save_csv(data.frame(t = seq_len(n), x = round(x, 4),
                    y = round(1 + 2 * x + as.numeric(arima.sim(list(ar = 0.5), n)), 4)), "sim_coint.csv")
# vars is a reference-only package kept in C:/dev/reflibs
lib <- Sys.getenv("TS_REFLIB", "C:/dev/reflibs"); .libPaths(c(lib, .libPaths()))
data("Canada", package = "vars", envir = e)
cd <- as.data.frame(e$Canada)
k <- seq_len(nrow(cd)) - 1
save_csv(data.frame(quarter = sprintf("%dQ%d", 1980 + k %/% 4, k %% 4 + 1), cd), "canada.csv")

cat("written:", list.files("data"), sep = "\n  ")
