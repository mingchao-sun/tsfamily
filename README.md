# tsfamily: econometric time series analysis in jamovi

A jamovi module for time series: series checks, unit root and stationarity tests, time series regression, interrupted time series,
vector autoregression and cointegration. The estimators are written in base R. Chinese summary: [README.zh.md](README.zh.md). Japanese summary: [README.ja.md](README.ja.md).

## Analyses (jamovi menu: TimeSeries)

| Analysis | What it does |
|---|---|
| **Series Check** | Time variable (frequency, order, duplicates, gaps), logarithm and differences, Ljung-Box, ACF and PACF |
| **Unit Root Tests** | ADF, DF-GLS, Phillips-Perron, KPSS, Zivot-Andrews, in levels and first differences |
| **Time Series Regression** | Static, distributed lag and ADL models; classical, HC1 or Newey-West errors; long-run multipliers; diagnostics; CUSUM |
| **Interrupted Time Series** | Level and slope change, seasonality, Newey-West or Prais-Winsten errors, control series, counterfactual plot |
| **Vector Autoregression** | Lag order, stability, Granger causality, impulse responses with bootstrap intervals, variance decomposition |
| **Cointegration** | Engle-Granger, Johansen and VECM, ARDL bounds test |

Documentation with sample data, expected results and method notes: [docs/](docs/en/README.md) (English, [日本語](docs/ja/README.md), [中文](docs/zh/README.md)).

## Install

- **Sideload**: in jamovi open the modules button (top right), *Sideload*, and choose the `.jmo` file. A `.jmo` works only on the operating system, processor type and jamovi version it was built for.
- **From source** (needs R and `jmvtools`; adjust the path to your jamovi folder):

```r
jmvtools::install(home = "C:/Program Files/jamovi 28.21.0.0")
```

## Use from R

Every analysis is also an R function. Pass `NULL` for the variable arguments you do not use, for example

```r
tsfamily::tsvar(data = d, series = c("e", "U"), exog = NULL, time = "quarter")
```

## Data format

One row per period, one column per series; see [Data and the time variable](docs/en/data.md). Sample data are in jamovi under *Open > Data Library > Time Series Family*; sources are listed in `NOTICE.md`.

## Validation

- `tests/testthat/` compares the engines with independent computations, `urca` and `vars` (`Rscript tests/testthat.R`; comparisons are skipped when a package is missing).
- Comparisons with Stata 19 are in `../stata_validation/` (`20_ts_unit.do` to `24_ts_coint.do` and the matching `compare_*.R`).
- Not compared with Stata: automatic lag choice and critical values of the unit root tests, Jarque-Bera, CUSUM, generalised impulse responses, bootstrap intervals. The ARDL bounds critical values are simulated (`dev/sim_pss.R`) and were only spot-checked against published values (within 2%).

## Known limitations

- No panel data; gaps and interior missing values stop all analyses except Series Check.
- Not included in this version: ARIMA and forecasting, GARCH, structural break tests with unknown dates (except Zivot-Andrews), local projections, structural VAR.
- At most 8 series in the VAR and cointegration analyses (6 for Engle-Granger and for the ARDL critical values: 6 regressors).

## License

GPL-3, as stated in `DESCRIPTION`; third-party code and data are listed in `NOTICE.md`. Bug reports: https://github.com/mingchao-sun/tsfamily/issues
