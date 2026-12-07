# Time Series Regression

Static, distributed lag and autoregressive distributed lag (ADL) regressions.

## Sample data

*Danish money demand*.

| Field | Set to |
|---|---|
| Dependent Variable | LRM |
| Regressors | LRY, IBO |
| Time Variable | quarter |
| Lags of the dependent variable / of the regressors | 1 / 1 |

Expected: 54 observations from 1974Q2; long-run multipliers about 1.028 (LRY) and −3.566 (IBO); Breusch-Godfrey p = .001, which warns that more lags are needed.

## Options

- **Lags of the dependent variable / of the regressors**: all lags from 1 (or 0) up to the number given.
- **Linear trend, Seasonal dummies**.
- **Standard errors**: classical, heteroskedasticity-robust (HC1) or Newey-West with Bartlett weights and the n/(n − k) adjustment. Newey-West lags 0 means 4(n/100)^(2/9).
- **Long-run multipliers**: sum of the coefficients of a variable divided by one minus the sum of the lagged dependent variable, with delta-method standard errors. Shown when there are lags.
- **Residual diagnostics**: Breusch-Godfrey, ARCH LM, Breusch-Pagan (Koenker) and Jarque-Bera.
- **CUSUM plot**: recursive residuals with 5% bounds; crossing a bound suggests unstable coefficients.
- **Save**: residuals and fitted values as new columns, in the original row order.

## Cautions

Regressing one unit-root series on another can give a high R² without any relation. Check the series first, and use differences or the cointegration analysis. With a lagged dependent variable, autocorrelated errors make the coefficients inconsistent: Newey-West errors do not repair this, more lags may.
