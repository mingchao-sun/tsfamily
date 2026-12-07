# Cointegration and Error Correction

## Sample data

*Danish money demand*.

| Field | Set to |
|---|---|
| Series | LRM, LRY, IBO, IDE (the first is the dependent variable) |
| Time Variable | quarter |
| ARDL bounds test | on |

Expected: Engle-Granger −3.315 (p = .261, no rejection); Johansen trace 48.80 against a 5% value of 47.21, rank 1; ARDL(3, 1, 3, 2) with bounds F = 6.206 above the I(1) bound.

## Methods and options

**Engle-Granger.** Regression in levels, then an ADF test on the residuals with MacKinnon critical values for cointegration (at most 6 series). Options: constant or constant and trend; lags by AIC, BIC or fixed. The result depends on which series is the dependent one.

**Johansen and VECM.** Trace and maximum eigenvalue tests and a vector error correction model. Options: lags of the VAR in levels; deterministic terms (none, restricted constant, unrestricted constant, restricted trend); rank 0 takes the rank from the sequential trace test at 5%. The first r series are normalised in the cointegrating vectors.

**ARDL bounds test** (Pesaran, Shin and Smith). Valid whether the regressors are I(0) or I(1), but not I(2). Options: cases II to V; lag order by AIC, BIC or fixed; error correction form. Above the I(1) bound there is a level relationship, below the I(0) bound there is none, in between the test is inconclusive. The t bound is given for cases III and V. Critical values are asymptotic, simulated for this module, for up to 6 regressors; with small samples they reject too often. Intervals of the long-run coefficients are at 95%.

**Plot of the cointegrating relations**: they should look stationary.

## Differences from other software

For two cells of the Johansen 5% critical values (restricted constant trace and restricted trend maximum eigenvalue, n − r = 1) Stata prints 9.42 and 12.52; the module uses 9.24 and 12.25.
