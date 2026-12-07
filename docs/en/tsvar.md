# Vector Autoregression

## Sample data

*Canadian labour market*.

| Field | Set to |
|---|---|
| Endogenous Series | prod, e, U, rw (in this order) |
| Time Variable | quarter |
| Lag order | Fixed, 2 |

Expected: stable (largest modulus 0.995); residual autocorrelation at lag 1 (p = .003); `e` Granger-causes `U` (F = 16.38, p < .001).

With the default AIC the module picks 3 lags for this data set in the order e, prod, rw, U, and warns that the VAR is not stable. That is a property of these level series.

## Options

- **Endogenous Series**: two to eight. Their order is the Cholesky order.
- **Exogenous Variables**: added to every equation, contemporaneously.
- **Natural logarithm, First differences**.
- **Lag order**: AIC, HQIC, SBIC, FPE or fixed. Maximum lag 0 means 4, or the season length up to 12, limited by the sample size.
- **Deterministic terms**, **Seasonal dummies**.
- **Estimates and Tests**: lag order statistics (on a common sample), coefficients, moduli of the companion matrix, Lagrange multiplier test for residual autocorrelation, Granger causality F tests.
- **Impulse Responses**: orthogonalised (Cholesky) or generalised (Pesaran and Shin), optionally cumulative; residual bootstrap percentile intervals with a seed.
- **Variance Decomposition**: share of the forecast error variance due to each orthogonalised shock.

## Reading the results

Granger causality means that past values help to predict, not that one variable causes another. Orthogonalised responses and variance shares depend on the order; try another order or the generalised responses. Do not interpret responses of an unstable VAR. For unit-root series consider differences or the cointegration analysis.
