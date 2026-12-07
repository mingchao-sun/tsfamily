# Unit Root and Stationarity Tests

## Sample data

*Nelson and Plosser macroeconomic series*.

| Field | Set to |
|---|---|
| Series | realgnp, unemploy |
| Time Variable | year |

Expected with the default settings: `realgnp` ADF −0.138 (p = .945) in levels and −6.159 (p < .001) in first differences; `unemploy` ADF −3.951 (p = .002). The summary reads I(1) for `realgnp` and I(0) for `unemploy`.

## Tests

| Test | Null hypothesis | p value | Critical values |
|---|---|---|---|
| Augmented Dickey-Fuller | unit root | MacKinnon | MacKinnon |
| DF-GLS (Elliott, Rothenberg, Stock) | unit root | none | response surface (constant), published table (trend) |
| Phillips-Perron Z(t) | unit root | MacKinnon | MacKinnon |
| KPSS | stationarity | interpolated, limited to .01 to .10 | Kwiatkowski et al. (1992) |
| Zivot-Andrews | unit root without a break | none | Zivot and Andrews (1992) |

## Options

- **Deterministic terms**: none, constant, or constant and trend. DF-GLS, KPSS and Zivot-Andrews are not defined without them. With a trend, first differences are tested with a constant only.
- **Also test the first difference**: needed to tell I(1) from I(2).
- **Lag selection** (ADF, DF-GLS, Zivot-Andrews): AIC or BIC over 0 to the maximum lag on a common sample, or a fixed number. Maximum lag 0 means 12(n/100)^0.25.
- **Bandwidth** (PP, KPSS): Bartlett kernel; 0 means 4(n/100)^(2/9) for PP and 4(n/100)^0.25 for KPSS.
- **Zivot-Andrews break / Trimming**: break in the intercept, the trend or both; the share of observations excluded at each end.

## Reading the results

The summary says I(0) when every selected test points to stationarity in levels, I(1) when all point to a unit root in levels and to stationarity in differences, and otherwise that the tests disagree. Zivot-Andrews is not counted. Tests have low power in short series, and a structural break can look like a unit root.
