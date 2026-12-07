# Series Check and Description

Checks the time variable and describes each series. Run it first.

## Sample data

Open *Data Library > Time Series Family > Nelson and Plosser macroeconomic series*. All series in it except `interest` are already natural logarithms.

| Field | Set to |
|---|---|
| Series | realgnp, unemploy |
| Time Variable | year |

Expected: annual, 1860 to 1988, 129 periods, none missing; `realgnp` has 80 values from 1909 and `unemploy` 99 values from 1890; both Ljung-Box tests reject (p < .001).

## Options

- **Frequency**: Automatic reads it from the time labels.
- **Natural logarithm**: needs positive values.
- **Transformation**: number of ordinary differences, and a seasonal difference (lag equal to the season length). Order: logarithm, seasonal difference, differences.
- **Ljung-Box lags**: 0 means the smaller of 10 (twice the season length for seasonal data) and a fifth of the observations.
- **Autocorrelation table / Lags shown**: ACF, PACF and cumulative Q statistics. 0 means the larger of 20 and two seasons, at most a quarter of the observations.
- **Series plot, ACF and PACF plot**: the dashed lines are ±1.96/√n.

## Reading the results

*Missing Inside* counts gaps between the first and last value of a series; leading and trailing blanks are only a shorter series. A table of problems appears when periods or values are missing. A slowly declining ACF with a PACF close to one at lag 1 suggests a unit root: continue with the unit root tests.
