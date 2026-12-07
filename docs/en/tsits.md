# Interrupted Time Series

Segmented regression for an intervention that starts at a known period, optionally with a control series.

## Sample data

*Road casualties and the seat belt law (UK)*.

| Field | Set to |
|---|---|
| Outcome Series | drivers |
| Time Variable | month |
| First period of the intervention | 1983-02 |
| Seasonal dummies | on |

Expected: level change about −301 (p < .001) and slope change about 6.87 per month (p = .002).

The *Simulated interrupted time series* data have a known level change of −5 and slope change of 0.2 from `2020-01`; the default settings estimate −6.17 and 0.264.

## Options

- **First period of the intervention**: written as in the time variable; without a time variable, the row number.
- **Level change, Slope change**: the shape of the effect. At least one is needed.
- **Seasonal dummies**: recommended for monthly or quarterly outcomes.
- **Errors**: Newey-West, AR(1) by Prais-Winsten, or independent.
- **Effect after this many periods**: adds the effect at that distance from the start.
- **Control Series**: a series not exposed to the intervention. The model is fitted to the outcome, the control and their difference; the *Difference* rows are the controlled estimates.
- **Diagnostics**: Durbin-Watson and Breusch-Godfrey.
- **Series plot with counterfactual**: dashed line is the pre-intervention model continued.

## Assumptions

The earlier trend would have continued, nothing else changed at the same time, the intervention date is fixed in advance (not chosen from the data), and the composition of the outcome did not change. At least 3 periods are needed on each side; many more are advisable.
