# Data and the time variable

One row per period, one column per series. Panel data (several units per period) are not supported.

jamovi has no date type, so the time variable is read from its labels:

| Frequency | Accepted forms |
|---|---|
| Annual | `2020` |
| Quarterly | `2020Q1`, `2020-Q1`, `2020:Q1` |
| Monthly | `2020-01`, `2020M01`, `2020/1` |
| Dates | `2020-01-31`, `2020/1/31` (an Excel date cell arrives in this form) |
| Other | whole numbers |

- Decimal codes such as `2020.01` are rejected because `2020.1` and `2020.10` cannot be told apart.
- The time variable is optional. Without it the rows are taken as consecutive periods in their current order.
- Rows are sorted by time for the analysis; the data set itself is not changed.
- The same period twice is an error.
- Absent periods and missing values inside a series are listed by *Series Check*. The other analyses stop at them, because skipping them would change the meaning of the lags.
- For daily and "other" frequencies the observations are treated as one sequence and calendar gaps are not checked.
- *Frequency* sets the season length for seasonal differences, seasonal dummies and automatic lag lengths: 4 (quarterly), 12 (monthly), 52 (weekly), 5 (trading days).
