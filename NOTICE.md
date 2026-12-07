# Third-party material

Sample data in `data/`, written by `dev/make_data.R`:

* `nelson_plosser.csv`, `denmark.csv`: from the R package urca (Bernhard Pfaff), GPL (>= 2).
* `canada.csv`: from the R package vars (Bernhard Pfaff), GPL (>= 2); original source OECD.
* `seatbelts.csv`, `eustock.csv`: from the datasets package of R, part of R, GPL-2 | GPL-3.
* `sim_its.csv`, `sim_coint.csv`: simulated by `dev/make_data.R`.

## Code and constants

* The coefficients of the approximate Dickey-Fuller p-values (MacKinnon, 1994) and of the finite-sample critical values (MacKinnon, 2010)
  in `R/engine_unit.R` are those listed in `statsmodels/tsa/adfvalues.py` of statsmodels (BSD 3-Clause License,
  Copyright (C) 2006, Jonathan E. Taylor; 2006-2008 Scipy Developers; 2009-2018 statsmodels Developers).
* The critical values of DF-GLS follow those used in `ur.ers` of the R package urca (GPL >= 2).
* The Engle-Granger p-value and critical value coefficients in `R/engine_coint.R` are from the same statsmodels file.
* The Johansen critical values are the published quantiles of Osterwald-Lenum (1992).
* The bounds test critical values in `R/engine_pss.R` are simulated by `dev/sim_pss.R` after the design of Pesaran, Shin and Smith (2001).
