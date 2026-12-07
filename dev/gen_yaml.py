# Writes the .a.yaml, .r.yaml and .u.yaml files of the analyses (the options shared by all of them are defined once).
# Run from the module folder:  python dev/gen_yaml.py   then  jmvtools::prepare()
import os

def a_head(name, title, sub, menu):
    return f"""name: {name}
title: {title}
jas: '1.2'
version: 1.0.0
menuGroup: TimeSeries
menuSubgroup: {sub}
menuTitle: {menu[0]}
menuSubtitle: {menu[1]}
options:
- name: data
  type: Data
- name: series
  title: Series
  type: Variables
  suggested:
  - continuous
  permitted:
  - numeric
- name: time
  title: Time variable (optional)
  type: Variable
  permitted:
  - numeric
  - factor
  - id
""" + lst("freq", "Frequency", [("auto", "Automatic"), ("annual", "Annual"), ("quarterly", "Quarterly"), ("monthly", "Monthly"),
                                   ("weekly", "Weekly"), ("daily", "Daily (trading days)"), ("other", "Other")], "auto") + \
        boolean("logs", "Natural logarithm", False)

def lst(name, title, opts, default):
    o = "".join(f"  - name: {n}\n    title: {t}\n" for n, t in opts)
    return f"- name: {name}\n  title: {title}\n  type: List\n  options:\n{o}  default: {default}\n"

def boolean(name, title, default):
    return f"- name: {name}\n  title: {title}\n  type: Bool\n  default: {'true' if default else 'false'}\n"

def integer(name, title, default, lo, hi):
    return f"- name: {name}\n  title: {title}\n  type: Integer\n  default: {default}\n  min: {lo}\n  max: {hi}\n"

def column(name, title, type_, extra=""):
    t = "''" if title == "" else title
    return f"  - name: {name}\n    title: {t}\n    type: {type_}\n{extra}"

def table(name, title, cols, clear, rows=None, visible=None, refs=("tsfamily",)):
    s = f"- name: {name}\n  title: {title}\n  type: Table\n"
    if rows: s += f"  rows: {rows}\n"
    if visible: s += f"  visible: {visible}\n"
    s += "  refs:\n" + "".join(f"  - {x}\n" for x in refs) + "  columns:\n" + "".join(column(*c) for c in cols)
    return s + "  clearWith:\n" + "".join(f"  - {c}\n" for c in clear)

def image(name, title, fun, visible, clear):
    return (f"- name: {name}\n  title: {title}\n  type: Image\n  width: 640\n  height: 320\n  renderFun: {fun}\n  visible: ({visible})\n"
            "  clearWith:\n" + "".join(f"  - {c}\n" for c in clear))

KEY = "    content: ($key)\n"
P = "    format: zto,pvalue\n"
COMMON = ["series", "time", "freq", "logs"]

def u_head(name, title):
    return f"""name: {name}
title: {title}
jus: '3.0'
stage: 0
compilerMode: tame
children:
- type: VariableSupplier
  persistentItems: false
  permitted:
  - numeric
  - factor
  - id
  stretchFactor: 1
  children:
  - type: TargetLayoutBox
    label: Series
    children:
    - type: VariablesListBox
      name: series
      isTarget: true
  - type: TargetLayoutBox
    label: Time Variable
    children:
    - type: VariablesListBox
      name: time
      isTarget: true
      maxItemCount: 1
- type: LayoutBox
  margin: large
  children:
  - type: ComboBox
    name: freq
  - type: CheckBox
    name: logs
"""

def box(label, children, collapsed=True):
    return f"- type: CollapseBox\n  label: {label}\n  collapsed: {'true' if collapsed else 'false'}\n  children:\n  - type: LayoutBox\n    margin: large\n    children:\n" + children

def check(name, enable=None):
    return f"    - type: CheckBox\n      name: {name}\n" + (f"      enable: ({enable})\n" if enable else "")

def combo(name):
    return f"    - type: ComboBox\n      name: {name}\n"

def text(name, label, enable=None):
    return f"    - type: TextBox\n      name: {name}\n      label: {label}\n      format: number\n" + (f"      enable: ({enable})\n" if enable else "")

def write(name, a, r, u):
    for ext, s in (("a", a), ("r", r), ("u", u)):
        with open(os.path.join("jamovi", f"{name}.{ext}.yaml"), "w", encoding="utf-8", newline="\n") as f:
            f.write(s)

# ---- tsdesc ------------------------------------------------------------------------------------------------------
title = "Series Check and Description"
a = a_head("tsdesc", title, "Preliminary", ("Series Check", "Time variable, missing values and autocorrelation")) + \
    integer("diff", "Ordinary differences", 0, 0, 2) + boolean("seasonalDiff", "Seasonal difference", False) + \
    integer("lbLags", "Ljung-Box lags (0 = automatic)", 0, 0, 500) + boolean("acfTable", "Autocorrelation table", False) + \
    integer("acfLags", "Lags shown (0 = automatic)", 0, 0, 500) + boolean("seriesPlot", "Series plot", True) + \
    boolean("acfPlot", "ACF and PACF plot", False)
tr = COMMON + ["diff", "seasonalDiff"]
r = f"name: tsdesc\ntitle: {title}\njrs: '1.1'\nitems:\n" + \
    table("timeInfo", "Time Index", [("item", "", "text"), ("value", "Value", "text")], COMMON) + \
    table("overview", "Series Overview", [("series", "Series", "text", KEY), ("n", "Values", "integer"), ("missing", "Missing Inside", "integer"),
          ("first", "First Time", "text"), ("last", "Last Time", "text"), ("mean", "Mean", "number"), ("sd", "SD", "number"),
          ("min", "Minimum", "number"), ("max", "Maximum", "number")], tr, rows="(series)") + \
    table("gaps", "Missing Periods and Values", [("where", "Series", "text"), ("what", "Problem", "text")], COMMON, visible="false") + \
    table("lb", "Ljung-Box Test of No Autocorrelation", [("series", "Series", "text", KEY), ("lags", "Lags", "integer"),
          ("q", "Q", "number"), ("p", "p", "number", P)], tr + ["lbLags"], rows="(series)") + \
    table("acf", "Autocorrelations", [("series", "Series", "text", "    combineBelow: true\n"), ("lag", "Lag", "integer"), ("ac", "ACF", "number"),
          ("pac", "PACF", "number"), ("q", "Q", "number"), ("p", "p", "number", P)], tr + ["acfLags", "acfTable"], visible="(acfTable)") + \
    image("tsPlot", "Series", ".plotSeries", "seriesPlot", tr + ["seriesPlot"]) + \
    image("acfFig", "Autocorrelation and Partial Autocorrelation", ".plotAcf", "acfPlot", tr + ["acfLags", "acfPlot"])
u = u_head("tsdesc", title) + \
    box("Transformation", text("diff", "Ordinary differences") + check("seasonalDiff")) + \
    box("Autocorrelation", text("lbLags", "Ljung-Box lags (0 = automatic)") + check("acfTable") +
        text("acfLags", "Lags shown (0 = automatic)", "acfTable || acfPlot")) + \
    box("Plots", check("seriesPlot") + check("acfPlot"))
write("tsdesc", a, r, u)

# ---- tsunit ------------------------------------------------------------------------------------------------------
title = "Unit Root and Stationarity Tests"
a = a_head("tsunit", title, "Preliminary", ("Unit Root Tests", "ADF, DF-GLS, Phillips-Perron, KPSS, Zivot-Andrews")) + \
    lst("det", "Deterministic terms", [("none", "None"), ("constant", "Constant"), ("trend", "Constant and trend")], "constant") + \
    boolean("adf", "Augmented Dickey-Fuller", True) + boolean("dfgls", "DF-GLS", False) + boolean("pp", "Phillips-Perron", True) + \
    boolean("kpss", "KPSS", True) + boolean("za", "Zivot-Andrews", False) + boolean("difference", "Also test the first difference", True) + \
    lst("lagMethod", "Lag selection", [("aic", "AIC"), ("bic", "BIC"), ("fixed", "Fixed")], "aic") + \
    integer("lag", "Number of lags", 1, 0, 200) + integer("maxLag", "Maximum lag (0 = automatic)", 0, 0, 200) + \
    integer("bandwidth", "Bandwidth for PP and KPSS (0 = automatic)", 0, 0, 200) + \
    lst("zaBreak", "Zivot-Andrews break in", [("intercept", "Intercept"), ("trend", "Trend"), ("both", "Intercept and trend")], "intercept") + \
    "- name: zaTrim\n  title: Zivot-Andrews trimming\n  type: Number\n  default: 0.15\n  min: 0.05\n  max: 0.4\n"
uc = COMMON + ["det", "adf", "dfgls", "pp", "kpss", "za", "difference", "lagMethod", "lag", "maxLag", "bandwidth", "zaBreak", "zaTrim"]
r = f"name: tsunit\ntitle: {title}\njrs: '1.1'\nitems:\n" + \
    table("tests", "Tests", [("series", "Series", "text", "    combineBelow: true\n"), ("form", "Form", "text", "    combineBelow: true\n"),
          ("test", "Test", "text"), ("stat", "Statistic", "number"), ("cv1", "1%", "number", "    superTitle: Critical Values\n"),
          ("cv5", "5%", "number", "    superTitle: Critical Values\n"), ("cv10", "10%", "number", "    superTitle: Critical Values\n"),
          ("p", "p", "number", P), ("lags", "Lags", "integer"), ("n", "N", "integer"), ("brk", "Break", "text"),
          ("result", "Result at 5%", "text")], uc, refs=("tsfamily", "dickey1979", "ers1996", "phillips1988", "kpss1992", "za1992", "mackinnon1994")) + \
    table("summary", "Summary", [("series", "Series", "text", KEY), ("level", "Level", "text"), ("diff", "First Difference", "text"),
          ("hint", "Points to", "text")], uc, rows="(series)")
u = u_head("tsunit", title) + \
    box("Tests", check("adf") + check("dfgls") + check("pp") + check("kpss") + check("za") + combo("det") + check("difference"), False) + \
    box("Lags and Bandwidth", combo("lagMethod") + text("lag", "Number of lags", "lagMethod:fixed") +
        text("maxLag", "Maximum lag (0 = automatic)", "lagMethod:aic || lagMethod:bic") + text("bandwidth", "Bandwidth for PP and KPSS (0 = automatic)", "pp || kpss")) + \
    box("Zivot-Andrews", combo("zaBreak").replace("name: zaBreak\n", "name: zaBreak\n      enable: (za)\n") + text("zaTrim", "Trimming", "za"))
write("tsunit", a, r, u)

# ---- options shared by the regression analyses -------------------------------------------------------------------
def a_reg(name, title, sub_, menu, dep_title):
    return f"""name: {name}
title: {title}
jas: '1.2'
version: 1.0.0
menuGroup: TimeSeries
menuSubgroup: {sub_}
menuTitle: {menu[0]}
menuSubtitle: {menu[1]}
options:
- name: data
  type: Data
- name: dep
  title: {dep_title}
  type: Variable
  suggested:
  - continuous
  permitted:
  - numeric
- name: time
  title: Time variable (optional)
  type: Variable
  permitted:
  - numeric
  - factor
  - id
""" + lst("freq", "Frequency", [("auto", "Automatic"), ("annual", "Annual"), ("quarterly", "Quarterly"), ("monthly", "Monthly"),
                                   ("weekly", "Weekly"), ("daily", "Daily (trading days)"), ("other", "Other")], "auto")

def ci_option():
    return "- name: ciWidth\n  title: Confidence level\n  type: Number\n  default: 95\n  min: 50\n  max: 99.9\n"

def output_opt(name, title):
    return f"- name: {name}\n  title: {title}\n  type: Output\n"

def output_item(name, title, var_title, desc, clear):
    return (f"- name: {name}\n  title: {title}\n  type: Output\n  varTitle: {var_title}\n  varDescription: {desc}\n"
            "  measureType: continuous\n  clearWith:\n" + "".join(f"  - {c}\n" for c in clear))

def u_reg(name, title, boxes):
    return f"""name: {name}
title: {title}
jus: '3.0'
stage: 0
compilerMode: tame
children:
- type: VariableSupplier
  persistentItems: false
  permitted:
  - numeric
  - factor
  - id
  stretchFactor: 1
  children:
""" + "".join(f"""  - type: TargetLayoutBox
    label: {label}
    children:
    - type: VariablesListBox
      name: {var}
      isTarget: true
""" + ("" if many else "      maxItemCount: 1\n") for var, label, many in boxes) + """- type: LayoutBox
  margin: large
  children:
  - type: ComboBox
    name: freq
"""

def save_box(names):
    return "- type: CollapseBox\n  label: Save\n  collapsed: true\n  children:\n" + "".join(f"  - type: Output\n    name: {n}\n" for n in names)

EST = [("est", "Estimate", "number"), ("se", "SE", "number"), ("t", "t", "number"), ("p", "p", "number", P),
       ("lo", "Lower", "number"), ("hi", "Upper", "number")]
BELOW = "    combineBelow: true\n"
SE_LIST = [("classical", "Classical"), ("hc1", "Heteroskedasticity-robust (HC1)"), ("hac", "Newey-West (HAC)")]

# ---- tsreg -------------------------------------------------------------------------------------------------------
title = "Time Series Regression"
a = a_reg("tsreg", title, "Single Equation", ("Time Series Regression", "Distributed lags, ADL and Newey-West errors"), "Dependent variable") + \
    "- name: regs\n  title: Regressors\n  type: Variables\n  suggested:\n  - continuous\n  permitted:\n  - numeric\n" + \
    integer("yLags", "Lags of the dependent variable", 0, 0, 24) + integer("xLags", "Lags of the regressors", 0, 0, 24) + \
    boolean("trend", "Linear trend", False) + boolean("seasonal", "Seasonal dummies", False) + \
    lst("se", "Standard errors", SE_LIST, "hac") + integer("hacLags", "Newey-West lags (0 = automatic)", 0, 0, 200) + ci_option() + \
    boolean("longRun", "Long-run multipliers", True) + boolean("diagnostics", "Residual diagnostics", True) + \
    integer("testLags", "Lags of the autocorrelation and ARCH tests", 1, 1, 52) + boolean("cusum", "CUSUM plot", False) + \
    output_opt("resid", "Residuals") + output_opt("fitted", "Fitted values")
m = ["dep", "regs", "time", "freq", "yLags", "xLags", "trend", "seasonal"]
inf = m + ["se", "hacLags", "ciWidth"]
r = f"name: tsreg\ntitle: {title}\njrs: '1.1'\nitems:\n" + \
    table("model", "Model", [("n", "N", "integer"), ("first", "First Period", "text"), ("last", "Last Period", "text"), ("r2", "R²", "number"),
          ("adjr2", "Adjusted R²", "number"), ("sigma", "Residual SD", "number")], m, rows="1", refs=("tsfamily", "newey1987")) + \
    table("coef", "Coefficients", [("term", "Term", "text")] + EST, inf) + \
    table("longrun", "Long-Run Multipliers", [("term", "Variable", "text")] + EST, inf + ["longRun"], visible="(longRun)") + \
    table("diag", "Residual Diagnostics", [("test", "Test", "text"), ("h0", "H0", "text"), ("stat", "Statistic", "number"), ("df", "df", "integer"),
          ("p", "p", "number", P)], m + ["diagnostics", "testLags"], visible="(diagnostics)", refs=("tsfamily", "breusch1978", "engle1982")) + \
    image("cusumPlot", "Recursive CUSUM", ".plotCusum", "cusum", m + ["cusum"]) + \
    output_item("resid", "Residuals", "Residuals (time series regression)", "Residuals of the time series regression", m) + \
    output_item("fitted", "Fitted values", "Fitted (time series regression)", "Fitted values of the time series regression", m)
u = u_reg("tsreg", title, [("dep", "Dependent Variable", False), ("regs", "Regressors", True), ("time", "Time Variable", False)]) + \
    box("Model", text("yLags", "Lags of the dependent variable") + text("xLags", "Lags of the regressors") + check("trend") + check("seasonal"), False) + \
    box("Inference", combo("se") + text("hacLags", "Newey-West lags (0 = automatic)", "se:hac") + text("ciWidth", "Confidence level (%)") + check("longRun")) + \
    box("Diagnostics", check("diagnostics") + text("testLags", "Lags of the tests", "diagnostics")) + \
    box("Plots", check("cusum")) + save_box(["resid", "fitted"])
write("tsreg", a, r, u)

# ---- tsits -------------------------------------------------------------------------------------------------------
title = "Interrupted Time Series"
a = a_reg("tsits", title, "Policy Evaluation", ("Interrupted Time Series", "Segmented regression with an optional control series"), "Outcome series") + \
    "- name: control\n  title: Control series (optional)\n  type: Variable\n  suggested:\n  - continuous\n  permitted:\n  - numeric\n" + \
    "- name: start\n  title: First period of the intervention\n  type: String\n  default: ''\n" + \
    boolean("level", "Level change", True) + boolean("slope", "Slope change", True) + boolean("seasonal", "Seasonal dummies", False) + \
    lst("errors", "Errors", [("hac", "Newey-West (HAC)"), ("ar1", "AR(1), Prais-Winsten"), ("classical", "Independent")], "hac") + \
    integer("hacLags", "Newey-West lags (0 = automatic)", 0, 0, 200) + ci_option() + \
    integer("horizon", "Report the effect after this many periods", 12, 1, 10000) + \
    boolean("diagnostics", "Residual diagnostics", True) + integer("testLags", "Lags of the autocorrelation test", 1, 1, 52) + \
    boolean("plot", "Series plot with counterfactual", True) + output_opt("resid", "Residuals") + output_opt("fitted", "Fitted values")
m = ["dep", "control", "time", "freq", "start", "level", "slope", "seasonal", "errors"]
inf = m + ["hacLags", "ciWidth"]
r = f"name: tsits\ntitle: {title}\njrs: '1.1'\nitems:\n" + \
    table("coef", "Segmented Regression", [("series", "Series", "text", BELOW), ("term", "Term", "text")] + EST, inf,
          refs=("tsfamily", "bernal2017", "linden2015", "newey1987")) + \
    table("effects", "Effect of the Intervention", [("series", "Series", "text", BELOW), ("when", "When", "text"), ("period", "Period", "text"),
          ("est", "Effect", "number"), ("se", "SE", "number"), ("p", "p", "number", P), ("lo", "Lower", "number"), ("hi", "Upper", "number")],
          inf + ["horizon"]) + \
    table("diag", "Residual Diagnostics", [("series", "Series", "text"), ("n", "N", "integer"), ("pre", "Before", "integer"), ("post", "After", "integer"),
          ("rho", "AR(1) ρ", "number"), ("dw", "Durbin-Watson", "number"), ("bg", "Breusch-Godfrey χ²", "number"), ("p", "p", "number", P)],
          m + ["diagnostics", "testLags"], visible="(diagnostics)") + \
    image("itsPlot", "Observed, Fitted and Counterfactual", ".plotIts", "plot", m + ["plot"]) + \
    output_item("resid", "Residuals", "Residuals (interrupted time series)", "Residuals of the segmented regression of the outcome", m) + \
    output_item("fitted", "Fitted values", "Fitted (interrupted time series)", "Fitted values of the segmented regression of the outcome", m)
u = u_reg("tsits", title, [("dep", "Outcome Series", False), ("control", "Control Series (Optional)", False), ("time", "Time Variable", False)]) + \
    """  - type: TextBox
    name: start
    label: First period of the intervention
    format: string
""" + \
    box("Model", check("level") + check("slope") + check("seasonal"), False) + \
    box("Inference", combo("errors") + text("hacLags", "Newey-West lags (0 = automatic)", "errors:hac") + text("ciWidth", "Confidence level (%)") +
        text("horizon", "Effect after this many periods")) + \
    box("Diagnostics", check("diagnostics") + text("testLags", "Lags of the test", "diagnostics")) + \
    box("Plots", check("plot")) + save_box(["resid", "fitted"])
write("tsits", a, r, u)

# ---- tsvar -------------------------------------------------------------------------------------------------------
title = "Vector Autoregression"
a = a_head("tsvar", title, "Multiple Equations", ("Vector Autoregression", "Lag order, Granger causality, impulse responses")).replace(
        "  title: Series\n", "  title: Endogenous series (their order is the Cholesky order)\n") + \
    "- name: exog\n  title: Exogenous variables\n  type: Variables\n  suggested:\n  - continuous\n  permitted:\n  - numeric\n" + \
    boolean("difference", "First differences", False) + \
    lst("lagMethod", "Lag order", [("aic", "AIC"), ("hqic", "HQIC"), ("sbic", "SBIC"), ("fpe", "FPE"), ("fixed", "Fixed")], "aic") + \
    integer("lags", "Number of lags", 2, 1, 24) + integer("maxLag", "Maximum lag for the selection (0 = automatic)", 0, 0, 24) + \
    lst("det", "Deterministic terms", [("none", "None"), ("constant", "Constant"), ("trend", "Constant and trend")], "constant") + \
    boolean("seasonal", "Seasonal dummies", False) + boolean("selectTable", "Lag order statistics", True) + \
    boolean("coefTable", "Coefficients", True) + boolean("stability", "Stability", True) + boolean("lmTest", "Residual autocorrelation", True) + \
    integer("testLags", "Test up to lag", 2, 1, 24) + boolean("granger", "Granger causality", True) + \
    boolean("irfPlot", "Impulse response plot", True) + boolean("irfTable", "Impulse response table", False) + \
    lst("irfType", "Impulse responses", [("orth", "Orthogonalised (Cholesky)"), ("gen", "Generalised")], "orth") + \
    boolean("cumulative", "Cumulative responses", False) + integer("horizon", "Horizon", 10, 1, 100) + \
    boolean("irfCI", "Bootstrap intervals", True) + integer("boot", "Bootstrap replications", 500, 50, 5000) + \
    integer("seed", "Random seed", 1, 0, 1000000) + ci_option() + \
    boolean("fevdTable", "Variance decomposition table", True) + boolean("fevdPlot", "Variance decomposition plot", False)
spec = ["series", "exog", "time", "freq", "logs", "difference", "lagMethod", "lags", "maxLag", "det", "seasonal"]
irfc = spec + ["irfType", "cumulative", "horizon", "irfCI", "boot", "seed", "ciWidth"]
r = f"name: tsvar\ntitle: {title}\njrs: '1.1'\nitems:\n" + \
    table("select", "Lag Order Selection", [("lag", "Lag", "integer"), ("ll", "Log-Likelihood", "number"), ("lr", "LR", "number"),
          ("df", "df", "integer"), ("p", "p", "number", P), ("fpe", "FPE", "number"), ("aic", "AIC", "number"), ("hqic", "HQIC", "number"),
          ("sbic", "SBIC", "number")], spec + ["selectTable"], visible="(selectTable)", refs=("tsfamily", "lutkepohl2005")) + \
    table("equations", "Equations", [("eq", "Equation", "text"), ("n", "N", "integer"), ("k", "Coefficients", "integer"),
          ("rmse", "RMSE", "number"), ("r2", "R²", "number")], spec, refs=("tsfamily", "lutkepohl2005")) + \
    table("coef", "Coefficients", [("eq", "Equation", "text", BELOW), ("term", "Term", "text"), ("est", "Estimate", "number"), ("se", "SE", "number"),
          ("t", "t", "number"), ("p", "p", "number", P)], spec + ["coefTable"], visible="(coefTable)") + \
    table("stab", "Stability (Companion Matrix Eigenvalues)", [("i", "Root", "integer"), ("modulus", "Modulus", "number")],
          spec + ["stability"], visible="(stability)") + \
    table("lm", "Lagrange Multiplier Test of Residual Autocorrelation", [("lag", "Lag", "integer"), ("stat", "χ²", "number"), ("df", "df", "integer"),
          ("p", "p", "number", P)], spec + ["lmTest", "testLags"], visible="(lmTest)") + \
    table("granger", "Granger Causality", [("eq", "Equation", "text", BELOW), ("excluded", "Excluded", "text"), ("f", "F", "number"),
          ("df1", "df1", "integer"), ("df2", "df2", "integer"), ("p", "p", "number", P)], spec + ["granger"], visible="(granger)",
          refs=("tsfamily", "granger1969")) + \
    table("irf", "Impulse Responses", [("impulse", "Impulse", "text", BELOW), ("response", "Response", "text", BELOW), ("h", "Horizon", "integer"),
          ("value", "Response", "number"), ("lo", "Lower", "number"), ("hi", "Upper", "number")], irfc + ["irfTable"], visible="(irfTable)",
          refs=("tsfamily", "pesaran1998")) + \
    image("irfFig", "Impulse Responses", ".plotIrf", "irfPlot", irfc + ["irfPlot"]) + \
    table("fevd", "Forecast Error Variance Decomposition", [("response", "Variable", "text", BELOW), ("h", "Horizon", "integer")],
          spec + ["horizon", "fevdTable"], visible="(fevdTable)") + \
    image("fevdFig", "Forecast Error Variance Decomposition", ".plotFevd", "fevdPlot", spec + ["horizon", "fevdPlot"])
u = u_head("tsvar", title).replace("    label: Time Variable\n", "    label: Time Variable\n") + \
    ""
u = u.replace("""  - type: TargetLayoutBox
    label: Time Variable""", """  - type: TargetLayoutBox
    label: Exogenous Variables
    children:
    - type: VariablesListBox
      name: exog
      isTarget: true
  - type: TargetLayoutBox
    label: Time Variable""").replace("label: Series\n", "label: Endogenous Series\n") + "  - type: CheckBox\n    name: difference\n"
u += box("Model", combo("lagMethod") + text("lags", "Number of lags", "lagMethod:fixed") + text("maxLag", "Maximum lag (0 = automatic)") +
         combo("det") + check("seasonal"), False) + \
     box("Estimates and Tests", check("selectTable") + check("coefTable") + check("stability") + check("lmTest") +
         text("testLags", "Test up to lag", "lmTest") + check("granger")) + \
     box("Impulse Responses", check("irfPlot") + check("irfTable") + combo("irfType") + check("cumulative") + text("horizon", "Horizon") +
         check("irfCI") + text("boot", "Bootstrap replications", "irfCI") + text("seed", "Random seed", "irfCI") + text("ciWidth", "Confidence level (%)", "irfCI")) + \
     box("Variance Decomposition", check("fevdTable") + check("fevdPlot"))
write("tsvar", a, r, u)

# ---- tscoint -----------------------------------------------------------------------------------------------------
title = "Cointegration and Error Correction"
a = a_head("tscoint", title, "Multiple Equations", ("Cointegration", "Engle-Granger, Johansen and VECM, ARDL bounds")).replace(
        "  title: Series\n", "  title: Series (the first one is the dependent variable)\n") + \
    boolean("eg", "Engle-Granger test", True) + \
    lst("egDet", "Cointegrating regression", [("constant", "Constant"), ("trend", "Constant and trend")], "constant") + \
    lst("lagMethod", "Lags of the residual test", [("aic", "AIC"), ("bic", "BIC"), ("fixed", "Fixed")], "aic") + \
    integer("lag", "Number of lags", 1, 0, 100) + \
    boolean("johansen", "Johansen rank tests", True) + integer("lags", "Lags of the VAR in levels", 2, 1, 24) + \
    lst("joTrend", "Deterministic terms", [("none", "None"), ("rconstant", "Restricted constant"), ("constant", "Unrestricted constant"),
                                           ("rtrend", "Restricted trend")], "constant") + \
    boolean("vecm", "Vector error correction model", True) + integer("rank", "Cointegrating rank (0 = from the trace test)", 0, 0, 7) + \
    boolean("ardl", "ARDL bounds test", False) + \
    lst("ardlCase", "Bounds test case", [("c2", "II. Restricted constant"), ("c3", "III. Unrestricted constant"),
                                         ("c4", "IV. Restricted trend"), ("c5", "V. Unrestricted trend")], "c3") + \
    lst("ardlLags", "ARDL lag order", [("aic", "AIC"), ("bic", "BIC"), ("fixed", "Fixed")], "aic") + \
    integer("maxLag", "Maximum lag", 4, 1, 12) + integer("ardlP", "Lags of the dependent variable", 1, 1, 24) + \
    integer("ardlQ", "Lags of each regressor", 1, 0, 24) + boolean("ecTable", "Error correction form", True) + \
    boolean("plot", "Plot of the cointegrating relations", False)
base = ["series", "time", "freq", "logs"]
egc = base + ["eg", "egDet", "lagMethod", "lag"]
joc = base + ["johansen", "lags", "joTrend"]
vc = joc + ["vecm", "rank"]
ac = base + ["ardl", "ardlCase", "ardlLags", "maxLag", "ardlP", "ardlQ"]
Z = [("est", "Estimate", "number"), ("se", "SE", "number"), ("z", "z", "number"), ("p", "p", "number", P)]
def sup(n, title_, s_): return (n, title_, "number", f"    superTitle: {s_}\n")
r = f"name: tscoint\ntitle: {title}\njrs: '1.1'\nitems:\n" + \
    table("egCoef", "Engle-Granger Cointegrating Regression", [("term", "Term", "text"), ("est", "Estimate", "number")], egc,
          visible="(eg)", refs=("tsfamily", "engle1987")) + \
    table("egTest", "Engle-Granger Test (ADF on the Residuals)", [("stat", "Statistic", "number"), sup("cv1", "1%", "Critical Values"),
          sup("cv5", "5%", "Critical Values"), sup("cv10", "10%", "Critical Values"), ("p", "p", "number", P), ("lags", "Lags", "integer"),
          ("n", "N", "integer")], egc, rows="1", visible="(eg)", refs=("tsfamily", "engle1987", "mackinnon1994")) + \
    table("joRank", "Johansen Tests of the Cointegrating Rank", [("rank", "Rank", "integer"), ("lambda", "Eigenvalue", "number"),
          sup("trace", "Statistic", "Trace"), sup("trace05", "5%", "Trace"), sup("trace01", "1%", "Trace"),
          ("max", "Statistic", "number", "    superTitle: Maximum Eigenvalue\n"), sup("max05", "5%", "Maximum Eigenvalue"),
          sup("max01", "1%", "Maximum Eigenvalue")], joc, visible="(johansen)", refs=("tsfamily", "johansen1995", "osterwald1992")) + \
    table("beta", "Cointegrating Vectors (β)", [("ce", "Equation", "text", BELOW), ("term", "Term", "text")] + Z, vc,
          visible="(vecm)") + \
    table("alpha", "Error Correction Equations", [("eq", "Equation", "text", BELOW), ("term", "Term", "text")] + Z, vc,
          visible="(vecm)") + \
    table("bounds", "ARDL Bounds Test", [("test", "Test", "text"), ("value", "Statistic", "number"),
          sup("a10", "I(0)", "10%"), sup("b10", "I(1)", "10%"), sup("a05", "I(0)", "5%"), sup("b05", "I(1)", "5%"),
          sup("a01", "I(0)", "1%"), sup("b01", "I(1)", "1%"), ("result", "Result at 5%", "text")], ac, visible="(ardl)",
          refs=("tsfamily", "pesaran2001")) + \
    table("longrun", "ARDL Long-Run Coefficients", [("term", "Term", "text")] + EST, ac, visible="(ardl)") + \
    table("ec", "ARDL Error Correction Form", [("term", "Term", "text")] + EST, ac + ["ecTable"], visible="(ecTable)") + \
    image("ectPlot", "Cointegrating Relations", ".plotEct", "plot", vc + ["eg", "egDet", "plot"])
u = u_head("tscoint", title) + \
    box("Engle-Granger", check("eg") + combo("egDet") + combo("lagMethod") + text("lag", "Number of lags", "lagMethod:fixed"), False) + \
    box("Johansen and VECM", check("johansen") + text("lags", "Lags of the VAR in levels", "johansen") + combo("joTrend") + check("vecm", "johansen") +
        text("rank", "Rank (0 = from the trace test)", "vecm")) + \
    box("ARDL Bounds Test", check("ardl") + combo("ardlCase") + combo("ardlLags") + text("maxLag", "Maximum lag", "ardlLags:aic || ardlLags:bic") +
        text("ardlP", "Lags of the dependent variable", "ardlLags:fixed") + text("ardlQ", "Lags of each regressor", "ardlLags:fixed") + check("ecTable", "ardl")) + \
    box("Plots", check("plot"))
write("tscoint", a, r, u)
