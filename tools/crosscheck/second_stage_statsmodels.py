"""Recompute the main GDP estimates and HAC intervals from the saved residuals with statsmodels.

Run from the repository root:
    Rscript --vanilla tools/crosscheck/export_residuals.R
    python tools/crosscheck/second_stage_statsmodels.py
Needs numpy, pandas and statsmodels. Regresses the outcome residual on the treatment residual
(no constant) with Newey-West (Bartlett) standard errors, bandwidth h + 1, and compares the 50 bp
effect and 95% normal interval with results/estimates.csv. Writes tools/crosscheck/second_stage_statsmodels.csv.
"""
import numpy as np
import pandas as pd
import statsmodels.api as sm

res = pd.read_csv("tools/crosscheck/tmp/residuals.csv")
est = pd.read_csv("results/estimates.csv")
est = est[(est.outcome == "gdp") & (est.method == "main_rcf_gold")].set_index("horizon")

rows = []
for h, g in res.groupby("horizon"):
    assert (np.diff(g.q) == 1).all(), "calendar gaps would need the repo's calendar-aware kernel"
    fit = sm.OLS(g.u.to_numpy(), g.v.to_numpy()).fit(
        cov_type="HAC", cov_kwds={"maxlags": int(h) + 1, "kernel": "bartlett", "use_correction": True})
    theta, se = float(fit.params[0]), float(fit.bse[0])
    r = est.loc[h]
    rows.append({"horizon": h, "n": len(g),
                 "effect_repo": r.effect_50bp, "effect_statsmodels": 0.5 * theta,
                 "lower_repo": r.lower, "lower_statsmodels": 0.5 * (theta - 1.959963984540054 * se),
                 "upper_repo": r.upper, "upper_statsmodels": 0.5 * (theta + 1.959963984540054 * se)})
out = pd.DataFrame(rows)
out["max_abs_diff"] = np.max(np.abs(out[["effect_repo", "lower_repo", "upper_repo"]].to_numpy()
                                    - out[["effect_statsmodels", "lower_statsmodels", "upper_statsmodels"]].to_numpy()), axis=1)
out.to_csv("tools/crosscheck/second_stage_statsmodels.csv", index=False)
print(out.to_string(index=False, float_format=lambda v: f"{v:.6g}"))
