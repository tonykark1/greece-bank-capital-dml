# Greek bank capital and the economy: an exploratory R application

[![tests](https://github.com/tonykark1/greece-bank-capital-dml/actions/workflows/tests.yml/badge.svg)](https://github.com/tonykark1/greece-bank-capital-dml/actions/workflows/tests.yml) [![coverage](https://img.shields.io/endpoint?url=https://raw.githubusercontent.com/tonykark1/greece-bank-capital-dml/badges/coverage.json)](https://github.com/tonykark1/greece-bank-capital-dml/actions/workflows/tests.yml)

**Greek application of the [time-series DML research programme](https://github.com/tonykark1/dml-time-series-replication).** The model links a 50 bp increase in the Tier 1 ratio to a 0.20% contemporaneous decline in GDP. A [placebo](results/estimates.csv) also links it to a 0.35% decline **before** the ratio changed. This timing failure rules out a causal interpretation of the reported estimate.

[Compare the two studies and reproduce their findings](https://github.com/tonykark1/dml-time-series-replication/blob/main/REPRODUCTION.md) · [Greek specification](SPECIFICATION.md) · [Simulation coverage](results/simulation_summary.csv) · [Policy summary](NONTECHNICAL_SUMMARY.md)

## Model card

| | |
|---|---|
| Purpose | Estimate how cumulative Greek GDP growth co-moves with a 50 bp rise in the banks' Tier 1 capital ratio, using time-series double machine learning (reverse cross-fitting, Goldilocks tuning) and local projections. |
| Intended use | An exploratory application that shows the validation discipline: placebo, synthetic coverage experiment, sensitivity runs. |
| Not for | Causal or policy conclusions about Greek capital requirements. The placebo fails and the intervals undercover. |
| Data | ECB supervisory and interest-rate statistics, Eurostat quarterly GDP and Bank of Greece credit aggregates, frozen 14 September 2026 vintage, 40 quarterly observations (2016 Q2 to 2026 Q1). |
| Key assumptions | Partially linear model with Lasso nuisances, calendar-aware HAC standard errors with bandwidth h + 1, and normal 95% intervals. |
| Known weaknesses | Pre-treatment placebo of -0.35%. Nominal 95% intervals cover 83-86% in simulation. OLS flips the sign at horizons 0 and 2 (findings F1-F3). |
| Headline metrics | Main estimate -0.20% at horizon 0 (95% interval -0.28 to -0.11) and +0.10% at horizon 1. Not significant at horizons 2-3, infeasible at 4. See [Main result](#main-result). |
| Cross-check | The main estimates and intervals at horizons 0-3 match `statsmodels` HAC regression to 6.9e-15 from the saved residuals. See [Independent cross-check](#independent-cross-check). |

## Main result

Greece's Tier 1 capital ratio rose from 10.19% to 17.16% between 2015 Q2 and 2026 Q1. Reported capital rose 32.8% while risk-weighted exposures fell 21.1%, so both sides of the ratio moved. In the main model (reverse cross-fitting with Goldilocks tuning, K=4), a 50 bp rise in the ratio is associated with the cumulative GDP changes below. Values are in percent, with pointwise normal 95% intervals from calendar-aware HAC standard errors (`results/estimates.csv`).

| Horizon (quarters) | Observations | Main RCF estimate | 95% interval | OLS, same controls |
|---|---|---|---|---|
| 0 | 40 | −0.20 | −0.28 to −0.11 | +0.22 |
| 1 | 40 | +0.10 | +0.03 to +0.18 | +0.27 |
| 2 | 39 | +0.05 | −0.10 to +0.20 | −0.34 |
| 3 | 38 | −0.11 | −1.04 to +0.82 | −0.84 |
| 4 | 37 | infeasible (preliminary training < 8) | | −1.26 |

The validation checks say these associations should not be read causally, and the project reports that rather than hiding it. OLS with the same controls changes the sign at horizons 0 and 2. Starting the sample in 2017 gives an implausible −9.78% at two quarters. A pre-treatment placebo finds a −0.35% association (interval −0.51 to −0.18) with GDP changes that happened before the capital-ratio change. In a synthetic experiment with a known effect (500 datasets at each of n=40 and n=200), the main method's nominal 95% intervals covered the truth only 83.0% and 85.8% of the time, so the narrow intervals at horizons 0 and 1 likely overstate precision. No estimates are filtered by significance. Read [`NONTECHNICAL_SUMMARY.md`](NONTECHNICAL_SUMMARY.md) for the plain-language version and `report.html` for the full results. The [Italian replication](https://github.com/tonykark1/dml-time-series-replication) evaluates the published specification. This application adapts the tuning, score aggregation and calendar rules for Greece.

![Main impulse responses](figures/main_irfs.png)

## Quick start

With `glmnet` installed, the estimator runs on one simulated dataset of the Greek sample size, where the true effect is known. From the repository root:

```r
for (f in c("dml", "simulation")) source(file.path("R", paste0(f, ".R")))

# Partially linear time series with a known effect of 0.5, at the Greek sample size
a <- simulate_plr(n = 40, seed = 1)
fit <- estimate_dml(a, K = 4, method = "rcf", metric = "goldilocks")
ci <- fit$theta + c(-1, 1) * qnorm(0.975) * fit$se
cat(sprintf("RCF-Goldilocks estimate %.3f, 95%% CI %.3f to %.3f, n = %d (truth 0.5)\n",
            fit$theta, ci[1], ci[2], fit$n))
```

```text
RCF-Goldilocks estimate 0.472, 95% CI 0.256 to 0.689, n = 40 (truth 0.5)
```

A single draw can look well calibrated. Across 500 such datasets the same intervals cover the truth only 83% of the time (finding F2).

## Validation findings

Scope: an exploratory application on 40 quarterly observations. It is not a causal or policy estimate. The [report](report.html) and [Method and departures from the paper](#method-and-departures-from-the-paper) give the detail.

| ID | Area | Finding | Severity | Status | Evidence |
|---|---|---|---|---|---|
| F1 | Identification | A pre-treatment placebo finds a -0.35% association (interval -0.51 to -0.18) with GDP changes that happened before the capital-ratio change. | High | Open, accepted. The estimates are reported as associations, not effects. | `results/estimates.csv`, `report.html` |
| F2 | Inference | In 500 synthetic datasets per size, the main method's nominal 95% intervals cover the truth 83.0% (n = 40) and 85.8% (n = 200) of the time. | High | Open, accepted. The narrow intervals at horizons 0 and 1 likely overstate precision. | `results/simulation_summary.csv`, [`R/simulation.R`](R/simulation.R) |
| F3 | Stability | OLS with the same controls flips the sign at horizons 0 and 2, and starting the sample in 2017 gives an implausible -9.78% at two quarters. | Medium | Open, accepted. Reported as a sensitivity. | [Main result](#main-result) |
| F4 | Reporting | An interval and the 2017-start estimate were attached to the wrong horizon in the README. | Medium | Fixed. Both are now labelled as horizon 2. | `NEWS.md` |
| F5 | Feasibility | At horizon 4 the preliminary training window is shorter than 8 quarters. | Low | Open, accepted. Reported as infeasible, never silently skipped. | Test "infeasible folds are reported, never silently skipped in RCF" in `tests/test_core.R` |
| F6 | Simulation design | The fixed HAC bandwidth of 1 leaves even the oracle at about 91% coverage. | Low | Open, accepted. Disclosed in the report. | `results/simulation_summary.csv` (oracle rows) |
| F7 | Inference | The main GDP estimates and HAC intervals at horizons 0-3 were recomputed from the saved cross-fitted residuals with `statsmodels` OLS and Newey-West standard errors. | Info | Verified. Effects and bounds agree to 6.9e-15. This covers the second stage only. The Lasso nuisances are taken as given. | `tools/crosscheck/second_stage_statsmodels.csv` |

## Independent cross-check

The headline intervals rest on this repo's own calendar-aware HAC code. `tools/crosscheck/` recomputes them with `statsmodels`: it regresses the saved outcome residual on the treatment residual (no constant) with Newey-West standard errors, using the same Bartlett kernel and bandwidth h + 1:

```sh
Rscript --vanilla tools/crosscheck/export_residuals.R
python tools/crosscheck/second_stage_statsmodels.py      # needs numpy, pandas and statsmodels
```

| Horizon | n | Effect, this repo | Effect, `statsmodels` | 95% interval, `statsmodels` | Largest difference |
|---:|---:|---:|---:|---:|---:|
| 0 | 40 | -0.1965 | -0.1965 | -0.2831 to -0.1099 | 5.6e-16 |
| 1 | 40 | +0.1050 | +0.1050 | +0.0268 to +0.1831 | 1.1e-15 |
| 2 | 39 | +0.0522 | +0.0522 | -0.0974 to +0.2018 | 4.9e-16 |
| 3 | 38 | -0.1111 | -0.1111 | -1.0414 to +0.8193 | 6.9e-15 |

The residual quarters are consecutive at every horizon, so the standard kernel equals the calendar-aware one here. Agreement confirms the score, scaling and HAC arithmetic. It does not address the undercoverage in F2, which comes from the small sample, not from the code.

## Reproduce from a clean R session

Use R 4.6.1 (the version used here). From this project directory:

```r
source("scripts/bootstrap.R")  # installs into .library and restores renv.lock
source("scripts/run_all.R")    # defaults to 500 MC draws at each of n=40 and n=200
```

Or from a terminal with Rscript on PATH:

```text
Rscript --vanilla scripts/run_all.R
```

For an explicitly smaller diagnostic run, set `Sys.setenv(GREECE_MC="20")` before sourcing the script. The report records the actual draw count. A pilot is never labelled as the full run. `scripts/render_report.R` regenerates the report from existing results without rerunning estimation. `scripts/verify_reproducibility.R` reruns empirical estimates and compares them with the stored results.

The verification script is for the delivered 500-draw run: it also checks saved baseline hashes for all 7,000 Monte Carlo method results (1,000 datasets across seven methods), and repeats the first and last draw for every method and sample size. A deliberately reduced pilot will not match this full-run baseline. After verification, run `Rscript --vanilla scripts/render_report.R` to include the verification table, then `Rscript --vanilla scripts/audit_outputs.R` for an independent aggregation and confidence-interval audit.

The completed diagnostic gives RCF-Goldilocks coverage of 83.0% at n=40 and 85.8% at n=200, below the nominal 95%. Low mean bias does not imply well-calibrated intervals. This undercoverage and the Greek placebo result are material findings, not tests hidden from the report.

The supplied raw files are the frozen 14 September 2026 vintage. `data/raw_manifest.csv` records retrieval URLs, byte counts and MD5 checksums. R checks them before use. Missing files can be redownloaded, but revised downloads that differ from the manifest fail rather than silently change the vintage. Preserve the supplied data to reproduce these numbers. Internet is needed for missing dependencies or downloads. No Python is invoked. `renv.lock`, `results/sessionInfo.txt` and input fingerprints document the environment. `renv` is used for explicit restore, without an automatic project activation file.

## Method and departures from the paper

- Frozen specification and data-only amendment: `SPECIFICATION.md`, `SPECIFICATION_AMENDMENT.md`.
- Main sample is limited by 44 available capital-ratio observations in 2015 Q2–2026 Q1, transformations and other series. Missing calendar quarters remain gaps. HICP coverage ends in 2025 Q4. Only its lag is needed at the 2026 Q1 origin. GDP availability does not extend the capital sample.
- Main treatment is change in Tier 1 ratio, percentage points. Effects are scaled to +0.5 pp (50 bp). No estimated contemporaneous IRF is used as a normalization denominator.
- GDP and nominal loan-stock outcomes are 100*log(level[t+h]/level[t-1]). Spread outcomes are 100*(spread[t+h]-spread[t-1]) in basis points. Transaction outcomes sum official financial flows over t:t+h divided by loan stock[t-1]. They are neither gross new lending nor a fully securitisation-adjusted credit index.
- One lag of seven variables plus three quarterly indicators. K=4, main horizons 0:4. K=6 and longer horizons are sensitivities and can be infeasible. Conservative purging of full input/output windows adds protection absent from the paper's baseline RCF. It cannot eliminate omitted-variable bias or regime changes.
- Each auxiliary training sample supplies scaling and a 100-value relative Lasso penalty grid (1e-4 to 1 of its lambda maximum). Separate h=0 tuning for outcome and treatment. Goldilocks S=3. Three adjacent validation observations. This adapts the paper's tuning to a short Greek sample. Lasso uses the naive Gaussian solver, standard convergence tolerance 1e-7 and maximum 1,000,000 iterations. A failed fit is an error, not a truncated path used silently.
- Pooled orthogonal PLR score is the main estimator, with equal-fold aggregation as a sensitivity. The paper's baseline uses fold aggregation. HAC uses calendar distances, Bartlett weights, m=min(h+1,24). Pointwise normal 95% CIs have no guarantee in this very short sample. OLS uses the same controls and a residual degrees-of-freedom correction.
- Forward CF evaluates only later eligible blocks. Matched-evaluation RCF and OLS comparisons show which differences reflect evaluation dates. Neighbor deletion removes whole adjacent blocks and uses K=6, with K=4 feasibility reported too. Unpurged random CF is a deliberately unprotected diagnostic. Never interpret it as meeting the main temporal safeguards.
- A new linear PLR simulation, p=10, n={40,200}, compares bias, RMSE, coverage and sample use under a known coefficient of 0.5. It is not the paper's p=100 recursive SVAR, and does not establish performance for Greek crises. The earlier Italian replication is a separate project.

## Sources

Ciganovic, M., D'Amario, F., and Tancioni, M. (2026), “Double machine learning for time series,” *The Econometrics Journal*, corrected proof, utag019, published 6 July 2026. [Article / DOI](https://doi.org/10.1093/ectj/utag019), [arXiv v2, 8 July 2026](https://arxiv.org/abs/2603.10999v2), [v1 including supplementary material](https://arxiv.org/abs/2603.10999v1), [official Zenodo archive](https://doi.org/10.5281/zenodo.21030557), archive MD5 `998ec4f7e5362229536e8cbd88adb466`. The methodology is reimplemented in R. The earlier replication consulted [merwanroudane/tsdml](https://github.com/merwanroudane/tsdml), commit `7995bb05de41233fe4e847d002475df7a69f4ec2`, only as a secondary check. This Greek pipeline does not depend on or execute it.

Greek data: [ECB Data Portal](https://data.ecb.europa.eu/), [SUP definitions](https://data.ecb.europa.eu/data/datasets/SUP/data-information), [Tier 1 ratio](https://data.ecb.europa.eu/data/datasets/SUP/SUP.Q.GR.W0._Z.I4002._T.SII._Z._Z._Z.PCT.C), [corporate cost of borrowing](https://data.ecb.europa.eu/data/datasets/MIR/MIR.M.GR.B.A2I.AM.R.A.2240.EUR.N), [Eurostat quarterly GDP](https://ec.europa.eu/eurostat/databrowser/view/namq_10_gdp/default/table?lang=en), [Bank of Greece credit aggregates](https://www.bankofgreece.gr/en/statistics/monetary-and-banking-statistics/credit-aggregates). Exact machine-readable series keys are in `results/data_audit.csv` and request URLs in the raw manifest. SUP is a consolidated significant-institution changing sample. Greek domestic MFI credit data cover a different perimeter. Source flags and missing observations remain visible. Revised macro data are not real-time information sets.

The nontechnical summary is inspired by the accessible structure of the [ECB Research Bulletin](https://www.ecb.europa.eu/press/research-publications/resbull/html/index.en.html). It is independent work, not an ECB publication or endorsement.

## Outputs and checks

`R/`: explicit data, estimator, simulation, diagnostics and reporting code. `scripts/`: installation (`bootstrap.R`), full rerun (`run_all.R`), report-only rendering, verification and output audit. `scripts/audit_sources.R`, `inspect_data.R`, `inspect_levels.R` and `check_rates.R` are one-off data-discovery scripts used to choose the ECB series. They are not part of the pipeline, and `audit_sources.R` downloads files that the frozen pipeline does not use. `data/`: frozen raw data and processed quarterly panel. `results/`: all estimates, infeasible cells, tuning profiles, fold audits, diagnostics, tests and Monte Carlo draws. `figures/`: exportable PNG figures. `report.html`: standalone report including embedded figures. `NONTECHNICAL_SUMMARY.md`: plain-language summary.

`results/replication_check.csv` compares official capital-ratio and GDP-growth numbers with independently reconstructed values, and simulated estimates with known truth. It explicitly marks new Greek IRFs as having no published Greek numerical target. Absolute and relative discrepancies are supplied where comparison is meaningful. Relative discrepancies are undefined for a zero or missing target. It does not treat Italian IRFs as Greek validation targets.

## Data and licence

Code is released under the [MIT licence](LICENSE). The frozen raw data in `data/raw/` come from the ECB Data Portal, Eurostat and the Bank of Greece. They are redistributed for reproduction with attribution and remain subject to each provider's reuse terms. `results/tuning_profiles.csv` (16 MB) is not committed: `scripts/run_all.R` regenerates it.
