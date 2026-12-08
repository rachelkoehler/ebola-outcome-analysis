---
title: "Methodology"
---

This page is the technical reference for the analysis. The manuscript has the short
version; this page has every definition and assumption.

## 1. Study design

The project has two parts:

1. **A descriptive analysis of published surveillance reports.** Aggregate counts were
   hand-extracted from WHO Disease Outbreak News (DON) and from the DRC Institut National de
   Santé Publique (INSP) daily situation reports. There are no individual patient records.
2. **A simulation study** that compares case fatality ratio (CFR) estimators under incomplete
   outcome ascertainment. It is reported using the ADEMP structure (Morris, White & Crowther,
   *Stat Med* 2019;38:2074–2102).

The two parts never share data. Real observations live in `data/raw` and
`data/processed/observational`; simulated data live only in `data/processed/synthetic`.
Figures from simulated data are prefixed `sim_` and carry a "SIMULATED" caption.

## 2. Definitions (observational analysis)

For a report at time *t*, let *C* be cumulative confirmed cases, *D* confirmed deaths, *R*
recoveries and *I* patients reported in isolation or treatment.

| Quantity | Definition | Notes |
|---|---|---|
| Unresolved, *U* | *C* − *D* − *R* | Only computed when *R* is reported |
| Unaccounted, *A* | *U* − *I* | Only computed when *I* is reported; *I* may include suspected cases (INSP), which would make *A* too small |
| Crude CFR | *D* / *C* | Equivalent to assuming every unresolved patient survives |
| Resolved CFR | *D* / (*D* + *R*) | Assumes unresolved patients die at the same rate as resolved ones |
| Lagged CFR | *D*(*t*) / *C*(*t* − *L*) | *C* linearly interpolated between reports. *L* = 10 days in the main figure, 0–21 in sensitivity analysis. *L* is an assumption, not an estimate |
| Bounds | [*D*/*C*, (*D*+*U*)/*C*] | Every final CFR consistent with the counts |
| Wilson 95% CI | Score interval for a binomial proportion | Reflects sampling error only, not outcome misclassification |

**Two-way sensitivity grid.** For the 2 December report, the implied final CFR is
(*D* + *p*<sub>care</sub>·*I* + *p*<sub>unacc</sub>·*A*) / *C*, with *p*<sub>care</sub> and
*p*<sub>unacc</sub> each varied from 0 to 1 in steps of 0.1.

**Approximate resolved CFR among patients managed in treatment centres.** INSP reports split
each day's deaths into community deaths and deaths in treatment centres (CTE), but publish no
cumulative split. With *s* = the pooled community share of deaths on the sampled days:

  CFR<sub>CTE</sub> ≈ *D*(1 − *s*) / (*D*(1 − *s*) + *R*)

This rests on three assumptions:

1. The sampled days are representative of the whole outbreak.
2. All recoveries happened among patients managed in treatment centres.
3. Like the resolved CFR, it ignores unresolved patients, so it shares that bias.

It is presented as a range (using the minimum and maximum daily share), not a point estimate.

**Internal-consistency checks** (`validate_snapshots()`, `insp_reconcile()`):

- counts are non-negative;
- *D* + *R* ≤ *C*, and *D* + *R* + *I* ≤ *C*;
- cumulative series are non-decreasing;
- consecutive INSP reports reconcile: yesterday's totals plus today's new counts equal today's
  totals.

The pipeline stops if any of these checks fail.

## 3. Simulation study (ADEMP)

**Aims.** To compare the bias, precision and confidence interval coverage of four CFR
estimators when patient outcomes are incompletely ascertained, under outbreak dynamics
resembling the 2026 DRC epidemic.

**Data-generating mechanisms.**

| Component | Specification | Basis |
|---|---|---|
| Notification dates | Inverse-transform sampling from the observed WHO cumulative case curve | Real data |
| Covariates | Province (Ituri 66%, Nord-Kivu 28%, other 6%); age group (0–14: 20%, 15–44: 55%, 45+: 25%); health worker (2%) | Province split from WHO; others assumed |
| True outcome | Logistic model: Nord-Kivu +0.45, other province −0.30, age 0–14 +0.25, age 45+ +0.60, health worker −0.90 (log-odds). Intercept solved so the mean death probability = 0.50 | Directions follow WHO reports; magnitudes assumed |
| Time to outcome | Death ~ Gamma(shape 4, mean 9 d); recovery ~ Gamma(shape 9, mean 21 d) | Assumed |
| Reporting delay | Death ~ Exp(mean 2 d); recovery ~ Exp(mean 6 d) | Assumed |
| Loss to follow-up | None; MCAR (15%); MAR (higher in Nord-Kivu); MNAR (survivors lost 4× as often as deaths). A flagged patient drops out on a uniform day 0–30, independent of outcome, and is lost if that day precedes the reported outcome | Assumed |
| Analysis dates | 15 July 2026 (early, fast growth) and 2 December 2026 (late) | Real dates |

This gives 4 mechanisms × 2 dates = 8 scenarios. Each scenario uses *n* = 1,500 patients and
200 replicates, with seed 2026 + 10,000 × scenario + replicate.

**Estimand.** The population probability of death among confirmed cases, fixed at 0.50 by
construction. Bias and coverage are assessed against this value. Each cohort's realised CFR is
also stored.

**Methods (estimators).**

1. Crude: *D* / *N*, with a Wilson CI.
2. Resolved: *D* / (*D* + *R*), with a Wilson CI.
3. **Aalen–Johansen** cumulative incidence of death at 60 days, treating death and recovery as
   competing events and unresolved patients as right-censored (`survival::survfit`).
   Normal-approximation CI.
4. **Multiple imputation:** `mice`, logistic regression on province, age, health-worker status
   and days since notification, *m* = 5, pooled with Rubin's rules. It assumes outcomes are
   missing at random given these covariates, an assumption the data-generating mechanism
   deliberately breaks.

**Performance measures.** Bias, Monte Carlo standard error of the bias, empirical SE, RMSE, and
coverage of nominal 95% intervals.

**Number of replicates.** With 200 replicates the Monte Carlo SE of the bias is ≤ 0.12
percentage points in every scenario. That's far smaller than the differences being compared,
so 200 is adequate.

**Sensitivity of the simulation to its own assumptions.** At the late analysis date, under
MCAR and MNAR:

- the loss rate is varied over {5%, 15%, 30%};
- the mean recovery reporting delay is varied over {3, 6, 12} days;
- each cell uses 100 replicates (`run_parameter_sensitivity()`).

## 4. Software and reproducibility

- **R and packages:** R 4.6.2. Package versions are pinned in `renv.lock`.
- **Pipeline:** `targets` (`_targets.R`); `scripts/run_all.R` runs the same steps without
  `targets`.
- **Code:** all logic lives in documented functions in `R/` (roxygen2).
- **Tests:** unit tests in `tests/testthat` cover:
  - data parsing and missing-value handling;
  - validation rules;
  - CFR formulas, Wilson intervals and Rubin's rules;
  - simulation calibration and reproducibility;
  - a hand-built cohort with a known answer.
- **Continuous integration:** GitHub Actions runs the tests and R CMD check on every push, and
  publishes the rendered website.
