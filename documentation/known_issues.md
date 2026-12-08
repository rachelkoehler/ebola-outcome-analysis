---
title: "Known issues and limitations"
---

## Data

- **Hand transcription.** Every number was typed in by hand from web pages. Each row links to
  its source, but there was no independent double entry.
- **Small INSP sample.** The INSP sample is only 9 reports, chosen by availability rather than
  at random. The community-death share comes from single days, which may not represent the
  whole outbreak.
- **Unstable "in isolation" count.** INSP's isolation count is not a fixed definition: it
  sometimes includes suspected cases (report 55) and jumps implausibly (+330 in one day,
  9 → 10 November). As a result, "unaccounted-for" counts that use it are unreliable.
- **"Recovery" is undefined** in WHO and INSP reports, and its definition may change over time.
- **Missing subgroups.** No recoveries are published by province, and health-worker outcomes
  stop appearing in WHO reports after mid-August.

## Analysis

- **No patient-level data.** Aggregate counts can't separate reporting lag from true loss to
  follow-up, or show where unaccounted patients went.
- **Care-based CFR is approximate.** It depends on three assumptions (see Methodology §2) and
  is shown only as a range.
- **Comparisons between groups are descriptive.** Provincial and health-worker CFR differences
  may reflect ascertainment (for example, more testing of milder cases), case mix, timing or
  access to care. The data can't separate these.
- **The links to response gaps are interpretation.** The connections drawn in the manuscript
  between response gaps and tracking problems are ecological, not causal.

## Simulation

- **Parameters are assumptions.** Delays, loss rates and covariate effects are assumed, not
  estimated from this outbreak. The sensitivity grid varies the two most influential ones; the
  rest were not varied.
- **Aalen–Johansen needs patient-level data.** It can't be applied to the public aggregate
  data. The recommendation to use it applies to agencies that hold line lists.
- **Only one multiple-imputation model was tested** (outcome ~ covariates + days since
  notification). Its poor performance reflects outcome-dependent resolution in this simulation,
  not multiple imputation in general.

## Software

- **CI is untested.** The GitHub Actions workflows are written but had not run at the time of
  writing. Check the Actions tab after the first push.
- **Local caveat.** `renv.lock` was created on macOS with R 4.6.2. The CI uses the same R version.
