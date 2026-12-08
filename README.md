# Estimating Case Fatality Under Incomplete Outcome Ascertainment

*An Epidemiological and Simulation-Based Analysis of the 2026 Bundibugyo Ebola Outbreak in the Democratic Republic of the Congo*

[![R-CMD-check](https://github.com/rachelkoehler/ebola-outcome-analysis/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/rachelkoehler/ebola-outcome-analysis/actions/workflows/R-CMD-check.yaml)
[![Publish site](https://github.com/rachelkoehler/ebola-outcome-analysis/actions/workflows/publish-site.yaml/badge.svg)](https://github.com/rachelkoehler/ebola-outcome-analysis/actions/workflows/publish-site.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE.md)

**📄 Rendered report:** <https://rachelkoehler.github.io/ebola-outcome-analysis/>

During an outbreak, the case fatality ratio (CFR) depends on how you handle patients who
don't have a recorded outcome yet. This project:

1. measures how complete outcome reporting was in public WHO and INSP (DRC) situation reports;
2. shows how far the crude, delay-adjusted and resolved CFRs diverge;
3. tests four estimators in a simulation calibrated to this outbreak.

**Key findings (DRC, as of 2 December 2026)**

- 2,829 of 12,550 confirmed cases (22.5%) had no recorded outcome. 1,635 were reported neither
  as dead, recovered nor in care.
- The crude CFR was 49.5%, the delay-adjusted CFR 52.1% and the resolved CFR 63.9%. Final CFRs
  anywhere from 49.5% to 72.0% were consistent with the published counts.
- In simulation, the crude and resolved CFRs were off by up to 14 and 17 points respectively. A
  competing-risks (Aalen–Johansen) estimator stayed within about 2 points, and this held when
  the simulation's own assumptions were varied.

| Observational | Simulated |
|---|---|
| ![CFR definitions](figures/obs_03_cfr_definitions.png) | ![Bias heatmap](figures/sim_02_bias_heatmap.png) |

## Repository layout

```
R/                     analysis functions (package `bvdmortality`, roxygen-documented)
data/raw/              hand-extracted counts, one row per report, with source URL + access date
data/processed/        pipeline outputs, split into observational/ and synthetic/
data/data_dictionary.csv   every column in every file
tests/testthat/        unit tests (70)
reports/               manuscript.qmd, supplementary.qmd
figures/               all figures (obs_* = real data, sim_* = simulated)
documentation/         methodology, data provenance, known issues
training/              workshop on CFRs in incomplete data (fictional data) + instructor guide,
                       DRC case study (English and French)
_targets.R             full pipeline
scripts/run_all.R      same pipeline without targets
```

**Observational vs synthetic data.** Real surveillance counts live only in `data/raw` and
`data/processed/observational`. Simulated patients live only in `data/processed/synthetic`.
Figures are prefixed `obs_` or `sim_`, and every simulated figure is labelled SIMULATED.

## Reproduce

Requires R ≥ 4.1 (developed on 4.6.2) and [Quarto](https://quarto.org).

```r
# in the repo root
install.packages("renv")
renv::restore()          # exact package versions from renv.lock
targets::tar_make()      # data -> checks -> metrics -> simulation -> figures -> website
# or, without targets:
source("scripts/run_all.R")
```

The Monte Carlo study (8 scenarios × 200 replicates, plus an 18-cell sensitivity grid) is the
slow part. Saved results in `data/processed/synthetic/` are reused unless you delete
them.

Run the tests with `devtools::test()`.

## Methods in brief

- **CFR definitions:** crude D/C; resolved D/(D+R) with Wilson CI; delay-adjusted D(t)/C(t−10);
  bounds; two-way sensitivity on in-care vs unaccounted patients.
- **Place of death:** INSP daily reports give the share of community deaths and an
  *approximate* CFR among treatment-centre patients.
- **Simulation (ADEMP):** the estimand is the population CFR (0.50). Missingness mechanisms are
  MCAR, MAR and MNAR. Estimators are crude, resolved, Aalen–Johansen and multiple imputation.
  Performance measures are bias, MCSE, RMSE and coverage.

Details: [`documentation/methodology.md`](documentation/methodology.md).

## Limitations

These are public **aggregate** counts, hand-transcribed and restricted to confirmed cases in
the DRC. "Recovery" is not defined in the source reports. The INSP sample is small and not
random. Simulation results depend on the assumed data-generating mechanism. See
[`documentation/known_issues.md`](documentation/known_issues.md).

## Training

[`training/introductory_workshop.qmd`](training/introductory_workshop.qmd) is a 2-hour hands-on
workshop, *Understanding Case Fatality Ratios in Incomplete Health Data*. It uses a fictional
line list where the true CFR is known. An [instructor guide](training/instructor_guide.md) has
timings, misconceptions and an answer key.

## Citation

See [`CITATION.cff`](CITATION.cff), or:

> Koehler R. *Estimating Case Fatality Under Incomplete Outcome Ascertainment: An
> Epidemiological and Simulation-Based Analysis of the 2026 Bundibugyo Ebola Outbreak in the
> Democratic Republic of the Congo.* 2026. https://github.com/rachelkoehler/ebola-outcome-analysis

Data sources: WHO Disease Outbreak News; Institut National de Santé Publique (INSP), RDC.

## License

Code: [MIT](LICENSE.md). Contact: Rachel Koehler, rakoehler@ucsd.edu.
