# the simulation study - lots of fake cohorts, every estimator, see how far off each is

#' Monte Carlo study of CFR estimators under incomplete follow-up
#'
#' For each scenario x replicate: simulate a cohort, run every estimator,
#' record the truth.
#'
#' @param scenarios Tibble with `mechanism` and `analysis_date`.
#' @param n_reps Reps per scenario.
#' @param n Patients per cohort.
#' @param snapshots WHO snapshots for the case curve.
#' @param m Number of imputations for the multiple-imputation estimator.
#' @param seed Base seed.
#' @param target_cfr True population CFR (bias + coverage judged against this).
#' @param ... Passed to [simulate_cohort()].
#' @return Long tibble of estimates w/ `truth`.
#' @export
run_monte_carlo <- function(scenarios, n_reps = 200, n = 1500,
                            snapshots = read_who_snapshots(), m = 5,
                            seed = 2026, target_cfr = 0.50, ...) {
  # 8 scenarios x 200 reps = 1600 cohorts
  grid <- tidyr::expand_grid(dplyr::mutate(scenarios, scenario_id = dplyr::row_number()),
                             rep = seq_len(n_reps))

  purrr::pmap_dfr(grid, function(mechanism, analysis_date, scenario_id, rep) {
    # different seed every cohort but still reproducible
    d <- simulate_cohort(n = n, analysis_date = analysis_date, snapshots = snapshots,
                         missing_mechanism = mechanism, target_cfr = target_cfr,
                         seed = seed + 10000 * scenario_id + rep, ...)
    est <- estimate_all(d, analysis_date = analysis_date, m = m)
    # judge against the population truth (50%) - that's what a CI is supposed to cover
    est$truth <- target_cfr
    est$sample_cfr <- mean(d$true_death)
    est$pct_unresolved <- mean(d$event == 0)
    est$mechanism <- mechanism
    est$analysis_date <- analysis_date
    est$rep <- rep
    est
  })
}

#' Summarise Monte Carlo performance
#'
#' @param mc Output of [run_monte_carlo()].
#' @return Bias, relative bias, empirical SE, RMSE, coverage, MC SE of bias.
#' @export
summarise_monte_carlo <- function(mc) {
  mc |>
    dplyr::group_by(.data$mechanism, .data$analysis_date, .data$estimator) |>
    dplyr::summarise(
      n_reps = dplyr::n(),
      mean_truth = mean(.data$truth),
      mean_unresolved = mean(.data$pct_unresolved),
      bias = mean(.data$estimate - .data$truth), # + = too high
      # how precise the bias estimate is w/ 200 reps (so i can tell bias from noise)
      mcse_bias = stats::sd(.data$estimate - .data$truth) / sqrt(dplyr::n()),
      rel_bias = .data$bias / .data$mean_truth,
      emp_se = stats::sd(.data$estimate), # spread across cohorts
      rmse = sqrt(mean((.data$estimate - .data$truth)^2)),
      # should be ~95%. way lower = CIs are overconfident
      coverage = mean(.data$lower <= .data$truth & .data$truth <= .data$upper),
      .groups = "drop"
    )
}

#' Default simulation scenarios
#'
#' 4 missing-data mechanisms x early (15 Jul) and late (2 Dec) analysis date.
#' @export
default_scenarios <- function() {
  tidyr::expand_grid(
    mechanism = c("none", "MCAR", "MAR", "MNAR"),
    analysis_date = as.Date(c("2026-07-15", "2026-12-02"))
  )
}

#' Sensitivity of the simulation results to its own assumptions
#'
#' The main study fixes the loss rate (15%) and the recovery reporting delay
#' (6 days). These are guesses, so this reruns the late analysis date across a
#' grid of both, to check the conclusions don't hinge on them.
#'
#' @param p_lost Loss-to-follow-up rates to try.
#' @param delay_recovery Mean days from recovery to it showing up in reports.
#' @param mechanisms Missing-data mechanisms to try.
#' @param analysis_date Analysis date.
#' @param n_reps Replicates per cell.
#' @param n Patients per cohort.
#' @param snapshots WHO snapshots.
#' @param seed Base seed.
#' @return Long tibble of estimates (same columns as [run_monte_carlo()]) plus
#'   `p_lost` and `delay_recovery`.
#' @export
run_parameter_sensitivity <- function(p_lost = c(0.05, 0.15, 0.30),
                                      delay_recovery = c(3, 6, 12),
                                      mechanisms = c("MCAR", "MNAR"),
                                      analysis_date = as.Date("2026-12-02"),
                                      n_reps = 100, n = 1500,
                                      snapshots = read_who_snapshots(), seed = 7000) {
  # basically: "what if my made-up numbers are wrong?" try a bunch of them
  # 2 mechanisms x 3 loss rates x 3 delays = 18 cells
  grid <- tidyr::expand_grid(mechanism = mechanisms, p_lost = p_lost, delay_recovery = delay_recovery)
  grid$cell <- seq_len(nrow(grid))
  purrr::pmap_dfr(grid, function(mechanism, p_lost, delay_recovery, cell) {
    # one cell = one combo of assumptions, run n_reps times
    run_monte_carlo(tibble::tibble(mechanism = mechanism, analysis_date = analysis_date),
                    n_reps = n_reps, n = n, snapshots = snapshots, m = 5,
                    seed = seed + 1000 * cell, p_lost = p_lost,
                    mean_delay_recovery = delay_recovery) |>
      dplyr::mutate(p_lost = p_lost, delay_recovery = delay_recovery)
  })
}

#' Summarise [run_parameter_sensitivity()]
#' @param sens Output of [run_parameter_sensitivity()].
#' @export
summarise_parameter_sensitivity <- function(sens) {
  sens |>
    dplyr::group_by(.data$mechanism, .data$p_lost, .data$delay_recovery, .data$estimator) |>
    # same 3 numbers as the main sim, just per cell
    dplyr::summarise(bias = mean(.data$estimate - .data$truth),
                     mcse_bias = stats::sd(.data$estimate - .data$truth) / sqrt(dplyr::n()),
                     coverage = mean(.data$lower <= .data$truth & .data$truth <= .data$upper),
                     .groups = "drop")
}
