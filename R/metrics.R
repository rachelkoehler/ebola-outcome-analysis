# CFR math on the aggregate WHO numbers (no simulation in here)
# C = confirmed cases, D = deaths, R = recoveries, U = unresolved = C - D - R

#' Wilson score interval for a binomial proportion
#'
#' @param x Number of events.
#' @param n Number of trials.
#' @param conf Confidence level.
#' @return Tibble with `lower` and `upper`.
#' @export
wilson_ci <- function(x, n, conf = 0.95) {
  # wilson instead of the usual p +/- 1.96*se bc that one can go below 0 / above 1
  z <- stats::qnorm(1 - (1 - conf) / 2)
  p <- x / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  # pmax/pmin bc floating point sometimes gives like -1e-17
  tibble::tibble(lower = pmax(0, centre - half), upper = pmin(1, centre + half))
}

#' Outcome-completeness and mortality metrics for each WHO snapshot
#'
#' * crude CFR = D / C (assumes unresolved all survive -> too low)
#' * resolved CFR = D / (D + R) (ignores unresolved -> usually too high)
#' * bounds = D / C up to (D + U) / C
#' * unaccounted = U minus patients WHO says are still in care
#'
#' @param df Output of [read_who_snapshots()].
#' @param conf Confidence level for the Wilson CI on resolved CFR.
#' @return `df` with metric columns added.
#' @export
compute_outcome_metrics <- function(df, conf = 0.95) {
  out <- df |>
    dplyr::mutate(
      resolved = .data$confirmed_deaths + .data$recoveries,
      unresolved = .data$confirmed_cases - .data$resolved,
      unaccounted = .data$unresolved - .data$in_care, # only works for the 1 report w/ in_care
      pct_resolved = .data$resolved / .data$confirmed_cases,
      pct_unresolved = .data$unresolved / .data$confirmed_cases,
      crude_cfr = .data$confirmed_deaths / .data$confirmed_cases,
      resolved_cfr = .data$confirmed_deaths / .data$resolved,
      # whatever happens to the unresolved ppl, final CFR has to land in here
      cfr_lower_bound = .data$confirmed_deaths / .data$confirmed_cases,
      cfr_upper_bound = (.data$confirmed_deaths + .data$unresolved) / .data$confirmed_cases
    )
  # CI for resolved CFR. it's super narrow - sampling error isn't the problem here
  ci <- wilson_ci(out$confirmed_deaths, out$resolved, conf)
  out$resolved_cfr_lo <- ci$lower
  out$resolved_cfr_hi <- ci$upper
  out
}

#' Delay-adjusted (lagged) CFR
#'
#' Deaths at t divided by cases at t - lag (linear interpolation between
#' reports). Recent cases haven't had time to die yet, this accounts for that.
#'
#' @param df Output of [read_who_snapshots()].
#' @param lag_days Lags in days.
#' @param outbreak_start Date cumulative cases = 0.
#' @return Tibble: `report_id`, `data_as_of`, `lag_days`, `cases_lagged`, `lagged_cfr`.
#' @export
lagged_cfr <- function(df, lag_days = c(0, 7, 14, 21),
                       outbreak_start = as.Date("2026-05-14")) {
  # case curve to interpolate on. stick a 0 at the start (first confirmations 14 May)
  x <- c(as.numeric(outbreak_start), as.numeric(df$data_as_of))
  y <- c(0, df$confirmed_cases)

  tidyr::expand_grid(df[c("report_id", "data_as_of", "confirmed_deaths")],
                     lag_days = lag_days) |>
    dplyr::mutate(
      cases_lagged = stats::approx(x, y, xout = as.numeric(.data$data_as_of) - .data$lag_days)$y,
      lagged_cfr = .data$confirmed_deaths / .data$cases_lagged # lag 0 = crude
    )
}

#' CFR under assumptions about unresolved patients
#'
#' If p of the unresolved end up dying, what's the final CFR?
#'
#' @param deaths,recoveries,cases Counts at one snapshot.
#' @param p_death Assumed proportions, 0 to 1.
#' @return Tibble: `p_death`, `cfr`.
#' @export
cfr_sensitivity <- function(deaths, recoveries, cases, p_death = seq(0, 1, by = 0.05)) {
  stopifnot(all(p_death >= 0 & p_death <= 1))
  unresolved <- cases - deaths - recoveries
  # p = 0 -> crude, p = 1 -> upper bound
  tibble::tibble(p_death = p_death,
                 cfr = (deaths + p_death * unresolved) / cases)
}
