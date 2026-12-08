# subgroups: health workers + provinces
# same CFR problems show up in subgroups, and WHO reports even less for them

#' Health-worker CFR metrics
#'
#' @param hcw Output of [read_who_health_workers()].
#' @return `hcw` with crude/resolved CFR + % unresolved added.
#' @export
hcw_metrics <- function(hcw) {
  hcw |>
    dplyr::mutate(
      # same math as compute_outcome_metrics, just hcw columns
      hcw_unresolved = .data$hcw_cases - .data$hcw_deaths - .data$hcw_recoveries,
      pct_unresolved = .data$hcw_unresolved / .data$hcw_cases,
      crude_cfr = .data$hcw_deaths / .data$hcw_cases,
      resolved_cfr = .data$hcw_deaths / (.data$hcw_deaths + .data$hcw_recoveries)
    )
}

#' Province-level crude CFR with Wilson CIs
#'
#' No recoveries by province, so crude CFR is all we can do. Also adds new
#' cases in the last report period - faster-growing provinces have more recent
#' (unresolved) cases, so their crude CFR is more underestimated.
#'
#' @param prov Output of [read_who_provinces()].
#' @param conf Confidence level.
#' @export
province_metrics <- function(prov, conf = 0.95) {
  # crude only - WHO never gave recoveries by province
  ci <- wilson_ci(prov$confirmed_deaths, prov$confirmed_cases, conf)
  prov |>
    dplyr::mutate(crude_cfr = .data$confirmed_deaths / .data$confirmed_cases,
                  cfr_lo = ci$lower, cfr_hi = ci$upper) |>
    dplyr::group_by(.data$province) |>
    dplyr::arrange(.data$data_as_of, .by_group = TRUE) |>
    # % of a province's cases that came in since the previous report = rough "how recent"
    dplyr::mutate(new_cases = .data$confirmed_cases - dplyr::lag(.data$confirmed_cases),
                  pct_recent = .data$new_cases / .data$confirmed_cases) |>
    dplyr::ungroup()
}

#' Compare health-worker and overall CFR at matching dates
#'
#' Lines up each health-worker report with the overall snapshot closest in date.
#'
#' @param hcw Output of [hcw_metrics()].
#' @param metrics Output of [compute_outcome_metrics()].
#' @export
compare_hcw_overall <- function(hcw, metrics) {
  # nearest overall report for each hcw date (they're within a few days)
  idx <- vapply(hcw$data_as_of, function(d) which.min(abs(metrics$data_as_of - d)), integer(1))
  pick <- function(d, grp) {
    tibble::tibble(data_as_of = hcw$data_as_of, group = grp,
                   crude_cfr = d$crude_cfr, resolved_cfr = d$resolved_cfr,
                   pct_unresolved = d$pct_unresolved)
  }
  dplyr::bind_rows(pick(hcw, "Health workers"), pick(metrics[idx, ], "All confirmed cases"))
}
