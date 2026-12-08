# INSP (DRC public health institute) daily sitreps - in french
# they have 2 things WHO doesn't:
#   1. daily deaths split into community deaths (died outside care, confirmed by post-mortem swab)
#      vs deaths in treatment centres (CTE)
#   2. "patients en isolement/CTE" every day - but sometimes it includes SUSPECTED cases (see report 55)
# i only pulled a handful of reports by hand, not the whole series

#' Read INSP sitrep snapshots
#'
#' @param path CSV path.
#' @export
read_insp_sitreps <- function(path = raw_path("insp_drc_sitreps.csv")) {
  readr::read_csv(path, show_col_types = FALSE, na = c("", "NA")) |>
    dplyr::arrange(.data$report_date)
}

#' Tracking metrics from INSP reports
#'
#' Same idea as [compute_outcome_metrics()] but w/ the daily in-isolation count,
#' plus what share of each day's deaths happened in the community.
#'
#' @param insp Output of [read_insp_sitreps()].
#' @export
insp_metrics <- function(insp) {
  insp |>
    dplyr::mutate(
      unresolved = .data$confirmed_cases - .data$confirmed_deaths - .data$recoveries,
      # careful - in_isolation sometimes includes suspects, so this can go negative-ish / jump around
      unaccounted = .data$unresolved - .data$in_isolation,
      pct_unaccounted = .data$unaccounted / .data$confirmed_cases,
      community_share_24h = .data$community_deaths_24h / .data$deaths_24h
    )
}

#' Check consecutive INSP reports add up
#'
#' If report B is the day after report A, then A's total + B's new counts
#' should equal B's total. Only checks pairs that are 1 day apart.
#'
#' @param insp Output of [read_insp_sitreps()].
#' @export
insp_reconcile <- function(insp) {
  d <- dplyr::filter(insp, !is.na(.data$confirmed_cases))
  i <- which(diff(d$report_date) == 1)
  purrr::map_dfr(i, function(k) {
    a <- d[k, ]; b <- d[k + 1, ]
    tibble::tibble(
      from = a$sitrep, to = b$sitrep,
      cases_ok = a$confirmed_cases + b$new_cases_24h == b$confirmed_cases,
      deaths_ok = a$confirmed_deaths + b$deaths_24h == b$confirmed_deaths,
      recoveries_ok = a$recoveries + b$new_recoveries_24h == b$recoveries,
      isolation_change = b$in_isolation - a$in_isolation # vs only b$new_cases_24h new cases...
    )
  })
}

#' CFR among patients who reached a treatment centre
#'
#' Community deaths never made it to care. Pull them out and you get
#' CTE deaths / (CTE deaths + recoveries). INSP doesn't report cumulative
#' community deaths, so this uses the community share of daily deaths from the
#' sampled reports as an assumption, and shows a range.
#'
#' @param deaths,recoveries Cumulative confirmed deaths + recoveries.
#' @param community_share Assumed share of all deaths that were community deaths.
#' @export
care_cfr <- function(deaths, recoveries, community_share) {
  cte_deaths <- deaths * (1 - community_share)
  tibble::tibble(community_share = community_share,
                 community_deaths = deaths * community_share,
                 cte_deaths = cte_deaths,
                 cfr_in_care = cte_deaths / (cte_deaths + recoveries))
}

#' Pooled community share across the sampled reports
#'
#' @param insp Output of [read_insp_sitreps()].
#' @export
pooled_community_share <- function(insp) {
  d <- dplyr::filter(insp, !is.na(.data$community_deaths_24h), !is.na(.data$deaths_24h))
  s <- d$community_deaths_24h / d$deaths_24h
  tibble::tibble(n_reports = nrow(d),
                 pooled = sum(d$community_deaths_24h) / sum(d$deaths_24h),
                 min = min(s), max = max(s))
}

#' Fig 10: community vs CTE deaths in the sampled INSP reports
#' @param insp Output of [read_insp_sitreps()].
#' @export
plot_community_deaths <- function(insp) {
  d <- insp |>
    dplyr::filter(!is.na(.data$deaths_24h)) |>
    dplyr::transmute(report_date = .data$report_date, Community = .data$community_deaths_24h, `Treatment centre (CTE)` = .data$cte_deaths_24h) |>
    tidyr::pivot_longer(-"report_date", names_to = "where", values_to = "n") |>
    dplyr::mutate(where = factor(.data$where, c("Treatment centre (CTE)", "Community")),
                  lab = format(.data$report_date, "%d %b"))
  d$lab <- factor(d$lab, unique(d$lab))
  pooled <- pooled_community_share(insp)
  ggplot2::ggplot(d, ggplot2::aes(.data$lab, .data$n, fill = .data$where)) +
    ggplot2::geom_col(width = 0.7, colour = "white", linewidth = 0.4) +
    ggplot2::scale_fill_manual(values = c("Community" = pal[["orange"]], "Treatment centre (CTE)" = pal[["blue"]])) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(c(0, 0.05))) +
    ggplot2::labs(title = "Most confirmed deaths happened outside treatment centres",
                  subtitle = sprintf("Deaths in the previous day, by where they happened (%d INSP daily reports).\nAbout %s of deaths were in the community - people who never reached care",
                                     pooled$n_reports, scales::percent(pooled$pooled, 1)),
                  x = "INSP report date", y = "Deaths in previous 24h",
                  caption = "Source: INSP / Ministry of Health DRC daily situation reports (French). Community deaths = confirmed by post-mortem swab.") +
    theme_bvd()
}

#' Fig 11: in-isolation count vs unresolved cases (INSP)
#' @param im Output of [insp_metrics()].
#' @export
plot_insp_tracking <- function(im) {
  d <- dplyr::filter(im, !is.na(.data$unresolved))
  # shaded gap = unaccounted for (not dead, not recovered, not in care)
  ggplot2::ggplot(d, ggplot2::aes(.data$report_date)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$in_isolation, ymax = .data$unresolved),
                         fill = pal[["orange"]], alpha = 0.15) +
    ggplot2::geom_line(ggplot2::aes(y = .data$unresolved, colour = "Unresolved (cases - deaths - recoveries)"), linewidth = 1) +
    ggplot2::geom_line(ggplot2::aes(y = .data$in_isolation, colour = "Patients in isolation/CTE"), linewidth = 1) +
    ggplot2::geom_point(ggplot2::aes(y = .data$unresolved, colour = "Unresolved (cases - deaths - recoveries)"), size = 2.4) +
    ggplot2::geom_point(ggplot2::aes(y = .data$in_isolation, colour = "Patients in isolation/CTE"), size = 2.4) +
    ggplot2::geom_text(ggplot2::aes(y = (.data$unresolved + .data$in_isolation) / 2,
                                    label = scales::comma(.data$unaccounted)),
                       size = 3, colour = pal[["ink"]], data = dplyr::filter(d, .data$sitrep != 180)) +
    ggplot2::scale_colour_manual(values = c("Unresolved (cases - deaths - recoveries)" = pal[["blue"]],
                                            "Patients in isolation/CTE" = pal[["orange"]])) +
    ggplot2::scale_y_continuous(labels = scales::label_comma(), limits = c(0, 3000), breaks = seq(0, 3000, 500)) +
    ggplot2::scale_x_date(date_labels = "%d %b", date_breaks = "2 weeks") +
    ggplot2::labs(title = "Over 1,000 confirmed patients were unaccounted for at almost every check",
                  subtitle = "Shaded gap (numbers) = confirmed cases not dead, not recovered, not in a treatment centre.\nIsolation count is unstable (651 -> 981 in 1 day) - some reports include suspected cases",
                  x = NULL, y = "Patients",
                  caption = "Source: INSP / Ministry of Health DRC daily situation reports (French).") +
    theme_bvd()
}
