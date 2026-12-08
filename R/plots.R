# all the figures. each one takes a result and returns a ggplot, save_figure() writes it out

# colours - this order is colourblind-safe. ink = text colours
pal <- c(blue = "#257de0", orange = "#f47230", aqua = "#00b894", yellow = "#f2a600",
         grey = "#b8b8b8", ink = "#191919", ink2 = "#666666")

# each estimator keeps the same colour in every fig
estimator_colours <- c(
  "Crude (D / C)" = pal[["blue"]],
  "Resolved (D / (D + R))" = pal[["orange"]],
  "Competing risks (Aalen-Johansen)" = pal[["aqua"]],
  "Multiple imputation (mice)" = pal[["yellow"]]
)

# plain-english names for the estimators, used on figures only
plain_estimator <- c(
  "Crude (D / C)" = "Crude: deaths / all cases",
  "Resolved (D / (D + R))" = "Resolved: deaths / known outcomes",
  "Competing risks (Aalen-Johansen)" = "Survival analysis (Aalen-Johansen)",
  "Multiple imputation (mice)" = "Multiple imputation (mice)"
)

#' ggplot2 theme used for all project figures
#' @param base_size Base font size.
#' @export
theme_bvd <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = pal[["ink"]]),
      axis.text = ggplot2::element_text(colour = pal[["ink2"]]),
      axis.title = ggplot2::element_text(colour = pal[["ink2"]]),
      plot.title = ggplot2::element_text(face = "bold"),
      plot.subtitle = ggplot2::element_text(colour = pal[["ink2"]]),
      plot.caption = ggplot2::element_text(colour = pal[["ink2"]], hjust = 0),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "#ececec"),
      legend.position = "top", legend.justification = "left",
      legend.title = ggplot2::element_blank()
    )
}

# captions so nobody mistakes the simulated figs for real data
who_caption <- "Source: WHO Disease Outbreak News, DRC confirmed cases (2026)."
sim_caption <- "SIMULATED data: synthetic patients calibrated to the WHO case curve."

#' Figure 1: composition of reported outcomes over time
#' @param metrics Output of [compute_outcome_metrics()].
#' @export
plot_outcome_composition <- function(metrics) {
  # split cases into outcome buckets. skip reports w/ no recoveries number
  # only the dec 2 report has "in care" so that's the only one w/ the orange bit
  d <- metrics |>
    dplyr::filter(!is.na(.data$recoveries)) |>
    dplyr::transmute(
      data_as_of = .data$data_as_of,
      Died = .data$confirmed_deaths,
      Recovered = .data$recoveries,
      `Still in care` = dplyr::coalesce(.data$in_care, 0L),
      `Not dead, recovered or in care` = dplyr::if_else(is.na(.data$in_care), NA_integer_, .data$unaccounted),
      `No outcome recorded yet` = dplyr::if_else(is.na(.data$in_care), .data$unresolved, NA_integer_)
    ) |>
    # long format for stacked bars
    tidyr::pivot_longer(-"data_as_of", names_to = "outcome", values_to = "n") |>
    dplyr::filter(!is.na(.data$n), .data$n > 0) |>
    # deaths on the bottom
    dplyr::mutate(outcome = factor(.data$outcome, c("No outcome recorded yet", "Not dead, recovered or in care",
                                                    "Still in care", "Recovered", "Died")))
  last <- dplyr::slice_max(metrics, .data$data_as_of, n = 1)
  ggplot2::ggplot(d, ggplot2::aes(.data$data_as_of, .data$n, fill = .data$outcome)) +
    ggplot2::geom_col(width = 9, colour = "white", linewidth = 0.4) +
    ggplot2::scale_fill_manual(values = c(
      "Died" = pal[["blue"]], "Recovered" = pal[["aqua"]],
      "Still in care" = pal[["yellow"]], "Not dead, recovered or in care" = pal[["orange"]],
      "No outcome recorded yet" = pal[["grey"]])) +
    ggplot2::scale_y_continuous(labels = scales::label_comma(), expand = ggplot2::expansion(c(0, 0.05))) +
    ggplot2::scale_x_date(date_labels = "%d %b") +
    ggplot2::guides(fill = ggplot2::guide_legend(reverse = TRUE, nrow = 2)) +
    ggplot2::labs(title = sprintf("By December, %s confirmed cases still had no recorded outcome",
                                  scales::comma(last$unresolved)),
                  subtitle = sprintf("Outcome of every confirmed case, by WHO report.\nOrange = %s people not dead, recovered or in care (2 Dec)",
                                     scales::comma(last$unaccounted)),
                  x = NULL, y = "Cumulative confirmed cases", caption = who_caption) +
    theme_bvd()
}

#' Figure 2: outcome-reporting completeness by report
#' @inheritParams plot_outcome_composition
#' @export
plot_completeness <- function(metrics) {
  # 2-line labels, factor keeps date order
  d <- dplyr::mutate(metrics, label = format(.data$data_as_of, "%d %b"))
  d$label <- factor(d$label, d$label)
  # no recoveries reported -> label instead of a 0 bar (NA isn't 0!)
  ggplot2::ggplot(d, ggplot2::aes(.data$label, .data$pct_resolved)) +
    ggplot2::geom_col(fill = pal[["blue"]], width = 0.7, na.rm = TRUE) +
    ggplot2::geom_text(ggplot2::aes(label = scales::percent(.data$pct_resolved, 1)),
                       vjust = -0.5, size = 3.2, colour = pal[["ink"]], na.rm = TRUE) +
    ggplot2::geom_text(data = dplyr::filter(d, is.na(.data$pct_resolved)),
                       ggplot2::aes(y = 0.05, label = "Recoveries\nnot reported"),
                       size = 3, colour = pal[["ink2"]]) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1),
                                expand = ggplot2::expansion(c(0, 0.02))) +
    ggplot2::labs(title = "Outcome records slowly caught up - but never fully",
                  subtitle = "% of confirmed cases with a recorded death or recovery, by WHO report date",
                  x = NULL, y = NULL, caption = who_caption) +
    theme_bvd()
}

#' Figure 3: CFR under different denominator definitions
#' @inheritParams plot_outcome_composition
#' @param lagged Output of [lagged_cfr()] for a single lag.
#' @export
plot_cfr_definitions <- function(metrics, lagged) {
  # stack the 3 CFR versions so each gets a line
  long <- dplyr::bind_rows(
    dplyr::transmute(metrics, data_as_of = .data$data_as_of, definition = "Crude: deaths / all cases", cfr = .data$crude_cfr),
    dplyr::transmute(metrics, data_as_of = .data$data_as_of, definition = "Resolved: deaths / known outcomes", cfr = .data$resolved_cfr),
    dplyr::transmute(lagged, data_as_of = .data$data_as_of,
                     definition = paste0("Lagged: deaths / cases ", unique(lagged$lag_days), " days earlier"), cfr = .data$lagged_cfr)
  ) |> dplyr::filter(!is.na(.data$cfr))
  cols <- c(unname(estimator_colours[1:2]), pal[["aqua"]])
  names(cols) <- c("Crude: deaths / all cases", "Resolved: deaths / known outcomes",
                   unique(long$definition[grepl("Lagged", long$definition)]))
  ends <- long |> dplyr::group_by(.data$definition) |> dplyr::slice_max(.data$data_as_of, n = 1) |>
    dplyr::ungroup() |> dplyr::arrange(.data$cfr)
  # nudge end labels apart so they don't overlap
  # push the bottom one down a bit + keep at least 5 pts between labels
  ends$label_y <- ends$cfr
  ends$label_y[1] <- ends$cfr[1] - 0.02
  for (i in seq_len(nrow(ends))[-1]) ends$label_y[i] <- max(ends$cfr[i], ends$label_y[i - 1] + 0.05)
  ggplot2::ggplot(long, ggplot2::aes(.data$data_as_of, .data$cfr, colour = .data$definition)) +
    # grey band = every possible final CFR. draw first so lines go on top
    ggplot2::geom_ribbon(data = dplyr::filter(metrics, !is.na(.data$cfr_upper_bound)),
                         ggplot2::aes(x = .data$data_as_of, ymin = .data$cfr_lower_bound,
                                      ymax = .data$cfr_upper_bound),
                         inherit.aes = FALSE, fill = "#ececec") +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_point(size = 2.2) +
    ggplot2::geom_text(data = ends, ggplot2::aes(y = .data$label_y, label = scales::percent(.data$cfr, 0.1)),
                       hjust = -0.3, size = 3.2, colour = pal[["ink"]], show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
    ggplot2::scale_x_date(date_labels = "%d %b", expand = ggplot2::expansion(c(0.02, 0.1))) +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 1)) +
    ggplot2::labs(title = "Same data, three different death rates",
                  subtitle = "Grey band = every final CFR still possible, from 'all unresolved patients survive' to 'all die'",
                  x = NULL, y = "Case fatality ratio", caption = who_caption) +
    theme_bvd()
}

#' Figure 4: which fields each report included
#' @param miss Output of [snapshot_missingness()].
#' @export
plot_missingness <- function(miss) {
  miss$label <- factor(paste0(miss$report_id, "\n", format(miss$data_as_of, "%d %b")),
                       unique(paste0(miss$report_id, "\n", format(miss$data_as_of, "%d %b"))))
  ggplot2::ggplot(miss, ggplot2::aes(.data$label, .data$field, fill = .data$status)) +
    ggplot2::geom_tile(colour = "white", linewidth = 1.5) +
    ggplot2::scale_fill_manual(values = c("Reported" = pal[["blue"]], "Reported zero" = pal[["aqua"]],
                                          "Not reported" = "#ececec"), drop = FALSE) +
    ggplot2::scale_y_discrete(labels = function(x) gsub("_", " ", x)) +
    ggplot2::labs(title = "Some numbers were never reported",
                  subtitle = "Grey = WHO didn't report it. That's kept as missing, not zero",
                  x = NULL, y = NULL, caption = who_caption) +
    theme_bvd() + ggplot2::theme(panel.grid = ggplot2::element_blank())
}

#' Figure 5: Monte Carlo bias by estimator and missing-data mechanism
#' @param mc_summary Output of [summarise_monte_carlo()].
#' @export
plot_simulation_bias <- function(mc_summary) {
  # nicer labels + fixed order
  d <- mc_summary |>
    dplyr::mutate(
      mechanism = factor(.data$mechanism, c("none", "MCAR", "MAR", "MNAR"),
                         c("No loss", "MCAR", "MAR", "MNAR")),
      when = factor(format(.data$analysis_date, "Analysis on %d %b"),
                    unique(format(sort(.data$analysis_date), "Analysis on %d %b"))),
      estimator = factor(plain_estimator[.data$estimator], plain_estimator)
    )
  ggplot2::ggplot(d, ggplot2::aes(.data$bias, .data$mechanism, colour = .data$estimator)) +
    # 0 = no bias. dots = mean bias, bars = MC 95% interval. dodge so they don't overlap
    ggplot2::geom_vline(xintercept = 0, colour = pal[["ink2"]]) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$bias - 1.96 * .data$mcse_bias,
                                        xmax = .data$bias + 1.96 * .data$mcse_bias),
                           width = 0, orientation = "y", linewidth = 0.8,
                            position = ggplot2::position_dodge(width = 0.7)) +
    ggplot2::geom_point(size = 2.6, position = ggplot2::position_dodge(width = 0.7)) +
    ggplot2::facet_wrap(~when) +
    ggplot2::scale_colour_manual(values = stats::setNames(unname(estimator_colours), plain_estimator)) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(ifelse(x > 0, "+", ""), round(100 * x), " pts")) +
    ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2)) +
    ggplot2::labs(title = "Bias of CFR estimators under incomplete follow-up",
                  subtitle = "Estimate minus true CFR, mean over replicates (bars: Monte Carlo 95% interval)",
                  x = "Bias (percentage points)", y = NULL, caption = sim_caption) +
    theme_bvd() + ggplot2::theme(panel.grid.major.x = ggplot2::element_line(colour = "#ececec"),
                                 panel.grid.major.y = ggplot2::element_blank())
}

#' Figure 6: sensitivity of the final CFR to assumptions
#' @param sens Output of [cfr_sensitivity()].
#' @param lag_sens Output of [lagged_cfr()] for one report and many lags.
#' @param observed Named numeric vector of reference CFRs to mark.
#' @export
plot_sensitivity <- function(sens, lag_sens, observed) {
  # A: final CFR if p of the unresolved die. dashed = crude + resolved for reference
  p1 <- ggplot2::ggplot(sens, ggplot2::aes(.data$p_death, .data$cfr)) +
    ggplot2::geom_line(colour = pal[["blue"]], linewidth = 1) +
    ggplot2::geom_hline(yintercept = observed, colour = pal[["ink2"]], linetype = "dashed") +
    ggplot2::annotate("text", x = 0.02, y = observed, label = names(observed), hjust = 0,
                      vjust = -0.5, size = 3.1, colour = pal[["ink2"]]) +
    ggplot2::scale_x_continuous(labels = scales::label_percent()) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(), limits = c(0.4, 0.75)) +
    ggplot2::labs(title = "A. If unresolved patients die at rate p",
                  x = "Assumed % of unresolved patients who die", y = "Final CFR") +
    theme_bvd()
  # B: lagged CFR across different lags. same y axis as A
  p2 <- ggplot2::ggplot(lag_sens, ggplot2::aes(.data$lag_days, .data$lagged_cfr)) +
    ggplot2::geom_line(colour = pal[["orange"]], linewidth = 1) +
    ggplot2::geom_point(colour = pal[["orange"]], size = 2) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(), limits = c(0.4, 0.75)) +
    ggplot2::labs(title = "B. Delay-adjusted CFR by assumed lag",
                  x = "Lag from notification to death (days)", y = NULL) +
    theme_bvd()
  patchwork::wrap_plots(p1, p2) +
    patchwork::plot_annotation(
      title = "How much does the 2 December CFR depend on assumptions?",
      caption = who_caption, theme = theme_bvd())
}

#' Figure 7: cumulative incidence of death and recovery in a synthetic cohort
#' @param d Output of [simulate_cohort()].
#' @param horizon Maximum days shown.
#' @export
plot_cumulative_incidence <- function(d, horizon = 60) {
  # same AJ fit as the estimator but read off every day for the curve
  ev <- factor(d$event, levels = 0:2, labels = c("censored", "death", "recovery"))
  fit <- survival::survfit(survival::Surv(d$time, ev) ~ 1)
  s <- summary(fit, times = seq(0, horizon, by = 1), extend = TRUE)
  cur <- tibble::tibble(
    day = rep(s$time, 2),
    outcome = rep(c("Death", "Recovery"), each = length(s$time)),
    cif = c(s$pstate[, fit$states == "death"], s$pstate[, fit$states == "recovery"])
  )
  # dashed = true CFR (only know it bc it's fake). death curve should flatten near it
  truth <- mean(d$true_death)
  est_end <- cur$cif[cur$outcome == "Death" & cur$day == max(cur$day)]
  ggplot2::ggplot(cur, ggplot2::aes(.data$day, .data$cif, colour = .data$outcome)) +
    ggplot2::geom_step(linewidth = 1) +
    ggplot2::geom_hline(yintercept = truth, linetype = "dashed", colour = pal[["ink2"]]) +
    ggplot2::annotate("text", x = horizon, y = truth, label = paste0("True CFR ", scales::percent(truth, 0.1)),
                      hjust = 1, vjust = -0.6, size = 3.2, colour = pal[["ink2"]]) +
    ggplot2::scale_colour_manual(values = c(Death = pal[["blue"]], Recovery = pal[["aqua"]])) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
    ggplot2::annotate("text", x = 32, y = est_end - 0.17, size = 3.3, colour = pal[["blue"]], hjust = 0,
                      label = sprintf("death curve levels off at %s\n= the estimated CFR", scales::percent(est_end, 0.1))) +
    ggplot2::labs(title = "Following patients over time recovers the true death rate",
                  subtitle = "One simulated cohort. Patients without an outcome yet count only for the days we saw them",
                  x = "Days since notification", y = "Cumulative incidence", caption = sim_caption) +
    theme_bvd()
}

#' Save a ggplot/patchwork figure
#' @param plot Plot object.
#' @param file Output path (PNG).
#' @param width,height Inches.
#' @return The file path (for targets' `format = "file"`).
#' @export
save_figure <- function(plot, file, width = 8, height = 5) {
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  # return the path so targets can track the file
  ggplot2::ggsave(file, plot, width = width, height = height, dpi = 200, bg = "white")
  file
}

#' Figure 8: health workers vs everyone
#' @param comp Output of [compare_hcw_overall()].
#' @export
plot_hcw_comparison <- function(comp) {
  # long format - one row per group x CFR type
  d <- comp |>
    tidyr::pivot_longer(c("crude_cfr", "resolved_cfr"), names_to = "type", values_to = "cfr") |>
    dplyr::filter(!is.na(.data$cfr)) |>
    dplyr::mutate(type = ifelse(.data$type == "crude_cfr", "Crude (D / C)", "Resolved (D / (D + R))"))
  ggplot2::ggplot(d, ggplot2::aes(.data$data_as_of, .data$cfr, colour = .data$group)) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_point(size = 2.2) +
    ggplot2::facet_wrap(~type, labeller = ggplot2::as_labeller(c("Crude (D / C)" = "Crude: deaths / all cases",
                                                                 "Resolved (D / (D + R))" = "Resolved: deaths / known outcomes"))) +
    ggplot2::scale_colour_manual(values = c("Health workers" = pal[["orange"]],
                                            "All confirmed cases" = pal[["blue"]])) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
    ggplot2::scale_x_date(date_labels = "%d %b") +
    ggplot2::labs(title = "Health workers were less likely to die than other patients",
                  subtitle = "Same gap on both definitions. WHO stopped reporting health-worker outcomes after mid-August",
                  x = NULL, y = "Case fatality ratio", caption = who_caption) +
    theme_bvd()
}

#' Figure 9: crude CFR by province
#' @param prov Output of [province_metrics()].
#' @export
plot_province_cfr <- function(prov) {
  # biggest 4 provinces only - the rest have too few cases to say much
  ggplot2::ggplot(prov, ggplot2::aes(.data$data_as_of, .data$crude_cfr, colour = .data$province)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$cfr_lo, ymax = .data$cfr_hi, fill = .data$province),
                         alpha = 0.15, colour = NA) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_point(size = 2.2) +
    ggplot2::scale_colour_manual(values = unname(pal[c("blue", "orange", "aqua", "yellow")]),
                                 aesthetics = c("colour", "fill")) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(), limits = c(0, 0.8)) +
    ggplot2::scale_x_date(date_labels = "%d %b") +
    ggplot2::labs(title = "Crude CFR by province",
                  subtitle = "Shaded: 95% Wilson CI. WHO gives no recoveries by province",
                  x = NULL, y = "Crude CFR (deaths / cases)", caption = who_caption) +
    theme_bvd()
}

# heatmaps ------------------------------------------------------------------

#' Heatmap: simulation bias, estimator x scenario
#'
#' Same numbers as the dot plot but way easier to scan. Diverging colours:
#' blue = too low, orange = too high, grey = about right.
#' @param mc_summary Output of [summarise_monte_carlo()].
#' @export
plot_bias_heatmap <- function(mc_summary) {
  d <- mc_summary |>
    dplyr::mutate(
      scenario = paste0(c(none = "Nobody\nlost", MCAR = "Lost at\nrandom", MAR = "Lost more\nin N-Kivu",
                          MNAR = "Survivors\nlost more")[.data$mechanism],
                        "\n", format(.data$analysis_date, "%d %b")),
      estimator = factor(plain_estimator[.data$estimator], rev(plain_estimator)),
      lab = sprintf("%+.0f", 100 * .data$bias),
      cov = scales::percent(.data$coverage, 1)
    )
  ord <- unique(d$scenario[order(match(d$mechanism, c("none", "MCAR", "MAR", "MNAR")), d$analysis_date)])
  d$scenario <- factor(d$scenario, ord)
  ggplot2::ggplot(d, ggplot2::aes(.data$scenario, .data$estimator, fill = 100 * .data$bias)) +
    ggplot2::geom_tile(colour = "white", linewidth = 1.5) +
    ggplot2::geom_text(ggplot2::aes(label = .data$lab), size = 4.2, fontface = "bold",
                       colour = ifelse(abs(d$bias) > 0.1, "white", pal[["ink"]])) +
    ggplot2::geom_text(ggplot2::aes(label = paste("cov", .data$cov)), size = 2.8, vjust = 2.6,
                       colour = ifelse(abs(d$bias) > 0.1, "white", pal[["ink2"]])) +
    ggplot2::scale_fill_gradient2(low = "#1757ac", mid = "#f2f2f2", high = "#d4521a", midpoint = 0,
                                  limits = c(-25, 25), oob = scales::squish, name = "Bias (pts)") +
    ggplot2::labs(title = "Only survival analysis stays close to the true death rate",
                  subtitle = "Simulation, true CFR = 50%. Big number = points off (0 = spot on). Blue = too low, orange = too high.\n'cov' = how often the 95% CI contained the truth (should be ~95%).\nColumns: who gets lost to follow-up + analysis date",
                  x = NULL, y = NULL, caption = sim_caption) +
    theme_bvd() + ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "right")
}

#' Two-way sensitivity: what if in-care and unaccounted patients die at different rates?
#'
#' Splits the unresolved cases (only possible for the report that gives "in care")
#' into still-in-care and unaccounted, and sweeps death rates for each.
#' @param latest One row of [compute_outcome_metrics()] w/ in_care.
#' @param step Grid step.
#' @export
sensitivity_grid <- function(latest, step = 0.1) {
  stopifnot(!is.na(latest$in_care))
  g <- tidyr::expand_grid(p_care = seq(0, 1, step), p_unacc = seq(0, 1, step))
  g$cfr <- (latest$confirmed_deaths + g$p_care * latest$in_care + g$p_unacc * latest$unaccounted) /
    latest$confirmed_cases
  g
}

#' Heatmap for [sensitivity_grid()]
#' @param grid Output of [sensitivity_grid()].
#' @param latest Same row passed to [sensitivity_grid()].
#' @param care_range Plausible death rate among in-care patients (from care_cfr()), drawn as a band.
#' @export
plot_sensitivity_heatmap <- function(grid, latest, care_range = NULL) {
  p <- ggplot2::ggplot(grid, ggplot2::aes(.data$p_unacc, .data$p_care, fill = .data$cfr)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = scales::percent(.data$cfr, 1)), size = 2.8,
                       colour = ifelse(grid$cfr > 0.6, "white", pal[["ink"]])) +
    ggplot2::scale_fill_gradient(low = "#e3eefc", high = "#0e3d7e", labels = scales::label_percent(),
                                 name = "Final CFR") +
    ggplot2::scale_x_continuous(labels = scales::label_percent(), breaks = seq(0, 1, 0.2), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(), breaks = seq(0, 1, 0.2), expand = c(0, 0)) +
    ggplot2::labs(
      title = sprintf("The final death rate hinges on %s untracked patients", scales::comma(latest$unaccounted)),
      subtitle = sprintf("Final CFR if X%% of the %s unaccounted-for and Y%% of the %s still in care end up dying (WHO, %s).\nMoving right changes the answer more than moving up",
                         scales::comma(latest$unaccounted), scales::comma(latest$in_care), format(latest$data_as_of, "%d %b")),
      x = "% of unaccounted patients who die", y = "% of in-care patients who die", caption = who_caption) +
    theme_bvd() + ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "right")
  if (!is.null(care_range)) {
    # band = plausible in-care death rate from the INSP community-death split
    p <- p + ggplot2::annotate("rect", xmin = -0.05, xmax = 1.05, ymin = care_range[1], ymax = care_range[2],
                               fill = NA, colour = pal[["orange"]], linewidth = 1.2) +
      ggplot2::labs(caption = paste0("Orange box = likely death rate among patients in care (",
                                     scales::percent(care_range[1], 1), "-", scales::percent(care_range[2], 1),
                                     "), from INSP data. Source: WHO DON, INSP."))
  }
  p
}

#' Heatmap: crude CFR by province over time
#' @param prov Output of [province_metrics()].
#' @export
plot_province_heatmap <- function(prov) {
  d <- dplyr::mutate(prov,
    province = stats::reorder(.data$province, .data$crude_cfr),
    lab = sprintf("%s\n(n=%s)", scales::percent(.data$crude_cfr, 1), scales::comma(.data$confirmed_cases)),
    date = factor(format(.data$data_as_of, "%d %b"), unique(format(sort(.data$data_as_of), "%d %b"))))
  ggplot2::ggplot(d, ggplot2::aes(.data$date, .data$province, fill = .data$crude_cfr)) +
    ggplot2::geom_tile(colour = "white", linewidth = 1.5) +
    ggplot2::geom_text(ggplot2::aes(label = .data$lab), size = 3,
                       colour = ifelse(d$crude_cfr > 0.45, "white", pal[["ink"]])) +
    ggplot2::scale_fill_gradient(low = "#e3eefc", high = "#0e3d7e", labels = scales::label_percent(),
                                 limits = c(0.25, 0.6), name = "Crude CFR") +
    ggplot2::labs(title = "Nord-Kivu's death rate stayed about 10 points above Ituri's",
                  subtitle = "Crude CFR (deaths / cases) by province and WHO report. Tshopo has few cases, so treat it loosely",
                  x = "WHO report date", y = NULL, caption = who_caption) +
    theme_bvd() + ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "right")
}

#' Heatmap: do the simulation conclusions survive different assumptions?
#'
#' Bias for each estimator across loss rates (y) and recovery reporting delays
#' (x), separately for random vs outcome-dependent loss.
#' @param sens_summary Output of [summarise_parameter_sensitivity()].
#' @export
plot_parameter_sensitivity <- function(sens_summary) {
  # one panel per method x who gets lost. +/- number = points off the truth
  d <- sens_summary |>
    dplyr::mutate(
      estimator = factor(plain_estimator[.data$estimator], plain_estimator),
      mechanism = factor(c(MCAR = "Lost at random", MNAR = "Survivors lost more")[.data$mechanism],
                         c("Lost at random", "Survivors lost more")),
      x = factor(paste0(.data$delay_recovery, "d")), y = factor(scales::percent(.data$p_lost, 1)),
      lab = sprintf("%+.0f", 100 * .data$bias)
    )
  # white text on the dark tiles or you can't read it
  ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$y, fill = 100 * .data$bias)) +
    ggplot2::geom_tile(colour = "white", linewidth = 1) +
    ggplot2::geom_text(ggplot2::aes(label = .data$lab), size = 3.3,
                       colour = ifelse(abs(d$bias) > 0.1, "white", pal[["ink"]])) +
    ggplot2::facet_grid(mechanism ~ estimator, labeller = ggplot2::label_wrap_gen(18)) +
    ggplot2::scale_fill_gradient2(low = "#1757ac", mid = "#f2f2f2", high = "#d4521a", midpoint = 0,
                                  limits = c(-25, 25), oob = scales::squish, name = "Bias (pts)") +
    ggplot2::labs(title = "The ranking of methods holds when the simulation's assumptions change",
                  subtitle = "Bias (points) on 2 Dec. x = delay before a recovery shows up in reports; y = share of patients lost to follow-up",
                  x = "Recovery reporting delay (mean days)", y = "Loss to follow-up", caption = sim_caption) +
    theme_bvd() + ggplot2::theme(panel.grid = ggplot2::element_blank(), legend.position = "right")
}
