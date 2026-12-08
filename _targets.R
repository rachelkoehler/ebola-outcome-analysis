# the pipeline. tar_make() runs it, only reruns what changed
#   targets::tar_make()        run it
#   targets::tar_visnetwork()  see the dependency graph
#   targets::tar_read(metrics) pull any result into your session
#
# layout:
#   data/raw/                       hand-extracted observations (each row cites its source)
#   data/processed/observational/   tables derived from real data
#   data/processed/synthetic/       simulation output - never mixed with the real stuff
#   figures/obs_*.png               figures from real data
#   figures/sim_*.png               figures from simulated data
library(targets)
library(tarchetypes)

tar_option_set(packages = c("dplyr", "ggplot2"))
suppressMessages(pkgload::load_all(".", quiet = TRUE))

fig <- function(plot, name, ...) save_figure(plot, figure_path(name), ...)

list(
  # ---- raw data (format = "file": edit a csv and everything downstream reruns) ----
  tar_target(snapshot_file, raw_path("who_bvd_drc_snapshots.csv"), format = "file"),
  tar_target(hcw_file, raw_path("who_bvd_drc_health_workers.csv"), format = "file"),
  tar_target(prov_file, raw_path("who_bvd_drc_provinces.csv"), format = "file"),
  tar_target(insp_file, raw_path("insp_drc_sitreps.csv"), format = "file"),

  tar_target(snapshots, read_who_snapshots(snapshot_file)),
  tar_target(validation, validate_snapshots(snapshots, strict = TRUE)), # stops here if data's bad
  tar_target(missingness, snapshot_missingness(snapshots)),
  tar_target(insp, read_insp_sitreps(insp_file)),
  tar_target(insp_check, {
    rc <- insp_reconcile(insp)
    stopifnot(all(rc$cases_ok & rc$deaths_ok & rc$recoveries_ok)) # consecutive reports must add up
    rc
  }),

  # ---- observational analysis ----
  tar_target(metrics, compute_outcome_metrics(snapshots)),
  tar_target(latest, dplyr::slice_max(metrics, data_as_of, n = 1)),
  tar_target(lagged_10, lagged_cfr(snapshots, 10)),
  tar_target(lag_sens, dplyr::filter(lagged_cfr(snapshots, 0:21), report_id == latest$report_id)),
  tar_target(sens_grid, sensitivity_grid(latest)),
  tar_target(insp_m, insp_metrics(insp)),
  tar_target(community_share, pooled_community_share(insp)),
  tar_target(cfr_care, care_cfr(latest$confirmed_deaths, latest$recoveries,
                                c(community_share$max, community_share$pooled, community_share$min))),
  tar_target(hcw, hcw_metrics(read_who_health_workers(hcw_file))),
  tar_target(hcw_cmp, compare_hcw_overall(hcw, metrics)),
  tar_target(prov, province_metrics(read_who_provinces(prov_file))),

  # processed observational tables
  tar_target(out_metrics, write_processed(metrics, "observational", "who_outcome_metrics.csv"), format = "file"),
  tar_target(out_insp, write_processed(insp_m, "observational", "insp_metrics.csv"), format = "file"),
  tar_target(out_prov, write_processed(prov, "observational", "province_metrics.csv"), format = "file"),
  tar_target(out_hcw, write_processed(hcw, "observational", "health_worker_metrics.csv"), format = "file"),
  tar_target(out_grid, write_processed(sens_grid, "observational", "cfr_sensitivity_grid.csv"), format = "file"),

  # ---- simulation (synthetic) ----
  tar_target(scenarios, default_scenarios()),
  # slow (~2-10 min). cached, only reruns if sim code changes
  tar_target(mc_results, run_monte_carlo(scenarios, n_reps = 200, n = 1500,
                                         snapshots = snapshots, m = 5, seed = 2026)),
  tar_target(mc_summary, summarise_monte_carlo(mc_results)),
  tar_target(param_sens, run_parameter_sensitivity(snapshots = snapshots)),
  tar_target(param_sens_summary, summarise_parameter_sensitivity(param_sens)),
  tar_target(example_cohort, simulate_cohort(5000, as.Date("2026-12-02"), snapshots,
                                             missing_mechanism = "MCAR", seed = 42)),
  tar_target(out_mc, {
    saveRDS(mc_results, processed_path("synthetic", "simulation_results.rds"))
    processed_path("synthetic", "simulation_results.rds")
  }, format = "file"),
  tar_target(out_mc_summary, write_processed(mc_summary, "synthetic", "simulation_summary.csv"), format = "file"),
  tar_target(out_param, {
    saveRDS(param_sens, processed_path("synthetic", "parameter_sensitivity_results.rds"))
    write_processed(param_sens_summary, "synthetic", "parameter_sensitivity_summary.csv")
  }, format = "file"),

  # ---- figures: obs_ = real data, sim_ = simulated ----
  tar_target(f1, fig(plot_outcome_composition(metrics), "obs_01_outcome_composition.png"), format = "file"),
  tar_target(f2, fig(plot_completeness(metrics), "obs_02_completeness.png", width = 9), format = "file"),
  tar_target(f3, fig(plot_cfr_definitions(metrics, lagged_10), "obs_03_cfr_definitions.png"), format = "file"),
  tar_target(f4, fig(plot_missingness(missingness), "obs_04_missingness.png", width = 9, height = 3.5), format = "file"),
  tar_target(f5, fig(plot_sensitivity_heatmap(sens_grid, latest, cfr_care$cfr_in_care[c(1, 3)]),
                     "obs_05_sensitivity_heatmap.png", width = 9.5, height = 7), format = "file"),
  tar_target(f6, fig(plot_community_deaths(insp), "obs_06_community_deaths.png", width = 9), format = "file"),
  tar_target(f7, fig(plot_insp_tracking(insp_m), "obs_07_insp_tracking.png", width = 9), format = "file"),
  tar_target(f8, fig(plot_hcw_comparison(hcw_cmp), "obs_08_health_workers.png"), format = "file"),
  tar_target(f9, fig(plot_province_heatmap(prov), "obs_09_province_heatmap.png", width = 9, height = 4.5), format = "file"),
  tar_target(s1, fig(plot_cumulative_incidence(example_cohort), "sim_01_cumulative_incidence.png"), format = "file"),
  tar_target(s2, fig(plot_bias_heatmap(mc_summary), "sim_02_bias_heatmap.png", width = 10, height = 5.2), format = "file"),
  tar_target(s3, fig(plot_parameter_sensitivity(param_sens_summary), "sim_03_parameter_sensitivity.png",
                     width = 10, height = 5.5), format = "file"),

  # ---- website (manuscript, supplement, docs, training) ----
  # renders after the processed files exist (it reads them, doesn't recompute)
  tar_target(site_inputs, c(out_mc, out_mc_summary, out_param, out_metrics, out_insp, out_grid)),
  tar_target(site, {
    site_inputs
    quarto::quarto_render(".", as_job = FALSE)
    "_site/index.html"
  }, format = "file")
)
