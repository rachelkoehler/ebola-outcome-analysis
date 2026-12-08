# runs the whole analysis WITHOUT targets (same functions, same outputs)
# from the repo root:  source("scripts/run_all.R")
# the two simulation runs are slow, so saved results are reused if present
# (delete data/processed/synthetic/*.rds to force a rerun)
pkgload::load_all(quiet = TRUE)
fig <- function(plot, name, ...) save_figure(plot, figure_path(name), ...)

# observational
snapshots <- read_who_snapshots()
print(validate_snapshots(snapshots, strict = TRUE))
metrics <- compute_outcome_metrics(snapshots)
latest <- dplyr::slice_max(metrics, data_as_of, n = 1)
insp <- read_insp_sitreps()
stopifnot(all(with(insp_reconcile(insp), cases_ok & deaths_ok & recoveries_ok)))
ps <- pooled_community_share(insp)
cc <- care_cfr(latest$confirmed_deaths, latest$recoveries, c(ps$max, ps$pooled, ps$min))
hcw <- hcw_metrics(read_who_health_workers())
prov <- province_metrics(read_who_provinces())
grid <- sensitivity_grid(latest)

write_processed(metrics, "observational", "who_outcome_metrics.csv")
write_processed(insp_metrics(insp), "observational", "insp_metrics.csv")
write_processed(prov, "observational", "province_metrics.csv")
write_processed(hcw, "observational", "health_worker_metrics.csv")
write_processed(grid, "observational", "cfr_sensitivity_grid.csv")

fig(plot_outcome_composition(metrics), "obs_01_outcome_composition.png")
fig(plot_completeness(metrics), "obs_02_completeness.png", width = 9)
fig(plot_cfr_definitions(metrics, lagged_cfr(snapshots, 10)), "obs_03_cfr_definitions.png")
fig(plot_missingness(snapshot_missingness(snapshots)), "obs_04_missingness.png", width = 9, height = 3.5)
fig(plot_sensitivity_heatmap(grid, latest, cc$cfr_in_care[c(1, 3)]), "obs_05_sensitivity_heatmap.png", width = 9.5, height = 7)
fig(plot_community_deaths(insp), "obs_06_community_deaths.png", width = 9)
fig(plot_insp_tracking(insp_metrics(insp)), "obs_07_insp_tracking.png", width = 9)
fig(plot_hcw_comparison(compare_hcw_overall(hcw, metrics)), "obs_08_health_workers.png")
fig(plot_province_heatmap(prov), "obs_09_province_heatmap.png", width = 9, height = 4.5)

# synthetic
mc_path <- processed_path("synthetic", "simulation_results.rds")
if (!file.exists(mc_path)) {
  saveRDS(run_monte_carlo(default_scenarios(), n_reps = 200, n = 1500, snapshots = snapshots, m = 5, seed = 2026), mc_path)
}
mc_sum <- summarise_monte_carlo(readRDS(mc_path))
write_processed(mc_sum, "synthetic", "simulation_summary.csv")

ps_path <- processed_path("synthetic", "parameter_sensitivity_results.rds")
if (!file.exists(ps_path)) saveRDS(run_parameter_sensitivity(snapshots = snapshots), ps_path)
ps_sum <- summarise_parameter_sensitivity(readRDS(ps_path))
write_processed(ps_sum, "synthetic", "parameter_sensitivity_summary.csv")

fig(plot_cumulative_incidence(simulate_cohort(5000, as.Date("2026-12-02"), snapshots, missing_mechanism = "MCAR", seed = 42)),
    "sim_01_cumulative_incidence.png")
fig(plot_bias_heatmap(mc_sum), "sim_02_bias_heatmap.png", width = 10, height = 5.2)
fig(plot_parameter_sensitivity(ps_sum), "sim_03_parameter_sensitivity.png", width = 10, height = 5.5)

# website: manuscript, supplement, docs, training
if (requireNamespace("quarto", quietly = TRUE)) quarto::quarto_render(".", as_job = FALSE)
