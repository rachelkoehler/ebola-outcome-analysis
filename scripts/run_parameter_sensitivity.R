# simulation sensitivity grid (~10 min). saves to data/processed/synthetic/
pkgload::load_all(quiet = TRUE)
sens <- run_parameter_sensitivity()
saveRDS(sens, processed_path("synthetic", "parameter_sensitivity_results.rds"))
write_processed(summarise_parameter_sensitivity(sens), "synthetic", "parameter_sensitivity_summary.csv")
print(summarise_parameter_sensitivity(sens), n = Inf)
