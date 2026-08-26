analysis_route <- "IV"
structural_model <- "2CMT"
analysis_parameter <- "CL"
eta_parameter <- "ETA_CL"

candidate_covariates <- c(
  "WT",
  "CRCL",
  "AGE",
  "ALB",
  "SEX"
)

priority_correlated_covariates <- c(
  "WT",
  "CRCL",
  "AGE"
)

bootstrap_seed <- 20260723
correlation_bootstrap_replicates <- 2000L

run_full_model_bootstrap <- FALSE
full_model_bootstrap_replicates <- 200L

run_additional_scenarios <- FALSE

results_directory <- file.path(
  "Covariate_Stability_Workflow",
  "IV",
  "Results"
)
