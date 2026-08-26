args <- commandArgs(
  trailingOnly = TRUE
)

if (length(args) != 2) {
  stop(
    paste(
      "Usage: classical_stage06_worker.R",
      "<request.rds> <result.rds>"
    )
  )
}

request_path <- args[[1]]
result_path <- args[[2]]

request <- readRDS(
  request_path
)

source(
  request$module_path
)

source(
  request$stage06_backend_path
)

cat("\n")
cat("============================================================\n")
cat("CLASSICAL POPPK STAGE 06 WORKER\n")
cat("NPDE QUALIFICATION\n")
cat("============================================================\n")

cat(
  "Project:",
  request$project_name,
  "\n"
)

cat(
  "Dataset:",
  request$dataset_name,
  "\n"
)

cat(
  "NPDE simulations:",
  request$n_sim,
  "\n"
)

cat(
  "Seed:",
  request$seed,
  "\n"
)

result <- .cp_run_stage06(
  app_root =
    request$app_root,
  project_name =
    request$project_name,
  dataset_name =
    request$dataset_name,
  n_sim =
    request$n_sim,
  seed =
    request$seed
)

saveRDS(
  result,
  result_path
)

cat("\n")
cat("============================================================\n")
cat("STAGE 06 WORKER COMPLETE\n")
cat("============================================================\n")

cat(
  "Selected model:",
  result$selected_candidate,
  "\n"
)

cat(
  "Simulations:",
  result$n_sim,
  "\n"
)

cat(
  "Observations:",
  result$data_summary$n_observation_records,
  "\n"
)

cat(
  "Diagnostic review flags:",
  result$n_flags,
  "\n"
)

cat(
  "NPDE qualification:",
  result$overall_status,
  "\n"
)

cat(
  "Output directory:",
  result$output_dir,
  "\n"
)
