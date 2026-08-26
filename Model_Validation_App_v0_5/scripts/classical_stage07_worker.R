args <- commandArgs(
  trailingOnly = TRUE
)

if (length(args) != 2) {
  stop(
    "Usage: classical_stage07_worker.R <request.rds> <result.rds>"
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
  request$stage07_backend_path
)

cat("\n")
cat("============================================================\n")
cat("CLASSICAL POPPK STAGE 07 WORKER\n")
cat("CONTROLLED SCM\n")
cat("============================================================\n")

cat("Project:", request$project_name, "\n")
cat("Dataset:", request$dataset_name, "\n")
cat("Forward p-value:", request$forward_p, "\n")
cat("Theta absolute limit:", request$theta_limit, "\n")

result <- .cp_run_stage07(
  app_root = request$app_root,
  project_name = request$project_name,
  dataset_name = request$dataset_name,
  forward_p = request$forward_p,
  theta_limit = request$theta_limit,
  candidate_ids = request$candidate_ids
)

saveRDS(
  result,
  result_path
)

cat("\n")
cat("============================================================\n")
cat("STAGE 07 WORKER COMPLETE\n")
cat("============================================================\n")

cat("Candidates tested:", result$n_candidates, "\n")
cat("Successful fits:", result$n_success, "\n")
cat("Valid fits:", result$n_valid, "\n")
cat("Forward candidates:", result$n_forward, "\n")
cat("Formal full screen:", result$formal_full_screen, "\n")
cat("SCM status:", result$overall_status, "\n")
cat("Output:", result$output_dir, "\n")
