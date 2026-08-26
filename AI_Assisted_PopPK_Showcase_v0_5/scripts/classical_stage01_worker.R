args <- commandArgs(
  trailingOnly = TRUE
)

if (length(args) != 2) {
  stop(
    paste(
      "Usage: classical_stage01_worker.R",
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

cat("\n========================================\n")
cat("CLASSICAL POPPK STAGE 01 WORKER\n")
cat("========================================\n")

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
  "Rows:",
  nrow(request$data),
  "\n"
)

cat("\nStarting Stage 01 FOCEI...\n\n")

result <- .cp_run_stage01(
  data = request$data,
  mapping = request$mapping,
  app_root = request$app_root,
  project_name = request$project_name,
  dataset_name = request$dataset_name
)

# The full fit is already saved as RDS by .cp_run_stage01().
# Do not duplicate the large fit object in the worker result.
result$fit <- NULL
result$model_data <- NULL

saveRDS(
  result,
  result_path
)

cat("\n========================================\n")
cat("STAGE 01 WORKER COMPLETE\n")
cat("========================================\n")

cat(
  "Fit artifact:",
  result$fit_path,
  "\n"
)

cat(
  "Output directory:",
  result$output_dir,
  "\n"
)
