args <- commandArgs(
  trailingOnly = TRUE
)

if (length(args) != 2) {
  stop(
    paste(
      "Usage: classical_stage02_worker.R",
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
  request$backend_path
)

cat("\n")
cat("============================================================\n")
cat("CLASSICAL POPPK STAGE 02 WORKER\n")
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
  "IIV candidates:",
  paste(
    request$iiv_structures,
    collapse = ", "
  ),
  "\n"
)

cat(
  "RUV candidates:",
  paste(
    request$ruv_structures,
    collapse = ", "
  ),
  "\n"
)

cat(
  "Initial ETA SD:",
  request$eta_sd,
  "\n"
)

cat(
  "Initial proportional SD:",
  request$prop_sd,
  "\n"
)

cat(
  "Initial additive SD:",
  request$add_sd,
  "\n"
)

result <- .cp_run_stage02(
  data = request$data,
  mapping = request$mapping,
  app_root = request$app_root,
  project_name = request$project_name,
  dataset_name = request$dataset_name,
  iiv_structures = request$iiv_structures,
  ruv_structures = request$ruv_structures,
  eta_sd = request$eta_sd,
  prop_sd = request$prop_sd,
  add_sd = request$add_sd,
  model_setup_path = request$model_setup_path
)

saveRDS(
  result,
  result_path
)

cat("\n")
cat("============================================================\n")
cat("STAGE 02 WORKER COMPLETE\n")
cat("============================================================\n")

cat(
  "Candidate count:",
  result$candidate_count,
  "\n"
)

cat(
  "Selected candidate:",
  result$selected$candidate_id[1],
  "\n"
)

cat(
  "Selected BIC:",
  result$selected$BIC[1],
  "\n"
)

cat(
  "Selected fit:",
  result$selected_fit_path,
  "\n"
)

cat(
  "Output directory:",
  result$output_dir,
  "\n"
)
