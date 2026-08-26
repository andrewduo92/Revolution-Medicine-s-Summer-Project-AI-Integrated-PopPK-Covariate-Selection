args <- commandArgs(
  trailingOnly = TRUE
)

if (length(args) != 2) {
  stop(
    paste(
      "Usage: classical_stage03_worker.R",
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
  request$stage02_backend_path
)

source(
  request$stage03_backend_path
)

cat("\n")
cat("============================================================\n")
cat("CLASSICAL POPPK STAGE 03 WORKER\n")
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
  "Bootstrap replicates:",
  request$n_bootstrap,
  "\n"
)

cat(
  "Seed:",
  request$seed,
  "\n"
)

result <- .cp_run_stage03(

  data =
    request$data,

  mapping =
    request$mapping,

  app_root =
    request$app_root,

  project_name =
    request$project_name,

  dataset_name =
    request$dataset_name,

  n_bootstrap =
    request$n_bootstrap,

  seed =
    request$seed
)

saveRDS(
  result,
  result_path
)

cat("\n")
cat("============================================================\n")
cat("STAGE 03 WORKER COMPLETE\n")
cat("============================================================\n")

cat(
  "Selected model:",
  result$selected_candidate,
  "\n"
)

cat(
  "Bootstrap success:",
  result$success_summary$percent_successful[1],
  "%\n"
)

cat(
  "Overall assessment:",
  if (result$overall_pass) "PASS" else "REVIEW",
  "\n"
)

cat(
  "Output directory:",
  result$output_dir,
  "\n"
)
