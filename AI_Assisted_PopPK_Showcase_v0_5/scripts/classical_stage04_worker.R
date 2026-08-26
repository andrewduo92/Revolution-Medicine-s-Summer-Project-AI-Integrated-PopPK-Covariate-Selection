args <- commandArgs(
  trailingOnly = TRUE
)

if (length(args) != 2) {
  stop(
    paste(
      "Usage: classical_stage04_worker.R",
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
  request$stage04_backend_path
)

cat("\n")
cat("============================================================\n")
cat("CLASSICAL POPPK STAGE 04 WORKER\n")
cat("MODEL DIAGNOSTICS — GOF / VPC\n")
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
  "VPC replicates:",
  request$n_vpc,
  "\n"
)

cat(
  "Seed:",
  request$seed,
  "\n"
)

result <- .cp_run_stage04(

  app_root =
    request$app_root,

  project_name =
    request$project_name,

  dataset_name =
    request$dataset_name,

  n_vpc =
    request$n_vpc,

  seed =
    request$seed
)

saveRDS(
  result,
  result_path
)

cat("\n")
cat("============================================================\n")
cat("STAGE 04 WORKER COMPLETE\n")
cat("============================================================\n")

cat(
  "Selected model:",
  result$selected_candidate,
  "\n"
)

cat(
  "GOF:",
  if (result$gof$pass) "PASS" else "REVIEW",
  "\n"
)

cat(
  "VPC:",
  if (result$vpc$pass) "PASS" else "REVIEW",
  "\n"
)

cat(
  "Overall:",
  if (result$overall_pass) "PASS" else "REVIEW",
  "\n"
)

cat(
  "Output directory:",
  result$output_dir,
  "\n"
)
