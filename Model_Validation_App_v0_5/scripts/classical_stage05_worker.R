args <- commandArgs(
  trailingOnly = TRUE
)

if (length(args) != 2) {
  stop(
    paste(
      "Usage: classical_stage05_worker.R",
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
  request$stage05_backend_path
)

cat("\n")
cat("============================================================\n")
cat("CLASSICAL POPPK STAGE 05 WORKER\n")
cat("ETA / SHRINKAGE / AI HANDOFF\n")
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
  "Shrinkage caution threshold:",
  request$shrinkage_caution,
  "%\n"
)

cat(
  "Shrinkage review threshold:",
  request$shrinkage_review,
  "%\n"
)

result <- .cp_run_stage05(

  app_root =
    request$app_root,

  project_name =
    request$project_name,

  dataset_name =
    request$dataset_name,

  shrinkage_caution =
    request$shrinkage_caution,

  shrinkage_review =
    request$shrinkage_review
)

saveRDS(
  result,
  result_path
)

cat("\n")
cat("============================================================\n")
cat("STAGE 05 WORKER COMPLETE\n")
cat("============================================================\n")

cat(
  "Selected model:",
  result$selected_candidate,
  "\n"
)

cat(
  "ETA subjects:",
  nrow(result$eta),
  "\n"
)

cat(
  "ETA targets:",
  ncol(result$eta) - 1L,
  "\n"
)

cat(
  "AI dataset dimensions:",
  paste(
    dim(result$ai_dataset),
    collapse = " x "
  ),
  "\n"
)

cat(
  "Overall:",
  result$overall_status,
  "\n"
)

cat(
  "AI handoff:",
  if (isTRUE(result$ai_pass)) "PASS" else "REVIEW",
  "\n"
)

cat(
  "AI dataset:",
  result$ai_dataset_path,
  "\n"
)

cat(
  "Output directory:",
  result$output_dir,
  "\n"
)
