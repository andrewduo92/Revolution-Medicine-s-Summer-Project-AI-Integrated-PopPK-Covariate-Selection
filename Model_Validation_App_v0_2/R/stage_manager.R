stage_dir <- function(project_root, stage_id) {
  file.path(project_root, "results", stage_id)
}

safe_numeric_summary <- function(x) {
  x_num <- suppressWarnings(as.numeric(x))
  if (all(is.na(x_num))) {
    return(c(min = NA_real_, median = NA_real_, max = NA_real_))
  }
  c(
    min = suppressWarnings(min(x_num, na.rm = TRUE)),
    median = suppressWarnings(stats::median(x_num, na.rm = TRUE)),
    max = suppressWarnings(max(x_num, na.rm = TRUE))
  )
}

run_smoke_stage <- function(project_root, config_path) {
  cfg <- yaml::read_yaml(config_path)
  dat <- utils::read.csv(cfg$input$dataset_file, check.names = FALSE)

  id_col <- cfg$mapping$id
  time_col <- cfg$mapping$time
  dv_col <- cfg$mapping$dv
  amt_col <- cfg$mapping$amt %||% ""
  evid_col <- cfg$mapping$evid %||% ""

  needed <- c(id_col, time_col, dv_col)
  missing_cols <- setdiff(needed, names(dat))
  if (length(missing_cols)) {
    stop("Mapped columns missing from dataset: ", paste(missing_cols, collapse = ", "))
  }

  out_dir <- stage_dir(project_root, "00_Smoke_Test")
  table_dir <- file.path(out_dir, "Tables")
  report_dir <- file.path(out_dir, "Reports")
  artifact_dir <- file.path(out_dir, "Artifacts")
  invisible(lapply(c(out_dir, table_dir, report_dir, artifact_dir), dir.create,
                   recursive = TRUE, showWarnings = FALSE))

  time_stats <- safe_numeric_summary(dat[[time_col]])
  dv_stats <- safe_numeric_summary(dat[[dv_col]])

  summary_df <- data.frame(
    metric = c(
      "scenario", "n_rows", "n_columns", "n_subjects",
      "missing_dv", "time_min", "time_median", "time_max",
      "dv_min", "dv_median", "dv_max",
      "amt_column_mapped", "evid_column_mapped"
    ),
    value = c(
      cfg$scenario,
      nrow(dat),
      ncol(dat),
      length(unique(dat[[id_col]])),
      sum(is.na(dat[[dv_col]])),
      time_stats[["min"]], time_stats[["median"]], time_stats[["max"]],
      dv_stats[["min"]], dv_stats[["median"]], dv_stats[["max"]],
      nzchar(amt_col), nzchar(evid_col)
    ),
    stringsAsFactors = FALSE
  )

  dictionary_df <- data.frame(
    column = names(dat),
    class = vapply(dat, function(x) paste(class(x), collapse = "/"), character(1)),
    n_missing = vapply(dat, function(x) sum(is.na(x)), numeric(1)),
    n_unique = vapply(dat, function(x) length(unique(x)), numeric(1)),
    stringsAsFactors = FALSE
  )

  utils::write.csv(summary_df, file.path(table_dir, "stage_summary.csv"), row.names = FALSE)
  utils::write.csv(dictionary_df, file.path(table_dir, "data_dictionary.csv"), row.names = FALSE)

  report_lines <- c(
    "# Stage 00 - Connectivity Smoke Test",
    "",
    paste0("**Project:** ", cfg$project$name),
    paste0("**Scenario:** ", cfg$scenario),
    paste0("**Run time:** ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    "",
    "## Purpose",
    "Confirm that the R Shiny application can read the uploaded dataset, preserve project configuration, write standardized stage outputs, and create a review bundle.",
    "",
    "## Connectivity checks",
    paste0("- Dataset rows: ", nrow(dat)),
    paste0("- Dataset columns: ", ncol(dat)),
    paste0("- Unique subjects: ", length(unique(dat[[id_col]]))),
    paste0("- ID mapping: `", id_col, "`"),
    paste0("- TIME mapping: `", time_col, "`"),
    paste0("- DV mapping: `", dv_col, "`"),
    paste0("- AMT mapping: `", ifelse(nzchar(amt_col), amt_col, "not mapped"), "`"),
    paste0("- EVID mapping: `", ifelse(nzchar(evid_col), evid_col, "not mapped"), "`"),
    "",
    "## Stage assessment",
    "**COMPLETE** - This stage only tests application connectivity. It does not fit or validate a PopPK model.",
    "",
    "## Next step",
    "After this smoke test passes, replace Stage 00 with the first real validation stage while retaining the same output contract."
  )
  writeLines(report_lines, file.path(report_dir, "stage_report.md"))

  status <- list(
    stage = "00_Smoke_Test",
    status = "COMPLETE",
    completed_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    scenario = cfg$scenario
  )
  yaml::write_yaml(status, file.path(out_dir, "stage_status.yml"))

  capture.output(sessionInfo(), file = file.path(artifact_dir, "software_versions.txt"))

  list(
    summary = summary_df,
    dictionary = dictionary_df,
    report = paste(report_lines, collapse = "\n"),
    out_dir = out_dir
  )
}
