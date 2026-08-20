# ============================================================
# AI Integration - AI02 XGBoost orchestration
# ============================================================


.ai2_slug <- function(x) {

  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai2_latest_ai01 <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai2_slug(project_name),
    "ai_integration",
    "01_AI_Dataset"
  )

  if (!dir.exists(root)) {
    stop("AI01 directory was not found: ", root)
  }

  runs <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  runs <- sort(
    runs[
      grepl(
        "^run_[0-9]{8}_[0-9]{6}",
        basename(runs)
      )
    ],
    decreasing = TRUE
  )

  for (run_dir in runs) {

    data_path <- file.path(
      run_dir,
      "Data",
      "ai01_subject_eta_covariates.csv"
    )

    qc_path <- file.path(
      run_dir,
      "Tables",
      "ai01_dataset_qc.csv"
    )

    if (
      file.exists(data_path) &&
      file.exists(qc_path)
    ) {

      qc <- utils::read.csv(
        qc_path,
        stringsAsFactors = FALSE
      )

      status <- qc$value[
        qc$metric == "AI01 status"
      ]

      if (
        length(status) &&
        identical(
          as.character(status[1]),
          "READY FOR AI"
        )
      ) {

        return(
          list(
            run_dir = run_dir,
            data_path = data_path
          )
        )
      }
    }
  }

  stop(
    "No READY FOR AI AI01 run was found."
  )
}


.ai2_unique_run_dir <- function(root) {

  dir.create(
    root,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  run_dir <- file.path(
    root,
    paste0("run_", stamp)
  )

  i <- 1L

  while (dir.exists(run_dir)) {

    run_dir <- file.path(
      root,
      paste0(
        "run_",
        stamp,
        "_",
        sprintf("%02d", i)
      )
    )

    i <- i + 1L
  }

  dir.create(
    run_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  run_dir
}


.ai2_manifest <- function(output_dir) {

  files <- list.files(
    output_dir,
    recursive = TRUE,
    full.names = TRUE
  )

  files <- files[
    file.info(files)$isdir %in% FALSE
  ]

  files <- files[
    basename(files) != "output_manifest.csv"
  ]

  data.frame(
    relative_path = substring(
      files,
      nchar(output_dir) + 2L
    ),
    bytes = as.numeric(
      file.info(files)$size
    ),
    md5 = unname(
      tools::md5sum(files)
    ),
    stringsAsFactors = FALSE
  )
}


.ai2_run <- function(
    app_root,
    project_name,
    python_bin = Sys.which("python3")) {

  if (
    !nzchar(python_bin) ||
    !file.exists(python_bin)
  ) {
    stop("python3 was not found.")
  }

  input <- .ai2_latest_ai01(
    app_root,
    project_name
  )

  worker <- file.path(
    app_root,
    "python",
    "ai_stage02_xgboost.py"
  )

  if (!file.exists(worker)) {
    stop(
      "AI02 worker was not found: ",
      worker
    )
  }

  stage_root <- file.path(
    app_root,
    "projects",
    .ai2_slug(project_name),
    "ai_integration",
    "02_XGBoost"
  )

  output_dir <- .ai2_unique_run_dir(
    stage_root
  )

  log_path <- file.path(
    output_dir,
    "ai02_execution.log"
  )

  status <- system2(
    python_bin,
    args = c(
      worker,
      "--input",
      input$data_path,
      "--output",
      output_dir
    ),
    stdout = log_path,
    stderr = log_path
  )

  if (!identical(status, 0L)) {

    log_text <- if (file.exists(log_path)) {
      paste(
        readLines(
          log_path,
          warn = FALSE
        ),
        collapse = "\n"
      )
    } else {
      "No AI02 log was produced."
    }

    stop(
      paste(
        "AI02 XGBoost failed.",
        log_text,
        sep = "\n"
      )
    )
  }

  metrics_path <- file.path(
    output_dir,
    "Tables",
    "ai02_model_performance.csv"
  )

  importance_path <- file.path(
    output_dir,
    "Tables",
    "ai02_source_covariate_importance.csv"
  )

  if (
    !file.exists(metrics_path) ||
    !file.exists(importance_path)
  ) {
    stop(
      "AI02 expected result tables were not produced."
    )
  }

  metrics <- utils::read.csv(
    metrics_path,
    stringsAsFactors = FALSE
  )

  importance <- utils::read.csv(
    importance_path,
    stringsAsFactors = FALSE
  )

  lineage <- data.frame(
    item = c(
      "Project",
      "Source AI01 run",
      "Source AI01 dataset",
      "Source AI01 MD5",
      "Targets",
      "Method",
      "Split",
      "Random seed"
    ),
    value = c(
      project_name,
      input$run_dir,
      input$data_path,
      unname(
        tools::md5sum(
          input$data_path
        )
      ),
      "ETA_CL, ETA_VC",
      "XGBoost regression",
      "75/25",
      "42"
    ),
    stringsAsFactors = FALSE
  )

  utils::write.csv(
    lineage,
    file.path(
      output_dir,
      "Tables",
      "ai02_lineage.csv"
    ),
    row.names = FALSE
  )

  writeLines(
    c(
      "AI Integration - AI02 XGBoost",
      "==============================",
      "",
      paste0("Project: ", project_name),
      paste0(
        "Source AI01 run: ",
        basename(input$run_dir)
      ),
      "",
      "Targets: ETA_CL, ETA_VC",
      "",
      "Scientific role:",
      "- ranks ETA-covariate associations",
      "- does not retain PopPK covariates",
      "- downstream SHAP and SGNN provide additional evidence",
      "- nlmixr2 performs formal model testing"
    ),
    file.path(
      output_dir,
      "README.txt"
    )
  )

  manifest <- .ai2_manifest(
    output_dir
  )

  utils::write.csv(
    manifest,
    file.path(
      output_dir,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )

  list(
    status = "COMPLETE",
    output_dir = output_dir,
    source_ai01_run = input$run_dir,
    metrics = metrics,
    importance = importance,
    feature_matrix_path = file.path(
      output_dir,
      "Data",
      "ai02_encoded_feature_matrix.csv"
    ),
    log_path = log_path
  )
}
