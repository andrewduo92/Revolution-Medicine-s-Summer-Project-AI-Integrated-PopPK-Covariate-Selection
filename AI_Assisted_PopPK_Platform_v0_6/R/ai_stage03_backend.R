# ============================================================
# AI Integration - AI03 SHAP orchestration
# ============================================================


.ai3_slug <- function(x) {

  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai3_latest_ai02 <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai3_slug(project_name),
    "ai_integration",
    "02_XGBoost"
  )

  if (!dir.exists(root)) {
    stop(
      "AI02 directory was not found: ",
      root
    )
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

    required <- c(
      file.path(
        run_dir,
        "Data",
        "ai02_encoded_feature_matrix.csv"
      ),
      file.path(
        run_dir,
        "Models",
        "ai02_xgboost_ETA_CL.json"
      ),
      file.path(
        run_dir,
        "Models",
        "ai02_xgboost_ETA_VC.json"
      )
    )

    if (all(file.exists(required))) {

      return(
        list(
          run_dir = run_dir
        )
      )
    }
  }

  stop(
    "No complete AI02 run was found."
  )
}


.ai3_unique_run_dir <- function(root) {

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
    paste0(
      "run_",
      stamp
    )
  )

  i <- 1L

  while (dir.exists(run_dir)) {

    run_dir <- file.path(
      root,
      paste0(
        "run_",
        stamp,
        "_",
        sprintf(
          "%02d",
          i
        )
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


.ai3_manifest <- function(output_dir) {

  files <- list.files(
    output_dir,
    recursive = TRUE,
    full.names = TRUE
  )

  files <- files[
    file.info(files)$isdir %in% FALSE
  ]

  files <- files[
    basename(files) !=
      "output_manifest.csv"
  ]

  data.frame(
    relative_path =
      substring(
        files,
        nchar(output_dir) + 2L
      ),
    bytes =
      as.numeric(
        file.info(files)$size
      ),
    md5 =
      unname(
        tools::md5sum(files)
      ),
    stringsAsFactors = FALSE
  )
}


.ai3_run <- function(
    app_root,
    project_name,
    python_bin = Sys.which("python3")) {

  if (
    !nzchar(python_bin) ||
    !file.exists(python_bin)
  ) {
    stop(
      "python3 was not found."
    )
  }

  input <- .ai3_latest_ai02(
    app_root,
    project_name
  )

  worker <- file.path(
    app_root,
    "python",
    "ai_stage03_shap.py"
  )

  if (!file.exists(worker)) {
    stop(
      "AI03 worker was not found: ",
      worker
    )
  }

  stage_root <- file.path(
    app_root,
    "projects",
    .ai3_slug(project_name),
    "ai_integration",
    "03_SHAP"
  )

  output_dir <- .ai3_unique_run_dir(
    stage_root
  )

  log_path <- file.path(
    output_dir,
    "ai03_execution.log"
  )

  status <- system2(
    python_bin,
    args = c(
      worker,
      "--ai02-run",
      input$run_dir,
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
      "No AI03 log was produced."
    }

    stop(
      paste(
        "AI03 SHAP failed.",
        log_text,
        sep = "\n"
      )
    )
  }

  importance_path <- file.path(
    output_dir,
    "Tables",
    "ai03_source_covariate_shap_importance.csv"
  )

  relationship_path <- file.path(
    output_dir,
    "Tables",
    "ai03_relationship_suggestions.csv"
  )

  interaction_path <- file.path(
    output_dir,
    "Tables",
    "ai03_interaction_rankings.csv"
  )

  if (
    !file.exists(importance_path) ||
    !file.exists(relationship_path) ||
    !file.exists(interaction_path)
  ) {
    stop(
      "AI03 expected SHAP result tables were not produced."
    )
  }

  importance <- utils::read.csv(
    importance_path,
    stringsAsFactors = FALSE
  )

  relationships <- utils::read.csv(
    relationship_path,
    stringsAsFactors = FALSE
  )

  interactions <- utils::read.csv(
    interaction_path,
    stringsAsFactors = FALSE
  )

  lineage <- data.frame(
    item = c(
      "Project",
      "Source AI02 run",
      "Targets",
      "Method",
      "XGBoost retrained"
    ),
    value = c(
      project_name,
      input$run_dir,
      "ETA_CL, ETA_VC",
      "SHAP TreeExplainer",
      "FALSE"
    ),
    stringsAsFactors = FALSE
  )

  utils::write.csv(
    lineage,
    file.path(
      output_dir,
      "Tables",
      "ai03_lineage.csv"
    ),
    row.names = FALSE
  )

  writeLines(
    c(
      "AI Integration - AI03 SHAP",
      "==========================",
      "",
      paste0(
        "Project: ",
        project_name
      ),
      paste0(
        "Source AI02 run: ",
        basename(input$run_dir)
      ),
      "",
      "Scientific role:",
      "- explains exact saved AI02 XGBoost models",
      "- ranks global SHAP importance",
      "- screens nonlinear/threshold relationships",
      "- ranks SHAP interactions",
      "- does not automatically retain PopPK covariates"
    ),
    file.path(
      output_dir,
      "README.txt"
    )
  )

  manifest <- .ai3_manifest(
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
    source_ai02_run = input$run_dir,
    importance = importance,
    relationships = relationships,
    interactions = interactions,
    log_path = log_path
  )
}
