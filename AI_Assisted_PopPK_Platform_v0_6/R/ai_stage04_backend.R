# ============================================================
# AI Integration - AI04
# SGNN V3.0.1 orchestration
#
# Scientific role:
#   Run the existing SGNN_V3_Integrated implementation against
#   the validated AI01 subject-level ETA/covariate dataset.
#
# V3.0.1 status:
#   Integration/testing pending oracle-regression validation.
#
# Modes:
#   prepare - validate/preprocess only
#   smoke   - reduced software/code-path test
#   full    - full scientific SGNN workflow
# ============================================================


.ai4_slug <- function(x) {

  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai4_character_vector <- function(x) {

  if (is.null(x)) {
    return(character())
  }

  unique(
    trimws(
      as.character(
        unlist(
          x,
          use.names = FALSE
        )
      )
    )
  )
}


.ai4_latest_ai01 <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai4_slug(project_name),
    "ai_integration",
    "01_AI_Dataset"
  )

  if (!dir.exists(root)) {
    stop(
      "AI01 directory was not found: ",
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
      !file.exists(data_path) ||
      !file.exists(qc_path)
    ) {
      next
    }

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
          data_path = data_path,
          qc_path = qc_path
        )
      )
    }
  }

  stop(
    "No READY FOR AI AI01 run was found."
  )
}


.ai4_project_config <- function(
    app_root,
    project_name) {

  if (!requireNamespace(
    "yaml",
    quietly = TRUE
  )) {
    stop(
      "Package 'yaml' is required for AI04."
    )
  }

  path <- file.path(
    app_root,
    "projects",
    .ai4_slug(project_name),
    "config",
    "project.yml"
  )

  if (!file.exists(path)) {
    stop(
      "Project configuration was not found: ",
      path
    )
  }

  list(
    path = path,
    config = yaml::read_yaml(path)
  )
}


.ai4_scientific_covariates <- function(config) {

  cov_cfg <- config$covariates

  continuous <- .ai4_character_vector(
    cov_cfg$continuous
  )

  categorical <- .ai4_character_vector(
    cov_cfg$categorical
  )

  excluded <- .ai4_character_vector(
    cov_cfg$excluded
  )

  continuous <- setdiff(
    continuous,
    excluded
  )

  categorical <- setdiff(
    categorical,
    excluded
  )

  overlap <- intersect(
    continuous,
    categorical
  )

  if (length(overlap)) {
    stop(
      paste(
        "Covariate(s) are configured as both continuous and categorical:",
        paste(overlap, collapse = ", ")
      )
    )
  }

  list(
    continuous = continuous,
    categorical = categorical,
    excluded = excluded,
    all = c(
      continuous,
      categorical
    )
  )
}


.ai4_unique_run_dir <- function(root) {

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


.ai4_python <- function(
    app_root = NULL) {

  env_python <- Sys.getenv(
    "POPPK_PYTHON",
    unset = ""
  )

  candidates <- c(
    env_python,

    if (!is.null(app_root)) {
      file.path(
        app_root,
        ".venv",
        "bin",
        "python"
      )
    } else {
      ""
    },

    if (!is.null(app_root)) {
      file.path(
        app_root,
        ".venv",
        "Scripts",
        "python.exe"
      )
    } else {
      ""
    },

    unname(
      Sys.which(
        "python3"
      )
    ),

    unname(
      Sys.which(
        "python"
      )
    ),

    # Backward-compatible fallback for the current
    # Posit development server.
    "/opt/python/3.12/bin/python"
  )

  candidates <- unique(
    candidates[
      nzchar(candidates)
    ]
  )

  available <- candidates[
    file.exists(candidates)
  ]

  if (length(available)) {

    # Preserve the virtual-environment launcher path.
    # normalizePath() can resolve .venv/bin/python to the
    # global interpreter and bypass the virtual environment.
    return(
      path.expand(
        available[1]
      )
    )
  }

  stop(
    paste(
      "No usable Python runtime was found.",
      "Set POPPK_PYTHON or create the app-local .venv."
    )
  )
}


.ai4_build_config <- function(
    project_name,
    ai01_data_path,
    scientific_covariates,
    config_path) {

  if (!requireNamespace(
    "yaml",
    quietly = TRUE
  )) {
    stop(
      "Package 'yaml' is required for AI04."
    )
  }

  if (!length(
    scientific_covariates$all
  )) {
    stop(
      "No configured candidate covariates are available for AI04."
    )
  }

  permuted_null_source <-
    if (
      "WT" %in%
      scientific_covariates$continuous
    ) {
      "WT"
    } else if (
      length(
        scientific_covariates$continuous
      )
    ) {
      scientific_covariates$continuous[[1]]
    } else {
      NULL
    }

  cfg <- list(

    project = list(
      name = paste0(
        project_name,
        "_AI04_SGNN_V3_0_1"
      )
    ),

    input = list(
      subject_level_file =
        normalizePath(
          ai01_data_path,
          winslash = "/",
          mustWork = TRUE
        ),
      id_column = "ID"
    ),

    ai = list(
      targets = c(
        "ETA_CL",
        "ETA_VC"
      ),
      continuous_covariates =
        scientific_covariates$continuous,
      categorical_covariates =
        scientific_covariates$categorical,
      unscaled_numeric_covariates =
        character(),
      excluded_columns =
        scientific_covariates$excluded
    ),

    sgnn = list(
      base_seed = 20260704L,
      device = "auto",
      null_seed = 20260704L,
      min_interaction_cell_count = 2L,

      # Explicitly preserve the project-configured categorical
      # universe for V3 binary x binary interaction discovery.
      interaction_covariates =
        scientific_covariates$categorical,

      # No generic population stratification is imposed by the
      # application unless later selected scientifically.
      population_stratify_by =
        character()
    )
  )

  if (!is.null(
    permuted_null_source
  )) {
    cfg$sgnn$permuted_null_source <-
      permuted_null_source
  }

  yaml::write_yaml(
    cfg,
    config_path
  )

  cfg
}


.ai4_manifest <- function(run_dir) {

  files <- list.files(
    run_dir,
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
        nchar(run_dir) + 2L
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


.ai4_evidence_summary <- function(evidence) {

  required <- c(
    "TARGET",
    "FEATURE",
    "FEATURE_TYPE",
    "SUPPORT",
    "EVIDENCE_CLASS"
  )

  missing <- setdiff(
    required,
    names(evidence)
  )

  if (length(missing)) {
    stop(
      paste(
        "SGNN consensus evidence is missing required column(s):",
        paste(missing, collapse = ", ")
      )
    )
  }

  classes <- c(
    "ROBUST",
    "UNCERTAIN",
    "NOT_SUPPORTED"
  )

  rows <- list()
  index <- 1L

  targets <- unique(
    as.character(
      evidence$TARGET
    )
  )

  for (target in targets) {

    x <- evidence[
      evidence$TARGET == target,
      ,
      drop = FALSE
    ]

    for (class_name in classes) {

      rows[[index]] <- data.frame(
        target = target,
        evidence_class = class_name,
        n = sum(
          as.character(
            x$EVIDENCE_CLASS
          ) == class_name,
          na.rm = TRUE
        ),
        stringsAsFactors = FALSE
      )

      index <- index + 1L
    }
  }

  do.call(
    rbind,
    rows
  )
}


.ai4_run <- function(
    app_root,
    project_name,
    run_mode = c(
      "prepare",
      "smoke",
      "full"
    ),
    device = "cpu") {

  run_mode <- match.arg(
    run_mode
  )

  input <- .ai4_latest_ai01(
    app_root,
    project_name
  )

  project_cfg <- .ai4_project_config(
    app_root,
    project_name
  )

  covariates <- .ai4_scientific_covariates(
    project_cfg$config
  )

  ai01 <- utils::read.csv(
    input$data_path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  required <- c(
    "ID",
    "ETA_CL",
    "ETA_VC",
    covariates$all
  )

  missing <- setdiff(
    required,
    names(ai01)
  )

  if (length(missing)) {
    stop(
      paste(
        "AI04 input is missing required column(s):",
        paste(missing, collapse = ", ")
      )
    )
  }

  if (anyDuplicated(
    ai01$ID
  )) {
    stop(
      "AI04 requires exactly one row per subject."
    )
  }

  stage_root <- file.path(
    app_root,
    "projects",
    .ai4_slug(project_name),
    "ai_integration",
    "04_SGNN"
  )

  run_dir <- .ai4_unique_run_dir(
    stage_root
  )

  config_dir <- file.path(
    run_dir,
    "Config"
  )

  tables_dir <- file.path(
    run_dir,
    "Tables"
  )

  dir.create(
    config_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  config_path <- file.path(
    config_dir,
    "ai04_sgnn_project.yml"
  )

  generated_cfg <- .ai4_build_config(
    project_name = project_name,
    ai01_data_path = input$data_path,
    scientific_covariates = covariates,
    config_path = config_path
  )

  python_bin <- .ai4_python(
    app_root = app_root
  )

  runner_candidates <- c(

    # Portable v0.6 location.
    file.path(
      app_root,
      "vendor",
      "SGNN_V3_Integrated",
      "sgnn_v3.py"
    ),

    # Backward-compatible v0.5 repository layout.
    file.path(
      dirname(app_root),
      "SGNN_V3_Integrated",
      "sgnn_v3.py"
    )
  )

  runner_available <- runner_candidates[
    file.exists(
      runner_candidates
    )
  ]

  if (!length(runner_available)) {

    stop(
      paste(
        "SGNN V3.0.1 runner was not found.",
        "Searched:",
        paste(
          runner_candidates,
          collapse = " | "
        )
      )
    )
  }

  runner <- normalizePath(
    runner_available[1],
    winslash = "/",
    mustWork = TRUE
  )

  log_path <- file.path(
    run_dir,
    "ai04_execution.log"
  )

  args <- c(
    runner,
    "--config",
    config_path,
    "--input",
    input$data_path,
    "--output",
    tables_dir
  )

  if (
    identical(
      run_mode,
      "prepare"
    )
  ) {

    args <- c(
      args,
      "--prepare-only"
    )

  } else {

    args <- c(
      args,
      "--run-mode",
      run_mode,
      "--device",
      device
    )
  }

  status <- system2(
    python_bin,
    args = args,
    stdout = log_path,
    stderr = log_path
  )

  if (!identical(
    status,
    0L
  )) {

    log_text <-
      if (file.exists(log_path)) {
        paste(
          readLines(
            log_path,
            warn = FALSE
          ),
          collapse = "\n"
        )
      } else {
        "No AI04 execution log was produced."
      }

    stop(
      paste(
        "AI04 SGNN V3.0.1 failed.",
        log_text,
        sep = "\n"
      )
    )
  }

  lineage <- data.frame(
    item = c(
      "Project",
      "SGNN version",
      "SGNN validation status",
      "Run mode",
      "Source AI01 run",
      "Source AI01 dataset",
      "Source AI01 MD5",
      "Targets",
      "Continuous covariates",
      "Categorical covariates",
      "Population stratification",
      "Python runtime"
    ),
    value = c(
      project_name,
      "3.0.1",
      "Integration/testing pending oracle-regression validation",
      run_mode,
      input$run_dir,
      input$data_path,
      unname(
        tools::md5sum(
          input$data_path
        )
      ),
      "ETA_CL, ETA_VC",
      paste(
        covariates$continuous,
        collapse = ", "
      ),
      paste(
        covariates$categorical,
        collapse = ", "
      ),
      "None imposed by application",
      python_bin
    ),
    stringsAsFactors = FALSE
  )

  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "ai04_lineage.csv"
    ),
    row.names = FALSE
  )

  consensus_path <- file.path(
    tables_dir,
    "sgnn_v3_consensus_evidence.csv"
  )

  final_path <- file.path(
    tables_dir,
    "sgnn_v3_final_evidence.csv"
  )

  manifest_path <- file.path(
    tables_dir,
    "sgnn_v3_run_manifest.json"
  )

  if (
    identical(
      run_mode,
      "prepare"
    )
  ) {

    evidence <- NULL
    evidence_summary <- NULL
    result_status <- "PREPARED"

  } else {

    expected <- c(
      consensus_path,
      final_path,
      manifest_path
    )

    if (!all(
      file.exists(expected)
    )) {
      stop(
        paste(
          "AI04 completed but expected SGNN evidence outputs",
          "were not produced."
        )
      )
    }

    evidence <- utils::read.csv(
      consensus_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )

    evidence_summary <- .ai4_evidence_summary(
      evidence
    )

    utils::write.csv(
      evidence_summary,
      file.path(
        tables_dir,
        "ai04_evidence_summary.csv"
      ),
      row.names = FALSE
    )

    result_status <-
      if (
        identical(
          run_mode,
          "smoke"
        )
      ) {
        "SMOKE PASS"
      } else {
        "COMPLETE"
      }
  }

  writeLines(
    c(
      "AI Integration - AI04 SGNN V3.0.1",
      "==================================",
      "",
      paste0(
        "Project: ",
        project_name
      ),
      paste0(
        "Run mode: ",
        run_mode
      ),
      paste0(
        "Source AI01 run: ",
        basename(
          input$run_dir
        )
      ),
      "",
      "Method status:",
      "- SGNN V3.0.1 integrated/generic implementation",
      "- integration/testing pending oracle-regression validation",
      "",
      "Scientific interpretation:",
      "- ROBUST = positive SGNN support for AI05 consensus",
      "- UNCERTAIN remains visible but receives no full support weight",
      "- NOT_SUPPORTED is not positive SGNN support",
      "- SGNN does not automatically retain PopPK covariates",
      "- formal NLME testing and scientist review remain required"
    ),
    file.path(
      run_dir,
      "README.txt"
    )
  )

  output_manifest <- .ai4_manifest(
    run_dir
  )

  utils::write.csv(
    output_manifest,
    file.path(
      run_dir,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )

  list(
    status = result_status,
    run_mode = run_mode,
    output_dir = run_dir,
    tables_dir = tables_dir,
    config_path = config_path,
    source_ai01_run = input$run_dir,
    continuous_covariates =
      covariates$continuous,
    categorical_covariates =
      covariates$categorical,
    consensus_path =
      consensus_path,
    final_evidence_path =
      final_path,
    evidence = evidence,
    evidence_summary =
      evidence_summary,
    log_path = log_path
  )
}
