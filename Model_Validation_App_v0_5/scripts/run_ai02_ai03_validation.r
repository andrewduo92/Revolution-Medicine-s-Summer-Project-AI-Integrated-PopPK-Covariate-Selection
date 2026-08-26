# ============================================================
# AI02 XGBOOST + AI03 SHAP
# SIX-SCENARIO FROZEN VALIDATION RUNNER
#
# Scenarios:
#   reference
#   high_iiv
#   linear_dependence
#   low_frequency
#   nonlinear_xor
#   reduced_n50
#
# IMPORTANT
# - Frozen source datasets are READ ONLY.
# - This script COPIES them into AI01-compatible validation runs.
# - It does NOT run Classical PopPK.
# - It does NOT run SGNN.
# - It does NOT modify the frozen cohorts.
# - It is restartable.
# ============================================================


# ============================================================
# 1. PATHS
# ============================================================

repo_root <- normalizePath(
  "/home/aduong/AI-integrated-PopPK-model",
  winslash = "/",
  mustWork = TRUE
)

app_root <- file.path(
  repo_root,
  "Model_Validation_App_v0_5"
)

validation_root <- file.path(
  repo_root,
  "Model_Validation_App_v0_2",
  "examples",
  "validation_cohorts"
)

python_bin <- "/opt/python/3.12/bin/python"


# ============================================================
# 2. SOURCE PRODUCTION AI02 / AI03 BACKENDS
# ============================================================

source(
  file.path(
    app_root,
    "R",
    "ai_stage02_backend.R"
  )
)

source(
  file.path(
    app_root,
    "R",
    "ai_stage03_backend.R"
  )
)


# ============================================================
# 3. VALIDATION SCENARIOS
# ============================================================

scenarios <- c(
  "reference",
  "high_iiv",
  "linear_dependence",
  "low_frequency",
  "nonlinear_xor",
  "reduced_n50"
)


project_names <- setNames(
  paste0(
    "ai_validation_",
    scenarios
  ),
  scenarios
)


# ============================================================
# 4. BASIC CHECKS
# ============================================================

if (!file.exists(python_bin)) {
  stop(
    "Python executable was not found: ",
    python_bin
  )
}


for (scenario in scenarios) {
  
  input_path <- file.path(
    validation_root,
    scenario,
    "dataset.csv"
  )
  
  if (!file.exists(input_path)) {
    stop(
      "Frozen validation dataset missing: ",
      input_path
    )
  }
}


cat("\n")
cat("============================================================\n")
cat("FROZEN VALIDATION INPUTS FOUND\n")
cat("============================================================\n")

for (scenario in scenarios) {
  
  input_path <- file.path(
    validation_root,
    scenario,
    "dataset.csv"
  )
  
  cat(
    sprintf(
      "%-20s %s\n",
      scenario,
      input_path
    )
  )
}


# ============================================================
# 5. INPUT QC
# ============================================================

validate_frozen_input <- function(
    scenario,
    input_path
) {
  
  dat <- utils::read.csv(
    input_path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
  required <- c(
    "ID",
    "ETA_CL",
    "ETA_VC"
  )
  
  missing_required <- setdiff(
    required,
    names(dat)
  )
  
  if (length(missing_required)) {
    
    stop(
      scenario,
      ": missing required columns: ",
      paste(
        missing_required,
        collapse = ", "
      )
    )
  }
  
  
  if (anyDuplicated(dat$ID)) {
    
    stop(
      scenario,
      ": duplicate subject IDs detected."
    )
  }
  
  
  eta_cl <- suppressWarnings(
    as.numeric(dat$ETA_CL)
  )
  
  eta_vc <- suppressWarnings(
    as.numeric(dat$ETA_VC)
  )
  
  
  if (
    any(!is.finite(eta_cl)) ||
    any(!is.finite(eta_vc))
  ) {
    
    stop(
      scenario,
      ": ETA_CL or ETA_VC contains non-finite values."
    )
  }
  
  
  # ETA_SOURCE is metadata.
  # It may exist in the frozen dataset,
  # but must not be treated as a model covariate.
  has_eta_source <- (
    "ETA_SOURCE" %in% names(dat)
  )
  
  
  has_dependent_group <- (
    "DEPENDENT_GROUP" %in% names(dat)
  )
  
  
  data.frame(
    scenario = scenario,
    n_subjects = nrow(dat),
    n_columns = ncol(dat),
    has_eta_source = has_eta_source,
    has_dependent_group = has_dependent_group,
    stringsAsFactors = FALSE
  )
}


qc_rows <- lapply(
  scenarios,
  function(scenario) {
    
    validate_frozen_input(
      scenario = scenario,
      input_path = file.path(
        validation_root,
        scenario,
        "dataset.csv"
      )
    )
  }
)


input_qc <- do.call(
  rbind,
  qc_rows
)


cat("\n")
cat("============================================================\n")
cat("INPUT QC\n")
cat("============================================================\n")

print(
  input_qc,
  row.names = FALSE
)


# ============================================================
# 6. CRITICAL LINEAR-DEPENDENCE PREFLIGHT
# ============================================================
#
# The frozen linear-dependence dataset contains
# DEPENDENT_GROUP.
#
# We must NOT silently call the linear-dependence scenario
# valid if AI02 cannot use that feature.
#
# This checks the production Python worker before fitting.
# ============================================================

ai02_worker <- file.path(
  app_root,
  "python",
  "ai_stage02_xgboost.py"
)


worker_text <- paste(
  readLines(
    ai02_worker,
    warn = FALSE
  ),
  collapse = "\n"
)


ai02_supports_dependent_group <- grepl(
  "DEPENDENT_GROUP",
  worker_text,
  fixed = TRUE
)


ai02_mentions_eta_source <- grepl(
  "ETA_SOURCE",
  worker_text,
  fixed = TRUE
)


cat("\n")
cat("============================================================\n")
cat("AI02 FEATURE PREFLIGHT\n")
cat("============================================================\n")

cat(
  "DEPENDENT_GROUP explicitly supported:",
  ai02_supports_dependent_group,
  "\n"
)

cat(
  "ETA_SOURCE explicitly referenced:",
  ai02_mentions_eta_source,
  "\n"
)


if (!ai02_supports_dependent_group) {
  
  cat("\n")
  cat("************************************************************\n")
  cat("IMPORTANT VALIDATION WARNING\n")
  cat("************************************************************\n")
  cat(
    paste0(
      "The production AI02 worker does not explicitly contain ",
      "DEPENDENT_GROUP.\n"
    )
  )
  
  cat(
    paste0(
      "The five other scenarios can still be run, but the ",
      "linear_dependence scenario will be SKIPPED rather than ",
      "silently treated as a valid collinearity test.\n"
    )
  )
  
  cat("************************************************************\n\n")
}


# ============================================================
# 7. TIMESTAMP HELPER
# ============================================================

timestamp_now <- function() {
  
  format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )
}


# ============================================================
# 8. FIND EXISTING MATCHING AI01 VALIDATION INPUT
# ============================================================

find_matching_ai01 <- function(
    project_name,
    source_path
) {
  
  root <- file.path(
    app_root,
    "projects",
    .ai2_slug(project_name),
    "ai_integration",
    "01_AI_Dataset"
  )
  
  
  if (!dir.exists(root)) {
    return(NULL)
  }
  
  
  source_md5 <- unname(
    tools::md5sum(
      source_path
    )
  )
  
  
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
    
    
    current_md5 <- unname(
      tools::md5sum(
        data_path
      )
    )
    
    
    if (!identical(
      current_md5,
      source_md5
    )) {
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
          data_path = data_path
        )
      )
    }
  }
  
  
  NULL
}


# ============================================================
# 9. CREATE AI01-COMPATIBLE VALIDATION INPUT
# ============================================================

prepare_validation_ai01 <- function(
    scenario,
    project_name,
    source_path
) {
  
  existing <- find_matching_ai01(
    project_name = project_name,
    source_path = source_path
  )
  
  
  if (!is.null(existing)) {
    
    cat(
      "AI01-compatible input already exists:",
      basename(existing$run_dir),
      "\n"
    )
    
    return(existing)
  }
  
  
  root <- file.path(
    app_root,
    "projects",
    .ai2_slug(project_name),
    "ai_integration",
    "01_AI_Dataset"
  )
  
  
  dir.create(
    root,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  
  run_dir <- file.path(
    root,
    paste0(
      "run_",
      timestamp_now()
    )
  )
  
  
  # Avoid same-second collision
  while (dir.exists(run_dir)) {
    
    Sys.sleep(1)
    
    run_dir <- file.path(
      root,
      paste0(
        "run_",
        timestamp_now()
      )
    )
  }
  
  
  data_dir <- file.path(
    run_dir,
    "Data"
  )
  
  tables_dir <- file.path(
    run_dir,
    "Tables"
  )
  
  
  dir.create(
    data_dir,
    recursive = TRUE
  )
  
  dir.create(
    tables_dir,
    recursive = TRUE
  )
  
  
  destination <- file.path(
    data_dir,
    "ai01_subject_eta_covariates.csv"
  )
  
  
  ok <- file.copy(
    from = source_path,
    to = destination,
    overwrite = FALSE
  )
  
  
  if (!ok) {
    
    stop(
      "Failed to copy validation dataset for ",
      scenario
    )
  }
  
  
  # Verify byte-for-byte copy
  source_md5 <- unname(
    tools::md5sum(
      source_path
    )
  )
  
  destination_md5 <- unname(
    tools::md5sum(
      destination
    )
  )
  
  
  if (!identical(
    source_md5,
    destination_md5
  )) {
    
    stop(
      "MD5 mismatch after copying frozen dataset for ",
      scenario
    )
  }
  
  
  dat <- utils::read.csv(
    destination,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
  
  qc <- data.frame(
    metric = c(
      "AI01 status",
      "Validation scenario",
      "Subjects",
      "Columns",
      "Source frozen dataset",
      "Source MD5",
      "Validation input type"
    ),
    value = c(
      "READY FOR AI",
      scenario,
      nrow(dat),
      ncol(dat),
      source_path,
      source_md5,
      "Frozen subject-level ETA/covariate validation dataset"
    ),
    stringsAsFactors = FALSE
  )
  
  
  utils::write.csv(
    qc,
    file.path(
      tables_dir,
      "ai01_dataset_qc.csv"
    ),
    row.names = FALSE
  )
  
  
  lineage <- data.frame(
    item = c(
      "Project",
      "Scenario",
      "Frozen source",
      "Frozen source MD5",
      "Copied dataset",
      "Copied dataset MD5",
      "Purpose"
    ),
    value = c(
      project_name,
      scenario,
      source_path,
      source_md5,
      destination,
      destination_md5,
      "AI02/AI03 frozen validation"
    ),
    stringsAsFactors = FALSE
  )
  
  
  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "validation_lineage.csv"
    ),
    row.names = FALSE
  )
  
  
  writeLines(
    c(
      "AI01-Compatible Frozen Validation Input",
      "=======================================",
      "",
      paste0(
        "Scenario: ",
        scenario
      ),
      paste0(
        "Project: ",
        project_name
      ),
      "",
      "This directory is a validation adapter.",
      "",
      paste0(
        "The source dataset was copied without modification ",
        "from the frozen subject-level validation library."
      ),
      "",
      "No Classical PopPK model was rerun.",
      "No ETA values were regenerated.",
      "No frozen validation cohort was modified."
    ),
    file.path(
      run_dir,
      "README.txt"
    )
  )
  
  
  list(
    run_dir = run_dir,
    data_path = destination
  )
}


# ============================================================
# 10. CHECK FOR COMPLETE AI02
# ============================================================

find_complete_ai02 <- function(
    project_name
) {
  
  root <- file.path(
    app_root,
    "projects",
    .ai2_slug(project_name),
    "ai_integration",
    "02_XGBoost"
  )
  
  
  if (!dir.exists(root)) {
    return(NULL)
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
        "Tables",
        "ai02_model_performance.csv"
      ),
      file.path(
        run_dir,
        "Tables",
        "ai02_source_covariate_importance.csv"
      ),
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
      return(run_dir)
    }
  }
  
  
  NULL
}


# ============================================================
# 11. CHECK FOR COMPLETE AI03
# ============================================================

find_complete_ai03 <- function(
    project_name
) {
  
  root <- file.path(
    app_root,
    "projects",
    .ai3_slug(project_name),
    "ai_integration",
    "03_SHAP"
  )
  
  
  if (!dir.exists(root)) {
    return(NULL)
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
        "Tables",
        "ai03_source_covariate_shap_importance.csv"
      ),
      file.path(
        run_dir,
        "Tables",
        "ai03_relationship_suggestions.csv"
      ),
      file.path(
        run_dir,
        "Tables",
        "ai03_interaction_rankings.csv"
      )
    )
    
    
    if (all(file.exists(required))) {
      return(run_dir)
    }
  }
  
  
  NULL
}


# ============================================================
# 12. RUN ALL SIX SCENARIOS
# ============================================================

results <- list()


for (scenario in scenarios) {
  
  cat("\n")
  cat("############################################################\n")
  cat("SCENARIO:", toupper(scenario), "\n")
  cat("############################################################\n")
  
  
  project_name <- project_names[[scenario]]
  
  
  source_path <- file.path(
    validation_root,
    scenario,
    "dataset.csv"
  )
  
  
  # ----------------------------------------------------------
  # Linear-dependence scientific guard
  # ----------------------------------------------------------
  
  if (
    identical(
      scenario,
      "linear_dependence"
    ) &&
    !ai02_supports_dependent_group
  ) {
    
    cat(
      "SKIPPED: AI02 does not explicitly support DEPENDENT_GROUP.\n"
    )
    
    results[[scenario]] <- data.frame(
      scenario = scenario,
      project = project_name,
      ai01 = NA_character_,
      ai02 = NA_character_,
      ai03 = NA_character_,
      status = "SKIPPED_DEPENDENT_GROUP_NOT_SUPPORTED",
      error = NA_character_,
      stringsAsFactors = FALSE
    )
    
    next
  }
  
  
  scenario_error <- NULL
  ai01_run <- NULL
  ai02_run <- NULL
  ai03_run <- NULL
  
  
  tryCatch({
    
    # --------------------------------------------------------
    # AI01-compatible validation adapter
    # --------------------------------------------------------
    
    cat("\n[AI01 validation adapter]\n")
    
    ai01 <- prepare_validation_ai01(
      scenario = scenario,
      project_name = project_name,
      source_path = source_path
    )
    
    ai01_run <- ai01$run_dir
    
    
    # --------------------------------------------------------
    # AI02 XGBoost
    # --------------------------------------------------------
    
    cat("\n[AI02 XGBoost]\n")
    
    ai02_existing <- find_complete_ai02(
      project_name
    )
    
    
    if (!is.null(ai02_existing)) {
      
      ai02_run <- ai02_existing
      
      cat(
        "Complete AI02 run already exists:",
        basename(ai02_run),
        "\n"
      )
      
    } else {
      
      ai02_result <- .ai2_run(
        app_root = app_root,
        project_name = project_name,
        python_bin = python_bin
      )
      
      ai02_run <- ai02_result$output_dir
      
      cat(
        "AI02 COMPLETE:",
        basename(ai02_run),
        "\n"
      )
    }
    
    
    # --------------------------------------------------------
    # AI03 SHAP
    # --------------------------------------------------------
    
    cat("\n[AI03 SHAP]\n")
    
    ai03_existing <- find_complete_ai03(
      project_name
    )
    
    
    if (!is.null(ai03_existing)) {
      
      ai03_run <- ai03_existing
      
      cat(
        "Complete AI03 run already exists:",
        basename(ai03_run),
        "\n"
      )
      
    } else {
      
      ai03_result <- .ai3_run(
        app_root = app_root,
        project_name = project_name,
        python_bin = python_bin
      )
      
      ai03_run <- ai03_result$output_dir
      
      cat(
        "AI03 COMPLETE:",
        basename(ai03_run),
        "\n"
      )
    }
    
  }, error = function(e) {
    
    scenario_error <<- conditionMessage(e)
    
    cat("\n")
    cat("ERROR:", scenario_error, "\n")
  })
  
  
  scenario_status <- if (
    is.null(scenario_error) &&
    !is.null(ai02_run) &&
    !is.null(ai03_run)
  ) {
    "COMPLETE"
  } else {
    "ERROR"
  }
  
  
  results[[scenario]] <- data.frame(
    scenario = scenario,
    project = project_name,
    ai01 = if (
      is.null(ai01_run)
    ) NA_character_ else ai01_run,
    ai02 = if (
      is.null(ai02_run)
    ) NA_character_ else ai02_run,
    ai03 = if (
      is.null(ai03_run)
    ) NA_character_ else ai03_run,
    status = scenario_status,
    error = if (
      is.null(scenario_error)
    ) NA_character_ else scenario_error,
    stringsAsFactors = FALSE
  )
}


# ============================================================
# 13. FINAL RUN SUMMARY
# ============================================================

run_summary <- do.call(
  rbind,
  results
)


cat("\n")
cat("============================================================\n")
cat("AI02 / AI03 SIX-SCENARIO VALIDATION SUMMARY\n")
cat("============================================================\n")

print(
  run_summary[
    ,
    c(
      "scenario",
      "status",
      "error"
    )
  ],
  row.names = FALSE
)


# ============================================================
# 14. SAVE RUN SUMMARY
# ============================================================

summary_dir <- file.path(
  repo_root,
  "Final Report - Classic popPK validation workflow",
  "ai_validation_summary"
)


dir.create(
  summary_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


summary_path <- file.path(
  summary_dir,
  "ai02_ai03_validation_run_summary.csv"
)


utils::write.csv(
  run_summary,
  summary_path,
  row.names = FALSE
)


cat("\nSaved summary:\n")
cat(summary_path, "\n")


# ============================================================
# 15. QUICK OUTPUT INVENTORY
# ============================================================

cat("\n")
cat("============================================================\n")
cat("RESULT TABLES\n")
cat("============================================================\n")


for (scenario in scenarios) {
  
  row <- run_summary[
    run_summary$scenario == scenario,
    ,
    drop = FALSE
  ]
  
  
  cat("\n---", scenario, "---\n")
  
  
  if (
    nrow(row) == 0 ||
    row$status != "COMPLETE"
  ) {
    
    cat(
      "No complete AI02 + AI03 result set.\n"
    )
    
    next
  }
  
  
  ai02_table <- file.path(
    row$ai02,
    "Tables",
    "ai02_source_covariate_importance.csv"
  )
  
  
  ai03_importance <- file.path(
    row$ai03,
    "Tables",
    "ai03_source_covariate_shap_importance.csv"
  )
  
  
  ai03_relationships <- file.path(
    row$ai03,
    "Tables",
    "ai03_relationship_suggestions.csv"
  )
  
  
  ai03_interactions <- file.path(
    row$ai03,
    "Tables",
    "ai03_interaction_rankings.csv"
  )
  
  
  cat(
    "XGB importance: ",
    ai02_table,
    "\n",
    sep = ""
  )
  
  cat(
    "SHAP importance:",
    ai03_importance,
    "\n"
  )
  
  cat(
    "SHAP relationships:",
    ai03_relationships,
    "\n"
  )
  
  cat(
    "SHAP interactions:",
    ai03_interactions,
    "\n"
  )
}


cat("\n")
cat("============================================================\n")
cat("DONE\n")
cat("============================================================\n")