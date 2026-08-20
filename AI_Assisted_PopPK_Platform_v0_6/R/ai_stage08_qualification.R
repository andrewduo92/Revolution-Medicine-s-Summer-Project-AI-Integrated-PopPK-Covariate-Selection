# ============================================================
# AI Integration - AI08
# Independent qualification of scientist-approved AI07 model
#
# Reuses the validated Classical/SCM NPDE machinery while
# preserving AI-specific lineage and filenames.
#
# Development:
#   n_sim < 200
#
# Formal:
#   n_sim >= 200
# ============================================================


.ai8_require_backends <- function(app_root) {

  files <- c(
    "classical_stage04_backend.R",
    "classical_stage05_backend.R",
    "classical_stage06_backend.R",
    "classical_stage07_backend.R",
    "comparison_scm_backend.R",
    "comparison_scm_npde.R"
  )

  for (file in files) {

    path <- file.path(
      app_root,
      "R",
      file
    )

    if (!file.exists(path)) {
      stop(
        "Required AI08 backend was not found: ",
        path
      )
    }

    source(
      path,
      local = .GlobalEnv
    )
  }

  .cscm_npde_require(
    app_root
  )

  invisible(TRUE)
}



# Compatibility helper required by inherited Classical backends.
if (!exists(".cp_slug", mode = "function", inherits = TRUE)) {
  .cp_slug <- function(x) {

    x <- trimws(as.character(x))
    x <- gsub("[^A-Za-z0-9_-]+", "_", x)
    x <- gsub("_+", "_", x)
    x <- gsub("^_|_$", "", x)

    if (!nzchar(x)) {
      x <- "project"
    }

    x
  }
}


.ai8_slug <- function(x) {

  x <- trimws(
    as.character(x)
  )

  x <- gsub(
    "[^A-Za-z0-9_-]+",
    "_",
    x
  )

  x <- gsub(
    "_+",
    "_",
    x
  )

  x <- gsub(
    "^_|_$",
    "",
    x
  )

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai8_latest_ai07 <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai8_slug(project_name),
    "ai_integration",
    "07_AI_NLME_Refit"
  )

  if (!dir.exists(root)) {
    stop(
      "AI07 directory was not found: ",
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

    fit_path <- file.path(
      run_dir,
      "Fits",
      "ai07_informed_fit.rds"
    )

    selected_path <- file.path(
      run_dir,
      "Tables",
      "ai07_selected_relationships.csv"
    )

    data_path <- file.path(
      run_dir,
      "Data",
      "ai07_model_input_transformed.csv"
    )

    required <- c(
      fit_path,
      selected_path,
      data_path
    )

    if (all(
      file.exists(required)
    )) {

      return(
        list(
          run_dir = run_dir,
          fit_path = fit_path,
          selected_path = selected_path,
          data_path = data_path
        )
      )
    }
  }

  stop(
    "No completed AI07 nlmixr2 run was found."
  )
}


.ai8_unique_run_dir <- function(root) {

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


.ai8_manifest <- function(root) {

  files <- list.files(
    root,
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
        nchar(root) + 2L
      ),
    size_bytes =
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


.ai8_source_diagnostics <- function(
    ai07_run) {

  candidates <- c(
    "Tables/ai07_model_comparison.csv",
    "Tables/ai07_joint_lrt.csv",
    "Tables/ai07_covariate_effect_estimates.csv",
    "Tables/ai07_eta_summary.csv",
    "Tables/ai07_eta_shrinkage.csv"
  )

  paths <- file.path(
    ai07_run,
    candidates
  )

  data.frame(
    diagnostic =
      candidates,
    path =
      paths,
    exists =
      file.exists(paths),
    md5 =
      vapply(
        paths,
        function(path) {

          if (!file.exists(path)) {
            return("")
          }

          unname(
            tools::md5sum(path)
          )
        },
        character(1)
      ),
    stringsAsFactors = FALSE
  )
}


.ai8_rename_figures <- function(
    figures_dir) {

  files <- list.files(
    figures_dir,
    full.names = TRUE
  )

  if (!length(files)) {
    return(character())
  }

  renamed <- character()

  for (old in files) {

    new_name <- sub(
      "^scm_npde_",
      "ai08_npde_",
      basename(old)
    )

    new <- file.path(
      figures_dir,
      new_name
    )

    if (!identical(
      normalizePath(
        old,
        winslash = "/",
        mustWork = FALSE
      ),
      normalizePath(
        new,
        winslash = "/",
        mustWork = FALSE
      )
    )) {

      ok <- file.rename(
        old,
        new
      )

      if (!ok) {
        file.copy(
          old,
          new,
          overwrite = TRUE
        )

        unlink(old)
      }
    }

    renamed <- c(
      renamed,
      new
    )
  }

  renamed
}


.ai8_run <- function(
    app_root,
    project_name,
    n_sim = 20,
    seed = 20260822) {

  .ai8_require_backends(
    app_root
  )

  n_sim <- as.integer(
    n_sim
  )

  seed <- as.integer(
    seed
  )

  if (
    !is.finite(n_sim) ||
    n_sim < 2L
  ) {
    stop(
      "AI08 NPDE n_sim must be at least 2."
    )
  }

  if (!is.finite(seed)) {
    stop(
      "AI08 requires a finite random seed."
    )
  }


  # ----------------------------------------------------------
  # Load completed AI07 model
  # ----------------------------------------------------------

  ai07 <- .ai8_latest_ai07(
    app_root,
    project_name
  )

  fit <- readRDS(
    ai07$fit_path
  )

  if (!inherits(
    fit,
    "nlmixr2FitCore"
  )) {
    stop(
      "AI08 source AI07 fit is not a successful nlmixr2 fit."
    )
  }

  selected <- utils::read.csv(
    ai07$selected_path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  if (!nrow(selected)) {
    stop(
      "AI08 source AI07 selected relationship table is empty."
    )
  }

  model_data <- utils::read.csv(
    ai07$data_path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )


  # ----------------------------------------------------------
  # Reconstruct Stage 02 design and attach AI07 transforms
  # ----------------------------------------------------------

  prepared <- .cp7_prepare_stage07(
    app_root,
    project_name
  )

  prepared$data <- model_data

  event <- .cp6_prepare_event_data(
    prepared$stage02$data_path
  )

  design_qc <- .cp6_validate_fit_design(
    fit,
    event$obs
  )

  parameters <- .cp6_extract_parameters(
    fit,
    prepared$stage02$selected
  )


  # ----------------------------------------------------------
  # AI07 covariate effects
  # ----------------------------------------------------------

  theta_info <- .cscm_npde_theta_values(
    fit,
    selected
  )

  selected <- theta_info$selected
  theta <- theta_info$theta

  subject_covariates <-
    .cscm_npde_subject_covariates(
      prepared,
      selected
    )


  # ----------------------------------------------------------
  # Output directories
  # ----------------------------------------------------------

  stage_root <- file.path(
    app_root,
    "projects",
    .ai8_slug(project_name),
    "ai_integration",
    "08_AI_Qualification"
  )

  output_dir <- .ai8_unique_run_dir(
    stage_root
  )

  tables_dir <- file.path(
    output_dir,
    "Tables"
  )

  figures_dir <- file.path(
    output_dir,
    "Figures"
  )

  simulations_dir <- file.path(
    output_dir,
    "Simulations"
  )

  for (directory in c(
    tables_dir,
    figures_dir,
    simulations_dir
  )) {

    dir.create(
      directory,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }


  # ----------------------------------------------------------
  # Simulation
  # ----------------------------------------------------------

  cat(
    "\nSimulating ",
    n_sim,
    " replicate datasets for AI08 NPDE...\n",
    sep = ""
  )

  sim_source <- .cscm_npde_simulate(
    obs =
      event$obs,
    dose =
      event$dose,
    parameters =
      parameters,
    subject_covariates =
      subject_covariates,
    selected =
      selected,
    theta =
      theta,
    n_sim =
      n_sim,
    seed =
      seed
  )


  utils::write.csv(
    sim_source,
    file.path(
      simulations_dir,
      "ai08_npde_simulated_observations_long.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # NPDE
  # ----------------------------------------------------------

  observed_npde <- data.frame(

    ID =
      as.numeric(
        event$obs$ID
      ),

    TIME =
      as.numeric(
        event$obs$TIME
      ),

    DV =
      as.numeric(
        event$obs$DV
      ),

    stringsAsFactors =
      FALSE
  )


  simulated_npde <- sim_source[
    order(
      sim_source$SIM_ID,
      sim_source$.obs_index
    ),
    c(
      "ID",
      "TIME",
      "DV_SIM"
    ),
    drop = FALSE
  ]


  names(simulated_npde) <- c(
    "ID",
    "TIME",
    "DV_SIM"
  )


  npde_object <- npde::autonpde(

    namobs =
      observed_npde,

    namsim =
      simulated_npde,

    iid =
      "ID",

    ix =
      "TIME",

    iy =
      "DV",

    boolsave =
      FALSE,

    verbose =
      FALSE,

    calc.npde =
      TRUE,

    calc.npd =
      TRUE,

    decorr.method =
      "cholesky",

    cens.method =
      "cdf",

    detect =
      FALSE,

    ties =
      TRUE,

    header =
      TRUE
  )


  npde_result <- .cp6_extract_npde(
    npde_object
  )


  npde_values <- suppressWarnings(
    as.numeric(
      npde_result$npde
    )
  )


  finite <- is.finite(
    npde_values
  )


  if (!any(finite)) {
    stop(
      "AI08 produced no finite NPDE values."
    )
  }


  gof <- .cp6_extract_gof(
    npde_object
  )


  # The SCM source currently labels this "primary_ties_false"
  # although autonpde() is run with ties=TRUE.
  # AI08 uses the accurate descriptive label only; the
  # calculation is unchanged.

  primary_summary <- .cp6_summary_row(
    npde_values[
      finite
    ],
    "primary_ties_true"
  )


  # ----------------------------------------------------------
  # Prediction reference and observation-level NPDE
  # ----------------------------------------------------------

  pred_mean <- tapply(
    sim_source$DV_SIM,
    as.character(
      sim_source$.obs_index
    ),
    mean
  )


  pred_mean <- as.numeric(
    pred_mean[
      as.character(
        event$obs$.obs_index
      )
    ]
  )


  observation_level <- data.frame(

    ID =
      event$obs$ID,

    TIME =
      event$obs$TIME,

    DV =
      event$obs$DV,

    PRED_SIM_MEAN =
      pred_mean,

    NPDE =
      npde_values,

    stringsAsFactors =
      FALSE
  )


  spearman_time <- suppressWarnings(
    stats::cor(
      observation_level$NPDE,
      observation_level$TIME,
      method = "spearman",
      use = "complete.obs"
    )
  )


  spearman_prediction <- suppressWarnings(
    stats::cor(
      observation_level$NPDE,
      observation_level$PRED_SIM_MEAN,
      method = "spearman",
      use = "complete.obs"
    )
  )


  # ----------------------------------------------------------
  # Qualification rules
  # ----------------------------------------------------------

  expected_n <- nrow(
    event$obs
  )

  actual_n <- sum(
    finite
  )

  npde_mean <-
    primary_summary$npde_mean[1]

  npde_variance <-
    primary_summary$npde_variance[1]

  extreme_pct <-
    primary_summary$abs_npde_gt_3_pct[1]

  global_p <-
    gof$P_GLOBAL[1]


  review_flags <- data.frame(

    diagnostic_item = c(
      "NPDE count equals observation count",
      "Absolute NPDE mean <= 0.10",
      "NPDE variance within 0.80 to 1.25",
      "Global NPDE p-value >= 0.01",
      "Absolute NPDE > 3 <= 1 percent",
      "Absolute Spearman NPDE vs TIME <= 0.20",
      "Absolute Spearman NPDE vs prediction <= 0.20"
    ),

    value = c(

      paste0(
        actual_n,
        "/",
        expected_n
      ),

      format(
        npde_mean,
        digits = 5
      ),

      format(
        npde_variance,
        digits = 5
      ),

      format(
        global_p,
        scientific = TRUE,
        digits = 4
      ),

      paste0(
        format(
          extreme_pct,
          digits = 4
        ),
        "%"
      ),

      format(
        spearman_time,
        digits = 5
      ),

      format(
        spearman_prediction,
        digits = 5
      )
    ),

    flag_for_review = c(

      actual_n != expected_n,

      !is.finite(
        npde_mean
      ) ||
        abs(
          npde_mean
        ) > 0.10,

      !is.finite(
        npde_variance
      ) ||
        npde_variance < 0.80 ||
        npde_variance > 1.25,

      !is.finite(
        global_p
      ) ||
        global_p < 0.01,

      !is.finite(
        extreme_pct
      ) ||
        extreme_pct > 1,

      !is.finite(
        spearman_time
      ) ||
        abs(
          spearman_time
        ) > 0.20,

      !is.finite(
        spearman_prediction
      ) ||
        abs(
          spearman_prediction
        ) > 0.20
    ),

    stringsAsFactors =
      FALSE
  )


  diagnostic_status <-
    if (actual_n == 0L) {

      "FAIL"

    } else if (
      any(
        review_flags$flag_for_review
      )
    ) {

      "REVIEW"

    } else {

      "PASS"
    }


  formal <- n_sim >= 200L


  qualification_status <-
    if (formal) {

      diagnostic_status

    } else {

      "DEVELOPMENT"
    }


  run_type <-
    if (formal) {

      "FORMAL AI-INFORMED QUALIFICATION"

    } else {

      "DEVELOPMENT"
    }


  # ----------------------------------------------------------
  # Qualification summary
  # ----------------------------------------------------------

  summary <- cbind(

    data.frame(

      n_sim =
        n_sim,

      run_type =
        run_type,

      diagnostic_status =
        diagnostic_status,

      qualification_status =
        qualification_status,

      spearman_npde_time =
        spearman_time,

      spearman_npde_prediction =
        spearman_prediction,

      stringsAsFactors =
        FALSE
    ),

    primary_summary[
      ,
      setdiff(
        names(
          primary_summary
        ),
        "analysis"
      ),
      drop = FALSE
    ],

    gof
  )


  # ----------------------------------------------------------
  # Source AI07 diagnostics
  # ----------------------------------------------------------

  source_diagnostics <-
    .ai8_source_diagnostics(
      ai07$run_dir
    )


  source_complete <- all(
    source_diagnostics$exists
  )


  qualification_decision <- data.frame(

    item = c(
      "Project",
      "AI08 run type",
      "NPDE simulations",
      "NPDE diagnostic status",
      "Formal qualification",
      "AI07 diagnostic artifacts present",
      "Final AI08 qualification status",
      "Scientist review required"
    ),

    value = c(
      project_name,
      run_type,
      as.character(
        n_sim
      ),
      diagnostic_status,
      if (formal) "YES" else "NO",
      if (source_complete) "YES" else "NO",
      qualification_status,
      if (
        identical(
          qualification_status,
          "REVIEW"
        )
      ) {
        "YES"
      } else {
        "NO"
      }
    ),

    stringsAsFactors =
      FALSE
  )


  # ----------------------------------------------------------
  # Save tables
  # ----------------------------------------------------------

  utils::write.csv(
    design_qc,
    file.path(
      tables_dir,
      "ai08_npde_design_qc.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    summary,
    file.path(
      tables_dir,
      "ai08_npde_summary.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    gof,
    file.path(
      tables_dir,
      "ai08_npde_gof_tests.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    review_flags,
    file.path(
      tables_dir,
      "ai08_npde_diagnostic_flags.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    observation_level,
    file.path(
      tables_dir,
      "ai08_npde_observation_level.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    source_diagnostics,
    file.path(
      tables_dir,
      "ai08_source_ai07_diagnostics.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    qualification_decision,
    file.path(
      tables_dir,
      "ai08_qualification_decision.csv"
    ),
    row.names = FALSE
  )


  saveRDS(
    npde_object,
    file.path(
      simulations_dir,
      "ai08_npde_primary.rds"
    )
  )


  # ----------------------------------------------------------
  # NPDE figures
  # ----------------------------------------------------------

  .cscm_npde_figures(
    observation_level,
    figures_dir
  )

  figure_paths <-
    .ai8_rename_figures(
      figures_dir
    )


  # ----------------------------------------------------------
  # Lineage
  # ----------------------------------------------------------

  lineage <- data.frame(

    item = c(
      "Project",
      "Source AI07 run",
      "Source AI07 fit",
      "Source AI07 specification",
      "NPDE simulation seed",
      "NPDE simulations",
      "NPDE ties",
      "Formal threshold",
      "Qualification authority"
    ),

    value = c(
      project_name,
      ai07$run_dir,
      ai07$fit_path,
      ai07$selected_path,
      as.character(seed),
      as.character(n_sim),
      "TRUE",
      "n_sim >= 200",
      "Diagnostics plus scientist review"
    ),

    stringsAsFactors =
      FALSE
  )


  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "ai08_lineage.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # README
  # ----------------------------------------------------------

  writeLines(
    c(
      "AI Integration - AI08 Independent Qualification",
      "================================================",
      "",
      paste0(
        "Project: ",
        project_name
      ),
      paste0(
        "Source AI07 run: ",
        basename(
          ai07$run_dir
        )
      ),
      paste0(
        "NPDE simulations: ",
        n_sim
      ),
      paste0(
        "Run type: ",
        run_type
      ),
      paste0(
        "Diagnostic status: ",
        diagnostic_status
      ),
      paste0(
        "Qualification status: ",
        qualification_status
      ),
      "",
      "Qualification rules:",
      "- |NPDE mean| <= 0.10",
      "- NPDE variance 0.80 to 1.25",
      "- Global NPDE p-value >= 0.01",
      "- |NPDE| > 3 in <= 1 percent of observations",
      "- |Spearman NPDE vs TIME| <= 0.20",
      "- |Spearman NPDE vs prediction| <= 0.20",
      "",
      "n_sim < 200 is DEVELOPMENT only.",
      "n_sim >= 200 is formal qualification.",
      "",
      "AI-derived covariates were scientist-approved in AI06",
      "and formally fitted in nlmixr2 during AI07."
    ),
    file.path(
      output_dir,
      "README.txt"
    )
  )


  # ----------------------------------------------------------
  # Manifest
  # ----------------------------------------------------------

  manifest <- .ai8_manifest(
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

    status =
      qualification_status,

    run_type =
      run_type,

    output_dir =
      output_dir,

    source_ai07_run =
      ai07$run_dir,

    object =
      npde_object,

    summary =
      summary,

    gof =
      gof,

    diagnostic_flags =
      review_flags,

    observation_level =
      observation_level,

    simulation_source =
      sim_source,

    figures =
      figure_paths,

    diagnostic_status =
      diagnostic_status,

    qualification_status =
      qualification_status,

    formal =
      formal
  )
}
