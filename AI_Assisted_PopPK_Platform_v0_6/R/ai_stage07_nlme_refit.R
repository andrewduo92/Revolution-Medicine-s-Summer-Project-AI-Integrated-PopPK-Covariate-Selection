# ============================================================
# AI Integration - AI07
# Scientist-approved AI-informed nlmixr2 refit
# ============================================================


.ai7_require_backends <- function(app_root) {

  files <- c(
    "classical_stage04_backend.R",
    "classical_stage05_backend.R",
    "classical_stage06_backend.R",
    "classical_stage07_backend.R",
    "comparison_scm_backend.R"
  )

  for (file in files) {

    source(
      file.path(
        app_root,
        "R",
        file
      ),
      local = .GlobalEnv
    )
  }

  invisible(TRUE)
}



# Compatibility helper required by Classical Stage 07 dependencies.
# Uses the same project-slug convention as AI07.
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


.ai7_slug <- function(x) {

  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai7_latest_ai06 <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai7_slug(project_name),
    "ai_integration",
    "06_AI_Model_Specification"
  )

  if (!dir.exists(root)) {
    stop(
      "AI06 directory was not found: ",
      root
    )
  }

  runs <- sort(
    list.dirs(
      root,
      recursive = FALSE,
      full.names = TRUE
    ),
    decreasing = TRUE
  )

  for (run_dir in runs) {

    path <- file.path(
      run_dir,
      "Tables",
      "ai06_final_specification.csv"
    )

    if (file.exists(path)) {

      return(
        list(
          run_dir = run_dir,
          specification_path = path,
          interaction_path = file.path(
            run_dir,
            "Tables",
            "ai06_final_interactions.csv"
          )
        )
      )
    }
  }

  stop(
    "No finalized AI06 specification was found."
  )
}


.ai7_unique_run_dir <- function(root) {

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


.ai7_model_column <- function(
    parameter,
    covariate,
    index) {

  paste0(
    "AI7_",
    toupper(parameter),
    "_",
    toupper(
      gsub(
        "[^A-Za-z0-9]+",
        "_",
        covariate
      )
    ),
    "_",
    index
  )
}


.ai7_subject_values <- function(
    data,
    covariate) {

  if (!covariate %in% names(data)) {
    stop(
      "AI07 source covariate missing: ",
      covariate
    )
  }

  ids <- unique(
    as.character(
      data$ID
    )
  )

  values <- vapply(
    ids,
    function(id) {

      x <- data[
        as.character(data$ID) == id,
        covariate
      ]

      observed <- unique(
        x[
          !is.na(x)
        ]
      )

      if (length(observed) != 1L) {
        stop(
          paste(
            "AI07 requires one time-invariant value for",
            covariate,
            "in subject",
            id
          )
        )
      }

      observed[[1]]
    },
    FUN.VALUE =
      if (
        is.numeric(data[[covariate]])
      ) {
        numeric(1)
      } else {
        character(1)
      }
  )

  values
}


.ai7_apply_transform <- function(
    data,
    row,
    index) {

  covariate <- as.character(
    row$SOURCE_COVARIATE
  )

  parameter <- tolower(
    as.character(
      row$PARAMETER
    )
  )

  form <- toupper(
    trimws(
      as.character(
        row$SELECTED_FORM
      )
    )
  )

  column <- .ai7_model_column(
    parameter,
    covariate,
    index
  )

  x <- data[[covariate]]

  reference_used <- NA_real_
  scale_used <- NA_real_
  threshold_used <- NA_real_
  level_used <- ""

  if (
    form %in%
      c(
        "POWER_MEDIAN",
        "POWER_CUSTOM",
        "CENTERED_10_MEDIAN",
        "CENTERED_CUSTOM",
        "THRESHOLD"
      )
  ) {

    x_numeric <- suppressWarnings(
      as.numeric(x)
    )

    if (any(
      !is.finite(x_numeric)
    )) {
      stop(
        "Non-finite numeric values for AI07 covariate ",
        covariate
      )
    }
  }

  if (identical(
    form,
    "POWER_MEDIAN"
  )) {

    reference_used <- stats::median(
      .ai7_subject_values(
        data,
        covariate
      )
    )

    if (
      reference_used <= 0 ||
      any(x_numeric <= 0)
    ) {
      stop(
        "POWER_MEDIAN requires positive values for ",
        covariate
      )
    }

    data[[column]] <-
      log(
        x_numeric /
          reference_used
      )
  }


  if (identical(
    form,
    "POWER_CUSTOM"
  )) {

    reference_used <- suppressWarnings(
      as.numeric(
        row$REFERENCE_VALUE
      )
    )

    if (
      !is.finite(reference_used) ||
      reference_used <= 0 ||
      any(x_numeric <= 0)
    ) {
      stop(
        "Invalid POWER_CUSTOM specification for ",
        covariate
      )
    }

    data[[column]] <-
      log(
        x_numeric /
          reference_used
      )
  }


  if (identical(
    form,
    "CENTERED_10_MEDIAN"
  )) {

    reference_used <- stats::median(
      .ai7_subject_values(
        data,
        covariate
      )
    )

    scale_used <- 10

    data[[column]] <-
      (
        x_numeric -
          reference_used
      ) / scale_used
  }


  if (identical(
    form,
    "CENTERED_CUSTOM"
  )) {

    reference_used <- suppressWarnings(
      as.numeric(
        row$REFERENCE_VALUE
      )
    )

    scale_used <- suppressWarnings(
      as.numeric(
        row$SCALE_VALUE
      )
    )

    if (
      !is.finite(reference_used) ||
      !is.finite(scale_used) ||
      scale_used <= 0
    ) {
      stop(
        "Invalid CENTERED_CUSTOM specification for ",
        covariate
      )
    }

    data[[column]] <-
      (
        x_numeric -
          reference_used
      ) / scale_used
  }


  if (identical(
    form,
    "THRESHOLD"
  )) {

    threshold_used <- suppressWarnings(
      as.numeric(
        row$SELECTED_THRESHOLD
      )
    )

    if (!is.finite(
      threshold_used
    )) {
      stop(
        "Invalid threshold for ",
        covariate
      )
    }

    data[[column]] <-
      as.numeric(
        x_numeric >
          threshold_used
      )
  }


  if (identical(
    form,
    "BINARY_LEVEL"
  )) {

    level_used <- trimws(
      as.character(
        row$SELECTED_LEVEL
      )
    )

    if (!nzchar(level_used)) {
      stop(
        "BINARY_LEVEL requires SELECTED_LEVEL for ",
        covariate
      )
    }

    data[[column]] <-
      as.numeric(
        as.character(x) ==
          level_used
      )

    if (
      length(
        unique(
          data[[column]]
        )
      ) < 2L
    ) {
      stop(
        paste(
          "BINARY_LEVEL produced no contrast for",
          covariate,
          "level",
          level_used
        )
      )
    }
  }


  if (!column %in% names(data)) {
    stop(
      "Unsupported AI07 selected form: ",
      form
    )
  }


  if (
    any(
      !is.finite(
        data[[column]]
      )
    )
  ) {
    stop(
      "AI07 transform produced non-finite values for ",
      covariate
    )
  }


  selected <- data.frame(
    candidate_id = paste0(
      "AI07_",
      index
    ),
    parameter = parameter,
    covariate = covariate,
    source_covariate = covariate,
    selected_form = form,
    covariate_model_column = column,
    reference_value = reference_used,
    scale_value = scale_used,
    threshold_value = threshold_used,
    level_value = level_used,
    stringsAsFactors = FALSE
  )


  list(
    data = data,
    selected = selected
  )
}


.ai7_prepare_selected <- function(
    prepared,
    specification) {

  data <- prepared$data

  selected_rows <- vector(
    "list",
    nrow(specification)
  )

  for (i in seq_len(
    nrow(specification)
  )) {

    result <- .ai7_apply_transform(
      data,
      specification[
        i,
        ,
        drop = FALSE
      ],
      i
    )

    data <- result$data
    selected_rows[[i]] <-
      result$selected
  }

  list(
    data = data,
    selected = do.call(
      rbind,
      selected_rows
    )
  )
}


.ai7_theta_table <- function(
    fit,
    selected) {

  fixed <- nlmixr2est::fixef(
    fit
  )

  values <- as.numeric(
    fixed
  )

  names(values) <- names(
    fixed
  )

  data.frame(
    parameter =
      selected$parameter,
    covariate =
      selected$covariate,
    selected_form =
      selected$selected_form,
    theta_name =
      selected$theta_name,
    estimate =
      unname(
        values[
          selected$theta_name
        ]
      ),
    stringsAsFactors = FALSE
  )
}


.ai7_run <- function(
    app_root,
    project_name,
    n_vpc = 20,
    vpc_seed = 20260821) {

  .ai7_require_backends(
    app_root
  )

  .cp7_require_packages()

  ai06 <- .ai7_latest_ai06(
    app_root,
    project_name
  )

  specification <- utils::read.csv(
    ai06$specification_path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  prepared <- .cp7_prepare_stage07(
    app_root,
    project_name
  )

  transformed <- .ai7_prepare_selected(
    prepared,
    specification
  )

  prepared$data <- transformed$data

  selected <- transformed$selected

  parameters <- .cp7_extract_parameters(
    prepared$stage02$fit
  )

  base_repeat <- .cp7_fit_base(
    prepared,
    parameters
  )

  built <- .cscm_build_model(
    parameters,
    selected
  )

  selected <- built$selected

  fit <- .cp7_safe_fit(
    built$model,
    prepared$data,
    n_fixed =
      6L +
      nrow(selected)
  )

  if (!inherits(
    fit,
    "nlmixr2FitCore"
  )) {

    msg <- if (
      inherits(
        fit,
        "error"
      )
    ) {
      conditionMessage(fit)
    } else {
      "unknown fitting failure"
    }

    stop(
      "AI07 nlmixr2 fit failed: ",
      msg
    )
  }


  stage_root <- file.path(
    app_root,
    "projects",
    .ai7_slug(project_name),
    "ai_integration",
    "07_AI_NLME_Refit"
  )

  output_dir <- .ai7_unique_run_dir(
    stage_root
  )

  fits_dir <- file.path(
    output_dir,
    "Fits"
  )

  models_dir <- file.path(
    output_dir,
    "Models"
  )

  data_dir <- file.path(
    output_dir,
    "Data"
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

  invisible(
    lapply(
      c(
        fits_dir,
        models_dir,
        data_dir,
        tables_dir,
        figures_dir,
        simulations_dir
      ),
      dir.create,
      recursive = TRUE,
      showWarnings = FALSE
    )
  )


  saveRDS(
    fit,
    file.path(
      fits_dir,
      "ai07_informed_fit.rds"
    )
  )

  saveRDS(
    base_repeat$fit,
    file.path(
      fits_dir,
      "ai07_base_repeat_fit.rds"
    )
  )

  writeLines(
    built$model_text,
    file.path(
      models_dir,
      "ai07_informed_model.R"
    )
  )

  utils::write.csv(
    prepared$data,
    file.path(
      data_dir,
      "ai07_model_input_transformed.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    selected,
    file.path(
      tables_dir,
      "ai07_selected_relationships.csv"
    ),
    row.names = FALSE
  )


  theta <- .ai7_theta_table(
    fit,
    selected
  )

  utils::write.csv(
    theta,
    file.path(
      tables_dir,
      "ai07_covariate_effect_estimates.csv"
    ),
    row.names = FALSE
  )


  comparison <- .cscm_metric_table(
    stage02_fit =
      prepared$stage02$fit,
    base_repeat_fit =
      base_repeat$fit,
    scm_fit =
      fit
  )

  utils::write.csv(
    comparison,
    file.path(
      tables_dir,
      "ai07_model_comparison.csv"
    ),
    row.names = FALSE
  )


  joint_test <- .cscm_joint_test(
    base_repeat_fit =
      base_repeat$fit,
    scm_fit =
      fit,
    n_covariates =
      nrow(selected)
  )

  utils::write.csv(
    joint_test,
    file.path(
      tables_dir,
      "ai07_joint_lrt.csv"
    ),
    row.names = FALSE
  )


  eta_extract <- .cp5_extract_subject_etas(
    fit
  )

  eta_data <- eta_extract$data

  eta_targets <- setdiff(
    names(eta_data),
    "ID"
  )

  eta_summary <- .cp5_eta_summary(
    eta_data,
    eta_targets
  )

  shrinkage <- .cp5_shrinkage(
    fit,
    eta_data,
    eta_targets
  )

  utils::write.csv(
    eta_data,
    file.path(
      tables_dir,
      "ai07_subject_eta_estimates.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    eta_summary,
    file.path(
      tables_dir,
      "ai07_eta_summary.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    shrinkage,
    file.path(
      tables_dir,
      "ai07_eta_shrinkage.csv"
    ),
    row.names = FALSE
  )


  fit_table <- .cp4_observation_fit_table(
    fit
  )

  gof <- .cp4_gof_analysis(
    fit_table = fit_table,
    tables_dir = tables_dir,
    figures_dir = figures_dir
  )


  vpc <- .cp4_vpc_analysis(
    selected_fit = fit,
    fit_table = fit_table,
    n_vpc = as.integer(n_vpc),
    seed = as.integer(vpc_seed),
    tables_dir = tables_dir,
    figures_dir = figures_dir,
    simulations_dir = simulations_dir
  )


  lineage <- data.frame(
    item = c(
      "Project",
      "Source AI06 run",
      "Estimation",
      "Base comparison",
      "Selected relationships",
      "VPC simulations",
      "Automatic covariate retention"
    ),
    value = c(
      project_name,
      ai06$run_dir,
      "FOCEI",
      "Stage 02 / SCM-compatible base repeat",
      nrow(selected),
      as.integer(n_vpc),
      "None - scientist-approved AI06 specification only"
    ),
    stringsAsFactors = FALSE
  )

  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "ai07_lineage.csv"
    ),
    row.names = FALSE
  )


  list(
    status = "COMPLETE",
    output_dir = output_dir,
    fit = fit,
    base_repeat_fit =
      base_repeat$fit,
    selected_relationships =
      selected,
    model_data =
      prepared$data,
    comparison =
      comparison,
    joint_test =
      joint_test,
    theta_estimates =
      theta,
    eta_summary =
      eta_summary,
    shrinkage =
      shrinkage,
    fit_table =
      fit_table,
    gof =
      gof,
    vpc =
      vpc
  )
}
