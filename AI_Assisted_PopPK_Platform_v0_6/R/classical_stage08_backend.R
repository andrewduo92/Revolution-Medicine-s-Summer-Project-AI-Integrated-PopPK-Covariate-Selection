# ============================================================
# Classical PopPK Stage 08
# Qualification / ETA Export
#
# Purpose:
#   Integrate existing Classical qualification evidence.
#   Do NOT refit the model or rerun diagnostics.
#
# Primary model source:
#   Stage 02 selected fit + exact Stage 02 model input.
#
# ETA source:
#   Verified Stage 05 subject-level ETA export.
# ============================================================


.cp8_require_packages <- function() {

  required <- c(
    "nlmixr2est",
    "yaml"
  )

  missing <- required[
    !vapply(
      required,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]

  if (length(missing)) {

    stop(
      paste(
        "Stage 08 requires package(s):",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }

  invisible(TRUE)
}


.cp8_read_csv <- function(path) {

  utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}


.cp8_scalar_text <- function(x) {

  if (
    is.null(x) ||
    !length(x)
  ) {
    return(NA_character_)
  }

  if (
    is.atomic(x)
  ) {

    out <- as.character(
      x[1]
    )

    if (
      is.na(out) ||
      !nzchar(
        trimws(out)
      )
    ) {
      return(NA_character_)
    }

    return(
      trimws(out)
    )
  }

  NA_character_
}


.cp8_status_from_state <- function(
    x,
    stage_number) {

  if (is.null(x)) {
    return("NOT RUN")
  }


  if (isTRUE(x$stale)) {
    return("STALE")
  }


  # Stage 05 explicitly exposes ML/ETA readiness.
  if (
    identical(
      stage_number,
      5L
    ) &&
    !is.null(
      x$ai_pass
    )
  ) {

    return(
      if (
        isTRUE(
          x$ai_pass
        )
      ) {
        "PASS"
      } else {
        "REVIEW"
      }
    )
  }


  if (isTRUE(x$overall_pass)) {
    return("PASS")
  }


  candidates <- c(
    .cp8_scalar_text(
      x$overall_status
    ),
    .cp8_scalar_text(
      x$status
    ),
    .cp8_scalar_text(
      x$assessment
    )
  )


  candidates <- candidates[
    !is.na(candidates)
  ]


  if (!length(candidates)) {

    if (
      identical(
        x$overall_pass,
        FALSE
      )
    ) {
      return("REVIEW")
    }

    return("REVIEW")
  }


  value <- toupper(
    candidates[1]
  )


  if (
    grepl(
      "PASS",
      value,
      fixed = TRUE
    )
  ) {
    return("PASS")
  }


  if (
    grepl(
      "REVIEW",
      value,
      fixed = TRUE
    )
  ) {
    return("REVIEW")
  }


  if (
    grepl(
      "DEVELOPMENT",
      value,
      fixed = TRUE
    )
  ) {
    return("DEVELOPMENT")
  }


  if (
    grepl(
      "STALE",
      value,
      fixed = TRUE
    )
  ) {
    return("STALE")
  }


  if (
    grepl(
      "ERROR",
      value,
      fixed = TRUE
    ) ||
    grepl(
      "FAIL",
      value,
      fixed = TRUE
    )
  ) {
    return("FAIL")
  }


  if (
    grepl(
      "COMPLETE",
      value,
      fixed = TRUE
    ) ||
    grepl(
      "READY",
      value,
      fixed = TRUE
    )
  ) {
    return("PASS")
  }


  "REVIEW"
}


.cp8_stage_summary <- function(state) {

  data.frame(

    stage = c(
      "03 Parameter Uncertainty / Bootstrap",
      "04 Model Diagnostics - GOF / VPC",
      "05 ETA / Shrinkage",
      "06 NPDE",
      "07 SCM"
    ),

    status = c(
      .cp8_status_from_state(
        state$stage03,
        3L
      ),

      .cp8_status_from_state(
        state$stage04,
        4L
      ),

      .cp8_status_from_state(
        state$stage05,
        5L
      ),

      .cp8_status_from_state(
        state$stage06,
        6L
      ),

      .cp8_status_from_state(
        state$stage07,
        7L
      )
    ),

    stringsAsFactors = FALSE
  )
}


.cp8_integrated_status <- function(
    stage_summary) {

  status <- toupper(
    as.character(
      stage_summary$status
    )
  )


  if (
    any(
      status %in%
        c(
          "NOT RUN",
          "STALE",
          "DEVELOPMENT",
          "INCOMPLETE"
        )
    )
  ) {

    return("INCOMPLETE")
  }


  if (
    any(
      status %in%
        c(
          "FAIL",
          "ERROR",
          "NOT QUALIFIED"
        )
    )
  ) {

    return("NOT QUALIFIED")
  }


  if (
    any(
      status ==
        "REVIEW"
    )
  ) {

    return("REVIEW REQUIRED")
  }


  if (
    length(status) &&
    all(
      status ==
        "PASS"
    )
  ) {

    return("QUALIFIED")
  }


  "REVIEW REQUIRED"
}


.cp8_extract_parameters <- function(fit) {

  fixed <- tryCatch(
    nlmixr2est::fixef(fit),
    error = function(e) NULL
  )


  if (
    is.null(fixed) ||
    !length(fixed)
  ) {

    stop(
      "Could not extract fixed effects from the selected Stage 02 fit."
    )
  }


  names_fixed <- names(fixed)


  model_scale <- as.numeric(
    fixed
  )


  natural_scale <- model_scale


  transform_names <- c(
    "tka",
    "tcl",
    "tvc",
    "tq",
    "tvp"
  )


  idx <- names_fixed %in%
    transform_names


  natural_scale[idx] <-
    exp(
      model_scale[idx]
    )


  display_name <- names_fixed

  replacements <- c(
    tka = "KA",
    tcl = "CL",
    tvc = "Vc",
    tq = "Q",
    tvp = "Vp",
    "prop.sd" = "prop.sd"
  )


  for (
    nm in names(
      replacements
    )
  ) {

    display_name[
      names_fixed == nm
    ] <- replacements[[nm]]
  }


  parameter_table <- data.frame(

    parameter =
      display_name,

    model_parameter_name =
      names_fixed,

    estimate_model_scale =
      model_scale,

    estimate_natural_scale =
      natural_scale,

    source =
      "Stage02_selected_fit_fixef",

    stringsAsFactors = FALSE
  )


  omega <- tryCatch(
    as.matrix(
      fit$omega
    ),
    error = function(e) NULL
  )


  if (
    !is.null(omega) &&
    length(omega)
  ) {

    rn <- tolower(
      rownames(omega)
    )

    rn <- gsub(
      "[.]",
      "_",
      rn
    )


    rownames(omega) <- rn
    colnames(omega) <- rn


    omega_rows <- data.frame(

      parameter = c(
        "omega_eta_cl_var",
        "omega_eta_vc_var"
      ),

      model_parameter_name = c(
        "eta_cl variance",
        "eta_vc variance"
      ),

      estimate_model_scale = c(
        if (
          "eta_cl" %in%
          rownames(omega)
        ) {
          omega[
            "eta_cl",
            "eta_cl"
          ]
        } else {
          NA_real_
        },

        if (
          "eta_vc" %in%
          rownames(omega)
        ) {
          omega[
            "eta_vc",
            "eta_vc"
          ]
        } else {
          NA_real_
        }
      ),

      estimate_natural_scale = c(
        if (
          "eta_cl" %in%
          rownames(omega)
        ) {
          omega[
            "eta_cl",
            "eta_cl"
          ]
        } else {
          NA_real_
        },

        if (
          "eta_vc" %in%
          rownames(omega)
        ) {
          omega[
            "eta_vc",
            "eta_vc"
          ]
        } else {
          NA_real_
        }
      ),

      source =
        "Stage02_selected_fit_omega",

      stringsAsFactors = FALSE
    )


    parameter_table <- rbind(
      parameter_table,
      omega_rows
    )
  }


  parameter_table
}


.cp8_fit_statistics <- function(
    fit,
    model_data) {

  safe <- function(expr) {

    tryCatch(
      as.numeric(expr),
      error = function(e) NA_real_
    )
  }


  data.frame(

    metric = c(
      "OBJF",
      "AIC",
      "BIC",
      "logLik",
      "minus2_logLik",
      "n_records",
      "n_subjects",
      "n_observations",
      "n_doses"
    ),

    value = c(

      safe(
        fit$objf
      ),

      safe(
        stats::AIC(fit)
      ),

      safe(
        stats::BIC(fit)
      ),

      safe(
        stats::logLik(fit)
      ),

      -2 *
        safe(
          stats::logLik(fit)
        ),

      nrow(
        model_data
      ),

      length(
        unique(
          model_data$ID
        )
      ),

      sum(
        model_data$EVID == 0 &
        model_data$MDV == 0,
        na.rm = TRUE
      ),

      sum(
        model_data$EVID == 1,
        na.rm = TRUE
      )
    ),

    stringsAsFactors = FALSE
  )
}


.cp8_find_column <- function(
    names_in,
    requested) {

  normalize <- function(x) {

    gsub(
      "[^a-z0-9]",
      "",
      tolower(
        as.character(x)
      )
    )
  }


  pos <- match(
    normalize(requested),
    normalize(names_in)
  )


  if (is.na(pos)) {
    return(NA_character_)
  }


  names_in[
    pos
  ]
}


.cp8_prepare_eta_export <- function(
    stage05,
    model_data) {

  if (
    is.null(stage05) ||
    is.null(
      stage05$output_dir
    )
  ) {

    stop(
      paste(
        "Stage 05 ETA / Shrinkage output is required",
        "before Stage 08 ETA export."
      )
    )
  }


  if (isTRUE(stage05$stale)) {

    stop(
      paste(
        "Stage 05 ETA / Shrinkage results are stale relative",
        "to the current model lineage.",
        "Rerun Stage 05 before creating the final ETA export."
      )
    )
  }


  eta_path <- file.path(
    stage05$output_dir,
    "Exports",
    "stage05_subject_eta_estimates.csv"
  )


  if (!file.exists(eta_path)) {

    stop(
      paste(
        "Stage 05 subject ETA export was not found:",
        eta_path
      )
    )
  }


  eta_raw <- .cp8_read_csv(
    eta_path
  )


  id_col <- .cp8_find_column(
    names(eta_raw),
    "ID"
  )

  eta_cl_col <- .cp8_find_column(
    names(eta_raw),
    "ETA_CL"
  )

  eta_vc_col <- .cp8_find_column(
    names(eta_raw),
    "ETA_VC"
  )


  if (
    any(
      is.na(
        c(
          id_col,
          eta_cl_col,
          eta_vc_col
        )
      )
    )
  ) {

    stop(
      paste(
        "Could not identify ID, ETA_CL, and ETA_VC",
        "in the Stage 05 subject ETA export."
      )
    )
  }


  eta <- data.frame(

    ID =
      eta_raw[[
        id_col
      ]],

    ETA_CL =
      suppressWarnings(
        as.numeric(
          eta_raw[[
            eta_cl_col
          ]]
        )
      ),

    ETA_VC =
      suppressWarnings(
        as.numeric(
          eta_raw[[
            eta_vc_col
          ]]
        )
      ),

    stringsAsFactors = FALSE
  )


  eta <- eta[
    !is.na(
      eta$ID
    ),
    ,
    drop = FALSE
  ]


  eta <- unique(
    eta
  )


  if (
    anyDuplicated(
      eta$ID
    )
  ) {

    stop(
      paste(
        "Multiple distinct ETA pairs were found",
        "for one or more subject IDs."
      )
    )
  }


  expected_subjects <-
    length(
      unique(
        model_data$ID
      )
    )


  if (
    nrow(eta) !=
    expected_subjects
  ) {

    stop(
      paste(
        "ETA export subject count does not match",
        "the Stage 02 modeling dataset.",
        "ETA rows:",
        nrow(eta),
        "Stage 02 subjects:",
        expected_subjects
      )
    )
  }


  if (
    anyNA(
      eta
    ) ||
    any(
      !is.finite(
        eta$ETA_CL
      )
    ) ||
    any(
      !is.finite(
        eta$ETA_VC
      )
    )
  ) {

    stop(
      paste(
        "Stage 08 ETA export contains missing",
        "or non-finite values."
      )
    )
  }


  eta <- eta[
    order(
      eta$ID
    ),
    ,
    drop = FALSE
  ]


  eta_qc <- data.frame(

    metric = c(
      "n_rows",
      "n_unique_subjects",
      "duplicate_subject_ids",
      "missing_ID",
      "missing_ETA_CL",
      "missing_ETA_VC",
      "nonfinite_ETA_CL",
      "nonfinite_ETA_VC",
      "ETA_CL_mean",
      "ETA_CL_sd",
      "ETA_CL_min",
      "ETA_CL_max",
      "ETA_VC_mean",
      "ETA_VC_sd",
      "ETA_VC_min",
      "ETA_VC_max"
    ),

    value = c(
      nrow(eta),
      length(
        unique(
          eta$ID
        )
      ),
      sum(
        duplicated(
          eta$ID
        )
      ),
      sum(
        is.na(
          eta$ID
        )
      ),
      sum(
        is.na(
          eta$ETA_CL
        )
      ),
      sum(
        is.na(
          eta$ETA_VC
        )
      ),
      sum(
        !is.finite(
          eta$ETA_CL
        )
      ),
      sum(
        !is.finite(
          eta$ETA_VC
        )
      ),
      mean(
        eta$ETA_CL
      ),
      stats::sd(
        eta$ETA_CL
      ),
      min(
        eta$ETA_CL
      ),
      max(
        eta$ETA_CL
      ),
      mean(
        eta$ETA_VC
      ),
      stats::sd(
        eta$ETA_VC
      ),
      min(
        eta$ETA_VC
      ),
      max(
        eta$ETA_VC
      )
    ),

    stringsAsFactors = FALSE
  )


  list(
    data = eta,
    qc = eta_qc,
    source = eta_path
  )
}


.cp8_unique_run_dir <- function(root) {

  dir.create(
    root,
    recursive = TRUE,
    showWarnings = FALSE
  )


  base <- paste0(
    "run_",
    format(
      Sys.time(),
      "%Y%m%d_%H%M%S"
    )
  )


  path <- file.path(
    root,
    base
  )


  i <- 1L


  while (
    dir.exists(path)
  ) {

    path <- file.path(
      root,
      paste0(
        base,
        "_",
        i
      )
    )

    i <- i + 1L
  }


  dir.create(
    path,
    recursive = TRUE,
    showWarnings = FALSE
  )


  path
}


.cp_run_stage08 <- function(
    app_root,
    project_name,
    dataset_name) {

  .cp8_require_packages()


  if (
    !exists(
      ".cp_restore_classical_project_state",
      mode = "function"
    )
  ) {

    stop(
      paste(
        "Stage 08 requires classical_poppk.R",
        "to be sourced first."
      )
    )
  }


  state <-
    .cp_restore_classical_project_state(
      app_root,
      project_name
    )


  if (is.null(state$stage02)) {

    stop(
      "A completed Stage 02 selected model is required for Stage 08."
    )
  }


  stage02_dir <-
    state$stage02$output_dir


  fit_path <- file.path(
    stage02_dir,
    "Fits",
    "stage02_selected_fit.rds"
  )


  data_path <- file.path(
    stage02_dir,
    "Tables",
    "stage02_model_input.csv"
  )


  selected_path <- file.path(
    stage02_dir,
    "Tables",
    "stage02_selected_model.csv"
  )


  required <- c(
    fit_path,
    data_path,
    selected_path
  )


  missing <- required[
    !file.exists(required)
  ]


  if (length(missing)) {

    stop(
      paste(
        "Required Stage 02 qualification source file(s) missing:",
        paste(
          missing,
          collapse = "; "
        )
      )
    )
  }


  fit <- readRDS(
    fit_path
  )


  model_data <-
    .cp8_read_csv(
      data_path
    )


  selected <-
    .cp8_read_csv(
      selected_path
    )


  if (
    !inherits(
      fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      paste(
        "Stage 02 selected fit is not an nlmixr2 fit.",
        "Class:",
        paste(
          class(fit),
          collapse = ", "
        )
      )
    )
  }


  stage_summary <-
    .cp8_stage_summary(
      state
    )


  integrated_status <-
    .cp8_integrated_status(
      stage_summary
    )


  parameters <-
    .cp8_extract_parameters(
      fit
    )


  fit_statistics <-
    .cp8_fit_statistics(
      fit,
      model_data
    )


  eta <-
    .cp8_prepare_eta_export(
      state$stage05,
      model_data
    )


  n_forward <-
    if (
      !is.null(
        state$stage07
      ) &&
      !is.null(
        state$stage07$n_forward
      )
    ) {

      as.integer(
        state$stage07$n_forward
      )

    } else {

      NA_integer_
    }


  retained_text <-
    if (
      identical(
        integrated_status,
        "QUALIFIED"
      )
    ) {

      "None retained by controlled SCM"

    } else if (
      identical(
        .cp8_status_from_state(
          state$stage07,
          7L
        ),
        "REVIEW"
      )
    ) {

      paste0(
        "None automatically retained; ",
        n_forward,
        " SCM forward candidate(s) require review"
      )

    } else {

      "No automatic covariate retention performed"
    }


  final_model_overview <- data.frame(

    item = c(
      "Model",
      "Absorption",
      "Residual error",
      "IIV",
      "Estimation method",
      "Selected Stage 02 candidate",
      "SCM forward candidates",
      "Covariates retained automatically",
      "Integrated qualification status"
    ),

    value = c(
      "Oral two-compartment model",
      "First-order absorption",

      if (
        "residual_error" %in%
        names(selected)
      ) {
        selected$residual_error[1]
      } else {
        NA_character_
      },

      if (
        "iiv_structure" %in%
        names(selected)
      ) {
        selected$iiv_structure[1]
      } else {
        "CL and Vc"
      },

      "FOCEI",

      if (
        "candidate_id" %in%
        names(selected)
      ) {
        selected$candidate_id[1]
      } else {
        NA_character_
      },

      ifelse(
        is.na(
          n_forward
        ),
        "Not available",
        as.character(
          n_forward
        )
      ),

      retained_text,

      integrated_status
    ),

    stringsAsFactors = FALSE
  )


  decision <-
    switch(

      integrated_status,

      "QUALIFIED" =
        paste(
          "All required Classical qualification stages passed.",
          "The current selected Stage 02 model may be",
          "carried forward as the qualified Classical model."
        ),

      "REVIEW REQUIRED" =
        paste(
          "One or more qualification stages require scientist review.",
          "The current selected model and ETA export are packaged",
          "for review but should not be labeled an",
          "unconditionally qualified final model."
        ),

      "INCOMPLETE" =
        paste(
          "One or more required qualification stages are",
          "missing, stale, or development-only.",
          "Complete those stages before final qualification."
        ),

      "NOT QUALIFIED" =
        paste(
          "At least one required qualification stage did not pass.",
          "The model should not be labeled qualified."
        ),

      paste(
        "Qualification requires scientist review."
      )
    )


  stage_root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "08_Qualification_ETA_Export"
  )


  run_dir <-
    .cp8_unique_run_dir(
      stage_root
    )


  tables_dir <- file.path(
    run_dir,
    "Tables"
  )

  exports_dir <- file.path(
    run_dir,
    "Exports"
  )

  fits_dir <- file.path(
    run_dir,
    "Fits"
  )

  data_dir <- file.path(
    run_dir,
    "Data"
  )

  models_dir <- file.path(
    run_dir,
    "Models"
  )


  dirs <- c(
    tables_dir,
    exports_dir,
    fits_dir,
    data_dir,
    models_dir
  )


  invisible(
    lapply(
      dirs,
      dir.create,
      recursive = TRUE,
      showWarnings = FALSE
    )
  )


  utils::write.csv(
    stage_summary,
    file.path(
      tables_dir,
      "stage08_qualification_stage_summary.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    final_model_overview,
    file.path(
      tables_dir,
      "stage08_final_model_overview.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    parameters,
    file.path(
      tables_dir,
      "stage08_parameter_estimates.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    fit_statistics,
    file.path(
      tables_dir,
      "stage08_fit_statistics.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    eta$qc,
    file.path(
      tables_dir,
      "stage08_eta_export_qc.csv"
    ),
    row.names = FALSE
  )


  qualification_decision <- data.frame(

    item = c(
      "Integrated qualification status",
      "Scientific decision",
      "SCM forward candidates",
      "ETA export status"
    ),

    value = c(
      integrated_status,
      decision,

      ifelse(
        is.na(
          n_forward
        ),
        "Not available",
        as.character(
          n_forward
        )
      ),

      "PASS - verified one row per subject with finite ETA_CL and ETA_VC"
    ),

    stringsAsFactors = FALSE
  )


  utils::write.csv(
    qualification_decision,
    file.path(
      tables_dir,
      "stage08_qualification_decision.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    eta$data,
    file.path(
      exports_dir,
      "stage08_subject_eta_export.csv"
    ),
    row.names = FALSE
  )


  file.copy(
    fit_path,
    file.path(
      fits_dir,
      "stage08_selected_classical_fit.rds"
    ),
    overwrite = TRUE
  )


  file.copy(
    data_path,
    file.path(
      data_dir,
      "stage08_selected_model_input.csv"
    ),
    overwrite = TRUE
  )


  if (
    !is.null(
      state$stage07
    ) &&
    !is.null(
      state$stage07$forward_candidates
    ) &&
    nrow(
      state$stage07$forward_candidates
    ) > 0
  ) {

    utils::write.csv(
      state$stage07$forward_candidates,
      file.path(
        tables_dir,
        "stage08_scm_forward_candidates.csv"
      ),
      row.names = FALSE
    )
  }


  spec <- list(

    stage =
      "08_Qualification_ETA_Export",

    project =
      project_name,

    dataset =
      dataset_name,

    modeling_source = list(
      stage02_run =
        stage02_dir,
      selected_fit =
        fit_path,
      model_input =
        data_path
    ),

    eta_source =
      eta$source,

    qualification = list(
      integrated_status =
        integrated_status,
      scm_forward_candidates =
        n_forward,
      decision =
        decision
    ),

    important_note =
      paste(
        "Stage 08 integrates existing qualification evidence.",
        "It does not refit the model or rerun bootstrap,",
        "GOF, VPC, shrinkage, NPDE, or SCM."
      )
  )


  yaml::write_yaml(
    spec,
    file.path(
      models_dir,
      "stage08_qualification_spec.yml"
    )
  )


  readme <- c(
    "Classical PopPK Stage 08 - Qualification / ETA Export",
    "",
    paste0(
      "Project: ",
      project_name
    ),
    paste0(
      "Dataset: ",
      dataset_name
    ),
    paste0(
      "Integrated qualification status: ",
      integrated_status
    ),
    "",
    decision,
    "",
    paste0(
      "ETA source: ",
      eta$source
    ),
    "",
    paste0(
      "Stage 02 selected fit: ",
      fit_path
    )
  )


  writeLines(
    readme,
    file.path(
      run_dir,
      "README.txt"
    )
  )


  manifest <- data.frame(

    artifact = list.files(
      run_dir,
      recursive = TRUE,
      full.names = FALSE
    ),

    stringsAsFactors = FALSE
  )


  utils::write.csv(
    manifest,
    file.path(
      run_dir,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )


  list(

    selected_candidate =
      if (
        "candidate_id" %in%
        names(selected)
      ) {
        as.character(
          selected$candidate_id[1]
        )
      } else {
        NA_character_
      },

    qualification_status =
      integrated_status,

    overall_status =
      integrated_status,

    overall_pass =
      identical(
        integrated_status,
        "QUALIFIED"
      ),

    decision =
      decision,

    n_forward =
      n_forward,

    stage_summary =
      stage_summary,

    final_model_overview =
      final_model_overview,

    parameters =
      parameters,

    fit_statistics =
      fit_statistics,

    eta_export =
      eta$data,

    eta_qc =
      eta$qc,

    eta_source =
      eta$source,

    output_dir =
      run_dir,

    stage02_run =
      stage02_dir
  )
}
