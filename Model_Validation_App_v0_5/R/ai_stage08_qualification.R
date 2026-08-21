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



# ============================================================
# AI08 frozen AI07 final-model intake
#
# The redesigned AI08 workflow consumes the exact model frozen
# by AI07. It does not select or reconstruct a different model.
# ============================================================


.ai8_latest_frozen_ai07 <- function(
    app_root,
    project_name) {

  root <-
    file.path(
      app_root,
      "projects",
      .ai8_slug(
        project_name
      ),
      "ai_integration",
      "07_AI_NLME_Refit"
    )


  if (!dir.exists(root)) {

    stop(
      "AI07 NLME campaign directory was not found."
    )
  }


  campaigns <-
    list.dirs(
      root,
      recursive = FALSE,
      full.names = TRUE
    )


  campaigns <-
    campaigns[
      grepl(
        "^campaign_",
        basename(
          campaigns
        )
      )
    ]


  if (!length(campaigns)) {

    stop(
      "No AI07 campaign directories were found."
    )
  }


  mtimes <-
    file.info(
      campaigns
    )$mtime


  campaigns <-
    campaigns[
      order(
        mtimes,
        decreasing = TRUE,
        na.last = TRUE
      )
    ]


  for (
    campaign_root in campaigns
  ) {

    campaign_tables <-
      file.path(
        campaign_root,
        "Tables"
      )


    final_root <-
      file.path(
        campaign_root,
        "Final_Model"
      )


    selection_path <-
      file.path(
        campaign_tables,
        "ai07_final_model_selection.csv"
      )


    specification_path <-
      file.path(
        campaign_tables,
        "ai07_final_model_specification.csv"
      )


    frozen_fit_path <-
      file.path(
        final_root,
        "Fits",
        "ai07_final_fit.rds"
      )


    frozen_model_path <-
      file.path(
        final_root,
        "Models",
        "ai07_final_model.R"
      )


    lineage_path <-
      file.path(
        final_root,
        "Tables",
        "ai07_final_model_lineage.csv"
      )


    if (
      !file.exists(selection_path) ||
      !file.exists(specification_path) ||
      !file.exists(frozen_fit_path)
    ) {

      next
    }


    selection <-
      tryCatch(
        utils::read.csv(
          selection_path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error =
          function(e) NULL
      )


    specification <-
      tryCatch(
        utils::read.csv(
          specification_path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error =
          function(e) NULL
      )


    if (
      is.null(selection) ||
      !nrow(selection) ||
      is.null(specification) ||
      !nrow(specification)
    ) {

      next
    }


    if (
      !"MODEL_ID" %in%
        names(selection)
    ) {

      next
    }


    if (
      "AI08_STATUS" %in%
        names(selection)
    ) {

      status <-
        toupper(
          trimws(
            as.character(
              selection$AI08_STATUS[1]
            )
          )
        )


      if (
        !identical(
          status,
          "READY FOR AI08"
        )
      ) {

        next
      }
    }


    fit <-
      tryCatch(
        readRDS(
          frozen_fit_path
        ),
        error =
          function(e) NULL
      )


    if (
      is.null(fit) ||
      !inherits(
        fit,
        "nlmixr2FitCore"
      )
    ) {

      next
    }


    return(
      list(

        campaign_root =
          campaign_root,

        campaign_name =
          basename(
            campaign_root
          ),

        final_root =
          final_root,

        selection_path =
          selection_path,

        specification_path =
          specification_path,

        frozen_fit_path =
          frozen_fit_path,

        frozen_model_path =
          if (
            file.exists(
              frozen_model_path
            )
          ) {
            frozen_model_path
          } else {
            ""
          },

        lineage_path =
          if (
            file.exists(
              lineage_path
            )
          ) {
            lineage_path
          } else {
            ""
          },

        selection =
          selection,

        specification =
          specification,

        fit =
          fit
      )
    )
  }


  stop(
    paste(
      "No frozen AI07 final model with status",
      "'READY FOR AI08' was found."
    )
  )
}


# ============================================================
# AI08 qualification workspace
#
# Initialization performs NO qualification calculation.
#
# It only:
#   - identifies the frozen AI07 final model,
#   - creates a stable qualification directory,
#   - freezes/copies lineage inputs,
#   - writes qualification configuration,
#   - initializes persistent component status.
# ============================================================


.ai8_initialize_qualification <- function(
    app_root,
    project_name,
    intensity = "DEVELOPMENT",
    n_vpc = NULL,
    n_npde = NULL,
    n_bootstrap = NULL) {

  intensity <-
    toupper(
      trimws(
        as.character(
          intensity
        )
      )
    )


  if (
    !intensity %in%
      c(
        "DEVELOPMENT",
        "FORMAL"
      )
  ) {

    stop(
      "AI08 intensity must be DEVELOPMENT or FORMAL."
    )
  }


  # ----------------------------------------------------------
  # Recommended defaults
  # ----------------------------------------------------------

  if (
    is.null(n_vpc) ||
    !length(n_vpc)
  ) {

    n_vpc <-
      if (
        identical(
          intensity,
          "FORMAL"
        )
      ) {
        500L
      } else {
        100L
      }
  }


  if (
    is.null(n_npde) ||
    !length(n_npde)
  ) {

    n_npde <-
      if (
        identical(
          intensity,
          "FORMAL"
        )
      ) {
        500L
      } else {
        100L
      }
  }


  if (
    is.null(n_bootstrap) ||
    !length(n_bootstrap)
  ) {

    n_bootstrap <-
      if (
        identical(
          intensity,
          "FORMAL"
        )
      ) {
        500L
      } else {
        100L
      }
  }


  n_vpc <-
    as.integer(
      n_vpc
    )


  n_npde <-
    as.integer(
      n_npde
    )


  n_bootstrap <-
    as.integer(
      n_bootstrap
    )


  for (
    value in c(
      n_vpc,
      n_npde,
      n_bootstrap
    )
  ) {

    if (
      !is.finite(value) ||
      value < 2L
    ) {

      stop(
        "AI08 simulation/bootstrap counts must be at least 2."
      )
    }
  }


  # ----------------------------------------------------------
  # Frozen AI07 final model
  # ----------------------------------------------------------

  ai07 <-
    .ai8_latest_frozen_ai07(
      app_root =
        app_root,
      project_name =
        project_name
    )


  selection <-
    ai07$selection


  model_id <-
    trimws(
      as.character(
        selection$MODEL_ID[1]
      )
    )


  if (!nzchar(model_id)) {

    stop(
      "Frozen AI07 final-model record has no MODEL_ID."
    )
  }


  # ----------------------------------------------------------
  # Stable AI08 workspace tied to exact AI07 campaign + model
  # ----------------------------------------------------------

  stage_root <-
    file.path(
      app_root,
      "projects",
      .ai8_slug(
        project_name
      ),
      "ai_integration",
      "08_AI_Qualification"
    )


  workspace_name <-
    paste0(
      "qualification_",
      .ai8_slug(
        model_id
      ),
      "_",
      .ai8_slug(
        ai07$campaign_name
      )
    )


  qualification_root <-
    file.path(
      stage_root,
      workspace_name
    )


  fits_dir <-
    file.path(
      qualification_root,
      "Fits"
    )


  models_dir <-
    file.path(
      qualification_root,
      "Models"
    )


  tables_dir <-
    file.path(
      qualification_root,
      "Tables"
    )


  figures_dir <-
    file.path(
      qualification_root,
      "Figures"
    )


  simulations_dir <-
    file.path(
      qualification_root,
      "Simulations"
    )


  bootstrap_dir <-
    file.path(
      qualification_root,
      "Bootstrap"
    )


  for (
    directory in c(
      qualification_root,
      fits_dir,
      models_dir,
      tables_dir,
      figures_dir,
      simulations_dir,
      bootstrap_dir
    )
  ) {

    dir.create(
      directory,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }


  # ----------------------------------------------------------
  # Freeze exact AI07 inputs inside AI08
  # ----------------------------------------------------------

  ai08_fit_path <-
    file.path(
      fits_dir,
      "ai08_source_final_fit.rds"
    )


  file.copy(
    ai07$frozen_fit_path,
    ai08_fit_path,
    overwrite = TRUE
  )


  if (
    nzchar(
      ai07$frozen_model_path
    ) &&
    file.exists(
      ai07$frozen_model_path
    )
  ) {

    file.copy(
      ai07$frozen_model_path,
      file.path(
        models_dir,
        "ai08_source_final_model.R"
      ),
      overwrite = TRUE
    )
  }


  selection_copy <-
    file.path(
      tables_dir,
      "ai08_source_ai07_final_model_selection.csv"
    )


  specification_copy <-
    file.path(
      tables_dir,
      "ai08_source_ai07_final_model_specification.csv"
    )


  utils::write.csv(
    selection,
    selection_copy,
    row.names = FALSE
  )


  utils::write.csv(
    ai07$specification,
    specification_copy,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Qualification configuration
  # ----------------------------------------------------------

  configuration <-
    data.frame(

      item =
        c(
          "Project",
          "AI07 campaign",
          "Frozen AI07 model",
          "Qualification intensity",
          "VPC simulations",
          "NPDE simulations",
          "Bootstrap replicates",
          "Automatic model selection",
          "Qualification decision authority"
        ),

      value =
        c(
          project_name,
          ai07$campaign_name,
          model_id,
          intensity,
          n_vpc,
          n_npde,
          n_bootstrap,
          "None",
          "Scientist"
        ),

      stringsAsFactors =
        FALSE
    )


  configuration_path <-
    file.path(
      tables_dir,
      "ai08_qualification_configuration.csv"
    )


  utils::write.csv(
    configuration,
    configuration_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Persistent qualification component status
  #
  # Do not overwrite completed work if workspace already
  # exists.
  # ----------------------------------------------------------

  status_path <-
    file.path(
      tables_dir,
      "ai08_component_status.csv"
    )


  if (
    file.exists(
      status_path
    )
  ) {

    component_status <-
      utils::read.csv(
        status_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

  } else {

    component_status <-
      data.frame(

        COMPONENT =
          c(
            "FINAL_MODEL_INTAKE",
            "FORMAL_GOF",
            "VPC",
            "BOOTSTRAP",
            "NPDE",
            "PARAMETER_PLAUSIBILITY",
            "OVERALL_QUALIFICATION"
          ),

        STATUS =
          c(
            "COMPLETE",
            "NOT RUN",
            "NOT RUN",
            "NOT RUN",
            "NOT RUN",
            "NOT RUN",
            "INCOMPLETE"
          ),

        DETAIL =
          c(
            paste(
              model_id,
              "frozen from AI07"
            ),
            "",
            "",
            "",
            "",
            "",
            ""
          ),

        COMPLETED_AT =
          c(
            format(
              Sys.time(),
              "%Y-%m-%d %H:%M:%S %Z"
            ),
            "",
            "",
            "",
            "",
            "",
            ""
          ),

        stringsAsFactors =
          FALSE
      )


    utils::write.csv(
      component_status,
      status_path,
      row.names = FALSE
    )
  }


  # ----------------------------------------------------------
  # Qualification lineage
  # ----------------------------------------------------------

  lineage <-
    data.frame(

      item =
        c(
          "Project",
          "Source AI07 campaign",
          "Source AI07 model",
          "Source AI07 final selection",
          "Source AI07 final specification",
          "Source frozen fit",
          "AI08 frozen fit",
          "Qualification workspace",
          "Qualification intensity"
        ),

      value =
        c(
          project_name,
          ai07$campaign_root,
          model_id,
          ai07$selection_path,
          ai07$specification_path,
          ai07$frozen_fit_path,
          ai08_fit_path,
          qualification_root,
          intensity
        ),

      stringsAsFactors =
        FALSE
    )


  lineage_path <-
    file.path(
      tables_dir,
      "ai08_qualification_lineage.csv"
    )


  utils::write.csv(
    lineage,
    lineage_path,
    row.names = FALSE
  )


  list(

    status =
      "AI08 QUALIFICATION READY",

    model_id =
      model_id,

    intensity =
      intensity,

    qualification_root =
      qualification_root,

    fits_dir =
      fits_dir,

    models_dir =
      models_dir,

    tables_dir =
      tables_dir,

    figures_dir =
      figures_dir,

    simulations_dir =
      simulations_dir,

    bootstrap_dir =
      bootstrap_dir,

    configuration_path =
      configuration_path,

    component_status_path =
      status_path,

    lineage_path =
      lineage_path,

    source_selection =
      selection,

    source_specification =
      ai07$specification,

    source_fit_path =
      ai08_fit_path,

    component_status =
      component_status
  )
}



# ============================================================
# AI08 qualification workspace helpers
# ============================================================


.ai8_update_component_status <- function(
    status_path,
    component,
    status,
    detail = "") {

  if (!file.exists(status_path)) {

    stop(
      "AI08 component-status artifact does not exist. ",
      "Initialize AI08 qualification first."
    )
  }


  tab <-
    utils::read.csv(
      status_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  required <-
    c(
      "COMPONENT",
      "STATUS",
      "DETAIL",
      "COMPLETED_AT"
    )


  missing <-
    setdiff(
      required,
      names(tab)
    )


  if (length(missing)) {

    stop(
      paste(
        "AI08 component-status artifact is missing:",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }


  i <-
    match(
      component,
      tab$COMPONENT
    )


  if (is.na(i)) {

    stop(
      "Unknown AI08 qualification component: ",
      component
    )
  }


  tab$STATUS[i] <-
    as.character(
      status
    )


  tab$DETAIL[i] <-
    as.character(
      detail
    )


  tab$COMPLETED_AT[i] <-
    format(
      Sys.time(),
      "%Y-%m-%d %H:%M:%S %Z"
    )


  utils::write.csv(
    tab,
    status_path,
    row.names = FALSE
  )


  invisible(tab)
}


.ai8_current_qualification <- function(
    app_root,
    project_name) {

  ai07 <-
    .ai8_latest_frozen_ai07(
      app_root =
        app_root,
      project_name =
        project_name
    )


  selection <-
    ai07$selection


  if (
    !"MODEL_ID" %in%
      names(selection)
  ) {

    stop(
      "Frozen AI07 final selection has no MODEL_ID."
    )
  }


  model_id <-
    trimws(
      as.character(
        selection$MODEL_ID[1]
      )
    )


  if (!nzchar(model_id)) {

    stop(
      "Frozen AI07 final model ID is empty."
    )
  }


  workspace_name <-
    paste0(
      "qualification_",
      .ai8_slug(
        model_id
      ),
      "_",
      .ai8_slug(
        ai07$campaign_name
      )
    )


  root <-
    file.path(
      app_root,
      "projects",
      .ai8_slug(
        project_name
      ),
      "ai_integration",
      "08_AI_Qualification",
      workspace_name
    )


  tables_dir <-
    file.path(
      root,
      "Tables"
    )


  figures_dir <-
    file.path(
      root,
      "Figures"
    )


  fits_dir <-
    file.path(
      root,
      "Fits"
    )


  simulations_dir <-
    file.path(
      root,
      "Simulations"
    )


  bootstrap_dir <-
    file.path(
      root,
      "Bootstrap"
    )


  status_path <-
    file.path(
      tables_dir,
      "ai08_component_status.csv"
    )


  configuration_path <-
    file.path(
      tables_dir,
      "ai08_qualification_configuration.csv"
    )


  source_fit_path <-
    file.path(
      fits_dir,
      "ai08_source_final_fit.rds"
    )


  if (!dir.exists(root)) {

    stop(
      paste(
        "AI08 qualification workspace does not exist.",
        "Initialize AI08 qualification first."
      )
    )
  }


  if (!file.exists(status_path)) {

    stop(
      paste(
        "AI08 component-status artifact was not found.",
        "Initialize AI08 qualification first."
      )
    )
  }


  if (!file.exists(source_fit_path)) {

    stop(
      "AI08 frozen source fit was not found: ",
      source_fit_path
    )
  }


  list(

    model_id =
      model_id,

    ai07 =
      ai07,

    root =
      root,

    tables_dir =
      tables_dir,

    figures_dir =
      figures_dir,

    fits_dir =
      fits_dir,

    simulations_dir =
      simulations_dir,

    bootstrap_dir =
      bootstrap_dir,

    status_path =
      status_path,

    configuration_path =
      configuration_path,

    source_fit_path =
      source_fit_path
  )
}


# ============================================================
# Formal GOF status interpretation
# ============================================================


.ai8_gof_status <- function(
    interpretation_path) {

  if (!file.exists(interpretation_path)) {

    return(
      list(
        status =
          "REVIEW",
        detail =
          "GOF interpretation artifact was not produced."
      )
    )
  }


  tab <-
    tryCatch(
      utils::read.csv(
        interpretation_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      ),
      error =
        function(e) NULL
    )


  if (
    is.null(tab) ||
    !nrow(tab)
  ) {

    return(
      list(
        status =
          "REVIEW",
        detail =
          "GOF interpretation artifact was empty."
      )
    )
  }


  status_columns <-
    grep(
      "status",
      names(tab),
      ignore.case = TRUE,
      value = TRUE
    )


  if (!length(status_columns)) {

    return(
      list(
        status =
          "REVIEW",
        detail =
          "GOF completed but no status column was found."
      )
    )
  }


  values <-
    unlist(
      lapply(
        status_columns,
        function(nm) {

          as.character(
            tab[[nm]]
          )
        }
      ),
      use.names = FALSE
    )


  values <-
    toupper(
      trimws(
        values
      )
    )


  values <-
    values[
      !is.na(values) &
      nzchar(values)
    ]


  if (!length(values)) {

    return(
      list(
        status =
          "REVIEW",
        detail =
          "GOF completed but no status value was available."
      )
    )
  }


  if (
    any(
      grepl(
        "FAIL|ERROR",
        values
      )
    )
  ) {

    final_status <-
      "FAIL"

  } else if (
    any(
      grepl(
        "REVIEW|WARN",
        values
      )
    )
  ) {

    final_status <-
      "REVIEW"

  } else if (
    any(
      grepl(
        "PASS",
        values
      )
    )
  ) {

    final_status <-
      "PASS"

  } else {

    final_status <-
      "REVIEW"
  }


  list(

    status =
      final_status,

    detail =
      paste(
        unique(values),
        collapse = " / "
      )
  )
}


# ============================================================
# AI08 Formal GOF
#
# Uses the exact frozen AI07 final fit.
#
# NO NLME REFIT.
# NO VPC.
# NO NPDE.
# NO BOOTSTRAP.
# ============================================================


.ai8_run_formal_gof <- function(
    app_root,
    project_name) {

  # ----------------------------------------------------------
  # Load validated diagnostic backends
  # ----------------------------------------------------------

  .ai8_require_backends(
    app_root
  )


  qualification <-
    .ai8_current_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  # ----------------------------------------------------------
  # Load exact frozen final fit
  # ----------------------------------------------------------

  fit <-
    readRDS(
      qualification$source_fit_path
    )


  if (
    !inherits(
      fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "AI08 frozen source fit is not a valid nlmixr2 fit."
    )
  }


  # ----------------------------------------------------------
  # Dedicated Formal GOF artifact directories
  # ----------------------------------------------------------

  gof_tables_dir <-
    file.path(
      qualification$tables_dir,
      "Formal_GOF"
    )


  gof_figures_dir <-
    file.path(
      qualification$figures_dir,
      "Formal_GOF"
    )


  dir.create(
    gof_tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  dir.create(
    gof_figures_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  # ----------------------------------------------------------
  # Observation-level fit table
  # ----------------------------------------------------------

  fit_table <-
    .cp4_observation_fit_table(
      fit
    )


  fit_table_path <-
    file.path(
      gof_tables_dir,
      "ai08_formal_gof_fit_table.csv"
    )


  utils::write.csv(
    fit_table,
    fit_table_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Validated Stage 04 GOF analysis
  # ----------------------------------------------------------

  gof <-
    .cp4_gof_analysis(
      fit_table =
        fit_table,
      tables_dir =
        gof_tables_dir,
      figures_dir =
        gof_figures_dir
    )


  interpretation_path <-
    file.path(
      gof_tables_dir,
      "stage04_gof_interpretation.csv"
    )


  interpreted <-
    .ai8_gof_status(
      interpretation_path
    )


  # ----------------------------------------------------------
  # AI08 compact GOF summary
  # ----------------------------------------------------------

  prediction_path <-
    file.path(
      gof_tables_dir,
      "stage04_gof_prediction_metrics.csv"
    )


  outlier_path <-
    file.path(
      gof_tables_dir,
      "stage04_gof_outlier_summary.csv"
    )


  prediction <-
    if (
      file.exists(
        prediction_path
      )
    ) {

      tryCatch(
        utils::read.csv(
          prediction_path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error =
          function(e) data.frame()
      )

    } else {

      data.frame()
    }


  outliers <-
    if (
      file.exists(
        outlier_path
      )
    ) {

      tryCatch(
        utils::read.csv(
          outlier_path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error =
          function(e) data.frame()
      )

    } else {

      data.frame()
    }


  summary <-
    data.frame(

      MODEL_ID =
        qualification$model_id,

      COMPONENT =
        "FORMAL_GOF",

      STATUS =
        interpreted$status,

      DETAIL =
        interpreted$detail,

      N_OBSERVATIONS =
        if (
          nrow(prediction) &&
          "n" %in%
            names(prediction)
        ) {
          prediction$n[1]
        } else {
          nrow(fit_table)
        },

      PRED_BIAS =
        if (
          nrow(prediction) &&
          "pred_bias" %in%
            names(prediction)
        ) {
          prediction$pred_bias[1]
        } else {
          NA_real_
        },

      PRED_RMSE =
        if (
          nrow(prediction) &&
          "pred_rmse" %in%
            names(prediction)
        ) {
          prediction$pred_rmse[1]
        } else {
          NA_real_
        },

      IPRED_BIAS =
        if (
          nrow(prediction) &&
          "ipred_bias" %in%
            names(prediction)
        ) {
          prediction$ipred_bias[1]
        } else {
          NA_real_
        },

      IPRED_RMSE =
        if (
          nrow(prediction) &&
          "ipred_rmse" %in%
            names(prediction)
        ) {
          prediction$ipred_rmse[1]
        } else {
          NA_real_
        },

      PCT_ABS_CWRES_GT_2 =
        if (
          nrow(outliers) &&
          "percent_abs_cwres_gt_2" %in%
            names(outliers)
        ) {
          outliers$percent_abs_cwres_gt_2[1]
        } else {
          NA_real_
        },

      PCT_ABS_CWRES_GT_3 =
        if (
          nrow(outliers) &&
          "percent_abs_cwres_gt_3" %in%
            names(outliers)
        ) {
          outliers$percent_abs_cwres_gt_3[1]
        } else {
          NA_real_
        },

      COMPLETED_AT =
        format(
          Sys.time(),
          "%Y-%m-%d %H:%M:%S %Z"
        ),

      stringsAsFactors =
        FALSE
    )


  summary_path <-
    file.path(
      qualification$tables_dir,
      "ai08_formal_gof_summary.csv"
    )


  utils::write.csv(
    summary,
    summary_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Persistent component status
  # ----------------------------------------------------------

  .ai8_update_component_status(
    status_path =
      qualification$status_path,
    component =
      "FORMAL_GOF",
    status =
      interpreted$status,
    detail =
      interpreted$detail
  )


  list(

    status =
      interpreted$status,

    model_id =
      qualification$model_id,

    qualification_root =
      qualification$root,

    fit_table_path =
      fit_table_path,

    summary_path =
      summary_path,

    tables_dir =
      gof_tables_dir,

    figures_dir =
      gof_figures_dir,

    summary =
      summary,

    gof =
      gof
  )
}



# ============================================================
# AI08 contextual GOF comparison
#
# M0 base reference versus frozen AI07 final model.
#
# IMPORTANT:
# This comparison is descriptive/contextual.
# AI08 qualification PASS/REVIEW/FAIL remains based on the
# independently evaluated frozen final model.
#
# NO MODEL REFIT.
# ============================================================


.ai8_build_gof_comparison <- function(
    app_root,
    project_name) {

  .ai8_require_backends(
    app_root
  )


  if (
    !requireNamespace(
      "ggplot2",
      quietly = TRUE
    )
  ) {

    stop(
      "AI08 GOF comparison requires package 'ggplot2'."
    )
  }


  qualification <-
    .ai8_current_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  # ----------------------------------------------------------
  # Frozen final model
  # ----------------------------------------------------------

  final_fit <-
    readRDS(
      qualification$source_fit_path
    )


  if (
    !inherits(
      final_fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "AI08 final fit is not a valid nlmixr2 fit."
    )
  }


  # ----------------------------------------------------------
  # M0 base-reference fit from the same AI07 campaign
  # ----------------------------------------------------------

  m0_fit_path <-
    file.path(
      qualification$ai07$campaign_root,
      "Fits",
      "M0_fit.rds"
    )


  if (!file.exists(m0_fit_path)) {

    stop(
      "AI07 M0 base-reference fit was not found: ",
      m0_fit_path
    )
  }


  m0_fit <-
    readRDS(
      m0_fit_path
    )


  if (
    !inherits(
      m0_fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "AI07 M0 reference fit is not a valid nlmixr2 fit."
    )
  }


  # ----------------------------------------------------------
  # Observation-level tables using the same validated GOF
  # extraction used elsewhere in the application.
  # ----------------------------------------------------------

  m0 <-
    .cp4_observation_fit_table(
      m0_fit
    )


  final <-
    .cp4_observation_fit_table(
      final_fit
    )


  if (
    "EVID" %in%
      names(m0)
  ) {

    m0 <-
      m0[
        is.na(m0$EVID) |
        m0$EVID == 0,
        ,
        drop = FALSE
      ]
  }


  if (
    "EVID" %in%
      names(final)
  ) {

    final <-
      final[
        is.na(final$EVID) |
        final$EVID == 0,
        ,
        drop = FALSE
      ]
  }


  required <-
    c(
      "DV",
      "PRED",
      "IPRED"
    )


  missing_m0 <-
    setdiff(
      required,
      names(m0)
    )


  missing_final <-
    setdiff(
      required,
      names(final)
    )


  if (length(missing_m0)) {

    stop(
      paste(
        "M0 GOF table is missing:",
        paste(
          missing_m0,
          collapse = ", "
        )
      )
    )
  }


  if (length(missing_final)) {

    stop(
      paste(
        "Final-model GOF table is missing:",
        paste(
          missing_final,
          collapse = ", "
        )
      )
    )
  }


  final_label <-
    paste0(
      qualification$model_id,
      " Final AI07 Model"
    )


  m0$MODEL <-
    "M0 Base Reference"


  final$MODEL <-
    final_label


  # ----------------------------------------------------------
  # Keep common columns only
  # ----------------------------------------------------------

  common <-
    intersect(
      names(m0),
      names(final)
    )


  m0 <-
    m0[
      ,
      common,
      drop = FALSE
    ]


  final <-
    final[
      ,
      common,
      drop = FALSE
    ]


  comparison <-
    rbind(
      m0,
      final
    )


  comparison$MODEL <-
    factor(
      comparison$MODEL,
      levels =
        c(
          "M0 Base Reference",
          final_label
        )
    )


  comparison_path <-
    file.path(
      qualification$tables_dir,
      "Formal_GOF",
      "ai08_m0_vs_final_gof_observations.csv"
    )


  dir.create(
    dirname(
      comparison_path
    ),
    recursive = TRUE,
    showWarnings = FALSE
  )


  utils::write.csv(
    comparison,
    comparison_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Figure directory
  # ----------------------------------------------------------

  figure_dir <-
    file.path(
      qualification$figures_dir,
      "Formal_GOF"
    )


  dir.create(
    figure_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  # ----------------------------------------------------------
  # Common visual theme
  # ----------------------------------------------------------

  comparison_theme <-
    ggplot2::theme_bw(
      base_size = 12
    ) +
    ggplot2::theme(
      strip.text =
        ggplot2::element_text(
          face = "bold"
        ),
      plot.title =
        ggplot2::element_text(
          face = "bold"
        )
    )


  # ----------------------------------------------------------
  # 1. DV versus PRED
  # ----------------------------------------------------------

  pred_data <-
    comparison[
      is.finite(
        comparison$DV
      ) &
      is.finite(
        comparison$PRED
      ),
      ,
      drop = FALSE
    ]


  p_pred <-
    ggplot2::ggplot(
      pred_data,
      ggplot2::aes(
        x = PRED,
        y = DV
      )
    ) +
    ggplot2::geom_point(
      alpha = 0.45,
      size = 1.5
    ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed"
    ) +
    ggplot2::facet_wrap(
      ~ MODEL,
      nrow = 1,
      scales = "fixed"
    ) +
    ggplot2::labs(
      title =
        paste(
          "AI08 GOF Comparison:",
          "Observed vs Population Prediction"
        ),
      subtitle =
        paste(
          "M0 base reference versus",
          qualification$model_id,
          "frozen final model"
        ),
      x =
        "Population Prediction (PRED)",
      y =
        "Observed Concentration (DV)"
    ) +
    comparison_theme


  pred_path <-
    file.path(
      figure_dir,
      "ai08_gof_comparison_dv_vs_pred.png"
    )


  ggplot2::ggsave(
    filename =
      pred_path,
    plot =
      p_pred,
    width =
      11,
    height =
      5,
    dpi =
      160
  )


  # ----------------------------------------------------------
  # 2. DV versus IPRED
  # ----------------------------------------------------------

  ipred_data <-
    comparison[
      is.finite(
        comparison$DV
      ) &
      is.finite(
        comparison$IPRED
      ),
      ,
      drop = FALSE
    ]


  p_ipred <-
    ggplot2::ggplot(
      ipred_data,
      ggplot2::aes(
        x = IPRED,
        y = DV
      )
    ) +
    ggplot2::geom_point(
      alpha = 0.45,
      size = 1.5
    ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed"
    ) +
    ggplot2::facet_wrap(
      ~ MODEL,
      nrow = 1,
      scales = "fixed"
    ) +
    ggplot2::labs(
      title =
        paste(
          "AI08 GOF Comparison:",
          "Observed vs Individual Prediction"
        ),
      subtitle =
        paste(
          "M0 base reference versus",
          qualification$model_id,
          "frozen final model"
        ),
      x =
        "Individual Prediction (IPRED)",
      y =
        "Observed Concentration (DV)"
    ) +
    comparison_theme


  ipred_path <-
    file.path(
      figure_dir,
      "ai08_gof_comparison_dv_vs_ipred.png"
    )


  ggplot2::ggsave(
    filename =
      ipred_path,
    plot =
      p_ipred,
    width =
      11,
    height =
      5,
    dpi =
      160
  )


  # ----------------------------------------------------------
  # 3. CWRES versus PRED
  # ----------------------------------------------------------

  cwres_path <-
    ""


  if (
    "CWRES" %in%
      names(comparison)
  ) {

    cwres_data <-
      comparison[
        is.finite(
          comparison$CWRES
        ) &
        is.finite(
          comparison$PRED
        ),
        ,
        drop = FALSE
      ]


    if (nrow(cwres_data)) {

      p_cwres <-
        ggplot2::ggplot(
          cwres_data,
          ggplot2::aes(
            x = PRED,
            y = CWRES
          )
        ) +
        ggplot2::geom_point(
          alpha = 0.45,
          size = 1.5
        ) +
        ggplot2::geom_hline(
          yintercept = 0
        ) +
        ggplot2::geom_hline(
          yintercept =
            c(
              -2,
              2
            ),
          linetype =
            "dashed"
        ) +
        ggplot2::facet_wrap(
          ~ MODEL,
          nrow = 1,
          scales = "fixed"
        ) +
        ggplot2::labs(
          title =
            "AI08 GOF Comparison: CWRES vs PRED",
          subtitle =
            paste(
              "M0 base reference versus",
              qualification$model_id,
              "frozen final model"
            ),
          x =
            "Population Prediction (PRED)",
          y =
            "CWRES"
        ) +
        comparison_theme


      cwres_path <-
        file.path(
          figure_dir,
          "ai08_gof_comparison_cwres_vs_pred.png"
        )


      ggplot2::ggsave(
        filename =
          cwres_path,
        plot =
          p_cwres,
        width =
          11,
        height =
          5,
        dpi =
          160
      )
    }
  }


  # ----------------------------------------------------------
  # Manifest / interpretation
  # ----------------------------------------------------------

  manifest <-
    data.frame(

      FIGURE =
        c(
          "DV_vs_PRED",
          "DV_vs_IPRED",
          "CWRES_vs_PRED"
        ),

      PATH =
        c(
          pred_path,
          ipred_path,
          cwres_path
        ),

      PURPOSE =
        c(
          paste(
            "Contextual comparison of population prediction",
            "fit for M0 versus the frozen final model."
          ),
          paste(
            "Contextual comparison of individual prediction",
            "fit for M0 versus the frozen final model."
          ),
          paste(
            "Contextual comparison of residual behavior",
            "for M0 versus the frozen final model."
          )
        ),

      QUALIFICATION_ROLE =
        rep(
          paste(
            "Descriptive comparison only;",
            "not an independent AI08 PASS/FAIL criterion."
          ),
          3
        ),

      stringsAsFactors =
        FALSE
    )


  manifest_path <-
    file.path(
      qualification$tables_dir,
      "Formal_GOF",
      "ai08_gof_comparison_manifest.csv"
    )


  utils::write.csv(
    manifest,
    manifest_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Quantitative M0 vs Final GOF comparison
  #
  # These metrics are descriptive comparison metrics.
  # M0 remains the BASE REFERENCE and is not independently
  # qualified by AI08.
  #
  # Lower is better for:
  #   PRED RMSE
  #   IPRED RMSE
  #   % |CWRES| > 2
  #   % |CWRES| > 3
  # ----------------------------------------------------------

  .metric_row <-
    function(
      tab,
      model_id,
      role,
      status) {

      dv <-
        suppressWarnings(
          as.numeric(
            tab$DV
          )
        )


      pred <-
        suppressWarnings(
          as.numeric(
            tab$PRED
          )
        )


      ipred <-
        suppressWarnings(
          as.numeric(
            tab$IPRED
          )
        )


      pred_ok <-
        is.finite(dv) &
        is.finite(pred)


      ipred_ok <-
        is.finite(dv) &
        is.finite(ipred)


      pred_error <-
        dv[pred_ok] -
        pred[pred_ok]


      ipred_error <-
        dv[ipred_ok] -
        ipred[ipred_ok]


      pred_bias <-
        if (
          length(
            pred_error
          )
        ) {
          mean(
            pred_error
          )
        } else {
          NA_real_
        }


      pred_rmse <-
        if (
          length(
            pred_error
          )
        ) {
          sqrt(
            mean(
              pred_error^2
            )
          )
        } else {
          NA_real_
        }


      ipred_bias <-
        if (
          length(
            ipred_error
          )
        ) {
          mean(
            ipred_error
          )
        } else {
          NA_real_
        }


      ipred_rmse <-
        if (
          length(
            ipred_error
          )
        ) {
          sqrt(
            mean(
              ipred_error^2
            )
          )
        } else {
          NA_real_
        }


      cwres <-
        if (
          "CWRES" %in%
            names(tab)
        ) {

          suppressWarnings(
            as.numeric(
              tab$CWRES
            )
          )

        } else {

          numeric()
        }


      cwres <-
        cwres[
          is.finite(
            cwres
          )
        ]


      pct_gt_2 <-
        if (
          length(
            cwres
          )
        ) {

          100 *
            mean(
              abs(
                cwres
              ) > 2
            )

        } else {

          NA_real_
        }


      pct_gt_3 <-
        if (
          length(
            cwres
          )
        ) {

          100 *
            mean(
              abs(
                cwres
              ) > 3
            )

        } else {

          NA_real_
        }


      data.frame(

        MODEL_ID =
          model_id,

        ROLE =
          role,

        STATUS =
          status,

        N_OBSERVATIONS =
          sum(
            is.finite(
              dv
            )
          ),

        PRED_BIAS =
          pred_bias,

        PRED_RMSE =
          pred_rmse,

        IPRED_BIAS =
          ipred_bias,

        IPRED_RMSE =
          ipred_rmse,

        PCT_ABS_CWRES_GT_2 =
          pct_gt_2,

        PCT_ABS_CWRES_GT_3 =
          pct_gt_3,

        stringsAsFactors =
          FALSE
      )
    }


  # ----------------------------------------------------------
  # Final-model qualification status
  # ----------------------------------------------------------

  formal_summary_path <-
    file.path(
      qualification$tables_dir,
      "ai08_formal_gof_summary.csv"
    )


  final_gof_status <-
    "FINAL MODEL"


  if (
    file.exists(
      formal_summary_path
    )
  ) {

    formal_summary <-
      tryCatch(
        utils::read.csv(
          formal_summary_path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error =
          function(e) NULL
      )


    if (
      !is.null(
        formal_summary
      ) &&
      nrow(
        formal_summary
      ) &&
      "STATUS" %in%
        names(
          formal_summary
        )
    ) {

      final_gof_status <-
        as.character(
          formal_summary$STATUS[1]
        )
    }
  }


  m0_metrics <-
    .metric_row(
      tab =
        m0,
      model_id =
        "M0",
      role =
        "Base Reference",
      status =
        "REFERENCE"
    )


  final_metrics <-
    .metric_row(
      tab =
        final,
      model_id =
        qualification$model_id,
      role =
        "Final AI07 Model",
      status =
        final_gof_status
    )


  model_comparison_summary <-
    rbind(
      m0_metrics,
      final_metrics
    )


  model_comparison_path <-
    file.path(
      qualification$tables_dir,
      "Formal_GOF",
      "ai08_gof_model_comparison_summary.csv"
    )


  utils::write.csv(
    model_comparison_summary,
    model_comparison_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Improvement versus M0
  #
  # Positive percentage = lower final-model value and
  # therefore improvement for these metrics.
  # ----------------------------------------------------------

  .improvement_pct <-
    function(
      reference,
      final_value) {

      reference <-
        suppressWarnings(
          as.numeric(
            reference
          )
        )


      final_value <-
        suppressWarnings(
          as.numeric(
            final_value
          )
        )


      if (
        !is.finite(
          reference
        ) ||
        !is.finite(
          final_value
        ) ||
        reference <= 0
      ) {

        return(
          NA_real_
        )
      }


      100 *
        (
          reference -
          final_value
        ) /
        reference
    }


  improvement <-
    data.frame(

      METRIC =
        c(
          "PRED RMSE",
          "IPRED RMSE",
          "% |CWRES| > 2",
          "% |CWRES| > 3"
        ),

      M0_VALUE =
        c(
          m0_metrics$PRED_RMSE,
          m0_metrics$IPRED_RMSE,
          m0_metrics$PCT_ABS_CWRES_GT_2,
          m0_metrics$PCT_ABS_CWRES_GT_3
        ),

      FINAL_VALUE =
        c(
          final_metrics$PRED_RMSE,
          final_metrics$IPRED_RMSE,
          final_metrics$PCT_ABS_CWRES_GT_2,
          final_metrics$PCT_ABS_CWRES_GT_3
        ),

      IMPROVEMENT_PCT =
        c(
          .improvement_pct(
            m0_metrics$PRED_RMSE,
            final_metrics$PRED_RMSE
          ),
          .improvement_pct(
            m0_metrics$IPRED_RMSE,
            final_metrics$IPRED_RMSE
          ),
          .improvement_pct(
            m0_metrics$PCT_ABS_CWRES_GT_2,
            final_metrics$PCT_ABS_CWRES_GT_2
          ),
          .improvement_pct(
            m0_metrics$PCT_ABS_CWRES_GT_3,
            final_metrics$PCT_ABS_CWRES_GT_3
          )
        ),

      stringsAsFactors =
        FALSE
    )


  improvement$INTERPRETATION <-
    vapply(
      improvement$IMPROVEMENT_PCT,
      function(x) {

        if (!is.finite(x)) {

          "Not estimable"

        } else if (x > 0) {

          "Improved"

        } else if (x < 0) {

          "Worsened"

        } else {

          "No change"
        }
      },
      character(1)
    )


  improvement_path <-
    file.path(
      qualification$tables_dir,
      "Formal_GOF",
      "ai08_gof_improvement_vs_m0.csv"
    )


  utils::write.csv(
    improvement,
    improvement_path,
    row.names = FALSE
  )


  list(

    status =
      "COMPLETE",

    model_id =
      qualification$model_id,

    comparison_path =
      comparison_path,

    manifest_path =
      manifest_path,

    pred_figure =
      pred_path,

    ipred_figure =
      ipred_path,

    cwres_figure =
      cwres_path
  )
}



# ============================================================
# AI08 VPC helpers
# ============================================================


.ai8_vpc_config_count <- function(
    qualification,
    default = 100L) {

  path <-
    qualification$configuration_path


  if (!file.exists(path)) {

    return(
      as.integer(
        default
      )
    )
  }


  tab <-
    tryCatch(
      utils::read.csv(
        path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      ),
      error =
        function(e) NULL
    )


  if (
    is.null(tab) ||
    !nrow(tab) ||
    !all(
      c(
        "item",
        "value"
      ) %in%
        names(tab)
    )
  ) {

    return(
      as.integer(
        default
      )
    )
  }


  i <-
    match(
      "VPC simulations",
      tab$item
    )


  if (is.na(i)) {

    return(
      as.integer(
        default
      )
    )
  }


  value <-
    suppressWarnings(
      as.integer(
        tab$value[i]
      )
    )


  if (
    !is.finite(value) ||
    value < 2L
  ) {

    return(
      as.integer(
        default
      )
    )
  }


  value
}


# ============================================================
# Interpret validated Stage 04 VPC output
# ============================================================


.ai8_vpc_interpretation_summary <- function(
    tables_dir,
    model_id,
    role,
    n_sim,
    qualification_target = FALSE) {

  path <-
    file.path(
      tables_dir,
      "stage04_vpc_interpretation.csv"
    )


  if (!file.exists(path)) {

    stop(
      "Validated VPC interpretation artifact was not produced: ",
      path
    )
  }


  tab <-
    utils::read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  if (!nrow(tab)) {

    stop(
      "Validated VPC interpretation artifact is empty."
    )
  }


  # ----------------------------------------------------------
  # Identify interpretation columns defensively
  # ----------------------------------------------------------

  normalized_names <-
    tolower(
      gsub(
        "[^a-z0-9]+",
        "_",
        names(tab)
      )
    )


  item_i <-
    match(
      TRUE,
      normalized_names %in%
        c(
          "diagnostic_item",
          "item",
          "diagnostic"
        ),
      nomatch = 0L
    )


  value_i <-
    match(
      TRUE,
      normalized_names %in%
        c(
          "value",
          "result"
        ),
      nomatch = 0L
    )


  status_i <-
    match(
      TRUE,
      normalized_names %in%
        c(
          "status",
          "assessment"
        ),
      nomatch = 0L
    )


  if (
    item_i == 0L ||
    value_i == 0L
  ) {

    stop(
      paste(
        "AI08 could not identify diagnostic-item/value columns",
        "in stage04_vpc_interpretation.csv."
      )
    )
  }


  item <-
    as.character(
      tab[[item_i]]
    )


  value <-
    as.character(
      tab[[value_i]]
    )


  status <-
    if (
      status_i > 0L
    ) {

      as.character(
        tab[[status_i]]
      )

    } else {

      rep(
        "",
        nrow(tab)
      )
    }


  # ----------------------------------------------------------
  # Flexible row extraction
  # ----------------------------------------------------------

  find_row <-
    function(pattern) {

      which(
        grepl(
          pattern,
          item,
          ignore.case = TRUE
        )
      )[1]
    }


  numeric_value <-
    function(index) {

      if (
        !length(index) ||
        is.na(index)
      ) {

        return(
          NA_real_
        )
      }


      x <-
        value[index]


      x <-
        gsub(
          "%",
          "",
          x,
          fixed = TRUE
        )


      m <-
        regexpr(
          "-?[0-9]+(?:\\.[0-9]+)?",
          x,
          perl = TRUE
        )


      if (
        length(m) == 0L ||
        m[1] < 0L
      ) {

        return(
          NA_real_
        )
      }


      suppressWarnings(
        as.numeric(
          regmatches(
            x,
            m
          )
        )
      )
    }


  median_i <-
    find_row(
      "Median observed coverage"
    )


  q05_i <-
    find_row(
      "Observed 5th percentile outside"
    )


  q50_i <-
    find_row(
      "Observed median outside"
    )


  q95_i <-
    find_row(
      "Observed 95th percentile outside"
    )


  overall_i <-
    find_row(
      "Overall VPC status"
    )


  median_coverage <-
    numeric_value(
      median_i
    )


  q05_outside <-
    numeric_value(
      q05_i
    )


  q50_outside <-
    numeric_value(
      q50_i
    )


  q95_outside <-
    numeric_value(
      q95_i
    )


  percentile_values <-
    c(
      q05_outside,
      q50_outside,
      q95_outside
    )


  total_percentile_outside <-
    if (
      any(
        is.finite(
          percentile_values
        )
      )
    ) {

      sum(
        percentile_values[
          is.finite(
            percentile_values
          )
        ]
      )

    } else {

      NA_real_
    }


  coverage_deviation <-
    if (
      is.finite(
        median_coverage
      )
    ) {

      abs(
        median_coverage -
        90
      )

    } else {

      NA_real_
    }


  # ----------------------------------------------------------
  # Validated Stage 04 interpretation
  # ----------------------------------------------------------

  raw_assessment <-
    ""


  if (
    length(overall_i) &&
    !is.na(overall_i)
  ) {

    raw_assessment <-
      paste(
        value[overall_i],
        status[overall_i]
      )

  } else {

    raw_assessment <-
      paste(
        status,
        collapse = " / "
      )
  }


  raw_assessment <-
    trimws(
      raw_assessment
    )


  upper <-
    toupper(
      raw_assessment
    )


  diagnostic_assessment <-
    if (
      grepl(
        "FAIL|ERROR|NOT ACCEPTABLE",
        upper
      )
    ) {

      "FAIL"

    } else if (
      grepl(
        "REVIEW|WARN",
        upper
      )
    ) {

      "REVIEW"

    } else if (
      grepl(
        "ACCEPT|PASS",
        upper
      )
    ) {

      "PASS"

    } else {

      "REVIEW"
    }


  qualification_status <-
    if (
      isTRUE(
        qualification_target
      )
    ) {

      diagnostic_assessment

    } else {

      "REFERENCE"
    }


  data.frame(

    MODEL_ID =
      model_id,

    ROLE =
      role,

    QUALIFICATION_STATUS =
      qualification_status,

    VPC_DIAGNOSTIC_ASSESSMENT =
      diagnostic_assessment,

    N_SIM =
      as.integer(
        n_sim
      ),

    MEDIAN_90PI_COVERAGE_PCT =
      median_coverage,

    ABS_DEVIATION_FROM_90_PCT =
      coverage_deviation,

    Q05_OUTSIDE_ENVELOPE =
      q05_outside,

    Q50_OUTSIDE_ENVELOPE =
      q50_outside,

    Q95_OUTSIDE_ENVELOPE =
      q95_outside,

    TOTAL_PERCENTILE_MISSES =
      total_percentile_outside,

    RAW_INTERPRETATION =
      raw_assessment,

    stringsAsFactors =
      FALSE
  )
}


# ============================================================
# AI08 VPC
#
# M0 = descriptive contextual reference
# Final AI07 model = actual AI08 qualification target
#
# Reuses validated .cp4_vpc_analysis().
#
# NO NLME REFIT.
# ============================================================



# ============================================================
# AI08 VPC log-scale visualization
#
# Uses the already-computed validated Stage 04 VPC summary.
#
# This is VISUALIZATION ONLY:
#   - no model fitting
#   - no simulation
#   - no change to VPC qualification rules
#
# The validated classical Stage 04 backend remains unchanged.
# ============================================================


.ai8_make_vpc_log_plot <- function(
    tables_dir,
    figures_dir,
    model_label) {

  if (
    !requireNamespace(
      "ggplot2",
      quietly = TRUE
    )
  ) {

    stop(
      "AI08 VPC log plot requires package 'ggplot2'."
    )
  }


  summary_path <-
    file.path(
      tables_dir,
      "stage04_vpc_summary.csv"
    )


  if (!file.exists(summary_path)) {

    stop(
      "VPC summary was not found: ",
      summary_path
    )
  }


  tab <-
    utils::read.csv(
      summary_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  required <-
    c(
      "TIME",

      "sim_q05_median",
      "sim_q05_lo",
      "sim_q05_hi",

      "sim_q50_median",
      "sim_q50_lo",
      "sim_q50_hi",

      "sim_q95_median",
      "sim_q95_lo",
      "sim_q95_hi",

      "obs_q05",
      "obs_q50",
      "obs_q95"
    )


  missing <-
    setdiff(
      required,
      names(tab)
    )


  if (length(missing)) {

    stop(
      paste(
        "VPC summary is missing required log-plot column(s):",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }


  # ----------------------------------------------------------
  # Numeric conversion
  # ----------------------------------------------------------

  for (nm in required) {

    tab[[nm]] <-
      suppressWarnings(
        as.numeric(
          tab[[nm]]
        )
      )
  }


  tab <-
    tab[
      is.finite(
        tab$TIME
      ),
      ,
      drop = FALSE
    ]


  tab <-
    tab[
      order(
        tab$TIME
      ),
      ,
      drop = FALSE
    ]


  if (!nrow(tab)) {

    stop(
      "VPC summary contains no finite TIME values."
    )
  }


  # ----------------------------------------------------------
  # Log scale requires strictly positive values.
  #
  # Determine a small plotting floor from the actual positive
  # concentration values rather than using an arbitrary fixed
  # concentration threshold.
  # ----------------------------------------------------------

  y_columns <-
    setdiff(
      required,
      "TIME"
    )


  all_y <-
    unlist(
      tab[
        ,
        y_columns,
        drop = FALSE
      ],
      use.names = FALSE
    )


  positive_y <-
    all_y[
      is.finite(all_y) &
      all_y > 0
    ]


  if (!length(positive_y)) {

    stop(
      paste(
        "VPC summary contains no positive concentrations",
        "for log-scale visualization."
      )
    )
  }


  plot_floor <-
    min(
      positive_y,
      na.rm = TRUE
    ) / 10


  if (
    !is.finite(plot_floor) ||
    plot_floor <= 0
  ) {

    plot_floor <-
      .Machine$double.eps
  }


  for (nm in y_columns) {

    x <-
      tab[[nm]]


    x[
      is.finite(x)
    ] <-
      pmax(
        x[
          is.finite(x)
        ],
        plot_floor
      )


    tab[[nm]] <-
      x
  }


  # ----------------------------------------------------------
  # Build log-scale VPC
  # ----------------------------------------------------------

  p <-
    ggplot2::ggplot(
      tab,
      ggplot2::aes(
        x = TIME
      )
    ) +

    ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = sim_q05_lo,
        ymax = sim_q05_hi
      ),
      alpha = 0.15
    ) +

    ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = sim_q50_lo,
        ymax = sim_q50_hi
      ),
      alpha = 0.15
    ) +

    ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = sim_q95_lo,
        ymax = sim_q95_hi
      ),
      alpha = 0.15
    ) +

    ggplot2::geom_line(
      ggplot2::aes(
        y = sim_q05_median
      ),
      linetype = "dashed"
    ) +

    ggplot2::geom_line(
      ggplot2::aes(
        y = sim_q50_median
      ),
      linetype = "dashed"
    ) +

    ggplot2::geom_line(
      ggplot2::aes(
        y = sim_q95_median
      ),
      linetype = "dashed"
    ) +

    ggplot2::geom_line(
      ggplot2::aes(
        y = obs_q05
      ),
      linewidth = 0.9
    ) +

    ggplot2::geom_line(
      ggplot2::aes(
        y = obs_q50
      ),
      linewidth = 0.9
    ) +

    ggplot2::geom_line(
      ggplot2::aes(
        y = obs_q95
      ),
      linewidth = 0.9
    ) +

    ggplot2::geom_point(
      ggplot2::aes(
        y = obs_q05
      ),
      size = 2
    ) +

    ggplot2::geom_point(
      ggplot2::aes(
        y = obs_q50
      ),
      size = 2
    ) +

    ggplot2::geom_point(
      ggplot2::aes(
        y = obs_q95
      ),
      size = 2
    ) +

    ggplot2::scale_y_log10() +

    ggplot2::labs(

      title =
        "Visual Predictive Check — Log Scale",

      subtitle =
        model_label,

      x =
        "Time",

      y =
        "Concentration (log10 scale)"
    ) +

    ggplot2::theme_bw(
      base_size = 12
    )


  dir.create(
    figures_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  output_path <-
    file.path(
      figures_dir,
      "stage04_vpc_percentile_plot_log_scale.png"
    )


  ggplot2::ggsave(

    filename =
      output_path,

    plot =
      p,

    width =
      8,

    height =
      5,

    dpi =
      180
  )


  output_path
}


.ai8_run_vpc <- function(
    app_root,
    project_name,
    n_vpc = NULL,
    seed = 20260823) {

  .ai8_require_backends(
    app_root
  )


  qualification <-
    .ai8_current_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  # ----------------------------------------------------------
  # Simulation count
  # ----------------------------------------------------------

  if (
    is.null(n_vpc) ||
    !length(n_vpc)
  ) {

    n_vpc <-
      .ai8_vpc_config_count(
        qualification,
        default = 100L
      )
  }


  n_vpc <-
    as.integer(
      n_vpc
    )


  seed <-
    as.integer(
      seed
    )


  if (
    !is.finite(n_vpc) ||
    n_vpc < 2L
  ) {

    stop(
      "AI08 VPC simulation count must be at least 2."
    )
  }


  if (!is.finite(seed)) {

    stop(
      "AI08 VPC requires a finite random seed."
    )
  }


  # ----------------------------------------------------------
  # Saved M0 and frozen final-model fits
  # ----------------------------------------------------------

  m0_fit_path <-
    file.path(
      qualification$ai07$campaign_root,
      "Fits",
      "M0_fit.rds"
    )


  if (!file.exists(m0_fit_path)) {

    stop(
      "AI08 VPC M0 reference fit was not found: ",
      m0_fit_path
    )
  }


  m0_fit <-
    readRDS(
      m0_fit_path
    )


  final_fit <-
    readRDS(
      qualification$source_fit_path
    )


  if (
    !inherits(
      m0_fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "AI08 VPC M0 reference is not a valid nlmixr2 fit."
    )
  }


  if (
    !inherits(
      final_fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "AI08 VPC final model is not a valid nlmixr2 fit."
    )
  }


  # ----------------------------------------------------------
  # Observation-level fit tables
  # ----------------------------------------------------------

  m0_fit_table <-
    .cp4_observation_fit_table(
      m0_fit
    )


  final_fit_table <-
    .cp4_observation_fit_table(
      final_fit
    )


  # ----------------------------------------------------------
  # Dedicated VPC directories
  # ----------------------------------------------------------

  vpc_tables_root <-
    file.path(
      qualification$tables_dir,
      "VPC"
    )


  vpc_figures_root <-
    file.path(
      qualification$figures_dir,
      "VPC"
    )


  vpc_simulations_root <-
    file.path(
      qualification$simulations_dir,
      "VPC"
    )


  m0_tables <-
    file.path(
      vpc_tables_root,
      "M0"
    )


  final_tables <-
    file.path(
      vpc_tables_root,
      qualification$model_id
    )


  m0_figures <-
    file.path(
      vpc_figures_root,
      "M0"
    )


  final_figures <-
    file.path(
      vpc_figures_root,
      qualification$model_id
    )


  m0_simulations <-
    file.path(
      vpc_simulations_root,
      "M0"
    )


  final_simulations <-
    file.path(
      vpc_simulations_root,
      qualification$model_id
    )


  for (
    directory in c(
      vpc_tables_root,
      vpc_figures_root,
      vpc_simulations_root,
      m0_tables,
      final_tables,
      m0_figures,
      final_figures,
      m0_simulations,
      final_simulations
    )
  ) {

    dir.create(
      directory,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }


  # ----------------------------------------------------------
  # Run validated M0 VPC
  #
  # Same n and seed are deliberately used for the contextual
  # reference and final model to reduce unnecessary Monte Carlo
  # differences in the visual comparison.
  # ----------------------------------------------------------

  cat(
    "\nAI08 VPC: M0 reference — ",
    n_vpc,
    " simulations\n",
    sep = ""
  )


  m0_vpc <-
    .cp4_vpc_analysis(

      selected_fit =
        m0_fit,

      fit_table =
        m0_fit_table,

      n_vpc =
        n_vpc,

      seed =
        seed,

      tables_dir =
        m0_tables,

      figures_dir =
        m0_figures,

      simulations_dir =
        m0_simulations
    )


  # ----------------------------------------------------------
  # Run validated final-model VPC
  # ----------------------------------------------------------

  cat(
    "\nAI08 VPC: ",
    qualification$model_id,
    " final model — ",
    n_vpc,
    " simulations\n",
    sep = ""
  )


  final_vpc <-
    .cp4_vpc_analysis(

      selected_fit =
        final_fit,

      fit_table =
        final_fit_table,

      n_vpc =
        n_vpc,

      seed =
        seed,

      tables_dir =
        final_tables,

      figures_dir =
        final_figures,

      simulations_dir =
        final_simulations
    )


  # ----------------------------------------------------------
  # AI08 log-scale percentile figures
  #
  # Built from the completed VPC summary tables.
  # No additional simulation occurs here.
  # ----------------------------------------------------------

  m0_log_figure <-
    .ai8_make_vpc_log_plot(

      tables_dir =
        m0_tables,

      figures_dir =
        m0_figures,

      model_label =
        "M0 Base Reference"
    )


  final_log_figure <-
    .ai8_make_vpc_log_plot(

      tables_dir =
        final_tables,

      figures_dir =
        final_figures,

      model_label =
        paste(
          qualification$model_id,
          "Final AI07 Model"
        )
    )


  # ----------------------------------------------------------
  # Compact model comparison
  # ----------------------------------------------------------

  m0_summary <-
    .ai8_vpc_interpretation_summary(

      tables_dir =
        m0_tables,

      model_id =
        "M0",

      role =
        "Base Reference",

      n_sim =
        n_vpc,

      qualification_target =
        FALSE
    )


  final_summary <-
    .ai8_vpc_interpretation_summary(

      tables_dir =
        final_tables,

      model_id =
        qualification$model_id,

      role =
        "Final AI07 Model",

      n_sim =
        n_vpc,

      qualification_target =
        TRUE
    )


  comparison <-
    rbind(
      m0_summary,
      final_summary
    )


  comparison_path <-
    file.path(
      vpc_tables_root,
      "ai08_vpc_model_comparison_summary.csv"
    )


  utils::write.csv(
    comparison,
    comparison_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Contextual improvement versus M0
  #
  # VPC coverage is NOT treated as "higher is always better".
  #
  # Instead:
  #   - closer to nominal 90% coverage is better
  #   - fewer percentile-envelope misses is better
  # ----------------------------------------------------------

  compare_lower_is_better <-
    function(
      reference,
      final_value) {

      if (
        !is.finite(reference) ||
        !is.finite(final_value)
      ) {

        return(
          "Not estimable"
        )
      }


      tolerance <-
        1e-10


      if (
        final_value <
          reference -
          tolerance
      ) {

        "Improved"

      } else if (
        final_value >
          reference +
          tolerance
      ) {

        "Worsened"

      } else {

        "No change"
      }
    }


  contextual_comparison <-
    data.frame(

      METRIC =
        c(
          "Absolute deviation from nominal 90% coverage",
          "Total percentile-envelope misses"
        ),

      M0_VALUE =
        c(
          m0_summary$ABS_DEVIATION_FROM_90_PCT,
          m0_summary$TOTAL_PERCENTILE_MISSES
        ),

      FINAL_VALUE =
        c(
          final_summary$ABS_DEVIATION_FROM_90_PCT,
          final_summary$TOTAL_PERCENTILE_MISSES
        ),

      INTERPRETATION =
        c(
          compare_lower_is_better(
            m0_summary$ABS_DEVIATION_FROM_90_PCT,
            final_summary$ABS_DEVIATION_FROM_90_PCT
          ),
          compare_lower_is_better(
            m0_summary$TOTAL_PERCENTILE_MISSES,
            final_summary$TOTAL_PERCENTILE_MISSES
          )
        ),

      stringsAsFactors =
        FALSE
    )


  contextual_path <-
    file.path(
      vpc_tables_root,
      "ai08_vpc_contextual_comparison_vs_m0.csv"
    )


  utils::write.csv(
    contextual_comparison,
    contextual_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Figure manifest
  # ----------------------------------------------------------

  expected_figure_names <-
    c(
      "stage04_vpc_percentile_plot.png",
      "stage04_vpc_percentile_plot_log_scale.png",
      "stage04_vpc_coverage_by_time.png"
    )


  figure_manifest <-
    do.call(
      rbind,
      lapply(
        expected_figure_names,
        function(filename) {

          data.frame(

            FIGURE =
              filename,

            M0_PATH =
              file.path(
                m0_figures,
                filename
              ),

            FINAL_MODEL_PATH =
              file.path(
                final_figures,
                filename
              ),

            M0_EXISTS =
              file.exists(
                file.path(
                  m0_figures,
                  filename
                )
              ),

            FINAL_EXISTS =
              file.exists(
                file.path(
                  final_figures,
                  filename
                )
              ),

            stringsAsFactors =
              FALSE
          )
        }
      )
    )


  figure_manifest_path <-
    file.path(
      vpc_tables_root,
      "ai08_vpc_figure_manifest.csv"
    )


  utils::write.csv(
    figure_manifest,
    figure_manifest_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Final M2 qualification component status
  # ----------------------------------------------------------

  final_status <-
    as.character(
      final_summary$QUALIFICATION_STATUS[1]
    )


  detail <-
    paste0(
      "Final model ",
      qualification$model_id,
      "; n=",
      n_vpc,
      " VPC simulations; median 90% PI coverage=",
      if (
        is.finite(
          final_summary$MEDIAN_90PI_COVERAGE_PCT
        )
      ) {
        paste0(
          round(
            final_summary$MEDIAN_90PI_COVERAGE_PCT,
            2
          ),
          "%"
        )
      } else {
        "NA"
      },
      "; percentile-envelope misses=",
      if (
        is.finite(
          final_summary$TOTAL_PERCENTILE_MISSES
        )
      ) {
        final_summary$TOTAL_PERCENTILE_MISSES
      } else {
        "NA"
      },
      "."
    )


  .ai8_update_component_status(

    status_path =
      qualification$status_path,

    component =
      "VPC",

    status =
      final_status,

    detail =
      detail
  )


  # ----------------------------------------------------------
  # Persistent final-model VPC qualification summary
  # ----------------------------------------------------------

  final_qualification_path <-
    file.path(
      qualification$tables_dir,
      "ai08_vpc_qualification_summary.csv"
    )


  utils::write.csv(
    final_summary,
    final_qualification_path,
    row.names = FALSE
  )


  list(

    status =
      final_status,

    model_id =
      qualification$model_id,

    n_vpc =
      n_vpc,

    seed =
      seed,

    qualification_root =
      qualification$root,

    comparison_path =
      comparison_path,

    contextual_comparison_path =
      contextual_path,

    final_qualification_path =
      final_qualification_path,

    figure_manifest_path =
      figure_manifest_path,

    m0_tables_dir =
      m0_tables,

    final_tables_dir =
      final_tables,

    m0_figures_dir =
      m0_figures,

    final_figures_dir =
      final_figures,

    m0_simulations_dir =
      m0_simulations,

    final_simulations_dir =
      final_simulations,

    m0_summary =
      m0_summary,

    final_summary =
      final_summary,

    contextual_comparison =
      contextual_comparison,

    m0_vpc =
      m0_vpc,

    final_vpc =
      final_vpc
  )
}



# ============================================================
# AI08 Bootstrap
#
# Final AI07 model only.
#
# Method:
#   * subject-level nonparametric bootstrap
#   * subjects sampled with replacement
#   * complete subject event histories preserved
#   * exact frozen AI07 model structure retained
#   * exact AI07 covariate transformations retained
#   * FOCEI refitting using the AI07 scaling-safe fitter
#
# M0 is intentionally NOT bootstrapped.
# ============================================================


.ai8_bootstrap_config_count <- function(
    qualification,
    default = 100L) {

  path <-
    qualification$configuration_path


  if (!file.exists(path)) {

    return(
      as.integer(
        default
      )
    )
  }


  tab <-
    tryCatch(
      utils::read.csv(
        path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      ),
      error =
        function(e) NULL
    )


  if (
    is.null(tab) ||
    !nrow(tab) ||
    !all(
      c(
        "item",
        "value"
      ) %in%
        names(tab)
    )
  ) {

    return(
      as.integer(
        default
      )
    )
  }


  i <-
    match(
      "Bootstrap replicates",
      tab$item
    )


  if (is.na(i)) {

    return(
      as.integer(
        default
      )
    )
  }


  value <-
    suppressWarnings(
      as.integer(
        tab$value[i]
      )
    )


  if (
    !is.finite(value) ||
    value < 1L
  ) {

    return(
      as.integer(
        default
      )
    )
  }


  value
}


# ============================================================
# Extract interpretable bootstrap parameters
#
# Structural fixed effects are reported on natural PK scale:
#
#   tka -> KA
#   tcl -> CL
#   tvc -> Vc
#   tq  -> Q
#   tvp -> Vp
#
# Covariate theta values remain on their fitted scale.
# ============================================================


.ai8_bootstrap_extract_parameters <- function(fit) {

  fixed <-
    tryCatch(
      nlmixr2est::fixef(
        fit
      ),
      error =
        function(e) NULL
    )


  if (
    is.null(fixed) ||
    !length(fixed)
  ) {

    stop(
      "Could not extract fixed effects from bootstrap fit."
    )
  }


  fixed_values <-
    suppressWarnings(
      as.numeric(
        fixed
      )
    )


  names(
    fixed_values
  ) <-
    names(
      fixed
    )


  structural_map <-
    c(
      tka =
        "KA",
      tcl =
        "CL",
      tvc =
        "Vc",
      tq =
        "Q",
      tvp =
        "Vp"
    )


  fixed_rows <-
    vector(
      "list",
      length(
        fixed_values
      )
    )


  fixed_names <-
    names(
      fixed_values
    )


  for (
    i in seq_along(
      fixed_values
    )
  ) {

    nm <-
      fixed_names[i]


    value <-
      fixed_values[i]


    if (
      nm %in%
        names(
          structural_map
        )
    ) {

      parameter_name <-
        unname(
          structural_map[nm]
        )


      estimate <-
        exp(
          value
        )


      parameter_type <-
        "fixed_effect"

    } else {

      parameter_name <-
        nm


      estimate <-
        value


      parameter_type <-
        if (
          identical(
            nm,
            "prop.sd"
          )
        ) {
          "residual_error"
        } else {
          "fixed_effect"
        }
    }


    fixed_rows[[i]] <-
      data.frame(

        parameter =
          parameter_name,

        estimate =
          estimate,

        parameter_type =
          parameter_type,

        source_name =
          nm,

        stringsAsFactors =
          FALSE
      )
  }


  fixed_table <-
    do.call(
      rbind,
      fixed_rows
    )


  # ----------------------------------------------------------
  # IIV variance terms
  # ----------------------------------------------------------

  omega <-
    tryCatch(
      as.matrix(
        fit$omega
      ),
      error =
        function(e) NULL
    )


  omega_table <-
    data.frame()


  if (
    !is.null(omega) &&
    length(omega) &&
    nrow(omega) > 0
  ) {

    rn <-
      rownames(
        omega
      )


    if (
      is.null(rn) ||
      !length(rn)
    ) {

      rn <-
        paste0(
          "eta_",
          seq_len(
            nrow(
              omega
            )
          )
        )
    }


    diag_values <-
      suppressWarnings(
        as.numeric(
          diag(
            omega
          )
        )
      )


    omega_names <-
      paste0(
        "omega_",
        tolower(
          gsub(
            "[^A-Za-z0-9]+",
            "_",
            rn
          )
        ),
        "_var"
      )


    omega_table <-
      data.frame(

        parameter =
          omega_names,

        estimate =
          diag_values,

        parameter_type =
          "iiv_variance",

        source_name =
          rn,

        stringsAsFactors =
          FALSE
      )
  }


  out <-
    rbind(
      fixed_table,
      omega_table
    )


  out <-
    out[
      is.finite(
        out$estimate
      ),
      ,
      drop = FALSE
    ]


  rownames(
    out
  ) <- NULL


  out
}


# ============================================================
# Reconstruct the exact transformed AI07 model dataset
# ============================================================


.ai8_bootstrap_model_data <- function(
    app_root,
    project_name,
    qualification) {

  ai07_backend <-
    file.path(
      app_root,
      "R",
      "ai_stage07_nlme_refit.R"
    )


  if (!file.exists(ai07_backend)) {

    stop(
      "AI07 backend was not found: ",
      ai07_backend
    )
  }


  source(
    ai07_backend,
    local = .GlobalEnv
  )


  .ai7_require_backends(
    app_root
  )


  .cp7_require_packages()


  prepared <-
    .cp7_prepare_stage07(
      app_root,
      project_name
    )


  specification <-
    qualification$ai07$specification


  if (
    is.null(specification) ||
    !nrow(specification)
  ) {

    stop(
      "Frozen AI07 specification is empty."
    )
  }


  transformed <-
    .ai7_prepare_selected(
      prepared,
      specification
    )


  if (
    is.null(
      transformed$data
    ) ||
    !nrow(
      transformed$data
    )
  ) {

    stop(
      "AI07 transformed model dataset is empty."
    )
  }


  if (
    is.null(
      transformed$selected
    ) ||
    !nrow(
      transformed$selected
    )
  ) {

    stop(
      "AI07 transformed relationship table is empty."
    )
  }


  list(

    data =
      transformed$data,

    selected =
      transformed$selected
  )
}


# ============================================================
# Warm-start exact frozen model from FINAL AI07 estimates
#
# The model structure remains identical to the frozen model.
# Only ini() values are replaced with the final fitted values.
# ============================================================


.ai8_bootstrap_warm_model <- function(
    model_path,
    final_fit) {

  if (!file.exists(model_path)) {

    stop(
      "Frozen AI07 model source was not found: ",
      model_path
    )
  }


  text <-
    readLines(
      model_path,
      warn = FALSE
    )


  fixed <-
    nlmixr2est::fixef(
      final_fit
    )


  fixed_values <-
    suppressWarnings(
      as.numeric(
        fixed
      )
    )


  names(
    fixed_values
  ) <-
    names(
      fixed
    )


  # ----------------------------------------------------------
  # Replace fixed-effect ini values
  # ----------------------------------------------------------

  for (
    nm in names(
      fixed_values
    )
  ) {

    value <-
      fixed_values[[nm]]


    if (!is.finite(value)) {
      next
    }


    regex_name <-
      gsub(
        ".",
        "\\.",
        nm,
        fixed = TRUE
      )


    pattern <-
      paste0(
        "^([[:space:]]*",
        regex_name,
        "[[:space:]]*<-[[:space:]]*).*$"
      )


    replacement <-
      paste0(
        "\\1",
        format(
          value,
          digits = 17,
          scientific = TRUE,
          trim = TRUE
        )
      )


    text <-
      sub(
        pattern,
        replacement,
        text,
        perl = TRUE
      )
  }


  # ----------------------------------------------------------
  # Replace omega ini values
  # ----------------------------------------------------------

  omega <-
    tryCatch(
      as.matrix(
        final_fit$omega
      ),
      error =
        function(e) NULL
    )


  if (
    !is.null(omega) &&
    length(omega) &&
    nrow(omega)
  ) {

    rn <-
      rownames(
        omega
      )


    if (!is.null(rn)) {

      for (
        i in seq_along(
          rn
        )
      ) {

        eta_name <-
          rn[i]


        value <-
          suppressWarnings(
            as.numeric(
              omega[i, i]
            )
          )


        if (!is.finite(value)) {
          next
        }


        regex_name <-
          gsub(
            ".",
            "\\.",
            eta_name,
            fixed = TRUE
          )


        pattern <-
          paste0(
            "^([[:space:]]*",
            regex_name,
            "[[:space:]]*~[[:space:]]*).*$"
          )


        replacement <-
          paste0(
            "\\1",
            format(
              value,
              digits = 17,
              scientific = TRUE,
              trim = TRUE
            )
          )


        text <-
          sub(
            pattern,
            replacement,
            text,
            perl = TRUE
          )
      }
    }
  }


  model_text <-
    paste(
      text,
      collapse = "\n"
    )


  model_fun <-
    eval(
      parse(
        text =
          model_text
      ),
      envir =
        .GlobalEnv
    )


  if (!is.function(model_fun)) {

    stop(
      "Frozen AI07 model source did not evaluate to a function."
    )
  }


  list(

    model =
      model_fun,

    model_text =
      model_text
  )
}


# ============================================================
# Bootstrap preflight
#
# NO bootstrap fit is performed.
# ============================================================


.ai8_bootstrap_preflight <- function(
    app_root,
    project_name) {

  # Stage 03 supplies the validated subject-level resampler.
  source(
    file.path(
      app_root,
      "R",
      "classical_stage03_backend.R"
    ),
    local = .GlobalEnv
  )


  qualification <-
    .ai8_current_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  final_fit <-
    readRDS(
      qualification$source_fit_path
    )


  if (
    !inherits(
      final_fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "AI08 frozen final fit is not a valid nlmixr2 fit."
    )
  }


  transformed <-
    .ai8_bootstrap_model_data(
      app_root =
        app_root,
      project_name =
        project_name,
      qualification =
        qualification
    )


  model_path <-
    qualification$ai07$frozen_model_path


  if (
    !nzchar(
      model_path
    ) ||
    !file.exists(
      model_path
    )
  ) {

    model_path <-
      file.path(
        qualification$root,
        "Models",
        "ai08_source_final_model.R"
      )
  }


  warm <-
    .ai8_bootstrap_warm_model(
      model_path =
        model_path,
      final_fit =
        final_fit
    )


  final_parameters <-
    .ai8_bootstrap_extract_parameters(
      final_fit
    )


  ai_columns <-
    grep(
      "^AI7_",
      names(
        transformed$data
      ),
      value = TRUE
    )


  theta_parameters <-
    final_parameters$parameter[
      grepl(
        "^theta_",
        final_parameters$parameter
      )
    ]


  if (!length(ai_columns)) {

    stop(
      "Bootstrap preflight found no AI07 transformed covariate columns."
    )
  }


  if (!length(theta_parameters)) {

    stop(
      "Bootstrap preflight found no fitted AI07 covariate theta."
    )
  }


  n_subjects <-
    length(
      unique(
        transformed$data$ID
      )
    )


  list(

    status =
      "PASS",

    model_id =
      qualification$model_id,

    n_rows =
      nrow(
        transformed$data
      ),

    n_subjects =
      n_subjects,

    ai_model_columns =
      ai_columns,

    theta_parameters =
      theta_parameters,

    n_fixed =
      length(
        nlmixr2est::fixef(
          final_fit
        )
      ),

    model_path =
      model_path,

    warm_model =
      warm$model,

    final_parameters =
      final_parameters
  )
}


# ============================================================
# Summarize completed bootstrap parameter estimates
# ============================================================


.ai8_bootstrap_summarize <- function(
    bootstrap_estimates,
    final_parameters,
    n_bootstrap,
    n_successful) {

  if (
    is.null(
      bootstrap_estimates
    ) ||
    !nrow(
      bootstrap_estimates
    )
  ) {

    return(
      data.frame()
    )
  }


  keys <-
    unique(
      bootstrap_estimates[
        ,
        c(
          "parameter",
          "parameter_type"
        ),
        drop = FALSE
      ]
    )


  rows <-
    vector(
      "list",
      nrow(
        keys
      )
    )


  for (
    i in seq_len(
      nrow(
        keys
      )
    )
  ) {

    parameter_i <-
      keys$parameter[i]


    type_i <-
      keys$parameter_type[i]


    vals <-
      bootstrap_estimates$estimate[
        bootstrap_estimates$parameter ==
          parameter_i
      ]


    vals <-
      vals[
        is.finite(
          vals
        )
      ]


    final_estimate <-
      final_parameters$estimate[
        final_parameters$parameter ==
          parameter_i
      ]


    if (!length(final_estimate)) {

      final_estimate <-
        NA_real_

    } else {

      final_estimate <-
        final_estimate[1]
    }


    median_value <-
      if (length(vals)) {

        stats::median(
          vals,
          na.rm = TRUE
        )

      } else {

        NA_real_
      }


    mean_value <-
      if (length(vals)) {

        mean(
          vals,
          na.rm = TRUE
        )

      } else {

        NA_real_
      }


    sd_value <-
      if (length(vals) > 1L) {

        stats::sd(
          vals,
          na.rm = TRUE
        )

      } else {

        NA_real_
      }


    q <-
      if (length(vals)) {

        stats::quantile(
          vals,
          probs =
            c(
              0.025,
              0.975
            ),
          na.rm = TRUE,
          names = FALSE
        )

      } else {

        c(
          NA_real_,
          NA_real_
        )
      }


    percent_bias <-
      if (
        is.finite(
          final_estimate
        ) &&
        final_estimate != 0 &&
        is.finite(
          median_value
        )
      ) {

        100 *
          (
            median_value -
            final_estimate
          ) /
          final_estimate

      } else {

        NA_real_
      }


    bootstrap_cv <-
      if (
        is.finite(
          sd_value
        ) &&
        is.finite(
          median_value
        ) &&
        abs(
          median_value
        ) > 0
      ) {

        sd_value /
          abs(
            median_value
          )

      } else {

        NA_real_
      }


    ci_width_relative <-
      if (
        all(
          is.finite(
            q
          )
        ) &&
        is.finite(
          final_estimate
        ) &&
        abs(
          final_estimate
        ) > 0
      ) {

        (
          q[2] -
          q[1]
        ) /
          abs(
            final_estimate
          )

      } else {

        NA_real_
      }


    flag <-
      "Stable"


    parameter_success_rate <-
      100 *
      length(vals) /
      n_bootstrap


    if (
      length(vals) <
      0.8 *
      n_bootstrap
    ) {

      flag <-
        "Review: low bootstrap success"

    } else if (
      is.finite(
        percent_bias
      ) &&
      abs(
        percent_bias
      ) > 25
    ) {

      flag <-
        "Review: bootstrap median differs from final estimate"

    } else if (
      is.finite(
        bootstrap_cv
      ) &&
      bootstrap_cv > 0.50
    ) {

      flag <-
        "Review: high bootstrap variability"

    } else if (
      is.finite(
        ci_width_relative
      ) &&
      ci_width_relative > 2
    ) {

      flag <-
        "Review: wide bootstrap interval"
    }


    rows[[i]] <-
      data.frame(

        parameter =
          parameter_i,

        parameter_type =
          type_i,

        n_successful =
          length(
            vals
          ),

        parameter_success_rate_pct =
          parameter_success_rate,

        final_estimate =
          final_estimate,

        bootstrap_mean =
          mean_value,

        bootstrap_sd =
          sd_value,

        bootstrap_median =
          median_value,

        bootstrap_q025 =
          q[1],

        bootstrap_q975 =
          q[2],

        percent_bias_from_final =
          percent_bias,

        bootstrap_cv =
          bootstrap_cv,

        bootstrap_cv_pct =
          100 *
          bootstrap_cv,

        ci_width_relative_to_final =
          ci_width_relative,

        stability_flag =
          flag,

        stringsAsFactors =
          FALSE
      )
  }


  out <-
    do.call(
      rbind,
      rows
    )


  rownames(
    out
  ) <- NULL


  out
}


# ============================================================
# Bootstrap relative-stability figure
# ============================================================


.ai8_bootstrap_stability_figure <- function(
    summary,
    figures_dir) {

  if (
    is.null(
      summary
    ) ||
    !nrow(
      summary
    )
  ) {

    return("")
  }


  plot_data <-
    summary[
      is.finite(
        summary$final_estimate
      ) &
      summary$final_estimate != 0 &
      is.finite(
        summary$bootstrap_median
      ) &
      is.finite(
        summary$bootstrap_q025
      ) &
      is.finite(
        summary$bootstrap_q975
      ),
      ,
      drop = FALSE
    ]


  if (!nrow(plot_data)) {

    return("")
  }


  plot_data$median_ratio <-
    plot_data$bootstrap_median /
    plot_data$final_estimate


  q1 <-
    plot_data$bootstrap_q025 /
    plot_data$final_estimate


  q2 <-
    plot_data$bootstrap_q975 /
    plot_data$final_estimate


  plot_data$ci_low_ratio <-
    pmin(
      q1,
      q2
    )


  plot_data$ci_high_ratio <-
    pmax(
      q1,
      q2
    )


  output_path <-
    file.path(
      figures_dir,
      "ai08_bootstrap_relative_parameter_stability.png"
    )


  grDevices::png(
    output_path,
    width = 1300,
    height = 850,
    res = 150
  )


  old_par <-
    graphics::par(
      mar =
        c(
          5,
          11,
          4,
          2
        )
    )


  on.exit(
    {
      graphics::par(
        old_par
      )

      grDevices::dev.off()
    },
    add = TRUE
  )


  y <-
    seq_len(
      nrow(
        plot_data
      )
    )


  x_range <-
    range(
      c(
        plot_data$ci_low_ratio,
        plot_data$ci_high_ratio,
        1
      ),
      finite = TRUE
    )


  graphics::plot(

    plot_data$median_ratio,
    y,

    xlim =
      x_range,

    yaxt =
      "n",

    ylab =
      "",

    xlab =
      "Bootstrap estimate / final-model estimate",

    main =
      "AI08 Bootstrap Parameter Stability",

    pch =
      16
  )


  graphics::axis(
    2,
    at =
      y,
    labels =
      plot_data$parameter,
    las =
      1
  )


  graphics::segments(

    plot_data$ci_low_ratio,
    y,

    plot_data$ci_high_ratio,
    y
  )


  graphics::abline(
    v = 1,
    lty = 2
  )


  graphics::points(
    plot_data$median_ratio,
    y,
    pch = 16
  )


  output_path
}


# ============================================================
# Run AI08 bootstrap
#
# Uses deterministic per-replicate seeds so completed
# replicates can be checkpointed and safely resumed.
# ============================================================


.ai8_run_bootstrap <- function(
    app_root,
    project_name,
    n_bootstrap = NULL,
    seed = 20260824) {

  source(
    file.path(
      app_root,
      "R",
      "classical_stage03_backend.R"
    ),
    local = .GlobalEnv
  )


  qualification <-
    .ai8_current_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  # ----------------------------------------------------------
  # Bootstrap count
  # ----------------------------------------------------------

  if (
    is.null(
      n_bootstrap
    ) ||
    !length(
      n_bootstrap
    )
  ) {

    n_bootstrap <-
      .ai8_bootstrap_config_count(
        qualification,
        default = 100L
      )
  }


  n_bootstrap <-
    as.integer(
      n_bootstrap
    )


  seed <-
    as.integer(
      seed
    )


  if (
    !is.finite(
      n_bootstrap
    ) ||
    n_bootstrap < 1L
  ) {

    stop(
      "AI08 bootstrap replicate count must be positive."
    )
  }


  if (!is.finite(seed)) {

    stop(
      "AI08 bootstrap requires a finite random seed."
    )
  }


  # ----------------------------------------------------------
  # Frozen final model + transformed model data
  # ----------------------------------------------------------

  preflight <-
    .ai8_bootstrap_preflight(
      app_root =
        app_root,
      project_name =
        project_name
    )


  final_fit <-
    readRDS(
      qualification$source_fit_path
    )


  transformed <-
    .ai8_bootstrap_model_data(
      app_root =
        app_root,
      project_name =
        project_name,
      qualification =
        qualification
    )


  model_data <-
    transformed$data


  model_fun <-
    preflight$warm_model


  n_fixed <-
    preflight$n_fixed


  final_parameters <-
    preflight$final_parameters


  # ----------------------------------------------------------
  # Artifact directories
  # ----------------------------------------------------------

  bootstrap_root <-
    qualification$bootstrap_dir


  tables_dir <-
    file.path(
      qualification$tables_dir,
      "Bootstrap"
    )


  figures_dir <-
    file.path(
      qualification$figures_dir,
      "Bootstrap"
    )


  for (
    directory in c(
      bootstrap_root,
      tables_dir,
      figures_dir
    )
  ) {

    dir.create(
      directory,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }


  status_path <-
    file.path(
      bootstrap_root,
      "ai08_bootstrap_replicate_status.csv"
    )


  estimates_path <-
    file.path(
      bootstrap_root,
      "ai08_bootstrap_parameter_estimates.csv"
    )


  run_config_path <-
    file.path(
      bootstrap_root,
      "ai08_bootstrap_run_configuration.csv"
    )


  # ----------------------------------------------------------
  # Prevent accidental mixing of different seeds/models
  # ----------------------------------------------------------

  if (
    file.exists(
      run_config_path
    )
  ) {

    old_config <-
      utils::read.csv(
        run_config_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )


    if (
      nrow(
        old_config
      ) &&
      "SEED" %in%
        names(
          old_config
        ) &&
      as.integer(
        old_config$SEED[1]
      ) !=
        seed
    ) {

      stop(
        paste(
          "Existing AI08 bootstrap checkpoints use a different seed.",
          "Remove the Bootstrap checkpoint directory before starting",
          "a scientifically distinct bootstrap run."
        )
      )
    }
  }


  run_config <-
    data.frame(

      MODEL_ID =
        qualification$model_id,

      REQUESTED_REPLICATES =
        n_bootstrap,

      SEED =
        seed,

      RESAMPLING =
        "Subject-level nonparametric bootstrap with replacement",

      FIT_ENGINE =
        "nlmixr2 FOCEI",

      MODEL_SOURCE =
        preflight$model_path,

      stringsAsFactors =
        FALSE
    )


  utils::write.csv(
    run_config,
    run_config_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Existing checkpoints
  # ----------------------------------------------------------

  bootstrap_status <-
    if (
      file.exists(
        status_path
      )
    ) {

      utils::read.csv(
        status_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

    } else {

      data.frame(
        bootstrap_id =
          integer(),
        success =
          logical(),
        message =
          character(),
        stringsAsFactors =
          FALSE
      )
    }


  bootstrap_estimates <-
    if (
      file.exists(
        estimates_path
      )
    ) {

      utils::read.csv(
        estimates_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

    } else {

      data.frame(
        parameter =
          character(),
        estimate =
          numeric(),
        parameter_type =
          character(),
        source_name =
          character(),
        bootstrap_id =
          integer(),
        stringsAsFactors =
          FALSE
      )
    }


  completed_ids <-
    unique(
      as.integer(
        bootstrap_status$bootstrap_id
      )
    )


  # ----------------------------------------------------------
  # Replicate loop
  # ----------------------------------------------------------

  for (
    b in seq_len(
      n_bootstrap
    )
  ) {

    if (
      b %in%
        completed_ids
    ) {

      cat(
        "\nBootstrap replicate ",
        b,
        " already checkpointed — skipping.\n",
        sep = ""
      )

      next
    }


    cat(
      "\nAI08 bootstrap replicate ",
      b,
      " of ",
      n_bootstrap,
      "\n",
      sep = ""
    )


    # Deterministic replicate-specific resampling.
    set.seed(
      seed +
      b
    )


    boot_data <-
      .cp3_make_bootstrap_dataset(
        model_data
      )


    fit <-
      .cp7_safe_fit(

        model =
          model_fun,

        data =
          boot_data,

        n_fixed =
          n_fixed
      )


    if (
      inherits(
        fit,
        "nlmixr2FitCore"
      )
    ) {

      estimates <-
        tryCatch(
          .ai8_bootstrap_extract_parameters(
            fit
          ),
          error =
            function(e) NULL
        )


      if (
        !is.null(
          estimates
        ) &&
        nrow(
          estimates
        )
      ) {

        estimates$bootstrap_id <-
          b


        bootstrap_estimates <-
          rbind(
            bootstrap_estimates,
            estimates
          )


        status_row <-
          data.frame(

            bootstrap_id =
              b,

            success =
              TRUE,

            message =
              "successful",

            stringsAsFactors =
              FALSE
          )

      } else {

        status_row <-
          data.frame(

            bootstrap_id =
              b,

            success =
              FALSE,

            message =
              "fit completed but parameter extraction failed",

            stringsAsFactors =
              FALSE
          )
      }

    } else {

      message_text <-
        if (
          inherits(
            fit,
            "error"
          )
        ) {

          conditionMessage(
            fit
          )

        } else {

          "unknown nlmixr2 fitting failure"
        }


      status_row <-
        data.frame(

          bootstrap_id =
            b,

          success =
            FALSE,

          message =
            message_text,

          stringsAsFactors =
            FALSE
        )
    }


    bootstrap_status <-
      rbind(
        bootstrap_status,
        status_row
      )


    bootstrap_status <-
      bootstrap_status[
        order(
          bootstrap_status$bootstrap_id
        ),
        ,
        drop = FALSE
      ]


    utils::write.csv(
      bootstrap_status,
      status_path,
      row.names = FALSE
    )


    utils::write.csv(
      bootstrap_estimates,
      estimates_path,
      row.names = FALSE
    )


    completed_ids <-
      unique(
        c(
          completed_ids,
          b
        )
      )
  }


  # ----------------------------------------------------------
  # Restrict summary to requested replicate IDs
  # ----------------------------------------------------------

  status_use <-
    bootstrap_status[
      bootstrap_status$bootstrap_id <=
        n_bootstrap,
      ,
      drop = FALSE
    ]


  estimates_use <-
    bootstrap_estimates[
      bootstrap_estimates$bootstrap_id <=
        n_bootstrap,
      ,
      drop = FALSE
    ]


  n_successful <-
    sum(
      as.logical(
        status_use$success
      ),
      na.rm = TRUE
    )


  percent_successful <-
    100 *
    n_successful /
    n_bootstrap


  success_summary <-
    data.frame(

      MODEL_ID =
        qualification$model_id,

      N_ATTEMPTED =
        n_bootstrap,

      N_SUCCESSFUL =
        n_successful,

      N_FAILED =
        n_bootstrap -
        n_successful,

      PERCENT_SUCCESSFUL =
        percent_successful,

      stringsAsFactors =
        FALSE
    )


  bootstrap_summary <-
    .ai8_bootstrap_summarize(

      bootstrap_estimates =
        estimates_use,

      final_parameters =
        final_parameters,

      n_bootstrap =
        n_bootstrap,

      n_successful =
        n_successful
    )


  review_count <-
    if (
      nrow(
        bootstrap_summary
      )
    ) {

      sum(
        bootstrap_summary$stability_flag !=
          "Stable",
        na.rm = TRUE
      )

    } else {

      0L
    }


  overall_status <-
    if (
      n_successful == 0L
    ) {

      "FAIL"

    } else if (
      percent_successful >=
        80 &&
      review_count ==
        0L
    ) {

      "PASS"

    } else {

      "REVIEW"
    }


  qualification_summary <-
    data.frame(

      MODEL_ID =
        qualification$model_id,

      COMPONENT =
        "BOOTSTRAP",

      STATUS =
        overall_status,

      N_ATTEMPTED =
        n_bootstrap,

      N_SUCCESSFUL =
        n_successful,

      N_FAILED =
        n_bootstrap -
        n_successful,

      PERCENT_SUCCESSFUL =
        percent_successful,

      PARAMETERS_FLAGGED =
        review_count,

      SUCCESS_THRESHOLD_PCT =
        80,

      ABS_MEDIAN_BIAS_THRESHOLD_PCT =
        25,

      BOOTSTRAP_CV_THRESHOLD =
        0.50,

      CI_WIDTH_RELATIVE_THRESHOLD =
        2,

      COMPLETED_AT =
        format(
          Sys.time(),
          "%Y-%m-%d %H:%M:%S %Z"
        ),

      stringsAsFactors =
        FALSE
    )


  # ----------------------------------------------------------
  # Save persistent summaries
  # ----------------------------------------------------------

  success_summary_path <-
    file.path(
      tables_dir,
      "ai08_bootstrap_success_summary.csv"
    )


  parameter_summary_path <-
    file.path(
      tables_dir,
      "ai08_bootstrap_parameter_summary.csv"
    )


  qualification_summary_path <-
    file.path(
      qualification$tables_dir,
      "ai08_bootstrap_qualification_summary.csv"
    )


  utils::write.csv(
    success_summary,
    success_summary_path,
    row.names = FALSE
  )


  utils::write.csv(
    bootstrap_summary,
    parameter_summary_path,
    row.names = FALSE
  )


  utils::write.csv(
    qualification_summary,
    qualification_summary_path,
    row.names = FALSE
  )


  figure_path <-
    .ai8_bootstrap_stability_figure(
      bootstrap_summary,
      figures_dir
    )


  # ----------------------------------------------------------
  # Persistent AI08 component status
  # ----------------------------------------------------------

  detail <-
    paste0(
      qualification$model_id,
      "; ",
      n_successful,
      "/",
      n_bootstrap,
      " successful bootstrap fits (",
      round(
        percent_successful,
        1
      ),
      "%); parameters flagged=",
      review_count,
      "."
    )


  .ai8_update_component_status(

    status_path =
      qualification$status_path,

    component =
      "BOOTSTRAP",

    status =
      overall_status,

    detail =
      detail
  )


  list(

    status =
      overall_status,

    model_id =
      qualification$model_id,

    n_bootstrap =
      n_bootstrap,

    n_successful =
      n_successful,

    percent_successful =
      percent_successful,

    parameters_flagged =
      review_count,

    success_summary =
      success_summary,

    bootstrap_summary =
      bootstrap_summary,

    qualification_summary =
      qualification_summary,

    status_path =
      status_path,

    estimates_path =
      estimates_path,

    success_summary_path =
      success_summary_path,

    parameter_summary_path =
      parameter_summary_path,

    qualification_summary_path =
      qualification_summary_path,

    figure_path =
      figure_path
  )
}



# ============================================================
# AI08 NPDE — redesigned persistent qualification component
#
# Final frozen AI07 model only.
#
# IMPORTANT:
#   * does NOT use .ai8_latest_ai07()
#   * does NOT create an old-style run_* directory
#   * writes into the existing qualification_<model>_<campaign>
#     workspace
#   * does NOT fit/refit the NLME model
#   * NPDE component status is PASS / REVIEW / FAIL
#   * DEVELOPMENT / FORMAL is campaign metadata, not the
#     component disposition
# ============================================================


.ai8_npde_config_value <- function(
    qualification,
    item,
    default = NA_character_) {

  path <-
    qualification$configuration_path


  if (!file.exists(path)) {

    return(
      default
    )
  }


  tab <-
    tryCatch(
      utils::read.csv(
        path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      ),
      error =
        function(e) NULL
    )


  if (
    is.null(tab) ||
    !nrow(tab) ||
    !all(
      c(
        "item",
        "value"
      ) %in%
        names(tab)
    )
  ) {

    return(
      default
    )
  }


  i <-
    match(
      item,
      tab$item
    )


  if (is.na(i)) {

    return(
      default
    )
  }


  as.character(
    tab$value[i]
  )
}


.ai8_npde_config_count <- function(
    qualification,
    default = 100L) {

  value <-
    .ai8_npde_config_value(
      qualification,
      "NPDE simulations",
      as.character(
        default
      )
    )


  value <-
    suppressWarnings(
      as.integer(
        value
      )
    )


  if (
    !is.finite(value) ||
    value < 2L
  ) {

    return(
      as.integer(
        default
      )
    )
  }


  value
}


# ============================================================
# NPDE preflight
#
# Verifies that the frozen qualification model can be connected
# to the validated NPDE simulation machinery.
#
# NO NPDE simulation.
# NO nlmixr2 fitting.
# ============================================================


.ai8_npde_preflight <- function(
    app_root,
    project_name) {

  .ai8_require_backends(
    app_root
  )


  if (
    !requireNamespace(
      "npde",
      quietly = TRUE
    )
  ) {

    stop(
      "AI08 NPDE requires package 'npde'."
    )
  }


  qualification <-
    .ai8_current_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  fit <-
    readRDS(
      qualification$source_fit_path
    )


  if (
    !inherits(
      fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "AI08 frozen final fit is not a successful nlmixr2 fit."
    )
  }


  # ----------------------------------------------------------
  # Reconstruct exact frozen AI07 transformed data.
  #
  # This helper was already validated for the M2 bootstrap and
  # reconstructs AI7_CL_LIVER_METS_1 from the frozen spec.
  # ----------------------------------------------------------

  transformed <-
    .ai8_bootstrap_model_data(
      app_root =
        app_root,
      project_name =
        project_name,
      qualification =
        qualification
    )


  selected <-
    transformed$selected


  if (
    is.null(selected) ||
    !nrow(selected)
  ) {

    stop(
      "AI08 NPDE found no frozen AI07 covariate relationships."
    )
  }


  prepared <-
    .cp7_prepare_stage07(
      app_root,
      project_name
    )


  prepared$data <-
    transformed$data


  # ----------------------------------------------------------
  # Observed design
  # ----------------------------------------------------------

  event <-
    .cp6_prepare_event_data(
      prepared$stage02$data_path
    )


  design_qc <-
    .cp6_validate_fit_design(
      fit,
      event$obs
    )


  parameters <-
    .cp6_extract_parameters(
      fit,
      prepared$stage02$selected
    )


  # ----------------------------------------------------------
  # Exact fitted AI07 covariate theta values
  # ----------------------------------------------------------

  theta_info <-
    .cscm_npde_theta_values(
      fit,
      selected
    )


  selected <-
    theta_info$selected


  theta <-
    theta_info$theta


  subject_covariates <-
    .cscm_npde_subject_covariates(
      prepared,
      selected
    )


  model_columns <-
    if (
      "covariate_model_column" %in%
      names(selected)
    ) {

      as.character(
        selected$covariate_model_column
      )

    } else {

      character()
    }


  theta_names <-
    if (
      "theta_name" %in%
      names(selected)
    ) {

      as.character(
        selected$theta_name
      )

    } else {

      names(
        theta
      )
    }


  if (!length(theta_names)) {

    stop(
      "AI08 NPDE preflight found no covariate theta parameter."
    )
  }


  if (
    length(model_columns) &&
    any(
      !model_columns %in%
        names(
          transformed$data
        )
    )
  ) {

    stop(
      paste(
        "AI08 NPDE transformed model column(s) missing:",
        paste(
          model_columns[
            !model_columns %in%
              names(
                transformed$data
              )
          ],
          collapse = ", "
        )
      )
    )
  }


  list(

    status =
      "PASS",

    model_id =
      qualification$model_id,

    n_rows =
      nrow(
        transformed$data
      ),

    n_subjects =
      length(
        unique(
          transformed$data$ID
        )
      ),

    n_observations =
      nrow(
        event$obs
      ),

    n_doses =
      nrow(
        event$dose
      ),

    selected =
      selected,

    theta =
      theta,

    theta_names =
      theta_names,

    model_columns =
      model_columns,

    subject_covariates =
      subject_covariates,

    parameters =
      parameters,

    design_qc =
      design_qc
  )
}


# ============================================================
# AI08 NPDE
# ============================================================


.ai8_run_npde <- function(
    app_root,
    project_name,
    n_sim = NULL,
    seed = 20260825) {

  .ai8_require_backends(
    app_root
  )


  if (
    !requireNamespace(
      "npde",
      quietly = TRUE
    )
  ) {

    stop(
      "AI08 NPDE requires package 'npde'."
    )
  }


  qualification <-
    .ai8_current_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  # ----------------------------------------------------------
  # Simulation count
  # ----------------------------------------------------------

  if (
    is.null(n_sim) ||
    !length(n_sim)
  ) {

    n_sim <-
      .ai8_npde_config_count(
        qualification,
        default = 100L
      )
  }


  n_sim <-
    as.integer(
      n_sim
    )


  seed <-
    as.integer(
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
      "AI08 NPDE requires a finite random seed."
    )
  }


  intensity <-
    toupper(
      trimws(
        .ai8_npde_config_value(
          qualification,
          "Qualification intensity",
          "DEVELOPMENT"
        )
      )
    )


  if (
    !intensity %in%
      c(
        "DEVELOPMENT",
        "FORMAL"
      )
  ) {

    intensity <-
      "DEVELOPMENT"
  }


  # ----------------------------------------------------------
  # Frozen qualification fit
  # ----------------------------------------------------------

  fit <-
    readRDS(
      qualification$source_fit_path
    )


  if (
    !inherits(
      fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "AI08 source frozen fit is not a successful nlmixr2 fit."
    )
  }


  # ----------------------------------------------------------
  # Exact AI07 transformed model data / selected relationship
  # ----------------------------------------------------------

  transformed <-
    .ai8_bootstrap_model_data(
      app_root =
        app_root,
      project_name =
        project_name,
      qualification =
        qualification
    )


  selected <-
    transformed$selected


  prepared <-
    .cp7_prepare_stage07(
      app_root,
      project_name
    )


  prepared$data <-
    transformed$data


  # ----------------------------------------------------------
  # Observed design and fitted parameters
  # ----------------------------------------------------------

  event <-
    .cp6_prepare_event_data(
      prepared$stage02$data_path
    )


  design_qc <-
    .cp6_validate_fit_design(
      fit,
      event$obs
    )


  parameters <-
    .cp6_extract_parameters(
      fit,
      prepared$stage02$selected
    )


  # ----------------------------------------------------------
  # Frozen AI07 covariate effect
  # ----------------------------------------------------------

  theta_info <-
    .cscm_npde_theta_values(
      fit,
      selected
    )


  selected <-
    theta_info$selected


  theta <-
    theta_info$theta


  subject_covariates <-
    .cscm_npde_subject_covariates(
      prepared,
      selected
    )


  # ----------------------------------------------------------
  # Persistent NPDE directories
  # ----------------------------------------------------------

  tables_dir <-
    file.path(
      qualification$root,
      "Tables",
      "NPDE"
    )


  figures_dir <-
    file.path(
      qualification$root,
      "Figures",
      "NPDE"
    )


  simulations_dir <-
    file.path(
      qualification$root,
      "Simulations",
      "NPDE"
    )


  for (
    directory in c(
      tables_dir,
      figures_dir,
      simulations_dir
    )
  ) {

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
    "\nAI08 NPDE: frozen model ",
    qualification$model_id,
    " — simulating ",
    n_sim,
    " replicate datasets...\n",
    sep = ""
  )


  sim_source <-
    .cscm_npde_simulate(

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


  simulation_path <-
    file.path(
      simulations_dir,
      "ai08_npde_simulated_observations_long.csv"
    )


  utils::write.csv(
    sim_source,
    simulation_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # npde::autonpde()
  # ----------------------------------------------------------

  observed_npde <-
    data.frame(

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


  simulated_npde <-
    sim_source[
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


  names(
    simulated_npde
  ) <-
    c(
      "ID",
      "TIME",
      "DV_SIM"
    )


  npde_object <-
    npde::autonpde(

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


  npde_result <-
    .cp6_extract_npde(
      npde_object
    )


  npde_values <-
    suppressWarnings(
      as.numeric(
        npde_result$npde
      )
    )


  finite <-
    is.finite(
      npde_values
    )


  if (!any(finite)) {

    stop(
      "AI08 produced no finite NPDE values."
    )
  }


  gof <-
    .cp6_extract_gof(
      npde_object
    )


  primary_summary <-
    .cp6_summary_row(
      npde_values[
        finite
      ],
      "primary_ties_true"
    )


  # ----------------------------------------------------------
  # Observation-level diagnostic table
  # ----------------------------------------------------------

  pred_mean <-
    tapply(
      sim_source$DV_SIM,
      as.character(
        sim_source$.obs_index
      ),
      mean
    )


  pred_mean <-
    as.numeric(
      pred_mean[
        as.character(
          event$obs$.obs_index
        )
      ]
    )


  observation_level <-
    data.frame(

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


  spearman_time <-
    suppressWarnings(
      stats::cor(
        observation_level$NPDE,
        observation_level$TIME,
        method = "spearman",
        use = "complete.obs"
      )
    )


  spearman_prediction <-
    suppressWarnings(
      stats::cor(
        observation_level$NPDE,
        observation_level$PRED_SIM_MEAN,
        method = "spearman",
        use = "complete.obs"
      )
    )


  # ----------------------------------------------------------
  # Qualification diagnostics
  # ----------------------------------------------------------

  expected_n <-
    nrow(
      event$obs
    )


  actual_n <-
    sum(
      finite
    )


  npde_mean <-
    suppressWarnings(
      as.numeric(
        primary_summary$npde_mean[1]
      )
    )


  npde_variance <-
    suppressWarnings(
      as.numeric(
        primary_summary$npde_variance[1]
      )
    )


  extreme_pct <-
    suppressWarnings(
      as.numeric(
        primary_summary$abs_npde_gt_3_pct[1]
      )
    )


  global_p <-
    suppressWarnings(
      as.numeric(
        gof$P_GLOBAL[1]
      )
    )


  review_flags <-
    data.frame(

      diagnostic_item =
        c(
          "NPDE count equals observation count",
          "Absolute NPDE mean <= 0.10",
          "NPDE variance within 0.80 to 1.25",
          "Global NPDE p-value >= 0.01",
          "Absolute NPDE > 3 <= 1 percent",
          "Absolute Spearman NPDE vs TIME <= 0.20",
          "Absolute Spearman NPDE vs prediction <= 0.20"
        ),

      value =
        c(
          paste0(
            actual_n,
            "/",
            expected_n
          ),

          if (
            is.finite(npde_mean)
          ) {
            sprintf(
              "%.4f",
              npde_mean
            )
          } else {
            "NA"
          },

          if (
            is.finite(npde_variance)
          ) {
            sprintf(
              "%.4f",
              npde_variance
            )
          } else {
            "NA"
          },

          if (
            is.finite(global_p)
          ) {
            sprintf(
              "%.4f",
              global_p
            )
          } else {
            "NA"
          },

          if (
            is.finite(extreme_pct)
          ) {
            paste0(
              sprintf(
                "%.2f",
                extreme_pct
              ),
              "%"
            )
          } else {
            "NA"
          },

          if (
            is.finite(spearman_time)
          ) {
            sprintf(
              "%.4f",
              spearman_time
            )
          } else {
            "NA"
          },

          if (
            is.finite(
              spearman_prediction
            )
          ) {
            sprintf(
              "%.4f",
              spearman_prediction
            )
          } else {
            "NA"
          }
        ),

      review_rule =
        c(
          "Review/fail if NPDE count differs from observation count",
          "Review if absolute mean > 0.10",
          "Review if variance < 0.80 or > 1.25",
          "Review if global p-value < 0.01",
          "Review if > 1% of observations have absolute NPDE > 3",
          "Review if absolute Spearman correlation > 0.20",
          "Review if absolute Spearman correlation > 0.20"
        ),

      flag_for_review =
        c(
          actual_n !=
            expected_n,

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


  n_flags <-
    sum(
      review_flags$flag_for_review,
      na.rm = TRUE
    )


  diagnostic_status <-
    if (
      actual_n == 0L
    ) {

      "FAIL"

    } else if (
      n_flags > 0L
    ) {

      "REVIEW"

    } else {

      "PASS"
    }


  # ----------------------------------------------------------
  # Redesigned status semantics
  #
  # Intensity is metadata.
  #
  # DEVELOPMENT with n=100 can still have component status PASS.
  # FORMAL with n=500 can also have PASS/REVIEW/FAIL.
  #
  # There is no hidden n>=200 disposition threshold.
  # ----------------------------------------------------------

  component_status <-
    diagnostic_status


  # ----------------------------------------------------------
  # Summary
  # ----------------------------------------------------------

  summary <-
    cbind(

      data.frame(

        MODEL_ID =
          qualification$model_id,

        QUALIFICATION_INTENSITY =
          intensity,

        N_SIM =
          n_sim,

        STATUS =
          component_status,

        N_DIAGNOSTIC_FLAGS =
          n_flags,

        SPEARMAN_NPDE_TIME =
          spearman_time,

        SPEARMAN_NPDE_PREDICTION =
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


  qualification_summary <-
    data.frame(

      MODEL_ID =
        qualification$model_id,

      COMPONENT =
        "NPDE",

      QUALIFICATION_INTENSITY =
        intensity,

      STATUS =
        component_status,

      N_SIM =
        n_sim,

      N_OBSERVATIONS =
        expected_n,

      N_NPDE =
        actual_n,

      NPDE_MEAN =
        npde_mean,

      NPDE_VARIANCE =
        npde_variance,

      GLOBAL_P_VALUE =
        global_p,

      ABS_NPDE_GT_3_PCT =
        extreme_pct,

      SPEARMAN_NPDE_TIME =
        spearman_time,

      SPEARMAN_NPDE_PREDICTION =
        spearman_prediction,

      N_DIAGNOSTIC_FLAGS =
        n_flags,

      COMPLETED_AT =
        format(
          Sys.time(),
          "%Y-%m-%d %H:%M:%S %Z"
        ),

      stringsAsFactors =
        FALSE
    )


  # ----------------------------------------------------------
  # Lineage
  # ----------------------------------------------------------

  lineage <-
    data.frame(

      item =
        c(
          "Project",
          "Qualification workspace",
          "Frozen model",
          "Frozen fit",
          "Qualification intensity",
          "NPDE simulations",
          "NPDE simulation seed",
          "NPDE ties",
          "NPDE decorrelation",
          "Component decision authority"
        ),

      value =
        c(
          project_name,
          qualification$root,
          qualification$model_id,
          qualification$source_fit_path,
          intensity,
          as.character(
            n_sim
          ),
          as.character(
            seed
          ),
          "TRUE",
          "cholesky",
          "Predefined diagnostics plus scientist review"
        ),

      stringsAsFactors =
        FALSE
    )


  # ----------------------------------------------------------
  # Save tables
  # ----------------------------------------------------------

  design_qc_path <-
    file.path(
      tables_dir,
      "ai08_npde_design_qc.csv"
    )


  summary_path <-
    file.path(
      tables_dir,
      "ai08_npde_summary.csv"
    )


  gof_path <-
    file.path(
      tables_dir,
      "ai08_npde_gof_tests.csv"
    )


  flags_path <-
    file.path(
      tables_dir,
      "ai08_npde_diagnostic_flags.csv"
    )


  observation_path <-
    file.path(
      tables_dir,
      "ai08_npde_observation_level.csv"
    )


  lineage_path <-
    file.path(
      tables_dir,
      "ai08_npde_lineage.csv"
    )


  qualification_summary_path <-
    file.path(
      qualification$root,
      "Tables",
      "ai08_npde_qualification_summary.csv"
    )


  utils::write.csv(
    design_qc,
    design_qc_path,
    row.names = FALSE
  )


  utils::write.csv(
    summary,
    summary_path,
    row.names = FALSE
  )


  utils::write.csv(
    gof,
    gof_path,
    row.names = FALSE
  )


  utils::write.csv(
    review_flags,
    flags_path,
    row.names = FALSE
  )


  utils::write.csv(
    observation_level,
    observation_path,
    row.names = FALSE
  )


  utils::write.csv(
    lineage,
    lineage_path,
    row.names = FALSE
  )


  utils::write.csv(
    qualification_summary,
    qualification_summary_path,
    row.names = FALSE
  )


  npde_rds_path <-
    file.path(
      simulations_dir,
      "ai08_npde_primary.rds"
    )


  saveRDS(
    npde_object,
    npde_rds_path
  )


  # ----------------------------------------------------------
  # NPDE figures
  # ----------------------------------------------------------

  .cscm_npde_figures(
    observation_level,
    figures_dir
  )


  # Reuse existing AI08 rename logic so the historical and new
  # implementations use consistent NPDE figure names.
  try(
    .ai8_rename_figures(
      figures_dir
    ),
    silent = TRUE
  )


  figure_files <-
    list.files(
      figures_dir,
      pattern = "\\.png$",
      full.names = TRUE
    )


  figure_manifest <-
    data.frame(

      FIGURE =
        basename(
          figure_files
        ),

      PATH =
        figure_files,

      EXISTS =
        file.exists(
          figure_files
        ),

      stringsAsFactors =
        FALSE
    )


  figure_manifest_path <-
    file.path(
      tables_dir,
      "ai08_npde_figure_manifest.csv"
    )


  utils::write.csv(
    figure_manifest,
    figure_manifest_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Persistent qualification component status
  # ----------------------------------------------------------

  detail <-
    paste0(
      qualification$model_id,
      "; n=",
      n_sim,
      " NPDE simulations; mean=",
      if (
        is.finite(
          npde_mean
        )
      ) {
        sprintf(
          "%.3f",
          npde_mean
        )
      } else {
        "NA"
      },
      "; variance=",
      if (
        is.finite(
          npde_variance
        )
      ) {
        sprintf(
          "%.3f",
          npde_variance
        )
      } else {
        "NA"
      },
      "; global p=",
      if (
        is.finite(
          global_p
        )
      ) {
        sprintf(
          "%.4f",
          global_p
        )
      } else {
        "NA"
      },
      "; diagnostic flags=",
      n_flags,
      "."
    )


  .ai8_update_component_status(

    status_path =
      qualification$status_path,

    component =
      "NPDE",

    status =
      component_status,

    detail =
      detail
  )


  list(

    status =
      component_status,

    diagnostic_status =
      diagnostic_status,

    intensity =
      intensity,

    model_id =
      qualification$model_id,

    n_sim =
      n_sim,

    seed =
      seed,

    n_observations =
      expected_n,

    n_npde =
      actual_n,

    npde_mean =
      npde_mean,

    npde_variance =
      npde_variance,

    global_p =
      global_p,

    extreme_pct =
      extreme_pct,

    spearman_time =
      spearman_time,

    spearman_prediction =
      spearman_prediction,

    n_flags =
      n_flags,

    qualification_root =
      qualification$root,

    tables_dir =
      tables_dir,

    figures_dir =
      figures_dir,

    simulations_dir =
      simulations_dir,

    summary_path =
      summary_path,

    qualification_summary_path =
      qualification_summary_path,

    flags_path =
      flags_path,

    gof_path =
      gof_path,

    observation_path =
      observation_path,

    simulation_path =
      simulation_path,

    npde_rds_path =
      npde_rds_path,

    figure_manifest_path =
      figure_manifest_path,

    summary =
      summary,

    review_flags =
      review_flags,

    gof =
      gof,

    observation_level =
      observation_level
  )
}



# ============================================================
# AI08 Parameter Qualification
#
# Evaluates the currently frozen AI07 final model.
#
# Sources of evidence:
#
#   * frozen final-model parameter estimates
#   * completed AI08 bootstrap uncertainty
#   * ETA shrinkage from frozen final-model EBEs
#
# IMPORTANT:
#
#   * no model fitting
#   * no simulation
#   * no model-specific M2/covariate assumptions
#   * model-based SE/%RSE are NOT fabricated
#   * bootstrap uncertainty is explicitly labeled as bootstrap
# ============================================================


.ai8_parameter_family <- function(
    parameter,
    model_parameter_name) {

  parameter <-
    as.character(
      parameter
    )


  model_parameter_name <-
    as.character(
      model_parameter_name
    )


  if (
    parameter %in%
      c(
        "KA",
        "CL",
        "Vc",
        "Q",
        "Vp"
      )
  ) {

    return(
      "STRUCTURAL"
    )
  }


  if (
    grepl(
      "^omega_",
      parameter,
      ignore.case = TRUE
    )
  ) {

    return(
      "IIV_VARIANCE"
    )
  }


  if (
    grepl(
      "^theta_",
      model_parameter_name,
      ignore.case = TRUE
    ) ||
    grepl(
      "^theta_",
      parameter,
      ignore.case = TRUE
    )
  ) {

    return(
      "COVARIATE_EFFECT"
    )
  }


  if (
    grepl(
      "prop[.]sd|add[.]sd|residual|sigma",
      paste(
        parameter,
        model_parameter_name
      ),
      ignore.case = TRUE
    )
  ) {

    return(
      "RESIDUAL_ERROR"
    )
  }


  "OTHER_FIXED_EFFECT"
}


# ============================================================
# Numerical plausibility assessment
#
# These are deliberately conservative numerical checks.
#
# Covariate effects are NOT subjected to an arbitrary magnitude
# threshold here. Their scientific relevance was evaluated in
# AI07 and their uncertainty/stability is evaluated by bootstrap.
# ============================================================


.ai8_parameter_numerical_check <- function(
    parameter,
    model_parameter_name,
    family,
    estimate) {

  if (
    !is.finite(
      estimate
    )
  ) {

    return(
      list(
        status =
          "FAIL",

        detail =
          "Estimate is not finite."
      )
    )
  }


  if (
    identical(
      family,
      "STRUCTURAL"
    )
  ) {

    if (estimate <= 0) {

      return(
        list(
          status =
            "FAIL",

          detail =
            "Natural-scale structural parameter must be positive."
        )
      )
    }


    return(
      list(
        status =
          "PASS",

        detail =
          "Finite positive structural estimate."
      )
    )
  }


  if (
    identical(
      family,
      "IIV_VARIANCE"
    )
  ) {

    if (estimate <= 0) {

      return(
        list(
          status =
            "FAIL",

          detail =
            "IIV variance must be positive."
        )
      )
    }


    return(
      list(
        status =
          "PASS",

        detail =
          "Finite positive IIV variance."
      )
    )
  }


  if (
    identical(
      family,
      "RESIDUAL_ERROR"
    )
  ) {

    # Existing validated proportional-error sanity rule.
    if (
      grepl(
        "prop[.]sd",
        paste(
          parameter,
          model_parameter_name
        ),
        ignore.case = TRUE
      )
    ) {

      if (
        estimate <= 0 ||
        estimate >= 1
      ) {

        return(
          list(
            status =
              "FAIL",

            detail =
              "Proportional residual SD must be > 0 and < 1."
          )
        )
      }


      return(
        list(
          status =
            "PASS",

          detail =
            "Proportional residual SD is within (0, 1)."
        )
      )
    }


    # Generic positive-scale residual-error check.
    if (estimate <= 0) {

      return(
        list(
          status =
            "FAIL",

        detail =
          "Residual-error scale parameter must be positive."
        )
      )
    }


    return(
      list(
        status =
          "PASS",

        detail =
          "Finite positive residual-error estimate."
      )
    )
  }


  if (
    identical(
      family,
      "COVARIATE_EFFECT"
    )
  ) {

    return(
      list(
        status =
          "PASS",

        detail =
          paste(
            "Finite fitted covariate effect.",
            "Magnitude is interpreted using AI07 and bootstrap evidence;"
            ,
            "no arbitrary final-model theta cutoff is applied here."
          )
      )
    )
  }


  list(
    status =
      "PASS",

    detail =
      "Finite fitted parameter."
  )
}


# ============================================================
# Collect parameter-qualification evidence
#
# Read-only helper used by both preflight and final execution.
# ============================================================


.ai8_collect_parameter_qualification <- function(
    app_root,
    project_name) {

  stage05_backend <-
    file.path(
      app_root,
      "R",
      "classical_stage05_backend.R"
    )


  stage08_backend <-
    file.path(
      app_root,
      "R",
      "classical_stage08_backend.R"
    )


  if (!file.exists(stage05_backend)) {

    stop(
      "Stage 05 backend was not found: ",
      stage05_backend
    )
  }


  if (!file.exists(stage08_backend)) {

    stop(
      "Stage 08 backend was not found: ",
      stage08_backend
    )
  }


  source(
    stage05_backend,
    local = .GlobalEnv
  )


  source(
    stage08_backend,
    local = .GlobalEnv
  )


  qualification <-
    .ai8_current_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  fit <-
    readRDS(
      qualification$source_fit_path
    )


  if (
    !inherits(
      fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "Frozen AI08 final fit is not a successful nlmixr2 fit."
    )
  }


  # ----------------------------------------------------------
  # Final-model parameter estimates
  # ----------------------------------------------------------

  parameters <-
    .cp8_extract_parameters(
      fit
    )


  if (
    is.null(parameters) ||
    !nrow(parameters)
  ) {

    stop(
      "No final-model parameters could be extracted."
    )
  }


  # ----------------------------------------------------------
  # Parameter family
  # ----------------------------------------------------------

  parameters$parameter_family <-
    mapply(

      .ai8_parameter_family,

      parameter =
        parameters$parameter,

      model_parameter_name =
        parameters$model_parameter_name,

      USE.NAMES =
        FALSE
    )


  # ----------------------------------------------------------
  # Descriptive IIV CV
  #
  # For log-normal random effects:
  #
  # CV% = 100 * sqrt(exp(omega) - 1)
  #
  # Descriptive only. No qualification threshold is imposed.
  # ----------------------------------------------------------

  parameters$iiv_cv_percent <-
    NA_real_


  iiv_index <-
    parameters$parameter_family ==
      "IIV_VARIANCE" &
    is.finite(
      parameters$estimate_natural_scale
    ) &
    parameters$estimate_natural_scale >= 0


  parameters$iiv_cv_percent[
    iiv_index
  ] <-
    100 *
    sqrt(
      exp(
        parameters$estimate_natural_scale[
          iiv_index
        ]
      ) -
      1
    )


  # ----------------------------------------------------------
  # Descriptive exp(theta)
  #
  # Represents multiplicative effect per one unit of the model's
  # transformed covariate term under the log-link parameterization.
  #
  # Descriptive only.
  # ----------------------------------------------------------

  parameters$exp_theta_per_transform_unit <-
    NA_real_


  theta_index <-
    parameters$parameter_family ==
      "COVARIATE_EFFECT" &
    is.finite(
      parameters$estimate_model_scale
    )


  parameters$exp_theta_per_transform_unit[
    theta_index
  ] <-
    exp(
      parameters$estimate_model_scale[
        theta_index
      ]
    )


  # ----------------------------------------------------------
  # Numerical plausibility
  # ----------------------------------------------------------

  checks <-
    lapply(
      seq_len(
        nrow(parameters)
      ),
      function(i) {

        .ai8_parameter_numerical_check(

          parameter =
            parameters$parameter[i],

          model_parameter_name =
            parameters$model_parameter_name[i],

          family =
            parameters$parameter_family[i],

          estimate =
            parameters$estimate_natural_scale[i]
        )
      }
    )


  parameters$numerical_status <-
    vapply(
      checks,
      function(x) {
        x$status
      },
      character(1)
    )


  parameters$numerical_detail <-
    vapply(
      checks,
      function(x) {
        x$detail
      },
      character(1)
    )


  # ----------------------------------------------------------
  # Existing AI08 bootstrap uncertainty
  #
  # This is intentionally used instead of claiming model-based
  # SE or RSE values that are not available through the frozen
  # fit extraction pathway.
  # ----------------------------------------------------------

  bootstrap_path <-
    file.path(
      qualification$tables_dir,
      "Bootstrap",
      "ai08_bootstrap_parameter_summary.csv"
    )


  bootstrap <-
    NULL


  if (
    file.exists(
      bootstrap_path
    )
  ) {

    bootstrap <-
      tryCatch(
        utils::read.csv(
          bootstrap_path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error =
          function(e) NULL
      )
  }


  parameters$bootstrap_n <-
    NA_integer_


  parameters$bootstrap_median <-
    NA_real_


  parameters$bootstrap_q025 <-
    NA_real_


  parameters$bootstrap_q975 <-
    NA_real_


  parameters$bootstrap_sd <-
    NA_real_


  parameters$bootstrap_median_bias_percent <-
    NA_real_


  parameters$bootstrap_cv_percent <-
    NA_real_


  parameters$bootstrap_stability <-
    "UNAVAILABLE"


  if (
    !is.null(bootstrap) &&
    nrow(bootstrap) &&
    "parameter" %in%
      names(bootstrap)
  ) {

    match_i <-
      match(
        parameters$parameter,
        bootstrap$parameter
      )


    has_match <-
      !is.na(
        match_i
      )


    copy_numeric <-
      function(
        source_name,
        target_name) {

        if (
          source_name %in%
            names(bootstrap)
        ) {

          parameters[[target_name]][
            has_match
          ] <<-
            suppressWarnings(
              as.numeric(
                bootstrap[[source_name]][
                  match_i[
                    has_match
                  ]
                ]
              )
            )
        }
      }


    copy_numeric(
      "n_successful",
      "bootstrap_n"
    )


    copy_numeric(
      "bootstrap_median",
      "bootstrap_median"
    )


    copy_numeric(
      "bootstrap_q025",
      "bootstrap_q025"
    )


    copy_numeric(
      "bootstrap_q975",
      "bootstrap_q975"
    )


    copy_numeric(
      "bootstrap_sd",
      "bootstrap_sd"
    )


    copy_numeric(
      "percent_bias_from_final",
      "bootstrap_median_bias_percent"
    )


    copy_numeric(
      "bootstrap_cv_pct",
      "bootstrap_cv_percent"
    )


    if (
      "stability_flag" %in%
        names(bootstrap)
    ) {

      parameters$bootstrap_stability[
        has_match
      ] <-
        as.character(
          bootstrap$stability_flag[
            match_i[
              has_match
            ]
          ]
        )
    }
  }


  # ----------------------------------------------------------
  # Bootstrap assessment
  # ----------------------------------------------------------

  parameters$bootstrap_status <-
    ifelse(
      parameters$bootstrap_stability ==
        "Stable",
      "PASS",
      "REVIEW"
    )


  parameters$parameter_status <-
    ifelse(
      parameters$numerical_status ==
        "FAIL",
      "FAIL",
      ifelse(
        parameters$bootstrap_status ==
          "PASS",
        "PASS",
        "REVIEW"
      )
    )


  # ----------------------------------------------------------
  # ETA / EBE extraction and shrinkage
  # ----------------------------------------------------------

  eta <-
    .cp5_extract_subject_etas(
      fit
    )


  if (
    is.null(eta) ||
    !is.list(eta) ||
    is.null(eta$data) ||
    !nrow(eta$data)
  ) {

    stop(
      "Could not extract subject ETA values from frozen final fit."
    )
  }


  eta_targets <-
    setdiff(
      names(
        eta$data
      ),
      "ID"
    )


  if (!length(eta_targets)) {

    stop(
      "Frozen final fit contains no ETA targets for shrinkage."
    )
  }


  shrinkage <-
    .cp5_shrinkage(

      fit =
        fit,

      eta_data =
        eta$data,

      targets =
        eta_targets
    )


  if (
    is.null(shrinkage) ||
    !nrow(shrinkage)
  ) {

    stop(
      "ETA shrinkage calculation produced no rows."
    )
  }


  shrinkage$qualification_status <-
    ifelse(
      shrinkage$classification ==
        "LOW",
      "PASS",
      "REVIEW"
    )


  list(

    qualification =
      qualification,

    fit =
      fit,

    parameters =
      parameters,

    eta =
      eta,

    shrinkage =
      shrinkage,

    bootstrap_path =
      bootstrap_path,

    bootstrap_available =
      !is.null(bootstrap) &&
      nrow(bootstrap) > 0
  )
}


# ============================================================
# Read-only parameter qualification preflight
# ============================================================


.ai8_parameter_qualification_preflight <- function(
    app_root,
    project_name) {

  x <-
    .ai8_collect_parameter_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  list(

    status =
      "PASS",

    model_id =
      x$qualification$model_id,

    n_parameters =
      nrow(
        x$parameters
      ),

    parameter_names =
      as.character(
        x$parameters$parameter
      ),

    parameter_families =
      as.character(
        x$parameters$parameter_family
      ),

    bootstrap_available =
      x$bootstrap_available,

    n_eta =
      nrow(
        x$shrinkage
      ),

    eta_names =
      as.character(
        x$shrinkage$ETA
      ),

    shrinkage_classification =
      as.character(
        x$shrinkage$classification
      ),

    parameters =
      x$parameters,

    shrinkage =
      x$shrinkage
  )
}


# ============================================================
# Run Parameter Qualification
#
# No model fit or simulation occurs.
# ============================================================


.ai8_run_parameter_qualification <- function(
    app_root,
    project_name) {

  x <-
    .ai8_collect_parameter_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  qualification <-
    x$qualification


  parameters <-
    x$parameters


  shrinkage <-
    x$shrinkage


  # ----------------------------------------------------------
  # Component disposition
  # ----------------------------------------------------------

  n_parameter_fail <-
    sum(
      parameters$parameter_status ==
        "FAIL",
      na.rm = TRUE
    )


  n_parameter_review <-
    sum(
      parameters$parameter_status ==
        "REVIEW",
      na.rm = TRUE
    )


  n_shrinkage_review <-
    sum(
      shrinkage$qualification_status ==
        "REVIEW",
      na.rm = TRUE
    )


  status <-
    if (
      n_parameter_fail > 0L
    ) {

      "FAIL"

    } else if (
      n_parameter_review > 0L ||
      n_shrinkage_review > 0L
    ) {

      "REVIEW"

    } else {

      "PASS"
    }


  # ----------------------------------------------------------
  # Summary
  # ----------------------------------------------------------

  summary <-
    data.frame(

      MODEL_ID =
        qualification$model_id,

      COMPONENT =
        "PARAMETER_PLAUSIBILITY",

      STATUS =
        status,

      N_PARAMETERS =
        nrow(
          parameters
        ),

      N_PARAMETER_FAIL =
        n_parameter_fail,

      N_PARAMETER_REVIEW =
        n_parameter_review,

      N_ETA =
        nrow(
          shrinkage
        ),

      N_SHRINKAGE_REVIEW =
        n_shrinkage_review,

      BOOTSTRAP_UNCERTAINTY_AVAILABLE =
        x$bootstrap_available,

      UNCERTAINTY_SOURCE =
        if (
          x$bootstrap_available
        ) {
          paste(
            "AI08 nonparametric bootstrap:",
            "median, SD, percentile 95% CI, median bias, bootstrap CV"
          )
        } else {
          "Bootstrap uncertainty unavailable"
        },

      MODEL_BASED_SE_RSE_REPORTED =
        FALSE,

      COMPLETED_AT =
        format(
          Sys.time(),
          "%Y-%m-%d %H:%M:%S %Z"
        ),

      stringsAsFactors =
        FALSE
    )


  # ----------------------------------------------------------
  # Output directories
  # ----------------------------------------------------------

  tables_dir <-
    file.path(
      qualification$tables_dir,
      "Parameter_Qualification"
    )


  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  parameter_path <-
    file.path(
      tables_dir,
      "ai08_parameter_estimates_and_uncertainty.csv"
    )


  shrinkage_path <-
    file.path(
      tables_dir,
      "ai08_eta_shrinkage.csv"
    )


  flags_path <-
    file.path(
      tables_dir,
      "ai08_parameter_diagnostic_flags.csv"
    )


  summary_path <-
    file.path(
      qualification$tables_dir,
      "ai08_parameter_qualification_summary.csv"
    )


  # ----------------------------------------------------------
  # Compact diagnostic flags table
  # ----------------------------------------------------------

  parameter_flags <-
    data.frame(

      ITEM_TYPE =
        "PARAMETER",

      ITEM =
        parameters$parameter,

      STATUS =
        parameters$parameter_status,

      DETAIL =
        ifelse(
          parameters$parameter_status ==
            "PASS",
          parameters$numerical_detail,
          paste(
            parameters$numerical_detail,
            "| Bootstrap:",
            parameters$bootstrap_stability
          )
        ),

      stringsAsFactors =
        FALSE
    )


  shrinkage_flags <-
    data.frame(

      ITEM_TYPE =
        "ETA_SHRINKAGE",

      ITEM =
        shrinkage$ETA,

      STATUS =
        shrinkage$qualification_status,

      DETAIL =
        paste0(
          "SD shrinkage=",
          round(
            shrinkage$shrink_sd_percent,
            2
          ),
          "%; classification=",
          shrinkage$classification
        ),

      stringsAsFactors =
        FALSE
    )


  flags <-
    rbind(
      parameter_flags,
      shrinkage_flags
    )


  # ----------------------------------------------------------
  # Persist
  # ----------------------------------------------------------

  utils::write.csv(
    parameters,
    parameter_path,
    row.names = FALSE
  )


  utils::write.csv(
    shrinkage,
    shrinkage_path,
    row.names = FALSE
  )


  utils::write.csv(
    flags,
    flags_path,
    row.names = FALSE
  )


  utils::write.csv(
    summary,
    summary_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Persistent component status
  # ----------------------------------------------------------

  detail <-
    paste0(
      qualification$model_id,
      "; ",
      nrow(
        parameters
      ),
      " parameters evaluated; parameter FAIL=",
      n_parameter_fail,
      "; parameter REVIEW=",
      n_parameter_review,
      "; ETA shrinkage review=",
      n_shrinkage_review,
      "; bootstrap uncertainty=",
      if (
        x$bootstrap_available
      ) {
        "available"
      } else {
        "unavailable"
      },
      "."
    )


  .ai8_update_component_status(

    status_path =
      qualification$status_path,

    component =
      "PARAMETER_PLAUSIBILITY",

    status =
      status,

    detail =
      detail
  )


  list(

    status =
      status,

    model_id =
      qualification$model_id,

    n_parameters =
      nrow(
        parameters
      ),

    n_parameter_fail =
      n_parameter_fail,

    n_parameter_review =
      n_parameter_review,

    n_eta =
      nrow(
        shrinkage
      ),

    n_shrinkage_review =
      n_shrinkage_review,

    bootstrap_available =
      x$bootstrap_available,

    parameters =
      parameters,

    shrinkage =
      shrinkage,

    flags =
      flags,

    summary =
      summary,

    parameter_path =
      parameter_path,

    shrinkage_path =
      shrinkage_path,

    flags_path =
      flags_path,

    summary_path =
      summary_path
  )
}



# ============================================================
# AI08 Overall Qualification
#
# Aggregates the persistent qualification components for the
# currently frozen AI07 final model.
#
# No fitting.
# No simulation.
# No model selection.
#
# Overall dispositions:
#
#   QUALIFIED
#   REVIEW REQUIRED
#   NOT QUALIFIED
#   INCOMPLETE
#
# Scientist remains final decision authority.
# ============================================================


.ai8_overall_component_class <- function(
    component,
    status) {

  component <-
    toupper(
      trimws(
        as.character(
          component
        )
      )
    )


  status <-
    toupper(
      trimws(
        as.character(
          status
        )
      )
    )


  if (
    !nzchar(status) ||
    status %in%
      c(
        "NOT RUN",
        "INCOMPLETE",
        "MISSING"
      )
  ) {

    return(
      "INCOMPLETE"
    )
  }


  if (
    status %in%
      c(
        "FAIL",
        "FAILED",
        "NOT QUALIFIED"
      )
  ) {

    return(
      "FAIL"
    )
  }


  if (
    status %in%
      c(
        "REVIEW",
        "REVIEW REQUIRED",
        "CAUTION"
      )
  ) {

    return(
      "REVIEW"
    )
  }


  if (
    identical(
      component,
      "FINAL_MODEL_INTAKE"
    )
  ) {

    if (
      status %in%
        c(
          "COMPLETE",
          "PASS",
          "QUALIFIED"
        )
    ) {

      return(
        "ACCEPTABLE"
      )
    }

  } else {

    if (
      status %in%
        c(
          "PASS",
          "COMPLETE",
          "QUALIFIED"
        )
    ) {

      return(
        "ACCEPTABLE"
      )
    }
  }


  # Unknown status is not silently accepted.
  "REVIEW"
}


.ai8_run_overall_qualification <- function(
    app_root,
    project_name) {

  qualification <-
    .ai8_current_qualification(
      app_root =
        app_root,
      project_name =
        project_name
    )


  status_path <-
    qualification$status_path


  if (!file.exists(status_path)) {

    stop(
      "AI08 component-status artifact was not found: ",
      status_path
    )
  }


  status_table <-
    utils::read.csv(
      status_path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )


  required_columns <-
    c(
      "COMPONENT",
      "STATUS",
      "DETAIL",
      "COMPLETED_AT"
    )


  missing_columns <-
    setdiff(
      required_columns,
      names(
        status_table
      )
    )


  if (length(missing_columns)) {

    stop(
      paste(
        "AI08 component-status artifact is missing:",
        paste(
          missing_columns,
          collapse = ", "
        )
      )
    )
  }


  # ----------------------------------------------------------
  # Required qualification components
  # ----------------------------------------------------------

  required <-
    data.frame(

      COMPONENT =
        c(
          "FINAL_MODEL_INTAKE",
          "FORMAL_GOF",
          "VPC",
          "BOOTSTRAP",
          "NPDE",
          "PARAMETER_PLAUSIBILITY"
        ),

      DISPLAY_LABEL =
        c(
          "Final Model Intake",
          "Formal GOF",
          "VPC",
          "Bootstrap",
          "NPDE",
          "Parameter Qualification"
        ),

      stringsAsFactors =
        FALSE
    )


  component_matrix <-
    required


  component_matrix$STATUS <-
    ""


  component_matrix$DETAIL <-
    ""


  component_matrix$COMPLETED_AT <-
    ""


  for (
    i in seq_len(
      nrow(
        component_matrix
      )
    )
  ) {

    component <-
      component_matrix$COMPONENT[i]


    j <-
      match(
        component,
        status_table$COMPONENT
      )


    if (!is.na(j)) {

      component_matrix$STATUS[i] <-
        as.character(
          status_table$STATUS[j]
        )


      component_matrix$DETAIL[i] <-
        as.character(
          status_table$DETAIL[j]
        )


      component_matrix$COMPLETED_AT[i] <-
        as.character(
          status_table$COMPLETED_AT[j]
        )
    }
  }


  component_matrix$QUALIFICATION_CLASS <-
    mapply(

      .ai8_overall_component_class,

      component =
        component_matrix$COMPONENT,

      status =
        component_matrix$STATUS,

      USE.NAMES =
        FALSE
    )


  # ----------------------------------------------------------
  # Counts
  # ----------------------------------------------------------

  n_acceptable <-
    sum(
      component_matrix$QUALIFICATION_CLASS ==
        "ACCEPTABLE"
    )


  n_review <-
    sum(
      component_matrix$QUALIFICATION_CLASS ==
        "REVIEW"
    )


  n_fail <-
    sum(
      component_matrix$QUALIFICATION_CLASS ==
        "FAIL"
    )


  n_incomplete <-
    sum(
      component_matrix$QUALIFICATION_CLASS ==
        "INCOMPLETE"
    )


  # ----------------------------------------------------------
  # Overall hierarchy
  #
  # Known failure takes precedence.
  # Otherwise unfinished work remains INCOMPLETE.
  # Otherwise review flags require scientist review.
  # ----------------------------------------------------------

  overall_disposition <-
    if (
      n_fail > 0L
    ) {

      "NOT QUALIFIED"

    } else if (
      n_incomplete > 0L
    ) {

      "INCOMPLETE"

    } else if (
      n_review > 0L
    ) {

      "REVIEW REQUIRED"

    } else {

      "QUALIFIED"
    }


  # ----------------------------------------------------------
  # Qualification intensity
  # ----------------------------------------------------------

  intensity <-
    toupper(
      trimws(
        .ai8_npde_config_value(
          qualification,
          "Qualification intensity",
          "DEVELOPMENT"
        )
      )
    )


  if (
    !intensity %in%
      c(
        "DEVELOPMENT",
        "FORMAL"
      )
  ) {

    intensity <-
      "DEVELOPMENT"
  }


  decision_authority <-
    .ai8_npde_config_value(
      qualification,
      "Qualification decision authority",
      "Scientist"
    )


  # ----------------------------------------------------------
  # Explanation
  # ----------------------------------------------------------

  disposition_detail <-
    if (
      identical(
        overall_disposition,
        "QUALIFIED"
      )
    ) {

      paste(
        "All required qualification components completed",
        "without FAIL or REVIEW dispositions."
      )

    } else if (
      identical(
        overall_disposition,
        "REVIEW REQUIRED"
      )
    ) {

      paste0(
        n_review,
        " required qualification component(s) require review."
      )

    } else if (
      identical(
        overall_disposition,
        "NOT QUALIFIED"
      )
    ) {

      paste0(
        n_fail,
        " required qualification component(s) failed."
      )

    } else {

      paste0(
        n_incomplete,
        " required qualification component(s) remain incomplete."
      )
    }


  # ----------------------------------------------------------
  # Persistent artifacts
  # ----------------------------------------------------------

  tables_dir <-
    file.path(
      qualification$tables_dir,
      "Overall_Qualification"
    )


  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  matrix_path <-
    file.path(
      tables_dir,
      "ai08_overall_component_matrix.csv"
    )


  summary_path <-
    file.path(
      qualification$tables_dir,
      "ai08_overall_qualification_summary.csv"
    )


  summary <-
    data.frame(

      MODEL_ID =
        qualification$model_id,

      QUALIFICATION_INTENSITY =
        intensity,

      OVERALL_DISPOSITION =
        overall_disposition,

      REQUIRED_COMPONENTS =
        nrow(
          required
        ),

      ACCEPTABLE_COMPONENTS =
        n_acceptable,

      REVIEW_COMPONENTS =
        n_review,

      FAILED_COMPONENTS =
        n_fail,

      INCOMPLETE_COMPONENTS =
        n_incomplete,

      DECISION_AUTHORITY =
        decision_authority,

      DETAIL =
        disposition_detail,

      COMPLETED_AT =
        format(
          Sys.time(),
          "%Y-%m-%d %H:%M:%S %Z"
        ),

      stringsAsFactors =
        FALSE
    )


  utils::write.csv(
    component_matrix,
    matrix_path,
    row.names = FALSE
  )


  utils::write.csv(
    summary,
    summary_path,
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Persistent overall component status
  # ----------------------------------------------------------

  status_detail <-
    paste0(
      qualification$model_id,
      "; intensity=",
      intensity,
      "; ",
      n_acceptable,
      "/",
      nrow(
        required
      ),
      " required components acceptable; review=",
      n_review,
      "; fail=",
      n_fail,
      "; incomplete=",
      n_incomplete,
      ". ",
      disposition_detail
    )


  .ai8_update_component_status(

    status_path =
      qualification$status_path,

    component =
      "OVERALL_QUALIFICATION",

    status =
      overall_disposition,

    detail =
      status_detail
  )


  list(

    status =
      overall_disposition,

    model_id =
      qualification$model_id,

    intensity =
      intensity,

    required_components =
      nrow(
        required
      ),

    acceptable_components =
      n_acceptable,

    review_components =
      n_review,

    failed_components =
      n_fail,

    incomplete_components =
      n_incomplete,

    decision_authority =
      decision_authority,

    detail =
      disposition_detail,

    component_matrix =
      component_matrix,

    summary =
      summary,

    matrix_path =
      matrix_path,

    summary_path =
      summary_path
  )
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
