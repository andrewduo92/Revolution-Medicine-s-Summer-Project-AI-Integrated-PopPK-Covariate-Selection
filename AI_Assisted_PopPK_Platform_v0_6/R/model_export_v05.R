# ============================================================
# Model Export v0.5
#
# Generates interoperability packages for finalized models.
#
# Supported model sources:
#   Original Classical
#   SCM-Informed
#   AI-Informed
#
# NONMEM output is a TEMPLATE ONLY.
# NONMEM is not executed or validated by this application.
# ============================================================


.me5_slug <- function(x) {

  x <- trimws(as.character(x)[1])
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.me5_run_dirs <- function(root) {

  if (!dir.exists(root)) {
    return(character())
  }

  x <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  x <- x[
    grepl("^run_", basename(x))
  ]

  sort(
    x,
    decreasing = TRUE
  )
}


.me5_latest_run <- function(root) {

  x <- .me5_run_dirs(root)

  if (!length(x)) {
    return(NULL)
  }

  x[1]
}


.me5_read_csv <- function(path) {

  if (
    is.null(path) ||
    !file.exists(path)
  ) {
    return(NULL)
  }

  utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    na.strings = c(
      "",
      ".",
      "NA"
    )
  )
}


.me5_latest_model_setup <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .me5_slug(project_name),
    "model_setup"
  )

  if (!dir.exists(root)) {
    return(NULL)
  }

  x <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  x <- x[
    grepl(
      "^model_setup_",
      basename(x)
    )
  ]

  x <- sort(
    x,
    decreasing = TRUE
  )

  if (!length(x)) {
    return(NULL)
  }

  x[1]
}


.me5_latest_stage08 <- function(
    app_root,
    project_name) {

  .me5_latest_run(
    file.path(
      app_root,
      "projects",
      .me5_slug(project_name),
      "classical_poppk",
      "08_Qualification_ETA_Export"
    )
  )
}


.me5_latest_scm <- function(
    app_root,
    project_name) {

  .me5_latest_run(
    file.path(
      app_root,
      "projects",
      .me5_slug(project_name),
      "comparison_reporting",
      "01_SCM_Informed"
    )
  )
}


.me5_latest_ai07 <- function(
    app_root,
    project_name) {

  .me5_latest_run(
    file.path(
      app_root,
      "projects",
      .me5_slug(project_name),
      "ai_integration",
      "07_AI_NLME_Refit"
    )
  )
}


.me5_unique_output <- function(
    app_root,
    project_name,
    model_key) {

  root <- file.path(
    app_root,
    "projects",
    .me5_slug(project_name),
    "comparison_reporting",
    "03_Model_Export",
    .me5_slug(model_key)
  )

  dir.create(
    root,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  out <- file.path(
    root,
    paste0(
      "run_",
      stamp
    )
  )

  i <- 1L

  while (dir.exists(out)) {

    out <- file.path(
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
    out,
    recursive = TRUE,
    showWarnings = FALSE
  )

  out
}


.me5_stage08_data <- function(
    app_root,
    project_name) {

  run <- .me5_latest_stage08(
    app_root,
    project_name
  )

  if (is.null(run)) {

    stop(
      "No completed Classical Stage08 package detected."
    )
  }

  path <- file.path(
    run,
    "Data",
    "stage08_selected_model_input.csv"
  )

  x <- .me5_read_csv(path)

  if (
    is.null(x) ||
    !nrow(x)
  ) {

    stop(
      "Stage08 selected model input is unavailable."
    )
  }

  x
}


.me5_base_nonmem <- function(
    app_root,
    project_name) {

  setup <- .me5_latest_model_setup(
    app_root,
    project_name
  )

  if (is.null(setup)) {

    stop(
      "No saved model_setup NONMEM template was detected."
    )
  }

  ctl <- file.path(
    setup,
    "nonmem_base_model.ctl"
  )

  data <- file.path(
    setup,
    "nonmem_data.csv"
  )

  if (!file.exists(ctl)) {

    stop(
      "Saved NONMEM base control stream is unavailable."
    )
  }

  if (!file.exists(data)) {

    stop(
      "Saved NONMEM numeric dataset is unavailable."
    )
  }

  list(
    setup = setup,
    ctl = ctl,
    data = data
  )
}


.me5_subject_covariates <- function(data) {

  if (!"ID" %in% names(data)) {

    stop(
      "Stage08 data do not contain ID."
    )
  }

  wanted <- intersect(
    c(
      "ID",
      "WT",
      "CRCL",
      "AGE",
      "SEX",
      "LIVER_METS"
    ),
    names(data)
  )

  x <- data[
    !duplicated(data$ID),
    wanted,
    drop = FALSE
  ]

  if ("SEX" %in% names(x)) {

    x$SEX_MALE <-
      ifelse(
        tolower(
          trimws(
            as.character(x$SEX)
          )
        ) ==
          "male",
        1,
        0
      )
  }

  x
}


.me5_reference_median <- function(
    data,
    covariate) {

  if (!covariate %in% names(data)) {
    return(NA_real_)
  }

  subject <- data[
    !duplicated(data$ID),
    ,
    drop = FALSE
  ]

  suppressWarnings(
    stats::median(
      as.numeric(
        subject[[covariate]]
      ),
      na.rm = TRUE
    )
  )
}


.me5_ai_spec <- function(
    app_root,
    project_name,
    stage08_data) {

  run <- .me5_latest_ai07(
    app_root,
    project_name
  )

  if (is.null(run)) {

    stop(
      "No completed AI07 AI-informed model detected."
    )
  }


  relationships <- .me5_read_csv(
    file.path(
      run,
      "Tables",
      "ai07_selected_relationships.csv"
    )
  )


  effects <- .me5_read_csv(
    file.path(
      run,
      "Tables",
      "ai07_covariate_effect_estimates.csv"
    )
  )


  if (
    is.null(relationships) ||
    !nrow(relationships)
  ) {

    stop(
      "AI07 selected relationship table is unavailable."
    )
  }


  if (
    is.null(effects) ||
    !nrow(effects)
  ) {

    stop(
      "AI07 covariate effect estimates are unavailable."
    )
  }


  out <- data.frame(
    parameter =
      toupper(
        as.character(
          relationships$parameter
        )
      ),

    covariate =
      as.character(
        relationships$source_covariate
      ),

    selected_form =
      as.character(
        relationships$selected_form
      ),

    reference_value =
      suppressWarnings(
        as.numeric(
          relationships$reference_value
        )
      ),

    scale_value =
      suppressWarnings(
        as.numeric(
          relationships$scale_value
        )
      ),

    level_value =
      as.character(
        relationships$level_value
      ),

    theta_name =
      as.character(
        relationships$theta_name
      ),

    stringsAsFactors = FALSE
  )


  out <- merge(
    out,
    effects[
      ,
      c(
        "theta_name",
        "estimate"
      ),
      drop = FALSE
    ],
    by = "theta_name",
    all.x = TRUE,
    sort = FALSE
  )


  # Recover median reference if a future AI07 export
  # leaves POWER_MEDIAN reference blank.

  for (i in seq_len(nrow(out))) {

    if (
      identical(
        out$selected_form[i],
        "POWER_MEDIAN"
      ) &&
      !is.finite(
        out$reference_value[i]
      )
    ) {

      out$reference_value[i] <-
        .me5_reference_median(
          stage08_data,
          out$covariate[i]
        )
    }
  }


  out
}


.me5_scm_spec <- function(
    app_root,
    project_name,
    stage08_data) {

  run <- .me5_latest_scm(
    app_root,
    project_name
  )

  if (is.null(run)) {

    stop(
      "No completed SCM-informed model detected."
    )
  }


  relationships <- .me5_read_csv(
    file.path(
      run,
      "Tables",
      "scm_selected_relationships.csv"
    )
  )


  effects <- .me5_read_csv(
    file.path(
      run,
      "Tables",
      "scm_covariate_effect_estimates.csv"
    )
  )


  if (
    is.null(relationships) ||
    !nrow(relationships)
  ) {

    stop(
      "SCM selected relationship table is unavailable."
    )
  }


  out <- data.frame(
    parameter =
      toupper(
        as.character(
          relationships$parameter
        )
      ),

    covariate =
      as.character(
        relationships$covariate
      ),

    selected_form =
      NA_character_,

    reference_value =
      NA_real_,

    scale_value =
      NA_real_,

    level_value =
      NA_character_,

    theta_name =
      as.character(
        relationships$theta_name
      ),

    stringsAsFactors = FALSE
  )


  for (i in seq_len(nrow(out))) {

    cov <- out$covariate[i]

    if (
      cov %in%
        c(
          "WT",
          "CRCL"
        )
    ) {

      out$selected_form[i] <-
        "POWER_MEDIAN"

      out$reference_value[i] <-
        .me5_reference_median(
          stage08_data,
          cov
        )

    } else if (
      identical(
        cov,
        "AGE"
      )
    ) {

      out$selected_form[i] <-
        "CENTERED_10_MEDIAN"

      out$reference_value[i] <-
        .me5_reference_median(
          stage08_data,
          "AGE"
        )

      out$scale_value[i] <- 10

    } else if (
      identical(
        cov,
        "SEX_MALE"
      )
    ) {

      out$selected_form[i] <-
        "BINARY_LEVEL"

      out$level_value[i] <- "1"

    } else {

      stop(
        paste(
          "Unsupported SCM covariate export form:",
          cov
        )
      )
    }
  }


  if (
    !is.null(effects) &&
    nrow(effects)
  ) {

    estimate_table <- data.frame(
      theta_name =
        as.character(
          effects$theta
        ),

      estimate =
        suppressWarnings(
          as.numeric(
            effects$estimate
          )
        ),

      stringsAsFactors = FALSE
    )


    out <- merge(
      out,
      estimate_table,
      by = "theta_name",
      all.x = TRUE,
      sort = FALSE
    )

  } else {

    out$estimate <- NA_real_
  }


  out
}


.me5_covariate_spec <- function(
    app_root,
    project_name,
    model_key,
    stage08_data) {

  if (
    identical(
      model_key,
      "classical"
    )
  ) {

    return(
      data.frame(
        parameter = character(),
        covariate = character(),
        selected_form = character(),
        reference_value = numeric(),
        scale_value = numeric(),
        level_value = character(),
        theta_name = character(),
        estimate = numeric(),
        stringsAsFactors = FALSE
      )
    )
  }


  if (
    identical(
      model_key,
      "scm"
    )
  ) {

    return(
      .me5_scm_spec(
        app_root,
        project_name,
        stage08_data
      )
    )
  }


  if (
    identical(
      model_key,
      "ai"
    )
  ) {

    return(
      .me5_ai_spec(
        app_root,
        project_name,
        stage08_data
      )
    )
  }


  stop(
    "Unknown export model."
  )
}


.me5_nonmem_data <- function(
    base_path,
    stage08_data,
    cov_spec,
    output_path) {

  base <- utils::read.csv(
    base_path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    na.strings = c(
      "",
      ".",
      "NA"
    )
  )


  id_name <-
    if (
      "@ID" %in% names(base)
    ) {
      "@ID"
    } else if (
      "ID" %in% names(base)
    ) {
      "ID"
    } else {
      stop(
        "NONMEM base dataset has no ID column."
      )
    }


  internal_id <- base[[id_name]]


  subject <- .me5_subject_covariates(
    stage08_data
  )


  needed <- unique(
    as.character(
      cov_spec$covariate
    )
  )

  needed <- needed[
    nzchar(needed)
  ]


  for (cov in needed) {

    source_cov <-
      if (
        identical(
          cov,
          "SEX_MALE"
        )
      ) {
        "SEX_MALE"
      } else {
        cov
      }


    if (!source_cov %in% names(subject)) {

      stop(
        paste(
          "Required NONMEM covariate is unavailable:",
          source_cov
        )
      )
    }


    idx <- match(
      internal_id,
      subject$ID
    )


    base[[cov]] <-
      subject[[source_cov]][idx]
  }


  utils::write.table(
    base,
    output_path,
    sep = ",",
    row.names = FALSE,
    col.names = TRUE,
    quote = FALSE,
    na = "."
  )


  base
}


.me5_factor_name <- function(
    parameter,
    covariate) {

  paste0(
    toupper(parameter),
    "_",
    gsub(
      "[^A-Za-z0-9]+",
      "_",
      toupper(covariate)
    )
  )
}


.me5_nonmem_pk <- function(cov_spec) {

  lines <- c(
    "$PK",
    "TVKA=THETA(1)",
    "TVCL=THETA(2)",
    "TVVC=THETA(3)",
    "TVQ=THETA(4)",
    "TVVP=THETA(5)"
  )


  cl_factors <- character()
  vc_factors <- character()


  if (nrow(cov_spec)) {

    for (i in seq_len(nrow(cov_spec))) {

      parameter <-
        toupper(
          cov_spec$parameter[i]
        )

      covariate <-
        as.character(
          cov_spec$covariate[i]
        )

      form <-
        as.character(
          cov_spec$selected_form[i]
        )

      theta_index <- 5L + i

      factor <- .me5_factor_name(
        parameter,
        covariate
      )


      if (
        identical(
          form,
          "POWER_MEDIAN"
        )
      ) {

        ref <- cov_spec$reference_value[i]

        if (!is.finite(ref)) {

          stop(
            paste(
              "POWER_MEDIAN requires reference for",
              covariate
            )
          )
        }


        lines <- c(
          lines,
          sprintf(
            "%s=(%s/%.10g)**THETA(%d)",
            factor,
            covariate,
            ref,
            theta_index
          )
        )


      } else if (
        identical(
          form,
          "CENTERED_10_MEDIAN"
        )
      ) {

        ref <- cov_spec$reference_value[i]

        if (!is.finite(ref)) {

          stop(
            paste(
              "CENTERED_10_MEDIAN requires reference for",
              covariate
            )
          )
        }


        lines <- c(
          lines,
          sprintf(
            "%s=EXP(THETA(%d)*((%s-%.10g)/10))",
            factor,
            theta_index,
            covariate,
            ref
          )
        )


      } else if (
        identical(
          form,
          "BINARY_LEVEL"
        )
      ) {

        # Current finalized binary covariates are exported as
        # explicit numeric 0/1 columns, so the indicator itself
        # multiplies THETA.

        lines <- c(
          lines,
          sprintf(
            "%s=EXP(THETA(%d)*%s)",
            factor,
            theta_index,
            covariate
          )
        )


      } else {

        stop(
          paste(
            "NONMEM export does not yet support form:",
            form
          )
        )
      }


      if (
        identical(
          parameter,
          "CL"
        )
      ) {

        cl_factors <- c(
          cl_factors,
          factor
        )

      } else if (
        parameter %in%
          c(
            "VC",
            "V2"
          )
      ) {

        vc_factors <- c(
          vc_factors,
          factor
        )

      } else {

        stop(
          paste(
            "NONMEM export currently supports",
            "covariates on CL and Vc only."
          )
        )
      }
    }
  }


  cl_rhs <- paste(
    c(
      "TVCL",
      cl_factors,
      "EXP(ETA(1))"
    ),
    collapse = "*"
  )


  vc_rhs <- paste(
    c(
      "TVVC",
      vc_factors,
      "EXP(ETA(2))"
    ),
    collapse = "*"
  )


  c(
    lines,
    "KA=TVKA",
    paste0(
      "CL=",
      cl_rhs
    ),
    paste0(
      "V2=",
      vc_rhs
    ),
    "Q=TVQ",
    "V3=TVVP",
    "S2=V2"
  )
}


.me5_control_stream <- function(
    base_ctl,
    project_name,
    model_label,
    cov_spec) {

  base <- readLines(
    base_ctl,
    warn = FALSE
  )


  # ----------------------------------------------------------
  # Problem
  # ----------------------------------------------------------

  i <- grep(
    "^\\$PROBLEM",
    base
  )

  if (length(i)) {

    base[i[1]] <-
      paste(
        "$PROBLEM",
        project_name,
        model_label
      )
  }


  # ----------------------------------------------------------
  # Input
  # ----------------------------------------------------------

  covariates <- unique(
    as.character(
      cov_spec$covariate
    )
  )

  covariates <- covariates[
    nzchar(covariates)
  ]


  i <- grep(
    "^\\$INPUT",
    base
  )

  if (!length(i)) {

    stop(
      "Base NONMEM template does not contain $INPUT."
    )
  }


  base[i[1]] <- paste(
    c(
      "$INPUT",
      "ID",
      "TIME",
      "DV",
      "AMT",
      "EVID",
      "CMT",
      "MDV",
      "TAD",
      "DOSESEQ",
      covariates
    ),
    collapse = " "
  )


  # ----------------------------------------------------------
  # Replace PK section
  # ----------------------------------------------------------

  pk_start <- grep(
    "^\\$PK",
    base
  )

  error_start <- grep(
    "^\\$ERROR",
    base
  )


  if (
    !length(pk_start) ||
    !length(error_start)
  ) {

    stop(
      "Base NONMEM template does not contain $PK/$ERROR."
    )
  }


  pk <- .me5_nonmem_pk(
    cov_spec
  )


  base <- c(
    base[
      seq_len(
        pk_start[1] - 1L
      )
    ],
    pk,
    base[
      error_start[1]:
        length(base)
    ]
  )


  # ----------------------------------------------------------
  # Add covariate THETAs before OMEGA
  # ----------------------------------------------------------

  theta_start <- grep(
    "^\\$THETA",
    base
  )

  omega_start <- grep(
    "^\\$OMEGA",
    base
  )


  if (
    !length(theta_start) ||
    !length(omega_start)
  ) {

    stop(
      "Base NONMEM template does not contain $THETA/$OMEGA."
    )
  }


  original_theta <- base[
    theta_start[1]:
      (omega_start[1] - 1L)
  ]


  if (nrow(cov_spec)) {

    extra_theta <- vapply(
      seq_len(nrow(cov_spec)),
      function(i) {

        estimate <-
          suppressWarnings(
            as.numeric(
              cov_spec$estimate[i]
            )
          )


        if (!is.finite(estimate)) {
          estimate <- 0
        }


        sprintf(
          "(-10, %.10g, 10) ; %d %s -> %s [%s]",
          estimate,
          5L + i,
          cov_spec$covariate[i],
          cov_spec$parameter[i],
          cov_spec$selected_form[i]
        )
      },
      character(1)
    )


    new_theta <- c(
      original_theta,
      extra_theta
    )

  } else {

    new_theta <- original_theta
  }


  omega_start <- grep(
    "^\\$OMEGA",
    base
  )


  base <- c(
    base[
      seq_len(
        theta_start[1] - 1L
      )
    ],
    new_theta,
    base[
      omega_start[1]:
        length(base)
    ]
  )


  c(
    paste0(
      "; Final model export generated ",
      format(
        Sys.time(),
        "%Y-%m-%d %H:%M:%S %Z"
      )
    ),
    "; NONMEM interoperability template. Review before production use.",
    "; This application does not execute or validate NONMEM.",
    base
  )
}


.me5_model_source <- function(
    app_root,
    project_name,
    model_key) {

  if (
    identical(
      model_key,
      "scm"
    )
  ) {

    run <- .me5_latest_scm(
      app_root,
      project_name
    )

    path <- file.path(
      run,
      "Models",
      "scm_informed_model.R"
    )

    if (file.exists(path)) {
      return(path)
    }
  }


  if (
    identical(
      model_key,
      "ai"
    )
  ) {

    run <- .me5_latest_ai07(
      app_root,
      project_name
    )

    path <- file.path(
      run,
      "Models",
      "ai07_informed_model.R"
    )

    if (file.exists(path)) {
      return(path)
    }
  }


  ""
}


.me5_generate <- function(
    app_root,
    project_name,
    model_key) {

  model_key <-
    match.arg(
      model_key,
      c(
        "classical",
        "scm",
        "ai"
      )
    )


  model_label <- switch(
    model_key,
    classical =
      "Original Classical",
    scm =
      "SCM-Informed",
    ai =
      "AI-Informed"
  )


  stage08_data <- .me5_stage08_data(
    app_root,
    project_name
  )


  base <- .me5_base_nonmem(
    app_root,
    project_name
  )


  cov_spec <- .me5_covariate_spec(
    app_root,
    project_name,
    model_key,
    stage08_data
  )


  out <- .me5_unique_output(
    app_root,
    project_name,
    model_key
  )


  # ----------------------------------------------------------
  # Model specification
  # ----------------------------------------------------------

  summary <- data.frame(
    Item = c(
      "Project",
      "Selected model",
      "Structural model",
      "Absorption",
      "Estimation",
      "IIV",
      "Residual error",
      "Number of covariate effects",
      "NONMEM status"
    ),

    Value = c(
      project_name,
      model_label,
      "Oral two-compartment",
      "First-order",
      "FOCEI",
      "CL, Vc",
      "Proportional",
      nrow(cov_spec),
      paste(
        "Interoperability template only;",
        "not executed or validated in this application"
      )
    ),

    stringsAsFactors = FALSE
  )


  utils::write.csv(
    summary,
    file.path(
      out,
      "model_specification.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    cov_spec,
    file.path(
      out,
      "covariate_specification.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # NONMEM numeric data
  # ----------------------------------------------------------

  nonmem_data_path <- file.path(
    out,
    "nonmem_data.csv"
  )


  .me5_nonmem_data(
    base$data,
    stage08_data,
    cov_spec,
    nonmem_data_path
  )


  # ----------------------------------------------------------
  # NONMEM control stream
  # ----------------------------------------------------------

  ctl_lines <- .me5_control_stream(
    base$ctl,
    project_name,
    model_label,
    cov_spec
  )


  ctl_path <- file.path(
    out,
    "final_nonmem_control_stream.ctl"
  )


  writeLines(
    ctl_lines,
    ctl_path
  )


  # ----------------------------------------------------------
  # nlmixr2 model source when available
  # ----------------------------------------------------------

  source_model <- .me5_model_source(
    app_root,
    project_name,
    model_key
  )


  if (
    nzchar(source_model) &&
    file.exists(source_model)
  ) {

    file.copy(
      source_model,
      file.path(
        out,
        "nlmixr2_model.R"
      ),
      overwrite = TRUE
    )
  }


  # ----------------------------------------------------------
  # Lineage
  # ----------------------------------------------------------

  lineage <- data.frame(
    item = c(
      "Project",
      "Selected model",
      "Base model setup",
      "Classical Stage08 source",
      "SCM source",
      "AI07 source",
      "Created"
    ),

    value = c(
      project_name,
      model_label,
      base$setup,
      .me5_latest_stage08(
        app_root,
        project_name
      ),
      if (
        identical(
          model_key,
          "scm"
        )
      ) {
        .me5_latest_scm(
          app_root,
          project_name
        )
      } else {
        "NOT USED"
      },
      if (
        identical(
          model_key,
          "ai"
        )
      ) {
        .me5_latest_ai07(
          app_root,
          project_name
        )
      } else {
        "NOT USED"
      },
      format(
        Sys.time(),
        "%Y-%m-%d %H:%M:%S %Z"
      )
    ),

    stringsAsFactors = FALSE
  )


  utils::write.csv(
    lineage,
    file.path(
      out,
      "export_lineage.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # README
  # ----------------------------------------------------------

  writeLines(
    c(
      "FINAL MODEL EXPORT",
      "==================",
      "",
      paste0(
        "Project: ",
        project_name
      ),
      paste0(
        "Model: ",
        model_label
      ),
      "",
      "NONMEM interoperability template",
      "--------------------------------",
      paste(
        "The generated NONMEM control stream is a",
        "template for external review and execution."
      ),
      paste(
        "This application does not execute or",
        "validate NONMEM."
      ),
      "",
      paste0(
        "Covariate effects: ",
        nrow(cov_spec)
      ),
      "",
      "Files:",
      "  final_nonmem_control_stream.ctl",
      "  nonmem_data.csv",
      "  model_specification.csv",
      "  covariate_specification.csv",
      "  export_lineage.csv",
      "  nlmixr2_model.R (when available)"
    ),
    file.path(
      out,
      "README.txt"
    )
  )


  # ----------------------------------------------------------
  # Manifest
  # ----------------------------------------------------------

  files <- list.files(
    out,
    full.names = TRUE
  )


  manifest <- data.frame(
    file = basename(files),
    size_bytes =
      as.numeric(
        file.info(files)$size
      ),
    stringsAsFactors = FALSE
  )


  utils::write.csv(
    manifest,
    file.path(
      out,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # ZIP
  # ----------------------------------------------------------

  zip_path <- file.path(
    out,
    paste0(
      "model_export_",
      model_key,
      ".zip"
    )
  )


  old <- getwd()

  on.exit(
    setwd(old),
    add = TRUE
  )


  setwd(out)


  zip_files <- list.files(
    ".",
    all.files = FALSE
  )


  zip_files <- zip_files[
    !grepl(
      "\\.zip$",
      zip_files,
      ignore.case = TRUE
    )
  ]


  utils::zip(
    zipfile = basename(zip_path),
    files = zip_files
  )


  list(
    status = "COMPLETE",
    model = model_label,
    output_dir = out,
    zip_path = zip_path,
    summary = summary,
    covariates = cov_spec,
    manifest = manifest
  )
}
