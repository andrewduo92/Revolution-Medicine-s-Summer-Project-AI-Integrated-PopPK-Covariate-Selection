# ============================================================
# Classical PopPK Stage 07
# Controlled SCM
#
# Validated scope:
#   Oral 2CMT
#   FOCEI
#   Proportional RUV
#   IIV on CL and Vc
#
# Stage 02 is the modeling-data and fit source of truth.
# ============================================================


.cp7_read_csv <- function(path) {

  utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}


.cp7_latest_stage02_run <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "02_IIV_RUV_FOCEI"
  )


  if (!dir.exists(root)) {

    stop(
      paste(
        "Stage 02 output directory was not found for project:",
        project_name
      )
    )
  }


  runs <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )


  runs <- runs[
    grepl(
      "^run_[0-9]{8}_[0-9]{6}$",
      basename(runs)
    )
  ]


  if (!length(runs)) {

    stop(
      "No Stage 02 runs were found."
    )
  }


  required <- c(
    "Fits/stage02_selected_fit.rds",
    "Tables/stage02_model_input.csv",
    "Tables/stage02_selected_model.csv"
  )


  complete <- vapply(
    runs,
    function(run_dir) {

      all(
        file.exists(
          file.path(
            run_dir,
            required
          )
        )
      )
    },
    logical(1)
  )


  runs <- runs[
    complete
  ]


  if (!length(runs)) {

    stop(
      paste(
        "No complete Stage 02 run was found.",
        "A selected fit, selected-model table, and",
        "stage02_model_input.csv are required."
      )
    )
  }


  runs[
    order(
      basename(runs),
      decreasing = TRUE
    )
  ][1]
}


.cp7_stage02_inputs <- function(
    app_root,
    project_name) {

  run_dir <-
    .cp7_latest_stage02_run(
      app_root,
      project_name
    )


  fit_path <- file.path(
    run_dir,
    "Fits",
    "stage02_selected_fit.rds"
  )


  data_path <- file.path(
    run_dir,
    "Tables",
    "stage02_model_input.csv"
  )


  selected_path <- file.path(
    run_dir,
    "Tables",
    "stage02_selected_model.csv"
  )


  list(
    run_dir = run_dir,

    fit_path = fit_path,

    data_path = data_path,

    selected_path = selected_path,

    fit = readRDS(
      fit_path
    ),

    data = .cp7_read_csv(
      data_path
    ),

    selected = .cp7_read_csv(
      selected_path
    )
  )
}


.cp7_project_config <- function(
    app_root,
    project_name) {

  path <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "config",
    "project.yml"
  )


  if (!file.exists(path)) {

    stop(
      paste(
        "Project configuration was not found:",
        path
      )
    )
  }


  if (!requireNamespace(
    "yaml",
    quietly = TRUE
  )) {

    stop(
      "Package 'yaml' is required for Stage 07."
    )
  }


  list(
    path = path,
    config = yaml::read_yaml(path)
  )
}


.cp7_character_vector <- function(x) {

  if (is.null(x)) {
    return(character())
  }


  unique(
    as.character(
      unlist(
        x,
        use.names = FALSE
      )
    )
  )
}


.cp7_configured_covariates <- function(config) {

  cov_cfg <- config$covariates


  continuous <-
    .cp7_character_vector(
      cov_cfg$continuous
    )


  categorical <-
    .cp7_character_vector(
      cov_cfg$categorical
    )


  list(
    continuous = continuous,
    categorical = categorical,
    all = unique(
      c(
        continuous,
        categorical
      )
    )
  )
}


.cp7_validate_selected_model <- function(
    selected,
    fit) {

  if (
    is.null(selected) ||
    !nrow(selected)
  ) {

    stop(
      "Stage 02 selected-model table is empty."
    )
  }


  residual_error <-
    if (
      "residual_error" %in%
      names(selected)
    ) {

      as.character(
        selected$residual_error[1]
      )

    } else {

      NA_character_
    }


  if (
    !identical(
      tolower(residual_error),
      "proportional"
    )
  ) {

    stop(
      paste(
        "Stage 07 validated SCM currently supports",
        "the proportional residual-error model only."
      )
    )
  }


  omega <- tryCatch(
    as.matrix(
      fit$omega
    ),
    error = function(e) NULL
  )


  if (
    is.null(omega) ||
    !length(omega)
  ) {

    stop(
      "Could not extract omega from the Stage 02 selected fit."
    )
  }


  eta_names <- tolower(
    rownames(omega)
  )


  eta_names <- gsub(
    "[.]",
    "_",
    eta_names
  )


  required_eta <- c(
    "eta_cl",
    "eta_vc"
  )


  if (
    !all(
      required_eta %in%
      eta_names
    )
  ) {

    stop(
      paste(
        "Stage 07 validated SCM currently requires",
        "IIV on CL and Vc."
      )
    )
  }


  extra_eta <- setdiff(
    eta_names,
    required_eta
  )


  if (length(extra_eta)) {

    stop(
      paste(
        "Stage 07 validated SCM currently supports",
        "the CL/Vc IIV structure only.",
        "Additional ETA terms detected:",
        paste(
          extra_eta,
          collapse = ", "
        )
      )
    )
  }


  TRUE
}


.cp7_binary_sex_male <- function(data) {

  if (
    "SEX_MALE" %in%
    names(data)
  ) {

    x <- suppressWarnings(
      as.numeric(
        data$SEX_MALE
      )
    )


    if (
      all(
        is.na(x) |
        x %in% c(0, 1)
      )
    ) {

      return(x)
    }
  }


  if (
    !"SEX" %in%
    names(data)
  ) {

    stop(
      "Neither SEX nor SEX_MALE was found in Stage 02 model input."
    )
  }


  raw <- data$SEX


  numeric_raw <- suppressWarnings(
    as.numeric(
      as.character(raw)
    )
  )


  observed_numeric <- unique(
    numeric_raw[
      is.finite(
        numeric_raw
      )
    ]
  )


  if (
    length(observed_numeric) &&
    all(
      observed_numeric %in%
      c(0, 1)
    )
  ) {

    return(
      numeric_raw
    )
  }


  x <- toupper(
    trimws(
      as.character(raw)
    )
  )


  out <- rep(
    NA_real_,
    length(x)
  )


  out[
    x %in%
    c(
      "M",
      "MALE"
    )
  ] <- 1


  out[
    x %in%
    c(
      "F",
      "FEMALE"
    )
  ] <- 0


  unresolved <- unique(
    x[
      !is.na(x) &
      nzchar(x) &
      is.na(out)
    ]
  )


  if (length(unresolved)) {

    stop(
      paste(
        "Could not safely derive SEX_MALE from SEX.",
        "Unrecognized value(s):",
        paste(
          unresolved,
          collapse = ", "
        )
      )
    )
  }


  out
}


.cp7_binary_ecog1 <- function(data) {

  if (
    "ECOG1" %in%
    names(data)
  ) {

    x <- suppressWarnings(
      as.numeric(
        data$ECOG1
      )
    )


    if (
      all(
        is.na(x) |
        x %in% c(0, 1)
      )
    ) {

      return(x)
    }
  }


  if (
    !"ECOG" %in%
    names(data)
  ) {

    stop(
      "Neither ECOG nor ECOG1 was found in Stage 02 model input."
    )
  }


  x <- suppressWarnings(
    as.numeric(
      as.character(
        data$ECOG
      )
    )
  )


  if (
    any(
      !is.na(data$ECOG) &
      !is.finite(x)
    )
  ) {

    stop(
      "ECOG could not be converted to numeric values."
    )
  }


  ifelse(
    is.na(x),
    NA_real_,
    as.numeric(
      x == 1
    )
  )
}


.cp7_subject_invariance <- function(
    data,
    columns) {

  ids <- unique(
    as.character(
      data$ID
    )
  )


  rows <- lapply(
    columns,
    function(column) {

      max_distinct <- max(
        vapply(
          ids,
          function(id) {

            x <- data[
              as.character(
                data$ID
              ) == id,
              column,
              drop = TRUE
            ]


            x <- x[
              !is.na(x)
            ]


            length(
              unique(x)
            )
          },
          integer(1)
        )
      )


      data.frame(
        covariate = column,
        max_distinct_values_per_subject =
          max_distinct,
        subject_invariant =
          max_distinct <= 1L,
        stringsAsFactors = FALSE
      )
    }
  )


  do.call(
    rbind,
    rows
  )
}


.cp7_prepare_covariates <- function(data) {

  required_event <- c(
    "ID",
    "TIME",
    "DV",
    "AMT",
    "EVID",
    "CMT",
    "MDV"
  )


  required_continuous <- c(
    "AGE",
    "WT",
    "CRCL",
    "ALB",
    "HGB"
  )


  missing <- setdiff(
    c(
      required_event,
      required_continuous
    ),
    names(data)
  )


  if (length(missing)) {

    stop(
      paste(
        "Stage 07 model input is missing required column(s):",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }


  data$SEX_MALE <-
    .cp7_binary_sex_male(
      data
    )


  data$ECOG1 <-
    .cp7_binary_ecog1(
      data
    )


  biological_covariates <- c(
    "AGE",
    "SEX_MALE",
    "WT",
    "CRCL",
    "ECOG1",
    "ALB",
    "HGB"
  )


  invariance <-
    .cp7_subject_invariance(
      data,
      biological_covariates
    )


  if (
    any(
      !invariance$subject_invariant
    )
  ) {

    bad <- invariance$covariate[
      !invariance$subject_invariant
    ]


    stop(
      paste(
        "Validated Stage 07 SCM requires subject-level",
        "time-invariant covariates.",
        "Time-varying value(s) detected for:",
        paste(
          bad,
          collapse = ", "
        )
      )
    )
  }


  ids <- unique(
    as.character(
      data$ID
    )
  )


  snapshot_rows <- match(
    ids,
    as.character(
      data$ID
    )
  )


  subject_data <- data[
    snapshot_rows,
    c(
      "ID",
      biological_covariates
    ),
    drop = FALSE
  ]


  numeric_columns <- c(
    "AGE",
    "WT",
    "CRCL",
    "ALB",
    "HGB"
  )


  for (column in numeric_columns) {

    subject_data[[column]] <-
      suppressWarnings(
        as.numeric(
          subject_data[[column]]
        )
      )


    if (
      any(
        !is.finite(
          subject_data[[column]]
        )
      )
    ) {

      stop(
        paste(
          "Non-finite subject-level values detected for",
          column
        )
      )
    }
  }


  positive_columns <- c(
    "WT",
    "CRCL",
    "ALB",
    "HGB"
  )


  for (column in positive_columns) {

    if (
      any(
        subject_data[[column]] <= 0
      )
    ) {

      stop(
        paste(
          "Validated log-centered transformation requires",
          column,
          "to be greater than zero."
        )
      )
    }
  }


  ref_age <- stats::median(
    subject_data$AGE
  )

  ref_wt <- stats::median(
    subject_data$WT
  )

  ref_crcl <- stats::median(
    subject_data$CRCL
  )

  ref_alb <- stats::median(
    subject_data$ALB
  )

  ref_hgb <- stats::median(
    subject_data$HGB
  )


  data$COV_AGE <-
    (
      as.numeric(
        data$AGE
      ) -
      ref_age
    ) / 10


  data$COV_SEX_MALE <-
    as.numeric(
      data$SEX_MALE
    )


  data$COV_WT <-
    log(
      as.numeric(
        data$WT
      ) /
      ref_wt
    )


  data$COV_CRCL <-
    log(
      as.numeric(
        data$CRCL
      ) /
      ref_crcl
    )


  data$COV_ECOG1 <-
    as.numeric(
      data$ECOG1
    )


  data$COV_ALB <-
    log(
      as.numeric(
        data$ALB
      ) /
      ref_alb
    )


  data$COV_HGB <-
    log(
      as.numeric(
        data$HGB
      ) /
      ref_hgb
    )


  transformed <- c(
    "COV_AGE",
    "COV_SEX_MALE",
    "COV_WT",
    "COV_CRCL",
    "COV_ECOG1",
    "COV_ALB",
    "COV_HGB"
  )


  if (
    any(
      !vapply(
        data[
          transformed
        ],
        function(x) {
          all(
            is.finite(x)
          )
        },
        logical(1)
      )
    )
  ) {

    stop(
      "One or more transformed SCM covariates contain non-finite values."
    )
  }


  reference_values <- data.frame(

    covariate = c(
      "AGE",
      "WT",
      "CRCL",
      "ALB",
      "HGB"
    ),

    reference_type = c(
      "median",
      "median",
      "median",
      "median",
      "median"
    ),

    reference_value = c(
      ref_age,
      ref_wt,
      ref_crcl,
      ref_alb,
      ref_hgb
    ),

    transformation = c(
      "(AGE - median AGE) / 10",
      "log(WT / median WT)",
      "log(CRCL / median CRCL)",
      "log(ALB / median ALB)",
      "log(HGB / median HGB)"
    ),

    stringsAsFactors = FALSE
  )


  list(
    data = data,
    subject_data = subject_data,
    invariance = invariance,
    reference_values = reference_values
  )
}


.cp7_candidate_table <- function(
    configured_covariates,
    data_columns) {

  base <- data.frame(

    candidate_id = c(
      "AGE_on_cl",
      "SEX_MALE_on_cl",
      "WT_on_cl",
      "CRCL_on_cl",
      "ECOG1_on_cl",
      "ALB_on_cl",
      "HGB_on_cl",

      "AGE_on_vc",
      "SEX_MALE_on_vc",
      "WT_on_vc",
      "CRCL_on_vc",
      "ECOG1_on_vc",
      "ALB_on_vc",
      "HGB_on_vc"
    ),

    parameter = c(
      rep(
        "cl",
        7
      ),
      rep(
        "vc",
        7
      )
    ),

    covariate = rep(
      c(
        "AGE",
        "SEX_MALE",
        "WT",
        "CRCL",
        "ECOG1",
        "ALB",
        "HGB"
      ),
      2
    ),

    project_source_covariate = rep(
      c(
        "AGE",
        "SEX",
        "WT",
        "CRCL",
        "ECOG",
        "ALB",
        "HGB"
      ),
      2
    ),

    covariate_model_column = rep(
      c(
        "COV_AGE",
        "COV_SEX_MALE",
        "COV_WT",
        "COV_CRCL",
        "COV_ECOG1",
        "COV_ALB",
        "COV_HGB"
      ),
      2
    ),

    covariate_transform = rep(
      c(
        "(AGE - median AGE) / 10",
        "SEX_MALE as 0/1",
        "log(WT / median WT)",
        "log(CRCL / median CRCL)",
        "ECOG1 as 0/1",
        "log(ALB / median ALB)",
        "log(HGB / median HGB)"
      ),
      2
    ),

    stringsAsFactors = FALSE
  )


  base$configured_in_project <-
    base$project_source_covariate %in%
    configured_covariates


  # Allow projects that directly configure derived indicator names.
  base$configured_in_project[
    base$covariate == "SEX_MALE" &
    "SEX_MALE" %in%
    configured_covariates
  ] <- TRUE


  base$configured_in_project[
    base$covariate == "ECOG1" &
    "ECOG1" %in%
    configured_covariates
  ] <- TRUE


  base$data_available <-
    base$covariate_model_column %in%
    data_columns


  base$test_candidate <-
    base$configured_in_project &
    base$data_available


  base
}


.cp7_prepare_stage07 <- function(
    app_root,
    project_name) {

  stage02 <-
    .cp7_stage02_inputs(
      app_root,
      project_name
    )


  .cp7_validate_selected_model(
    stage02$selected,
    stage02$fit
  )


  project <-
    .cp7_project_config(
      app_root,
      project_name
    )


  configured <-
    .cp7_configured_covariates(
      project$config
    )


  prepared <-
    .cp7_prepare_covariates(
      stage02$data
    )


  candidates <-
    .cp7_candidate_table(
      configured_covariates =
        configured$all,
      data_columns =
        names(
          prepared$data
        )
    )


  test_candidates <- candidates[
    candidates$test_candidate,
    ,
    drop = FALSE
  ]


  if (!nrow(test_candidates)) {

    stop(
      paste(
        "No validated Stage 07 SCM candidates are both",
        "configured in the project and available in",
        "the Stage 02 modeling dataset."
      )
    )
  }


  full_validated_panel <-
    nrow(test_candidates) == 14L


  data_summary <- data.frame(

    n_records =
      nrow(
        prepared$data
      ),

    n_subjects =
      length(
        unique(
          prepared$data$ID
        )
      ),

    n_observations =
      sum(
        prepared$data$EVID == 0 &
        prepared$data$MDV == 0,
        na.rm = TRUE
      ),

    n_doses =
      sum(
        prepared$data$EVID == 1,
        na.rm = TRUE
      ),

    validated_candidates_planned =
      14L,

    candidates_available =
      nrow(
        test_candidates
      ),

    full_validated_panel =
      full_validated_panel,

    stringsAsFactors = FALSE
  )


  list(
    stage02 = stage02,
    project_config = project,
    configured_covariates = configured,
    data = prepared$data,
    subject_data = prepared$subject_data,
    invariance = prepared$invariance,
    reference_values = prepared$reference_values,
    candidate_plan = candidates,
    test_candidates = test_candidates,
    full_validated_panel = full_validated_panel,
    data_summary = data_summary
  )
}


# ============================================================
# Stage 07 model fitting
# ============================================================

.cp7_require_packages <- function() {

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
        "Stage 07 requires package(s):",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }

  invisible(TRUE)
}


.cp7_extract_parameters <- function(fit) {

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


  fixed <- as.numeric(fixed) |>
    stats::setNames(
      names(
        nlmixr2est::fixef(fit)
      )
    )


  required_fixed <- c(
    "tka",
    "tcl",
    "tvc",
    "tq",
    "tvp",
    "prop.sd"
  )


  missing_fixed <- setdiff(
    required_fixed,
    names(fixed)
  )


  if (length(missing_fixed)) {

    stop(
      paste(
        "Selected Stage 02 fit is missing fixed effect(s):",
        paste(
          missing_fixed,
          collapse = ", "
        )
      )
    )
  }


  omega <- tryCatch(
    as.matrix(
      fit$omega
    ),
    error = function(e) NULL
  )


  if (
    is.null(omega) ||
    !length(omega)
  ) {

    stop(
      "Could not extract omega from selected Stage 02 fit."
    )
  }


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


  if (
    !all(
      c(
        "eta_cl",
        "eta_vc"
      ) %in%
      rownames(omega)
    )
  ) {

    stop(
      "Stage 07 requires ETA_CL and ETA_VC omega terms."
    )
  }


  values <- c(

    tka =
      unname(
        fixed["tka"]
      ),

    tcl =
      unname(
        fixed["tcl"]
      ),

    tvc =
      unname(
        fixed["tvc"]
      ),

    tq =
      unname(
        fixed["tq"]
      ),

    tvp =
      unname(
        fixed["tvp"]
      ),

    prop.sd =
      unname(
        fixed["prop.sd"]
      ),

    omega_cl =
      unname(
        omega[
          "eta_cl",
          "eta_cl"
        ]
      ),

    omega_vc =
      unname(
        omega[
          "eta_vc",
          "eta_vc"
        ]
      )
  )


  if (
    any(
      !is.finite(values)
    )
  ) {

    stop(
      "One or more Stage 02 parameter values required for SCM are non-finite."
    )
  }


  if (
    values["omega_cl"] <= 0 ||
    values["omega_vc"] <= 0
  ) {

    stop(
      "Stage 07 requires positive CL and Vc omega variances."
    )
  }


  if (
    values["prop.sd"] <= 0 ||
    values["prop.sd"] >= 1
  ) {

    stop(
      "Stage 07 requires proportional residual SD between 0 and 1."
    )
  }


  list(
    values = values,

    table = data.frame(

      parameter = names(values),

      value = as.numeric(values),

      source =
        "Stage02_selected_fit",

      stringsAsFactors = FALSE
    )
  )
}


.cp7_build_model <- function(
    parameters,
    parameter = NULL,
    covariate_model_column = NULL) {

  p <- parameters$values


  theta_ini <- ""
  cl_cov <- ""
  vc_cov <- ""


  if (
    !is.null(parameter) &&
    !is.null(covariate_model_column)
  ) {

    # A small non-zero start avoids nlmixr2 scaling problems
    # associated with an exactly zero theta while remaining
    # effectively neutral as an initial value.
    theta_ini <-
      "    theta_cov <- 0.001\n"


    if (
      identical(
        parameter,
        "cl"
      )
    ) {

      cl_cov <-
        paste0(
          " + theta_cov * ",
          covariate_model_column
        )
    }


    if (
      identical(
        parameter,
        "vc"
      )
    ) {

      vc_cov <-
        paste0(
          " + theta_cov * ",
          covariate_model_column
        )
    }
  }


  text <- paste0(
'function() {
  ini({
    tka <- ', format(p["tka"], digits = 17), '
    tcl <- ', format(p["tcl"], digits = 17), '
    tvc <- ', format(p["tvc"], digits = 17), '
    tq  <- ', format(p["tq"], digits = 17), '
    tvp <- ', format(p["tvp"], digits = 17), '

    eta_cl ~ ', format(p["omega_cl"], digits = 17), '
    eta_vc ~ ', format(p["omega_vc"], digits = 17), '

', theta_ini,
'    prop.sd <- ', format(p["prop.sd"], digits = 17), '
  })

  model({
    ka <- exp(tka)
    cl <- exp(tcl + eta_cl', cl_cov, ')
    vc <- exp(tvc + eta_vc', vc_cov, ')
    q  <- exp(tq)
    vp <- exp(tvp)

    k10 <- cl / vc
    k12 <- q / vc
    k21 <- q / vp

    d/dt(depot) = -ka * depot
    d/dt(centr) = ka * depot - k10 * centr - k12 * centr + k21 * peri
    d/dt(peri)  = k12 * centr - k21 * peri

    cp = centr / vc
    cp ~ prop(prop.sd)
  })
}'
  )


  eval(
    parse(
      text = text
    )
  )
}


.cp7_safe_metric <- function(
    fit,
    type) {

  tryCatch(

    switch(
      type,

      objf =
        as.numeric(
          fit$objf
        ),

      AIC =
        as.numeric(
          stats::AIC(fit)
        ),

      BIC =
        as.numeric(
          stats::BIC(fit)
        ),

      logLik =
        as.numeric(
          stats::logLik(fit)
        ),

      NA_real_
    ),

    error = function(e) NA_real_
  )
}


.cp7_fixed_value <- function(
    fit,
    name) {

  fixed <- tryCatch(
    nlmixr2est::fixef(fit),
    error = function(e) NULL
  )


  if (
    is.null(fixed) ||
    !name %in%
    names(fixed)
  ) {

    return(
      NA_real_
    )
  }


  as.numeric(
    fixed[name]
  )
}


.cp7_safe_fit <- function(
    model,
    data,
    n_fixed) {

  control <- nlmixr2est::foceiControl(
    print = 0,
    scaleC = rep(
      1,
      n_fixed
    )
  )


  tryCatch(

    nlmixr2est::nlmixr2(
      model,
      data,
      est = "focei",
      control = control
    ),

    error = function(e) e
  )
}


.cp7_fit_base <- function(
    prepared,
    parameters) {

  model <-
    .cp7_build_model(
      parameters
    )


  fit <-
    .cp7_safe_fit(
      model,
      prepared$data,
      n_fixed = 6L
    )


  if (
    !inherits(
      fit,
      "nlmixr2FitCore"
    )
  ) {

    msg <-
      if (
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
      paste(
        "Stage 07 SCM-compatible base repeat failed:",
        msg
      )
    )
  }


  list(
    model = model,
    fit = fit,

    metrics = data.frame(

      metric = c(
        "OBJF",
        "AIC",
        "BIC",
        "logLik"
      ),

      value = c(
        .cp7_safe_metric(
          fit,
          "objf"
        ),
        .cp7_safe_metric(
          fit,
          "AIC"
        ),
        .cp7_safe_metric(
          fit,
          "BIC"
        ),
        .cp7_safe_metric(
          fit,
          "logLik"
        )
      ),

      stringsAsFactors = FALSE
    )
  )
}


.cp7_fit_candidate <- function(
    candidate,
    prepared,
    parameters,
    base_fit,
    forward_p = 0.05,
    theta_limit = 3) {

  candidate_id <-
    as.character(
      candidate$candidate_id
    )


  parameter <-
    as.character(
      candidate$parameter
    )


  covariate <-
    as.character(
      candidate$covariate
    )


  model_column <-
    as.character(
      candidate$covariate_model_column
    )


  model <-
    .cp7_build_model(
      parameters,
      parameter =
        parameter,
      covariate_model_column =
        model_column
    )


  fit <-
    .cp7_safe_fit(
      model,
      prepared$data,
      n_fixed = 7L
    )


  base_objf <-
    .cp7_safe_metric(
      base_fit,
      "objf"
    )


  base_aic <-
    .cp7_safe_metric(
      base_fit,
      "AIC"
    )


  base_bic <-
    .cp7_safe_metric(
      base_fit,
      "BIC"
    )


  base_loglik <-
    .cp7_safe_metric(
      base_fit,
      "logLik"
    )


  if (
    !inherits(
      fit,
      "nlmixr2FitCore"
    )
  ) {

    msg <-
      if (
        inherits(
          fit,
          "error"
        )
      ) {

        conditionMessage(fit)

      } else {

        "unknown fitting failure"
      }


    return(
      list(

        fit = NULL,

        row = data.frame(

          candidate_id =
            candidate_id,

          parameter =
            parameter,

          covariate =
            covariate,

          covariate_model_column =
            model_column,

          fit_success =
            FALSE,

          fit_valid =
            FALSE,

          fit_validity_notes =
            paste(
              "fit failed:",
              msg
            ),

          base_objf =
            base_objf,

          candidate_objf =
            NA_real_,

          delta_objf =
            NA_real_,

          base_AIC =
            base_aic,

          candidate_AIC =
            NA_real_,

          delta_AIC =
            NA_real_,

          aic_sanity_pass =
            FALSE,

          p_value =
            NA_real_,

          forward_cutoff =
            stats::qchisq(
              1 - forward_p,
              df = 1
            ),

          passes_forward_rule =
            FALSE,

          theta_cov =
            NA_real_,

          prop_sd =
            NA_real_,

          base_BIC =
            base_bic,

          candidate_BIC =
            NA_real_,

          base_logLik =
            base_loglik,

          candidate_logLik =
            NA_real_,

          stringsAsFactors = FALSE
        )
      )
    )
  }


  candidate_objf <-
    .cp7_safe_metric(
      fit,
      "objf"
    )


  candidate_aic <-
    .cp7_safe_metric(
      fit,
      "AIC"
    )


  candidate_bic <-
    .cp7_safe_metric(
      fit,
      "BIC"
    )


  candidate_loglik <-
    .cp7_safe_metric(
      fit,
      "logLik"
    )


  theta_cov <-
    .cp7_fixed_value(
      fit,
      "theta_cov"
    )


  prop_sd <-
    .cp7_fixed_value(
      fit,
      "prop.sd"
    )


  delta_objf <-
    base_objf -
    candidate_objf


  delta_aic <-
    candidate_aic -
    base_aic


  aic_sanity <-
    isTRUE(
      is.finite(
        candidate_aic
      ) &&
      is.finite(
        base_aic
      ) &&
      candidate_aic <=
      base_aic
    )


  fit_valid <-
    isTRUE(
      is.finite(
        candidate_objf
      ) &&
      is.finite(
        theta_cov
      ) &&
      abs(
        theta_cov
      ) <=
      theta_limit &&
      is.finite(
        prop_sd
      ) &&
      prop_sd > 0 &&
      prop_sd < 1
    )


  validity_notes <-
    if (fit_valid) {

      "valid"

    } else if (
      !is.finite(
        candidate_objf
      )
    ) {

      "objective function not finite"

    } else if (
      !is.finite(
        theta_cov
      )
    ) {

      "theta_cov not finite"

    } else if (
      abs(
        theta_cov
      ) >
      theta_limit
    ) {

      paste0(
        "absolute theta_cov greater than ",
        theta_limit
      )

    } else if (
      !is.finite(
        prop_sd
      ) ||
      prop_sd <= 0 ||
      prop_sd >= 1
    ) {

      "implausible residual error"

    } else {

      "invalid"
    }


  p_value <-
    if (
      is.finite(
        delta_objf
      ) &&
      delta_objf > 0
    ) {

      1 -
      stats::pchisq(
        delta_objf,
        df = 1
      )

    } else {

      1
    }


  cutoff <-
    stats::qchisq(
      1 - forward_p,
      df = 1
    )


  passes_forward_rule <-
    isTRUE(
      fit_valid &&
      aic_sanity &&
      is.finite(
        delta_objf
      ) &&
      delta_objf >
      cutoff &&
      is.finite(
        p_value
      ) &&
      p_value <=
      forward_p
    )


  list(

    fit = fit,

    row = data.frame(

      candidate_id =
        candidate_id,

      parameter =
        parameter,

      covariate =
        covariate,

      covariate_model_column =
        model_column,

      fit_success =
        TRUE,

      fit_valid =
        fit_valid,

      fit_validity_notes =
        validity_notes,

      base_objf =
        base_objf,

      candidate_objf =
        candidate_objf,

      delta_objf =
        delta_objf,

      base_AIC =
        base_aic,

      candidate_AIC =
        candidate_aic,

      delta_AIC =
        delta_aic,

      aic_sanity_pass =
        aic_sanity,

      p_value =
        p_value,

      forward_cutoff =
        cutoff,

      passes_forward_rule =
        passes_forward_rule,

      theta_cov =
        theta_cov,

      prop_sd =
        prop_sd,

      base_BIC =
        base_bic,

      candidate_BIC =
        candidate_bic,

      base_logLik =
        base_loglik,

      candidate_logLik =
        candidate_loglik,

      stringsAsFactors = FALSE
    )
  )
}


.cp7_unique_run_dir <- function(root) {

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


  candidate <- file.path(
    root,
    base
  )


  index <- 1L


  while (
    dir.exists(
      candidate
    )
  ) {

    candidate <- file.path(
      root,
      paste0(
        base,
        "_",
        index
      )
    )

    index <- index + 1L
  }


  dir.create(
    candidate,
    recursive = TRUE,
    showWarnings = FALSE
  )


  candidate
}


.cp_run_stage07 <- function(
    app_root,
    project_name,
    dataset_name,
    forward_p = 0.05,
    theta_limit = 3,
    candidate_ids = NULL) {

  .cp7_require_packages()


  prepared <-
    .cp7_prepare_stage07(
      app_root,
      project_name
    )


  parameters <-
    .cp7_extract_parameters(
      prepared$stage02$fit
    )


  candidates <-
    prepared$test_candidates


  if (
    !is.null(
      candidate_ids
    )
  ) {

    candidates <- candidates[
      candidates$candidate_id %in%
      candidate_ids,
      ,
      drop = FALSE
    ]


    if (!nrow(candidates)) {

      stop(
        "No requested Stage 07 candidate IDs matched the available candidate plan."
      )
    }
  }


  formal_full_screen <-
    is.null(
      candidate_ids
    ) &&
    isTRUE(
      prepared$full_validated_panel
    ) &&
    nrow(candidates) == 14L &&
    isTRUE(
      abs(
        as.numeric(forward_p) - 0.05
      ) < 1e-12
    ) &&
    isTRUE(
      abs(
        as.numeric(theta_limit) - 3
      ) < 1e-12
    )


  cat(
    "\nFitting Stage 07 SCM-compatible base repeat...\n"
  )


  base <-
    .cp7_fit_base(
      prepared,
      parameters
    )


  stage02_objf <-
    .cp7_safe_metric(
      prepared$stage02$fit,
      "objf"
    )


  base_repeat_objf <-
    .cp7_safe_metric(
      base$fit,
      "objf"
    )


  base_stability <- data.frame(

    metric = c(
      "Stage02 selected OBJF",
      "Stage07 base-repeat OBJF",
      "Stage02 minus Stage07 base-repeat OBJF"
    ),

    value = c(
      stage02_objf,
      base_repeat_objf,
      stage02_objf -
        base_repeat_objf
    ),

    stringsAsFactors = FALSE
  )


  results <- vector(
    "list",
    nrow(candidates)
  )


  fits <- vector(
    "list",
    nrow(candidates)
  )


  names(fits) <-
    candidates$candidate_id


  for (
    i in seq_len(
      nrow(candidates)
    )
  ) {

    row <-
      candidates[
        i,
        ,
        drop = FALSE
      ]


    cat(
      sprintf(
        "  SCM candidate %d / %d: %s\n",
        i,
        nrow(candidates),
        row$candidate_id
      )
    )


    ans <-
      .cp7_fit_candidate(
        row,
        prepared,
        parameters,
        base$fit,
        forward_p =
          forward_p,
        theta_limit =
          theta_limit
      )


    results[[i]] <-
      ans$row


    fits[
      row$candidate_id
    ] <- list(
      ans$fit
    )
  }


  all_results <- do.call(
    rbind,
    results
  )


  all_results <- all_results[
    order(
      all_results$p_value,
      -all_results$delta_objf
    ),
    ,
    drop = FALSE
  ]


  valid_results <- all_results[
    all_results$fit_valid &
    is.finite(
      all_results$delta_objf
    ),
    ,
    drop = FALSE
  ]


  valid_aic_results <- all_results[
    all_results$fit_valid &
    all_results$aic_sanity_pass &
    is.finite(
      all_results$delta_objf
    ),
    ,
    drop = FALSE
  ]


  forward_candidates <- all_results[
    all_results$passes_forward_rule,
    ,
    drop = FALSE
  ]


  invalid_or_failed <- all_results[
    !all_results$fit_success |
    !all_results$fit_valid,
    ,
    drop = FALSE
  ]


  n_forward <-
    nrow(
      forward_candidates
    )


  overall_status <-
    if (
      !formal_full_screen
    ) {

      "DEVELOPMENT"

    } else if (
      n_forward == 0L
    ) {

      "PASS"

    } else {

      "REVIEW"
    }


  decision <-
    if (
      !formal_full_screen
    ) {

      paste(
        "Development subset completed.",
        "No formal SCM decision was assigned."
      )

    } else if (
      n_forward == 0L
    ) {

      paste(
        "No candidate met the validated controlled",
        "forward-inclusion rule.",
        "Retain the selected Stage 02 base model."
      )

    } else {

      paste0(
        n_forward,
        " forward candidate(s) met the validated",
        " controlled screening rule.",
        " Scientist review and a separately validated",
        " multivariable SCM procedure are required",
        " before retaining covariates."
      )
    }


  stage_root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "07_SCM"
  )


  run_dir <-
    .cp7_unique_run_dir(
      stage_root
    )


  tables_dir <- file.path(
    run_dir,
    "Tables"
  )


  fits_dir <- file.path(
    run_dir,
    "Fits"
  )


  models_dir <- file.path(
    run_dir,
    "Models"
  )


  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  dir.create(
    fits_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  dir.create(
    models_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  utils::write.csv(
    prepared$data_summary,
    file.path(
      tables_dir,
      "stage07_data_summary.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    prepared$candidate_plan,
    file.path(
      tables_dir,
      "stage07_candidate_plan.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    prepared$reference_values,
    file.path(
      tables_dir,
      "stage07_covariate_reference_values.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    prepared$invariance,
    file.path(
      tables_dir,
      "stage07_subject_invariance.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    parameters$table,
    file.path(
      tables_dir,
      "stage07_stage02_parameters.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    base$metrics,
    file.path(
      tables_dir,
      "stage07_base_repeat_metrics.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    base_stability,
    file.path(
      tables_dir,
      "stage07_base_stability.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    all_results,
    file.path(
      tables_dir,
      "stage07_all_results.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    valid_results,
    file.path(
      tables_dir,
      "stage07_ranked_valid_candidates.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    valid_aic_results,
    file.path(
      tables_dir,
      "stage07_ranked_valid_aic_sane_candidates.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    forward_candidates,
    file.path(
      tables_dir,
      "stage07_forward_candidates.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    invalid_or_failed,
    file.path(
      tables_dir,
      "stage07_invalid_or_failed_candidates.csv"
    ),
    row.names = FALSE
  )


  summary_table <- data.frame(

    item = c(
      "Candidate terms tested",
      "Successful fits",
      "Valid fits",
      "Valid and AIC-sane fits",
      "Forward inclusion candidates",
      "Formal full screen",
      "Overall status",
      "Final decision"
    ),

    value = c(
      nrow(
        all_results
      ),

      sum(
        all_results$fit_success,
        na.rm = TRUE
      ),

      sum(
        all_results$fit_valid,
        na.rm = TRUE
      ),

      sum(
        all_results$fit_valid &
        all_results$aic_sanity_pass,
        na.rm = TRUE
      ),

      n_forward,

      formal_full_screen,

      overall_status,

      decision
    ),

    stringsAsFactors = FALSE
  )


  utils::write.csv(
    summary_table,
    file.path(
      tables_dir,
      "stage07_summary.csv"
    ),
    row.names = FALSE
  )


  saveRDS(
    base$fit,
    file.path(
      fits_dir,
      "stage07_base_repeat_fit.rds"
    )
  )


  for (
    candidate_id in
      names(fits)
  ) {

    candidate_fit <-
      fits[[
        candidate_id
      ]]


    if (!is.null(candidate_fit)) {

      saveRDS(
        candidate_fit,
        file.path(
          fits_dir,
          paste0(
            "stage07_",
            candidate_id,
            ".rds"
          )
        )
      )
    }
  }


  spec <- list(

    stage =
      "07_SCM",

    method =
      "Controlled single-covariate forward screen",

    validated_scope = list(
      structural_model =
        "Oral 2CMT first-order absorption",
      estimator =
        "FOCEI",
      iiv =
        c(
          "CL",
          "Vc"
        ),
      residual_error =
        "proportional"
    ),

    source = list(
      stage02_run =
        prepared$stage02$run_dir,
      stage02_fit =
        prepared$stage02$fit_path,
      stage02_model_input =
        prepared$stage02$data_path,
      project_config =
        prepared$project_config$path
    ),

    decision_rules = list(
      forward_p =
        forward_p,
      forward_delta_objf_cutoff =
        stats::qchisq(
          1 - forward_p,
          df = 1
        ),
      objective_direction =
        "delta_objf = base_objf - candidate_objf",
      theta_absolute_limit =
        theta_limit,
      residual_sd_rule =
        "0 < prop.sd < 1",
      aic_rule =
        "candidate_AIC <= base_AIC"
    ),

    formal_full_screen =
      formal_full_screen,

    overall_status =
      overall_status,

    decision =
      decision
  )


  yaml::write_yaml(
    spec,
    file.path(
      models_dir,
      "stage07_scm_spec.yml"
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
      as.character(
        prepared$stage02$selected$candidate_id[1]
      ),

    stage02_run =
      prepared$stage02$run_dir,

    dataset_name =
      dataset_name,

    n_candidates =
      nrow(
        all_results
      ),

    n_success =
      sum(
        all_results$fit_success,
        na.rm = TRUE
      ),

    n_valid =
      sum(
        all_results$fit_valid,
        na.rm = TRUE
      ),

    n_valid_aic =
      sum(
        all_results$fit_valid &
        all_results$aic_sanity_pass,
        na.rm = TRUE
      ),

    n_forward =
      n_forward,

    formal_full_screen =
      formal_full_screen,

    overall_status =
      overall_status,

    decision =
      decision,

    base_stability =
      base_stability,

    all_results =
      all_results,

    forward_candidates =
      forward_candidates,

    summary =
      summary_table,

    output_dir =
      run_dir
  )
}
