# ============================================================
# Model Validation App v0.5
# Classical PopPK
#
# Stage 01 live integration:
# active cohort -> saved Model Setup -> nlmixr2 FOCEI base fit
#
# Downstream stages remain intentionally inactive.
# ============================================================


.cp_or <- function(x, y) {
  if (
    is.null(x) ||
    !length(x) ||
    all(is.na(x)) ||
    !nzchar(as.character(x[[1]]))
  ) {
    y
  } else {
    x
  }
}


.cp_slug <- function(x) {

  x <- trimws(
    as.character(
      .cp_or(x, "project")
    )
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


.cp_latest_model_setup <- function(
    app_root,
    project_name) {

  project_slug <-
    .cp_slug(
      project_name
    )

  root <- file.path(
    app_root,
    "projects",
    project_slug,
    "model_setup"
  )

  if (!dir.exists(root)) {
    return(NULL)
  }

  files <- list.files(
    root,
    pattern = "^model_setup\\.yml$",
    recursive = TRUE,
    full.names = TRUE
  )

  if (!length(files)) {
    return(NULL)
  }

  info <- file.info(files)

  files[
    which.max(
      info$mtime
    )
  ]
}


.cp_read_initial <- function(
    setup_path) {

  defaults <- list(
    KA = 1,
    CL = 5,
    VC = 20,
    Q = 3,
    VP = 30
  )

  if (
    is.null(setup_path) ||
    !file.exists(setup_path)
  ) {
    return(defaults)
  }

  x <- yaml::read_yaml(
    setup_path
  )

  z <- x$initial

  if (is.null(z)) {
    z <- x$typical
  }

  if (is.null(z)) {
    return(defaults)
  }

  pick <- function(
      keys,
      default) {

    for (key in keys) {

      value <- z[[key]]

      if (
        !is.null(value) &&
        length(value) &&
        is.finite(
          suppressWarnings(
            as.numeric(value[[1]])
          )
        )
      ) {
        return(
          as.numeric(
            value[[1]]
          )
        )
      }
    }

    default
  }

  list(
    KA = pick(
      c("KA", "ka"),
      defaults$KA
    ),

    CL = pick(
      c("CL", "cl"),
      defaults$CL
    ),

    VC = pick(
      c("VC", "Vc", "vc"),
      defaults$VC
    ),

    Q = pick(
      c("Q", "q"),
      defaults$Q
    ),

    VP = pick(
      c("VP", "Vp", "vp"),
      defaults$VP
    )
  )
}


.cp_standardize_data <- function(
    data,
    mapping) {

  if (
    is.null(data) ||
    !nrow(data)
  ) {
    stop(
      "No active cohort is available."
    )
  }

  required_roles <- c(
    "id",
    "time",
    "dv",
    "amt",
    "evid"
  )

  for (role in required_roles) {

    nm <- mapping[[role]]

    if (
      is.null(nm) ||
      !nzchar(nm) ||
      !nm %in% names(data)
    ) {
      stop(
        "Required PopPK mapping is missing: ",
        toupper(role)
      )
    }
  }


  out <- data


  copy_role <- function(
      role,
      target) {

    nm <- mapping[[role]]

    if (
      !is.null(nm) &&
      nzchar(nm) &&
      nm %in% names(out)
    ) {
      out[[target]] <<-
        out[[nm]]
    }
  }


  copy_role(
    "id",
    "ID"
  )

  copy_role(
    "time",
    "TIME"
  )

  copy_role(
    "dv",
    "DV"
  )

  copy_role(
    "amt",
    "AMT"
  )

  copy_role(
    "evid",
    "EVID"
  )

  copy_role(
    "cmt",
    "CMT"
  )

  copy_role(
    "mdv",
    "MDV"
  )


  original_id <-
    as.character(
      out$ID
    )

  numeric_id <-
    suppressWarnings(
      as.numeric(
        original_id
      )
    )

  if (
    any(
      !is.finite(
        numeric_id
      )
    )
  ) {

    out$ORIGINAL_ID <-
      original_id

    out$ID <-
      as.integer(
        factor(
          original_id,
          levels = unique(
            original_id
          )
        )
      )

  } else {

    out$ID <-
      numeric_id
  }


  for (
    nm in c(
      "TIME",
      "DV",
      "AMT",
      "EVID"
    )
  ) {

    out[[nm]] <-
      suppressWarnings(
        as.numeric(
          out[[nm]]
        )
      )
  }


  if (
    !"CMT" %in% names(out) ||
    all(
      is.na(
        suppressWarnings(
          as.numeric(
            out$CMT
          )
        )
      )
    )
  ) {

    out$CMT <-
      ifelse(
        out$EVID == 1,
        1,
        2
      )

  } else {

    out$CMT <-
      suppressWarnings(
        as.numeric(
          out$CMT
        )
      )
  }


  if (
    !"MDV" %in% names(out)
  ) {

    out$MDV <-
      ifelse(
        out$EVID == 1,
        1,
        0
      )

  } else {

    out$MDV <-
      suppressWarnings(
        as.numeric(
          out$MDV
        )
      )
  }


  out$AMT[
    is.na(
      out$AMT
    ) &
      out$EVID == 0
  ] <- 0


  dose_rows <-
    out$EVID == 1

  obs_rows <-
    out$EVID == 0


  if (!any(dose_rows, na.rm = TRUE)) {
    stop(
      "No dose records were detected."
    )
  }

  if (!any(obs_rows, na.rm = TRUE)) {
    stop(
      "No observation records were detected."
    )
  }

  if (
    any(
      !is.finite(
        out$TIME
      )
    )
  ) {
    stop(
      "TIME contains non-finite values."
    )
  }

  if (
    any(
      !is.finite(
        out$AMT[dose_rows]
      )
    )
  ) {
    stop(
      "Dose records contain missing/non-numeric AMT."
    )
  }

  if (
    any(
      !is.finite(
        out$DV[
          obs_rows &
            out$MDV == 0
        ]
      )
    )
  ) {
    stop(
      "Observation records contain missing/non-numeric DV."
    )
  }


  out <- out[
    order(
      out$ID,
      out$TIME,
      -out$EVID
    ),
    ,
    drop = FALSE
  ]

  rownames(out) <- NULL

  out
}


.cp_make_base_model <- function(
    initial) {

  if (
    any(
      !is.finite(
        unlist(initial)
      )
    ) ||
    any(
      unlist(initial) <= 0
    )
  ) {
    stop(
      paste(
        "KA, CL, Vc, Q, and Vp initial",
        "estimates must all be positive."
      )
    )
  }


  eval(
    bquote(
      function() {

        ini({

          tka <-
            .(log(initial$KA))

          tcl <-
            .(log(initial$CL))

          tvc <-
            .(log(initial$VC))

          tq <-
            .(log(initial$Q))

          tvp <-
            .(log(initial$VP))

          eta.cl ~ 0.04

          eta.vc ~ 0.04

          prop.err <- 0.15
        })


        model({

          ka <-
            exp(tka)

          cl <-
            exp(
              tcl +
                eta.cl
            )

          vc <-
            exp(
              tvc +
                eta.vc
            )

          q <-
            exp(tq)

          vp <-
            exp(tvp)


          d/dt(depot) <-
            -ka * depot


          d/dt(central) <-
            ka * depot -
            (cl / vc) *
              central -
            (q / vc) *
              central +
            (q / vp) *
              peripheral


          d/dt(peripheral) <-
            (q / vc) *
              central -
            (q / vp) *
              peripheral


          cp <-
            central /
            vc


          cp ~ prop(
            prop.err
          )
        })
      }
    )
  )
}


.cp_first_numeric <- function(
    x) {

  z <- suppressWarnings(
    as.numeric(
      x
    )
  )

  z <- z[
    is.finite(z)
  ]

  if (length(z)) {
    z[[1]]
  } else {
    NA_real_
  }
}


.cp_fit_metrics <- function(
    fit) {

  objf <- tryCatch(
    .cp_first_numeric(
      fit$objf
    ),
    error = function(e) {
      NA_real_
    }
  )

  aic <- tryCatch(
    .cp_first_numeric(
      stats::AIC(
        fit
      )
    ),
    error = function(e) {
      NA_real_
    }
  )

  bic <- tryCatch(
    .cp_first_numeric(
      stats::BIC(
        fit
      )
    ),
    error = function(e) {
      NA_real_
    }
  )


  data.frame(
    Metric = c(
      "OBJF",
      "AIC",
      "BIC"
    ),

    Value = c(
      objf,
      aic,
      bic
    ),

    stringsAsFactors = FALSE
  )
}


.cp_parameter_table <- function(
    fit) {

  fx <- tryCatch(
    nlmixr2est::fixef(
      fit
    ),
    error = function(e) {
      NULL
    }
  )

  if (is.null(fx)) {

    return(
      data.frame(
        Parameter = character(),
        Estimate = numeric(),
        Typical_Value = numeric()
      )
    )
  }


  fx <-
    as.numeric(
      fx
    )

  names(fx) <-
    names(
      nlmixr2est::fixef(
        fit
      )
    )


  transform_names <- c(
    tka = "KA",
    tcl = "CL",
    tvc = "Vc",
    tq = "Q",
    tvp = "Vp"
  )


  typical <- vapply(
    names(fx),
    function(nm) {

      if (
        nm %in%
          names(
            transform_names
          )
      ) {

        exp(
          fx[[nm]]
        )

      } else {

        fx[[nm]]
      }
    },
    numeric(1)
  )


  data.frame(
    Parameter =
      names(fx),

    Estimate =
      unname(fx),

    Typical_Value =
      unname(typical),

    stringsAsFactors = FALSE
  )
}


.cp_run_stage01 <- function(
    data,
    mapping,
    app_root,
    project_name,
    dataset_name) {

  if (
    !requireNamespace(
      "nlmixr2",
      quietly = TRUE
    )
  ) {
    stop(
      "Package nlmixr2 is not installed."
    )
  }

  if (
    !requireNamespace(
      "nlmixr2est",
      quietly = TRUE
    )
  ) {
    stop(
      "Package nlmixr2est is not installed."
    )
  }

  if (
    !requireNamespace(
      "rxode2",
      quietly = TRUE
    )
  ) {
    stop(
      "Package rxode2 is not installed."
    )
  }


  setup_path <-
    .cp_latest_model_setup(
      app_root,
      project_name
    )


  if (is.null(setup_path)) {

    stop(
      paste(
        "No saved Model Setup was found.",
        "Return to 03 Model Setup and click",
        "Save Model Setup first."
      )
    )
  }


  initial <-
    .cp_read_initial(
      setup_path
    )


  model_data <-
    .cp_standardize_data(
      data,
      mapping
    )


  model <-
    .cp_make_base_model(
      initial
    )


  fit <-
    nlmixr2est::nlmixr2(
      model,
      model_data,
      est = "focei",
      control =
        nlmixr2est::foceiControl()
    )


  metrics <-
    .cp_fit_metrics(
      fit
    )


  parameters <-
    .cp_parameter_table(
      fit
    )


  run_id <- paste0(
    "run_",
    format(
      Sys.time(),
      "%Y%m%d_%H%M%S"
    )
  )


  project_slug <-
    .cp_slug(
      project_name
    )


  out_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "01_Base_Model",
    run_id
  )


  dir.create(
    file.path(
      out_dir,
      "Fits"
    ),
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    file.path(
      out_dir,
      "Tables"
    ),
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    file.path(
      out_dir,
      "Models"
    ),
    recursive = TRUE,
    showWarnings = FALSE
  )


  fit_path <- file.path(
    out_dir,
    "Fits",
    "stage01_base_model_fit.rds"
  )


  saveRDS(
    fit,
    fit_path
  )


  utils::write.csv(
    model_data,
    file.path(
      out_dir,
      "Tables",
      "stage01_model_input.csv"
    ),
    row.names = FALSE,
    na = ""
  )


  utils::write.csv(
    metrics,
    file.path(
      out_dir,
      "Tables",
      "stage01_fit_metrics.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    parameters,
    file.path(
      out_dir,
      "Tables",
      "stage01_parameter_estimates.csv"
    ),
    row.names = FALSE
  )


  model_spec <- list(

    stage =
      "01_Base_Model",

    generated_at =
      format(
        Sys.time(),
        "%Y-%m-%d %H:%M:%S %Z"
      ),

    project_name =
      project_name,

    dataset_name =
      dataset_name,

    source_model_setup =
      normalizePath(
        setup_path,
        winslash = "/",
        mustWork = TRUE
      ),

    structural_model =
      "oral_2cmt_first_order",

    estimation =
      "FOCEI",

    provisional_iiv =
      c(
        "CL",
        "Vc"
      ),

    provisional_ruv =
      "proportional",

    initial =
      initial,

    note =
      paste(
        "Stage 01 is a provisional base fit.",
        "Formal IIV/RUV candidate comparison belongs",
        "to Classical PopPK Stage 02."
      )
  )


  yaml::write_yaml(
    model_spec,
    file.path(
      out_dir,
      "Models",
      "stage01_model_spec.yml"
    )
  )


  manifest <- data.frame(

    artifact = c(
      "Fits/stage01_base_model_fit.rds",
      "Tables/stage01_model_input.csv",
      "Tables/stage01_fit_metrics.csv",
      "Tables/stage01_parameter_estimates.csv",
      "Models/stage01_model_spec.yml"
    ),

    role = c(
      "nlmixr2 FOCEI fit object",
      "standardized model input",
      "fit criteria",
      "fixed-effect estimates",
      "reproducible Stage 01 specification"
    ),

    stringsAsFactors = FALSE
  )


  utils::write.csv(
    manifest,
    file.path(
      out_dir,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )


  list(
    fit = fit,
    metrics = metrics,
    parameters = parameters,
    initial = initial,
    model_data = model_data,
    setup_path = setup_path,
    fit_path = fit_path,
    output_dir =
      normalizePath(
        out_dir,
        winslash = "/",
        mustWork = TRUE
      )
  )
}



# ============================================================
# CLASSICAL POPPK PROJECT PERSISTENCE / RESTORATION
#
# Saved project artifacts are the persistent source of truth.
# Opening a project restores the latest COMPLETE run for each
# implemented Classical PopPK stage without rerunning models.
# ============================================================

.cp_restore_csv <- function(path) {

  if (
    is.null(path) ||
    !length(path) ||
    !file.exists(path)
  ) {
    return(data.frame())
  }

  tryCatch(
    utils::read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    error = function(e) {
      data.frame()
    }
  )
}


.cp_restore_yaml <- function(path) {

  if (
    is.null(path) ||
    !length(path) ||
    !file.exists(path)
  ) {
    return(list())
  }

  tryCatch(
    yaml::read_yaml(path),
    error = function(e) {
      list()
    }
  )
}


.cp_restore_latest_complete_run <- function(
    stage_root,
    required_files) {

  if (!dir.exists(stage_root)) {
    return(NULL)
  }

  runs <- list.dirs(
    stage_root,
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
    return(NULL)
  }

  runs <- runs[
    order(
      basename(runs),
      decreasing = TRUE
    )
  ]

  for (run_dir in runs) {

    required_paths <- file.path(
      run_dir,
      required_files
    )

    if (all(file.exists(required_paths))) {
      return(run_dir)
    }
  }

  NULL
}


.cp_restore_latest_log <- function(
    log_dir,
    pattern) {

  if (!dir.exists(log_dir)) {
    return(NA_character_)
  }

  files <- list.files(
    log_dir,
    pattern = pattern,
    full.names = TRUE
  )

  if (!length(files)) {
    return(NA_character_)
  }

  info <- file.info(files)

  files[
    order(
      info$mtime,
      decreasing = TRUE
    )
  ][1]
}


.cp_restore_latest_model_setup <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "model_setup"
  )

  if (!dir.exists(root)) {
    return(NA_character_)
  }

  dirs <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  dirs <- dirs[
    grepl(
      "^model_setup_[0-9]{8}_[0-9]{6}$",
      basename(dirs)
    )
  ]

  if (!length(dirs)) {
    return(NA_character_)
  }

  dirs <- dirs[
    order(
      basename(dirs),
      decreasing = TRUE
    )
  ]

  paths <- file.path(
    dirs,
    "model_setup.yml"
  )

  paths <- paths[
    file.exists(paths)
  ]

  if (!length(paths)) {
    return(NA_character_)
  }

  paths[1]
}


.cp_restore_table_pass <- function(x) {

  if (
    is.null(x) ||
    !is.data.frame(x) ||
    !nrow(x)
  ) {
    return(NA)
  }

  values <- toupper(
    trimws(
      as.character(
        unlist(
          x,
          use.names = FALSE
        )
      )
    )
  )

  if (
    any(
      values %in%
      c(
        "REVIEW",
        "FAIL",
        "FAILED",
        "NOT SUITABLE"
      )
    )
  ) {
    return(FALSE)
  }

  if (
    any(
      values %in%
      c(
        "PASS",
        "STABLE",
        "YES",
        "SUITABLE",
        "ACCEPTABLE"
      )
    )
  ) {
    return(TRUE)
  }

  NA
}


.cp_restore_run_after <- function(
    child_run,
    parent_run) {

  if (
    is.null(child_run) ||
    is.null(parent_run) ||
    !length(child_run) ||
    !length(parent_run) ||
    is.na(child_run[1]) ||
    is.na(parent_run[1])
  ) {
    return(TRUE)
  }

  basename(child_run[1]) >
    basename(parent_run[1])
}


.cp_restore_stage01 <- function(
    app_root,
    project_name) {

  classical_root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk"
  )

  stage_root <- file.path(
    classical_root,
    "01_Base_Model"
  )

  run_dir <-
    .cp_restore_latest_complete_run(
      stage_root,
      c(
        "Tables/stage01_fit_metrics.csv",
        "Tables/stage01_parameter_estimates.csv",
        "Fits/stage01_base_model_fit.rds"
      )
    )

  if (is.null(run_dir)) {
    return(NULL)
  }

  list(

    metrics =
      .cp_restore_csv(
        file.path(
          run_dir,
          "Tables",
          "stage01_fit_metrics.csv"
        )
      ),

    parameters =
      .cp_restore_csv(
        file.path(
          run_dir,
          "Tables",
          "stage01_parameter_estimates.csv"
        )
      ),

    setup_path =
      .cp_restore_latest_model_setup(
        app_root,
        project_name
      ),

    fit_path =
      file.path(
        run_dir,
        "Fits",
        "stage01_base_model_fit.rds"
      ),

    output_dir =
      run_dir,

    worker_log =
      .cp_restore_latest_log(
        file.path(
          classical_root,
          "Logs"
        ),
        "^stage01_worker_.*[.]log$"
      ),

    restored =
      TRUE,

    stale =
      FALSE
  )
}


.cp_restore_stage02 <- function(
    app_root,
    project_name) {

  stage_root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "02_IIV_RUV_FOCEI"
  )

  run_dir <-
    .cp_restore_latest_complete_run(
      stage_root,
      c(
        "Tables/stage02_candidate_comparison.csv",
        "Tables/stage02_selected_model.csv",
        "Fits/stage02_selected_fit.rds"
      )
    )

  if (is.null(run_dir)) {
    return(NULL)
  }

  comparison <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage02_candidate_comparison.csv"
      )
    )

  selected <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage02_selected_model.csv"
      )
    )

  candidate_plan <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage02_candidate_plan.csv"
      )
    )

  fit_path <- file.path(
    run_dir,
    "Fits",
    "stage02_selected_fit.rds"
  )

  selected_candidate <-
    if (
      nrow(selected) &&
      "candidate_id" %in%
      names(selected)
    ) {
      as.character(
        selected$candidate_id[1]
      )
    } else {
      NA_character_
    }

  # Several aliases are intentional. They let the existing
  # Stage 02 renderers consume both newly-run and restored state.
  list(

    comparison =
      comparison,

    candidate_comparison =
      comparison,

    results =
      comparison,

    selected =
      selected,

    selected_model =
      selected,

    candidate_plan =
      candidate_plan,

    selected_candidate =
      selected_candidate,

    fit_path =
      fit_path,

    selected_fit_path =
      fit_path,

    output_dir =
      run_dir,

    run_dir =
      run_dir,

    worker_log =
      .cp_restore_latest_log(
        file.path(
          stage_root,
          "Logs"
        ),
        "^stage02_worker_.*[.]log$"
      ),

    restored =
      TRUE,

    stale =
      FALSE
  )
}


.cp_restore_stage03 <- function(
    app_root,
    project_name,
    stage02_state = NULL) {

  stage_root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "03_Parameter_Uncertainty"
  )

  run_dir <-
    .cp_restore_latest_complete_run(
      stage_root,
      c(
        "Tables/stage03_covariance_precision.csv",
        "Tables/stage03_covariance_diagnostics.csv",
        "Tables/stage03_parameter_stability.csv",
        "Tables/stage03_final_interpretation.csv"
      )
    )

  if (is.null(run_dir)) {
    return(NULL)
  }

  covariance_precision <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage03_covariance_precision.csv"
      )
    )

  covariance_diagnostics <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage03_covariance_diagnostics.csv"
      )
    )

  parameter_stability <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage03_parameter_stability.csv"
      )
    )

  bootstrap_summary <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage03_bootstrap_parameter_summary.csv"
      )
    )

  success_summary <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage03_bootstrap_success_summary.csv"
      )
    )

  final_interpretation <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage03_final_interpretation.csv"
      )
    )

  base_estimates <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage03_base_parameter_estimates.csv"
      )
    )

  pass <-
    .cp_restore_table_pass(
      parameter_stability
    )

  if (is.na(pass)) {
    pass <-
      .cp_restore_table_pass(
        final_interpretation
      )
  }

  if (
    is.null(stage02_state)
  ) {
    stage02_state <-
      .cp_restore_stage02(
        app_root,
        project_name
      )
  }

  selected_fit_path <-
    if (!is.null(stage02_state)) {
      stage02_state$selected_fit_path
    } else {
      NA_character_
    }

  stale <-
    if (!is.null(stage02_state)) {
      isTRUE(stage02_state$stale) ||
      !.cp_restore_run_after(
        run_dir,
        stage02_state$output_dir
      )
    } else {
      FALSE
    }

  list(

    covariance_precision =
      covariance_precision,

    population_precision =
      covariance_precision,

    precision =
      covariance_precision,

    covariance_diagnostics =
      covariance_diagnostics,

    parameter_stability =
      parameter_stability,

    stability =
      parameter_stability,

    bootstrap_parameter_summary =
      bootstrap_summary,

    bootstrap_summary =
      bootstrap_summary,

    bootstrap_success_summary =
      success_summary,

    success_summary =
      success_summary,

    final_interpretation =
      final_interpretation,

    base_parameter_estimates =
      base_estimates,

    selected_fit_path =
      selected_fit_path,

    fit_path =
      selected_fit_path,

    output_dir =
      run_dir,

    worker_log =
      .cp_restore_latest_log(
        file.path(
          stage_root,
          "Logs"
        ),
        "^stage03_worker_.*[.]log$"
      ),

    pass =
      pass,

    base_suitable =
      pass,

    overall_pass =
      pass,

    restored =
      TRUE,

    stale =
      stale
  )
}


.cp_restore_stage04 <- function(
    app_root,
    project_name,
    stage02_state = NULL) {

  stage_root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "04_Model_Diagnostics"
  )

  run_dir <-
    .cp_restore_latest_complete_run(
      stage_root,
      c(
        "Tables/stage04_integrated_assessment.csv",
        "Tables/stage04_gof_interpretation.csv",
        "Tables/stage04_vpc_interpretation.csv",
        "Models/stage04_model_diagnostics_spec.yml"
      )
    )

  if (is.null(run_dir)) {
    return(NULL)
  }

  gof_interpretation <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage04_gof_interpretation.csv"
      )
    )

  vpc_interpretation <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage04_vpc_interpretation.csv"
      )
    )

  integrated <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage04_integrated_assessment.csv"
      )
    )

  spec <-
    .cp_restore_yaml(
      file.path(
        run_dir,
        "Models",
        "stage04_model_diagnostics_spec.yml"
      )
    )

  gof_pass <-
    .cp_restore_table_pass(
      gof_interpretation
    )

  vpc_pass <-
    .cp_restore_table_pass(
      vpc_interpretation
    )

  overall_pass <-
    .cp_restore_table_pass(
      integrated
    )

  if (
    is.null(stage02_state)
  ) {
    stage02_state <-
      .cp_restore_stage02(
        app_root,
        project_name
      )
  }

  selected_fit_path <-
    if (
      !is.null(spec$selected_stage02_fit)
    ) {
      as.character(
        spec$selected_stage02_fit
      )
    } else if (
      !is.null(stage02_state)
    ) {
      stage02_state$selected_fit_path
    } else {
      NA_character_
    }

  selected_candidate <-
    if (
      !is.null(spec$selected_candidate)
    ) {
      as.character(
        spec$selected_candidate
      )
    } else if (
      !is.null(stage02_state)
    ) {
      stage02_state$selected_candidate
    } else {
      NA_character_
    }

  stale <-
    if (!is.null(stage02_state)) {
      isTRUE(stage02_state$stale) ||
      !.cp_restore_run_after(
        run_dir,
        stage02_state$output_dir
      )
    } else {
      FALSE
    }

  n_vpc <-
    if (
      !is.null(spec$vpc) &&
      !is.null(spec$vpc$n_replicates)
    ) {
      as.integer(
        spec$vpc$n_replicates
      )
    } else {
      NA_integer_
    }

  seed <-
    if (
      !is.null(spec$vpc) &&
      !is.null(spec$vpc$seed)
    ) {
      as.integer(
        spec$vpc$seed
      )
    } else {
      NA_integer_
    }

  list(

    selected_candidate =
      selected_candidate,

    selected_fit_path =
      selected_fit_path,

    gof =
      list(

        prediction_metrics =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_gof_prediction_metrics.csv"
            )
          ),

        residual_summary =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_gof_residual_summary.csv"
            )
          ),

        residual_by_time =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_gof_residual_by_time.csv"
            )
          ),

        outlier_summary =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_gof_outlier_summary.csv"
            )
          ),

        outlier_records =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_gof_outlier_records_abs_cwres_gt_3.csv"
            )
          ),

        interpretation =
          gof_interpretation,

        pass =
          isTRUE(gof_pass)
      ),

    vpc =
      list(

        simulation_summary =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_vpc_simulation_summary.csv"
            )
          ),

        observed_percentiles =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_vpc_observed_percentiles.csv"
            )
          ),

        simulated_percentiles =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_vpc_simulated_percentiles_by_replicate.csv"
            )
          ),

        summary =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_vpc_summary.csv"
            )
          ),

        coverage_by_time =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_vpc_coverage_by_time.csv"
            )
          ),

        percentile_check =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_vpc_percentile_check.csv"
            )
          ),

        coverage_overall =
          .cp_restore_csv(
            file.path(
              run_dir,
              "Tables",
              "stage04_vpc_coverage_overall.csv"
            )
          ),

        interpretation =
          vpc_interpretation,

        pass =
          isTRUE(vpc_pass)
      ),

    integrated_assessment =
      integrated,

    overall_pass =
      isTRUE(overall_pass),

    output_dir =
      run_dir,

    worker_log =
      .cp_restore_latest_log(
        file.path(
          stage_root,
          "Logs"
        ),
        "^stage04_worker_.*[.]log$"
      ),

    n_vpc =
      n_vpc,

    seed =
      seed,

    restored =
      TRUE,

    stale =
      stale
  )
}



.cp_restore_stage05 <- function(
    app_root,
    project_name,
    stage02_state = NULL,
    stage04_state = NULL) {

  stage_root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "05_ETA_Shrinkage"
  )

  run_dir <-
    .cp_restore_latest_complete_run(
      stage_root,
      c(
        "Tables/stage05_eta_summary.csv",
        "Tables/stage05_eta_shrinkage.csv",
        "Tables/stage05_eta_correlation.csv",
        "Tables/stage05_covariate_subject_consistency.csv",
        "Tables/stage05_ai_readiness.csv",
        "Exports/stage05_subject_level_ai_dataset.csv",
        "Models/stage05_eta_handoff_spec.yml"
      )
    )

  if (is.null(run_dir)) {
    return(NULL)
  }

  eta_summary <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage05_eta_summary.csv"
      )
    )

  shrinkage <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage05_eta_shrinkage.csv"
      )
    )

  eta_correlation <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage05_eta_correlation.csv"
      )
    )

  covariate_consistency <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage05_covariate_subject_consistency.csv"
      )
    )

  readiness <-
    .cp_restore_csv(
      file.path(
        run_dir,
        "Tables",
        "stage05_ai_readiness.csv"
      )
    )

  ai_dataset_path <- file.path(
    run_dir,
    "Exports",
    "stage05_subject_level_ai_dataset.csv"
  )

  ai_dataset <-
    .cp_restore_csv(
      ai_dataset_path
    )

  spec <-
    .cp_restore_yaml(
      file.path(
        run_dir,
        "Models",
        "stage05_eta_handoff_spec.yml"
      )
    )

  overall_status <- "REVIEW"

  if (
    nrow(readiness) &&
    all(
      c(
        "check",
        "value"
      ) %in%
      names(readiness)
    )
  ) {

    idx <- which(
      grepl(
        "Overall AI handoff",
        readiness$check,
        ignore.case = TRUE
      )
    )

    if (length(idx)) {
      overall_status <-
        as.character(
          readiness$value[idx[1]]
        )
    }
  }

  ai_pass <-
    overall_status %in%
      c(
        "READY FOR AI",
        "READY WITH CAUTION"
      )

  stale <- FALSE

  if (!is.null(stage02_state)) {

    stale <-
      stale ||
      isTRUE(stage02_state$stale) ||
      !.cp_restore_run_after(
        run_dir,
        stage02_state$output_dir
      )
  }

  if (!is.null(stage04_state)) {

    stale <-
      stale ||
      isTRUE(stage04_state$stale) ||
      !.cp_restore_run_after(
        run_dir,
        stage04_state$output_dir
      )
  }

  selected_candidate <- NA_character_
  selected_fit_path <- NA_character_

  if (
    !is.null(spec) &&
    length(spec)
  ) {

    if (
      !is.null(spec$selected_candidate) &&
      length(spec$selected_candidate)
    ) {
      selected_candidate <-
        as.character(
          spec$selected_candidate[[1]]
        )
    }

    if (
      !is.null(spec$selected_stage02_fit) &&
      length(spec$selected_stage02_fit)
    ) {
      selected_fit_path <-
        as.character(
          spec$selected_stage02_fit[[1]]
        )
    }
  }

  figure_candidates <- c(
    file.path(
      run_dir,
      "Figures",
      "stage05_eta_cl_distribution.png"
    ),
    file.path(
      run_dir,
      "Figures",
      "stage05_eta_vc_distribution.png"
    ),
    file.path(
      run_dir,
      "Figures",
      "stage05_eta_pair_plot.png"
    )
  )

  figure_paths <-
    figure_candidates[
      file.exists(
        figure_candidates
      )
    ]

  list(

    selected_candidate =
      selected_candidate,

    selected_fit_path =
      selected_fit_path,

    eta_summary =
      eta_summary,

    shrinkage =
      shrinkage,

    eta_correlation =
      eta_correlation,

    covariate_consistency =
      covariate_consistency,

    readiness =
      readiness,

    ai_dataset =
      ai_dataset,

    ai_dataset_path =
      ai_dataset_path,

    overall_status =
      overall_status,

    ai_pass =
      ai_pass,

    figure_paths =
      figure_paths,

    output_dir =
      run_dir,

    worker_log =
      .cp_restore_latest_log(
        file.path(
          stage_root,
          "Logs"
        ),
        "^stage05_worker_.*[.]log$"
      ),

    restored =
      TRUE,

    stale =
      stale
  )
}



.cp_restore_stage06 <- function(
    app_root,
    project_name,
    stage02_state = NULL,
    minimum_qualification_simulations = 200L) {

  stage_root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "06_NPDE"
  )

  if (!dir.exists(stage_root)) {
    return(NULL)
  }


  runs <- list.dirs(
    stage_root,
    recursive = FALSE,
    full.names = TRUE
  )

  runs <- runs[
    grepl(
      "^run_",
      basename(runs)
    )
  ]

  if (!length(runs)) {
    return(NULL)
  }


  required_relative <- c(
    "Tables/stage06_npde_summary.csv",
    "Tables/stage06_npde_gof_tests.csv",
    "Tables/stage06_npde_trend_summary.csv",
    "Tables/stage06_npde_diagnostic_flags.csv",
    "Tables/stage06_npde_interpretation.csv",
    "Tables/stage06_simulation_summary.csv",
    "Models/stage06_npde_spec.yml",
    "output_manifest.csv"
  )


  complete <- vapply(
    runs,
    function(run_dir) {

      all(
        file.exists(
          file.path(
            run_dir,
            required_relative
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
    return(NULL)
  }


  run_info <- lapply(
    runs,
    function(run_dir) {

      interpretation_path <- file.path(
        run_dir,
        "Tables",
        "stage06_npde_interpretation.csv"
      )

      interpretation <- tryCatch(
        utils::read.csv(
          interpretation_path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error = function(e) NULL
      )

      if (
        is.null(interpretation) ||
        !nrow(interpretation) ||
        !all(
          c(
            "item",
            "result"
          ) %in%
          names(interpretation)
        )
      ) {

        return(
          data.frame(
            run_dir = run_dir,
            n_sim = NA_integer_,
            status = NA_character_,
            eligible = FALSE,
            stringsAsFactors = FALSE
          )
        )
      }


      get_value <- function(key) {

        idx <- which(
          interpretation$item ==
            key
        )

        if (!length(idx)) {
          return(NA_character_)
        }

        as.character(
          interpretation$result[
            idx[1]
          ]
        )
      }


      n_sim <- suppressWarnings(
        as.integer(
          get_value(
            "n_simulations"
          )
        )
      )

      status <- get_value(
        "overall_npde_qualification"
      )


      data.frame(
        run_dir = run_dir,
        n_sim = n_sim,
        status = status,
        eligible =
          is.finite(n_sim) &&
          n_sim >=
            as.integer(
              minimum_qualification_simulations
            ),
        stringsAsFactors = FALSE
      )
    }
  )


  run_info <- do.call(
    rbind,
    run_info
  )


  eligible <- run_info[
    run_info$eligible,
    ,
    drop = FALSE
  ]

  if (!nrow(eligible)) {

    # Development runs may exist, but they are intentionally
    # not restored as formal NPDE qualification results.
    return(NULL)
  }


  mtimes <- file.info(
    eligible$run_dir
  )$mtime

  selected_idx <- order(
    mtimes,
    decreasing = TRUE
  )[1]

  run_dir <- eligible$run_dir[
    selected_idx
  ]

  n_sim <- eligible$n_sim[
    selected_idx
  ]

  overall_status <- eligible$status[
    selected_idx
  ]


  read_table <- function(name) {

    utils::read.csv(
      file.path(
        run_dir,
        "Tables",
        name
      ),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }


  npde_summary <-
    read_table(
      "stage06_npde_summary.csv"
    )

  gof_tests <-
    read_table(
      "stage06_npde_gof_tests.csv"
    )

  trend_summary <-
    read_table(
      "stage06_npde_trend_summary.csv"
    )

  flags <-
    read_table(
      "stage06_npde_diagnostic_flags.csv"
    )

  interpretation <-
    read_table(
      "stage06_npde_interpretation.csv"
    )

  simulation_summary <-
    read_table(
      "stage06_simulation_summary.csv"
    )


  data_summary_path <- file.path(
    run_dir,
    "Tables",
    "stage06_data_summary.csv"
  )

  data_summary <-
    if (file.exists(data_summary_path)) {

      utils::read.csv(
        data_summary_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

    } else {

      data.frame()
    }


  design_qc_path <- file.path(
    run_dir,
    "Tables",
    "stage06_stage02_design_qc.csv"
  )

  design_qc <-
    if (file.exists(design_qc_path)) {

      utils::read.csv(
        design_qc_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

    } else {

      data.frame()
    }


  parameters_path <- file.path(
    run_dir,
    "Tables",
    "stage06_parameters.csv"
  )

  parameters <-
    if (file.exists(parameters_path)) {

      utils::read.csv(
        parameters_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

    } else {

      data.frame()
    }


  spec <-
    yaml::read_yaml(
      file.path(
        run_dir,
        "Models",
        "stage06_npde_spec.yml"
      )
    )


  selected_candidate <-
    if (
      !is.null(
        spec$selected_stage02_candidate
      )
    ) {

      as.character(
        spec$selected_stage02_candidate
      )

    } else {

      NA_character_
    }


  seed <-
    if (
      !is.null(
        spec$simulation$seed
      )
    ) {

      as.integer(
        spec$simulation$seed
      )

    } else {

      NA_integer_
    }


  n_flags <-
    if (
      "flag_for_review" %in%
      names(flags)
    ) {

      values <-
        flags$flag_for_review

      if (is.logical(values)) {

        sum(
          values,
          na.rm = TRUE
        )

      } else {

        sum(
          toupper(
            as.character(
              values
            )
          ) %in%
            c(
              "TRUE",
              "T",
              "1"
            ),
          na.rm = TRUE
        )
      }

    } else {

      NA_integer_
    }


  overall_pass <-
    identical(
      toupper(
        as.character(
          overall_status
        )
      ),
      "PASS"
    )


  stale <- FALSE

  if (!is.null(stage02_state)) {

    stale <-
      isTRUE(
        stage02_state$stale
      ) ||
      !.cp_restore_run_after(
        run_dir,
        stage02_state$output_dir
      )
  }


  figure_candidates <- c(
    distribution =
      file.path(
        run_dir,
        "Figures",
        "stage06_npde_distribution.png"
      ),

    qq =
      file.path(
        run_dir,
        "Figures",
        "stage06_npde_qq.png"
      ),

    time =
      file.path(
        run_dir,
        "Figures",
        "stage06_npde_vs_time.png"
      ),

    prediction =
      file.path(
        run_dir,
        "Figures",
        "stage06_npde_vs_prediction.png"
      )
  )


  figure_paths <-
    figure_candidates[
      file.exists(
        figure_candidates
      )
    ]


  list(

    selected_candidate =
      selected_candidate,

    n_sim =
      as.integer(
        n_sim
      ),

    seed =
      seed,

    qualification_minimum_simulations =
      as.integer(
        minimum_qualification_simulations
      ),

    qualification_eligible =
      TRUE,

    data_summary =
      data_summary,

    design_qc =
      design_qc,

    parameters =
      parameters,

    simulation_summary =
      simulation_summary,

    npde_summary =
      npde_summary,

    gof_tests =
      gof_tests,

    trend_summary =
      trend_summary,

    flags =
      flags,

    interpretation =
      interpretation,

    n_flags =
      n_flags,

    overall_pass =
      overall_pass,

    overall_status =
      overall_status,

    figure_paths =
      figure_paths,

    output_dir =
      run_dir,

    worker_log =
      NA_character_,

    restored =
      TRUE,

    stale =
      stale
  )
}



.cp_restore_stage07 <- function(
    app_root,
    project_name,
    stage02_state = NULL) {

  stage_root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "07_SCM"
  )

  if (!dir.exists(stage_root)) {
    return(NULL)
  }


  runs <- list.dirs(
    stage_root,
    recursive = FALSE,
    full.names = TRUE
  )

  runs <- runs[
    grepl(
      "^run_",
      basename(runs)
    )
  ]

  if (!length(runs)) {
    return(NULL)
  }


  required <- c(
    "Tables/stage07_all_results.csv",
    "Tables/stage07_forward_candidates.csv",
    "Tables/stage07_summary.csv",
    "Tables/stage07_base_stability.csv",
    "Tables/stage07_candidate_plan.csv",
    "Models/stage07_scm_spec.yml",
    "output_manifest.csv"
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
    return(NULL)
  }


  get_summary_value <- function(
      summary_table,
      key) {

    idx <- which(
      summary_table$item ==
        key
    )

    if (!length(idx)) {
      return(NA_character_)
    }

    as.character(
      summary_table$value[
        idx[1]
      ]
    )
  }


  run_info <- lapply(
    runs,
    function(run_dir) {

      path <- file.path(
        run_dir,
        "Tables",
        "stage07_summary.csv"
      )

      tab <- tryCatch(
        utils::read.csv(
          path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error = function(e) NULL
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
          data.frame(
            run_dir = run_dir,
            n_candidates = NA_integer_,
            formal_full_screen = FALSE,
            status = NA_character_,
            eligible = FALSE,
            stringsAsFactors = FALSE
          )
        )
      }


      n_candidates <- suppressWarnings(
        as.integer(
          get_summary_value(
            tab,
            "Candidate terms tested"
          )
        )
      )


      formal_text <- toupper(
        get_summary_value(
          tab,
          "Formal full screen"
        )
      )


      formal <- formal_text %in%
        c(
          "TRUE",
          "T",
          "1"
        )


      status <- get_summary_value(
        tab,
        "Overall status"
      )


      data.frame(
        run_dir =
          run_dir,

        n_candidates =
          n_candidates,

        formal_full_screen =
          formal,

        status =
          status,

        eligible =
          isTRUE(formal) &&
          is.finite(n_candidates) &&
          n_candidates == 14L,

        stringsAsFactors = FALSE
      )
    }
  )


  run_info <- do.call(
    rbind,
    run_info
  )


  eligible <- run_info[
    run_info$eligible,
    ,
    drop = FALSE
  ]


  if (!nrow(eligible)) {

    # Development/subset runs are retained on disk but are
    # intentionally not restored as formal Stage 07 results.
    return(NULL)
  }


  mtimes <- file.info(
    eligible$run_dir
  )$mtime


  selected_idx <- order(
    mtimes,
    decreasing = TRUE
  )[1]


  run_dir <- eligible$run_dir[
    selected_idx
  ]


  read_table <- function(name) {

    utils::read.csv(
      file.path(
        run_dir,
        "Tables",
        name
      ),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }


  all_results <-
    read_table(
      "stage07_all_results.csv"
    )

  forward_candidates <-
    read_table(
      "stage07_forward_candidates.csv"
    )

  summary_table <-
    read_table(
      "stage07_summary.csv"
    )

  base_stability <-
    read_table(
      "stage07_base_stability.csv"
    )

  candidate_plan <-
    read_table(
      "stage07_candidate_plan.csv"
    )


  reference_path <- file.path(
    run_dir,
    "Tables",
    "stage07_covariate_reference_values.csv"
  )

  reference_values <-
    if (file.exists(reference_path)) {

      utils::read.csv(
        reference_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )

    } else {

      data.frame()
    }


  spec <- yaml::read_yaml(
    file.path(
      run_dir,
      "Models",
      "stage07_scm_spec.yml"
    )
  )


  overall_status <-
    get_summary_value(
      summary_table,
      "Overall status"
    )


  n_candidates <- suppressWarnings(
    as.integer(
      get_summary_value(
        summary_table,
        "Candidate terms tested"
      )
    )
  )


  n_success <- suppressWarnings(
    as.integer(
      get_summary_value(
        summary_table,
        "Successful fits"
      )
    )
  )


  n_valid <- suppressWarnings(
    as.integer(
      get_summary_value(
        summary_table,
        "Valid fits"
      )
    )
  )


  n_valid_aic <- suppressWarnings(
    as.integer(
      get_summary_value(
        summary_table,
        "Valid and AIC-sane fits"
      )
    )
  )


  n_forward <- suppressWarnings(
    as.integer(
      get_summary_value(
        summary_table,
        "Forward inclusion candidates"
      )
    )
  )


  decision <-
    get_summary_value(
      summary_table,
      "Final decision"
    )


  source_stage02_run <-
    tryCatch(
      as.character(
        spec$source$stage02_run
      ),
      error = function(e) NA_character_
    )


  selected_candidate <- NA_character_

  selected_model_path <- file.path(
    source_stage02_run,
    "Tables",
    "stage02_selected_model.csv"
  )

  if (
    length(source_stage02_run) &&
    !is.na(source_stage02_run) &&
    file.exists(selected_model_path)
  ) {

    selected_tab <- tryCatch(
      utils::read.csv(
        selected_model_path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      ),
      error = function(e) NULL
    )

    if (
      !is.null(selected_tab) &&
      nrow(selected_tab) &&
      "candidate_id" %in%
        names(selected_tab)
    ) {

      selected_candidate <-
        as.character(
          selected_tab$candidate_id[1]
        )
    }
  }


  stale <- FALSE

  if (!is.null(stage02_state)) {

    stale <-
      isTRUE(
        stage02_state$stale
      ) ||
      !.cp_restore_run_after(
        run_dir,
        stage02_state$output_dir
      )
  }


  list(

    selected_candidate =
      selected_candidate,

    stage02_run =
      source_stage02_run,

    n_candidates =
      n_candidates,

    n_success =
      n_success,

    n_valid =
      n_valid,

    n_valid_aic =
      n_valid_aic,

    n_forward =
      n_forward,

    formal_full_screen =
      TRUE,

    overall_status =
      overall_status,

    overall_pass =
      identical(
        toupper(
          as.character(
            overall_status
          )
        ),
        "PASS"
      ),

    decision =
      decision,

    all_results =
      all_results,

    forward_candidates =
      forward_candidates,

    summary =
      summary_table,

    base_stability =
      base_stability,

    candidate_plan =
      candidate_plan,

    reference_values =
      reference_values,

    output_dir =
      run_dir,

    worker_log =
      NA_character_,

    restored =
      TRUE,

    stale =
      stale
  )
}



.cp_restore_stage08 <- function(
    app_root,
    project_name,
    stage02_state = NULL,
    stage03_state = NULL,
    stage04_state = NULL,
    stage05_state = NULL,
    stage06_state = NULL,
    stage07_state = NULL) {

  root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "08_Qualification_ETA_Export"
  )

  if (!dir.exists(root)) {
    return(NULL)
  }


  runs <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  runs <- runs[
    grepl(
      "^run_",
      basename(runs)
    )
  ]

  if (!length(runs)) {
    return(NULL)
  }


  required <- c(
    "Tables/stage08_qualification_stage_summary.csv",
    "Tables/stage08_final_model_overview.csv",
    "Tables/stage08_parameter_estimates.csv",
    "Tables/stage08_fit_statistics.csv",
    "Tables/stage08_eta_export_qc.csv",
    "Tables/stage08_qualification_decision.csv",
    "Exports/stage08_subject_eta_export.csv",
    "Fits/stage08_selected_classical_fit.rds",
    "Data/stage08_selected_model_input.csv",
    "Models/stage08_qualification_spec.yml",
    "output_manifest.csv"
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
    return(NULL)
  }


  runs <- runs[
    order(
      file.info(runs)$mtime,
      decreasing = TRUE
    )
  ]


  run_dir <- runs[1]


  read_table <- function(name) {

    utils::read.csv(
      file.path(
        run_dir,
        "Tables",
        name
      ),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }


  stage_summary <-
    read_table(
      "stage08_qualification_stage_summary.csv"
    )

  final_model_overview <-
    read_table(
      "stage08_final_model_overview.csv"
    )

  parameters <-
    read_table(
      "stage08_parameter_estimates.csv"
    )

  fit_statistics <-
    read_table(
      "stage08_fit_statistics.csv"
    )

  eta_qc <-
    read_table(
      "stage08_eta_export_qc.csv"
    )

  qualification_decision <-
    read_table(
      "stage08_qualification_decision.csv"
    )


  eta_export <- utils::read.csv(
    file.path(
      run_dir,
      "Exports",
      "stage08_subject_eta_export.csv"
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )


  get_decision <- function(key) {

    idx <- which(
      qualification_decision$item ==
        key
    )

    if (!length(idx)) {
      return(NA_character_)
    }

    as.character(
      qualification_decision$value[
        idx[1]
      ]
    )
  }


  qualification_status <-
    get_decision(
      "Integrated qualification status"
    )


  decision <-
    get_decision(
      "Scientific decision"
    )


  n_forward <- suppressWarnings(
    as.integer(
      get_decision(
        "SCM forward candidates"
      )
    )
  )


  overview_value <- function(key) {

    idx <- which(
      final_model_overview$item ==
        key
    )

    if (!length(idx)) {
      return(NA_character_)
    }

    as.character(
      final_model_overview$value[
        idx[1]
      ]
    )
  }


  selected_candidate <-
    overview_value(
      "Selected Stage 02 candidate"
    )


  dependencies <- list(
    stage02_state,
    stage03_state,
    stage04_state,
    stage05_state,
    stage06_state,
    stage07_state
  )


  stale <- FALSE


  for (dependency in dependencies) {

    if (is.null(dependency)) {
      next
    }


    if (isTRUE(dependency$stale)) {

      stale <- TRUE
      break
    }


    dependency_dir <-
      dependency$output_dir


    if (
      !is.null(dependency_dir) &&
      length(dependency_dir) &&
      !is.na(dependency_dir[1]) &&
      nzchar(
        as.character(
          dependency_dir[1]
        )
      )
    ) {

      if (
        !.cp_restore_run_after(
          run_dir,
          dependency_dir[1]
        )
      ) {

        stale <- TRUE
        break
      }
    }
  }


  list(

    selected_candidate =
      selected_candidate,

    qualification_status =
      qualification_status,

    overall_status =
      qualification_status,

    overall_pass =
      identical(
        toupper(
          qualification_status
        ),
        "QUALIFIED"
      ),

    review_required =
      identical(
        toupper(
          qualification_status
        ),
        "REVIEW REQUIRED"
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

    eta_qc =
      eta_qc,

    eta_export =
      eta_export,

    output_dir =
      run_dir,

    eta_export_path =
      file.path(
        run_dir,
        "Exports",
        "stage08_subject_eta_export.csv"
      ),

    restored =
      TRUE,

    stale =
      stale
  )
}


.cp_restore_classical_project_state <- function(
    app_root,
    project_name) {

  if (
    is.null(project_name) ||
    !length(project_name) ||
    is.na(project_name[1]) ||
    !nzchar(
      trimws(
        as.character(
          project_name[1]
        )
      )
    )
  ) {

    return(
      list(
        stage01 = NULL,
        stage02 = NULL,
        stage03 = NULL,
        stage04 = NULL,
        stage05 = NULL,
        stage06 = NULL,
        stage07 = NULL,
        stage08 = NULL,
        stage07 = NULL
      )
    )
  }

  project_name <-
    trimws(
      as.character(
        project_name[1]
      )
    )

  stage01 <-
    .cp_restore_stage01(
      app_root,
      project_name
    )

  stage02 <-
    .cp_restore_stage02(
      app_root,
      project_name
    )

  if (
    !is.null(stage02) &&
    !is.null(stage01)
  ) {

    stage02$stale <-
      !.cp_restore_run_after(
        stage02$output_dir,
        stage01$output_dir
      )
  }

  stage03 <-
    .cp_restore_stage03(
      app_root,
      project_name,
      stage02_state =
        stage02
    )

  stage04 <-
    .cp_restore_stage04(
      app_root,
      project_name,
      stage02_state =
        stage02
    )

  stage05 <-
    .cp_restore_stage05(
      app_root,
      project_name,
      stage02_state =
        stage02,
      stage04_state =
        stage04
    )

  stage06 <-
    .cp_restore_stage06(
      app_root,
      project_name,
      stage02_state =
        stage02,
      minimum_qualification_simulations =
        200L
    )

  stage07 <-
    .cp_restore_stage07(
      app_root,
      project_name,
      stage02_state =
        stage02
    )

  stage08 <-
    .cp_restore_stage08(
      app_root,
      project_name,
      stage02_state = stage02,
      stage03_state = stage03,
      stage04_state = stage04,
      stage05_state = stage05,
      stage06_state = stage06,
      stage07_state = stage07
    )

  list(
    stage01 = stage01,
    stage02 = stage02,
    stage03 = stage03,
    stage04 = stage04,
    stage05 = stage05,
    stage06 = stage06,
    stage07 = stage07,
    stage08 = stage08
  )
}


classical_poppk_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    shiny::tags$style(
      shiny::HTML(
        "
        ul.nav-tabs[id$='classical_stage_tabs'] {
          display: grid;
          grid-template-columns: repeat(4, minmax(0, 1fr));
          gap: 10px;
          border-bottom: 0;
          margin-bottom: 18px;
        }

        ul.nav-tabs[id$='classical_stage_tabs'] > li {
          float: none !important;
          margin: 0 !important;
          width: auto !important;
        }

        ul.nav-tabs[id$='classical_stage_tabs'] > li > a {
          display: flex;
          align-items: center;
          justify-content: center;
          text-align: center;
          min-height: 72px;
          margin: 0;
          padding: 12px 10px;
          border: 1px solid #cbd5e1;
          border-radius: 10px;
          background: #f8fafc;
          font-size: 14px;
          font-weight: 700;
          line-height: 1.25;
          white-space: normal;
        }

        ul.nav-tabs[id$='classical_stage_tabs'] > li > a:hover {
          border-color: #64748b;
          background: #f1f5f9;
        }

        ul.nav-tabs[id$='classical_stage_tabs'] > li.active > a,
        ul.nav-tabs[id$='classical_stage_tabs'] > li.active > a:hover,
        ul.nav-tabs[id$='classical_stage_tabs'] > li.active > a:focus {
          border: 2px solid #2f6b45;
          background: #eef7f0;
          font-weight: 800;
        }

        .classical-progress-grid {
          display: grid;
          grid-template-columns: repeat(4, minmax(0, 1fr));
          gap: 10px;
          margin-top: 12px;
        }

        .classical-progress-card {
          border: 1px solid #d8dee5;
          border-radius: 9px;
          padding: 10px 12px;
          background: #ffffff;
          min-height: 78px;
        }

        .classical-progress-number {
          font-size: 12px;
          font-weight: 800;
          opacity: 0.65;
        }

        .classical-progress-name {
          font-size: 13px;
          font-weight: 700;
          margin-top: 2px;
          min-height: 32px;
        }

        .classical-progress-status {
          display: inline-block;
          margin-top: 5px;
          padding: 2px 8px;
          border-radius: 999px;
          font-size: 11px;
          font-weight: 800;
        }

        .classical-progress-complete .classical-progress-status {
          background: #e8f5e9;
          border: 1px solid #8bbf98;
        }

        .classical-progress-review .classical-progress-status,
        .classical-progress-stale .classical-progress-status {
          background: #fff5df;
          border: 1px solid #d8b56a;
        }

        .classical-progress-not-run .classical-progress-status {
          background: #f1f5f9;
          border: 1px solid #cbd5e1;
        }

        @media (max-width: 1100px) {
          ul.nav-tabs[id$='classical_stage_tabs'],
          .classical-progress-grid {
            grid-template-columns: repeat(2, minmax(0, 1fr));
          }
        }

        @media (max-width: 650px) {
          ul.nav-tabs[id$='classical_stage_tabs'],
          .classical-progress-grid {
            grid-template-columns: 1fr;
          }
        }
        "
      )
    ),

    shiny::tags$style(
      shiny::HTML(
        "
        /* The workflow cards are now the stage navigation.
           Hide the duplicate Bootstrap tab headers below them. */
        ul.nav-tabs[id$='classical_stage_tabs'] {
          display: none !important;
        }

        a.classical-progress-card {
          display: block;
          color: inherit !important;
          text-decoration: none !important;
          cursor: pointer;
          transition:
            border-color 0.15s ease,
            box-shadow 0.15s ease,
            transform 0.15s ease;
        }

        a.classical-progress-card:hover {
          color: inherit !important;
          text-decoration: none !important;
          border-color: #64748b;
          box-shadow: 0 2px 8px rgba(0,0,0,0.08);
          transform: translateY(-1px);
        }

        a.classical-progress-card.classical-progress-active {
          border: 2px solid #2f6b45;
          background: #eef7f0;
          box-shadow: 0 2px 8px rgba(47,107,69,0.12);
        }
        "
      )
    ),


    shiny::div(
      class = "section-card",

      shiny::h3(
        "2 Classical PopPK"
      ),

      shiny::p(
        paste(
          "Validated oral two-compartment",
          "nlmixr2 workflow."
        )
      )
    ),


    shiny::div(
      class = "section-card",

      shiny::fluidRow(

        shiny::column(
          8,

          shiny::h4(
            "Classical PopPK Workflow"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Click a stage below to navigate. Completed stages",
              "are restored automatically from the active project's",
              "saved artifacts and do not need to be rerun."
            )
          )
        ),

        shiny::column(
          4,

          style = "text-align:right; padding-top:8px;",

          shiny::actionButton(
            ns("classical_reload"),
            "Reload Saved Results"
          )
        )
      ),

      shiny::uiOutput(
        ns("classical_saved_progress")
      )
    ),


    shiny::tabsetPanel(
      id = ns(
        "classical_stage_tabs"
      ),

      selected =
        "01 Base Model",


      shiny::tabPanel(
        "01 Base Model",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "Model input"
          ),

          shiny::uiOutput(
            ns(
              "stage01_input_status"
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Provisional Base Model"
          ),

          shiny::p(
            paste(
              "Oral 2CMT, first-order absorption,",
              "FOCEI, provisional IIV on CL + Vc,",
              "proportional residual error."
            )
          ),

          shiny::p(
            class = "subtle",

            paste(
              "Formal IIV/RUV candidate comparison",
              "is intentionally deferred to Stage 02."
            )
          ),

          shiny::actionButton(
            ns(
              "run_stage01"
            ),
            "Run Stage 01 Base Model",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::verbatimTextOutput(
            ns(
              "stage01_run_status"
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            5,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Fit Criteria"
              ),

              DT::DTOutput(
                ns(
                  "stage01_metrics"
                )
              )
            )
          ),


          shiny::column(
            7,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Fixed Effects"
              ),

              DT::DTOutput(
                ns(
                  "stage01_parameters"
                )
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Saved Stage 01 Run"
          ),

          shiny::verbatimTextOutput(
            ns(
              "stage01_output_path"
            )
          )
        )
      ),


      shiny::tabPanel(
        "02 IIV / RUV / FOCEI",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "02 IIV / RUV / FOCEI"
          ),

          shiny::p(
            paste(
              "Evaluate alternative between-subject variability",
              "(IIV) and residual unexplained variability (RUV)",
              "structures using FOCEI."
            )
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Stage 01 establishes the structural model.",
              "Stage 02 asks which variability model is supported",
              "by the data."
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "IIV Candidate Structures"
              ),

              shiny::checkboxGroupInput(
                ns("stage02_iiv"),
                NULL,
                choices = c(
                  "CL + Vc" =
                    "CL_VC",

                  "CL + Vc + Q + Vp" =
                    "CL_VC_Q_VP",

                  "CL + Vc + Q + Vp + KA" =
                    "CL_VC_Q_VP_KA"
                ),
                selected = c(
                  "CL_VC",
                  "CL_VC_Q_VP",
                  "CL_VC_Q_VP_KA"
                )
              ),

              shiny::hr(),

              shiny::h5(
                "What does this mean?"
              ),

              shiny::uiOutput(
                ns("stage02_iiv_explanation")
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "RUV Candidate Structures"
              ),

              shiny::checkboxGroupInput(
                ns("stage02_ruv"),
                NULL,
                choices = c(
                  "Proportional" =
                    "proportional",

                  "Additive" =
                    "additive",

                  "Combined additive + proportional" =
                    "combined"
                ),
                selected = c(
                  "proportional",
                  "additive",
                  "combined"
                )
              ),

              shiny::hr(),

              shiny::h5(
                "What does this mean?"
              ),

              shiny::uiOutput(
                ns("stage02_ruv_explanation")
              )
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            4,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Initial ETA SD"
              ),

              shiny::numericInput(
                ns("stage02_eta_sd"),
                NULL,
                value = 0.20,
                min = 0.01,
                step = 0.05
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "Starting value only.",
                  "FOCEI estimates the final IIV."
                )
              ),

              shiny::p(
                paste(
                  "An ETA SD of 0.20 corresponds",
                  "to an initial variance of 0.04."
                )
              )
            )
          ),


          shiny::column(
            4,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Initial Proportional SD"
              ),

              shiny::numericInput(
                ns("stage02_prop_sd"),
                NULL,
                value = 0.15,
                min = 0.001,
                step = 0.01
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "Starting fractional residual error.",
                  "0.15 is approximately 15%."
                )
              ),

              shiny::p(
                "Used for proportional and combined candidates."
              )
            )
          ),


          shiny::column(
            4,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Initial Additive SD"
              ),

              shiny::numericInput(
                ns("stage02_add_sd"),
                NULL,
                value = 0.10,
                min = 0.0001,
                step = 0.05
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "Starting residual SD in the same",
                  "units as DV."
                )
              ),

              shiny::p(
                "Used only for additive and combined candidates."
              )
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            5,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Model Selection"
              ),

              shiny::selectInput(
                ns("stage02_selection"),
                "Production selection criterion",
                choices = c(
                  "BIC — validated production rule" =
                    "BIC"
                ),
                selected = "BIC"
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "Lower is better.",
                  "BIC rewards improved fit while",
                  "penalizing unnecessary complexity."
                )
              ),

              shiny::uiOutput(
                ns("stage02_grid_size")
              )
            )
          ),


          shiny::column(
            7,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Candidate Model Preview"
              ),

              shiny::uiOutput(
                ns("stage02_math_preview")
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "FOCEI Candidate Grid"
          ),

          shiny::p(
            paste(
              "Each selected IIV structure will be fit",
              "against each selected RUV structure."
            )
          ),

          shiny::actionButton(
            ns("stage02_run"),
            "Run Stage 02 Candidate Grid",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::verbatimTextOutput(
            ns("stage02_status")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Candidate Comparison"
          ),

          DT::DTOutput(
            ns("stage02_comparison")
          ),

          shiny::plotOutput(
            ns("stage02_comparison_plot"),
            height = "260px"
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Selected Model"
          ),

          shiny::uiOutput(
            ns("stage02_selected_model")
          ),

          shiny::verbatimTextOutput(
            ns("stage02_output_path")
          )
        )
      ),


      shiny::tabPanel(
        "03 Parameter Uncertainty / Bootstrap",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "03 Parameter Uncertainty / Bootstrap"
          ),

          shiny::p(
            paste(
              "Assess precision of the selected Stage 02 model",
              "using FOCEI covariance diagnostics and",
              "subject-level nonparametric bootstrap refitting."
            )
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Bootstrap subjects are sampled with replacement.",
              "The selected Stage 02 model is refit to each",
              "bootstrap cohort."
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Selected Stage 02 Model"
          ),

          shiny::uiOutput(
            ns("stage03_selected_input")
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Bootstrap Settings"
              ),

              shiny::selectInput(
                ns("stage03_n_bootstrap"),
                "Bootstrap replicates",
                choices = c(
                  "20 — quick / development assessment" = "20",
                  "100 — intermediate assessment" = "100",
                  "500 — confirmatory / final assessment" = "500"
                ),
                selected = "20"
              ),

              shiny::numericInput(
                ns("stage03_seed"),
                "Random seed",
                value = 20260706,
                min = 1,
                step = 1
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "The same scientific workflow is used at all",
                  "three replicate counts. Higher counts provide",
                  "a more stable empirical uncertainty estimate",
                  "but require proportionally more computation."
                )
              ),

              shiny::actionButton(
                ns("stage03_run"),
                "Run Stage 03 Parameter Uncertainty",
                class = "btn-primary"
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Stability Rules"
              ),

              shiny::tags$ul(
                shiny::tags$li(
                  "Bootstrap success rate must be at least 80%."
                ),
                shiny::tags$li(
                  paste(
                    "Absolute bootstrap-median difference from",
                    "the selected fit must not exceed 25%."
                  )
                ),
                shiny::tags$li(
                  "Bootstrap CV must not exceed 0.50."
                ),
                shiny::tags$li(
                  paste(
                    "Relative 95% interval width must not",
                    "exceed 2."
                  )
                )
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "Simulation-truth comparisons are intentionally",
                  "excluded from the production application."
                )
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Run Status"
          ),

          shiny::verbatimTextOutput(
            ns("stage03_status")
          )
        ),


        shiny::uiOutput(
          ns("stage03_assessment")
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "A. Population Parameter Precision"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Typical/back-transformed estimates and covariance-",
              "based precision from the selected FOCEI model."
            )
          ),

          DT::DTOutput(
            ns("stage03_precision")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "B. Covariance Diagnostics"
          ),

          DT::DTOutput(
            ns("stage03_covariance")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "C. Bootstrap Parameter Stability"
          ),

          DT::DTOutput(
            ns("stage03_stability")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Saved Stage 03 Run"
          ),

          shiny::verbatimTextOutput(
            ns("stage03_output_path")
          )
        )
      ),


      shiny::tabPanel(
        "04 Model Diagnostics — GOF / VPC",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "04 Model Diagnostics — GOF / VPC"
          ),

          shiny::p(
            paste(
              "Evaluate model fit and predictive performance",
              "using goodness-of-fit diagnostics and a visual",
              "predictive check generated from the selected",
              "Stage 02 nlmixr2 model."
            )
          ),

          shiny::p(
            class = "subtle",
            paste(
              "GOF examines prediction accuracy and residual",
              "behavior. VPC examines whether simulated datasets",
              "reproduce the observed concentration-time",
              "distribution."
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Selected Stage 02 Model"
          ),

          shiny::uiOutput(
            ns("stage04_selected_input")
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "VPC Settings"
              ),

              shiny::selectInput(
                ns("stage04_n_vpc"),
                "VPC simulation replicates",
                choices = c(
                  "20 — quick / development" = "20",
                  "100 — intermediate" = "100",
                  "200 — validated / default" = "200",
                  "500 — extended assessment" = "500"
                ),
                selected = "200"
              ),

              shiny::numericInput(
                ns("stage04_seed"),
                "Random seed",
                value = 20260706,
                min = 1,
                step = 1
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "VPC simulations are generated directly from",
                  "the selected Stage 02 fit using",
                  "nlmixr2est::vpcSim(). No FOCEI refitting",
                  "is performed."
                )
              ),

              shiny::actionButton(
                ns("stage04_run"),
                "Run Stage 04 Model Diagnostics",
                class = "btn-primary"
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Diagnostic Rules"
              ),

              shiny::tags$ul(

                shiny::tags$li(
                  "DV–IPRED correlation ≥ 0.90."
                ),

                shiny::tags$li(
                  "|Mean CWRES| ≤ 0.25."
                ),

                shiny::tags$li(
                  "CWRES SD between 0.5 and 1.5."
                ),

                shiny::tags$li(
                  "≤10% of observations with |CWRES| > 2."
                ),

                shiny::tags$li(
                  "≤2% of observations with |CWRES| > 3."
                ),

                shiny::tags$li(
                  paste(
                    "Median observed VPC coverage within the",
                    "simulated 90% interval between 80% and 100%."
                  )
                ),

                shiny::tags$li(
                  paste(
                    "At most one time point outside each",
                    "simulated q05/q50/q95 percentile envelope."
                  )
                )
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Run Status"
          ),

          shiny::verbatimTextOutput(
            ns("stage04_status")
          )
        ),


        shiny::uiOutput(
          ns("stage04_assessment")
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "A. Goodness-of-Fit Assessment"
          ),

          DT::DTOutput(
            ns("stage04_gof_table")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "B. Core Goodness-of-Fit Plots"
          ),

          shiny::fluidRow(

            shiny::column(
              6,
              shiny::imageOutput(
                ns("stage04_dv_pred"),
                width = "100%",
                height = "430px"
              )
            ),

            shiny::column(
              6,
              shiny::imageOutput(
                ns("stage04_dv_ipred"),
                width = "100%",
                height = "430px"
              )
            )
          ),

          shiny::fluidRow(

            shiny::column(
              6,
              shiny::imageOutput(
                ns("stage04_cwres_time"),
                width = "100%",
                height = "430px"
              )
            ),

            shiny::column(
              6,
              shiny::imageOutput(
                ns("stage04_cwres_pred"),
                width = "100%",
                height = "430px"
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "C. Visual Predictive Check Assessment"
          ),

          DT::DTOutput(
            ns("stage04_vpc_table")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "D. Visual Predictive Check"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Observed percentiles are compared with percentile",
              "distributions obtained from repeated simulations",
              "of the selected population model."
            )
          ),

          shiny::imageOutput(
            ns("stage04_vpc_plot"),
            width = "100%",
            height = "560px"
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "E. VPC Coverage by Time"
          ),

          shiny::imageOutput(
            ns("stage04_coverage_plot"),
            width = "100%",
            height = "520px"
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Saved Stage 04 Run"
          ),

          shiny::verbatimTextOutput(
            ns("stage04_output_path")
          )
        )
      ),


      shiny::tabPanel(
        "05 ETA / Shrinkage",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "05 ETA / Shrinkage"
          ),

          shiny::p(
            paste(
              "Extract subject-level empirical Bayes estimates",
              "(ETAs), assess ETA shrinkage, evaluate subject-level",
              "covariates, and prepare the dataset for ML covariate discovery."
            )
          ),

          shiny::p(
            class = "subtle",
            paste(
              "This stage uses the saved selected Stage 02 nlmixr2 fit.",
              "No model refitting, bootstrap, or VPC simulation is performed."
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Selected Model"
              ),

              shiny::uiOutput(
                ns("stage05_selected_input")
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Stage 05 Execution"
              ),

              shiny::actionButton(
                ns("stage05_run"),
                "Run Stage 05 ETA / Shrinkage",
                class = "btn-primary"
              ),

              shiny::br(),
              shiny::br(),

              shiny::verbatimTextOutput(
                ns("stage05_status")
              )
            )
          )
        ),


        shiny::uiOutput(
          ns("stage05_assessment")
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "A. ETA Summary"
              ),

              DT::DTOutput(
                ns("stage05_eta_summary")
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "B. ETA Shrinkage"
              ),

              shiny::p(
                class = "subtle",
                paste(
                  "Current project interpretation:",
                  "<20% LOW; 20–30% CAUTION; >30% REVIEW."
                )
              ),

              DT::DTOutput(
                ns("stage05_shrinkage")
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "C. ETA Correlation"
          ),

          DT::DTOutput(
            ns("stage05_eta_correlation")
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "ETA_CL Distribution"
              ),

              shiny::imageOutput(
                ns("stage05_eta_cl_plot"),
                width = "100%",
                height = "280px"
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "ETA_VC Distribution"
              ),

              shiny::imageOutput(
                ns("stage05_eta_vc_plot"),
                width = "100%",
                height = "280px"
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "D. Subject-Level Covariate Consistency"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Candidate AI covariates must be suitable for a",
              "one-row-per-subject dataset. Time-varying covariates",
              "are flagged rather than silently reduced."
            )
          ),

          DT::DTOutput(
            ns("stage05_covariate_consistency")
          )
        ),


        shiny::fluidRow(

          shiny::column(
            7,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "E. ML Readiness Check"
              ),

              DT::DTOutput(
                ns("stage05_readiness")
              )
            )
          ),


          shiny::column(
            5,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "ML Dataset"
              ),

              shiny::uiOutput(
                ns("stage05_ai_dataset_summary")
              ),

              shiny::br(),

              shiny::uiOutput(
                ns("stage05_continue_ml")
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Saved Stage 05 Run"
          ),

          shiny::verbatimTextOutput(
            ns("stage05_output_path")
          )
        )
      ),


      shiny::tabPanel(
        "06 NPDE",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "06 NPDE"
          ),

          shiny::p(
            paste(
              "Evaluate the selected Classical PopPK model using",
              "normalized prediction distribution errors (NPDE)."
            )
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Primary analysis uses ties = FALSE with Cholesky",
              "decorrelation. ties = TRUE is retained as a",
              "sensitivity analysis. No model refitting is performed."
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Selected Model"
              ),

              shiny::uiOutput(
                ns("stage06_selected_input")
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Stage 06 Execution"
              ),

              shiny::selectInput(
                ns("stage06_n_sim"),
                "Simulation replicates",
                choices = c(
                  "20 — Development" = "20",
                  "100 — Intermediate" = "100",
                  "200 — Qualification" = "200"
                ),
                selected = "200"
              ),

              shiny::numericInput(
                ns("stage06_seed"),
                "Random seed",
                value = 20260816,
                min = 1,
                step = 1
              ),

              shiny::actionButton(
                ns("stage06_run"),
                "Run Stage 06 NPDE",
                class = "btn-primary"
              ),

              shiny::br(),
              shiny::br(),

              shiny::verbatimTextOutput(
                ns("stage06_status")
              )
            )
          )
        ),


        shiny::uiOutput(
          ns("stage06_assessment")
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "A. Primary and Sensitivity NPDE Summary"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Primary ties = FALSE drives qualification.",
              "ties = TRUE is shown as a sensitivity analysis."
            )
          ),

          DT::DTOutput(
            ns("stage06_npde_summary")
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "B. Diagnostic Review Checks"
              ),

              DT::DTOutput(
                ns("stage06_flags")
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "C. NPDE Trend Assessment"
              ),

              DT::DTOutput(
                ns("stage06_trends")
              )
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "NPDE Distribution"
              ),

              shiny::imageOutput(
                ns("stage06_distribution_plot"),
                width = "100%",
                height = "320px"
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "NPDE QQ Plot"
              ),

              shiny::imageOutput(
                ns("stage06_qq_plot"),
                width = "100%",
                height = "320px"
              )
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "NPDE vs Time"
              ),

              shiny::imageOutput(
                ns("stage06_time_plot"),
                width = "100%",
                height = "320px"
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "NPDE vs Prediction"
              ),

              shiny::imageOutput(
                ns("stage06_prediction_plot"),
                width = "100%",
                height = "320px"
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "D. Simulation / Provenance"
          ),

          shiny::uiOutput(
            ns("stage06_provenance")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Saved Stage 06 Run"
          ),

          shiny::verbatimTextOutput(
            ns("stage06_output_path")
          )
        )
      ),


      shiny::tabPanel(
        "07 SCM",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "07 SCM — Controlled Covariate Screen"
          ),

          shiny::p(
            paste(
              "Perform the validated first-pass controlled",
              "covariate screen on CL and Vc."
            )
          ),

          shiny::p(
            class = "subtle",
            paste(
              "A formal run evaluates 14 predefined relationships.",
              "Covariates are not automatically retained when",
              "forward candidates are identified."
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Selected Stage 02 Model"
              ),

              shiny::uiOutput(
                ns("stage07_selected_model")
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "SCM Execution"
              ),

              shiny::radioButtons(
                ns("stage07_mode"),
                "SCM mode",
                choices = c(
                  "Validated Formal Screen" = "formal",
                  "Exploratory / Development" = "exploratory"
                ),
                selected = "formal"
              ),

              shiny::uiOutput(
                ns("stage07_mode_controls")
              ),

              shiny::actionButton(
                ns("stage07_run"),
                "Run Stage 07 SCM",
                class = "btn-primary"
              ),

              shiny::br(),
              shiny::br(),

              shiny::verbatimTextOutput(
                ns("stage07_status")
              )
            )
          )
        ),


        shiny::uiOutput(
          ns("stage07_assessment")
        ),


        shiny::fluidRow(

          shiny::column(
            5,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "A. Base-Model Stability"
              ),

              DT::DTOutput(
                ns("stage07_base_stability")
              )
            )
          ),


          shiny::column(
            7,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "B. SCM Summary"
              ),

              DT::DTOutput(
                ns("stage07_summary")
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "C. Ranked Controlled Screen"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Positive delta OBJF indicates improvement.",
              "Forward inclusion additionally requires fit validity,",
              "the configured p-value threshold, and AIC sanity."
            )
          ),

          DT::DTOutput(
            ns("stage07_all_results")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "D. Forward Inclusion Candidates"
          ),

          shiny::uiOutput(
            ns("stage07_forward_message")
          ),

          DT::DTOutput(
            ns("stage07_forward_candidates")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "E. SCM Decision / Provenance"
          ),

          shiny::uiOutput(
            ns("stage07_provenance")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Saved Stage 07 Run"
          ),

          shiny::verbatimTextOutput(
            ns("stage07_output_path")
          )
        )
      ),


      shiny::tabPanel(
        "08 Qualification / ETA Export",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "08 Qualification / ETA Export"
          ),

          shiny::p(
            paste(
              "Integrate the completed Classical PopPK",
              "qualification evidence and create the",
              "verified subject-level ETA export."
            )
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Stage 08 does not refit the model or rerun",
              "bootstrap, GOF, VPC, shrinkage, NPDE, or SCM."
            )
          ),

          shiny::actionButton(
            ns("stage08_run"),
            "Assemble Qualification Package",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::verbatimTextOutput(
            ns("stage08_status")
          )
        ),


        shiny::uiOutput(
          ns("stage08_assessment")
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "A. Qualification Evidence"
              ),

              DT::DTOutput(
                ns("stage08_stage_summary")
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "B. Final Model Overview"
              ),

              DT::DTOutput(
                ns("stage08_model_overview")
              )
            )
          )
        ),


        shiny::fluidRow(

          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "C. Parameter Estimates"
              ),

              DT::DTOutput(
                ns("stage08_parameters")
              )
            )
          ),


          shiny::column(
            6,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "D. Fit Statistics"
              ),

              DT::DTOutput(
                ns("stage08_fit_statistics")
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "E. Subject-Level ETA Export"
          ),

          shiny::p(
            paste(
              "Verified one-row-per-subject export containing",
              "ID, ETA_CL, and ETA_VC."
            )
          ),

          shiny::downloadButton(
            ns("stage08_download_eta"),
            "Download ETA CSV"
          ),

          shiny::br(),
          shiny::br(),

          DT::DTOutput(
            ns("stage08_eta_qc")
          ),

          shiny::br(),

          DT::DTOutput(
            ns("stage08_eta_preview")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "F. Qualification Decision"
          ),

          shiny::uiOutput(
            ns("stage08_decision")
          ),

          shiny::br(),

          shiny::actionButton(
            ns("stage08_continue_comparison"),
            "Continue to Comparison / Reporting",
            icon = shiny::icon("arrow-right"),
            class = "btn-primary",
            onclick = "$('#workspace a[data-value=\\\"4 Comparison / Reporting\\\"]').tab('show');"
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Saved Stage 08 Package"
          ),

          shiny::verbatimTextOutput(
            ns("stage08_output_path")
          )
        )
      )
    )
  )
}


classical_poppk_server <- function(
    id,
    app_root,
    data_reactive,
    dataset_name_reactive,
    project_name_reactive,
    mapping_reactive) {

  shiny::moduleServer(
    id,
    function(
      input,
      output,
      session
    ) {

      stage01 <-
        shiny::reactiveVal(
          NULL
        )


      stage01_status <-
        shiny::reactiveVal(
          "No saved Stage 01 run loaded."
        )


      # ======================================================
      # Stage 02 educational controls
      # ======================================================

      output$stage02_iiv_explanation <-
        shiny::renderUI({

          selected <- input$stage02_iiv

          if (!length(selected)) {

            return(
              shiny::p(
                class = "status-review",
                "Select at least one IIV structure."
              )
            )
          }

          pieces <- list()


          if ("CL_VC" %in% selected) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "CL + Vc"
                ),

                shiny::p(
                  paste(
                    "Subjects may differ in clearance",
                    "and central volume."
                  )
                ),

                shiny::tags$code(
                  "CL_i = CLpop × exp(ETA_CL)"
                ),

                shiny::br(),

                shiny::tags$code(
                  "Vc_i = Vcpop × exp(ETA_Vc)"
                ),

                shiny::br(),
                shiny::br()
              )
            )
          }


          if ("CL_VC_Q_VP" %in% selected) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "CL + Vc + Q + Vp"
                ),

                shiny::p(
                  paste(
                    "Adds subject-to-subject variability",
                    "in intercompartmental clearance and",
                    "peripheral volume."
                  )
                )
              )
            )
          }


          if ("CL_VC_Q_VP_KA" %in% selected) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "CL + Vc + Q + Vp + KA"
                ),

                shiny::p(
                  paste(
                    "Also allows absorption rate",
                    "to vary between subjects."
                  )
                )
              )
            )
          }


          shiny::tagList(
            pieces
          )
        })


      output$stage02_ruv_explanation <-
        shiny::renderUI({

          selected <- input$stage02_ruv

          if (!length(selected)) {

            return(
              shiny::p(
                class = "status-review",
                "Select at least one RUV structure."
              )
            )
          }


          pieces <- list()


          if (
            "proportional" %in%
              selected
          ) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "Proportional"
                ),

                shiny::tags$code(
                  "DV = IPRED × (1 + EPSprop)"
                ),

                shiny::p(
                  paste(
                    "Residual variability grows as",
                    "concentration increases."
                  )
                )
              )
            )
          }


          if (
            "additive" %in%
              selected
          ) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "Additive"
                ),

                shiny::tags$code(
                  "DV = IPRED + EPSadd"
                ),

                shiny::p(
                  paste(
                    "Residual SD remains approximately",
                    "constant in concentration units."
                  )
                )
              )
            )
          }


          if (
            "combined" %in%
              selected
          ) {

            pieces <- c(
              pieces,
              list(
                shiny::tags$b(
                  "Combined"
                ),

                shiny::tags$code(
                  paste(
                    "DV = IPRED × (1 + EPSprop)",
                    "+ EPSadd"
                  )
                ),

                shiny::p(
                  paste(
                    "Allows both concentration-dependent",
                    "and constant residual variability."
                  )
                )
              )
            )
          }


          shiny::tagList(
            pieces
          )
        })


      output$stage02_grid_size <-
        shiny::renderUI({

          niiv <-
            length(
              input$stage02_iiv
            )

          nruv <-
            length(
              input$stage02_ruv
            )

          nfits <-
            niiv *
            nruv


          shiny::tagList(

            shiny::h5(
              paste0(
                "Candidate fits: ",
                nfits
              )
            ),

            shiny::p(
              class = "subtle",

              paste0(
                niiv,
                " IIV structure",
                ifelse(
                  niiv == 1,
                  "",
                  "s"
                ),
                " × ",
                nruv,
                " RUV structure",
                ifelse(
                  nruv == 1,
                  "",
                  "s"
                ),
                " = ",
                nfits,
                " FOCEI fit",
                ifelse(
                  nfits == 1,
                  "",
                  "s"
                )
              )
            )
          )
        })


      output$stage02_math_preview <-
        shiny::renderUI({

          eta_sd <-
            input$stage02_eta_sd

          prop_sd <-
            input$stage02_prop_sd

          add_sd <-
            input$stage02_add_sd


          shiny::tagList(

            shiny::tags$pre(
              paste0(
                "ETA ~ N(0, ",
                format(
                  eta_sd^2,
                  digits = 4
                ),
                ")\n\n",

                "Initial ETA SD = ",
                eta_sd,
                "\n",

                "Initial proportional SD = ",
                prop_sd,
                "\n",

                "Initial additive SD = ",
                add_sd,
                "\n\n",

                "Selection = lowest ",
                input$stage02_selection
              )
            ),

            shiny::p(
              class = "subtle",

              paste(
                "These SD values are optimizer starting",
                "values, not fixed final estimates."
              )
            )
          )
        })


      stage02_status <-
        shiny::reactiveVal(
          "READY — configure candidate structures and run Stage 02."
        )


      stage02_result <-
        shiny::reactiveVal(
          NULL
        )


      # ======================================================
      # Stage 03 — Parameter Uncertainty / Bootstrap
      # ======================================================

      stage03_result <-
        shiny::reactiveVal(
          NULL
        )


      stage03_status <-
        shiny::reactiveVal(
          paste(
            "READY — Stage 03 will use the latest",
            "selected Stage 02 FOCEI fit."
          )
        )


      # ======================================================
      # Stage 04 — Model Diagnostics: GOF / VPC
      # ======================================================

      stage04_result <-
        shiny::reactiveVal(
          NULL
        )


      stage04_status <-
        shiny::reactiveVal(
          paste(
            "READY — Stage 04 will evaluate the latest",
            "selected Stage 02 model."
          )
        )


      # ======================================================
      # Stage 05 — ETA / Shrinkage / AI Handoff
      # ======================================================

      stage05_result <-
        shiny::reactiveVal(
          NULL
        )


      stage05_status <-
        shiny::reactiveVal(
          paste(
            "READY — Stage 05 will use the latest selected",
            "Stage 02 fit and saved Stage 04 diagnostics."
          )
        )


      .cp_stage05_display_status <- function(
          x) {

        if (is.null(x)) {
          return(
            "NOT RUN"
          )
        }


        if (isTRUE(x$stale)) {
          return(
            "STALE — REVIEW REQUIRED"
          )
        }


        if (isTRUE(x$ai_pass)) {
          return(
            "DATA READY FOR ML ASSESSMENT"
          )
        }


        "ML READINESS REVIEW REQUIRED"
      }


      # ======================================================
      # Stage 06 — NPDE Qualification
      # ======================================================

      stage06_result <-
        shiny::reactiveVal(
          NULL
        )


      stage06_status <-
        shiny::reactiveVal(
          paste(
            "READY — Stage 06 will evaluate the latest",
            "selected Stage 02 model using NPDE."
          )
        )


      # ======================================================
      # Stage 08 — Qualification / ETA Export
      # ======================================================

      output$stage08_status <-
        shiny::renderText(
          stage08_status()
        )


      output$stage08_assessment <-
        shiny::renderUI({

          x <- stage08_result()

          if (is.null(x)) {
            return(NULL)
          }


          status <-
            toupper(
              x$qualification_status
            )


          if (isTRUE(x$stale)) {

            title <- "FINAL QUALIFICATION — STALE"
            css <- "status-review"

          } else if (
            identical(
              status,
              "QUALIFIED"
            )
          ) {

            title <- "FINAL CLASSICAL MODEL — QUALIFIED"
            css <- "status-pass"

          } else if (
            identical(
              status,
              "REVIEW REQUIRED"
            )
          ) {

            title <- "FINAL QUALIFICATION — REVIEW REQUIRED"
            css <- "status-review"

          } else if (
            identical(
              status,
              "INCOMPLETE"
            )
          ) {

            title <- "FINAL QUALIFICATION — INCOMPLETE"
            css <- "status-review"

          } else {

            title <- paste(
              "FINAL QUALIFICATION —",
              status
            )

            css <- "status-review"
          }


          shiny::div(
            class = "section-card",

            shiny::h3(
              class = css,
              title
            ),

            shiny::p(
              x$decision
            )
          )
        })


      .cp8_dt <- function(tab) {

        DT::datatable(
          tab,
          rownames = FALSE,
          options = list(
            paging = FALSE,
            searching = FALSE,
            info = FALSE,
            scrollX = TRUE
          ),
          class = "compact stripe hover"
        )
      }


      output$stage08_stage_summary <-
        DT::renderDT({

          x <- stage08_result()
          shiny::req(!is.null(x))

          .cp8_dt(
            x$stage_summary
          )
        })


      output$stage08_model_overview <-
        DT::renderDT({

          x <- stage08_result()
          shiny::req(!is.null(x))

          .cp8_dt(
            x$final_model_overview
          )
        })


      output$stage08_parameters <-
        DT::renderDT({

          x <- stage08_result()
          shiny::req(!is.null(x))

          tab <- x$parameters

          numeric_cols <- names(tab)[
            vapply(
              tab,
              is.numeric,
              logical(1)
            )
          ]

          for (nm in numeric_cols) {
            tab[[nm]] <- round(
              tab[[nm]],
              5
            )
          }

          .cp8_dt(tab)
        })


      output$stage08_fit_statistics <-
        DT::renderDT({

          x <- stage08_result()
          shiny::req(!is.null(x))

          tab <- x$fit_statistics

          if ("value" %in% names(tab)) {
            tab$value <- round(
              as.numeric(
                tab$value
              ),
              5
            )
          }

          .cp8_dt(tab)
        })


      output$stage08_eta_qc <-
        DT::renderDT({

          x <- stage08_result()
          shiny::req(!is.null(x))

          tab <- x$eta_qc

          if ("value" %in% names(tab)) {
            tab$value <- round(
              as.numeric(
                tab$value
              ),
              5
            )
          }

          .cp8_dt(tab)
        })


      output$stage08_eta_preview <-
        DT::renderDT({

          x <- stage08_result()
          shiny::req(!is.null(x))

          tab <- head(
            x$eta_export,
            10
          )

          tab$ETA_CL <- round(
            tab$ETA_CL,
            5
          )

          tab$ETA_VC <- round(
            tab$ETA_VC,
            5
          )

          .cp8_dt(tab)
        })


      output$stage08_decision <-
        shiny::renderUI({

          x <- stage08_result()

          if (is.null(x)) {
            return(NULL)
          }


          shiny::tagList(

            shiny::p(
              shiny::tags$b(
                "Qualification status: "
              ),
              x$qualification_status
            ),

            shiny::p(
              shiny::tags$b(
                "SCM forward candidates: "
              ),
              x$n_forward
            ),

            shiny::p(
              shiny::tags$b(
                "Scientific decision: "
              ),
              x$decision
            ),

            shiny::p(
              class = "subtle",
              paste(
                "The ETA export may be used for downstream",
                "analysis while retaining the qualification",
                "status and SCM provenance shown above."
              )
            )
          )
        })


      output$stage08_download_eta <-
        shiny::downloadHandler(

          filename = function() {

            paste0(
              .cp_slug(
                project_name_reactive()
              ),
              "_classical_subject_etas.csv"
            )
          },

          content = function(file) {

            x <- stage08_result()

            shiny::req(
              !is.null(x)
            )


            utils::write.csv(
              x$eta_export,
              file,
              row.names = FALSE
            )
          }
        )


      output$stage08_output_path <-
        shiny::renderText({

          x <- stage08_result()

          if (is.null(x)) {

            return(
              "No complete Stage 08 qualification package found."
            )
          }


          paste(
            paste0(
              "Qualification: ",
              x$qualification_status
            ),

            paste0(
              "Run directory: ",
              x$output_dir
            ),

            paste0(
              "ETA export: ",
              file.path(
                x$output_dir,
                "Exports",
                "stage08_subject_eta_export.csv"
              )
            ),

            sep = "\n"
          )
        })


      shiny::observeEvent(
        input$stage08_run,
        {

          project_name <-
            project_name_reactive()


          dataset_name <-
            dataset_name_reactive()


          shiny::validate(

            shiny::need(
              !is.null(project_name) &&
              length(project_name) &&
              nzchar(
                as.character(
                  project_name
                )
              ),
              "Open a working project first."
            )
          )


          stage08_status(
            "RUNNING — assembling qualification package."
          )


          tryCatch(
            {

              backend_path <- file.path(
                app_root,
                "R",
                "classical_stage08_backend.R"
              )


              shiny::validate(
                shiny::need(
                  file.exists(
                    backend_path
                  ),
                  "Stage 08 backend was not found."
                )
              )


              env <- new.env(
                parent = environment()
              )


              sys.source(
                backend_path,
                envir = env
              )


              result <-
                env$.cp_run_stage08(

                  app_root =
                    app_root,

                  project_name =
                    project_name,

                  dataset_name =
                    if (
                      is.null(dataset_name) ||
                      !length(dataset_name)
                    ) {
                      "Unknown dataset"
                    } else {
                      as.character(
                        dataset_name
                      )
                    }
                )


              result$stale <- FALSE
              result$restored <- FALSE


              stage08_result(
                result
              )


              stage08_status(
                paste0(
                  "COMPLETE — ",
                  result$qualification_status,
                  "\n",
                  basename(
                    result$output_dir
                  )
                )
              )


              shiny::showNotification(
                paste0(
                  "Stage 08 qualification package: ",
                  result$qualification_status
                ),
                type =
                  if (
                    identical(
                      result$qualification_status,
                      "QUALIFIED"
                    )
                  ) {
                    "message"
                  } else {
                    "warning"
                  },
                duration = 8
              )

            },
            error = function(e) {

              stage08_status(
                paste0(
                  "ERROR\n",
                  conditionMessage(e)
                )
              )


              shiny::showNotification(
                conditionMessage(e),
                type = "error",
                duration = NULL
              )
            }
          )
        }
      )


      # ======================================================
      # Stage 07 — Controlled SCM
      # ======================================================

      stage07_result <-
        shiny::reactiveVal(
          NULL
        )


      stage07_status <-
        shiny::reactiveVal(
          paste(
            "READY — Stage 07 will perform the validated",
            "14-term controlled CL/Vc covariate screen."
          )
        )


      # ======================================================
      # Stage 08 — Qualification / ETA Export
      # ======================================================

      stage08_result <-
        shiny::reactiveVal(
          NULL
        )


      stage08_status <-
        shiny::reactiveVal(
          paste(
            "READY — assemble the final Classical",
            "qualification and ETA export package."
          )
        )


      # ======================================================
      # Persistent Classical project state
      # ======================================================

      .cp_apply_restored_classical_state <- function(
          show_notification = FALSE) {

        raw_project <-
          project_name_reactive()

        project_name <-
          if (
            is.null(raw_project) ||
            !length(raw_project) ||
            is.na(raw_project[1])
          ) {
            ""
          } else {
            trimws(
              as.character(
                raw_project[1]
              )
            )
          }


        if (!nzchar(project_name)) {

          stage01(NULL)
          stage02_result(NULL)
          stage03_result(NULL)
          stage04_result(NULL)

          stage01_status(
            "No saved Stage 01 run loaded."
          )

          stage02_status(
            "READY — configure candidate structures and run Stage 02."
          )

          stage03_status(
            paste(
              "READY — Stage 03 will use the latest",
              "selected Stage 02 FOCEI fit."
            )
          )

          stage04_status(
            paste(
              "READY — Stage 04 will evaluate the latest",
              "selected Stage 02 model."
            )
          )

          return(
            invisible(NULL)
          )
        }


        restored <-
          .cp_restore_classical_project_state(
            app_root =
              app_root,
            project_name =
              project_name
          )


        stage01(
          restored$stage01
        )

        stage02_result(
          restored$stage02
        )

        stage03_result(
          restored$stage03
        )

        stage04_result(
          restored$stage04
        )

        stage05_result(
          restored$stage05
        )

        stage06_result(
          restored$stage06
        )

        stage07_result(
          restored$stage07
        )

        stage08_result(
          restored$stage08
        )


        if (!is.null(restored$stage01)) {

          stage01_status(
            paste0(
              "RESTORED — ",
              basename(
                restored$stage01$output_dir
              ),
              ". No refit required."
            )
          )

        } else {

          stage01_status(
            "No saved Stage 01 run found for this project."
          )
        }


        if (!is.null(restored$stage02)) {

          if (isTRUE(restored$stage02$stale)) {

            stage02_status(
              paste(
                "RESTORED — saved Stage 02 result exists but",
                "predates the latest Stage 01 run and is marked STALE."
              )
            )

          } else {

            stage02_status(
              paste0(
                "RESTORED — ",
                basename(
                  restored$stage02$output_dir
                ),
                ". No FOCEI rerun required."
              )
            )
          }

        } else {

          stage02_status(
            "READY — no saved Stage 02 run found."
          )
        }


        if (!is.null(restored$stage03)) {

          if (isTRUE(restored$stage03$stale)) {

            stage03_status(
              paste(
                "RESTORED — saved Stage 03 Bootstrap exists but",
                "predates the latest Stage 02 model and is marked STALE."
              )
            )

          } else {

            stage03_status(
              paste0(
                "RESTORED — ",
                basename(
                  restored$stage03$output_dir
                ),
                ". Existing Bootstrap results loaded; no rerun required."
              )
            )
          }

        } else {

          stage03_status(
            paste(
              "READY — no saved Stage 03 run found.",
              "Stage 03 will use the selected Stage 02 fit."
            )
          )
        }


        if (!is.null(restored$stage04)) {

          if (isTRUE(restored$stage04$stale)) {

            stage04_status(
              paste(
                "RESTORED — saved Stage 04 GOF/VPC exists but",
                "predates the latest Stage 02 model and is marked STALE."
              )
            )

          } else {

            stage04_status(
              paste0(
                "RESTORED — ",
                basename(
                  restored$stage04$output_dir
                ),
                ". Existing GOF/VPC results loaded; no rerun required."
              )
            )
          }


          if (
            !is.na(
              restored$stage04$n_vpc
            )
          ) {

            shiny::updateSelectInput(
              session,
              "stage04_n_vpc",
              selected =
                as.character(
                  restored$stage04$n_vpc
                )
            )
          }


          if (
            !is.na(
              restored$stage04$seed
            )
          ) {

            shiny::updateNumericInput(
              session,
              "stage04_seed",
              value =
                restored$stage04$seed
            )
          }

        } else {

          stage04_status(
            paste(
              "READY — no saved Stage 04 run found.",
              "GOF/VPC will use the selected Stage 02 model."
            )
          )
        }


        if (!is.null(restored$stage05)) {

          if (isTRUE(restored$stage05$stale)) {

            stage05_status(
              paste(
                "RESTORED — saved Stage 05 ETA / Shrinkage",
                "results exist but are older than the current",
                "upstream Classical results and are marked STALE."
              )
            )

          } else {

            stage05_status(
              paste0(
                "RESTORED — ",
                basename(
                  restored$stage05$output_dir
                ),
                " — ",
                .cp_stage05_display_status(
                  restored$stage05
                ),
                ". No recalculation required."
              )
            )
          }

        } else {

          stage05_status(
            paste(
              "READY — no saved Stage 05 run found.",
              "Run ETA / Shrinkage when ready."
            )
          )
        }


        if (!is.null(restored$stage06)) {

          if (isTRUE(restored$stage06$stale)) {

            stage06_status(
              paste(
                "RESTORED — saved Stage 06 NPDE qualification",
                "predates the latest Stage 02 model and is marked STALE."
              )
            )

          } else {

            stage06_status(
              paste0(
                "RESTORED — ",
                basename(
                  restored$stage06$output_dir
                ),
                " — ",
                restored$stage06$n_sim,
                " simulations — NPDE qualification ",
                restored$stage06$overall_status,
                ". No rerun required."
              )
            )
          }

        } else {

          stage06_status(
            paste(
              "READY — no qualification-eligible Stage 06 run found.",
              "A formal qualification run requires at least 200 simulations."
            )
          )
        }


        if (!is.null(restored$stage07)) {

          if (isTRUE(restored$stage07$stale)) {

            stage07_status(
              paste(
                "RESTORED — saved Stage 07 SCM",
                "predates the latest Stage 02 model and is marked STALE."
              )
            )

          } else {

            stage07_status(
              paste0(
                "RESTORED — ",
                basename(
                  restored$stage07$output_dir
                ),
                " — ",
                restored$stage07$n_candidates,
                " candidates — ",
                restored$stage07$n_forward,
                " forward candidate(s) — ",
                restored$stage07$overall_status,
                "."
              )
            )
          }

        } else {

          stage07_status(
            paste(
              "READY — no complete formal 14-candidate",
              "Stage 07 SCM run found."
            )
          )
        }


        if (!is.null(restored$stage08)) {

          if (isTRUE(restored$stage08$stale)) {

            stage08_status(
              paste(
                "RESTORED — saved Stage 08 qualification",
                "is STALE because an upstream Classical stage",
                "has been updated."
              )
            )

          } else {

            stage08_status(
              paste0(
                "RESTORED — ",
                basename(
                  restored$stage08$output_dir
                ),
                " — ",
                restored$stage08$qualification_status,
                "."
              )
            )
          }

        } else {

          stage08_status(
            paste(
              "READY — no complete current Stage 08",
              "qualification package found."
            )
          )
        }


        if (isTRUE(show_notification)) {

          n_restored <-
            sum(
              !vapply(
                restored,
                is.null,
                logical(1)
              )
            )

          shiny::showNotification(
            paste0(
              "Restored ",
              n_restored,
              " saved Classical stage",
              ifelse(
                n_restored == 1,
                "",
                "s"
              ),
              " for project ",
              project_name,
              "."
            ),
            type = "message",
            duration = 6
          )
        }


        invisible(
          restored
        )
      }


      .cp_progress_pass_value <- function(x) {

        if (is.null(x)) {
          return(NA)
        }

        candidate_names <- c(
          "overall_pass",
          "pass",
          "base_suitable",
          "suitable_for_next_stage"
        )

        for (nm in candidate_names) {

          value <- x[[nm]]

          if (
            !is.null(value) &&
            length(value) == 1 &&
            !is.na(value)
          ) {
            return(
              isTRUE(value)
            )
          }
        }

        NA
      }


      .cp_progress_status <- function(
          x,
          kind = "complete") {

        if (is.null(x)) {
          return("NOT RUN")
        }

        if (
          !is.null(x$stale) &&
          isTRUE(x$stale)
        ) {
          return("STALE")
        }

        if (identical(kind, "assessment")) {

          value <-
            .cp_progress_pass_value(
              x
            )

          if (isTRUE(value)) {
            return("PASS")
          }

          if (identical(value, FALSE)) {
            return("REVIEW")
          }
        }

        "COMPLETE"
      }


      output$classical_saved_progress <-
        shiny::renderUI({

          stages <- data.frame(

            number = sprintf(
              "%02d",
              1:8
            ),

            name = c(
              "Base Model",
              "IIV / RUV / FOCEI",
              "Parameter Uncertainty / Bootstrap",
              "Model Diagnostics — GOF / VPC",
              "ETA / Shrinkage",
              "NPDE",
              "SCM",
              "Qualification / ETA Export"
            ),

            status = c(
              .cp_progress_status(
                stage01(),
                "complete"
              ),

              .cp_progress_status(
                stage02_result(),
                "complete"
              ),

              .cp_progress_status(
                stage03_result(),
                "assessment"
              ),

              .cp_progress_status(
                stage04_result(),
                "assessment"
              ),

              if (
                is.null(
                  stage05_result()
                )
              ) {
                "NOT RUN"

              } else if (
                isTRUE(
                  stage05_result()$stale
                )
              ) {
                "REVIEW"

              } else if (
                isTRUE(
                  stage05_result()$ai_pass
                )
              ) {
                "PASS"

              } else {
                "REVIEW"
              },

              if (
                is.null(
                  stage06_result()
                )
              ) {
                "NOT RUN"

              } else if (
                isTRUE(
                  stage06_result()$stale
                )
              ) {
                "REVIEW"

              } else if (
                stage06_result()$n_sim < 200
              ) {
                "DEVELOPMENT"

              } else if (
                isTRUE(
                  stage06_result()$overall_pass
                )
              ) {
                "PASS"

              } else {
                "REVIEW"
              },

              if (
                is.null(
                  stage07_result()
                )
              ) {
                "NOT RUN"

              } else if (
                isTRUE(
                  stage07_result()$stale
                )
              ) {
                "REVIEW"

              } else if (
                !isTRUE(
                  stage07_result()$formal_full_screen
                )
              ) {
                "DEVELOPMENT"

              } else if (
                identical(
                  toupper(
                    stage07_result()$overall_status
                  ),
                  "PASS"
                )
              ) {
                "PASS"

              } else {
                "REVIEW"
              },

              if (
                is.null(
                  stage08_result()
                )
              ) {
                "NOT RUN"

              } else if (
                isTRUE(
                  stage08_result()$stale
                )
              ) {
                "REVIEW"

              } else if (
                identical(
                  toupper(
                    stage08_result()$qualification_status
                  ),
                  "QUALIFIED"
                )
              ) {
                "PASS"

              } else {
                "REVIEW"
              }
            ),

            stringsAsFactors = FALSE
          )


          stage_titles <- c(
            "01 Base Model",
            "02 IIV / RUV / FOCEI",
            "03 Parameter Uncertainty / Bootstrap",
            "04 Model Diagnostics — GOF / VPC",
            "05 ETA / Shrinkage",
            "06 NPDE",
            "07 SCM",
            "08 Qualification / ETA Export"
          )


          active_title <-
            input$classical_stage_tabs


          cards <- lapply(
            seq_len(
              nrow(stages)
            ),
            function(i) {

              status <-
                stages$status[i]


              status_class <-
                if (
                  status %in%
                  c(
                    "PASS",
                    "COMPLETE"
                  )
                ) {
                  "complete"
                } else if (
                  identical(
                    status,
                    "REVIEW"
                  )
                ) {
                  "review"
                } else if (
                  identical(
                    status,
                    "STALE"
                  )
                ) {
                  "stale"
                } else {
                  "not-run"
                }


              active_class <-
                if (
                  !is.null(active_title) &&
                  identical(
                    active_title,
                    stage_titles[i]
                  )
                ) {
                  " classical-progress-active"
                } else {
                  ""
                }


              shiny::actionLink(
                inputId =
                  session$ns(
                    paste0(
                      "classical_nav_",
                      i
                    )
                  ),

                label =
                  shiny::tagList(

                    shiny::div(
                      class =
                        "classical-progress-number",
                      stages$number[i]
                    ),

                    shiny::div(
                      class =
                        "classical-progress-name",
                      stages$name[i]
                    ),

                    shiny::span(
                      class =
                        "classical-progress-status",
                      status
                    )
                  ),

                class =
                  paste0(
                    "classical-progress-card ",
                    "classical-progress-",
                    status_class,
                    active_class
                  )
              )
            }
          )


          shiny::div(
            class =
              "classical-progress-grid",
            cards
          )
        })


      # Workflow cards are the Classical stage navigator.
      local({

        stage_titles <- c(
          "01 Base Model",
          "02 IIV / RUV / FOCEI",
          "03 Parameter Uncertainty / Bootstrap",
          "04 Model Diagnostics — GOF / VPC",
          "05 ETA / Shrinkage",
          "06 NPDE",
          "07 SCM",
          "08 Qualification / ETA Export"
        )


        for (
          i in seq_along(
            stage_titles
          )
        ) {

          local({

            ii <- i


            shiny::observeEvent(
              input[[
                paste0(
                  "classical_nav_",
                  ii
                )
              ]],
              {

                shiny::updateTabsetPanel(
                  session,
                  "classical_stage_tabs",
                  selected =
                    stage_titles[ii]
                )
              },
              ignoreInit = TRUE
            )
          })
        }
      })


      classical_project_key <-
        shiny::debounce(
          shiny::reactive(
            project_name_reactive()
          ),
          300
        )


      shiny::observeEvent(
        classical_project_key(),
        {

          .cp_apply_restored_classical_state(
            show_notification =
              FALSE
          )
        },
        ignoreInit = FALSE
      )


      shiny::observeEvent(
        input$classical_reload,
        {

          .cp_apply_restored_classical_state(
            show_notification =
              TRUE
          )
        },
        ignoreInit = TRUE
      )


      # ======================================================
      # Stage 05 — ETA / Shrinkage / AI Handoff
      # ======================================================

      output$stage05_selected_input <-
        shiny::renderUI({

          project_name <-
            project_name_reactive()


          selected <-
            .cp_stage03_latest_selected_model(
              app_root,
              project_name
            )


          if (
            is.null(selected) ||
            !nrow(selected)
          ) {

            return(
              shiny::p(
                class = "status-review",
                paste(
                  "No completed Stage 02 selected model found.",
                  "Complete Stage 02 first."
                )
              )
            )
          }


          shiny::tagList(

            shiny::h4(
              selected$candidate_id[1]
            ),

            shiny::p(
              shiny::tags$b("IIV: "),
              selected$iiv_structure[1]
            ),

            shiny::p(
              shiny::tags$b("RUV: "),
              selected$residual_error[1]
            ),

            shiny::p(
              shiny::tags$b("BIC: "),
              round(
                selected$BIC[1],
                3
              )
            ),

            shiny::p(
              class = "subtle",
              paste0(
                "Source: ",
                selected$stage02_run_dir[1]
              )
            )
          )
        })


      output$stage05_status <-
        shiny::renderText(
          stage05_status()
        )


      output$stage05_assessment <-
        shiny::renderUI({

          x <- stage05_result()

          if (is.null(x)) {
            return(NULL)
          }


          if (isTRUE(x$stale)) {

            overall <-
              "STALE — REVIEW REQUIRED"

            css_class <-
              "status-review"

          } else {

            overall <-
              .cp_stage05_display_status(
                x
              )

            css_class <-
              if (
                isTRUE(x$ai_pass)
              ) {
                "status-pass"
              } else {
                "status-review"
              }
          }


          shiny::div(
            class = "section-card",

            shiny::h4(
              "Stage 05 Assessment"
            ),

            shiny::h3(
              class = css_class,
              overall
            ),

            shiny::p(
              class = "subtle",
              paste(
                "The Stage 05 assessment determines whether",
                "the subject-level ETA dataset is suitable for",
                "the downstream ML covariate assessment workflow."
              )
            )
          )
        })


      output$stage05_eta_summary <-
        DT::renderDT({

          x <- stage05_result()

          shiny::req(
            !is.null(x)
          )


          tab <- x$eta_summary


          numeric_columns <-
            intersect(
              c(
                "mean",
                "sd",
                "min",
                "q025",
                "median",
                "q975",
                "max"
              ),
              names(tab)
            )


          for (nm in numeric_columns) {
            tab[[nm]] <-
              round(
                tab[[nm]],
                4
              )
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage05_shrinkage <-
        DT::renderDT({

          x <- stage05_result()

          shiny::req(
            !is.null(x)
          )


          tab <- x$shrinkage


          numeric_columns <-
            intersect(
              c(
                "omega_variance",
                "omega_sd",
                "ebe_variance",
                "ebe_sd",
                "shrink_sd_percent",
                "shrink_variance_percent"
              ),
              names(tab)
            )


          for (nm in numeric_columns) {
            tab[[nm]] <-
              round(
                tab[[nm]],
                2
              )
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage05_eta_correlation <-
        DT::renderDT({

          x <- stage05_result()

          shiny::req(
            !is.null(x)
          )


          tab <- x$eta_correlation


          numeric_columns <-
            names(tab)[
              vapply(
                tab,
                is.numeric,
                logical(1)
              )
            ]


          for (nm in numeric_columns) {
            tab[[nm]] <-
              round(
                tab[[nm]],
                3
              )
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage05_covariate_consistency <-
        DT::renderDT({

          x <- stage05_result()

          shiny::req(
            !is.null(x)
          )


          DT::datatable(
            x$covariate_consistency,
            rownames = FALSE,
            options = list(
              pageLength = 20,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage05_readiness <-
        DT::renderDT({

          x <- stage05_result()

          shiny::req(
            !is.null(x)
          )


          tab <-
            x$readiness


          if (
            "check" %in%
            names(tab)
          ) {

            tab$check[
              grepl(
                "Overall AI handoff",
                tab$check,
                ignore.case = TRUE
              )
            ] <-
              "Overall ML readiness"
          }


          if (
            "value" %in%
            names(tab)
          ) {

            tab$value[
              tab$value ==
                "READY FOR AI"
            ] <-
              "DATA READY FOR ML ASSESSMENT"
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage05_ai_dataset_summary <-
        shiny::renderUI({

          x <- stage05_result()

          if (is.null(x)) {
            return(NULL)
          }


          dat <- x$ai_dataset


          eta_targets <-
            grep(
              "^ETA_",
              names(dat),
              value = TRUE
            )


          covariates <-
            setdiff(
              names(dat),
              c(
                "ID",
                eta_targets
              )
            )


          shiny::tagList(

            shiny::p(
              shiny::tags$b("Subjects: "),
              nrow(dat)
            ),

            shiny::p(
              shiny::tags$b("ETA targets: "),
              length(eta_targets)
            ),

            shiny::p(
              shiny::tags$b("Candidate covariates: "),
              length(covariates)
            ),

            shiny::p(
              shiny::tags$b("Total columns: "),
              ncol(dat)
            ),

            shiny::p(
              shiny::tags$b("Export file: "),
              basename(
                x$ai_dataset_path
              )
            )
          )
        })


      output$stage05_continue_ml <-
        shiny::renderUI({

          x <- stage05_result()


          if (
            is.null(x)
          ) {

            return(
              shiny::p(
                class = "subtle",
                "Complete Stage 05 before continuing."
              )
            )
          }


          if (
            isTRUE(x$stale) ||
            !isTRUE(x$ai_pass)
          ) {

            return(
              shiny::p(
                class = "status-review",
                paste(
                  "ML readiness review is required before",
                  "continuing to AI Integration."
                )
              )
            )
          }


          shiny::tagList(

            shiny::p(
              class = "subtle",
              paste(
                "The Stage 05 subject-level ML dataset is ready",
                "for XGBoost, SHAP, and SGNN assessment."
              )
            ),

            shiny::tags$button(
              type = "button",
              class = "btn btn-primary",
              onclick = paste0(
                "var el = document.querySelector(",
                "'#workspace a[data-value=\"3 AI Integration\"]');",
                "if (el) { el.click(); }"
              ),
              "Continue to AI Integration"
            )
          )
        })


      .cp_stage05_saved_image <- function(
          filename) {

        shiny::renderImage({

          x <- stage05_result()

          shiny::req(
            !is.null(x)
          )


          path <- file.path(
            x$output_dir,
            "Figures",
            filename
          )


          shiny::req(
            file.exists(path)
          )


          list(
            src =
              normalizePath(
                path,
                winslash = "/",
                mustWork = TRUE
              ),

            contentType =
              "image/png",

            width =
              400,

            alt =
              filename
          )

        }, deleteFile = FALSE)
      }


      output$stage05_eta_cl_plot <-
        .cp_stage05_saved_image(
          "stage05_eta_cl_distribution.png"
        )


      output$stage05_eta_vc_plot <-
        .cp_stage05_saved_image(
          "stage05_eta_vc_distribution.png"
        )


      output$stage05_eta_pair_plot <-
        .cp_stage05_saved_image(
          "stage05_eta_pair_plot.png"
        )


      output$stage05_output_path <-
        shiny::renderText({

          x <- stage05_result()


          if (is.null(x)) {

            return(
              "No saved Stage 05 run found for this project."
            )
          }


          worker_log <-
            if (
              !is.null(x$worker_log) &&
              length(x$worker_log) &&
              !is.na(x$worker_log)
            ) {
              x$worker_log
            } else {
              "No worker log recorded."
            }


          paste(

            paste0(
              "Status: ",
              x$overall_status
            ),

            paste0(
              "AI dataset: ",
              x$ai_dataset_path
            ),

            paste0(
              "Run directory: ",
              x$output_dir
            ),

            paste0(
              "Worker log: ",
              worker_log
            ),

            sep = "\n"
          )
        })


      shiny::observeEvent(
        input$stage05_run,
        {

          project_name <-
            project_name_reactive()


          dataset_name <-
            dataset_name_reactive()


          selected <-
            .cp_stage03_latest_selected_model(
              app_root,
              project_name
            )


          shiny::validate(

            shiny::need(
              !is.null(project_name) &&
              length(project_name) &&
              nzchar(
                as.character(
                  project_name
                )
              ),
              "Enter or open a working project first."
            ),

            shiny::need(
              !is.null(selected) &&
              nrow(selected) > 0,
              "Complete Stage 02 before running Stage 05."
            ),

            shiny::need(
              !is.null(stage04_result()),
              "Complete or restore Stage 04 before running Stage 05."
            )
          )


          stage05_result(
            NULL
          )


          stage05_status(
            paste(
              "RUNNING — extracting subject-level ETAs,",
              "assessing shrinkage, and preparing the AI dataset",
              "in an isolated R worker."
            )
          )


          tryCatch(
            {

              result <-
                shiny::withProgress(

                  message =
                    "Running Stage 05 ETA / Shrinkage",

                  detail =
                    "Preparing AI handoff dataset",

                  value = 0,
                  {

                    shiny::incProgress(
                      0.2,
                      detail =
                        "Loading selected Stage 02 fit"
                    )


                    result <-
                      .cp_run_stage05_isolated(

                        app_root =
                          app_root,

                        project_name =
                          project_name,

                        dataset_name =
                          if (
                            is.null(dataset_name) ||
                            !length(dataset_name)
                          ) {
                            "Unknown dataset"
                          } else {
                            as.character(
                              dataset_name
                            )
                          },

                        shrinkage_caution =
                          20,

                        shrinkage_review =
                          30
                      )


                    shiny::incProgress(
                      0.8,
                      detail =
                        "Stage 05 artifacts saved"
                    )


                    result
                  }
                )


              stage05_result(
                result
              )


              stage05_status(
                paste0(
                  "COMPLETE — ",
                  .cp_stage05_display_status(
                    result
                  ),
                  "\n",
                  basename(
                    result$output_dir
                  )
                )
              )


              shiny::showNotification(
                paste0(
                  "Stage 05 complete: ",
                  .cp_stage05_display_status(
                    result
                  )
                ),
                type =
                  if (
                    isTRUE(
                      result$ai_pass
                    )
                  ) {
                    "message"
                  } else {
                    "warning"
                  },
                duration = 7
              )

            },
            error = function(e) {

              stage05_status(
                paste0(
                  "ERROR\n",
                  conditionMessage(e)
                )
              )


              shiny::showNotification(
                conditionMessage(e),
                type = "error",
                duration = NULL
              )
            }
          )
        }
      )


      # ======================================================
      # Stage 06 — NPDE Qualification
      # ======================================================

      # ======================================================
      # Stage 07 — Controlled SCM
      # ======================================================

      output$stage07_selected_model <-
        shiny::renderUI({

          project_name <-
            project_name_reactive()


          selected <-
            .cp_stage03_latest_selected_model(
              app_root,
              project_name
            )


          if (
            is.null(selected) ||
            !nrow(selected)
          ) {

            return(
              shiny::p(
                class = "status-review",
                "Complete Stage 02 before running SCM."
              )
            )
          }


          shiny::tagList(

            shiny::h4(
              selected$candidate_id[1]
            ),

            shiny::p(
              shiny::tags$b("IIV: "),
              selected$iiv_structure[1]
            ),

            shiny::p(
              shiny::tags$b("Residual error: "),
              selected$residual_error[1]
            ),

            shiny::p(
              shiny::tags$b("SCM parameters: "),
              "CL and Vc"
            ),

            shiny::p(
              shiny::tags$b("Formal candidate panel: "),
              "14 relationships"
            )
          )
        })


      output$stage07_mode_controls <-
        shiny::renderUI({

          mode <-
            input$stage07_mode


          if (
            is.null(mode) ||
            identical(
              mode,
              "formal"
            )
          ) {

            return(
              shiny::div(

                class = "section-card",

                shiny::h5(
                  "Validated Formal SCM Settings"
                ),

                shiny::p(
                  shiny::tags$b(
                    "Forward inclusion p-value: "
                  ),
                  "0.05"
                ),

                shiny::p(
                  shiny::tags$b(
                    "Delta OBJF cutoff: "
                  ),
                  "3.841"
                ),

                shiny::p(
                  shiny::tags$b(
                    "Absolute theta limit: "
                  ),
                  "3"
                ),

                shiny::p(
                  shiny::tags$b(
                    "Parameters tested: "
                  ),
                  "CL and Vc"
                ),

                shiny::p(
                  shiny::tags$b(
                    "Candidate relationships: "
                  ),
                  "14"
                ),

                shiny::p(
                  class = "subtle",
                  paste(
                    "Formal settings are locked to the",
                    "validated Stage 07 controlled-screen procedure."
                  )
                )
              )
            )
          }


          candidate_choices <- c(
            "AGE → CL" = "AGE_on_cl",
            "SEX_MALE → CL" = "SEX_MALE_on_cl",
            "WT → CL" = "WT_on_cl",
            "CRCL → CL" = "CRCL_on_cl",
            "ECOG1 → CL" = "ECOG1_on_cl",
            "ALB → CL" = "ALB_on_cl",
            "HGB → CL" = "HGB_on_cl",

            "AGE → Vc" = "AGE_on_vc",
            "SEX_MALE → Vc" = "SEX_MALE_on_vc",
            "WT → Vc" = "WT_on_vc",
            "CRCL → Vc" = "CRCL_on_vc",
            "ECOG1 → Vc" = "ECOG1_on_vc",
            "ALB → Vc" = "ALB_on_vc",
            "HGB → Vc" = "HGB_on_vc"
          )


          shiny::div(

            shiny::p(
              class = "status-review",
              paste(
                "Exploratory runs do not receive a formal",
                "Stage 07 PASS or REVIEW qualification."
              )
            ),

            shiny::numericInput(
              session$ns(
                "stage07_forward_p"
              ),
              "Forward inclusion p-value",
              value = 0.05,
              min = 0.001,
              max = 0.20,
              step = 0.001
            ),

            shiny::numericInput(
              session$ns(
                "stage07_theta_limit"
              ),
              "Absolute covariate theta limit",
              value = 3,
              min = 0.5,
              max = 10,
              step = 0.5
            ),

            shiny::checkboxGroupInput(
              session$ns(
                "stage07_candidate_ids"
              ),
              "Candidate relationships",
              choices =
                candidate_choices,
              selected =
                unname(
                  candidate_choices
                )
            )
          )
        })


      output$stage07_status <-
        shiny::renderText(
          stage07_status()
        )


      output$stage07_assessment <-
        shiny::renderUI({

          x <- stage07_result()

          if (is.null(x)) {
            return(NULL)
          }


          if (isTRUE(x$stale)) {

            title <-
              "SCM RESULT — STALE"

            css_class <-
              "status-review"

            detail <-
              paste(
                "This SCM run predates the current",
                "selected Stage 02 model."
              )

          } else if (!isTRUE(x$formal_full_screen)) {

            title <-
              "SCM DEVELOPMENT RUN"

            css_class <-
              "status-review"

            detail <-
              paste(
                "This was not the complete validated",
                "14-candidate controlled screen."
              )

          } else if (
            identical(
              toupper(
                x$overall_status
              ),
              "PASS"
            )
          ) {

            title <-
              "SCM — PASS"

            css_class <-
              "status-pass"

            detail <-
              paste(
                "No candidate met the complete controlled",
                "forward-inclusion rule.",
                "The selected Stage 02 model is retained."
              )

          } else {

            title <-
              "SCM — REVIEW"

            css_class <-
              "status-review"

            detail <-
              paste0(
                x$n_forward,
                " forward candidate(s) met the controlled ",
                "screening rule. No covariate has been ",
                "automatically retained."
              )
          }


          shiny::div(
            class = "section-card",

            shiny::h4(
              "SCM Assessment"
            ),

            shiny::h3(
              class = css_class,
              title
            ),

            shiny::p(
              detail
            ),

            shiny::p(
              class = "subtle",
              paste(
                "A REVIEW result indicates scientific",
                "follow-up is required; it does not indicate",
                "a software or estimation failure."
              )
            )
          )
        })


      output$stage07_base_stability <-
        DT::renderDT({

          x <- stage07_result()

          shiny::req(
            !is.null(x)
          )


          tab <- x$base_stability

          if (
            "value" %in%
            names(tab)
          ) {

            tab$value <-
              round(
                as.numeric(
                  tab$value
                ),
                4
              )
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage07_summary <-
        DT::renderDT({

          x <- stage07_result()

          shiny::req(
            !is.null(x)
          )


          DT::datatable(
            x$summary,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage07_all_results <-
        DT::renderDT({

          x <- stage07_result()

          shiny::req(
            !is.null(x)
          )


          keep <- intersect(
            c(
              "candidate_id",
              "fit_success",
              "fit_valid",
              "delta_objf",
              "p_value",
              "theta_cov",
              "candidate_AIC",
              "aic_sanity_pass",
              "passes_forward_rule"
            ),
            names(
              x$all_results
            )
          )


          tab <- x$all_results[
            ,
            keep,
            drop = FALSE
          ]


          numeric_cols <- intersect(
            c(
              "delta_objf",
              "p_value",
              "theta_cov",
              "candidate_AIC"
            ),
            names(tab)
          )


          for (nm in numeric_cols) {

            tab[[nm]] <-
              round(
                as.numeric(
                  tab[[nm]]
                ),
                4
              )
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              pageLength = 14,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage07_forward_message <-
        shiny::renderUI({

          x <- stage07_result()

          if (is.null(x)) {
            return(NULL)
          }


          if (x$n_forward == 0L) {

            shiny::p(
              class = "status-pass",
              paste(
                "No forward candidate passed all",
                "controlled inclusion criteria."
              )
            )

          } else {

            shiny::p(
              class = "status-review",
              paste0(
                x$n_forward,
                " forward candidate(s) require scientist review."
              )
            )
          }
        })


      output$stage07_forward_candidates <-
        DT::renderDT({

          x <- stage07_result()

          shiny::req(
            !is.null(x)
          )


          tab <- x$forward_candidates


          keep <- intersect(
            c(
              "candidate_id",
              "parameter",
              "covariate",
              "delta_objf",
              "p_value",
              "theta_cov",
              "candidate_AIC",
              "aic_sanity_pass"
            ),
            names(tab)
          )


          tab <- tab[
            ,
            keep,
            drop = FALSE
          ]


          numeric_cols <- intersect(
            c(
              "delta_objf",
              "p_value",
              "theta_cov",
              "candidate_AIC"
            ),
            names(tab)
          )


          for (nm in numeric_cols) {

            tab[[nm]] <-
              round(
                as.numeric(
                  tab[[nm]]
                ),
                4
              )
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage07_provenance <-
        shiny::renderUI({

          x <- stage07_result()

          if (is.null(x)) {
            return(NULL)
          }


          shiny::tagList(

            shiny::p(
              shiny::tags$b(
                "Selected Stage 02 model: "
              ),
              x$selected_candidate
            ),

            shiny::p(
              shiny::tags$b(
                "Stage 02 source run: "
              ),
              basename(
                x$stage02_run
              )
            ),

            shiny::p(
              shiny::tags$b(
                "Candidates tested: "
              ),
              x$n_candidates
            ),

            shiny::p(
              shiny::tags$b(
                "Successful fits: "
              ),
              x$n_success
            ),

            shiny::p(
              shiny::tags$b(
                "Valid fits: "
              ),
              x$n_valid
            ),

            shiny::p(
              shiny::tags$b(
                "Forward candidates: "
              ),
              x$n_forward
            ),

            shiny::p(
              shiny::tags$b(
                "Decision: "
              ),
              x$decision
            ),

            shiny::p(
              class = "subtle",
              paste(
                "Forward candidates are screening findings.",
                "They are not automatically incorporated into",
                "the final Classical model."
              )
            )
          )
        })


      output$stage07_output_path <-
        shiny::renderText({

          x <- stage07_result()

          if (is.null(x)) {

            return(
              paste(
                "No complete formal Stage 07",
                "SCM run found for this project."
              )
            )
          }


          worker_log <-
            if (
              !is.null(x$worker_log) &&
              length(x$worker_log) &&
              !is.na(x$worker_log)
            ) {
              x$worker_log
            } else {
              "No worker log recorded for this restored run."
            }


          paste(
            paste0(
              "SCM status: ",
              x$overall_status
            ),
            paste0(
              "Forward candidates: ",
              x$n_forward
            ),
            paste0(
              "Run directory: ",
              x$output_dir
            ),
            paste0(
              "Worker log: ",
              worker_log
            ),
            sep = "\n"
          )
        })


      shiny::observeEvent(
        input$stage07_run,
        {

          project_name <-
            project_name_reactive()


          dataset_name <-
            dataset_name_reactive()


          mode <-
            if (
              is.null(
                input$stage07_mode
              )
            ) {
              "formal"
            } else {
              as.character(
                input$stage07_mode
              )
            }


          if (
            identical(
              mode,
              "formal"
            )
          ) {

            forward_p <- 0.05
            theta_limit <- 3
            candidate_ids <- NULL

          } else {

            forward_p <-
              as.numeric(
                input$stage07_forward_p
              )

            theta_limit <-
              as.numeric(
                input$stage07_theta_limit
              )

            candidate_ids <-
              as.character(
                input$stage07_candidate_ids
              )
          }


          shiny::validate(

            shiny::need(
              !is.null(project_name) &&
              length(project_name) &&
              nzchar(
                as.character(
                  project_name
                )
              ),
              "Enter or open a working project first."
            ),

            shiny::need(
              is.finite(forward_p) &&
              forward_p > 0 &&
              forward_p < 1,
              "Enter a valid forward p-value."
            ),

            shiny::need(
              is.finite(theta_limit) &&
              theta_limit > 0,
              "Enter a valid theta limit."
            ),

            shiny::need(
              identical(
                mode,
                "formal"
              ) ||
              length(
                candidate_ids
              ) > 0,
              paste(
                "Select at least one candidate relationship",
                "for an exploratory SCM run."
              )
            )
          )


          stage07_result(
            NULL
          )


          stage07_status(
            if (
              identical(
                mode,
                "formal"
              )
            ) {
              paste(
                "RUNNING — validated formal 14-candidate SCM.",
                "This may take several minutes."
              )
            } else {
              paste0(
                "RUNNING — exploratory SCM — ",
                length(candidate_ids),
                " candidate(s)."
              )
            }
          )


          tryCatch(
            {

              result <-
                shiny::withProgress(

                  message =
                    "Running Stage 07 SCM",

                  detail =
                    "Launching isolated FOCEI worker",

                  value = 0.1,
                  {

                    result <-
                      .cp_run_stage07_isolated(

                        app_root =
                          app_root,

                        project_name =
                          project_name,

                        dataset_name =
                          if (
                            is.null(dataset_name) ||
                            !length(dataset_name)
                          ) {
                            "Unknown dataset"
                          } else {
                            as.character(
                              dataset_name
                            )
                          },

                        forward_p =
                          forward_p,

                        theta_limit =
                          theta_limit,

                        candidate_ids =
                          candidate_ids
                      )


                    shiny::incProgress(
                      0.9,
                      detail =
                        "SCM artifacts saved"
                    )


                    result
                  }
                )


              result$stale <- FALSE
              result$restored <- FALSE


              stage07_result(
                result
              )


              stage07_status(
                paste0(
                  "COMPLETE — ",
                  result$n_candidates,
                  " candidates — ",
                  result$n_forward,
                  " forward candidate(s) — ",
                  result$overall_status,
                  "\n",
                  basename(
                    result$output_dir
                  )
                )
              )


              shiny::showNotification(
                paste0(
                  "Stage 07 SCM complete: ",
                  result$overall_status,
                  ". Forward candidates: ",
                  result$n_forward,
                  "."
                ),
                type =
                  if (
                    identical(
                      result$overall_status,
                      "REVIEW"
                    )
                  ) {
                    "warning"
                  } else {
                    "message"
                  },
                duration = 8
              )

            },
            error = function(e) {

              stage07_status(
                paste0(
                  "ERROR\n",
                  conditionMessage(e)
                )
              )


              shiny::showNotification(
                conditionMessage(e),
                type = "error",
                duration = NULL
              )
            }
          )
        }
      )


      output$stage06_selected_input <-
        shiny::renderUI({

          project_name <-
            project_name_reactive()


          selected <-
            .cp_stage03_latest_selected_model(
              app_root,
              project_name
            )


          if (
            is.null(selected) ||
            !nrow(selected)
          ) {

            return(
              shiny::p(
                class = "status-review",
                "Complete Stage 02 before running NPDE."
              )
            )
          }


          shiny::tagList(

            shiny::h4(
              selected$candidate_id[1]
            ),

            shiny::p(
              shiny::tags$b("IIV: "),
              selected$iiv_structure[1]
            ),

            shiny::p(
              shiny::tags$b("RUV: "),
              selected$residual_error[1]
            ),

            shiny::p(
              shiny::tags$b("BIC: "),
              round(
                selected$BIC[1],
                3
              )
            ),

            shiny::p(
              class = "subtle",
              paste0(
                "Source: ",
                selected$stage02_run_dir[1]
              )
            )
          )
        })


      output$stage06_status <-
        shiny::renderText(
          stage06_status()
        )


      output$stage06_assessment <-
        shiny::renderUI({

          x <- stage06_result()

          if (is.null(x)) {
            return(NULL)
          }


          qualification_run <-
            isTRUE(
              as.integer(
                x$n_sim
              ) >= 200L
            )


          if (isTRUE(x$stale)) {

            title <-
              "NPDE Qualification — STALE"

            css_class <-
              "status-review"

            detail <-
              paste(
                "The saved NPDE result predates the latest",
                "selected Stage 02 model."
              )

          } else if (!qualification_run) {

            title <-
              "DEVELOPMENT RUN — NOT FORMAL QUALIFICATION"

            css_class <-
              "status-review"

            detail <-
              paste0(
                x$n_sim,
                " simulations were used. Formal Stage 06 ",
                "qualification requires at least 200 simulations."
              )

          } else if (isTRUE(x$overall_pass)) {

            title <-
              "NPDE QUALIFICATION — PASS"

            css_class <-
              "status-pass"

            detail <-
              paste(
                "All project-specific primary NPDE review",
                "criteria were satisfied."
              )

          } else {

            title <-
              "NPDE QUALIFICATION — REVIEW"

            css_class <-
              "status-review"

            detail <-
              paste(
                "One or more project-specific primary NPDE",
                "review criteria require scientist assessment."
              )
          }


          shiny::div(
            class = "section-card",

            shiny::h4(
              "NPDE Qualification Assessment"
            ),

            shiny::h3(
              class = css_class,
              title
            ),

            shiny::p(
              detail
            ),

            shiny::p(
              class = "subtle",
              paste(
                "Diagnostic thresholds shown here are",
                "project-specific interpretation rules and",
                "are not presented as universal regulatory criteria."
              )
            )
          )
        })


      output$stage06_npde_summary <-
        DT::renderDT({

          x <- stage06_result()

          shiny::req(
            !is.null(x)
          )


          tab <- x$npde_summary


          numeric_cols <-
            names(tab)[
              vapply(
                tab,
                is.numeric,
                logical(1)
              )
            ]


          for (nm in numeric_cols) {

            tab[[nm]] <-
              round(
                tab[[nm]],
                4
              )
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage06_flags <-
        DT::renderDT({

          x <- stage06_result()

          shiny::req(
            !is.null(x)
          )


          tab <- x$flags


          if (
            "flag_for_review" %in%
            names(tab)
          ) {

            values <-
              tab$flag_for_review

            if (!is.logical(values)) {

              values <-
                toupper(
                  as.character(
                    values
                  )
                ) %in%
                c(
                  "TRUE",
                  "T",
                  "1"
                )
            }

            tab$status <-
              ifelse(
                values,
                "REVIEW",
                "PASS"
              )
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage06_trends <-
        DT::renderDT({

          x <- stage06_result()

          shiny::req(
            !is.null(x)
          )


          tab <- x$trend_summary


          numeric_cols <-
            names(tab)[
              vapply(
                tab,
                is.numeric,
                logical(1)
              )
            ]


          for (nm in numeric_cols) {

            tab[[nm]] <-
              round(
                tab[[nm]],
                4
              )
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE
            ),
            class = "compact stripe hover"
          )
        })


      output$stage06_provenance <-
        shiny::renderUI({

          x <- stage06_result()

          if (is.null(x)) {
            return(NULL)
          }


          sim <-
            x$simulation_summary


          n_rows <-
            if (
              nrow(sim) &&
              "n_simulated_rows" %in%
              names(sim)
            ) {
              sim$n_simulated_rows[1]
            } else {
              NA
            }


          finite_rows <-
            if (
              nrow(sim) &&
              "finite_dv_simulated_rows" %in%
              names(sim)
            ) {
              sim$finite_dv_simulated_rows[1]
            } else {
              NA
            }


          shiny::tagList(

            shiny::p(
              shiny::tags$b("Selected Stage 02 model: "),
              x$selected_candidate
            ),

            shiny::p(
              shiny::tags$b("Simulation replicates: "),
              x$n_sim
            ),

            shiny::p(
              shiny::tags$b("Random seed: "),
              x$seed
            ),

            shiny::p(
              shiny::tags$b("Simulated observation rows: "),
              n_rows
            ),

            shiny::p(
              shiny::tags$b("Finite simulated DV rows: "),
              finite_rows
            ),

            shiny::p(
              shiny::tags$b("Primary ties handling: "),
              "FALSE"
            ),

            shiny::p(
              shiny::tags$b("Sensitivity ties handling: "),
              "TRUE"
            ),

            shiny::p(
              shiny::tags$b("Decorrelation: "),
              "Cholesky"
            )
          )
        })


      .cp_stage06_saved_image <- function(
          filename) {

        shiny::renderImage({

          x <- stage06_result()

          shiny::req(
            !is.null(x)
          )


          path <- file.path(
            x$output_dir,
            "Figures",
            filename
          )


          shiny::req(
            file.exists(path)
          )


          list(
            src =
              normalizePath(
                path,
                winslash = "/",
                mustWork = TRUE
              ),

            contentType =
              "image/png",

            width =
              430,

            alt =
              filename
          )

        }, deleteFile = FALSE)
      }


      output$stage06_distribution_plot <-
        .cp_stage06_saved_image(
          "stage06_npde_distribution.png"
        )


      output$stage06_qq_plot <-
        .cp_stage06_saved_image(
          "stage06_npde_qq.png"
        )


      output$stage06_time_plot <-
        .cp_stage06_saved_image(
          "stage06_npde_vs_time.png"
        )


      output$stage06_prediction_plot <-
        .cp_stage06_saved_image(
          "stage06_npde_vs_prediction.png"
        )


      output$stage06_output_path <-
        shiny::renderText({

          x <- stage06_result()


          if (is.null(x)) {

            return(
              paste(
                "No qualification-eligible Stage 06",
                "run found for this project."
              )
            )
          }


          worker_log <-
            if (
              !is.null(x$worker_log) &&
              length(x$worker_log) &&
              !is.na(x$worker_log)
            ) {
              x$worker_log
            } else {
              "No worker log recorded for this saved run."
            }


          paste(

            paste0(
              "NPDE qualification: ",
              x$overall_status
            ),

            paste0(
              "Simulation replicates: ",
              x$n_sim
            ),

            paste0(
              "Run directory: ",
              x$output_dir
            ),

            paste0(
              "Worker log: ",
              worker_log
            ),

            sep = "\n"
          )
        })


      shiny::observeEvent(
        input$stage06_run,
        {

          project_name <-
            project_name_reactive()


          dataset_name <-
            dataset_name_reactive()


          selected <-
            .cp_stage03_latest_selected_model(
              app_root,
              project_name
            )


          n_sim <-
            as.integer(
              input$stage06_n_sim
            )


          seed <-
            as.integer(
              input$stage06_seed
            )


          shiny::validate(

            shiny::need(
              !is.null(project_name) &&
              length(project_name) &&
              nzchar(
                as.character(
                  project_name
                )
              ),
              "Enter or open a working project first."
            ),

            shiny::need(
              !is.null(selected) &&
              nrow(selected) > 0,
              "Complete Stage 02 before running Stage 06."
            ),

            shiny::need(
              is.finite(n_sim) &&
              n_sim >= 2,
              "Simulation replicate count must be at least 2."
            ),

            shiny::need(
              is.finite(seed),
              "Enter a valid random seed."
            )
          )


          stage06_result(
            NULL
          )


          stage06_status(
            paste0(
              "RUNNING — ",
              n_sim,
              " NPDE simulation replicates in an isolated R worker."
            )
          )


          tryCatch(
            {

              result <-
                shiny::withProgress(

                  message =
                    "Running Stage 06 NPDE",

                  detail =
                    paste0(
                      n_sim,
                      " simulation replicates"
                    ),

                  value = 0,
                  {

                    shiny::incProgress(
                      0.1,
                      detail =
                        "Launching isolated NPDE worker"
                    )


                    result <-
                      .cp_run_stage06_isolated(

                        app_root =
                          app_root,

                        project_name =
                          project_name,

                        dataset_name =
                          if (
                            is.null(dataset_name) ||
                            !length(dataset_name)
                          ) {
                            "Unknown dataset"
                          } else {
                            as.character(
                              dataset_name
                            )
                          },

                        n_sim =
                          n_sim,

                        seed =
                          seed
                      )


                    shiny::incProgress(
                      0.9,
                      detail =
                        "Stage 06 artifacts saved"
                    )


                    result
                  }
                )


              stage06_result(
                result
              )


              if (
                result$n_sim >= 200
              ) {

                stage06_status(
                  paste0(
                    "COMPLETE — NPDE qualification ",
                    result$overall_status,
                    "\n",
                    basename(
                      result$output_dir
                    )
                  )
                )

              } else {

                stage06_status(
                  paste0(
                    "COMPLETE — DEVELOPMENT RUN ONLY — ",
                    result$n_sim,
                    " simulations.\n",
                    basename(
                      result$output_dir
                    )
                  )
                )
              }


              shiny::showNotification(
                if (
                  result$n_sim >= 200
                ) {
                  paste0(
                    "Stage 06 NPDE qualification: ",
                    result$overall_status
                  )
                } else {
                  paste0(
                    "Stage 06 development run complete: ",
                    result$n_sim,
                    " simulations."
                  )
                },
                type =
                  if (
                    result$n_sim >= 200 &&
                    !isTRUE(
                      result$overall_pass
                    )
                  ) {
                    "warning"
                  } else {
                    "message"
                  },
                duration = 7
              )

            },
            error = function(e) {

              stage06_status(
                paste0(
                  "ERROR\n",
                  conditionMessage(e)
                )
              )


              shiny::showNotification(
                conditionMessage(e),
                type = "error",
                duration = NULL
              )
            }
          )
        }
      )


      output$stage04_selected_input <-
        shiny::renderUI({

          project_name <-
            project_name_reactive()


          selected <-
            .cp_stage03_latest_selected_model(
              app_root,
              project_name
            )


          if (
            is.null(selected) ||
            !nrow(selected)
          ) {

            return(
              shiny::p(
                class = "status-review",
                paste(
                  "No completed Stage 02 selected model found.",
                  "Complete Stage 02 first."
                )
              )
            )
          }


          shiny::tagList(

            shiny::h4(
              selected$candidate_id[1]
            ),

            shiny::p(
              shiny::tags$b("IIV: "),
              selected$iiv_structure[1]
            ),

            shiny::p(
              shiny::tags$b("RUV: "),
              selected$residual_error[1]
            ),

            shiny::p(
              shiny::tags$b("BIC: "),
              round(
                selected$BIC[1],
                3
              )
            ),

            shiny::p(
              class = "subtle",
              paste0(
                "Source: ",
                selected$stage02_run_dir[1]
              )
            )
          )
        })


      output$stage04_status <-
        shiny::renderText(
          stage04_status()
        )


      output$stage04_assessment <-
        shiny::renderUI({

          x <- stage04_result()

          if (is.null(x)) {
            return(NULL)
          }


          overall <-
            if (
              isTRUE(
                x$overall_pass
              )
            ) {
              "PASS"
            } else {
              "REVIEW"
            }


          gof_status <-
            if (
              isTRUE(
                x$gof$pass
              )
            ) {
              "PASS"
            } else {
              "REVIEW"
            }


          vpc_status <-
            if (
              isTRUE(
                x$vpc$pass
              )
            ) {
              "PASS"
            } else {
              "REVIEW"
            }


          shiny::fluidRow(

            shiny::column(
              4,

              shiny::div(
                class = "section-card",

                shiny::div(
                  class = "metric-title",
                  "Overall Model Diagnostics"
                ),

                shiny::div(
                  class = paste(
                    "metric-value",
                    if (
                      isTRUE(
                        x$overall_pass
                      )
                    ) {
                      "status-ok"
                    } else {
                      "status-review"
                    }
                  ),
                  overall
                )
              )
            ),


            shiny::column(
              4,

              shiny::div(
                class = "section-card",

                shiny::div(
                  class = "metric-title",
                  "Goodness-of-Fit"
                ),

                shiny::div(
                  class = paste(
                    "metric-value",
                    if (
                      isTRUE(
                        x$gof$pass
                      )
                    ) {
                      "status-ok"
                    } else {
                      "status-review"
                    }
                  ),
                  gof_status
                )
              )
            ),


            shiny::column(
              4,

              shiny::div(
                class = "section-card",

                shiny::div(
                  class = "metric-title",
                  "Visual Predictive Check"
                ),

                shiny::div(
                  class = paste(
                    "metric-value",
                    if (
                      isTRUE(
                        x$vpc$pass
                      )
                    ) {
                      "status-ok"
                    } else {
                      "status-review"
                    }
                  ),
                  vpc_status
                )
              )
            )
          )
        })


      output$stage04_gof_table <-
        DT::renderDT({

          x <- stage04_result()

          if (is.null(x)) {

            return(
              DT::datatable(
                data.frame(
                  Status =
                    "Run Stage 04 to generate GOF diagnostics."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          tab <-
            x$gof$interpretation


          display <-
            data.frame(

              Diagnostic =
                tab$diagnostic_item,

              Value =
                ifelse(
                  is.finite(
                    suppressWarnings(
                      as.numeric(
                        tab$value
                      )
                    )
                  ),
                  round(
                    suppressWarnings(
                      as.numeric(
                        tab$value
                      )
                    ),
                    4
                  ),
                  tab$value
                ),

              Status =
                tab$status,

              stringsAsFactors = FALSE
            )


          DT::datatable(
            display,
            rownames = FALSE,
            options = list(
              dom = "t",
              scrollX = TRUE
            )
          )
        })


      output$stage04_vpc_table <-
        DT::renderDT({

          x <- stage04_result()

          if (is.null(x)) {

            return(
              DT::datatable(
                data.frame(
                  Status =
                    "Run Stage 04 to generate VPC diagnostics."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          tab <-
            x$vpc$interpretation


          display <-
            data.frame(

              Diagnostic =
                tab$diagnostic_item,

              Value =
                round(
                  suppressWarnings(
                    as.numeric(
                      tab$value
                    )
                  ),
                  3
                ),

              Status =
                tab$status,

              stringsAsFactors = FALSE
            )


          DT::datatable(
            display,
            rownames = FALSE,
            options = list(
              dom = "t",
              scrollX = TRUE
            )
          )
        })


      .cp_stage04_render_image <- function(
          path_reactive,
          filename) {

        shiny::renderImage({

          x <- path_reactive()

          shiny::req(
            !is.null(x)
          )


          path <-
            file.path(
              x$output_dir,
              "Figures",
              filename
            )


          shiny::req(
            file.exists(path)
          )


          list(
            src =
              path,

            contentType =
              "image/png",

            width =
              "100%",

            height =
              "100%",

            alt =
              filename
          )
        },
        deleteFile = FALSE
        )
      }


      output$stage04_dv_pred <-
        .cp_stage04_render_image(
          stage04_result,
          "stage04_gof_dv_vs_pred.png"
        )


      output$stage04_dv_ipred <-
        .cp_stage04_render_image(
          stage04_result,
          "stage04_gof_dv_vs_ipred.png"
        )


      output$stage04_cwres_time <-
        .cp_stage04_render_image(
          stage04_result,
          "stage04_gof_cwres_vs_time.png"
        )


      output$stage04_cwres_pred <-
        .cp_stage04_render_image(
          stage04_result,
          "stage04_gof_cwres_vs_pred.png"
        )


      output$stage04_vpc_plot <-
        .cp_stage04_render_image(
          stage04_result,
          "stage04_vpc_percentile_plot.png"
        )


      output$stage04_coverage_plot <-
        .cp_stage04_render_image(
          stage04_result,
          "stage04_vpc_coverage_by_time.png"
        )


      output$stage04_output_path <-
        shiny::renderText({

          x <- stage04_result()

          if (is.null(x)) {
            return("")
          }


          paste(

            "COMPLETE",

            "",

            paste0(
              "Selected Stage 02 fit: ",
              x$selected_fit_path
            ),

            paste0(
              "Output: ",
              x$output_dir
            ),

            paste0(
              "Worker log: ",
              x$worker_log
            ),

            sep = "\n"
          )
        })


      shiny::observeEvent(
        input$stage04_run,
        {

          project_name <-
            project_name_reactive()


          dataset_name <-
            dataset_name_reactive()


          selected <-
            .cp_stage03_latest_selected_model(
              app_root,
              project_name
            )


          shiny::validate(

            shiny::need(
              nzchar(
                project_name
              ),
              "Enter or open a working project first."
            ),

            shiny::need(
              !is.null(selected) &&
              nrow(selected) > 0,
              "Complete Stage 02 before running Stage 04."
            ),

            shiny::need(
              as.integer(
                input$stage04_n_vpc
              ) >= 1,
              "VPC replicate count must be positive."
            ),

            shiny::need(
              is.finite(
                input$stage04_seed
              ),
              "Enter a valid random seed."
            )
          )


          stage04_result(
            NULL
          )


          n_vpc <-
            as.integer(
              input$stage04_n_vpc
            )


          stage04_status(
            paste0(
              "RUNNING — GOF diagnostics and ",
              n_vpc,
              " VPC simulations in an isolated R worker."
            )
          )


          tryCatch(
            {

              result <-
                shiny::withProgress(

                  message =
                    "Running Stage 04 Model Diagnostics",

                  detail =
                    paste(
                      "GOF plus",
                      n_vpc,
                      "VPC simulations"
                    ),

                  value =
                    0.5,

                  {

                    .cp_run_stage04_isolated(

                      app_root =
                        app_root,

                      project_name =
                        project_name,

                      dataset_name =
                        dataset_name,

                      n_vpc =
                        n_vpc,

                      seed =
                        as.integer(
                          input$stage04_seed
                        )
                    )
                  }
                )


              stage04_result(
                result
              )


              assessment <-
                if (
                  isTRUE(
                    result$overall_pass
                  )
                ) {
                  "PASS"
                } else {
                  "REVIEW"
                }


              stage04_status(
                paste0(
                  "COMPLETE — GOF: ",
                  if (
                    result$gof$pass
                  ) {
                    "PASS"
                  } else {
                    "REVIEW"
                  },
                  "; VPC: ",
                  if (
                    result$vpc$pass
                  ) {
                    "PASS"
                  } else {
                    "REVIEW"
                  },
                  "; Overall: ",
                  assessment,
                  "."
                )
              )


              shiny::showNotification(
                paste(
                  "Stage 04 complete.",
                  "Overall assessment:",
                  assessment
                ),
                type =
                  if (
                    isTRUE(
                      result$overall_pass
                    )
                  ) {
                    "message"
                  } else {
                    "warning"
                  },
                duration = 8
              )
            },

            error = function(e) {

              stage04_status(
                paste0(
                  "ERROR — ",
                  conditionMessage(e)
                )
              )


              shiny::showNotification(
                conditionMessage(e),
                type = "error",
                duration = NULL
              )
            }
          )
        },
        ignoreInit = TRUE
      )


      output$stage03_selected_input <-
        shiny::renderUI({

          project_name <-
            project_name_reactive()

          selected <-
            .cp_stage03_latest_selected_model(
              app_root,
              project_name
            )


          if (
            is.null(selected) ||
            !nrow(selected)
          ) {

            return(
              shiny::p(
                class = "status-review",
                paste(
                  "No completed Stage 02 selected model found.",
                  "Complete Stage 02 first."
                )
              )
            )
          }


          shiny::tagList(

            shiny::h4(
              selected$candidate_id[1]
            ),

            shiny::p(
              shiny::tags$b(
                "IIV: "
              ),
              selected$iiv_structure[1]
            ),

            shiny::p(
              shiny::tags$b(
                "RUV: "
              ),
              selected$residual_error[1]
            ),

            shiny::p(
              shiny::tags$b(
                "BIC: "
              ),
              round(
                selected$BIC[1],
                3
              )
            ),

            shiny::p(
              class = "subtle",
              paste0(
                "Source: ",
                selected$stage02_run_dir[1]
              )
            )
          )
        })


      output$stage03_status <-
        shiny::renderText(
          stage03_status()
        )


      output$stage03_assessment <-
        shiny::renderUI({

          x <- stage03_result()

          if (is.null(x)) {
            return(NULL)
          }


          success <-
            x$success_summary$percent_successful[1]


          n_review <-
            if (
              nrow(
                x$stability
              )
            ) {
              sum(
                x$stability$stability_flag !=
                  "Stable"
              )
            } else {
              0
            }


          assessment <-
            if (
              isTRUE(
                x$overall_pass
              )
            ) {
              "PASS"
            } else {
              "REVIEW"
            }


          assessment_class <-
            if (
              isTRUE(
                x$overall_pass
              )
            ) {
              "status-ok"
            } else {
              "status-review"
            }


          shiny::fluidRow(

            shiny::column(
              4,

              shiny::div(
                class = "section-card",

                shiny::div(
                  class = "metric-title",
                  "Overall assessment"
                ),

                shiny::div(
                  class = paste(
                    "metric-value",
                    assessment_class
                  ),
                  assessment
                )
              )
            ),


            shiny::column(
              4,

              shiny::div(
                class = "section-card",

                shiny::div(
                  class = "metric-title",
                  "Bootstrap success"
                ),

                shiny::div(
                  class = "metric-value",
                  paste0(
                    x$success_summary$n_successful[1],
                    " / ",
                    x$success_summary$n_attempted[1]
                  )
                ),

                shiny::div(
                  class = "subtle",
                  paste0(
                    round(
                      success,
                      1
                    ),
                    "%"
                  )
                )
              )
            ),


            shiny::column(
              4,

              shiny::div(
                class = "section-card",

                shiny::div(
                  class = "metric-title",
                  "Parameters requiring review"
                ),

                shiny::div(
                  class = "metric-value",
                  n_review
                )
              )
            )
          )
        })


      output$stage03_precision <-
        DT::renderDT({

          x <- stage03_result()

          if (is.null(x)) {

            return(
              DT::datatable(
                data.frame(
                  Status =
                    "Run Stage 03 to generate precision results."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          p <- x$precision


          get_col <- function(
              name,
              default = NA_real_) {

            if (name %in% names(p)) {
              return(
                p[[name]]
              )
            }

            rep(
              default,
              nrow(p)
            )
          }


          typical <-
            get_col(
              "Back-transformed"
            )


          raw_est <-
            get_col(
              "Estimate"
            )


          typical[
            !is.finite(
              suppressWarnings(
                as.numeric(
                  typical
                )
              )
            )
          ] <-
            raw_est[
              !is.finite(
                suppressWarnings(
                  as.numeric(
                    typical
                  )
                )
              )
            ]


          display <- data.frame(

            Parameter =
              get_col(
                "Parameter",
                ""
              ),

            Typical_Estimate =
              round(
                as.numeric(
                  typical
                ),
                5
              ),

            SE =
              round(
                as.numeric(
                  get_col(
                    "SE"
                  )
                ),
                5
              ),

            Percent_RSE =
              round(
                as.numeric(
                  get_col(
                    "%RSE"
                  )
                ),
                2
              ),

            CI_Lower =
              round(
                as.numeric(
                  get_col(
                    "CI Lower"
                  )
                ),
                5
              ),

            CI_Upper =
              round(
                as.numeric(
                  get_col(
                    "CI Upper"
                  )
                ),
                5
              ),

            BSV_CV_percent =
              round(
                as.numeric(
                  get_col(
                    "BSV(CV%)"
                  )
                ),
                2
              ),

            Shrink_SD_percent =
              round(
                as.numeric(
                  get_col(
                    "Shrink(SD)%"
                  )
                ),
                2
              ),

            stringsAsFactors = FALSE
          )


          DT::datatable(
            display,
            rownames = FALSE,
            options = list(
              dom = "t",
              scrollX = TRUE
            )
          )
        })


      output$stage03_covariance <-
        DT::renderDT({

          x <- stage03_result()

          if (is.null(x)) {

            return(
              DT::datatable(
                data.frame(
                  Status =
                    "Run Stage 03 to generate covariance diagnostics."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          d <-
            x$covariance_diagnostics


          names(d) <- c(
            "Covariance Available",
            "Covariance Method",
            "Condition Number — Covariance",
            "Condition Number — Correlation"
          )


          DT::datatable(
            d,
            rownames = FALSE,
            options = list(
              dom = "t",
              scrollX = TRUE
            )
          )
        })


      output$stage03_stability <-
        DT::renderDT({

          x <- stage03_result()

          if (is.null(x)) {

            return(
              DT::datatable(
                data.frame(
                  Status =
                    "Run Stage 03 to generate bootstrap stability results."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          tab <- x$stability


          display <- data.frame(

            Parameter =
              tab$parameter,

            Type =
              tab$parameter_type,

            Successful =
              tab$n_successful,

            Final =
              round(
                tab$final_estimate,
                5
              ),

            Bootstrap_Median =
              round(
                tab$bootstrap_median,
                5
              ),

            CI_2.5 =
              round(
                tab$bootstrap_q025,
                5
              ),

            CI_97.5 =
              round(
                tab$bootstrap_q975,
                5
              ),

            Bias_Percent =
              round(
                tab$percent_bias_from_final,
                2
              ),

            Bootstrap_CV =
              round(
                tab$bootstrap_cv,
                3
              ),

            Relative_CI_Width =
              round(
                tab$ci_width_relative_to_final,
                3
              ),

            Status =
              tab$stability_flag,

            stringsAsFactors = FALSE
          )


          DT::datatable(
            display,
            rownames = FALSE,
            options = list(
              pageLength = 10,
              scrollX = TRUE,
              dom = "tip"
            )
          )
        })


      output$stage03_output_path <-
        shiny::renderText({

          x <- stage03_result()

          if (is.null(x)) {
            return("")
          }


          paste(

            "COMPLETE",

            "",

            paste0(
              "Selected Stage 02 fit: ",
              x$selected_fit_path
            ),

            paste0(
              "Output: ",
              x$output_dir
            ),

            paste0(
              "Worker log: ",
              x$worker_log
            ),

            sep = "\n"
          )
        })


      shiny::observeEvent(
        input$stage03_run,
        {

          dat <-
            data_reactive()


          shiny::req(
            !is.null(dat)
          )


          project_name <-
            project_name_reactive()


          dataset_name <-
            dataset_name_reactive()


          selected <-
            .cp_stage03_latest_selected_model(
              app_root,
              project_name
            )


          shiny::validate(

            shiny::need(
              nzchar(
                project_name
              ),
              "Enter or open a working project first."
            ),

            shiny::need(
              !is.null(selected) &&
              nrow(selected) > 0,
              "Complete Stage 02 before running Stage 03."
            ),

            shiny::need(
              as.integer(
                input$stage03_n_bootstrap
              ) >= 1,
              "Bootstrap replicate count must be positive."
            ),

            shiny::need(
              is.finite(
                input$stage03_seed
              ),
              "Enter a valid random seed."
            )
          )


          stage03_result(
            NULL
          )


          n_boot <-
            as.integer(
              input$stage03_n_bootstrap
            )


          stage03_status(
            paste0(
              "RUNNING — ",
              n_boot,
              " subject-level bootstrap replicate",
              ifelse(
                n_boot == 1,
                "",
                "s"
              ),
              ". This can take several minutes."
            )
          )


          tryCatch(
            {

              result <-
                shiny::withProgress(

                  message =
                    "Running Stage 03 Parameter Uncertainty",

                  detail =
                    paste(
                      n_boot,
                      "bootstrap FOCEI refits in isolated R worker"
                    ),

                  value = 0.5,

                  {

                    .cp_run_stage03_isolated(

                      data =
                        dat,

                      mapping =
                        mapping_reactive(),

                      app_root =
                        app_root,

                      project_name =
                        project_name,

                      dataset_name =
                        dataset_name,

                      n_bootstrap =
                        n_boot,

                      seed =
                        as.integer(
                          input$stage03_seed
                        )
                    )
                  }
                )


              stage03_result(
                result
              )


              assessment <-
                if (
                  isTRUE(
                    result$overall_pass
                  )
                ) {
                  "PASS"
                } else {
                  "REVIEW"
                }


              stage03_status(
                paste0(
                  "COMPLETE — ",
                  result$success_summary$n_successful[1],
                  "/",
                  result$success_summary$n_attempted[1],
                  " bootstrap fits successful. Assessment: ",
                  assessment,
                  "."
                )
              )


              shiny::showNotification(
                paste(
                  "Stage 03 complete.",
                  "Assessment:",
                  assessment
                ),
                type =
                  if (
                    isTRUE(
                      result$overall_pass
                    )
                  ) {
                    "message"
                  } else {
                    "warning"
                  },
                duration = 8
              )
            },

            error = function(e) {

              stage03_status(
                paste0(
                  "ERROR — ",
                  conditionMessage(e)
                )
              )


              shiny::showNotification(
                conditionMessage(e),
                type = "error",
                duration = NULL
              )
            }
          )
        },
        ignoreInit = TRUE
      )


      output$stage02_status <-
        shiny::renderText(
          stage02_status()
        )


      output$stage02_comparison <-
        DT::renderDT({

          x <- stage02_result()

          if (is.null(x)) {

            return(
              DT::datatable(
                data.frame(
                  Status =
                    "Run Stage 02 to generate candidate comparison."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          tab <- x$comparison


          display <- data.frame(

            Candidate =
              tab$candidate_id,

            IIV =
              tab$iiv_structure,

            RUV =
              tab$residual_error,

            Fit_Success =
              tab$fit_success,

            Fit_Valid =
              tab$fit_valid,

            OBJF =
              round(
                tab$OBJF,
                3
              ),

            AIC =
              round(
                tab$AIC,
                3
              ),

            BIC =
              round(
                tab$BIC,
                3
              ),

            Delta_BIC =
              round(
                tab$delta_BIC,
                3
              ),

            Selected =
              tab$selected,

            stringsAsFactors = FALSE
          )


          DT::datatable(
            display,
            rownames = FALSE,
            selection = "single",
            options = list(
              pageLength = 10,
              scrollX = TRUE,
              dom = "tip"
            )
          )
        })


      output$stage02_comparison_plot <-
        shiny::renderPlot({

          x <- stage02_result()

          shiny::req(
            !is.null(x)
          )

          tab <- x$comparison

          keep <-
            tab$fit_success &
            tab$fit_valid &
            is.finite(
              tab$delta_BIC
            )

          tab <- tab[
            keep,
            ,
            drop = FALSE
          ]

          shiny::req(
            nrow(tab) > 0
          )


          labels <- paste(
            gsub(
              "_",
              "+",
              tab$iiv_structure
            ),
            tab$residual_error,
            sep = " / "
          )


          ord <- order(
            tab$delta_BIC,
            decreasing = TRUE
          )


          graphics::par(
            mar = c(
              4,
              12,
              2,
              2
            )
          )


          graphics::barplot(
            tab$delta_BIC[ord],
            names.arg = labels[ord],
            horiz = TRUE,
            las = 1,
            xlab = "Delta BIC from selected model",
            main = "Stage 02 Candidate Comparison"
          )


          graphics::abline(
            v = 0,
            lty = 2
          )
        })


      output$stage02_selected_model <-
        shiny::renderUI({

          x <- stage02_result()

          if (is.null(x)) {

            return(
              shiny::p(
                class = "subtle",
                paste(
                  "The selected model will appear here",
                  "after Stage 02 is run."
                )
              )
            )
          }


          sel <- x$selected


          shiny::tagList(

            shiny::h4(
              sel$candidate_id[1]
            ),

            shiny::p(
              shiny::tags$b(
                "IIV: "
              ),
              sel$iiv_structure[1]
            ),

            shiny::p(
              shiny::tags$b(
                "RUV: "
              ),
              sel$residual_error[1]
            ),

            shiny::p(
              shiny::tags$b(
                "BIC: "
              ),
              round(
                sel$BIC[1],
                3
              )
            ),

            shiny::p(
              shiny::tags$b(
                "Selection rule: "
              ),
              sel$selection_rule[1]
            )
          )
        })


      output$stage02_output_path <-
        shiny::renderText({

          x <- stage02_result()

          if (is.null(x)) {
            return("")
          }


          paste(

            "COMPLETE",

            "",

            paste0(
              "Selected fit: ",
              x$selected_fit_path
            ),

            paste0(
              "Output: ",
              x$output_dir
            ),

            paste0(
              "Worker log: ",
              x$worker_log
            ),

            sep = "\n"
          )
        })


      shiny::observeEvent(
        input$stage02_run,
        {

          dat <- data_reactive()

          shiny::req(
            !is.null(dat)
          )


          project_name <-
            project_name_reactive()


          dataset_name <-
            dataset_name_reactive()


          shiny::validate(

            shiny::need(
              nzchar(
                project_name
              ),
              "Enter or open a working project first."
            ),

            shiny::need(
              length(
                input$stage02_iiv
              ) > 0,
              "Select at least one IIV structure."
            ),

            shiny::need(
              length(
                input$stage02_ruv
              ) > 0,
              "Select at least one RUV structure."
            ),

            shiny::need(
              is.finite(
                input$stage02_eta_sd
              ) &&
              input$stage02_eta_sd > 0,
              "Initial ETA SD must be > 0."
            ),

            shiny::need(
              is.finite(
                input$stage02_prop_sd
              ) &&
              input$stage02_prop_sd > 0,
              "Initial proportional SD must be > 0."
            ),

            shiny::need(
              is.finite(
                input$stage02_add_sd
              ) &&
              input$stage02_add_sd > 0,
              "Initial additive SD must be > 0."
            )
          )


          stage02_result(
            NULL
          )


          n_candidates <-
            length(
              input$stage02_iiv
            ) *
            length(
              input$stage02_ruv
            )


          stage02_status(
            paste0(
              "RUNNING — ",
              n_candidates,
              " FOCEI candidate fit",
              ifelse(
                n_candidates == 1,
                "",
                "s"
              ),
              ". Please wait."
            )
          )


          tryCatch(
            {

              result <-
                shiny::withProgress(
                  message =
                    "Running Stage 02 IIV / RUV / FOCEI candidate grid",

                  detail =
                    paste(
                      n_candidates,
                      "candidate fits in isolated R worker"
                    ),

                  value = 0.5,

                  {

                    .cp_run_stage02_isolated(

                      data =
                        dat,

                      mapping =
                        mapping_reactive(),

                      app_root =
                        app_root,

                      project_name =
                        project_name,

                      dataset_name =
                        dataset_name,

                      iiv_structures =
                        input$stage02_iiv,

                      ruv_structures =
                        input$stage02_ruv,

                      eta_sd =
                        input$stage02_eta_sd,

                      prop_sd =
                        input$stage02_prop_sd,

                      add_sd =
                        input$stage02_add_sd
                    )
                  }
                )


              stage02_result(
                result
              )


              stage02_status(
                paste0(
                  "COMPLETE — selected ",
                  result$selected$candidate_id[1],
                  " by lowest valid BIC."
                )
              )


              shiny::showNotification(
                paste(
                  "Stage 02 complete.",
                  "Selected:",
                  result$selected$candidate_id[1]
                ),
                type = "message",
                duration = 8
              )
            },

            error = function(e) {

              stage02_status(
                paste0(
                  "ERROR — ",
                  conditionMessage(e)
                )
              )


              shiny::showNotification(
                conditionMessage(e),
                type = "error",
                duration = NULL
              )
            }
          )
        },
        ignoreInit = TRUE
      )



      output$stage01_input_status <-
        shiny::renderUI({

          dat <-
            data_reactive()

          project_name <-
            project_name_reactive()

          dataset_name <-
            dataset_name_reactive()

          if (is.null(dat)) {

            return(
              shiny::p(
                class = "status-review",
                "No active cohort loaded."
              )
            )
          }


          setup_path <-
            .cp_latest_model_setup(
              app_root,
              project_name
            )


          n_subjects <-
            if (
              "ID" %in%
                names(dat)
            ) {

              length(
                unique(
                  dat$ID
                )
              )

            } else {

              NA_integer_
            }


          shiny::tagList(

            shiny::p(
              shiny::tags$b(
                "Project: "
              ),
              .cp_or(
                project_name,
                "-"
              )
            ),

            shiny::p(
              shiny::tags$b(
                "Active dataset: "
              ),
              .cp_or(
                dataset_name,
                "-"
              )
            ),

            shiny::p(
              shiny::tags$b(
                "Records: "
              ),
              nrow(dat)
            ),

            shiny::p(
              shiny::tags$b(
                "Subjects: "
              ),
              n_subjects
            ),

            shiny::p(
              shiny::tags$b(
                "Saved Model Setup: "
              ),

              if (
                is.null(
                  setup_path
                )
              ) {
                "NOT FOUND"
              } else {
                setup_path
              }
            )
          )
        })


      output$stage01_run_status <-
        shiny::renderText(
          stage01_status()
        )


      shiny::observeEvent(
        input$run_stage01,
        {

          tryCatch(
            {

              dat <-
                data_reactive()

              shiny::req(
                !is.null(dat)
              )


              stage01_status(
                paste(
                  "RUNNING",
                  "FOCEI base model...",
                  sep = "\n"
                )
              )


              result <-
                shiny::withProgress(
                  message =
                    "Running Stage 01 Base Model",

                  value = 0,

                  {

                    shiny::incProgress(
                      0.15,
                      detail =
                        "Checking cohort and Model Setup"
                    )


                    shiny::incProgress(
                      0.15,
                      detail =
                        "Preparing oral 2CMT model"
                    )


                    result <-
                      .cp_run_stage01_isolated(
                        data = dat,
                        mapping =
                          mapping_reactive(),
                        app_root =
                          app_root,
                        project_name =
                          project_name_reactive(),
                        dataset_name =
                          dataset_name_reactive()
                      )


                    shiny::incProgress(
                      0.70,
                      detail =
                        "Saving Stage 01 artifacts"
                    )


                    result
                  }
                )


              stage01(
                result
              )


              stage01_status(
                paste(
                  "COMPLETE",
                  "",
                  paste0(
                    "Fit: ",
                    result$fit_path
                  ),
                  "",
                  paste0(
                    "Output: ",
                    result$output_dir
                  ),
                  sep = "\n"
                )
              )


              shiny::showNotification(
                "Stage 01 Base Model completed.",
                type = "message"
              )

            },
            error = function(e) {

              stage01_status(
                paste0(
                  "ERROR\n",
                  conditionMessage(
                    e
                  )
                )
              )


              shiny::showNotification(
                conditionMessage(e),
                type = "error",
                duration = NULL
              )
            }
          )
        }
      )


      output$stage01_metrics <-
        DT::renderDT({

          x <- stage01()

          shiny::req(
            !is.null(x)
          )

          DT::datatable(
            x$metrics,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              ordering = FALSE,
              info = FALSE
            ),
            class =
              "compact stripe hover"
          )
        })


      output$stage01_parameters <-
        DT::renderDT({

          x <- stage01()

          shiny::req(
            !is.null(x)
          )

          DT::datatable(
            x$parameters,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class =
              "compact stripe hover"
          )
        })


      output$stage01_output_path <-
        shiny::renderText({

          x <- stage01()

          if (is.null(x)) {
            return(
              "No saved Stage 01 run found for this project."
            )
          }

          paste(
            paste0(
              "Model Setup: ",
              x$setup_path
            ),

            paste0(
              "Fit artifact: ",
              x$fit_path
            ),

            paste0(
              "Run directory: ",
              x$output_dir
            ),

            paste0(
              "Worker log: ",
              .cp_or(
                x$worker_log,
                "-"
              )
            ),

            sep = "\n"
          )
        })
    }
  )
}


classical_poppk_stage01_smoke <- function() {

  dat <- data.frame(
    ID = rep(
      1:2,
      each = 3
    ),

    TIME = rep(
      c(
        0,
        1,
        2
      ),
      2
    ),

    DV = c(
      NA,
      1,
      0.5,
      NA,
      1.2,
      0.6
    ),

    AMT = c(
      100,
      0,
      0,
      100,
      0,
      0
    ),

    EVID = c(
      1,
      0,
      0,
      1,
      0,
      0
    ),

    CMT = c(
      1,
      2,
      2,
      1,
      2,
      2
    ),

    MDV = c(
      1,
      0,
      0,
      1,
      0,
      0
    )
  )


  out <-
    .cp_standardize_data(
      dat,
      list(
        id = "ID",
        time = "TIME",
        dv = "DV",
        amt = "AMT",
        evid = "EVID",
        cmt = "CMT",
        mdv = "MDV"
      )
    )


  initial <- list(
    KA = 1,
    CL = 5,
    VC = 20,
    Q = 3,
    VP = 30
  )


  model <-
    .cp_make_base_model(
      initial
    )


  result <- data.frame(

    records =
      nrow(out),

    subjects =
      length(
        unique(
          out$ID
        )
      ),

    doses =
      sum(
        out$EVID == 1
      ),

    observations =
      sum(
        out$EVID == 0
      ),

    model_created =
      is.function(
        model
      ),

    stringsAsFactors = FALSE
  )


  result$PASS <-
    result$records == 6 &&
    result$subjects == 2 &&
    result$doses == 2 &&
    result$observations == 4 &&
    result$model_created


  result
}


# ============================================================
# ISOLATED STAGE 01 EXECUTION
#
# nlmixr2/lotri model estimation is run in a fresh
# Rscript --vanilla process rather than inside the Shiny
# process.  This keeps the validated scientific model unchanged
# while isolating estimation from Shiny session state.
# ============================================================


.cp_run_stage01_isolated <- function(
    data,
    mapping,
    app_root,
    project_name,
    dataset_name) {

  worker_path <- file.path(
    app_root,
    "scripts",
    "classical_stage01_worker.R"
  )

  if (!file.exists(worker_path)) {
    stop(
      paste(
        "Stage 01 worker script was not found:",
        worker_path
      )
    )
  }


  project_slug <-
    .cp_slug(
      project_name
    )


  log_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "Logs"
  )

  dir.create(
    log_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )


  log_path <- file.path(
    log_dir,
    paste0(
      "stage01_worker_",
      stamp,
      ".log"
    )
  )


  request_path <- tempfile(
    pattern =
      "classical_stage01_request_",
    fileext = ".rds"
  )


  result_path <- tempfile(
    pattern =
      "classical_stage01_result_",
    fileext = ".rds"
  )


  on.exit(
    {
      unlink(
        c(
          request_path,
          result_path
        )
      )
    },
    add = TRUE
  )


  request <- list(

    module_path =
      normalizePath(
        file.path(
          app_root,
          "R",
          "classical_poppk.R"
        ),
        winslash = "/",
        mustWork = TRUE
      ),

    app_root =
      normalizePath(
        app_root,
        winslash = "/",
        mustWork = TRUE
      ),

    project_name =
      project_name,

    dataset_name =
      dataset_name,

    mapping =
      mapping,

    data =
      data
  )


  saveRDS(
    request,
    request_path
  )


  rscript <- Sys.which(
    "Rscript"
  )

  if (!nzchar(rscript)) {
    stop(
      "Rscript executable could not be located."
    )
  }


  status <- system2(
    command = rscript,

    args = c(
      "--vanilla",
      worker_path,
      request_path,
      result_path
    ),

    stdout = log_path,
    stderr = log_path
  )


  if (
    !identical(
      as.integer(status),
      0L
    ) ||
    !file.exists(result_path)
  ) {

    log_text <- character()

    if (file.exists(log_path)) {

      log_text <- readLines(
        log_path,
        warn = FALSE
      )

      log_text <- tail(
        log_text,
        40
      )
    }


    stop(
      paste(
        c(
          "Isolated Stage 01 worker failed.",
          paste0(
            "Log: ",
            log_path
          ),
          "",
          log_text
        ),
        collapse = "\n"
      )
    )
  }


  result <- readRDS(
    result_path
  )


  result$worker_log <-
    normalizePath(
      log_path,
      winslash = "/",
      mustWork = TRUE
    )


  result
}


# ============================================================
# STAGE 02 EDUCATIONAL HELPERS
# ============================================================


.cp_stage02_iiv_label <- function(x) {

  labels <- c(
    CL_VC =
      "CL + Vc",

    CL_VC_Q_VP =
      "CL + Vc + Q + Vp",

    CL_VC_Q_VP_KA =
      "CL + Vc + Q + Vp + KA"
  )

  unname(
    labels[x]
  )
}


.cp_stage02_ruv_label <- function(x) {

  labels <- c(
    proportional =
      "Proportional",

    additive =
      "Additive",

    combined =
      "Combined"
  )

  unname(
    labels[x]
  )
}


# ============================================================
# ISOLATED STAGE 02 EXECUTION
# ============================================================

.cp_run_stage02_isolated <- function(
    data,
    mapping,
    app_root,
    project_name,
    dataset_name,
    iiv_structures,
    ruv_structures,
    eta_sd = 0.20,
    prop_sd = 0.15,
    add_sd = 0.10,
    model_setup_path = NULL) {

  worker_path <- file.path(
    app_root,
    "scripts",
    "classical_stage02_worker.R"
  )

  backend_path <- file.path(
    app_root,
    "R",
    "classical_stage02_backend.R"
  )

  module_path <- file.path(
    app_root,
    "R",
    "classical_poppk.R"
  )

  if (!file.exists(worker_path)) {
    stop(
      paste(
        "Stage 02 worker not found:",
        worker_path
      )
    )
  }

  if (!file.exists(backend_path)) {
    stop(
      paste(
        "Stage 02 backend not found:",
        backend_path
      )
    )
  }

  if (is.null(model_setup_path)) {

    model_setup_path <- .cp_latest_model_setup(
      app_root = app_root,
      project_name = project_name
    )
  }

  if (
    is.null(model_setup_path) ||
    !file.exists(model_setup_path)
  ) {
    stop(
      "A saved Model Setup is required before Stage 02."
    )
  }

  project_slug <- .cp_slug(
    project_name
  )

  log_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "02_IIV_RUV_FOCEI",
    "Logs"
  )

  dir.create(
    log_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  log_path <- file.path(
    log_dir,
    paste0(
      "stage02_worker_",
      stamp,
      ".log"
    )
  )

  request_path <- tempfile(
    pattern = "stage02_request_",
    fileext = ".rds"
  )

  result_path <- tempfile(
    pattern = "stage02_result_",
    fileext = ".rds"
  )

  on.exit(
    unlink(
      c(
        request_path,
        result_path
      )
    ),
    add = TRUE
  )

  request <- list(

    module_path = normalizePath(
      module_path,
      winslash = "/",
      mustWork = TRUE
    ),

    backend_path = normalizePath(
      backend_path,
      winslash = "/",
      mustWork = TRUE
    ),

    app_root = normalizePath(
      app_root,
      winslash = "/",
      mustWork = TRUE
    ),

    project_name = project_name,

    dataset_name = dataset_name,

    data = data,

    mapping = mapping,

    iiv_structures = iiv_structures,

    ruv_structures = ruv_structures,

    eta_sd = eta_sd,

    prop_sd = prop_sd,

    add_sd = add_sd,

    model_setup_path = model_setup_path
  )

  saveRDS(
    request,
    request_path
  )

  rscript <- Sys.which(
    "Rscript"
  )

  if (!nzchar(rscript)) {
    stop(
      "Rscript executable could not be located."
    )
  }

  status <- system2(
    command = rscript,

    args = c(
      "--vanilla",
      worker_path,
      request_path,
      result_path
    ),

    stdout = log_path,
    stderr = log_path
  )

  if (
    !identical(
      as.integer(status),
      0L
    ) ||
    !file.exists(result_path)
  ) {

    log_text <- character()

    if (file.exists(log_path)) {

      log_text <- readLines(
        log_path,
        warn = FALSE
      )

      log_text <- tail(
        log_text,
        60
      )
    }

    stop(
      paste(
        c(
          "Isolated Stage 02 worker failed.",
          paste0(
            "Log: ",
            log_path
          ),
          "",
          log_text
        ),
        collapse = "\n"
      )
    )
  }

  result <- readRDS(
    result_path
  )

  result$worker_log <- normalizePath(
    log_path,
    winslash = "/",
    mustWork = TRUE
  )

  result
}


# ============================================================
# ISOLATED STAGE 03 EXECUTION
# ============================================================

.cp_run_stage03_isolated <- function(
    data,
    mapping,
    app_root,
    project_name,
    dataset_name,
    n_bootstrap = 20,
    seed = 20260706) {

  worker_path <- file.path(
    app_root,
    "scripts",
    "classical_stage03_worker.R"
  )

  stage02_backend_path <- file.path(
    app_root,
    "R",
    "classical_stage02_backend.R"
  )

  stage03_backend_path <- file.path(
    app_root,
    "R",
    "classical_stage03_backend.R"
  )

  module_path <- file.path(
    app_root,
    "R",
    "classical_poppk.R"
  )

  required_files <- c(
    worker_path,
    stage02_backend_path,
    stage03_backend_path,
    module_path
  )

  missing <- required_files[
    !file.exists(required_files)
  ]

  if (length(missing)) {
    stop(
      paste(
        "Required Stage 03 file(s) missing:",
        paste(missing, collapse = "; ")
      )
    )
  }

  project_slug <- .cp_slug(
    project_name
  )

  log_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "03_Parameter_Uncertainty",
    "Logs"
  )

  dir.create(
    log_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  log_path <- file.path(
    log_dir,
    paste0(
      "stage03_worker_",
      stamp,
      ".log"
    )
  )

  request_path <- tempfile(
    pattern = "stage03_request_",
    fileext = ".rds"
  )

  result_path <- tempfile(
    pattern = "stage03_result_",
    fileext = ".rds"
  )

  on.exit(
    unlink(
      c(
        request_path,
        result_path
      )
    ),
    add = TRUE
  )

  request <- list(

    module_path =
      normalizePath(
        module_path,
        winslash = "/",
        mustWork = TRUE
      ),

    stage02_backend_path =
      normalizePath(
        stage02_backend_path,
        winslash = "/",
        mustWork = TRUE
      ),

    stage03_backend_path =
      normalizePath(
        stage03_backend_path,
        winslash = "/",
        mustWork = TRUE
      ),

    app_root =
      normalizePath(
        app_root,
        winslash = "/",
        mustWork = TRUE
      ),

    project_name =
      project_name,

    dataset_name =
      dataset_name,

    data =
      data,

    mapping =
      mapping,

    n_bootstrap =
      as.integer(n_bootstrap),

    seed =
      as.integer(seed)
  )

  saveRDS(
    request,
    request_path
  )

  rscript <- Sys.which(
    "Rscript"
  )

  if (!nzchar(rscript)) {
    stop(
      "Rscript executable could not be located."
    )
  }

  status <- system2(
    command = rscript,

    args = c(
      "--vanilla",
      worker_path,
      request_path,
      result_path
    ),

    stdout = log_path,
    stderr = log_path
  )

  if (
    !identical(
      as.integer(status),
      0L
    ) ||
    !file.exists(result_path)
  ) {

    log_text <- character()

    if (file.exists(log_path)) {

      log_text <- readLines(
        log_path,
        warn = FALSE
      )

      log_text <- tail(
        log_text,
        80
      )
    }

    stop(
      paste(
        c(
          "Isolated Stage 03 worker failed.",
          paste0(
            "Log: ",
            log_path
          ),
          "",
          log_text
        ),
        collapse = "\n"
      )
    )
  }

  result <- readRDS(
    result_path
  )

  result$worker_log <- normalizePath(
    log_path,
    winslash = "/",
    mustWork = TRUE
  )

  result
}


# ============================================================
# ISOLATED STAGE 03 EXECUTION
# ============================================================

.cp_run_stage03_isolated <- function(
    data,
    mapping,
    app_root,
    project_name,
    dataset_name,
    n_bootstrap = 20,
    seed = 20260706) {

  worker_path <- file.path(
    app_root,
    "scripts",
    "classical_stage03_worker.R"
  )

  stage02_backend_path <- file.path(
    app_root,
    "R",
    "classical_stage02_backend.R"
  )

  stage03_backend_path <- file.path(
    app_root,
    "R",
    "classical_stage03_backend.R"
  )

  module_path <- file.path(
    app_root,
    "R",
    "classical_poppk.R"
  )

  required_files <- c(
    worker_path,
    stage02_backend_path,
    stage03_backend_path,
    module_path
  )

  missing <- required_files[
    !file.exists(required_files)
  ]

  if (length(missing)) {
    stop(
      paste(
        "Required Stage 03 file(s) missing:",
        paste(missing, collapse = "; ")
      )
    )
  }

  project_slug <- .cp_slug(
    project_name
  )

  log_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "03_Parameter_Uncertainty",
    "Logs"
  )

  dir.create(
    log_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  log_path <- file.path(
    log_dir,
    paste0(
      "stage03_worker_",
      stamp,
      ".log"
    )
  )

  request_path <- tempfile(
    pattern = "stage03_request_",
    fileext = ".rds"
  )

  result_path <- tempfile(
    pattern = "stage03_result_",
    fileext = ".rds"
  )

  on.exit(
    unlink(
      c(
        request_path,
        result_path
      )
    ),
    add = TRUE
  )

  request <- list(

    module_path =
      normalizePath(
        module_path,
        winslash = "/",
        mustWork = TRUE
      ),

    stage02_backend_path =
      normalizePath(
        stage02_backend_path,
        winslash = "/",
        mustWork = TRUE
      ),

    stage03_backend_path =
      normalizePath(
        stage03_backend_path,
        winslash = "/",
        mustWork = TRUE
      ),

    app_root =
      normalizePath(
        app_root,
        winslash = "/",
        mustWork = TRUE
      ),

    project_name =
      project_name,

    dataset_name =
      dataset_name,

    data =
      data,

    mapping =
      mapping,

    n_bootstrap =
      as.integer(n_bootstrap),

    seed =
      as.integer(seed)
  )

  saveRDS(
    request,
    request_path
  )

  rscript <- Sys.which(
    "Rscript"
  )

  if (!nzchar(rscript)) {
    stop(
      "Rscript executable could not be located."
    )
  }

  status <- system2(
    command = rscript,

    args = c(
      "--vanilla",
      worker_path,
      request_path,
      result_path
    ),

    stdout = log_path,
    stderr = log_path
  )

  if (
    !identical(
      as.integer(status),
      0L
    ) ||
    !file.exists(result_path)
  ) {

    log_text <- character()

    if (file.exists(log_path)) {

      log_text <- readLines(
        log_path,
        warn = FALSE
      )

      log_text <- tail(
        log_text,
        80
      )
    }

    stop(
      paste(
        c(
          "Isolated Stage 03 worker failed.",
          paste0(
            "Log: ",
            log_path
          ),
          "",
          log_text
        ),
        collapse = "\n"
      )
    )
  }

  result <- readRDS(
    result_path
  )

  result$worker_log <- normalizePath(
    log_path,
    winslash = "/",
    mustWork = TRUE
  )

  result
}


# ============================================================
# STAGE 03 DISPLAY HELPERS
# ============================================================

.cp_stage03_latest_selected_model <- function(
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
    return(NULL)
  }

  runs <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  runs <- runs[
    grepl(
      "^run_",
      basename(runs)
    )
  ]

  if (!length(runs)) {
    return(NULL)
  }

  info <- file.info(
    runs
  )

  runs <- runs[
    order(
      info$mtime,
      decreasing = TRUE
    )
  ]

  for (run_dir in runs) {

    path <- file.path(
      run_dir,
      "Tables",
      "stage02_selected_model.csv"
    )

    if (file.exists(path)) {

      out <- tryCatch(
        utils::read.csv(
          path,
          stringsAsFactors = FALSE,
          check.names = FALSE
        ),
        error = function(e) NULL
      )

      if (
        !is.null(out) &&
        nrow(out)
      ) {

        out$stage02_run_dir <-
          run_dir

        return(out)
      }
    }
  }

  NULL
}



# ============================================================
# ISOLATED STAGE 04 EXECUTION
# Model Diagnostics — GOF / VPC
# ============================================================

.cp_run_stage04_isolated <- function(
    app_root,
    project_name,
    dataset_name,
    n_vpc = 200,
    seed = 20260706) {

  worker_path <- file.path(
    app_root,
    "scripts",
    "classical_stage04_worker.R"
  )

  backend_path <- file.path(
    app_root,
    "R",
    "classical_stage04_backend.R"
  )

  module_path <- file.path(
    app_root,
    "R",
    "classical_poppk.R"
  )

  required_files <- c(
    worker_path,
    backend_path,
    module_path
  )

  missing <- required_files[
    !file.exists(required_files)
  ]

  if (length(missing)) {
    stop(
      paste(
        "Required Stage 04 file(s) missing:",
        paste(missing, collapse = "; ")
      )
    )
  }

  project_slug <- .cp_slug(
    project_name
  )

  log_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "04_Model_Diagnostics",
    "Logs"
  )

  dir.create(
    log_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  log_path <- file.path(
    log_dir,
    paste0(
      "stage04_worker_",
      stamp,
      ".log"
    )
  )

  request_path <- tempfile(
    pattern = "stage04_request_",
    fileext = ".rds"
  )

  result_path <- tempfile(
    pattern = "stage04_result_",
    fileext = ".rds"
  )

  on.exit(
    unlink(
      c(
        request_path,
        result_path
      )
    ),
    add = TRUE
  )

  request <- list(

    module_path =
      normalizePath(
        module_path,
        winslash = "/",
        mustWork = TRUE
      ),

    stage04_backend_path =
      normalizePath(
        backend_path,
        winslash = "/",
        mustWork = TRUE
      ),

    app_root =
      normalizePath(
        app_root,
        winslash = "/",
        mustWork = TRUE
      ),

    project_name =
      project_name,

    dataset_name =
      dataset_name,

    n_vpc =
      as.integer(n_vpc),

    seed =
      as.integer(seed)
  )

  saveRDS(
    request,
    request_path
  )

  rscript <- Sys.which(
    "Rscript"
  )

  if (!nzchar(rscript)) {
    stop(
      "Rscript executable could not be located."
    )
  }

  status <- system2(

    command =
      rscript,

    args = c(
      "--vanilla",
      worker_path,
      request_path,
      result_path
    ),

    stdout =
      log_path,

    stderr =
      log_path
  )

  if (
    !identical(
      as.integer(status),
      0L
    ) ||
    !file.exists(result_path)
  ) {

    log_text <- character()

    if (file.exists(log_path)) {

      log_text <- readLines(
        log_path,
        warn = FALSE
      )

      log_text <- tail(
        log_text,
        100
      )
    }

    stop(
      paste(
        c(
          "Isolated Stage 04 worker failed.",
          paste0(
            "Log: ",
            log_path
          ),
          "",
          log_text
        ),
        collapse = "\n"
      )
    )
  }

  result <- readRDS(
    result_path
  )

  result$worker_log <- normalizePath(
    log_path,
    winslash = "/",
    mustWork = TRUE
  )

  result
}


# ============================================================
# ISOLATED STAGE 05 EXECUTION
# ETA / SHRINKAGE / AI HANDOFF
# ============================================================

.cp_run_stage05_isolated <- function(
    app_root,
    project_name,
    dataset_name,
    shrinkage_caution = 20,
    shrinkage_review = 30) {

  worker_path <- file.path(
    app_root,
    "scripts",
    "classical_stage05_worker.R"
  )

  backend_path <- file.path(
    app_root,
    "R",
    "classical_stage05_backend.R"
  )

  module_path <- file.path(
    app_root,
    "R",
    "classical_poppk.R"
  )

  required_files <- c(
    worker_path,
    backend_path,
    module_path
  )

  missing <- required_files[
    !file.exists(required_files)
  ]

  if (length(missing)) {
    stop(
      paste(
        "Required Stage 05 file(s) missing:",
        paste(
          missing,
          collapse = "; "
        )
      )
    )
  }

  project_slug <- .cp_slug(
    project_name
  )

  log_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "05_ETA_Shrinkage",
    "Logs"
  )

  dir.create(
    log_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  log_path <- file.path(
    log_dir,
    paste0(
      "stage05_worker_",
      stamp,
      ".log"
    )
  )

  request_path <- tempfile(
    pattern = "stage05_request_",
    fileext = ".rds"
  )

  result_path <- tempfile(
    pattern = "stage05_result_",
    fileext = ".rds"
  )

  on.exit(
    unlink(
      c(
        request_path,
        result_path
      )
    ),
    add = TRUE
  )

  request <- list(

    module_path =
      normalizePath(
        module_path,
        winslash = "/",
        mustWork = TRUE
      ),

    stage05_backend_path =
      normalizePath(
        backend_path,
        winslash = "/",
        mustWork = TRUE
      ),

    app_root =
      normalizePath(
        app_root,
        winslash = "/",
        mustWork = TRUE
      ),

    project_name =
      project_name,

    dataset_name =
      dataset_name,

    shrinkage_caution =
      as.numeric(
        shrinkage_caution
      ),

    shrinkage_review =
      as.numeric(
        shrinkage_review
      )
  )

  saveRDS(
    request,
    request_path
  )

  rscript <- Sys.which(
    "Rscript"
  )

  if (!nzchar(rscript)) {
    stop(
      "Rscript executable could not be located."
    )
  }

  status <- system2(

    command =
      rscript,

    args = c(
      "--vanilla",
      worker_path,
      request_path,
      result_path
    ),

    stdout =
      log_path,

    stderr =
      log_path
  )

  if (
    !identical(
      as.integer(status),
      0L
    ) ||
    !file.exists(result_path)
  ) {

    log_text <- character()

    if (file.exists(log_path)) {

      log_text <- readLines(
        log_path,
        warn = FALSE
      )

      log_text <- tail(
        log_text,
        100
      )
    }

    stop(
      paste(
        c(
          "Isolated Stage 05 worker failed.",
          paste0(
            "Log: ",
            log_path
          ),
          "",
          log_text
        ),
        collapse = "\n"
      )
    )
  }

  result <- readRDS(
    result_path
  )

  result$worker_log <- normalizePath(
    log_path,
    winslash = "/",
    mustWork = TRUE
  )

  result
}


# ============================================================
# ISOLATED STAGE 06 EXECUTION
# NPDE Qualification
# ============================================================

.cp_run_stage06_isolated <- function(
    app_root,
    project_name,
    dataset_name,
    n_sim = 200,
    seed = 20260816) {

  worker_path <- file.path(
    app_root,
    "scripts",
    "classical_stage06_worker.R"
  )

  backend_path <- file.path(
    app_root,
    "R",
    "classical_stage06_backend.R"
  )

  module_path <- file.path(
    app_root,
    "R",
    "classical_poppk.R"
  )

  required_files <- c(
    worker_path,
    backend_path,
    module_path
  )

  missing <- required_files[
    !file.exists(required_files)
  ]

  if (length(missing)) {
    stop(
      paste(
        "Required Stage 06 file(s) missing:",
        paste(
          missing,
          collapse = "; "
        )
      )
    )
  }


  project_slug <- .cp_slug(
    project_name
  )

  log_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "06_NPDE",
    "Logs"
  )

  dir.create(
    log_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  log_path <- file.path(
    log_dir,
    paste0(
      "stage06_worker_",
      stamp,
      ".log"
    )
  )


  request_path <- tempfile(
    pattern = "stage06_request_",
    fileext = ".rds"
  )

  result_path <- tempfile(
    pattern = "stage06_result_",
    fileext = ".rds"
  )


  on.exit(
    unlink(
      c(
        request_path,
        result_path
      )
    ),
    add = TRUE
  )


  request <- list(

    module_path =
      normalizePath(
        module_path,
        winslash = "/",
        mustWork = TRUE
      ),

    stage06_backend_path =
      normalizePath(
        backend_path,
        winslash = "/",
        mustWork = TRUE
      ),

    app_root =
      normalizePath(
        app_root,
        winslash = "/",
        mustWork = TRUE
      ),

    project_name =
      project_name,

    dataset_name =
      dataset_name,

    n_sim =
      as.integer(
        n_sim
      ),

    seed =
      as.integer(
        seed
      )
  )


  saveRDS(
    request,
    request_path
  )


  rscript <- Sys.which(
    "Rscript"
  )

  if (!nzchar(rscript)) {
    stop(
      "Rscript executable could not be located."
    )
  }


  status <- system2(

    command =
      rscript,

    args = c(
      "--vanilla",
      worker_path,
      request_path,
      result_path
    ),

    stdout =
      log_path,

    stderr =
      log_path
  )


  if (
    !identical(
      as.integer(status),
      0L
    ) ||
    !file.exists(result_path)
  ) {

    log_text <- character()

    if (file.exists(log_path)) {

      log_text <- readLines(
        log_path,
        warn = FALSE
      )

      log_text <- tail(
        log_text,
        100
      )
    }

    stop(
      paste(
        c(
          "Isolated Stage 06 worker failed.",
          paste0(
            "Log: ",
            log_path
          ),
          "",
          log_text
        ),
        collapse = "\n"
      )
    )
  }


  result <- readRDS(
    result_path
  )


  result$worker_log <- normalizePath(
    log_path,
    winslash = "/",
    mustWork = TRUE
  )


  result
}


# ============================================================
# ISOLATED STAGE 07 EXECUTION
# Controlled SCM
# ============================================================

.cp_run_stage07_isolated <- function(
    app_root,
    project_name,
    dataset_name,
    forward_p = 0.05,
    theta_limit = 3,
    candidate_ids = NULL) {

  worker_path <- file.path(
    app_root,
    "scripts",
    "classical_stage07_worker.R"
  )

  backend_path <- file.path(
    app_root,
    "R",
    "classical_stage07_backend.R"
  )

  module_path <- file.path(
    app_root,
    "R",
    "classical_poppk.R"
  )


  required <- c(
    worker_path,
    backend_path,
    module_path
  )

  missing <- required[
    !file.exists(required)
  ]

  if (length(missing)) {

    stop(
      paste(
        "Required Stage 07 file(s) missing:",
        paste(
          missing,
          collapse = "; "
        )
      )
    )
  }


  log_dir <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "07_SCM",
    "Logs"
  )

  dir.create(
    log_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )


  log_path <- file.path(
    log_dir,
    paste0(
      "stage07_worker_",
      stamp,
      ".log"
    )
  )


  request_path <- tempfile(
    pattern = "stage07_request_",
    fileext = ".rds"
  )

  result_path <- tempfile(
    pattern = "stage07_result_",
    fileext = ".rds"
  )


  on.exit(
    unlink(
      c(
        request_path,
        result_path
      )
    ),
    add = TRUE
  )


  request <- list(

    module_path =
      normalizePath(
        module_path,
        winslash = "/",
        mustWork = TRUE
      ),

    stage07_backend_path =
      normalizePath(
        backend_path,
        winslash = "/",
        mustWork = TRUE
      ),

    app_root =
      normalizePath(
        app_root,
        winslash = "/",
        mustWork = TRUE
      ),

    project_name =
      project_name,

    dataset_name =
      dataset_name,

    forward_p =
      as.numeric(
        forward_p
      ),

    theta_limit =
      as.numeric(
        theta_limit
      ),

    candidate_ids =
      candidate_ids
  )


  saveRDS(
    request,
    request_path
  )


  rscript <- Sys.which(
    "Rscript"
  )

  if (!nzchar(rscript)) {
    stop(
      "Rscript executable could not be located."
    )
  }


  status <- system2(

    command =
      rscript,

    args = c(
      "--vanilla",
      worker_path,
      request_path,
      result_path
    ),

    stdout =
      log_path,

    stderr =
      log_path
  )


  if (
    !identical(
      as.integer(status),
      0L
    ) ||
    !file.exists(result_path)
  ) {

    log_text <- character()

    if (file.exists(log_path)) {

      log_text <- tail(
        readLines(
          log_path,
          warn = FALSE
        ),
        120
      )
    }


    stop(
      paste(
        c(
          "Isolated Stage 07 worker failed.",
          paste0(
            "Log: ",
            log_path
          ),
          "",
          log_text
        ),
        collapse = "\n"
      )
    )
  }


  result <- readRDS(
    result_path
  )


  result$worker_log <-
    normalizePath(
      log_path,
      winslash = "/",
      mustWork = TRUE
    )


  result
}
