# ============================================================
# Classical PopPK Stage 06
# NPDE Qualification
#
# Production-app adaptation of the validated Classical NPDE
# workflow.
#
# Scientific principles:
#   * selected Stage 02 fit is the model source of truth
#   * Stage 02 model input is the event-data source of truth
#   * no historical parameter fallbacks are permitted
#   * no dose schedule is assumed
#   * no model refitting is performed
#   * primary NPDE uses ties = FALSE
#   * sensitivity NPDE uses ties = TRUE
#   * Cholesky decorrelation is used
# ============================================================


.cp6_slug <- function(x) {

  if (
    exists(
      ".cp_slug",
      mode = "function"
    )
  ) {
    return(
      .cp_slug(x)
    )
  }

  x <- trimws(
    as.character(x)
  )

  x <- gsub(
    "[^A-Za-z0-9._-]+",
    "_",
    x
  )

  x <- gsub(
    "_+",
    "_",
    x
  )

  x
}


.cp6_require_packages <- function() {

  pkgs <- c(
    "nlmixr2est",
    "npde",
    "ggplot2",
    "yaml"
  )

  missing <- pkgs[
    !vapply(
      pkgs,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]

  if (length(missing)) {
    stop(
      paste(
        "Stage 06 requires package(s):",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }

  invisible(TRUE)
}


.cp6_latest_stage02_run <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .cp6_slug(project_name),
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

  complete <- vapply(
    runs,
    function(run_dir) {

      all(
        file.exists(
          c(
            file.path(
              run_dir,
              "Fits",
              "stage02_selected_fit.rds"
            ),
            file.path(
              run_dir,
              "Tables",
              "stage02_model_input.csv"
            ),
            file.path(
              run_dir,
              "Tables",
              "stage02_selected_model.csv"
            )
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

  info <- file.info(
    runs
  )

  runs[
    order(
      info$mtime,
      decreasing = TRUE
    )
  ][1]
}


.cp6_stage02_inputs <- function(
    app_root,
    project_name) {

  run_dir <-
    .cp6_latest_stage02_run(
      app_root,
      project_name
    )

  if (is.null(run_dir)) {
    stop(
      paste(
        "No complete Stage 02 run was found.",
        "Complete Stage 02 before running NPDE."
      )
    )
  }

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

  selected <- utils::read.csv(
    selected_path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  if (!nrow(selected)) {
    stop(
      "Stage 02 selected-model table is empty."
    )
  }

  list(
    run_dir = run_dir,
    fit_path = fit_path,
    data_path = data_path,
    selected_path = selected_path,
    selected = selected
  )
}


.cp6_extract_fixef <- function(
    fit) {

  fx <- tryCatch(
    nlmixr2est::fixef(fit),
    error = function(e) NULL
  )

  if (is.null(fx)) {
    stop(
      paste(
        "Could not extract fixed effects from",
        "the selected Stage 02 fit."
      )
    )
  }

  fx
}


.cp6_get_named_value <- function(
    x,
    candidates,
    label) {

  for (nm in candidates) {

    if (
      nm %in%
      names(x)
    ) {

      value <-
        suppressWarnings(
          as.numeric(
            x[[nm]]
          )
        )

      if (
        length(value) == 1 &&
        is.finite(value)
      ) {
        return(value)
      }
    }
  }

  stop(
    paste0(
      "Required parameter ",
      label,
      " could not be extracted from the selected fit."
    )
  )
}


.cp6_extract_omega <- function(
    fit) {

  # nlmixr2FitData objects can expose $omega through an
  # accessor even when "omega" is not present in names(fit).
  # Therefore try fit$omega directly first.

  om <-
    tryCatch(
      as.matrix(
        fit$omega
      ),
      error = function(e) NULL
    )

  if (
    is.null(om) ||
    !length(om)
  ) {

    om <-
      tryCatch(
        as.matrix(
          nlmixr2est::omega(
            fit
          )
        ),
        error = function(e) NULL
      )
  }

  if (
    is.null(om) ||
    !length(om) ||
    !nrow(om) ||
    is.null(
      rownames(om)
    )
  ) {

    stop(
      paste(
        "Could not extract an omega matrix",
        "from the selected Stage 02 fit."
      )
    )
  }

  normalized <-
    tolower(
      gsub(
        "[^A-Za-z0-9]+",
        "_",
        rownames(om)
      )
    )

  cl_idx <-
    which(
      normalized %in%
      c(
        "eta_cl",
        "etacl"
      )
    )

  vc_idx <-
    which(
      normalized %in%
      c(
        "eta_vc",
        "eta_v_c",
        "etavc"
      )
    )

  if (
    length(cl_idx) != 1 ||
    length(vc_idx) != 1
  ) {

    stop(
      paste(
        "Stage 06 requires ETA_CL and ETA_VC",
        "omega variances in the selected Stage 02 fit.",
        paste0(
          "Available omega names: ",
          paste(
            rownames(om),
            collapse = ", "
          )
        )
      )
    )
  }

  omega_cl_var <-
    as.numeric(
      om[
        cl_idx,
        cl_idx
      ]
    )

  omega_vc_var <-
    as.numeric(
      om[
        vc_idx,
        vc_idx
      ]
    )

  if (
    !is.finite(
      omega_cl_var
    ) ||
    !is.finite(
      omega_vc_var
    ) ||
    omega_cl_var < 0 ||
    omega_vc_var < 0
  ) {

    stop(
      paste(
        "Stage 02 omega variances are invalid.",
        "NPDE simulation cannot proceed."
      )
    )
  }

  list(
    matrix =
      om,

    omega_cl_var =
      omega_cl_var,

    omega_vc_var =
      omega_vc_var
  )
}


.cp6_extract_parameters <- function(
    fit,
    selected) {

  fx <-
    .cp6_extract_fixef(
      fit
    )

  residual_error <-
    if (
      "residual_error" %in%
      names(selected)
    ) {
      tolower(
        trimws(
          as.character(
            selected$residual_error[1]
          )
        )
      )
    } else {
      NA_character_
    }

  if (
    is.na(residual_error) ||
    residual_error != "proportional"
  ) {

    stop(
      paste(
        "The validated Stage 06 NPDE implementation currently",
        "requires the selected Stage 02 residual-error model",
        "to be proportional.",
        paste0(
          "Selected residual-error model: ",
          residual_error
        )
      )
    )
  }

  tka <-
    .cp6_get_named_value(
      fx,
      c("tka"),
      "tka"
    )

  tcl <-
    .cp6_get_named_value(
      fx,
      c("tcl"),
      "tcl"
    )

  tvc <-
    .cp6_get_named_value(
      fx,
      c("tvc"),
      "tvc"
    )

  tq <-
    .cp6_get_named_value(
      fx,
      c("tq"),
      "tq"
    )

  tvp <-
    .cp6_get_named_value(
      fx,
      c("tvp"),
      "tvp"
    )

  prop_sd <-
    .cp6_get_named_value(
      fx,
      c(
        "prop.sd",
        "prop_sd"
      ),
      "proportional residual SD"
    )

  KA <- exp(tka)
  CL <- exp(tcl)
  Vc <- exp(tvc)
  Q <- exp(tq)
  Vp <- exp(tvp)

  omega <-
    .cp6_extract_omega(
      fit
    )

  values <- c(
    KA,
    CL,
    Vc,
    Q,
    Vp,
    prop_sd,
    omega$omega_cl_var,
    omega$omega_vc_var
  )

  if (
    any(
      !is.finite(
        values
      )
    ) ||
    any(
      values <= 0
    )
  ) {

    stop(
      paste(
        "One or more Stage 06 simulation parameters",
        "are missing, non-finite, or non-positive."
      )
    )
  }

  table <-
    data.frame(

      parameter =
        c(
          "KA",
          "CL",
          "Vc",
          "Q",
          "Vp",
          "prop.sd",
          "omega_eta_cl_var",
          "omega_eta_vc_var"
        ),

      value =
        values,

      source =
        c(
          rep(
            "Stage02_selected_fit_fixef",
            6
          ),
          rep(
            "Stage02_selected_fit_omega",
            2
          )
        ),

      stringsAsFactors =
        FALSE
    )

  list(
    KA = KA,
    CL = CL,
    Vc = Vc,
    Q = Q,
    Vp = Vp,
    prop_sd = prop_sd,
    omega_cl_var =
      omega$omega_cl_var,
    omega_vc_var =
      omega$omega_vc_var,
    residual_error =
      residual_error,
    table =
      table
  )
}


.cp6_prepare_event_data <- function(
    path) {

  x <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  required <- c(
    "ID",
    "TIME",
    "DV",
    "EVID",
    "AMT"
  )

  missing <-
    setdiff(
      required,
      names(x)
    )

  if (length(missing)) {

    stop(
      paste(
        "Stage 02 model input is missing required NPDE columns:",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }

  if (
    !"MDV" %in%
    names(x)
  ) {

    x$MDV <-
      ifelse(
        x$EVID == 1 |
        is.na(
          x$DV
        ),
        1,
        0
      )
  }

  if (
    !"CMT" %in%
    names(x)
  ) {

    x$CMT <-
      ifelse(
        x$EVID == 1,
        1,
        2
      )
  }

  numeric_columns <- c(
    "ID",
    "TIME",
    "DV",
    "EVID",
    "AMT",
    "MDV",
    "CMT"
  )

  for (nm in numeric_columns) {

    x[[nm]] <-
      suppressWarnings(
        as.numeric(
          x[[nm]]
        )
      )
  }

  if (
    any(
      !is.finite(
        x$ID
      )
    ) ||
    any(
      !is.finite(
        x$TIME
      )
    ) ||
    any(
      !is.finite(
        x$EVID
      )
    )
  ) {

    stop(
      paste(
        "Stage 02 model input contains invalid",
        "ID, TIME, or EVID values."
      )
    )
  }

  x <-
    x[
      order(
        x$ID,
        x$TIME,
        -x$EVID
      ),
      ,
      drop = FALSE
    ]

  obs <-
    x[
      x$EVID == 0 &
      x$MDV == 0 &
      is.finite(
        x$DV
      ),
      c(
        "ID",
        "TIME",
        "DV"
      ),
      drop = FALSE
    ]

  dose <-
    x[
      x$EVID == 1 &
      is.finite(
        x$AMT
      ) &
      x$AMT > 0,
      c(
        "ID",
        "TIME",
        "AMT",
        "CMT"
      ),
      drop = FALSE
    ]

  names(dose)[
    names(dose) ==
      "TIME"
  ] <-
    "DOSE_TIME"

  obs <-
    obs[
      order(
        obs$ID,
        obs$TIME
      ),
      ,
      drop = FALSE
    ]

  dose <-
    dose[
      order(
        dose$ID,
        dose$DOSE_TIME
      ),
      ,
      drop = FALSE
    ]

  rownames(obs) <- NULL
  rownames(dose) <- NULL

  if (!nrow(obs)) {
    stop(
      "No observation rows were found for Stage 06 NPDE."
    )
  }

  if (!nrow(dose)) {
    stop(
      "No finite positive dose records were found for Stage 06 NPDE."
    )
  }

  obs$.obs_index <-
    seq_len(
      nrow(obs)
    )

  list(
    full = x,
    obs = obs,
    dose = dose
  )
}


.cp6_validate_fit_design <- function(
    fit,
    obs) {

  fit_data <-
    as.data.frame(
      fit
    )

  required <- c(
    "ID",
    "TIME",
    "DV"
  )

  missing <-
    setdiff(
      required,
      names(fit_data)
    )

  if (length(missing)) {

    stop(
      paste(
        "Selected Stage 02 fit does not expose:",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }

  fit_obs <-
    fit_data[
      is.finite(
        suppressWarnings(
          as.numeric(
            fit_data$DV
          )
        )
      ),
      required,
      drop = FALSE
    ]

  for (nm in required) {

    fit_obs[[nm]] <-
      suppressWarnings(
        as.numeric(
          fit_obs[[nm]]
        )
      )
  }

  fit_obs <-
    fit_obs[
      order(
        fit_obs$ID,
        fit_obs$TIME,
        fit_obs$DV
      ),
      ,
      drop = FALSE
    ]

  obs_cmp <-
    obs[
      order(
        obs$ID,
        obs$TIME,
        obs$DV
      ),
      required,
      drop = FALSE
    ]

  rownames(fit_obs) <- NULL
  rownames(obs_cmp) <- NULL

  if (
    nrow(fit_obs) !=
    nrow(obs_cmp)
  ) {

    stop(
      paste0(
        "Stage 02 fit/data observation-count mismatch: fit=",
        nrow(fit_obs),
        ", event data=",
        nrow(obs_cmp),
        "."
      )
    )
  }

  id_ok <-
    isTRUE(
      all.equal(
        fit_obs$ID,
        obs_cmp$ID,
        tolerance = 0,
        check.attributes = FALSE
      )
    )

  time_ok <-
    isTRUE(
      all.equal(
        fit_obs$TIME,
        obs_cmp$TIME,
        tolerance = 1e-10,
        check.attributes = FALSE
      )
    )

  dv_ok <-
    isTRUE(
      all.equal(
        fit_obs$DV,
        obs_cmp$DV,
        tolerance = 1e-8,
        check.attributes = FALSE
      )
    )

  if (
    !id_ok ||
    !time_ok ||
    !dv_ok
  ) {

    stop(
      paste(
        "Stage 02 selected fit and stage02_model_input.csv",
        "do not represent the same observation dataset.",
        "NPDE simulation was stopped."
      )
    )
  }

  data.frame(
    n_fit_observations =
      nrow(fit_obs),
    n_event_observations =
      nrow(obs_cmp),
    id_match =
      id_ok,
    time_match =
      time_ok,
    dv_match =
      dv_ok,
    overall_match =
      id_ok &&
      time_ok &&
      dv_ok,
    stringsAsFactors =
      FALSE
  )
}


.cp6_oral_2cmt_cp <- function(
    time,
    dose_time,
    dose_amt,
    KA,
    CL,
    Vc,
    Q,
    Vp) {

  dt <- time - dose_time

  if (
    !is.finite(dt) ||
    dt < 0
  ) {
    return(0)
  }

  values <- c(
    dose_amt,
    KA,
    CL,
    Vc,
    Q,
    Vp
  )

  if (
    any(
      !is.finite(
        values
      )
    ) ||
    any(
      values <= 0
    )
  ) {
    return(
      NA_real_
    )
  }

  A <-
    matrix(
      c(
        -KA,
        0,
        0,

        KA,
        -(CL + Q) / Vc,
        Q / Vp,

        0,
        Q / Vc,
        -Q / Vp
      ),
      nrow = 3,
      byrow = TRUE
    )

  eg <- eigen(
    A
  )

  expD <-
    diag(
      exp(
        eg$values * dt
      ),
      nrow = 3
    )

  expA <-
    eg$vectors %*%
    expD %*%
    solve(
      eg$vectors
    )

  amt <-
    Re(
      expA %*%
      c(
        dose_amt,
        0,
        0
      )
    )

  cp <-
    amt[2] /
    Vc

  if (
    !is.finite(cp) ||
    cp < 0
  ) {

    return(
      NA_real_
    )
  }

  as.numeric(
    cp
  )
}


.cp6_subject_prediction <- function(
    time,
    dose_data,
    KA,
    CL,
    Vc,
    Q,
    Vp) {

  prior <-
    dose_data[
      dose_data$DOSE_TIME <= time,
      ,
      drop = FALSE
    ]

  if (!nrow(prior)) {
    return(0)
  }

  values <-
    mapply(
      .cp6_oral_2cmt_cp,
      time =
        rep(
          time,
          nrow(prior)
        ),
      dose_time =
        prior$DOSE_TIME,
      dose_amt =
        prior$AMT,
      MoreArgs =
        list(
          KA = KA,
          CL = CL,
          Vc = Vc,
          Q = Q,
          Vp = Vp
        )
    )

  if (
    any(
      !is.finite(
        values
      )
    )
  ) {
    return(
      NA_real_
    )
  }

  sum(
    values
  )
}


.cp6_simulate <- function(
    obs,
    dose,
    parameters,
    n_sim,
    seed) {

  set.seed(
    as.integer(
      seed
    )
  )

  subject_ids <-
    sort(
      unique(
        obs$ID
      )
    )

  dose_by_id <-
    split(
      dose,
      dose$ID
    )

  obs_by_id <-
    split(
      obs,
      obs$ID
    )

  sim_list <-
    vector(
      "list",
      n_sim
    )

  for (
    sim_id in
    seq_len(
      n_sim
    )
  ) {

    if (
      sim_id %% 25 == 0
    ) {

      cat(
        "  NPDE simulation ",
        sim_id,
        " / ",
        n_sim,
        "\n",
        sep = ""
      )
    }

    subject_list <-
      vector(
        "list",
        length(
          subject_ids
        )
      )

    for (
      j in
      seq_along(
        subject_ids
      )
    ) {

      sid <-
        subject_ids[j]

      dsub <-
        dose_by_id[[as.character(sid)]]

      osub <-
        obs_by_id[[as.character(sid)]]

      if (
        is.null(dsub) ||
        !nrow(dsub) ||
        is.null(osub) ||
        !nrow(osub)
      ) {

        stop(
          paste0(
            "Missing dose or observation data for subject ",
            sid,
            "."
          )
        )
      }

      eta_cl <-
        stats::rnorm(
          1,
          mean = 0,
          sd =
            sqrt(
              parameters$omega_cl_var
            )
        )

      eta_vc <-
        stats::rnorm(
          1,
          mean = 0,
          sd =
            sqrt(
              parameters$omega_vc_var
            )
        )

      CL_i <-
        parameters$CL *
        exp(
          eta_cl
        )

      Vc_i <-
        parameters$Vc *
        exp(
          eta_vc
        )

      ipred <-
        vapply(
          osub$TIME,
          .cp6_subject_prediction,
          numeric(1),
          dose_data = dsub,
          KA = parameters$KA,
          CL = CL_i,
          Vc = Vc_i,
          Q = parameters$Q,
          Vp = parameters$Vp
        )

      dv_sim <-
        ipred *
        (
          1 +
          stats::rnorm(
            length(ipred),
            mean = 0,
            sd =
              parameters$prop_sd
          )
        )

      dv_sim[
        !is.finite(
          dv_sim
        ) |
        dv_sim <= 0
      ] <-
        NA_real_

      subject_list[[j]] <-
        data.frame(

          SIM_ID =
            as.integer(
              sim_id
            ),

          ID =
            as.numeric(
              osub$ID
            ),

          TIME =
            as.numeric(
              osub$TIME
            ),

          .obs_index =
            as.integer(
              osub$.obs_index
            ),

          IPRED_SIM =
            as.numeric(
              ipred
            ),

          DV_SIM =
            as.numeric(
              dv_sim
            ),

          ETA_CL =
            as.numeric(
              eta_cl
            ),

          ETA_VC =
            as.numeric(
              eta_vc
            ),

          stringsAsFactors =
            FALSE
        )
    }

    sim_list[[sim_id]] <-
      do.call(
        rbind,
        subject_list
      )
  }

  sim_source <-
    do.call(
      rbind,
      sim_list
    )

  sim_source <-
    sim_source[
      order(
        sim_source$SIM_ID,
        sim_source$ID,
        sim_source$TIME
      ),
      ,
      drop = FALSE
    ]

  rownames(
    sim_source
  ) <-
    NULL

  expected <-
    as.integer(
      n_sim *
      nrow(obs)
    )

  if (
    nrow(sim_source) !=
    expected
  ) {

    stop(
      paste0(
        "NPDE simulation row-count mismatch. Expected ",
        expected,
        "; obtained ",
        nrow(sim_source),
        "."
      )
    )
  }

  if (
    sum(
      is.finite(
        sim_source$DV_SIM
      )
    ) !=
    expected
  ) {

    stop(
      paste(
        "NPDE simulation did not produce a complete",
        "finite DV_SIM dataset."
      )
    )
  }

  for (
    sim_id in
    seq_len(
      n_sim
    )
  ) {

    cur <-
      sim_source[
        sim_source$SIM_ID ==
          sim_id,
        c(
          "ID",
          "TIME"
        ),
        drop = FALSE
      ]

    rownames(cur) <- NULL

    design <-
      obs[
        ,
        c(
          "ID",
          "TIME"
        ),
        drop = FALSE
      ]

    rownames(design) <- NULL

    if (
      !isTRUE(
        all.equal(
          cur,
          design,
          tolerance = 1e-10,
          check.attributes = FALSE
        )
      )
    ) {

      stop(
        paste0(
          "Simulation ",
          sim_id,
          " does not reproduce the observed ID/TIME design."
        )
      )
    }
  }

  sim_source
}


.cp6_extract_npde <- function(
    object) {

  res <-
    as.data.frame(
      object[
        "results"
      ][
        "res"
      ]
    )

  if (
    !"npde" %in%
    names(res)
  ) {

    stop(
      "NPDE result column was not found."
    )
  }

  res
}


.cp6_extract_gof <- function(
    object) {

  x <-
    npde::gof.test(
      object,
      verbose = FALSE
    )

  p_values <-
    x$p.value

  names(p_values) <-
    trimws(
      names(
        p_values
      )
    )

  get_p <- function(
      pattern) {

    idx <-
      grep(
        pattern,
        names(
          p_values
        ),
        ignore.case = TRUE
      )

    if (!length(idx)) {
      return(
        NA_real_
      )
    }

    as.numeric(
      p_values[
        idx[1]
      ]
    )
  }

  out <-
    data.frame(

      NPDE_MEAN =
        as.numeric(
          x$mean
        ),

      NPDE_SE_MEAN =
        as.numeric(
          x$se.mean
        ),

      NPDE_VARIANCE =
        as.numeric(
          x$var
        ),

      NPDE_SE_VARIANCE =
        as.numeric(
          x$se.var
        ),

      NPDE_SKEWNESS =
        as.numeric(
          x$skewness
        ),

      NPDE_KURTOSIS =
        as.numeric(
          x$kurtosis
        ),

      P_MEAN =
        get_p(
          "t-test"
        ),

      P_VARIANCE =
        get_p(
          "variance"
        ),

      P_NORMALITY =
        get_p(
          "normality"
        ),

      P_GLOBAL =
        get_p(
          "global"
        ),

      N_OBSERVATIONS =
        as.integer(
          x$nobs
        ),

      stringsAsFactors =
        FALSE
    )

  required <- c(
    "NPDE_MEAN",
    "NPDE_VARIANCE",
    "P_GLOBAL"
  )

  if (
    any(
      !is.finite(
        unlist(
          out[
            required
          ],
          use.names = FALSE
        )
      )
    )
  ) {

    stop(
      paste(
        "NPDE goodness-of-fit statistics were incomplete.",
        "Qualification cannot proceed."
      )
    )
  }

  out
}


.cp6_summary_row <- function(
    npde_values,
    analysis) {

  data.frame(

    analysis =
      analysis,

    n_npde =
      length(
        npde_values
      ),

    npde_mean =
      mean(
        npde_values
      ),

    npde_sd =
      stats::sd(
        npde_values
      ),

    npde_variance =
      stats::var(
        npde_values
      ),

    npde_median =
      stats::median(
        npde_values
      ),

    npde_p05 =
      as.numeric(
        stats::quantile(
          npde_values,
          0.05
        )
      ),

    npde_p95 =
      as.numeric(
        stats::quantile(
          npde_values,
          0.95
        )
      ),

    abs_npde_gt_2_n =
      sum(
        abs(
          npde_values
        ) > 2
      ),

    abs_npde_gt_2_pct =
      100 *
      mean(
        abs(
          npde_values
        ) > 2
      ),

    abs_npde_gt_3_n =
      sum(
        abs(
          npde_values
        ) > 3
      ),

    abs_npde_gt_3_pct =
      100 *
      mean(
        abs(
          npde_values
        ) > 3
      ),

    stringsAsFactors =
      FALSE
  )
}


.cp6_save_plot <- function(
    plot,
    path) {

  ggplot2::ggsave(
    filename = path,
    plot = plot,
    width = 7,
    height = 5,
    dpi = 150
  )

  invisible(
    path
  )
}


.cp6_unique_run_dir <- function(
    root) {

  dir.create(
    root,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <-
    format(
      Sys.time(),
      "%Y%m%d_%H%M%S"
    )

  candidate <-
    file.path(
      root,
      paste0(
        "run_",
        stamp
      )
    )

  if (
    !dir.exists(
      candidate
    )
  ) {
    return(
      candidate
    )
  }

  i <- 1L

  repeat {

    alt <-
      paste0(
        candidate,
        "_",
        i
      )

    if (
      !dir.exists(
        alt
      )
    ) {
      return(
        alt
      )
    }

    i <- i + 1L
  }
}


.cp_run_stage06 <- function(
    app_root,
    project_name,
    dataset_name,
    n_sim = 200,
    seed = 20260816) {

  .cp6_require_packages()

  n_sim <-
    as.integer(
      n_sim
    )

  seed <-
    as.integer(
      seed
    )

  if (
    !is.finite(
      n_sim
    ) ||
    n_sim < 2
  ) {
    stop(
      "n_sim must be at least 2."
    )
  }

  if (
    !is.finite(
      seed
    )
  ) {
    stop(
      "A finite NPDE random seed is required."
    )
  }

  input <-
    .cp6_stage02_inputs(
      app_root,
      project_name
    )

  fit <-
    readRDS(
      input$fit_path
    )

  event <-
    .cp6_prepare_event_data(
      input$data_path
    )

  design_qc <-
    .cp6_validate_fit_design(
      fit,
      event$obs
    )

  parameters <-
    .cp6_extract_parameters(
      fit,
      input$selected
    )

  stage_root <-
    file.path(
      app_root,
      "projects",
      .cp6_slug(
        project_name
      ),
      "classical_poppk",
      "06_NPDE"
    )

  output_dir <-
    .cp6_unique_run_dir(
      stage_root
    )

  tables_dir <-
    file.path(
      output_dir,
      "Tables"
    )

  figures_dir <-
    file.path(
      output_dir,
      "Figures"
    )

  sim_dir <-
    file.path(
      output_dir,
      "Simulations"
    )

  models_dir <-
    file.path(
      output_dir,
      "Models"
    )

  for (
    d in
    c(
      tables_dir,
      figures_dir,
      sim_dir,
      models_dir
    )
  ) {

    dir.create(
      d,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }


  # ----------------------------------------------------------
  # Input summary
  # ----------------------------------------------------------

  data_summary <-
    data.frame(

      source_stage02_run =
        input$run_dir,

      source_stage02_fit =
        input$fit_path,

      source_stage02_model_input =
        input$data_path,

      n_total_rows =
        nrow(
          event$full
        ),

      n_subjects =
        length(
          unique(
            event$full$ID
          )
        ),

      n_dose_records =
        nrow(
          event$dose
        ),

      n_observation_records =
        nrow(
          event$obs
        ),

      min_time =
        min(
          event$obs$TIME
        ),

      max_time =
        max(
          event$obs$TIME
        ),

      stringsAsFactors =
        FALSE
    )

  utils::write.csv(
    data_summary,
    file.path(
      tables_dir,
      "stage06_data_summary.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    design_qc,
    file.path(
      tables_dir,
      "stage06_stage02_design_qc.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    parameters$table,
    file.path(
      tables_dir,
      "stage06_parameters.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Simulator smoke test
  # ----------------------------------------------------------

  first_id <-
    sort(
      unique(
        event$obs$ID
      )
    )[1]

  first_obs <-
    event$obs[
      event$obs$ID ==
        first_id,
      ,
      drop = FALSE
    ]

  first_obs <-
    head(
      first_obs,
      3
    )

  first_dose <-
    event$dose[
      event$dose$ID ==
        first_id,
      ,
      drop = FALSE
    ]

  smoke <-
    first_obs[
      ,
      c(
        "ID",
        "TIME",
        "DV"
      ),
      drop = FALSE
    ]

  smoke$IPRED_SMOKE <-
    vapply(
      smoke$TIME,
      .cp6_subject_prediction,
      numeric(1),
      dose_data =
        first_dose,
      KA =
        parameters$KA,
      CL =
        parameters$CL,
      Vc =
        parameters$Vc,
      Q =
        parameters$Q,
      Vp =
        parameters$Vp
    )

  utils::write.csv(
    smoke,
    file.path(
      tables_dir,
      "stage06_simulator_smoke_test.csv"
    ),
    row.names = FALSE
  )

  if (
    any(
      !is.finite(
        smoke$IPRED_SMOKE
      )
    )
  ) {

    stop(
      paste(
        "Stage 06 simulator smoke test",
        "produced non-finite predictions."
      )
    )
  }


  # ----------------------------------------------------------
  # Simulation
  # ----------------------------------------------------------

  cat(
    "\nSimulating ",
    n_sim,
    " replicate datasets for Stage 06 NPDE...\n",
    sep = ""
  )

  sim_source <-
    .cp6_simulate(
      obs =
        event$obs,
      dose =
        event$dose,
      parameters =
        parameters,
      n_sim =
        n_sim,
      seed =
        seed
    )

  sim_long_path <-
    file.path(
      sim_dir,
      "stage06_npde_simulated_observations_long.csv"
    )

  utils::write.csv(
    sim_source,
    sim_long_path,
    row.names = FALSE
  )

  sim_matrix <-
    matrix(
      NA_real_,
      nrow =
        nrow(
          event$obs
        ),
      ncol =
        n_sim
    )

  for (
    s in
    seq_len(
      n_sim
    )
  ) {

    cur <-
      sim_source[
        sim_source$SIM_ID ==
          s,
        ,
        drop = FALSE
      ]

    sim_matrix[
      ,
      s
    ] <-
      cur$DV_SIM
  }

  sim_matrix <-
    data.frame(
      .obs_index =
        event$obs$.obs_index,
      sim_matrix,
      check.names = FALSE
    )

  names(
    sim_matrix
  )[
    -1
  ] <-
    sprintf(
      "sim_%03d",
      seq_len(
        n_sim
      )
    )

  sim_matrix_path <-
    file.path(
      sim_dir,
      "stage06_npde_simulated_observations_matrix.csv"
    )

  utils::write.csv(
    sim_matrix,
    sim_matrix_path,
    row.names = FALSE
  )

  simulation_summary <-
    data.frame(

      n_sim_requested =
        n_sim,

      n_simulated_rows =
        nrow(
          sim_source
        ),

      n_observed_rows =
        nrow(
          event$obs
        ),

      expected_simulated_rows =
        n_sim *
        nrow(
          event$obs
        ),

      simulation_complete =
        nrow(
          sim_source
        ) ==
        n_sim *
        nrow(
          event$obs
        ),

      finite_ipred_simulated_rows =
        sum(
          is.finite(
            sim_source$IPRED_SIM
          )
        ),

      finite_dv_simulated_rows =
        sum(
          is.finite(
            sim_source$DV_SIM
          )
        ),

      missing_dv_simulated_rows =
        sum(
          !is.finite(
            sim_source$DV_SIM
          )
        ),

      stringsAsFactors =
        FALSE
    )

  utils::write.csv(
    simulation_summary,
    file.path(
      tables_dir,
      "stage06_simulation_summary.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # NPDE primary + ties sensitivity
  # ----------------------------------------------------------

  obs_npde <-
    data.frame(
      ID =
        event$obs$ID,
      TIME =
        event$obs$TIME,
      DV =
        event$obs$DV
    )

  sim_npde <-
    data.frame(
      ID =
        sim_source$ID,
      TIME =
        sim_source$TIME,
      DV_SIM =
        sim_source$DV_SIM
    )

  set.seed(
    seed
  )

  npde_primary <-
    npde::autonpde(
      namobs = obs_npde,
      namsim = sim_npde,
      iid = "ID",
      ix = "TIME",
      iy = "DV",
      boolsave = FALSE,
      calc.npde = TRUE,
      calc.npd = FALSE,
      cens.method = "omit",
      decorr.method = "cholesky",
      ties = FALSE,
      verbose = FALSE
    )

  primary_results <-
    .cp6_extract_npde(
      npde_primary
    )

  if (
    nrow(
      primary_results
    ) !=
    nrow(
      event$obs
    ) ||
    any(
      !is.finite(
        primary_results$npde
      )
    )
  ) {

    stop(
      paste(
        "Primary NPDE did not produce finite",
        "values for all observations."
      )
    )
  }

  primary_gof <-
    .cp6_extract_gof(
      npde_primary
    )

  primary_gof$ANALYSIS <-
    "PRIMARY_TIES_FALSE"

  primary_gof <-
    primary_gof[
      c(
        "ANALYSIS",
        setdiff(
          names(primary_gof),
          "ANALYSIS"
        )
      )
    ]

  set.seed(
    seed
  )

  npde_ties <-
    npde::autonpde(
      namobs = obs_npde,
      namsim = sim_npde,
      iid = "ID",
      ix = "TIME",
      iy = "DV",
      boolsave = FALSE,
      calc.npde = TRUE,
      calc.npd = FALSE,
      cens.method = "omit",
      decorr.method = "cholesky",
      ties = TRUE,
      verbose = FALSE
    )

  ties_results <-
    .cp6_extract_npde(
      npde_ties
    )

  if (
    nrow(
      ties_results
    ) !=
    nrow(
      event$obs
    ) ||
    any(
      !is.finite(
        ties_results$npde
      )
    )
  ) {

    stop(
      paste(
        "Sensitivity NPDE did not produce finite",
        "values for all observations."
      )
    )
  }

  ties_gof <-
    .cp6_extract_gof(
      npde_ties
    )

  ties_gof$ANALYSIS <-
    "SENSITIVITY_TIES_TRUE"

  ties_gof <-
    ties_gof[
      c(
        "ANALYSIS",
        setdiff(
          names(ties_gof),
          "ANALYSIS"
        )
      )
    ]

  saveRDS(
    npde_primary,
    file.path(
      sim_dir,
      "stage06_npde_primary.rds"
    )
  )

  saveRDS(
    npde_ties,
    file.path(
      sim_dir,
      "stage06_npde_ties_sensitivity.rds"
    )
  )


  # ----------------------------------------------------------
  # Summaries
  # ----------------------------------------------------------

  diagnostic_data <-
    event$obs

  extra_columns <-
    intersect(
      c(
        "ypred",
        "ycomp",
        "pd",
        "ydobs",
        "npde"
      ),
      names(
        primary_results
      )
    )

  for (
    nm in
    extra_columns
  ) {

    diagnostic_data[[nm]] <-
      primary_results[[nm]]
  }

  pred_sim_mean <-
    rowMeans(
      as.matrix(
        sim_matrix[
          ,
          -1,
          drop = FALSE
        ]
      )
    )

  diagnostic_data$pred_sim_mean <-
    pred_sim_mean

  primary_summary <-
    .cp6_summary_row(
      diagnostic_data$npde,
      "primary_ties_false"
    )

  ties_summary <-
    .cp6_summary_row(
      ties_results$npde,
      "sensitivity_ties_true"
    )

  primary_summary$mean_test_p_value <-
    primary_gof$P_MEAN

  primary_summary$variance_test_p_value <-
    primary_gof$P_VARIANCE

  primary_summary$shapiro_normality_p_value <-
    primary_gof$P_NORMALITY

  primary_summary$global_test_p_value <-
    primary_gof$P_GLOBAL

  ties_summary$mean_test_p_value <-
    ties_gof$P_MEAN

  ties_summary$variance_test_p_value <-
    ties_gof$P_VARIANCE

  ties_summary$shapiro_normality_p_value <-
    ties_gof$P_NORMALITY

  ties_summary$global_test_p_value <-
    ties_gof$P_GLOBAL

  npde_summary <-
    rbind(
      primary_summary,
      ties_summary
    )

  trend_summary <-
    data.frame(

      npde_vs_time_spearman =
        suppressWarnings(
          stats::cor(
            diagnostic_data$npde,
            diagnostic_data$TIME,
            method = "spearman"
          )
        ),

      npde_vs_pred_spearman =
        suppressWarnings(
          stats::cor(
            diagnostic_data$npde,
            diagnostic_data$pred_sim_mean,
            method = "spearman"
          )
        ),

      stringsAsFactors =
        FALSE
    )


  # ----------------------------------------------------------
  # Validated project interpretation rules
  # ----------------------------------------------------------

  primary_mean <-
    primary_summary$npde_mean[1]

  primary_var <-
    primary_summary$npde_variance[1]

  primary_abs_gt3 <-
    primary_summary$abs_npde_gt_3_pct[1]

  primary_p_global <-
    primary_summary$global_test_p_value[1]

  flags <-
    data.frame(

      diagnostic_item =
        c(
          "NPDE values computed for all observations",
          "NPDE mean near zero",
          "NPDE variance near one",
          "Primary global test not severely rejected",
          "Extreme NPDE > 3 not excessive",
          "NPDE trend over time not meaningful",
          "NPDE trend over prediction not meaningful"
        ),

      value =
        c(
          paste0(
            primary_summary$n_npde[1],
            "/",
            nrow(
              event$obs
            )
          ),
          sprintf(
            "%.4f",
            primary_mean
          ),
          sprintf(
            "%.4f",
            primary_var
          ),
          sprintf(
            "%.4f",
            primary_p_global
          ),
          sprintf(
            "%.2f%%",
            primary_abs_gt3
          ),
          sprintf(
            "%.4f",
            trend_summary$npde_vs_time_spearman[1]
          ),
          sprintf(
            "%.4f",
            trend_summary$npde_vs_pred_spearman[1]
          )
        ),

      review_rule =
        c(
          "Review/fail if computed NPDE count is less than observation count",
          "Review if absolute mean > 0.10",
          "Review if variance < 0.80 or > 1.25",
          "Review if global p-value < 0.01",
          "Review if > 1% of observations have absolute NPDE > 3",
          "Review if absolute Spearman correlation > 0.20",
          "Review if absolute Spearman correlation > 0.20"
        ),

      flag_for_review =
        c(
          primary_summary$n_npde[1] !=
            nrow(
              event$obs
            ),
          abs(
            primary_mean
          ) > 0.10,
          primary_var < 0.80 ||
            primary_var > 1.25,
          primary_p_global < 0.01,
          primary_abs_gt3 > 1,
          abs(
            trend_summary$npde_vs_time_spearman[1]
          ) > 0.20,
          abs(
            trend_summary$npde_vs_pred_spearman[1]
          ) > 0.20
        ),

      stringsAsFactors =
        FALSE
    )

  n_flags <-
    sum(
      flags$flag_for_review,
      na.rm = TRUE
    )

  overall_pass <-
    identical(
      as.integer(
        n_flags
      ),
      0L
    )

  overall_status <-
    if (
      overall_pass
    ) {
      "PASS"
    } else {
      "REVIEW"
    }

  selected_candidate <-
    if (
      "candidate_id" %in%
      names(
        input$selected
      )
    ) {
      as.character(
        input$selected$candidate_id[1]
      )
    } else {
      NA_character_
    }

  interpretation <-
    data.frame(

      item =
        c(
          "stage_status",
          "model",
          "selected_stage02_candidate",
          "selected_stage02_fit",
          "selected_stage02_model_input",
          "n_simulations",
          "seed",
          "primary_ties_handling",
          "sensitivity_ties_handling",
          "decorrelation",
          "n_observations",
          "n_subjects",
          "n_npde_primary",
          "n_diagnostic_flags",
          "overall_npde_qualification"
        ),

      result =
        c(
          "COMPLETE",
          "Oral_2CMT",
          selected_candidate,
          input$fit_path,
          input$data_path,
          as.character(
            n_sim
          ),
          as.character(
            seed
          ),
          "FALSE",
          "TRUE",
          "cholesky",
          as.character(
            nrow(
              event$obs
            )
          ),
          as.character(
            length(
              unique(
                event$obs$ID
              )
            )
          ),
          as.character(
            primary_summary$n_npde[1]
          ),
          as.character(
            n_flags
          ),
          overall_status
        ),

      stringsAsFactors =
        FALSE
    )


  # ----------------------------------------------------------
  # Save tables
  # ----------------------------------------------------------

  utils::write.csv(
    diagnostic_data,
    file.path(
      tables_dir,
      "stage06_npde_observation_level.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    npde_summary,
    file.path(
      tables_dir,
      "stage06_npde_summary.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    rbind(
      primary_gof,
      ties_gof
    ),
    file.path(
      tables_dir,
      "stage06_npde_gof_tests.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    trend_summary,
    file.path(
      tables_dir,
      "stage06_npde_trend_summary.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    flags,
    file.path(
      tables_dir,
      "stage06_npde_diagnostic_flags.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    interpretation,
    file.path(
      tables_dir,
      "stage06_npde_interpretation.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Figures
  # ----------------------------------------------------------

  p_hist <-
    ggplot2::ggplot(
      diagnostic_data,
      ggplot2::aes(
        x = npde
      )
    ) +
    ggplot2::geom_histogram(
      bins = 30
    ) +
    ggplot2::labs(
      title =
        "Classical Oral 2CMT NPDE Distribution",
      x =
        "NPDE",
      y =
        "Count"
    ) +
    ggplot2::theme_bw()

  p_qq <-
    ggplot2::ggplot(
      diagnostic_data,
      ggplot2::aes(
        sample = npde
      )
    ) +
    ggplot2::stat_qq() +
    ggplot2::stat_qq_line() +
    ggplot2::labs(
      title =
        "Classical Oral 2CMT NPDE QQ Plot",
      x =
        "Theoretical quantiles",
      y =
        "Observed quantiles"
    ) +
    ggplot2::theme_bw()

  p_time <-
    ggplot2::ggplot(
      diagnostic_data,
      ggplot2::aes(
        x = TIME,
        y = npde
      )
    ) +
    ggplot2::geom_point(
      alpha = 0.5
    ) +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = 2
    ) +
    ggplot2::geom_smooth(
      se = FALSE
    ) +
    ggplot2::labs(
      title =
        "Classical Oral 2CMT NPDE vs Time",
      x =
        "Time",
      y =
        "NPDE"
    ) +
    ggplot2::theme_bw()

  p_pred <-
    ggplot2::ggplot(
      diagnostic_data,
      ggplot2::aes(
        x = pred_sim_mean,
        y = npde
      )
    ) +
    ggplot2::geom_point(
      alpha = 0.5
    ) +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = 2
    ) +
    ggplot2::geom_smooth(
      se = FALSE
    ) +
    ggplot2::labs(
      title =
        "Classical Oral 2CMT NPDE vs Simulated Mean Prediction",
      x =
        "Simulated mean prediction",
      y =
        "NPDE"
    ) +
    ggplot2::theme_bw()

  figure_paths <-
    c(
      distribution =
        file.path(
          figures_dir,
          "stage06_npde_distribution.png"
        ),
      qq =
        file.path(
          figures_dir,
          "stage06_npde_qq.png"
        ),
      time =
        file.path(
          figures_dir,
          "stage06_npde_vs_time.png"
        ),
      prediction =
        file.path(
          figures_dir,
          "stage06_npde_vs_prediction.png"
        )
    )

  .cp6_save_plot(
    p_hist,
    figure_paths[
      "distribution"
    ]
  )

  .cp6_save_plot(
    p_qq,
    figure_paths[
      "qq"
    ]
  )

  .cp6_save_plot(
    p_time,
    figure_paths[
      "time"
    ]
  )

  .cp6_save_plot(
    p_pred,
    figure_paths[
      "prediction"
    ]
  )


  # ----------------------------------------------------------
  # Specification + README
  # ----------------------------------------------------------

  spec <-
    list(

      stage =
        "06 NPDE",

      project =
        project_name,

      dataset =
        dataset_name,

      structural_model =
        "Oral 2CMT first-order absorption",

      selected_stage02_candidate =
        selected_candidate,

      selected_stage02_run =
        input$run_dir,

      selected_stage02_fit =
        input$fit_path,

      selected_stage02_model_input =
        input$data_path,

      simulation =
        list(
          n_simulations =
            n_sim,
          seed =
            seed,
          iiv =
            c(
              "ETA_CL",
              "ETA_VC"
            ),
          residual_error =
            "proportional"
        ),

      npde =
        list(
          primary_ties =
            FALSE,
          sensitivity_ties =
            TRUE,
          decorrelation =
            "cholesky"
        ),

      project_interpretation_rules =
        list(
          absolute_mean_review =
            0.10,
          variance_lower_review =
            0.80,
          variance_upper_review =
            1.25,
          global_p_review =
            0.01,
          absolute_npde_gt3_percent_review =
            1,
          absolute_spearman_review =
            0.20
        ),

      overall_status =
        overall_status
    )

  yaml::write_yaml(
    spec,
    file.path(
      models_dir,
      "stage06_npde_spec.yml"
    )
  )

  readme <-
    c(
      "# Classical PopPK Stage 06 - NPDE",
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
        "Selected model: ",
        selected_candidate
      ),
      paste0(
        "Simulations: ",
        n_sim
      ),
      paste0(
        "Seed: ",
        seed
      ),
      "",
      paste0(
        "Overall NPDE qualification: ",
        overall_status
      ),
      "",
      "Primary analysis uses ties = FALSE.",
      "Sensitivity analysis uses ties = TRUE.",
      "NPDE decorrelation uses Cholesky.",
      "",
      paste(
        "Diagnostic thresholds are project-specific",
        "interpretation rules carried forward from the",
        "validated Classical NPDE workflow; they are not",
        "presented as universal regulatory criteria."
      )
    )

  writeLines(
    readme,
    file.path(
      output_dir,
      "README.md"
    )
  )


  # ----------------------------------------------------------
  # Output manifest
  # ----------------------------------------------------------

  files <-
    list.files(
      output_dir,
      recursive = TRUE,
      full.names = FALSE
    )

  manifest <-
    data.frame(

      path =
        files,

      type =
        ifelse(
          grepl(
            "^Tables/",
            files
          ),
          "table",
          ifelse(
            grepl(
              "^Figures/",
              files
            ),
            "figure",
            ifelse(
              grepl(
                "^Simulations/",
                files
              ),
              "simulation_or_npde_object",
              ifelse(
                grepl(
                  "^Models/",
                  files
                ),
                "model_specification",
                "other"
              )
            )
          )
        ),

      stringsAsFactors =
        FALSE
    )

  utils::write.csv(
    manifest,
    file.path(
      output_dir,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Return object
  # ----------------------------------------------------------

  list(

    selected_candidate =
      selected_candidate,

    residual_error =
      parameters$residual_error,

    selected_stage02_run =
      input$run_dir,

    selected_fit_path =
      input$fit_path,

    selected_model_input_path =
      input$data_path,

    n_sim =
      n_sim,

    seed =
      seed,

    data_summary =
      data_summary,

    design_qc =
      design_qc,

    parameters =
      parameters$table,

    simulation_summary =
      simulation_summary,

    npde_summary =
      npde_summary,

    gof_tests =
      rbind(
        primary_gof,
        ties_gof
      ),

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
      normalizePath(
        output_dir,
        winslash = "/",
        mustWork = TRUE
      )
  )
}
