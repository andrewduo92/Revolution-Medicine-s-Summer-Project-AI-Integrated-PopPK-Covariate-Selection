# ============================================================
# Classical PopPK Stage 02
# IIV / RUV / FOCEI candidate evaluation
#
# Adapted from the validated Oral 2CMT base-model workflow.
#
# Important production-app differences:
#   * active application dataset is used
#   * saved Model Setup supplies PK starting values
#   * no simulation-truth columns are used
#   * user-specified ETA/RUV starting values are honored
#   * lowest BIC among valid FOCEI candidates remains the
#     production selection rule
# ============================================================


.cp2_slug <- function(x) {
  x <- gsub("[^A-Za-z0-9_]+", "_", x)
  x <- gsub("_+", "_", x)
  gsub("^_|_$", "", x)
}


.cp2_normalize_iiv <- function(x) {

  out <- c(
    CL_VC = "CL_Vc",
    CL_VC_Q_VP = "CL_Vc_Q_Vp",
    CL_VC_Q_VP_KA = "CL_Vc_Q_Vp_KA",
    CL_Vc = "CL_Vc",
    CL_Vc_Q_Vp = "CL_Vc_Q_Vp",
    CL_Vc_Q_Vp_KA = "CL_Vc_Q_Vp_KA"
  )

  ans <- unname(out[x])

  if (any(is.na(ans))) {
    stop(
      "Unsupported IIV structure: ",
      paste(x[is.na(ans)], collapse = ", ")
    )
  }

  ans
}


.cp2_safe_fit_stat <- function(
    fit,
    stat = c("objf", "aic", "bic")) {

  stat <- match.arg(stat)

  if (inherits(fit, "failed_fit")) {
    return(NA_real_)
  }

  out <- tryCatch(
    {
      if (stat == "objf") {

        if (!is.null(fit$objf)) {
          fit$objf
        } else if (!is.null(fit$objective)) {
          fit$objective
        } else {
          NA_real_
        }

      } else if (stat == "aic") {

        AIC(fit)

      } else {

        BIC(fit)
      }
    },
    error = function(e) {
      NA_real_
    }
  )

  as.numeric(out)[1]
}


.cp2_extract_fixed <- function(fit) {

  empty <- data.frame(
    KA_est = NA_real_,
    CL_est = NA_real_,
    Vc_est = NA_real_,
    Q_est = NA_real_,
    Vp_est = NA_real_,
    prop_sd_est = NA_real_,
    add_sd_est = NA_real_,
    stringsAsFactors = FALSE
  )

  if (inherits(fit, "failed_fit")) {
    return(empty)
  }

  fx <- tryCatch(
    nlmixr2est::fixef(fit),
    error = function(e) NULL
  )

  if (is.null(fx)) {
    return(empty)
  }

  exp_param <- function(name) {

    if (
      name %in% names(fx) &&
      is.finite(fx[[name]])
    ) {
      return(
        exp(
          as.numeric(fx[[name]])
        )
      )
    }

    NA_real_
  }


  raw_param <- function(name) {

    if (
      name %in% names(fx) &&
      is.finite(fx[[name]])
    ) {
      return(
        as.numeric(fx[[name]])
      )
    }

    NA_real_
  }


  data.frame(
    KA_est = exp_param("tka"),
    CL_est = exp_param("tcl"),
    Vc_est = exp_param("tvc"),
    Q_est = exp_param("tq"),
    Vp_est = exp_param("tvp"),
    prop_sd_est = raw_param("prop.sd"),
    add_sd_est = raw_param("add.sd"),
    stringsAsFactors = FALSE
  )
}


.cp2_fit_validity <- function(fit) {

  if (inherits(fit, "failed_fit")) {

    return(
      list(
        valid = FALSE,
        notes = paste0(
          "fit_failed: ",
          fit$error
        )
      )
    )
  }


  params <- .cp2_extract_fixed(fit)

  notes <- character()


  check_range <- function(
      value,
      lower,
      upper,
      label) {

    if (!is.finite(value)) {
      return(
        paste0(
          label,
          "_nonfinite"
        )
      )
    }

    if (
      value <= lower ||
      value >= upper
    ) {
      return(
        paste0(
          label,
          "_out_of_range_",
          signif(
            value,
            4
          )
        )
      )
    }

    NA_character_
  }


  range_notes <- c(

    check_range(
      params$KA_est,
      0.1,
      5,
      "KA"
    ),

    check_range(
      params$CL_est,
      0.5,
      20,
      "CL"
    ),

    check_range(
      params$Vc_est,
      2,
      100,
      "Vc"
    ),

    check_range(
      params$Q_est,
      0.1,
      20,
      "Q"
    ),

    check_range(
      params$Vp_est,
      2,
      150,
      "Vp"
    )
  )


  if (
    is.finite(
      params$prop_sd_est
    )
  ) {

    range_notes <- c(
      range_notes,

      check_range(
        params$prop_sd_est,
        0.001,
        1,
        "prop_sd"
      )
    )
  }


  if (
    is.finite(
      params$add_sd_est
    )
  ) {

    range_notes <- c(
      range_notes,

      check_range(
        params$add_sd_est,
        0.0001,
        10,
        "add_sd"
      )
    )
  }


  range_notes <-
    range_notes[
      !is.na(
        range_notes
      )
    ]


  notes <- c(
    notes,
    range_notes
  )


  valid <-
    length(notes) == 0


  list(
    valid = valid,

    notes =
      if (valid) {
        "valid"
      } else {
        paste(
          notes,
          collapse = "; "
        )
      }
  )
}


.cp2_build_model <- function(
    initial,
    iiv_structure,
    residual_error,
    eta_sd = 0.20,
    prop_sd = 0.15,
    add_sd = 0.10) {

  iiv_structure <-
    .cp2_normalize_iiv(
      iiv_structure
    )[1]


  residual_error <-
    match.arg(
      residual_error,
      c(
        "proportional",
        "additive",
        "combined"
      )
    )


  required_initial <- c(
    "KA",
    "CL",
    "VC",
    "Q",
    "VP"
  )


  missing_initial <-
    setdiff(
      required_initial,
      names(initial)
    )


  if (
    length(
      missing_initial
    )
  ) {
    stop(
      "Missing Model Setup starting value(s): ",
      paste(
        missing_initial,
        collapse = ", "
      )
    )
  }


  init_values <-
    unlist(
      initial[
        required_initial
      ],
      use.names = TRUE
    )


  if (
    any(
      !is.finite(
        init_values
      )
    ) ||
    any(
      init_values <= 0
    )
  ) {
    stop(
      paste(
        "All structural PK starting values",
        "must be finite and > 0."
      )
    )
  }


  if (
    !is.finite(eta_sd) ||
    eta_sd <= 0
  ) {
    stop(
      "Initial ETA SD must be > 0."
    )
  }


  eta_var <-
    eta_sd^2


  has_eta_cl <-
    iiv_structure %in%
    c(
      "CL_Vc",
      "CL_Vc_Q_Vp",
      "CL_Vc_Q_Vp_KA"
    )


  has_eta_vc <-
    has_eta_cl


  has_eta_q <-
    iiv_structure %in%
    c(
      "CL_Vc_Q_Vp",
      "CL_Vc_Q_Vp_KA"
    )


  has_eta_vp <-
    has_eta_q


  has_eta_ka <-
    identical(
      iiv_structure,
      "CL_Vc_Q_Vp_KA"
    )


  ini_lines <- c(

    sprintf(
      "tka <- %.15g",
      log(initial$KA)
    ),

    sprintf(
      "tcl <- %.15g",
      log(initial$CL)
    ),

    sprintf(
      "tvc <- %.15g",
      log(initial$VC)
    ),

    sprintf(
      "tq <- %.15g",
      log(initial$Q)
    ),

    sprintf(
      "tvp <- %.15g",
      log(initial$VP)
    )
  )


  omega_lines <- character()


  if (has_eta_ka) {
    omega_lines <- c(
      omega_lines,
      sprintf(
        "eta_ka ~ %.15g",
        eta_var
      )
    )
  }


  if (has_eta_cl) {
    omega_lines <- c(
      omega_lines,
      sprintf(
        "eta_cl ~ %.15g",
        eta_var
      )
    )
  }


  if (has_eta_vc) {
    omega_lines <- c(
      omega_lines,
      sprintf(
        "eta_vc ~ %.15g",
        eta_var
      )
    )
  }


  if (has_eta_q) {
    omega_lines <- c(
      omega_lines,
      sprintf(
        "eta_q ~ %.15g",
        eta_var
      )
    )
  }


  if (has_eta_vp) {
    omega_lines <- c(
      omega_lines,
      sprintf(
        "eta_vp ~ %.15g",
        eta_var
      )
    )
  }


  residual_lines <- switch(

    residual_error,

    proportional =
      sprintf(
        "prop.sd <- %.15g",
        prop_sd
      ),

    additive =
      sprintf(
        "add.sd <- %.15g",
        add_sd
      ),

    combined =
      c(
        sprintf(
          "prop.sd <- %.15g",
          prop_sd
        ),
        sprintf(
          "add.sd <- %.15g",
          add_sd
        )
      )
  )


  model_lines <- c(

    if (has_eta_ka) {
      "KA <- exp(tka + eta_ka)"
    } else {
      "KA <- exp(tka)"
    },

    if (has_eta_cl) {
      "CL <- exp(tcl + eta_cl)"
    } else {
      "CL <- exp(tcl)"
    },

    if (has_eta_vc) {
      "Vc <- exp(tvc + eta_vc)"
    } else {
      "Vc <- exp(tvc)"
    },

    if (has_eta_q) {
      "Q <- exp(tq + eta_q)"
    } else {
      "Q <- exp(tq)"
    },

    if (has_eta_vp) {
      "Vp <- exp(tvp + eta_vp)"
    } else {
      "Vp <- exp(tvp)"
    }
  )


  residual_model_line <- switch(

    residual_error,

    proportional =
      "cp ~ prop(prop.sd)",

    additive =
      "cp ~ add(add.sd)",

    combined =
      paste(
        "cp ~ add(add.sd)",
        "+ prop(prop.sd)"
      )
  )


  ode_lines <- c(
    "k10 <- CL / Vc",
    "k12 <- Q / Vc",
    "k21 <- Q / Vp",
    "d/dt(depot) = -KA * depot",
    paste(
      "d/dt(centr) = KA * depot",
      "- k10 * centr",
      "- k12 * centr",
      "+ k21 * peri"
    ),
    paste(
      "d/dt(peri) =",
      "k12 * centr",
      "- k21 * peri"
    ),
    "cp = centr / Vc",
    residual_model_line
  )


  model_text <- paste0(

    "function() {\n",

    "  ini({\n",

    paste0(
      "    ",
      c(
        ini_lines,
        omega_lines,
        residual_lines
      ),
      collapse = "\n"
    ),

    "\n  })\n",

    "  model({\n",

    paste0(
      "    ",
      c(
        model_lines,
        ode_lines
      ),
      collapse = "\n"
    ),

    "\n  })\n",

    "}"
  )


  cat(
    "\nGenerated Stage 02 model:\n",
    model_text,
    "\n\n"
  )


  eval(
    parse(
      text = model_text
    )
  )
}


.cp2_fit_candidate <- function(
    candidate_id,
    iiv_structure,
    residual_error,
    model_data,
    initial,
    eta_sd,
    prop_sd,
    add_sd,
    fits_dir) {

  description <- paste(
    "FOCEI",
    residual_error,
    "error; IIV",
    iiv_structure
  )


  cat("\n")
  cat("============================================================\n")
  cat("CLASSICAL POPPK STAGE 02 CANDIDATE\n")
  cat("Candidate:", candidate_id, "\n")
  cat("IIV:", iiv_structure, "\n")
  cat("RUV:", residual_error, "\n")
  cat("============================================================\n")


  model_fun <- .cp2_build_model(
    initial = initial,
    iiv_structure = iiv_structure,
    residual_error = residual_error,
    eta_sd = eta_sd,
    prop_sd = prop_sd,
    add_sd = add_sd
  )


  start_time <- Sys.time()


  fit <- tryCatch(
    {
      nlmixr2est::nlmixr2(
        model_fun,
        model_data,
        est = "focei",
        control =
          nlmixr2est::foceiControl(
            print = 1,
            maxOuterIterations = 5000,
            maxInnerIterations = 1000,
            seed = 20260706
          )
      )
    },
    error = function(e) {

      structure(
        list(
          error =
            conditionMessage(e)
        ),
        class = "failed_fit"
      )
    }
  )


  finish_time <- Sys.time()


  runtime_min <-
    as.numeric(
      difftime(
        finish_time,
        start_time,
        units = "mins"
      )
    )


  fit_file <- file.path(
    fits_dir,
    paste0(
      .cp2_slug(
        candidate_id
      ),
      ".rds"
    )
  )


  saveRDS(
    fit,
    fit_file
  )


  params <-
    .cp2_extract_fixed(
      fit
    )


  validity <-
    .cp2_fit_validity(
      fit
    )


  result <- data.frame(

    candidate_id =
      candidate_id,

    description =
      description,

    estimator =
      "focei",

    iiv_structure =
      iiv_structure,

    residual_error =
      residual_error,

    fit_success =
      !inherits(
        fit,
        "failed_fit"
      ),

    fit_valid =
      validity$valid,

    fit_validity_notes =
      validity$notes,

    error_message =
      if (
        inherits(
          fit,
          "failed_fit"
        )
      ) {
        fit$error
      } else {
        NA_character_
      },

    OBJF =
      .cp2_safe_fit_stat(
        fit,
        "objf"
      ),

    AIC =
      .cp2_safe_fit_stat(
        fit,
        "aic"
      ),

    BIC =
      .cp2_safe_fit_stat(
        fit,
        "bic"
      ),

    runtime_min =
      runtime_min,

    fit_file =
      fit_file,

    stringsAsFactors = FALSE
  )


  result <-
    cbind(
      result,
      params
    )


  cat(
    "Fit success:",
    result$fit_success,
    "\n"
  )

  cat(
    "Fit valid:",
    result$fit_valid,
    "\n"
  )

  cat(
    "OBJF:",
    result$OBJF,
    "\n"
  )

  cat(
    "AIC:",
    result$AIC,
    "\n"
  )

  cat(
    "BIC:",
    result$BIC,
    "\n"
  )

  cat(
    "Runtime:",
    round(
      runtime_min,
      2
    ),
    "min\n"
  )


  list(
    fit = fit,
    result = result
  )
}


.cp_run_stage02 <- function(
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

  if (!length(iiv_structures)) {
    stop(
      "Select at least one IIV structure."
    )
  }


  if (!length(ruv_structures)) {
    stop(
      "Select at least one RUV structure."
    )
  }


  iiv_structures <-
    unique(
      .cp2_normalize_iiv(
        iiv_structures
      )
    )


  allowed_ruv <- c(
    "proportional",
    "additive",
    "combined"
  )


  if (
    any(
      !ruv_structures %in%
      allowed_ruv
    )
  ) {
    stop(
      "Unsupported RUV structure."
    )
  }


  if (
    is.null(
      model_setup_path
    )
  ) {

    model_setup_path <-
      .cp_latest_model_setup(
        app_root =
          app_root,
        project_name =
          project_name
      )
  }


  if (
    is.null(
      model_setup_path
    ) ||
    !file.exists(
      model_setup_path
    )
  ) {
    stop(
      paste(
        "A saved Model Setup is required",
        "before Stage 02."
      )
    )
  }


  initial <-
    .cp_read_initial(
      model_setup_path
    )


  model_data <-
    .cp_standardize_data(
      data,
      mapping
    )


  project_slug <-
    .cp_slug(
      project_name
    )


  stamp <-
    format(
      Sys.time(),
      "%Y%m%d_%H%M%S"
    )


  output_dir <- file.path(
    app_root,
    "projects",
    project_slug,
    "classical_poppk",
    "02_IIV_RUV_FOCEI",
    paste0(
      "run_",
      stamp
    )
  )


  fits_dir <-
    file.path(
      output_dir,
      "Fits"
    )


  tables_dir <-
    file.path(
      output_dir,
      "Tables"
    )


  models_dir <-
    file.path(
      output_dir,
      "Models"
    )


  dir.create(
    fits_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  dir.create(
    models_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  utils::write.csv(
    model_data,
    file.path(
      tables_dir,
      "stage02_model_input.csv"
    ),
    row.names = FALSE
  )


  candidate_plan <-
    expand.grid(
      residual_error =
        ruv_structures,
      iiv_structure =
        iiv_structures,
      stringsAsFactors = FALSE
    )


  candidate_plan$candidate_id <-
    paste(
      "FOCEi",
      candidate_plan$residual_error,
      candidate_plan$iiv_structure,
      sep = "__"
    )


  candidate_plan$description <-
    paste(
      "FOCEi",
      candidate_plan$residual_error,
      "error; IIV",
      candidate_plan$iiv_structure
    )


  candidate_plan$estimator <-
    "focei"


  candidate_plan <-
    candidate_plan[
      ,
      c(
        "candidate_id",
        "description",
        "estimator",
        "iiv_structure",
        "residual_error"
      )
    ]


  utils::write.csv(
    candidate_plan,
    file.path(
      tables_dir,
      "stage02_candidate_plan.csv"
    ),
    row.names = FALSE
  )


  results <-
    vector(
      "list",
      nrow(
        candidate_plan
      )
    )


  for (
    i in seq_len(
      nrow(
        candidate_plan
      )
    )
  ) {

    candidate <-
      candidate_plan[
        i,
        ,
        drop = FALSE
      ]


    out <-
      .cp2_fit_candidate(

        candidate_id =
          candidate$candidate_id,

        iiv_structure =
          candidate$iiv_structure,

        residual_error =
          candidate$residual_error,

        model_data =
          model_data,

        initial =
          initial,

        eta_sd =
          eta_sd,

        prop_sd =
          prop_sd,

        add_sd =
          add_sd,

        fits_dir =
          fits_dir
      )


    results[[i]] <-
      out$result
  }


  comparison <-
    do.call(
      rbind,
      results
    )


  valid <-
    comparison[
      comparison$fit_success &
      comparison$fit_valid &
      is.finite(
        comparison$BIC
      ),
      ,
      drop = FALSE
    ]


  if (!nrow(valid)) {

    utils::write.csv(
      comparison,
      file.path(
        tables_dir,
        "stage02_candidate_comparison.csv"
      ),
      row.names = FALSE
    )

    stop(
      paste(
        "No valid FOCEI candidates were",
        "available for Stage 02 selection."
      )
    )
  }


  valid <-
    valid[
      order(
        valid$BIC,
        valid$AIC
      ),
      ,
      drop = FALSE
    ]


  selected <-
    valid[
      1,
      ,
      drop = FALSE
    ]


  best_bic <-
    selected$BIC[1]


  best_aic <-
    min(
      valid$AIC,
      na.rm = TRUE
    )


  comparison$delta_BIC <-
    comparison$BIC -
    best_bic


  comparison$delta_AIC <-
    comparison$AIC -
    best_aic


  comparison$selected <-
    comparison$candidate_id ==
    selected$candidate_id[1]


  comparison <-
    comparison[
      order(
        !comparison$selected,
        comparison$BIC
      ),
      ,
      drop = FALSE
    ]


  selected <-
    comparison[
      comparison$selected,
      ,
      drop = FALSE
    ]


  selected$selection_rule <-
    paste(
      "Lowest BIC among valid",
      "FOCEI candidates"
    )


  selected_fit_path <- file.path(
    fits_dir,
    "stage02_selected_fit.rds"
  )


  copied <-
    file.copy(
      selected$fit_file[1],
      selected_fit_path,
      overwrite = TRUE
    )


  if (!copied) {
    stop(
      "Could not copy selected Stage 02 fit."
    )
  }


  selected$selected_fit_file <-
    selected_fit_path


  utils::write.csv(
    comparison,
    file.path(
      tables_dir,
      "stage02_candidate_comparison.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    selected,
    file.path(
      tables_dir,
      "stage02_selected_model.csv"
    ),
    row.names = FALSE
  )


  model_spec <- list(

    stage =
      "02 IIV / RUV / FOCEI",

    project =
      project_name,

    dataset =
      dataset_name,

    model_setup =
      model_setup_path,

    structural_model =
      "Oral 2CMT first-order absorption",

    estimator =
      "FOCEI",

    selected_iiv_candidates =
      as.list(
        iiv_structures
      ),

    selected_ruv_candidates =
      as.list(
        ruv_structures
      ),

    initial_eta_sd =
      eta_sd,

    initial_eta_variance =
      eta_sd^2,

    initial_prop_sd =
      prop_sd,

    initial_add_sd =
      add_sd,

    selection_rule =
      paste(
        "Lowest BIC among valid",
        "FOCEI candidates"
      ),

    selected_candidate =
      selected$candidate_id[1]
  )


  yaml::write_yaml(
    model_spec,
    file.path(
      models_dir,
      "stage02_model_spec.yml"
    )
  )


  manifest <-
    data.frame(

      artifact = c(
        "candidate_plan",
        "candidate_comparison",
        "selected_model",
        "selected_fit",
        "model_spec"
      ),

      path = c(
        file.path(
          tables_dir,
          "stage02_candidate_plan.csv"
        ),
        file.path(
          tables_dir,
          "stage02_candidate_comparison.csv"
        ),
        file.path(
          tables_dir,
          "stage02_selected_model.csv"
        ),
        selected_fit_path,
        file.path(
          models_dir,
          "stage02_model_spec.yml"
        )
      ),

      stringsAsFactors = FALSE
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

    comparison =
      comparison,

    selected =
      selected,

    selected_fit_path =
      selected_fit_path,

    output_dir =
      output_dir,

    model_setup_path =
      model_setup_path,

    candidate_count =
      nrow(
        candidate_plan
      )
  )
}
