# ============================================================
# Comparison / Reporting - SCM-Informed Classical Model
#
# Purpose:
#   Fit scientist-selected Stage 07 SCM relationships
#   simultaneously against the frozen Stage 02 Classical model.
#
# Stage 07 itself remains unchanged and authoritative for
# controlled single-covariate screening.
# ============================================================


.cscm_require_backends <- function(app_root) {

  # Stage 07 uses shared helpers such as .cp_slug() that are
  # normally already available in the running Shiny app.
  if (
    !exists(
      ".cp_slug",
      mode = "function",
      inherits = TRUE
    )
  ) {

    source(
      file.path(
        app_root,
        "R",
        "classical_poppk.R"
      ),
      local = .GlobalEnv
    )
  }


  backends <- list(

    stage07 = list(
      file = "classical_stage07_backend.R",
      sentinel = ".cp7_prepare_stage07"
    ),

    stage04 = list(
      file = "classical_stage04_backend.R",
      sentinel = ".cp4_gof_analysis"
    ),

    stage05 = list(
      file = "classical_stage05_backend.R",
      sentinel = ".cp5_extract_subject_etas"
    )
  )


  for (x in backends) {

    if (
      !exists(
        x$sentinel,
        mode = "function",
        inherits = TRUE
      )
    ) {

      source(
        file.path(
          app_root,
          "R",
          x$file
        ),
        local = .GlobalEnv
      )
    }
  }


  invisible(TRUE)
}


.cscm_slug <- function(x) {

  x <- trimws(
    as.character(x)[1]
  )

  x <- gsub(
    "[^A-Za-z0-9._-]+",
    "_",
    x
  )

  gsub(
    "^_+|_+$",
    "",
    x
  )
}


.cscm_unique_run_dir <- function(root) {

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
        i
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


.cscm_theta_name <- function(
    covariate,
    parameter) {

  paste0(
    "theta_",
    tolower(
      gsub(
        "[^A-Za-z0-9]+",
        "_",
        covariate
      )
    ),
    "_",
    tolower(parameter)
  )
}


.cscm_validate_selection <- function(
    candidate_plan,
    selected_ids) {

  selected_ids <- unique(
    as.character(
      selected_ids
    )
  )

  if (!length(selected_ids)) {
    stop(
      "Select at least one Stage 07 SCM relationship."
    )
  }


  if (
    is.null(candidate_plan) ||
    !nrow(candidate_plan)
  ) {
    stop(
      "Stage 07 candidate plan is empty."
    )
  }


  keep <-
    as.character(
      candidate_plan$candidate_id
    ) %in%
    selected_ids


  selected <-
    candidate_plan[
      keep,
      ,
      drop = FALSE
    ]


  missing_ids <- setdiff(
    selected_ids,
    as.character(
      selected$candidate_id
    )
  )


  if (length(missing_ids)) {

    stop(
      "Unknown Stage 07 candidate ID(s): ",
      paste(
        missing_ids,
        collapse = ", "
      )
    )
  }


  if (
    "test_candidate" %in%
    names(selected)
  ) {

    bad <- selected[
      !selected$test_candidate,
      ,
      drop = FALSE
    ]


    if (nrow(bad)) {

      stop(
        paste(
          "One or more selected relationships are not",
          "validated Stage 07 candidates."
        )
      )
    }
  }


  allowed_parameters <- c(
    "cl",
    "vc"
  )


  bad_parameter <-
    !tolower(
      as.character(
        selected$parameter
      )
    ) %in%
    allowed_parameters


  if (any(bad_parameter)) {

    stop(
      "Only CL and Vc SCM relationships are supported."
    )
  }


  selected
}


.cscm_build_model <- function(
    parameters,
    selected) {

  p <- parameters$values


  selected$parameter <-
    tolower(
      as.character(
        selected$parameter
      )
    )


  selected$theta_name <-
    mapply(
      .cscm_theta_name,
      covariate =
        selected$covariate,
      parameter =
        selected$parameter,
      USE.NAMES = FALSE
    )


  if (
    anyDuplicated(
      selected$theta_name
    )
  ) {

    stop(
      "Selected SCM relationships produced duplicate theta names."
    )
  }


  theta_ini <-
    paste0(
      "    ",
      selected$theta_name,
      " <- 0.001\n",
      collapse = ""
    )


  cl_rows <-
    selected[
      selected$parameter == "cl",
      ,
      drop = FALSE
    ]


  vc_rows <-
    selected[
      selected$parameter == "vc",
      ,
      drop = FALSE
    ]


  cl_cov <- ""

  if (nrow(cl_rows)) {

    cl_cov <-
      paste0(
        " + ",
        paste(
          paste0(
            cl_rows$theta_name,
            " * ",
            cl_rows$covariate_model_column
          ),
          collapse = " + "
        )
      )
  }


  vc_cov <- ""

  if (nrow(vc_rows)) {

    vc_cov <-
      paste0(
        " + ",
        paste(
          paste0(
            vc_rows$theta_name,
            " * ",
            vc_rows$covariate_model_column
          ),
          collapse = " + "
        )
      )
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


  list(
    model =
      eval(
        parse(
          text = text
        )
      ),

    model_text =
      text,

    selected =
      selected
  )
}


.cscm_fixed_effect_table <- function(
    fit,
    selected) {

  fixed <-
    nlmixr2est::fixef(
      fit
    )


  fixed <-
    suppressWarnings(
      as.numeric(
        fixed
      )
    )


  names(fixed) <-
    names(
      nlmixr2est::fixef(
        fit
      )
    )


  theta_rows <- lapply(
    seq_len(
      nrow(selected)
    ),
    function(i) {

      theta_name <-
        selected$theta_name[i]


      data.frame(
        candidate_id =
          selected$candidate_id[i],

        parameter =
          selected$parameter[i],

        covariate =
          selected$covariate[i],

        covariate_model_column =
          selected$covariate_model_column[i],

        theta =
          theta_name,

        estimate =
          if (
            theta_name %in%
            names(fixed)
          ) {
            fixed[[theta_name]]
          } else {
            NA_real_
          },

        stringsAsFactors = FALSE
      )
    }
  )


  do.call(
    rbind,
    theta_rows
  )
}


.cscm_metric_table <- function(
    stage02_fit,
    base_repeat_fit,
    scm_fit) {

  metric <- function(
      fit,
      type) {

    .cp7_safe_metric(
      fit,
      type
    )
  }


  stage02_objf <-
    metric(
      stage02_fit,
      "objf"
    )

  repeat_objf <-
    metric(
      base_repeat_fit,
      "objf"
    )

  scm_objf <-
    metric(
      scm_fit,
      "objf"
    )


  stage02_aic <-
    metric(
      stage02_fit,
      "AIC"
    )

  repeat_aic <-
    metric(
      base_repeat_fit,
      "AIC"
    )

  scm_aic <-
    metric(
      scm_fit,
      "AIC"
    )


  stage02_bic <-
    metric(
      stage02_fit,
      "BIC"
    )

  repeat_bic <-
    metric(
      base_repeat_fit,
      "BIC"
    )

  scm_bic <-
    metric(
      scm_fit,
      "BIC"
    )


  data.frame(

    metric = c(
      "OBJF",
      "AIC",
      "BIC"
    ),

    stage02_saved = c(
      stage02_objf,
      stage02_aic,
      stage02_bic
    ),

    scm_base_repeat = c(
      repeat_objf,
      repeat_aic,
      repeat_bic
    ),

    scm_informed = c(
      scm_objf,
      scm_aic,
      scm_bic
    ),

    improvement_vs_base_repeat = c(
      repeat_objf - scm_objf,
      repeat_aic - scm_aic,
      repeat_bic - scm_bic
    ),

    stringsAsFactors = FALSE
  )
}


.cscm_joint_test <- function(
    base_repeat_fit,
    scm_fit,
    n_covariates) {

  base_objf <-
    .cp7_safe_metric(
      base_repeat_fit,
      "objf"
    )


  scm_objf <-
    .cp7_safe_metric(
      scm_fit,
      "objf"
    )


  delta_objf <-
    base_objf -
    scm_objf


  df <-
    as.integer(
      n_covariates
    )


  p_value <-
    if (
      is.finite(delta_objf) &&
      delta_objf > 0 &&
      is.finite(df) &&
      df > 0
    ) {

      1 -
      stats::pchisq(
        delta_objf,
        df = df
      )

    } else {

      1
    }


  data.frame(

    n_covariate_effects =
      df,

    base_repeat_objf =
      base_objf,

    scm_informed_objf =
      scm_objf,

    delta_objf =
      delta_objf,

    lrt_df =
      df,

    joint_lrt_p_value =
      p_value,

    stringsAsFactors = FALSE
  )
}


# ============================================================
# SCM-informed NPDE
#
# Uses nlmixr2 vpcSim() simulations from the actual fitted
# SCM-informed model and the CRAN npde implementation.
#
# This is Comparison/Reporting evidence. It does not overwrite
# Classical Stage 06.
# ============================================================

.cscm_manifest <- function(root) {

  files <- list.files(
    root,
    recursive = TRUE,
    full.names = TRUE
  )


  files <- files[
    file.info(files)$isdir %in%
    FALSE
  ]


  if (!length(files)) {

    return(
      data.frame(
        file = character(),
        size_bytes = numeric(),
        stringsAsFactors = FALSE
      )
    )
  }


  data.frame(

    file =
      sub(
        paste0(
          "^",
          normalizePath(
            root,
            winslash = "/",
            mustWork = TRUE
          ),
          "/"
        ),
        "",
        normalizePath(
          files,
          winslash = "/",
          mustWork = TRUE
        )
      ),

    size_bytes =
      file.info(files)$size,

    stringsAsFactors = FALSE
  )
}


.cscm_run <- function(
    app_root,
    project_name,
    selected_candidate_ids,
    n_vpc = 200,
    vpc_seed = 20260819) {

  .cscm_require_backends(
    app_root
  )


  .cp7_require_packages()


  prepared <-
    .cp7_prepare_stage07(
      app_root,
      project_name
    )


  selected <-
    .cscm_validate_selection(
      prepared$test_candidates,
      selected_candidate_ids
    )


  parameters <-
    .cp7_extract_parameters(
      prepared$stage02$fit
    )


  # Refit the covariate-free model using the same Stage 07
  # model builder and FOCEI control as the SCM-informed model.
  # This is the statistical reference for Delta OBJF.

  base_repeat <-
    .cp7_fit_base(
      prepared,
      parameters
    )


  built <-
    .cscm_build_model(
      parameters,
      selected
    )


  n_fixed <-
    6L +
    nrow(selected)


  scm_fit <-
    .cp7_safe_fit(
      built$model,
      prepared$data,
      n_fixed = n_fixed
    )


  if (
    !inherits(
      scm_fit,
      "nlmixr2FitCore"
    )
  ) {

    msg <-
      if (
        inherits(
          scm_fit,
          "error"
        )
      ) {
        conditionMessage(
          scm_fit
        )
      } else {
        "unknown fitting failure"
      }


    stop(
      paste(
        "SCM-informed multivariable fit failed:",
        msg
      )
    )
  }


  project_slug <-
    .cscm_slug(
      project_name
    )


  stage_root <- file.path(
    app_root,
    "projects",
    project_slug,
    "comparison_reporting",
    "01_SCM_Informed"
  )


  output_dir <-
    .cscm_unique_run_dir(
      stage_root
    )


  fits_dir <-
    file.path(
      output_dir,
      "Fits"
    )

  models_dir <-
    file.path(
      output_dir,
      "Models"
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

  simulations_dir <-
    file.path(
      output_dir,
      "Simulations"
    )


  dirs <- c(
    fits_dir,
    models_dir,
    tables_dir,
    figures_dir,
    simulations_dir
  )


  invisible(
    lapply(
      dirs,
      dir.create,
      recursive = TRUE,
      showWarnings = FALSE
    )
  )


  saveRDS(
    base_repeat$fit,
    file.path(
      fits_dir,
      "scm_base_repeat_fit.rds"
    )
  )


  saveRDS(
    scm_fit,
    file.path(
      fits_dir,
      "scm_informed_fit.rds"
    )
  )


  writeLines(
    built$model_text,
    file.path(
      models_dir,
      "scm_informed_model.R"
    )
  )


  selected_out <-
    built$selected


  utils::write.csv(
    selected_out,
    file.path(
      tables_dir,
      "scm_selected_relationships.csv"
    ),
    row.names = FALSE
  )


  theta_table <-
    .cscm_fixed_effect_table(
      scm_fit,
      selected_out
    )


  utils::write.csv(
    theta_table,
    file.path(
      tables_dir,
      "scm_covariate_effect_estimates.csv"
    ),
    row.names = FALSE
  )


  comparison <-
    .cscm_metric_table(
      stage02_fit =
        prepared$stage02$fit,
      base_repeat_fit =
        base_repeat$fit,
      scm_fit =
        scm_fit
    )


  utils::write.csv(
    comparison,
    file.path(
      tables_dir,
      "scm_model_comparison.csv"
    ),
    row.names = FALSE
  )


  joint_test <-
    .cscm_joint_test(
      base_repeat_fit =
        base_repeat$fit,
      scm_fit =
        scm_fit,
      n_covariates =
        nrow(selected_out)
    )


  utils::write.csv(
    joint_test,
    file.path(
      tables_dir,
      "scm_joint_lrt.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # ETA / shrinkage
  # ----------------------------------------------------------

  eta_extract <-
    .cp5_extract_subject_etas(
      scm_fit
    )


  eta_data <-
    eta_extract$data


  eta_targets <-
    setdiff(
      names(
        eta_data
      ),
      "ID"
    )


  eta_summary <-
    .cp5_eta_summary(
      eta_data,
      eta_targets
    )


  shrinkage <-
    .cp5_shrinkage(
      scm_fit,
      eta_data,
      eta_targets
    )


  utils::write.csv(
    eta_data,
    file.path(
      tables_dir,
      "scm_subject_eta_estimates.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    eta_summary,
    file.path(
      tables_dir,
      "scm_eta_summary.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    shrinkage,
    file.path(
      tables_dir,
      "scm_eta_shrinkage.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # GOF
  # ----------------------------------------------------------

  fit_table <-
    .cp4_observation_fit_table(
      scm_fit
    )


  gof <-
    .cp4_gof_analysis(
      fit_table =
        fit_table,
      tables_dir =
        tables_dir,
      figures_dir =
        figures_dir
    )


  # ----------------------------------------------------------
  # VPC
  # ----------------------------------------------------------

  vpc <-
    .cp4_vpc_analysis(
      selected_fit =
        scm_fit,
      fit_table =
        fit_table,
      n_vpc =
        as.integer(
          n_vpc
        ),
      seed =
        as.integer(
          vpc_seed
        ),
      tables_dir =
        tables_dir,
      figures_dir =
        figures_dir,
      simulations_dir =
        simulations_dir
    )


  # ----------------------------------------------------------
  # NPDE
  readme <- c(

    "SCM-Informed Classical Model",

    "",

    paste0(
      "Project: ",
      project_name
    ),

    paste0(
      "Generated: ",
      format(
        Sys.time(),
        "%Y-%m-%d %H:%M:%S %Z"
      )
    ),

    "",

    paste0(
      "Selected relationships: ",
      nrow(
        selected_out
      )
    ),

    "",

    paste(
      "This model was fitted after Classical Stage 08 using",
      "scientist-selected Stage 07 screening relationships."
    ),

    paste(
      "The original Classical Stage 01-08 workflow was not",
      "modified or overwritten."
    ),

    "",

    paste(
      "Positive improvement values in scm_model_comparison.csv",
      "mean the SCM-informed model has a lower OBJF/AIC/BIC",
      "than the Original Classical model."
    )
  )


  writeLines(
    readme,
    file.path(
      output_dir,
      "README.txt"
    )
  )


  manifest <-
    .cscm_manifest(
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

    output_dir =
      output_dir,

    fit =
      scm_fit,

    base_repeat_fit =
      base_repeat$fit,

    selected_relationships =
      selected_out,

    theta_estimates =
      theta_table,

    comparison =
      comparison,

    joint_test =
      joint_test,

    eta_summary =
      eta_summary,

    shrinkage =
      shrinkage,

    fit_table =
      fit_table,

    gof =
      gof,

    vpc =
      vpc,
    npde_status =
      "NOT RUN - handled by comparison_scm_npde.R"
  )
}
