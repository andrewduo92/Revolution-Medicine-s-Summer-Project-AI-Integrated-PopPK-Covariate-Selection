# ============================================================
# Classical PopPK Stage 03
# Parameter Uncertainty
#
# Inputs:
#   * latest Stage 02 selected FOCEI fit
#   * active project dataset
#
# Analyses:
#   A. covariance-based parameter precision
#   B. subject-level nonparametric bootstrap
#   C. parameter stability assessment
#
# Production-app adaptation:
#   * no simulation-truth columns are used
#   * bootstrap starts from the selected project fit
# ============================================================


.cp3_or <- function(x, y) {
  if (
    is.null(x) ||
    length(x) == 0 ||
    is.na(x[1])
  ) {
    return(y)
  }

  x
}


.cp3_latest_stage02_run <- function(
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

  info <- file.info(runs)

  runs[
    order(
      info$mtime,
      decreasing = TRUE
    )
  ][1]
}


.cp3_selected_stage02_fit <- function(
    app_root,
    project_name) {

  run_dir <- .cp3_latest_stage02_run(
    app_root,
    project_name
  )

  if (is.null(run_dir)) {
    return(NULL)
  }

  fit_path <- file.path(
    run_dir,
    "Fits",
    "stage02_selected_fit.rds"
  )

  if (!file.exists(fit_path)) {
    return(NULL)
  }

  fit_path
}


.cp3_selected_stage02_summary <- function(
    app_root,
    project_name) {

  run_dir <- .cp3_latest_stage02_run(
    app_root,
    project_name
  )

  if (is.null(run_dir)) {
    return(NULL)
  }

  path <- file.path(
    run_dir,
    "Tables",
    "stage02_selected_model.csv"
  )

  if (!file.exists(path)) {
    return(NULL)
  }

  utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}


# ------------------------------------------------------------
# FIXED / RESIDUAL PARAMETER EXTRACTION
# ------------------------------------------------------------

.cp3_extract_parameters <- function(fit) {

  fx <- tryCatch(
    nlmixr2est::fixef(fit),
    error = function(e) numeric()
  )

  get_theta <- function(name) {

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


  rows <- data.frame(
    parameter = c(
      "KA",
      "CL",
      "Vc",
      "Q",
      "Vp"
    ),

    estimate = c(
      exp(get_theta("tka")),
      exp(get_theta("tcl")),
      exp(get_theta("tvc")),
      exp(get_theta("tq")),
      exp(get_theta("tvp"))
    ),

    parameter_type =
      "fixed_effect",

    stringsAsFactors = FALSE
  )


  if ("prop.sd" %in% names(fx)) {

    rows <- rbind(
      rows,

      data.frame(
        parameter =
          "prop.sd",

        estimate =
          get_theta("prop.sd"),

        parameter_type =
          "residual_error",

        stringsAsFactors = FALSE
      )
    )
  }


  if ("add.sd" %in% names(fx)) {

    rows <- rbind(
      rows,

      data.frame(
        parameter =
          "add.sd",

        estimate =
          get_theta("add.sd"),

        parameter_type =
          "residual_error",

        stringsAsFactors = FALSE
      )
    )
  }


  omega <- tryCatch(
    fit$omega,
    error = function(e) NULL
  )


  if (
    !is.null(omega) &&
    length(omega)
  ) {

    omega <-
      as.matrix(
        omega
      )


    if (
      nrow(omega) &&
      ncol(omega)
    ) {

      rn <- rownames(omega)

      if (is.null(rn)) {
        rn <- paste0(
          "eta",
          seq_len(
            nrow(omega)
          )
        )
      }


      omega_rows <-
        data.frame(

          parameter =
            paste0(
              "omega_",
              rn,
              "_var"
            ),

          estimate =
            as.numeric(
              diag(omega)
            ),

          parameter_type =
            "iiv_variance",

          stringsAsFactors = FALSE
        )


      rows <- rbind(
        rows,
        omega_rows
      )
    }
  }


  rows
}


# ------------------------------------------------------------
# COVARIANCE-BASED PRECISION
#
# Prefer fit$parFixedDf.  This is the actual nlmixr2
# population parameter table containing SE/%RSE information.
# ------------------------------------------------------------

.cp3_precision_table <- function(fit) {

  x <- tryCatch(
    fit$parFixedDf,
    error = function(e) NULL
  )


  if (
    is.null(x) ||
    !nrow(
      as.data.frame(x)
    )
  ) {

    x <- tryCatch(
      fit$parFixed,
      error = function(e) NULL
    )
  }


  if (is.null(x)) {

    return(
      data.frame(
        note =
          "Population parameter precision table unavailable.",
        stringsAsFactors = FALSE
      )
    )
  }


  out <-
    as.data.frame(
      x,
      check.names = FALSE
    )


  rn <- rownames(out)


  if (
    !is.null(rn) &&
    !identical(
      rn,
      as.character(
        seq_len(
          nrow(out)
        )
      )
    )
  ) {

    out <- cbind(
      Parameter = rn,
      out,
      row.names = NULL
    )
  }


  out
}


.cp3_covariance_diagnostics <- function(fit) {

  cov_method <- tryCatch(
    as.character(
      fit$covMethod
    )[1],
    error = function(e) NA_character_
  )


  condition_cov <- tryCatch(
    as.numeric(
      fit$conditionNumberCov
    )[1],
    error = function(e) NA_real_
  )


  condition_cor <- tryCatch(
    as.numeric(
      fit$conditionNumberCor
    )[1],
    error = function(e) NA_real_
  )


  cov_matrix <- tryCatch(
    as.matrix(
      fit$cov
    ),
    error = function(e) NULL
  )


  covariance_available <-
    !is.null(cov_matrix) &&
    length(cov_matrix) > 0 &&
    all(
      is.finite(
        cov_matrix
      )
    )


  data.frame(

    covariance_available =
      covariance_available,

    covariance_method =
      cov_method,

    condition_number_covariance =
      condition_cov,

    condition_number_correlation =
      condition_cor,

    stringsAsFactors = FALSE
  )
}


.cp3_parameter_correlation <- function(fit) {

  cov_matrix <- tryCatch(
    as.matrix(
      fit$cov
    ),
    error = function(e) NULL
  )


  if (
    is.null(cov_matrix) ||
    !length(cov_matrix)
  ) {

    return(
      data.frame()
    )
  }


  cor_matrix <- tryCatch(
    stats::cov2cor(
      cov_matrix
    ),
    error = function(e) NULL
  )


  if (is.null(cor_matrix)) {
    return(
      data.frame()
    )
  }


  out <- as.data.frame(
    cor_matrix,
    check.names = FALSE
  )


  out <- cbind(
    Parameter =
      rownames(
        cor_matrix
      ),
    out,
    row.names = NULL
  )


  out
}


# ------------------------------------------------------------
# BOOTSTRAP DATASET
#
# Resample SUBJECTS with replacement, preserving every
# longitudinal record belonging to the sampled subject.
# ------------------------------------------------------------

.cp3_make_bootstrap_dataset <- function(
    model_data) {

  ids <- unique(
    model_data$ID
  )


  sampled_ids <- sample(
    ids,
    size = length(ids),
    replace = TRUE
  )


  pieces <- vector(
    "list",
    length(
      sampled_ids
    )
  )


  for (
    i in seq_along(
      sampled_ids
    )
  ) {

    old_id <-
      sampled_ids[[i]]


    d <- model_data[
      model_data$ID ==
        old_id,
      ,
      drop = FALSE
    ]


    # New sequential IDs are required because the same
    # original subject may appear more than once.
    d$ID <- i


    pieces[[i]] <- d
  }


  out <- do.call(
    rbind,
    pieces
  )


  rownames(out) <- NULL


  out <- out[
    order(
      out$ID,
      out$TIME,
      -out$EVID
    ),
    ,
    drop = FALSE
  ]


  out
}


# ------------------------------------------------------------
# BOOTSTRAP MODEL STARTS
#
# Structural/residual starts come from the Stage 02 selected
# fit rather than from simulation truth.
# ------------------------------------------------------------

.cp3_selected_fit_initial <- function(
    fit,
    selected_row,
    fallback_eta_sd = 0.20) {

  params <-
    .cp3_extract_parameters(
      fit
    )


  get_est <- function(name) {

    x <- params$estimate[
      params$parameter ==
        name
    ]

    if (!length(x)) {
      return(NA_real_)
    }

    as.numeric(
      x[1]
    )
  }


  initial <- list(

    KA = get_est("KA"),
    CL = get_est("CL"),
    VC = get_est("Vc"),
    Q = get_est("Q"),
    VP = get_est("Vp")
  )


  omega_rows <-
    params[
      params$parameter_type ==
        "iiv_variance" &
      is.finite(
        params$estimate
      ) &
      params$estimate > 0,
      ,
      drop = FALSE
    ]


  eta_sd <-
    fallback_eta_sd


  if (nrow(omega_rows)) {

    eta_sd <-
      sqrt(
        stats::median(
          omega_rows$estimate,
          na.rm = TRUE
        )
      )
  }


  prop_sd <-
    get_est(
      "prop.sd"
    )


  if (
    !is.finite(
      prop_sd
    ) ||
    prop_sd <= 0
  ) {
    prop_sd <- 0.15
  }


  add_sd <-
    get_est(
      "add.sd"
    )


  if (
    !is.finite(
      add_sd
    ) ||
    add_sd <= 0
  ) {
    add_sd <- 0.10
  }


  list(

    initial =
      initial,

    eta_sd =
      eta_sd,

    prop_sd =
      prop_sd,

    add_sd =
      add_sd,

    iiv_structure =
      selected_row$iiv_structure[1],

    residual_error =
      selected_row$residual_error[1]
  )
}


# ------------------------------------------------------------
# ONE BOOTSTRAP REPLICATE
# ------------------------------------------------------------

.cp3_run_one_bootstrap <- function(
    bootstrap_id,
    model_data,
    start,
    control) {

  cat(
    "\nBootstrap replicate",
    bootstrap_id,
    "\n"
  )


  boot_data <-
    .cp3_make_bootstrap_dataset(
      model_data
    )


  model_fun <-
    .cp2_build_model(

      initial =
        start$initial,

      iiv_structure =
        start$iiv_structure,

      residual_error =
        start$residual_error,

      eta_sd =
        start$eta_sd,

      prop_sd =
        start$prop_sd,

      add_sd =
        start$add_sd
    )


  fit <- tryCatch(
    {

      nlmixr2est::nlmixr2(
        model_fun,
        boot_data,
        est = "focei",
        control = control
      )

    },

    error = function(e) {

      structure(
        list(
          error =
            conditionMessage(e)
        ),
        class =
          "failed_bootstrap_fit"
      )
    }
  )


  if (
    inherits(
      fit,
      "failed_bootstrap_fit"
    )
  ) {

    return(
      list(

        estimates =
          NULL,

        status =
          data.frame(
            bootstrap_id =
              bootstrap_id,

            success =
              FALSE,

            message =
              fit$error,

            stringsAsFactors = FALSE
          )
      )
    )
  }


  estimates <-
    .cp3_extract_parameters(
      fit
    )


  estimates$bootstrap_id <-
    bootstrap_id


  list(

    estimates =
      estimates,

    status =
      data.frame(
        bootstrap_id =
          bootstrap_id,

        success =
          TRUE,

        message =
          "successful",

        stringsAsFactors = FALSE
      )
  )
}


# ------------------------------------------------------------
# STAGE 03 MAIN
# ------------------------------------------------------------

.cp_run_stage03 <- function(
    data,
    mapping,
    app_root,
    project_name,
    dataset_name,
    n_bootstrap = 20,
    seed = 20260706) {

  if (
    !is.numeric(
      n_bootstrap
    ) ||
    length(n_bootstrap) != 1 ||
    !is.finite(
      n_bootstrap
    ) ||
    n_bootstrap < 1
  ) {

    stop(
      "n_bootstrap must be a positive integer."
    )
  }


  n_bootstrap <-
    as.integer(
      n_bootstrap
    )


  set.seed(
    as.integer(
      seed
    )
  )


  fit_path <-
    .cp3_selected_stage02_fit(
      app_root,
      project_name
    )


  if (
    is.null(
      fit_path
    ) ||
    !file.exists(
      fit_path
    )
  ) {

    stop(
      paste(
        "No Stage 02 selected fit was found.",
        "Complete Stage 02 first."
      )
    )
  }


  selected_summary <-
    .cp3_selected_stage02_summary(
      app_root,
      project_name
    )


  if (
    is.null(
      selected_summary
    ) ||
    !nrow(
      selected_summary
    )
  ) {

    stop(
      "Stage 02 selected-model summary was not found."
    )
  }


  selected_fit <-
    readRDS(
      fit_path
    )


  model_data <-
    .cp_standardize_data(
      data,
      mapping
    )


  # ----------------------------------------------------------
  # Output directories
  # ----------------------------------------------------------

  stamp <-
    format(
      Sys.time(),
      "%Y%m%d_%H%M%S"
    )


  output_dir <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "03_Parameter_Uncertainty",
    paste0(
      "run_",
      stamp
    )
  )


  tables_dir <-
    file.path(
      output_dir,
      "Tables"
    )


  fits_dir <-
    file.path(
      output_dir,
      "Fits"
    )


  figures_dir <-
    file.path(
      output_dir,
      "Figures"
    )


  models_dir <-
    file.path(
      output_dir,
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
    figures_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  dir.create(
    models_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  # ----------------------------------------------------------
  # Base-fit parameter uncertainty
  # ----------------------------------------------------------

  final_parameters <-
    .cp3_extract_parameters(
      selected_fit
    )


  precision <-
    .cp3_precision_table(
      selected_fit
    )


  covariance_diagnostics <-
    .cp3_covariance_diagnostics(
      selected_fit
    )


  parameter_correlation <-
    .cp3_parameter_correlation(
      selected_fit
    )


  utils::write.csv(
    final_parameters,
    file.path(
      tables_dir,
      "stage03_base_parameter_estimates.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    precision,
    file.path(
      tables_dir,
      "stage03_covariance_precision.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    covariance_diagnostics,
    file.path(
      tables_dir,
      "stage03_covariance_diagnostics.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    parameter_correlation,
    file.path(
      tables_dir,
      "stage03_parameter_correlation.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    model_data,
    file.path(
      tables_dir,
      "stage03_model_input.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Bootstrap starting values
  # ----------------------------------------------------------

  start <-
    .cp3_selected_fit_initial(
      selected_fit,
      selected_summary
    )


  control <-
    nlmixr2est::foceiControl(
      print = 0,
      maxOuterIterations = 1000,
      maxInnerIterations = 1000,
      seed = as.integer(seed)
    )


  bootstrap_estimates <-
    list()


  bootstrap_status <-
    vector(
      "list",
      n_bootstrap
    )


  for (
    b in seq_len(
      n_bootstrap
    )
  ) {

    out <-
      .cp3_run_one_bootstrap(

        bootstrap_id =
          b,

        model_data =
          model_data,

        start =
          start,

        control =
          control
      )


    bootstrap_status[[b]] <-
      out$status


    if (
      !is.null(
        out$estimates
      )
    ) {

      bootstrap_estimates[[
        length(
          bootstrap_estimates
        ) + 1
      ]] <-
        out$estimates
    }
  }


  bootstrap_status <-
    do.call(
      rbind,
      bootstrap_status
    )


  if (
    length(
      bootstrap_estimates
    )
  ) {

    bootstrap_estimates <-
      do.call(
        rbind,
        bootstrap_estimates
      )

  } else {

    bootstrap_estimates <-
      data.frame(
        parameter = character(),
        estimate = numeric(),
        parameter_type = character(),
        bootstrap_id = integer(),
        stringsAsFactors = FALSE
      )
  }


  saveRDS(
    bootstrap_estimates,
    file.path(
      fits_dir,
      "stage03_bootstrap_parameter_estimates.rds"
    )
  )


  saveRDS(
    bootstrap_status,
    file.path(
      fits_dir,
      "stage03_bootstrap_status.rds"
    )
  )


  utils::write.csv(
    bootstrap_estimates,
    file.path(
      tables_dir,
      "stage03_bootstrap_parameter_estimates.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    bootstrap_status,
    file.path(
      tables_dir,
      "stage03_bootstrap_status.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Bootstrap success
  # ----------------------------------------------------------

  n_successful <-
    sum(
      bootstrap_status$success
    )


  success_summary <-
    data.frame(

      n_attempted =
        n_bootstrap,

      n_successful =
        n_successful,

      n_failed =
        n_bootstrap -
        n_successful,

      percent_successful =
        100 *
        n_successful /
        n_bootstrap,

      stringsAsFactors = FALSE
    )


  # ----------------------------------------------------------
  # Parameter summaries
  # ----------------------------------------------------------

  summary_rows <-
    list()


  if (
    nrow(
      bootstrap_estimates
    )
  ) {

    keys <- unique(
      bootstrap_estimates[
        ,
        c(
          "parameter",
          "parameter_type"
        )
      ]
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


      parameter_type_i <-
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
        final_estimate <- NA_real_
      } else {
        final_estimate <-
          final_estimate[1]
      }


      q <- if (
        length(vals)
      ) {

        stats::quantile(
          vals,
          probs = c(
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


      median_value <- if (
        length(vals)
      ) {
        stats::median(
          vals,
          na.rm = TRUE
        )
      } else {
        NA_real_
      }


      sd_value <- if (
        length(vals) > 1
      ) {
        stats::sd(
          vals,
          na.rm = TRUE
        )
      } else {
        NA_real_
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


      summary_rows[[i]] <-
        data.frame(

          parameter =
            parameter_i,

          parameter_type =
            parameter_type_i,

          n_successful =
            length(vals),

          bootstrap_mean =
            if (
              length(vals)
            ) {
              mean(
                vals,
                na.rm = TRUE
              )
            } else {
              NA_real_
            },

          bootstrap_sd =
            sd_value,

          bootstrap_median =
            median_value,

          bootstrap_q025 =
            q[1],

          bootstrap_q975 =
            q[2],

          final_estimate =
            final_estimate,

          percent_bias_from_final =
            percent_bias,

          stringsAsFactors = FALSE
        )
    }
  }


  if (
    length(
      summary_rows
    )
  ) {

    bootstrap_summary <-
      do.call(
        rbind,
        summary_rows
      )

  } else {

    bootstrap_summary <-
      data.frame()
  }


  # ----------------------------------------------------------
  # Stability flags
  # ----------------------------------------------------------

  stability <-
    bootstrap_summary


  if (
    nrow(
      stability
    )
  ) {

    stability$bootstrap_cv <-
      with(
        stability,

        ifelse(
          is.finite(
            bootstrap_sd
          ) &
          is.finite(
            bootstrap_median
          ) &
          abs(
            bootstrap_median
          ) > 0,

          bootstrap_sd /
            abs(
              bootstrap_median
            ),

          NA_real_
        )
      )


    stability$ci_width_relative_to_final <-
      with(
        stability,

        ifelse(
          is.finite(
            bootstrap_q975
          ) &
          is.finite(
            bootstrap_q025
          ) &
          is.finite(
            final_estimate
          ) &
          abs(
            final_estimate
          ) > 0,

          (
            bootstrap_q975 -
            bootstrap_q025
          ) /
            abs(
              final_estimate
            ),

          NA_real_
        )
      )


    stability$stability_flag <-
      "Stable"


    low_success <-
      stability$n_successful <
      0.8 *
      n_bootstrap


    high_bias <-
      is.finite(
        stability$percent_bias_from_final
      ) &
      abs(
        stability$percent_bias_from_final
      ) > 25


    high_cv <-
      is.finite(
        stability$bootstrap_cv
      ) &
      stability$bootstrap_cv >
      0.5


    wide_ci <-
      is.finite(
        stability$ci_width_relative_to_final
      ) &
      stability$ci_width_relative_to_final >
      2


    stability$stability_flag[
      low_success
    ] <-
      "Review: low bootstrap success"


    stability$stability_flag[
      !low_success &
      high_bias
    ] <-
      paste(
        "Review: bootstrap median differs",
        "from final estimate"
      )


    stability$stability_flag[
      !low_success &
      !high_bias &
      high_cv
    ] <-
      "Review: high bootstrap variability"


    stability$stability_flag[
      !low_success &
      !high_bias &
      !high_cv &
      wide_ci
    ] <-
      "Review: wide bootstrap interval"
  }


  # ----------------------------------------------------------
  # Overall assessment
  # ----------------------------------------------------------

  review_count <-
    if (
      nrow(
        stability
      )
    ) {

      sum(
        stability$stability_flag !=
          "Stable"
      )

    } else {

      0L
    }


  overall_pass <-
    success_summary$percent_successful >=
      80 &&
    review_count ==
      0


  interpretation <-
    data.frame(

      item = c(
        "Bootstrap success rate",
        "Number of parameters flagged for review",
        "Base model suitable for next step"
      ),

      value = c(
        paste0(
          round(
            success_summary$percent_successful,
            1
          ),
          "%"
        ),

        as.character(
          review_count
        ),

        if (
          overall_pass
        ) {
          "Yes"
        } else {
          "Review needed"
        }
      ),

      stringsAsFactors = FALSE
    )


  # ----------------------------------------------------------
  # Save tables
  # ----------------------------------------------------------

  utils::write.csv(
    success_summary,
    file.path(
      tables_dir,
      "stage03_bootstrap_success_summary.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    bootstrap_summary,
    file.path(
      tables_dir,
      "stage03_bootstrap_parameter_summary.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    stability,
    file.path(
      tables_dir,
      "stage03_parameter_stability.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    interpretation,
    file.path(
      tables_dir,
      "stage03_final_interpretation.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Simple reproducible bootstrap CI figure
  # ----------------------------------------------------------

  if (
    nrow(
      bootstrap_summary
    )
  ) {

    plot_data <-
      bootstrap_summary[
        bootstrap_summary$parameter_type %in%
        c(
          "fixed_effect",
          "residual_error"
        ),
        ,
        drop = FALSE
      ]


    if (
      nrow(
        plot_data
      )
    ) {

      png(
        file.path(
          figures_dir,
          "stage03_bootstrap_parameter_ci.png"
        ),
        width = 1200,
        height = 800,
        res = 140
      )


      old_par <-
        par(
          mar = c(
            5,
            8,
            4,
            2
          )
        )


      y <-
        seq_len(
          nrow(
            plot_data
          )
        )


      x_range <- range(
        c(
          plot_data$bootstrap_q025,
          plot_data$bootstrap_q975,
          plot_data$final_estimate
        ),
        finite = TRUE
      )


      plot(
        plot_data$bootstrap_median,
        y,
        xlim = x_range,
        yaxt = "n",
        ylab = "",
        xlab = "Parameter estimate",
        main =
          "Bootstrap Parameter Uncertainty"
      )


      axis(
        2,
        at = y,
        labels =
          plot_data$parameter,
        las = 1
      )


      segments(
        plot_data$bootstrap_q025,
        y,
        plot_data$bootstrap_q975,
        y
      )


      points(
        plot_data$bootstrap_median,
        y,
        pch = 16
      )


      points(
        plot_data$final_estimate,
        y,
        pch = 4
      )


      legend(
        "topright",
        legend = c(
          "Bootstrap median",
          "Stage 02 estimate"
        ),
        pch = c(
          16,
          4
        ),
        bty = "n"
      )


      par(
        old_par
      )


      dev.off()
    }
  }


  # ----------------------------------------------------------
  # Model/report specification
  # ----------------------------------------------------------

  stage_spec <- list(

    stage =
      "03 Parameter Uncertainty",

    project =
      project_name,

    dataset =
      dataset_name,

    selected_stage02_fit =
      fit_path,

    selected_candidate =
      selected_summary$candidate_id[1],

    iiv_structure =
      selected_summary$iiv_structure[1],

    residual_error =
      selected_summary$residual_error[1],

    bootstrap = list(
      n_attempted =
        n_bootstrap,
      seed =
        as.integer(seed),
      sampling_unit =
        "subject",
      sampling_with_replacement =
        TRUE
    ),

    stability_rules = list(
      minimum_success_percent =
        80,
      maximum_absolute_percent_bias =
        25,
      maximum_bootstrap_cv =
        0.5,
      maximum_relative_ci_width =
        2
    ),

    overall_assessment =
      if (
        overall_pass
      ) {
        "PASS"
      } else {
        "REVIEW"
      }
  )


  yaml::write_yaml(
    stage_spec,
    file.path(
      models_dir,
      "stage03_parameter_uncertainty_spec.yml"
    )
  )


  # ----------------------------------------------------------
  # Stage README
  # ----------------------------------------------------------

  readme <- c(

    "# Stage 03 — Parameter Uncertainty",

    "",

    paste0(
      "**Project:** ",
      project_name
    ),

    paste0(
      "**Dataset:** ",
      dataset_name
    ),

    paste0(
      "**Selected Stage 02 model:** ",
      selected_summary$candidate_id[1]
    ),

    "",

    "## Analysis",

    "",

    paste(
      "Parameter uncertainty was assessed using covariance-based",
      "precision from the selected FOCEI fit and a subject-level",
      "nonparametric bootstrap."
    ),

    "",

    paste0(
      "Bootstrap replicates attempted: ",
      n_bootstrap
    ),

    paste0(
      "Bootstrap success rate: ",
      round(
        success_summary$percent_successful,
        1
      ),
      "%"
    ),

    paste0(
      "Parameters flagged for review: ",
      review_count
    ),

    paste0(
      "Overall assessment: ",
      if (
        overall_pass
      ) {
        "PASS"
      } else {
        "REVIEW"
      }
    ),

    "",

    "## Stability Rules",

    "",

    "- Bootstrap success must be at least 80%.",
    "- Absolute bootstrap-median bias from the selected fit must not exceed 25%.",
    "- Bootstrap CV must not exceed 0.50.",
    "- Relative 95% interval width must not exceed 2.",

    "",

    paste(
      "This production-app analysis does not compare parameter",
      "estimates with synthetic simulation truth."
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
  # Manifest
  # ----------------------------------------------------------

  manifest_files <- list.files(
    output_dir,
    recursive = TRUE,
    full.names = TRUE
  )


  manifest_files <-
    manifest_files[
      file.info(
        manifest_files
      )$isdir %in%
      FALSE
    ]


  manifest <- data.frame(

    artifact =
      basename(
        manifest_files
      ),

    path =
      manifest_files,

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

    precision =
      precision,

    covariance_diagnostics =
      covariance_diagnostics,

    correlation =
      parameter_correlation,

    bootstrap_status =
      bootstrap_status,

    success_summary =
      success_summary,

    bootstrap_summary =
      bootstrap_summary,

    stability =
      stability,

    interpretation =
      interpretation,

    overall_pass =
      overall_pass,

    selected_fit_path =
      fit_path,

    selected_candidate =
      selected_summary$candidate_id[1],

    output_dir =
      output_dir,

    bootstrap_ci_plot =
      file.path(
        figures_dir,
        "stage03_bootstrap_parameter_ci.png"
      )
  )
}
