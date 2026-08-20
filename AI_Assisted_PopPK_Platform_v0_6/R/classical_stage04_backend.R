# ============================================================
# Classical PopPK Stage 04
# Model Diagnostics — GOF / VPC
#
# GOF:
#   Uses the selected Stage 02 nlmixr2 fit table.
#
# VPC:
#   Uses nlmixr2est::vpcSim() directly from the selected
#   Stage 02 fit so the selected IIV/RUV structure is preserved.
#
# Production adaptations:
#   * no synthetic truth required
#   * exact nominal times used when practical
#   * time bins used automatically for irregular dense times
# ============================================================


# ------------------------------------------------------------
# STAGE 02 INPUT DISCOVERY
# ------------------------------------------------------------

.cp4_latest_stage02_run <- function(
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
    grepl("^run_", basename(runs))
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


.cp4_stage02_fit_path <- function(
    app_root,
    project_name) {

  run_dir <- .cp4_latest_stage02_run(
    app_root,
    project_name
  )

  if (is.null(run_dir)) {
    return(NULL)
  }

  path <- file.path(
    run_dir,
    "Fits",
    "stage02_selected_fit.rds"
  )

  if (!file.exists(path)) {
    return(NULL)
  }

  path
}


.cp4_stage02_summary <- function(
    app_root,
    project_name) {

  run_dir <- .cp4_latest_stage02_run(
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
# FIT TABLE NORMALIZATION
# ------------------------------------------------------------

.cp4_normalize_fit_names <- function(x) {

  x <- as.data.frame(
    x,
    check.names = FALSE
  )

  wanted <- c(
    "id",
    "time",
    "dv",
    "evid",
    "pred",
    "ipred",
    "res",
    "wres",
    "ires",
    "iwres",
    "cres",
    "cwres"
  )

  nm_lower <- tolower(
    names(x)
  )

  for (target in wanted) {

    idx <- which(
      nm_lower == target
    )

    if (length(idx)) {

      names(x)[idx[1]] <-
        toupper(target)
    }
  }

  x
}


.cp4_observation_fit_table <- function(fit) {

  fit_table <-
    .cp4_normalize_fit_names(
      fit
    )

  required <- c(
    "ID",
    "TIME",
    "DV",
    "PRED",
    "IPRED"
  )

  missing <- setdiff(
    required,
    names(fit_table)
  )

  if (length(missing)) {

    stop(
      paste(
        "Selected fit is missing required GOF column(s):",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }

  if ("EVID" %in% names(fit_table)) {

    fit_table <- fit_table[
      is.na(fit_table$EVID) |
        fit_table$EVID == 0,
      ,
      drop = FALSE
    ]
  }

  fit_table <- fit_table[
    is.finite(
      suppressWarnings(
        as.numeric(
          fit_table$DV
        )
      )
    ),
    ,
    drop = FALSE
  ]

  fit_table$ID <-
    as.integer(
      fit_table$ID
    )

  fit_table$TIME <-
    as.numeric(
      fit_table$TIME
    )

  fit_table$DV <-
    as.numeric(
      fit_table$DV
    )

  fit_table$PRED <-
    as.numeric(
      fit_table$PRED
    )

  fit_table$IPRED <-
    as.numeric(
      fit_table$IPRED
    )

  fit_table
}


# ------------------------------------------------------------
# SAFE NUMERIC HELPERS
# ------------------------------------------------------------

.cp4_safe_cor <- function(x, y) {

  ok <-
    is.finite(x) &
    is.finite(y)

  if (sum(ok) < 3) {
    return(NA_real_)
  }

  stats::cor(
    x[ok],
    y[ok]
  )
}


.cp4_q <- function(
    x,
    prob) {

  x <- x[
    is.finite(x)
  ]

  if (!length(x)) {
    return(NA_real_)
  }

  as.numeric(
    stats::quantile(
      x,
      prob,
      na.rm = TRUE,
      names = FALSE
    )
  )
}


# ============================================================
# GOF
# ============================================================

.cp4_gof_analysis <- function(
    fit_table,
    tables_dir,
    figures_dir) {

  prediction_metrics <-
    data.frame(

      n =
        nrow(fit_table),

      pred_bias =
        mean(
          fit_table$DV -
            fit_table$PRED,
          na.rm = TRUE
        ),

      pred_mae =
        mean(
          abs(
            fit_table$DV -
              fit_table$PRED
          ),
          na.rm = TRUE
        ),

      pred_rmse =
        sqrt(
          mean(
            (
              fit_table$DV -
                fit_table$PRED
            )^2,
            na.rm = TRUE
          )
        ),

      ipred_bias =
        mean(
          fit_table$DV -
            fit_table$IPRED,
          na.rm = TRUE
        ),

      ipred_mae =
        mean(
          abs(
            fit_table$DV -
              fit_table$IPRED
          ),
          na.rm = TRUE
        ),

      ipred_rmse =
        sqrt(
          mean(
            (
              fit_table$DV -
                fit_table$IPRED
            )^2,
            na.rm = TRUE
          )
        ),

      cor_dv_pred =
        .cp4_safe_cor(
          fit_table$DV,
          fit_table$PRED
        ),

      cor_dv_ipred =
        .cp4_safe_cor(
          fit_table$DV,
          fit_table$IPRED
        ),

      stringsAsFactors = FALSE
    )


  residual_columns <- intersect(
    c(
      "RES",
      "WRES",
      "IRES",
      "IWRES",
      "CRES",
      "CWRES"
    ),
    names(fit_table)
  )


  residual_rows <- list()

  if (length(residual_columns)) {

    for (i in seq_along(residual_columns)) {

      nm <- residual_columns[i]

      x <- suppressWarnings(
        as.numeric(
          fit_table[[nm]]
        )
      )

      finite <- x[
        is.finite(x)
      ]

      residual_rows[[i]] <-
        data.frame(

          residual_type =
            nm,

          n =
            length(finite),

          mean =
            if (length(finite)) {
              mean(finite)
            } else {
              NA_real_
            },

          sd =
            if (length(finite) > 1) {
              stats::sd(finite)
            } else {
              NA_real_
            },

          median =
            if (length(finite)) {
              stats::median(finite)
            } else {
              NA_real_
            },

          q025 =
            .cp4_q(
              finite,
              0.025
            ),

          q975 =
            .cp4_q(
              finite,
              0.975
            ),

          min =
            if (length(finite)) {
              min(finite)
            } else {
              NA_real_
            },

          max =
            if (length(finite)) {
              max(finite)
            } else {
              NA_real_
            },

          stringsAsFactors = FALSE
        )
    }

    residual_summary <-
      do.call(
        rbind,
        residual_rows
      )

  } else {

    residual_summary <-
      data.frame()
  }


  residual_by_time <-
    data.frame()

  outlier_summary <-
    data.frame(
      n_observations =
        nrow(fit_table),
      n_abs_cwres_gt_2 =
        NA_integer_,
      percent_abs_cwres_gt_2 =
        NA_real_,
      n_abs_cwres_gt_3 =
        NA_integer_,
      percent_abs_cwres_gt_3 =
        NA_real_,
      stringsAsFactors = FALSE
    )

  outlier_records <-
    data.frame()


  mean_cwres <- NA_real_
  sd_cwres <- NA_real_
  pct_gt2 <- NA_real_
  pct_gt3 <- NA_real_


  if ("CWRES" %in% names(fit_table)) {

    fit_table$CWRES <-
      as.numeric(
        fit_table$CWRES
      )

    cwres <-
      fit_table$CWRES[
        is.finite(
          fit_table$CWRES
        )
      ]

    mean_cwres <-
      mean(
        cwres,
        na.rm = TRUE
      )

    sd_cwres <-
      stats::sd(
        cwres,
        na.rm = TRUE
      )

    pct_gt2 <-
      100 *
      mean(
        abs(cwres) > 2,
        na.rm = TRUE
      )

    pct_gt3 <-
      100 *
      mean(
        abs(cwres) > 3,
        na.rm = TRUE
      )


    times <- sort(
      unique(
        fit_table$TIME[
          is.finite(
            fit_table$TIME
          )
        ]
      )
    )

    time_rows <- vector(
      "list",
      length(times)
    )

    for (i in seq_along(times)) {

      t <- times[i]

      x <- fit_table$CWRES[
        fit_table$TIME == t &
          is.finite(
            fit_table$CWRES
          )
      ]

      time_rows[[i]] <-
        data.frame(

          TIME = t,

          n =
            length(x),

          mean_cwres =
            mean(
              x,
              na.rm = TRUE
            ),

          sd_cwres =
            stats::sd(
              x,
              na.rm = TRUE
            ),

          median_cwres =
            stats::median(
              x,
              na.rm = TRUE
            ),

          q05_cwres =
            .cp4_q(
              x,
              0.05
            ),

          q95_cwres =
            .cp4_q(
              x,
              0.95
            ),

          percent_abs_cwres_gt_2 =
            100 *
            mean(
              abs(x) > 2,
              na.rm = TRUE
            ),

          percent_abs_cwres_gt_3 =
            100 *
            mean(
              abs(x) > 3,
              na.rm = TRUE
            ),

          stringsAsFactors = FALSE
        )
    }

    residual_by_time <-
      do.call(
        rbind,
        time_rows
      )


    outlier_summary <-
      data.frame(

        n_observations =
          length(cwres),

        n_abs_cwres_gt_2 =
          sum(
            abs(cwres) > 2,
            na.rm = TRUE
          ),

        percent_abs_cwres_gt_2 =
          pct_gt2,

        n_abs_cwres_gt_3 =
          sum(
            abs(cwres) > 3,
            na.rm = TRUE
          ),

        percent_abs_cwres_gt_3 =
          pct_gt3,

        stringsAsFactors = FALSE
      )


    keep <- abs(
      fit_table$CWRES
    ) > 3

    keep[
      is.na(keep)
    ] <- FALSE

    cols <- intersect(
      c(
        "ID",
        "TIME",
        "DV",
        "PRED",
        "IPRED",
        "CWRES",
        "IWRES"
      ),
      names(fit_table)
    )

    outlier_records <-
      fit_table[
        keep,
        cols,
        drop = FALSE
      ]

    if (
      nrow(outlier_records) &&
      "CWRES" %in%
      names(outlier_records)
    ) {

      outlier_records <-
        outlier_records[
          order(
            abs(
              outlier_records$CWRES
            ),
            decreasing = TRUE
          ),
          ,
          drop = FALSE
        ]
    }
  }


  interpretation <-
    data.frame(

      diagnostic_item = c(
        "DV vs IPRED correlation",
        "IPRED RMSE",
        "Mean CWRES near zero",
        "CWRES SD near one",
        "Percent abs(CWRES) > 2",
        "Percent abs(CWRES) > 3"
      ),

      value = c(
        prediction_metrics$cor_dv_ipred,
        prediction_metrics$ipred_rmse,
        mean_cwres,
        sd_cwres,
        pct_gt2,
        pct_gt3
      ),

      status = c(

        if (
          is.finite(
            prediction_metrics$cor_dv_ipred
          ) &&
          prediction_metrics$cor_dv_ipred >=
          0.90
        ) {
          "Acceptable"
        } else {
          "Review"
        },

        "Descriptive",

        if (
          is.finite(mean_cwres) &&
          abs(mean_cwres) <= 0.25
        ) {
          "Acceptable"
        } else {
          "Review"
        },

        if (
          is.finite(sd_cwres) &&
          sd_cwres >= 0.5 &&
          sd_cwres <= 1.5
        ) {
          "Acceptable"
        } else {
          "Review"
        },

        if (
          is.finite(pct_gt2) &&
          pct_gt2 <= 10
        ) {
          "Acceptable"
        } else {
          "Review"
        },

        if (
          is.finite(pct_gt3) &&
          pct_gt3 <= 2
        ) {
          "Acceptable"
        } else {
          "Review"
        }
      ),

      stringsAsFactors = FALSE
    )


  n_review <- sum(
    interpretation$status ==
      "Review"
  )


  gof_pass <-
    n_review == 0


  interpretation <-
    rbind(
      interpretation,
      data.frame(
        diagnostic_item =
          "Overall GOF status",
        value =
          n_review,
        status =
          if (gof_pass) {
            "PASS"
          } else {
            "REVIEW"
          },
        stringsAsFactors = FALSE
      )
    )


  utils::write.csv(
    fit_table,
    file.path(
      tables_dir,
      "stage04_gof_fit_table.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    prediction_metrics,
    file.path(
      tables_dir,
      "stage04_gof_prediction_metrics.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    residual_summary,
    file.path(
      tables_dir,
      "stage04_gof_residual_summary.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    residual_by_time,
    file.path(
      tables_dir,
      "stage04_gof_residual_by_time.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    outlier_summary,
    file.path(
      tables_dir,
      "stage04_gof_outlier_summary.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    outlier_records,
    file.path(
      tables_dir,
      "stage04_gof_outlier_records_abs_cwres_gt_3.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    interpretation,
    file.path(
      tables_dir,
      "stage04_gof_interpretation.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # GOF figures
  # ----------------------------------------------------------

  png(
    file.path(
      figures_dir,
      "stage04_gof_dv_vs_pred.png"
    ),
    width = 1000,
    height = 800,
    res = 140
  )

  plot(
    fit_table$PRED,
    fit_table$DV,
    xlab = "Population Prediction (PRED)",
    ylab = "Observed Concentration (DV)",
    main = "DV vs PRED"
  )

  graphics::abline(
    0,
    1,
    lty = 2
  )

  dev.off()


  png(
    file.path(
      figures_dir,
      "stage04_gof_dv_vs_ipred.png"
    ),
    width = 1000,
    height = 800,
    res = 140
  )

  plot(
    fit_table$IPRED,
    fit_table$DV,
    xlab = "Individual Prediction (IPRED)",
    ylab = "Observed Concentration (DV)",
    main = "DV vs IPRED"
  )

  graphics::abline(
    0,
    1,
    lty = 2
  )

  dev.off()


  if ("CWRES" %in% names(fit_table)) {

    png(
      file.path(
        figures_dir,
        "stage04_gof_cwres_vs_time.png"
      ),
      width = 1000,
      height = 800,
      res = 140
    )

    plot(
      fit_table$TIME,
      fit_table$CWRES,
      xlab = "Time",
      ylab = "CWRES",
      main = "CWRES vs TIME"
    )

    graphics::abline(
      h = c(
        -2,
        0,
        2
      ),
      lty = c(
        2,
        1,
        2
      )
    )

    ok <-
      is.finite(
        fit_table$TIME
      ) &
      is.finite(
        fit_table$CWRES
      )

    if (sum(ok) > 5) {

      sm <- stats::lowess(
        fit_table$TIME[ok],
        fit_table$CWRES[ok]
      )

      graphics::lines(
        sm$x,
        sm$y,
        lwd = 2
      )
    }

    dev.off()


    png(
      file.path(
        figures_dir,
        "stage04_gof_cwres_vs_pred.png"
      ),
      width = 1000,
      height = 800,
      res = 140
    )

    plot(
      fit_table$PRED,
      fit_table$CWRES,
      xlab = "Population Prediction (PRED)",
      ylab = "CWRES",
      main = "CWRES vs PRED"
    )

    graphics::abline(
      h = c(
        -2,
        0,
        2
      ),
      lty = c(
        2,
        1,
        2
      )
    )

    ok <-
      is.finite(
        fit_table$PRED
      ) &
      is.finite(
        fit_table$CWRES
      )

    if (sum(ok) > 5) {

      sm <- stats::lowess(
        fit_table$PRED[ok],
        fit_table$CWRES[ok]
      )

      graphics::lines(
        sm$x,
        sm$y,
        lwd = 2
      )
    }

    dev.off()
  }


  list(
    prediction_metrics =
      prediction_metrics,
    residual_summary =
      residual_summary,
    residual_by_time =
      residual_by_time,
    outlier_summary =
      outlier_summary,
    outlier_records =
      outlier_records,
    interpretation =
      interpretation,
    pass =
      gof_pass
  )
}


# ============================================================
# VPC TIME GROUPING
# ============================================================

.cp4_make_time_spec <- function(
    times,
    max_exact_times = 20,
    n_bins = 8) {

  times <- times[
    is.finite(times)
  ]

  unique_times <- sort(
    unique(times)
  )

  if (
    length(unique_times) <=
    max_exact_times
  ) {

    return(
      list(
        mode = "exact",
        exact_times =
          unique_times,
        breaks =
          NULL
      )
    )
  }


  breaks <- unique(
    as.numeric(
      stats::quantile(
        times,
        probs =
          seq(
            0,
            1,
            length.out =
              n_bins + 1
          ),
        na.rm = TRUE,
        names = FALSE
      )
    )
  )


  if (length(breaks) < 3) {

    return(
      list(
        mode = "exact",
        exact_times =
          unique_times,
        breaks =
          NULL
      )
    )
  }


  breaks[1] <- -Inf
  breaks[length(breaks)] <- Inf


  list(
    mode = "binned",
    exact_times =
      NULL,
    breaks =
      breaks
  )
}


.cp4_assign_time_bin <- function(
    times,
    spec) {

  if (
    identical(
      spec$mode,
      "exact"
    )
  ) {

    exact <- spec$exact_times

    vapply(
      times,
      function(x) {

        if (!is.finite(x)) {
          return(NA_integer_)
        }

        which.min(
          abs(
            exact -
              x
          )
        )
      },
      integer(1)
    )

  } else {

    as.integer(
      cut(
        times,
        breaks =
          spec$breaks,
        include.lowest = TRUE,
        labels = FALSE
      )
    )
  }
}


# ============================================================
# VPC SUMMARY
# ============================================================

.cp4_vpc_analysis <- function(
    selected_fit,
    fit_table,
    n_vpc,
    seed,
    tables_dir,
    figures_dir,
    simulations_dir) {

  set.seed(
    as.integer(seed)
  )


  sim <-
    nlmixr2est::vpcSim(
      selected_fit,
      n =
        as.integer(n_vpc),
      pred =
        TRUE,
      seed =
        as.integer(seed)
    )


  sim <-
    as.data.frame(
      sim,
      check.names = FALSE
    )


  required <- c(
    "sim.id",
    "id",
    "time",
    "sim"
  )


  missing <- setdiff(
    required,
    names(sim)
  )


  if (length(missing)) {

    stop(
      paste(
        "vpcSim output missing required column(s):",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }


  observed <-
    data.frame(

      ID =
        as.integer(
          fit_table$ID
        ),

      TIME =
        as.numeric(
          fit_table$TIME
        ),

      DV =
        as.numeric(
          fit_table$DV
        ),

      stringsAsFactors = FALSE
    )


  time_spec <-
    .cp4_make_time_spec(
      observed$TIME
    )


  observed$VPC_BIN <-
    .cp4_assign_time_bin(
      observed$TIME,
      time_spec
    )


  sim$VPC_BIN <-
    .cp4_assign_time_bin(
      as.numeric(
        sim$time
      ),
      time_spec
    )


  # ----------------------------------------------------------
  # Observed percentiles
  # ----------------------------------------------------------

  obs_bins <- sort(
    unique(
      observed$VPC_BIN[
        !is.na(
          observed$VPC_BIN
        )
      ]
    )
  )


  obs_rows <- vector(
    "list",
    length(obs_bins)
  )


  for (i in seq_along(obs_bins)) {

    b <- obs_bins[i]

    d <- observed[
      observed$VPC_BIN == b,
      ,
      drop = FALSE
    ]

    obs_rows[[i]] <-
      data.frame(

        VPC_BIN =
          b,

        TIME =
          stats::median(
            d$TIME,
            na.rm = TRUE
          ),

        n =
          nrow(d),

        obs_q05 =
          .cp4_q(
            d$DV,
            0.05
          ),

        obs_q50 =
          .cp4_q(
            d$DV,
            0.50
          ),

        obs_q95 =
          .cp4_q(
            d$DV,
            0.95
          ),

        obs_mean =
          mean(
            d$DV,
            na.rm = TRUE
          ),

        stringsAsFactors = FALSE
      )
  }


  observed_percentiles <-
    do.call(
      rbind,
      obs_rows
    )


  # ----------------------------------------------------------
  # Simulated percentiles by replicate and time/bin
  # ----------------------------------------------------------

  sim_ids <- sort(
    unique(
      sim$sim.id
    )
  )


  sim_rows <- list()
  k <- 0L


  for (sim_id in sim_ids) {

    for (b in obs_bins) {

      vals <- sim$sim[
        sim$sim.id == sim_id &
        sim$VPC_BIN == b
      ]

      vals <- vals[
        is.finite(vals)
      ]

      if (!length(vals)) {
        next
      }

      k <- k + 1L

      sim_rows[[k]] <-
        data.frame(

          sim_id =
            sim_id,

          VPC_BIN =
            b,

          sim_q05 =
            .cp4_q(
              vals,
              0.05
            ),

          sim_q50 =
            .cp4_q(
              vals,
              0.50
            ),

          sim_q95 =
            .cp4_q(
              vals,
              0.95
            ),

          sim_mean =
            mean(
              vals,
              na.rm = TRUE
            ),

          stringsAsFactors = FALSE
        )
    }
  }


  simulated_percentiles <-
    do.call(
      rbind,
      sim_rows
    )


  # ----------------------------------------------------------
  # Simulation envelopes
  # ----------------------------------------------------------

  vpc_rows <- vector(
    "list",
    length(obs_bins)
  )


  for (i in seq_along(obs_bins)) {

    b <- obs_bins[i]

    d <- simulated_percentiles[
      simulated_percentiles$VPC_BIN ==
        b,
      ,
      drop = FALSE
    ]

    obs <- observed_percentiles[
      observed_percentiles$VPC_BIN ==
        b,
      ,
      drop = FALSE
    ]


    vpc_rows[[i]] <-
      data.frame(

        VPC_BIN =
          b,

        TIME =
          obs$TIME[1],

        sim_q05_median =
          stats::median(
            d$sim_q05,
            na.rm = TRUE
          ),

        sim_q05_lo =
          .cp4_q(
            d$sim_q05,
            0.025
          ),

        sim_q05_hi =
          .cp4_q(
            d$sim_q05,
            0.975
          ),

        sim_q50_median =
          stats::median(
            d$sim_q50,
            na.rm = TRUE
          ),

        sim_q50_lo =
          .cp4_q(
            d$sim_q50,
            0.025
          ),

        sim_q50_hi =
          .cp4_q(
            d$sim_q50,
            0.975
          ),

        sim_q95_median =
          stats::median(
            d$sim_q95,
            na.rm = TRUE
          ),

        sim_q95_lo =
          .cp4_q(
            d$sim_q95,
            0.025
          ),

        sim_q95_hi =
          .cp4_q(
            d$sim_q95,
            0.975
          ),

        sim_mean_median =
          stats::median(
            d$sim_mean,
            na.rm = TRUE
          ),

        obs_q05 =
          obs$obs_q05[1],

        obs_q50 =
          obs$obs_q50[1],

        obs_q95 =
          obs$obs_q95[1],

        obs_mean =
          obs$obs_mean[1],

        stringsAsFactors = FALSE
      )
  }


  vpc_summary <-
    do.call(
      rbind,
      vpc_rows
    )


  # ----------------------------------------------------------
  # Prediction interval coverage
  # ----------------------------------------------------------

  coverage_rows <- vector(
    "list",
    length(obs_bins)
  )


  for (i in seq_along(obs_bins)) {

    b <- obs_bins[i]

    d <- observed[
      observed$VPC_BIN ==
        b,
      ,
      drop = FALSE
    ]

    s <- vpc_summary[
      vpc_summary$VPC_BIN ==
        b,
      ,
      drop = FALSE
    ]

    inside <-
      d$DV >=
      s$sim_q05_median[1] &
      d$DV <=
      s$sim_q95_median[1]


    coverage_rows[[i]] <-
      data.frame(

        VPC_BIN =
          b,

        TIME =
          s$TIME[1],

        n_observations =
          nrow(d),

        n_inside_90_prediction_interval =
          sum(
            inside,
            na.rm = TRUE
          ),

        percent_inside_90_prediction_interval =
          100 *
          mean(
            inside,
            na.rm = TRUE
          ),

        stringsAsFactors = FALSE
      )
  }


  coverage_by_time <-
    do.call(
      rbind,
      coverage_rows
    )


  percentile_check <-
    data.frame(

      VPC_BIN =
        vpc_summary$VPC_BIN,

      TIME =
        vpc_summary$TIME,

      obs_q05 =
        vpc_summary$obs_q05,

      sim_q05_lo =
        vpc_summary$sim_q05_lo,

      sim_q05_hi =
        vpc_summary$sim_q05_hi,

      obs_q05_inside_sim_interval =
        vpc_summary$obs_q05 >=
        vpc_summary$sim_q05_lo &
        vpc_summary$obs_q05 <=
        vpc_summary$sim_q05_hi,

      obs_q50 =
        vpc_summary$obs_q50,

      sim_q50_lo =
        vpc_summary$sim_q50_lo,

      sim_q50_hi =
        vpc_summary$sim_q50_hi,

      obs_q50_inside_sim_interval =
        vpc_summary$obs_q50 >=
        vpc_summary$sim_q50_lo &
        vpc_summary$obs_q50 <=
        vpc_summary$sim_q50_hi,

      obs_q95 =
        vpc_summary$obs_q95,

      sim_q95_lo =
        vpc_summary$sim_q95_lo,

      sim_q95_hi =
        vpc_summary$sim_q95_hi,

      obs_q95_inside_sim_interval =
        vpc_summary$obs_q95 >=
        vpc_summary$sim_q95_lo &
        vpc_summary$obs_q95 <=
        vpc_summary$sim_q95_hi,

      stringsAsFactors = FALSE
    )


  coverage_overall <-
    data.frame(

      n_time_points =
        nrow(
          coverage_by_time
        ),

      median_percent_inside_90_prediction_interval =
        stats::median(
          coverage_by_time$
            percent_inside_90_prediction_interval,
          na.rm = TRUE
        ),

      min_percent_inside_90_prediction_interval =
        min(
          coverage_by_time$
            percent_inside_90_prediction_interval,
          na.rm = TRUE
        ),

      max_percent_inside_90_prediction_interval =
        max(
          coverage_by_time$
            percent_inside_90_prediction_interval,
          na.rm = TRUE
        ),

      n_time_points_obs_q05_outside_sim_interval =
        sum(
          !percentile_check$
            obs_q05_inside_sim_interval
        ),

      n_time_points_obs_q50_outside_sim_interval =
        sum(
          !percentile_check$
            obs_q50_inside_sim_interval
        ),

      n_time_points_obs_q95_outside_sim_interval =
        sum(
          !percentile_check$
            obs_q95_inside_sim_interval
        ),

      stringsAsFactors = FALSE
    )


  median_coverage <-
    coverage_overall$
      median_percent_inside_90_prediction_interval[1]


  n_q05_out <-
    coverage_overall$
      n_time_points_obs_q05_outside_sim_interval[1]

  n_q50_out <-
    coverage_overall$
      n_time_points_obs_q50_outside_sim_interval[1]

  n_q95_out <-
    coverage_overall$
      n_time_points_obs_q95_outside_sim_interval[1]


  interpretation <-
    data.frame(

      diagnostic_item = c(

        paste(
          "Median observed coverage inside",
          "simulated 90% prediction interval"
        ),

        paste(
          "Observed 5th percentile outside",
          "simulated percentile interval"
        ),

        paste(
          "Observed median outside",
          "simulated percentile interval"
        ),

        paste(
          "Observed 95th percentile outside",
          "simulated percentile interval"
        )
      ),

      value = c(
        median_coverage,
        n_q05_out,
        n_q50_out,
        n_q95_out
      ),

      status = c(

        if (
          is.finite(
            median_coverage
          ) &&
          median_coverage >= 80 &&
          median_coverage <= 100
        ) {
          "Acceptable"
        } else {
          "Review"
        },

        if (n_q05_out <= 1) {
          "Acceptable"
        } else {
          "Review"
        },

        if (n_q50_out <= 1) {
          "Acceptable"
        } else {
          "Review"
        },

        if (n_q95_out <= 1) {
          "Acceptable"
        } else {
          "Review"
        }
      ),

      stringsAsFactors = FALSE
    )


  n_review <-
    sum(
      interpretation$status ==
        "Review"
    )


  vpc_pass <-
    n_review == 0


  interpretation <-
    rbind(
      interpretation,

      data.frame(
        diagnostic_item =
          "Overall VPC status",
        value =
          n_review,
        status =
          if (vpc_pass) {
            "PASS"
          } else {
            "REVIEW"
          },
        stringsAsFactors = FALSE
      )
    )


  # ----------------------------------------------------------
  # Save VPC data
  # ----------------------------------------------------------

  saveRDS(
    sim,
    file.path(
      simulations_dir,
      "stage04_vpc_simulated_data.rds"
    )
  )


  simulation_summary <-
    data.frame(

      n_sim_replicates =
        length(
          unique(
            sim$sim.id
          )
        ),

      n_subjects_per_replicate =
        length(
          unique(
            sim$id[
              sim$sim.id ==
              sim_ids[1]
            ]
          )
        ),

      n_rows =
        nrow(sim),

      min_time =
        min(
          sim$time,
          na.rm = TRUE
        ),

      max_time =
        max(
          sim$time,
          na.rm = TRUE
        ),

      min_DV_SIM =
        min(
          sim$sim,
          na.rm = TRUE
        ),

      max_DV_SIM =
        max(
          sim$sim,
          na.rm = TRUE
        ),

      time_grouping =
        time_spec$mode,

      stringsAsFactors = FALSE
    )


  utils::write.csv(
    simulation_summary,
    file.path(
      tables_dir,
      "stage04_vpc_simulation_summary.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    observed_percentiles,
    file.path(
      tables_dir,
      "stage04_vpc_observed_percentiles.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    simulated_percentiles,
    file.path(
      tables_dir,
      "stage04_vpc_simulated_percentiles_by_replicate.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    vpc_summary,
    file.path(
      tables_dir,
      "stage04_vpc_summary.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    coverage_by_time,
    file.path(
      tables_dir,
      "stage04_vpc_coverage_by_time.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    percentile_check,
    file.path(
      tables_dir,
      "stage04_vpc_percentile_check.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    coverage_overall,
    file.path(
      tables_dir,
      "stage04_vpc_coverage_overall.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    interpretation,
    file.path(
      tables_dir,
      "stage04_vpc_interpretation.csv"
    ),
    row.names = FALSE
  )


  # ----------------------------------------------------------
  # Main VPC percentile plot
  # ----------------------------------------------------------

  png(
    file.path(
      figures_dir,
      "stage04_vpc_percentile_plot.png"
    ),
    width = 1200,
    height = 800,
    res = 140
  )


  yrange <- range(
    c(
      vpc_summary$sim_q05_lo,
      vpc_summary$sim_q95_hi,
      vpc_summary$obs_q05,
      vpc_summary$obs_q50,
      vpc_summary$obs_q95
    ),
    finite = TRUE
  )


  plot(
    vpc_summary$TIME,
    vpc_summary$obs_q50,
    type = "b",
    ylim = yrange,
    xlab = "Time",
    ylab = "Concentration",
    main = "Visual Predictive Check"
  )


  polygon(
    c(
      vpc_summary$TIME,
      rev(
        vpc_summary$TIME
      )
    ),
    c(
      vpc_summary$sim_q50_lo,
      rev(
        vpc_summary$sim_q50_hi
      )
    ),
    border = NA,
    col = grDevices::adjustcolor(
      "grey",
      alpha.f = 0.30
    )
  )


  lines(
    vpc_summary$TIME,
    vpc_summary$sim_q50_median,
    lty = 2,
    lwd = 2
  )


  lines(
    vpc_summary$TIME,
    vpc_summary$obs_q50,
    lwd = 2
  )


  lines(
    vpc_summary$TIME,
    vpc_summary$obs_q05,
    lwd = 1
  )


  lines(
    vpc_summary$TIME,
    vpc_summary$obs_q95,
    lwd = 1
  )


  lines(
    vpc_summary$TIME,
    vpc_summary$sim_q05_median,
    lty = 2
  )


  lines(
    vpc_summary$TIME,
    vpc_summary$sim_q95_median,
    lty = 2
  )


  legend(
    "topright",
    legend = c(
      "Observed median",
      "Observed 5th / 95th",
      "Simulated median",
      "Simulated percentile medians"
    ),
    lty = c(
      1,
      1,
      2,
      2
    ),
    lwd = c(
      2,
      1,
      2,
      1
    ),
    bty = "n"
  )


  dev.off()


  # ----------------------------------------------------------
  # Coverage figure
  # ----------------------------------------------------------

  png(
    file.path(
      figures_dir,
      "stage04_vpc_coverage_by_time.png"
    ),
    width = 1100,
    height = 750,
    res = 140
  )


  plot(
    coverage_by_time$TIME,
    coverage_by_time$
      percent_inside_90_prediction_interval,
    type = "b",
    ylim = c(
      0,
      100
    ),
    xlab = "Time",
    ylab =
      "Observed data inside simulated 90% interval (%)",
    main =
      "VPC Prediction Interval Coverage"
  )


  graphics::abline(
    h = 80,
    lty = 2
  )


  dev.off()


  list(

    simulation_summary =
      simulation_summary,

    observed_percentiles =
      observed_percentiles,

    simulated_percentiles =
      simulated_percentiles,

    summary =
      vpc_summary,

    coverage_by_time =
      coverage_by_time,

    percentile_check =
      percentile_check,

    coverage_overall =
      coverage_overall,

    interpretation =
      interpretation,

    pass =
      vpc_pass,

    percentile_plot =
      file.path(
        figures_dir,
        "stage04_vpc_percentile_plot.png"
      ),

    coverage_plot =
      file.path(
        figures_dir,
        "stage04_vpc_coverage_by_time.png"
      )
  )
}


# ============================================================
# STAGE 04 MAIN
# ============================================================

.cp_run_stage04 <- function(
    app_root,
    project_name,
    dataset_name,
    n_vpc = 200,
    seed = 20260706) {

  if (
    !is.numeric(n_vpc) ||
    length(n_vpc) != 1 ||
    !is.finite(n_vpc) ||
    n_vpc < 1
  ) {

    stop(
      "n_vpc must be a positive integer."
    )
  }


  n_vpc <-
    as.integer(
      n_vpc
    )


  fit_path <-
    .cp4_stage02_fit_path(
      app_root,
      project_name
    )


  if (
    is.null(fit_path) ||
    !file.exists(fit_path)
  ) {

    stop(
      paste(
        "No Stage 02 selected fit found.",
        "Complete Stage 02 first."
      )
    )
  }


  selected_summary <-
    .cp4_stage02_summary(
      app_root,
      project_name
    )


  if (
    is.null(selected_summary) ||
    !nrow(selected_summary)
  ) {

    stop(
      "Stage 02 selected-model summary was not found."
    )
  }


  selected_fit <-
    readRDS(
      fit_path
    )


  fit_table <-
    .cp4_observation_fit_table(
      selected_fit
    )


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
    "04_Model_Diagnostics",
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

  models_dir <-
    file.path(
      output_dir,
      "Models"
    )


  for (
    d in c(
      tables_dir,
      figures_dir,
      simulations_dir,
      models_dir
    )
  ) {

    dir.create(
      d,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }


  cat("\n")
  cat("============================================================\n")
  cat("STAGE 04A — GOF\n")
  cat("============================================================\n")


  gof <-
    .cp4_gof_analysis(
      fit_table =
        fit_table,
      tables_dir =
        tables_dir,
      figures_dir =
        figures_dir
    )


  cat(
    "GOF:",
    if (gof$pass) "PASS" else "REVIEW",
    "\n"
  )


  cat("\n")
  cat("============================================================\n")
  cat("STAGE 04B — VPC\n")
  cat("============================================================\n")


  vpc <-
    .cp4_vpc_analysis(
      selected_fit =
        selected_fit,
      fit_table =
        fit_table,
      n_vpc =
        n_vpc,
      seed =
        seed,
      tables_dir =
        tables_dir,
      figures_dir =
        figures_dir,
      simulations_dir =
        simulations_dir
    )


  cat(
    "VPC:",
    if (vpc$pass) "PASS" else "REVIEW",
    "\n"
  )


  overall_pass <-
    isTRUE(gof$pass) &&
    isTRUE(vpc$pass)


  integrated_assessment <-
    data.frame(

      component = c(
        "GOF",
        "VPC",
        "Overall Model Diagnostics"
      ),

      status = c(
        if (gof$pass) {
          "PASS"
        } else {
          "REVIEW"
        },

        if (vpc$pass) {
          "PASS"
        } else {
          "REVIEW"
        },

        if (overall_pass) {
          "PASS"
        } else {
          "REVIEW"
        }
      ),

      stringsAsFactors = FALSE
    )


  utils::write.csv(
    integrated_assessment,
    file.path(
      tables_dir,
      "stage04_integrated_assessment.csv"
    ),
    row.names = FALSE
  )


  stage_spec <- list(

    stage =
      "04 Model Diagnostics - GOF / VPC",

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

    vpc = list(
      simulation_engine =
        "nlmixr2est::vpcSim",
      n_replicates =
        n_vpc,
      seed =
        as.integer(seed),
      time_grouping =
        vpc$simulation_summary$
          time_grouping[1]
    ),

    gof_rules = list(
      minimum_dv_ipred_correlation =
        0.90,
      maximum_absolute_mean_cwres =
        0.25,
      acceptable_cwres_sd =
        c(
          0.5,
          1.5
        ),
      maximum_percent_abs_cwres_gt_2 =
        10,
      maximum_percent_abs_cwres_gt_3 =
        2
    ),

    vpc_rules = list(
      acceptable_median_90pct_coverage =
        c(
          80,
          100
        ),
      maximum_time_points_outside_each_percentile_interval =
        1
    ),

    gof_assessment =
      if (gof$pass) {
        "PASS"
      } else {
        "REVIEW"
      },

    vpc_assessment =
      if (vpc$pass) {
        "PASS"
      } else {
        "REVIEW"
      },

    overall_assessment =
      if (overall_pass) {
        "PASS"
      } else {
        "REVIEW"
      }
  )


  yaml::write_yaml(
    stage_spec,
    file.path(
      models_dir,
      "stage04_model_diagnostics_spec.yml"
    )
  )


  readme <- c(

    "# Stage 04 — Model Diagnostics: GOF / VPC",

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

    "## Goodness-of-Fit",

    "",

    paste0(
      "GOF assessment: ",
      if (gof$pass) {
        "PASS"
      } else {
        "REVIEW"
      }
    ),

    "",

    "GOF evaluates prediction accuracy, residual behavior, and CWRES outliers.",

    "",

    "## Visual Predictive Check",

    "",

    paste0(
      "VPC replicates: ",
      n_vpc
    ),

    paste0(
      "VPC assessment: ",
      if (vpc$pass) {
        "PASS"
      } else {
        "REVIEW"
      }
    ),

    paste0(
      "VPC time grouping: ",
      vpc$simulation_summary$
        time_grouping[1]
    ),

    "",

    paste(
      "VPC simulations were generated directly from the",
      "selected Stage 02 nlmixr2 fit using nlmixr2est::vpcSim()."
    ),

    "",

    "## Integrated Assessment",

    "",

    paste0(
      "Overall Stage 04 assessment: ",
      if (overall_pass) {
        "PASS"
      } else {
        "REVIEW"
      }
    )
  )


  writeLines(
    readme,
    file.path(
      output_dir,
      "README.md"
    )
  )


  manifest_files <- list.files(
    output_dir,
    recursive = TRUE,
    full.names = TRUE
  )


  manifest_files <-
    manifest_files[
      !file.info(
        manifest_files
      )$isdir
    ]


  manifest <-
    data.frame(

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

    selected_candidate =
      selected_summary$candidate_id[1],

    selected_fit_path =
      fit_path,

    gof =
      gof,

    vpc =
      vpc,

    integrated_assessment =
      integrated_assessment,

    overall_pass =
      overall_pass,

    output_dir =
      output_dir
  )
}
