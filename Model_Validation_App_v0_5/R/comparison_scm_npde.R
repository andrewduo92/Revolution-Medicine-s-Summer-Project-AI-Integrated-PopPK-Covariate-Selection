# ============================================================
# Comparison / Reporting
# SCM-Informed NPDE Adapter
#
# Extends the validated Classical Stage 06 NPDE approach to
# an SCM-informed model.
#
# Important:
#   Classical Stage 06 is NOT modified.
#
# Difference from the Classical simulator:
#   subject typical CL/Vc include the scientist-selected
#   SCM covariate effects before ETA is added.
# ============================================================


.cscm_npde_require <- function(app_root) {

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


  if (
    !exists(
      ".cp7_prepare_stage07",
      mode = "function",
      inherits = TRUE
    )
  ) {

    source(
      file.path(
        app_root,
        "R",
        "classical_stage07_backend.R"
      ),
      local = .GlobalEnv
    )
  }


  if (
    !exists(
      ".cp6_prepare_event_data",
      mode = "function",
      inherits = TRUE
    )
  ) {

    source(
      file.path(
        app_root,
        "R",
        "classical_stage06_backend.R"
      ),
      local = .GlobalEnv
    )
  }


  required <- c(
    "nlmixr2est",
    "npde",
    "ggplot2"
  )


  missing <- required[
    !vapply(
      required,
      requireNamespace,
      quietly = TRUE,
      FUN.VALUE = logical(1)
    )
  ]


  if (length(missing)) {

    stop(
      "Required package(s) missing: ",
      paste(
        missing,
        collapse = ", "
      )
    )
  }


  invisible(TRUE)
}


.cscm_npde_subject_covariates <- function(
    prepared,
    selected) {

  columns <-
    unique(
      as.character(
        selected$covariate_model_column
      )
    )


  missing <- setdiff(
    columns,
    names(
      prepared$data
    )
  )


  if (length(missing)) {

    stop(
      "SCM NPDE data missing transformed covariate(s): ",
      paste(
        missing,
        collapse = ", "
      )
    )
  }


  dat <-
    prepared$data[
      ,
      c(
        "ID",
        columns
      ),
      drop = FALSE
    ]


  dat$ID <-
    as.character(
      dat$ID
    )


  ids <-
    unique(
      dat$ID
    )


  rows <- lapply(
    ids,
    function(id) {

      x <-
        dat[
          dat$ID == id,
          ,
          drop = FALSE
        ]


      for (column in columns) {

        values <-
          unique(
            suppressWarnings(
              as.numeric(
                x[[column]]
              )
            )
          )


        values <-
          values[
            is.finite(values)
          ]


        if (length(values) != 1L) {

          stop(
            paste(
              "SCM NPDE requires one time-invariant value for",
              column,
              "in subject",
              id
            )
          )
        }
      }


      x[
        1,
        ,
        drop = FALSE
      ]
    }
  )


  out <-
    do.call(
      rbind,
      rows
    )


  rownames(out) <- NULL


  for (column in columns) {

    out[[column]] <-
      suppressWarnings(
        as.numeric(
          out[[column]]
        )
      )


    if (
      any(
        !is.finite(
          out[[column]]
        )
      )
    ) {

      stop(
        paste(
          "Non-finite SCM NPDE covariate:",
          column
        )
      )
    }
  }


  out
}


.cscm_npde_theta_values <- function(
    fit,
    selected) {

  fixed <-
    nlmixr2est::fixef(
      fit
    )


  values <-
    suppressWarnings(
      as.numeric(
        fixed
      )
    )


  names(values) <-
    names(
      fixed
    )


  if (
    !"theta_name" %in%
    names(selected)
  ) {

    selected$theta_name <-
      mapply(
        .cscm_theta_name,
        covariate =
          selected$covariate,
        parameter =
          selected$parameter,
        USE.NAMES = FALSE
      )
  }


  missing <- setdiff(
    selected$theta_name,
    names(values)
  )


  if (length(missing)) {

    stop(
      "SCM NPDE fit missing theta(s): ",
      paste(
        missing,
        collapse = ", "
      )
    )
  }


  list(
    selected =
      selected,

    theta =
      values[
        selected$theta_name
      ]
  )
}


.cscm_npde_effect <- function(
    subject_row,
    selected,
    theta,
    parameter) {

  idx <-
    tolower(
      as.character(
        selected$parameter
      )
    ) ==
    tolower(parameter)


  if (!any(idx)) {
    return(0)
  }


  rows <-
    selected[
      idx,
      ,
      drop = FALSE
    ]


  theta_values <-
    theta[
      rows$theta_name
    ]


  cov_values <-
    vapply(
      rows$covariate_model_column,
      function(column) {

        as.numeric(
          subject_row[[column]]
        )
      },
      numeric(1)
    )


  value <-
    sum(
      theta_values *
      cov_values
    )


  if (!is.finite(value)) {

    stop(
      paste(
        "Non-finite SCM covariate effect for",
        parameter
      )
    )
  }


  as.numeric(
    value
  )
}


.cscm_npde_simulate <- function(
    obs,
    dose,
    parameters,
    subject_covariates,
    selected,
    theta,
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
      as.character(
        dose$ID
      )
    )


  obs_by_id <-
    split(
      obs,
      as.character(
        obs$ID
      )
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
      sim_id %% 25L == 0L
    ) {

      cat(
        "  SCM NPDE simulation ",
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


      sid_character <-
        as.character(
          sid
        )


      osub <-
        obs_by_id[[sid_character]]


      dsub <-
        dose_by_id[[sid_character]]


      cov_row <-
        subject_covariates[
          subject_covariates$ID ==
            sid_character,
          ,
          drop = FALSE
        ]


      if (
        is.null(osub) ||
        !nrow(osub) ||
        is.null(dsub) ||
        !nrow(dsub)
      ) {

        stop(
          paste(
            "SCM NPDE missing observation/dose data for subject",
            sid
          )
        )
      }


      if (
        nrow(cov_row) != 1L
      ) {

        stop(
          paste(
            "SCM NPDE could not resolve one covariate row for subject",
            sid
          )
        )
      }


      cl_cov_effect <-
        .cscm_npde_effect(
          cov_row,
          selected,
          theta,
          "cl"
        )


      vc_cov_effect <-
        .cscm_npde_effect(
          cov_row,
          selected,
          theta,
          "vc"
        )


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
          cl_cov_effect +
          eta_cl
        )


      Vc_i <-
        parameters$Vc *
        exp(
          vc_cov_effect +
          eta_vc
        )


      ipred <-
        vapply(
          osub$TIME,
          .cp6_subject_prediction,
          numeric(1),
          dose_data =
            dsub,
          KA =
            parameters$KA,
          CL =
            CL_i,
          Vc =
            Vc_i,
          Q =
            parameters$Q,
          Vp =
            parameters$Vp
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

          CL_COV_EFFECT =
            as.numeric(
              cl_cov_effect
            ),

          VC_COV_EFFECT =
            as.numeric(
              vc_cov_effect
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
        sim_source$.obs_index
      ),
      ,
      drop = FALSE
    ]


  rownames(sim_source) <- NULL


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
      paste(
        "SCM NPDE simulation row-count mismatch.",
        "Expected",
        expected,
        "obtained",
        nrow(sim_source)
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
        "SCM NPDE did not produce a complete",
        "finite simulated DV dataset."
      )
    )
  }


  expected_index <-
    as.integer(
      obs$.obs_index
    )


  for (
    sim_id in
    seq_len(
      n_sim
    )
  ) {

    current <-
      sim_source$.obs_index[
        sim_source$SIM_ID ==
          sim_id
      ]


    if (
      !identical(
        as.integer(current),
        expected_index
      )
    ) {

      stop(
        paste(
          "SCM NPDE simulation",
          sim_id,
          "does not reproduce the observed design."
        )
      )
    }
  }


  sim_source
}


.cscm_npde_figures <- function(
    observation_level,
    figures_dir) {

  distribution <-
    ggplot2::ggplot(
      observation_level,
      ggplot2::aes(
        x = NPDE
      )
    ) +
    ggplot2::geom_histogram(
      bins = 30
    ) +
    ggplot2::labs(
      title =
        "SCM-Informed NPDE Distribution",
      x =
        "NPDE",
      y =
        "Count"
    ) +
    ggplot2::theme_bw()


  qq <-
    ggplot2::ggplot(
      observation_level,
      ggplot2::aes(
        sample = NPDE
      )
    ) +
    ggplot2::stat_qq() +
    ggplot2::stat_qq_line() +
    ggplot2::labs(
      title =
        "SCM-Informed NPDE Q-Q Plot"
    ) +
    ggplot2::theme_bw()


  versus_time <-
    ggplot2::ggplot(
      observation_level,
      ggplot2::aes(
        x = TIME,
        y = NPDE
      )
    ) +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed"
    ) +
    ggplot2::geom_point(
      alpha = 0.55
    ) +
    ggplot2::geom_smooth(
      method = "loess",
      se = FALSE
    ) +
    ggplot2::labs(
      title =
        "SCM-Informed NPDE vs TIME",
      x =
        "TIME",
      y =
        "NPDE"
    ) +
    ggplot2::theme_bw()


  versus_prediction <-
    ggplot2::ggplot(
      observation_level,
      ggplot2::aes(
        x = PRED_SIM_MEAN,
        y = NPDE
      )
    ) +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed"
    ) +
    ggplot2::geom_point(
      alpha = 0.55
    ) +
    ggplot2::geom_smooth(
      method = "loess",
      se = FALSE
    ) +
    ggplot2::labs(
      title =
        "SCM-Informed NPDE vs Prediction",
      x =
        "Mean simulated prediction",
      y =
        "NPDE"
    ) +
    ggplot2::theme_bw()


  paths <- c(

    distribution =
      file.path(
        figures_dir,
        "scm_npde_distribution.png"
      ),

    qq =
      file.path(
        figures_dir,
        "scm_npde_qq.png"
      ),

    time =
      file.path(
        figures_dir,
        "scm_npde_vs_time.png"
      ),

    prediction =
      file.path(
        figures_dir,
        "scm_npde_vs_prediction.png"
      )
  )


  .cp6_save_plot(
    distribution,
    paths["distribution"]
  )


  .cp6_save_plot(
    qq,
    paths["qq"]
  )


  .cp6_save_plot(
    versus_time,
    paths["time"]
  )


  .cp6_save_plot(
    versus_prediction,
    paths["prediction"]
  )


  paths
}


.cscm_run_npde <- function(
    app_root,
    project_name,
    scm_result,
    n_sim = 20,
    seed = 20260820) {

  .cscm_npde_require(
    app_root
  )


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
      "SCM NPDE n_sim must be at least 2."
    )
  }


  if (!is.finite(seed)) {
    stop(
      "SCM NPDE requires a finite random seed."
    )
  }


  if (
    is.null(scm_result$fit) ||
    !inherits(
      scm_result$fit,
      "nlmixr2FitCore"
    )
  ) {

    stop(
      "SCM NPDE requires a successful SCM-informed nlmixr2 fit."
    )
  }


  prepared <-
    .cp7_prepare_stage07(
      app_root,
      project_name
    )


  event <-
    .cp6_prepare_event_data(
      prepared$stage02$data_path
    )


  design_qc <-
    .cp6_validate_fit_design(
      scm_result$fit,
      event$obs
    )


  parameters <-
    .cp6_extract_parameters(
      scm_result$fit,
      prepared$stage02$selected
    )


  selected <-
    scm_result$selected_relationships


  theta_info <-
    .cscm_npde_theta_values(
      scm_result$fit,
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


  cat(
    "\nSimulating ",
    n_sim,
    " replicate datasets for SCM-informed NPDE...\n",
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


  output_dir <-
    scm_result$output_dir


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


  for (
    directory in
    c(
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


  utils::write.csv(
    sim_source,
    file.path(
      simulations_dir,
      "scm_npde_simulated_observations_long.csv"
    ),
    row.names = FALSE
  )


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


  names(simulated_npde) <-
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
      "SCM NPDE produced no finite NPDE values."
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
      "primary_ties_false"
    )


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


  expected_n <-
    nrow(
      event$obs
    )


  actual_n <-
    sum(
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


  review_flags <-
    data.frame(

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

        actual_n !=
          expected_n,

        !is.finite(
          npde_mean
        ) ||
        abs(
          npde_mean
        ) >
        0.10,

        !is.finite(
          npde_variance
        ) ||
        npde_variance <
        0.80 ||
        npde_variance >
        1.25,

        !is.finite(
          global_p
        ) ||
        global_p <
        0.01,

        !is.finite(
          extreme_pct
        ) ||
        extreme_pct >
        1,

        !is.finite(
          spearman_time
        ) ||
        abs(
          spearman_time
        ) >
        0.20,

        !is.finite(
          spearman_prediction
        ) ||
        abs(
          spearman_prediction
        ) >
        0.20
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


  formal <-
    n_sim >=
    200L


  qualification_status <-
    if (formal) {
      diagnostic_status
    } else {
      "DEVELOPMENT"
    }


  summary <-
    cbind(

      data.frame(

        n_sim =
          n_sim,

        run_type =
          if (formal) {
            "FORMAL COMPARISON"
          } else {
            "DEVELOPMENT"
          },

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


  utils::write.csv(
    design_qc,
    file.path(
      tables_dir,
      "scm_npde_design_qc.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    summary,
    file.path(
      tables_dir,
      "scm_npde_summary.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    gof,
    file.path(
      tables_dir,
      "scm_npde_gof_tests.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    review_flags,
    file.path(
      tables_dir,
      "scm_npde_diagnostic_flags.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    observation_level,
    file.path(
      tables_dir,
      "scm_npde_observation_level.csv"
    ),
    row.names = FALSE
  )


  saveRDS(
    npde_object,
    file.path(
      simulations_dir,
      "scm_npde_primary.rds"
    )
  )


  figure_paths <-
    .cscm_npde_figures(
      observation_level,
      figures_dir
    )


  if (
    exists(
      ".cscm_manifest",
      mode = "function",
      inherits = TRUE
    )
  ) {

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
  }


  list(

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
