
suppressPackageStartupMessages({
  library(nlmixr2est)
  library(rxode2)
  library(dplyr)
  library(readr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
})

cat("\n")
cat("============================================================\n")
cat("AI08 FINAL BOOTSTRAP QUALIFICATION\n")
cat("500 SUBJECT-LEVEL NONPARAMETRIC REPLICATES\n")
cat("============================================================\n\n")


# =========================================================================
# SETTINGS
# =========================================================================

N_BOOT <- 500L
BOOT_SEED <- 20260816L

# Successful fits are summarized in checkpoint CSVs.
# Large successful nlmixr2 RDS objects are intentionally not archived.
SAVE_ALL_SUCCESSFUL_FITS <- FALSE


# =========================================================================
# PATHS
# =========================================================================

fit_file <- paste0(
  "projects/oral_ai_validation/results/",
  "07_AI_NLME_Refit/Fits/",
  "AI_CUMULATIVE.rds"
)

result_dir <- paste0(
  "projects/oral_ai_validation/results/",
  "08_AI_Model_Qualification"
)

tables_dir <- file.path(
  result_dir,
  "Tables"
)

figures_dir <- file.path(
  result_dir,
  "Figures"
)

bootstrap_dir <- file.path(
  result_dir,
  "Bootstrap"
)

checkpoint_dir <- file.path(
  bootstrap_dir,
  "ReplicateResults"
)

review_fit_dir <- file.path(
  bootstrap_dir,
  "ReviewFits"
)

success_fit_dir <- file.path(
  bootstrap_dir,
  "Fits"
)

dir.create(
  tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  figures_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  checkpoint_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  review_fit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

if (SAVE_ALL_SUCCESSFUL_FITS) {
  dir.create(
    success_fit_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
}


# =========================================================================
# HELPERS
# =========================================================================

extract_message <- function(fit) {

  x <- tryCatch(
    fit$message,
    error = function(e) NULL
  )

  if (is.null(x)) {
    return("")
  }

  paste(
    as.character(x),
    collapse = " | "
  )
}


software_convergence_gate <- function(fit) {

  msg <- extract_message(fit)

  if (!nzchar(msg)) {
    return(TRUE)
  }

  !grepl(
    paste(
      c(
        "false convergence",
        "failed",
        "failure",
        "fatal error"
      ),
      collapse = "|"
    ),
    msg,
    ignore.case = TRUE
  )
}


safe_objf <- function(fit) {

  tryCatch(
    as.numeric(fit$objf[[1]]),
    error = function(e) NA_real_
  )
}


safe_metric <- function(expr) {

  tryCatch(
    as.numeric(expr),
    error = function(e) NA_real_
  )
}


checkpoint_file <- function(replicate_id) {

  file.path(
    checkpoint_dir,
    sprintf(
      "AI08_BOOT_%03d.csv",
      replicate_id
    )
  )
}


empty_result <- function(
  replicate_id,
  status,
  message,
  runtime_minutes,
  unique_sources
) {

  tibble(

    REPLICATE = replicate_id,

    STATUS = status,

    FIT_SUCCESS = FALSE,

    SOFTWARE_CONVERGENCE_GATE = FALSE,

    N_UNIQUE_SOURCE_SUBJECTS =
      unique_sources,

    RUNTIME_MINUTES =
      runtime_minutes,

    FIT_MESSAGE =
      message,

    OBJF = NA_real_,

    AIC = NA_real_,

    BIC = NA_real_,

    tka = NA_real_,
    tcl = NA_real_,
    tvc = NA_real_,
    tq = NA_real_,
    tvp = NA_real_,

    KA = NA_real_,
    CL_REF = NA_real_,
    Vc_REF = NA_real_,
    Q = NA_real_,
    Vp = NA_real_,

    prop.sd = NA_real_,

    theta_crcl_cl = NA_real_,
    theta_wt_cl = NA_real_,
    theta_wt_vc = NA_real_,

    omega_eta_cl_var = NA_real_,
    omega_eta_vc_var = NA_real_
  )
}


# =========================================================================
# LOAD FINAL AI MODEL
# =========================================================================

if (!file.exists(fit_file)) {

  stop(
    "AI cumulative fit missing: ",
    fit_file
  )
}


final_fit <- readRDS(
  fit_file
)


if (!inherits(final_fit, "nlmixr2FitCore")) {

  stop(
    "AI_CUMULATIVE.rds is not an nlmixr2 fit."
  )
}


final_fixed <- nlmixr2est::fixef(
  final_fit
)


expected_fixed <- c(
  "tka",
  "tcl",
  "tvc",
  "tq",
  "tvp",
  "prop.sd",
  "theta_crcl_cl",
  "theta_wt_cl",
  "theta_wt_vc"
)


if (!all(expected_fixed %in% names(final_fixed))) {

  stop(
    "Missing expected fixed effects."
  )
}


if (
  any(
    !is.finite(
      final_fixed[
        expected_fixed
      ]
    )
  )
) {

  stop(
    "Non-finite final fixed effect detected."
  )
}


cat("FINAL AI FIXED EFFECTS\n")
cat("----------------------\n")

print(
  final_fixed[
    expected_fixed
  ]
)


cat("\nFINAL OMEGA\n")
cat("-----------\n")

print(
  final_fit$omega
)


# =========================================================================
# STARTING-VALUE SAFETY CHECK
# =========================================================================

start_ui <- rxode2::as.rxUi(
  final_fit
)

population_ini <- start_ui$iniDf[
  !is.na(start_ui$iniDf$ntheta) &
    !start_ui$iniDf$fix,
  ,
  drop = FALSE
]


if (
  any(!is.finite(population_ini$est))
) {

  stop(
    "Non-finite bootstrap starting value."
  )
}


if (
  any(
    abs(population_ini$est) <
      1e-5
  )
) {

  print(
    population_ini[
      abs(population_ini$est) <
        1e-5,
      ,
      drop = FALSE
    ]
  )

  stop(
    "Bootstrap blocked: near-zero estimated population start detected."
  )
}


cat("\nStarting-value safety check: PASS\n")


# =========================================================================
# ORIGINAL EVENT DATA
# =========================================================================

original_data <- nlme::getData(
  final_fit
) %>%
  as.data.frame()


subject_ids <- sort(
  unique(
    original_data$ID
  )
)


if (
  nrow(original_data) != 800 ||
  length(subject_ids) != 100 ||
  sum(original_data$EVID == 1) != 100 ||
  sum(
    original_data$EVID == 0 &
      original_data$MDV == 0
  ) != 700
) {

  stop(
    "Final model event dataset failed bootstrap QC."
  )
}


cat("\nORIGINAL DATA\n")
cat("-------------\n")
cat("Rows:     ", nrow(original_data), "\n")
cat("Subjects: ", length(subject_ids), "\n")
cat("Doses:    ", sum(original_data$EVID == 1), "\n")
cat(
  "Obs:      ",
  sum(
    original_data$EVID == 0 &
      original_data$MDV == 0
  ),
  "\n"
)


# =========================================================================
# BOOTSTRAP SETTINGS AUDIT
# =========================================================================

settings <- tibble(

  SETTING = c(
    "model",
    "replicates",
    "seed",
    "resampling_unit",
    "estimation_method",
    "max_outer_iterations",
    "max_inner_iterations",
    "successful_fit_cache"
  ),

  VALUE = c(
    "AI_CUMULATIVE",
    as.character(N_BOOT),
    as.character(BOOT_SEED),
    "Subject ID",
    "FOCEi",
    "5000",
    "1000",
    as.character(
      SAVE_ALL_SUCCESSFUL_FITS
    )
  )
)


write_csv(
  settings,
  file.path(
    tables_dir,
    "ai08_bootstrap_settings.csv"
  )
)


# =========================================================================
# FOCEI CONTROL
# =========================================================================

focei_control <- nlmixr2est::foceiControl(
  print = 0,
  maxOuterIterations = 5000,
  maxInnerIterations = 1000
)


# =========================================================================
# FIT ONE BOOTSTRAP REPLICATE
# =========================================================================

fit_one_bootstrap <- function(replicate_id) {

  cp_file <- checkpoint_file(
    replicate_id
  )


  # -----------------------------------------------------------------------
  # Resume support
  # -----------------------------------------------------------------------

  if (file.exists(cp_file)) {

    cat(
      "Replicate ",
      replicate_id,
      " already checkpointed; skipping.\n",
      sep = ""
    )

    return(
      read_csv(
        cp_file,
        show_col_types = FALSE
      )
    )
  }


  cat("\n")
  cat("------------------------------------------------------------\n")
  cat(
    "Bootstrap replicate ",
    replicate_id,
    " of ",
    N_BOOT,
    "\n",
    sep = ""
  )


  started <- Sys.time()


  # Each replicate gets its own deterministic resampling seed.
  set.seed(
    BOOT_SEED +
      replicate_id
  )


  sampled_ids <- sample(
    subject_ids,
    size = length(subject_ids),
    replace = TRUE
  )


  boot_data <- lapply(
    seq_along(sampled_ids),
    function(i) {

      source_id <- sampled_ids[[i]]

      x <- original_data[
        original_data$ID == source_id,
        ,
        drop = FALSE
      ]

      x$ID <- i

      x
    }
  ) %>%
    bind_rows() %>%
    arrange(
      ID,
      TIME,
      desc(EVID)
    )


  # -----------------------------------------------------------------------
  # Event/covariate QC
  # -----------------------------------------------------------------------

  cov_qc <- boot_data %>%
    group_by(ID) %>%
    summarise(

      N_WT =
        n_distinct(
          WT[
            !is.na(WT)
          ]
        ),

      N_CRCL =
        n_distinct(
          CRCL[
            !is.na(CRCL)
          ]
        ),

      N_DOSE =
        sum(EVID == 1),

      N_OBS =
        sum(
          EVID == 0 &
            MDV == 0
        ),

      .groups = "drop"
    )


  dataset_ok <- (

    nrow(boot_data) == 800 &&

    n_distinct(
      boot_data$ID
    ) == 100 &&

    sum(
      boot_data$EVID == 1
    ) == 100 &&

    sum(
      boot_data$EVID == 0 &
        boot_data$MDV == 0
    ) == 700 &&

    all(
      cov_qc$N_WT == 1
    ) &&

    all(
      cov_qc$N_CRCL == 1
    ) &&

    all(
      cov_qc$N_DOSE == 1
    ) &&

    all(
      cov_qc$N_OBS == 7
    )
  )


  if (!dataset_ok) {

    runtime_minutes <- as.numeric(
      difftime(
        Sys.time(),
        started,
        units = "mins"
      )
    )


    row <- empty_result(
      replicate_id = replicate_id,
      status = "dataset_qc_failed",
      message = "Bootstrap event/covariate QC failed",
      runtime_minutes = runtime_minutes,
      unique_sources =
        length(
          unique(sampled_ids)
        )
    )


    write_csv(
      row,
      cp_file
    )

    return(row)
  }


  # -----------------------------------------------------------------------
  # Fresh copy of final fitted model
  # -----------------------------------------------------------------------

  boot_ui <- rxode2::as.rxUi(
    final_fit
  )


  # -----------------------------------------------------------------------
  # FOCEI fit
  # -----------------------------------------------------------------------

  boot_fit <- tryCatch(

    nlmixr2est::nlmixr2(
      boot_ui,
      data = boot_data,
      est = "focei",
      control = focei_control
    ),

    error = function(e) e
  )


  runtime_minutes <- as.numeric(
    difftime(
      Sys.time(),
      started,
      units = "mins"
    )
  )


  # -----------------------------------------------------------------------
  # Hard fitting failure
  # -----------------------------------------------------------------------

  if (inherits(boot_fit, "error")) {

    row <- empty_result(

      replicate_id =
        replicate_id,

      status =
        "fit_error",

      message =
        conditionMessage(
          boot_fit
        ),

      runtime_minutes =
        runtime_minutes,

      unique_sources =
        length(
          unique(sampled_ids)
        )
    )


    write_csv(
      row,
      cp_file
    )


    cat(
      "FIT ERROR: ",
      conditionMessage(boot_fit),
      "\n",
      sep = ""
    )


    return(row)
  }


  # -----------------------------------------------------------------------
  # Parameter extraction
  # -----------------------------------------------------------------------

  fixed <- tryCatch(

    nlmixr2est::fixef(
      boot_fit
    ),

    error = function(e) numeric(0)
  )


  omega <- tryCatch(

    as.matrix(
      boot_fit$omega
    ),

    error = function(e) NULL
  )


  fixed_ok <- (

    all(
      expected_fixed %in%
        names(fixed)
    ) &&

    all(
      is.finite(
        fixed[
          expected_fixed
        ]
      )
    )
  )


  omega_ok <- (

    !is.null(omega) &&

    all(
      c(
        "eta_cl",
        "eta_vc"
      ) %in%
        rownames(omega)
    ) &&

    is.finite(
      omega[
        "eta_cl",
        "eta_cl"
      ]
    ) &&

    is.finite(
      omega[
        "eta_vc",
        "eta_vc"
      ]
    )
  )


  objf <- safe_objf(
    boot_fit
  )


  convergence_ok <- software_convergence_gate(
    boot_fit
  )


  fit_success <- (
    fixed_ok &&
    omega_ok &&
    is.finite(objf)
  )


  full_pass <- (
    fit_success &&
    convergence_ok
  )


  status <- if (full_pass) {

    "success"

  } else if (!fit_success) {

    "parameter_extraction_failed"

  } else {

    "software_convergence_review"
  }


  msg <- extract_message(
    boot_fit
  )


  # -----------------------------------------------------------------------
  # Save review fit if needed
  # -----------------------------------------------------------------------

  if (!full_pass) {

    saveRDS(
      boot_fit,
      file.path(
        review_fit_dir,
        sprintf(
          "AI08_BOOT_REVIEW_%03d.rds",
          replicate_id
        )
      )
    )
  }


  if (
    full_pass &&
    SAVE_ALL_SUCCESSFUL_FITS
  ) {

    saveRDS(
      boot_fit,
      file.path(
        success_fit_dir,
        sprintf(
          "AI08_BOOT_%03d.rds",
          replicate_id
        )
      )
    )
  }


  if (!fixed_ok || !omega_ok) {

    row <- empty_result(

      replicate_id =
        replicate_id,

      status =
        status,

      message =
        msg,

      runtime_minutes =
        runtime_minutes,

      unique_sources =
        length(
          unique(sampled_ids)
        )
    )


    row$OBJF <- objf

    row$SOFTWARE_CONVERGENCE_GATE <-
      convergence_ok


    write_csv(
      row,
      cp_file
    )


    return(row)
  }


  # -----------------------------------------------------------------------
  # Natural-scale reference parameters
  #
  # CL_REF = typical CL at CRCL_REF and WT_REF.
  # Vc_REF = typical Vc at WT_REF.
  # -----------------------------------------------------------------------

  row <- tibble(

    REPLICATE =
      replicate_id,

    STATUS =
      status,

    FIT_SUCCESS =
      fit_success,

    SOFTWARE_CONVERGENCE_GATE =
      convergence_ok,

    N_UNIQUE_SOURCE_SUBJECTS =
      length(
        unique(sampled_ids)
      ),

    RUNTIME_MINUTES =
      runtime_minutes,

    FIT_MESSAGE =
      msg,

    OBJF =
      objf,

    AIC =
      safe_metric(
        AIC(boot_fit)
      ),

    BIC =
      safe_metric(
        BIC(boot_fit)
      ),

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

    KA =
      exp(
        unname(
          fixed["tka"]
        )
      ),

    CL_REF =
      exp(
        unname(
          fixed["tcl"]
        )
      ),

    Vc_REF =
      exp(
        unname(
          fixed["tvc"]
        )
      ),

    Q =
      exp(
        unname(
          fixed["tq"]
        )
      ),

    Vp =
      exp(
        unname(
          fixed["tvp"]
        )
      ),

    prop.sd =
      unname(
        fixed["prop.sd"]
      ),

    theta_crcl_cl =
      unname(
        fixed["theta_crcl_cl"]
      ),

    theta_wt_cl =
      unname(
        fixed["theta_wt_cl"]
      ),

    theta_wt_vc =
      unname(
        fixed["theta_wt_vc"]
      ),

    omega_eta_cl_var =
      omega[
        "eta_cl",
        "eta_cl"
      ],

    omega_eta_vc_var =
      omega[
        "eta_vc",
        "eta_vc"
      ]
  )


  write_csv(
    row,
    cp_file
  )


  cat(
    "STATUS: ",
    status,
    "\n",
    sep = ""
  )

  cat(
    "OBJF: ",
    round(
      objf,
      3
    ),
    "\n",
    sep = ""
  )

  cat(
    "MESSAGE: ",
    msg,
    "\n",
    sep = ""
  )


  row
}


# =========================================================================
# RUN / RESUME 500 REPLICATES
# =========================================================================

for (
  replicate_id in seq_len(
    N_BOOT
  )
) {

  fit_one_bootstrap(
    replicate_id
  )
}


# =========================================================================
# LOAD ALL CHECKPOINTS
# =========================================================================

checkpoint_files <- vapply(
  seq_len(N_BOOT),
  checkpoint_file,
  character(1)
)


missing_checkpoints <- checkpoint_files[
  !file.exists(
    checkpoint_files
  )
]


if (length(missing_checkpoints) > 0) {

  stop(
    "Bootstrap ended with missing checkpoints: ",
    paste(
      basename(
        missing_checkpoints
      ),
      collapse = ", "
    )
  )
}


bootstrap_results <- lapply(
  checkpoint_files,
  function(path) {

    read_csv(
      path,
      show_col_types = FALSE
    )
  }
) %>%
  bind_rows() %>%
  arrange(
    REPLICATE
  )


write_csv(
  bootstrap_results,
  file.path(
    tables_dir,
    "ai08_bootstrap_500_replicate_results.csv"
  )
)


# =========================================================================
# BOOTSTRAP SUCCESS SUMMARY
# =========================================================================

bootstrap_summary <- bootstrap_results %>%
  summarise(

    ATTEMPTED_REPLICATES =
      N_BOOT,

    SUCCESSFUL_REPLICATES =
      sum(
        STATUS == "success"
      ),

    FAILED_OR_REVIEW_REPLICATES =
      sum(
        STATUS != "success"
      ),

    SUCCESS_RATE_PERCENT =
      100 *
      mean(
        STATUS == "success"
      ),

    MEDIAN_RUNTIME_MINUTES =
      median(
        RUNTIME_MINUTES,
        na.rm = TRUE
      )
  )


write_csv(
  bootstrap_summary,
  file.path(
    tables_dir,
    "ai08_bootstrap_500_summary.csv"
  )
)


cat("\n")
cat("============================================================\n")
cat("FINAL BOOTSTRAP SUMMARY\n")
cat("============================================================\n")

print(
  bootstrap_summary
)


# =========================================================================
# FAILED / REVIEW LOG
# =========================================================================

review_log <- bootstrap_results %>%
  filter(
    STATUS != "success"
  ) %>%
  select(
    REPLICATE,
    STATUS,
    FIT_SUCCESS,
    SOFTWARE_CONVERGENCE_GATE,
    OBJF,
    FIT_MESSAGE
  )


write_csv(
  review_log,
  file.path(
    tables_dir,
    "ai08_bootstrap_failed_or_review_replicates.csv"
  )
)


# =========================================================================
# FINAL MODEL REFERENCE VALUES
# =========================================================================

final_parameter_values <- c(

  KA =
    exp(
      unname(
        final_fixed["tka"]
      )
    ),

  CL_REF =
    exp(
      unname(
        final_fixed["tcl"]
      )
    ),

  Vc_REF =
    exp(
      unname(
        final_fixed["tvc"]
      )
    ),

  Q =
    exp(
      unname(
        final_fixed["tq"]
      )
    ),

  Vp =
    exp(
      unname(
        final_fixed["tvp"]
      )
    ),

  prop.sd =
    unname(
      final_fixed["prop.sd"]
    ),

  theta_crcl_cl =
    unname(
      final_fixed["theta_crcl_cl"]
    ),

  theta_wt_cl =
    unname(
      final_fixed["theta_wt_cl"]
    ),

  theta_wt_vc =
    unname(
      final_fixed["theta_wt_vc"]
    ),

  omega_eta_cl_var =
    final_fit$omega[
      "eta_cl",
      "eta_cl"
    ],

  omega_eta_vc_var =
    final_fit$omega[
      "eta_vc",
      "eta_vc"
    ]
)


parameter_columns <- names(
  final_parameter_values
)


# =========================================================================
# EMPIRICAL BOOTSTRAP UNCERTAINTY
# =========================================================================

successful_results <- bootstrap_results %>%
  filter(
    STATUS == "success"
  )


if (nrow(successful_results) == 0) {

  stop(
    "No successful bootstrap replicates."
  )
}


uncertainty_rows <- lapply(
  parameter_columns,
  function(parameter_name) {

    values <- successful_results[
      [
        parameter_name
      ]
    ]


    values <- values[
      is.finite(values)
    ]


    final_value <- unname(
      final_parameter_values[
        parameter_name
      ]
    )


    if (length(values) == 0) {

      return(
        tibble(

          PARAMETER =
            parameter_name,

          N_SUCCESS =
            0L,

          FINAL_ESTIMATE =
            final_value,

          BOOTSTRAP_MEAN =
            NA_real_,

          BOOTSTRAP_MEDIAN =
            NA_real_,

          BOOTSTRAP_SD =
            NA_real_,

          BOOTSTRAP_P2_5 =
            NA_real_,

          BOOTSTRAP_P97_5 =
            NA_real_,

          PERCENT_BIAS_VS_FINAL =
            NA_real_,

          FINAL_INSIDE_95CI =
            FALSE
        )
      )
    }


    boot_mean <- mean(
      values
    )

    boot_median <- median(
      values
    )

    lower <- as.numeric(
      quantile(
        values,
        0.025,
        names = FALSE
      )
    )

    upper <- as.numeric(
      quantile(
        values,
        0.975,
        names = FALSE
      )
    )


    tibble(

      PARAMETER =
        parameter_name,

      N_SUCCESS =
        length(values),

      FINAL_ESTIMATE =
        final_value,

      BOOTSTRAP_MEAN =
        boot_mean,

      BOOTSTRAP_MEDIAN =
        boot_median,

      BOOTSTRAP_SD =
        sd(values),

      BOOTSTRAP_P2_5 =
        lower,

      BOOTSTRAP_P97_5 =
        upper,

      PERCENT_BIAS_VS_FINAL =
        100 *
        (
          boot_median -
            final_value
        ) /
        final_value,

      FINAL_INSIDE_95CI =
        (
          final_value >= lower &&
          final_value <= upper
        )
    )
  }
) %>%
  bind_rows() %>%
  mutate(

    ABS_PERCENT_BIAS =
      abs(
        PERCENT_BIAS_VS_FINAL
      ),

    BIAS_GT_20_PERCENT =
      ABS_PERCENT_BIAS > 20,

    PARAMETER_FLAG =
      (
        !FINAL_INSIDE_95CI |
        BIAS_GT_20_PERCENT |
        !is.finite(
          BOOTSTRAP_MEDIAN
        )
      )
  )


write_csv(
  uncertainty_rows,
  file.path(
    tables_dir,
    "ai08_bootstrap_500_parameter_uncertainty.csv"
  )
)


cat("\n")
cat("BOOTSTRAP PARAMETER UNCERTAINTY\n")
cat("-------------------------------\n")

print(
  uncertainty_rows,
  n = Inf
)


# =========================================================================
# AI THETA SUMMARY
# =========================================================================

theta_summary <- uncertainty_rows %>%
  filter(
    PARAMETER %in%
      c(
        "theta_crcl_cl",
        "theta_wt_cl",
        "theta_wt_vc"
      )
  )


write_csv(
  theta_summary,
  file.path(
    tables_dir,
    "ai08_bootstrap_500_ai_theta_summary.csv"
  )
)


cat("\n")
cat("AI COVARIATE THETA BOOTSTRAP SUMMARY\n")
cat("------------------------------------\n")

print(
  theta_summary,
  n = Inf
)


# =========================================================================
# BOOTSTRAP DISTRIBUTION FIGURES
# =========================================================================

bootstrap_long <- successful_results %>%
  select(
    REPLICATE,
    all_of(
      parameter_columns
    )
  ) %>%
  pivot_longer(

    cols =
      all_of(
        parameter_columns
      ),

    names_to =
      "PARAMETER",

    values_to =
      "ESTIMATE"
  )


for (
  parameter_name in parameter_columns
) {

  plot_data <- bootstrap_long %>%
    filter(
      PARAMETER ==
        parameter_name,
      is.finite(
        ESTIMATE
      )
    )


  if (nrow(plot_data) == 0) {
    next
  }


  final_value <- unname(
    final_parameter_values[
      parameter_name
    ]
  )


  p <- ggplot(
    plot_data,
    aes(
      x = ESTIMATE
    )
  ) +

    geom_histogram(
      bins = 30
    ) +

    geom_vline(
      xintercept =
        final_value,
      linetype =
        "dashed"
    ) +

    labs(
      title =
        paste(
          "AI08 Bootstrap Distribution:",
          parameter_name
        ),
      subtitle =
        "Dashed line = final AI_CUMULATIVE estimate",
      x =
        parameter_name,
      y =
        "Count"
    ) +

    theme_bw()


  ggsave(
    file.path(
      figures_dir,
      paste0(
        "ai08_bootstrap_distribution_",
        make.names(
          parameter_name
        ),
        ".png"
      )
    ),
    p,
    width = 6,
    height = 5,
    dpi = 300
  )
}


# =========================================================================
# FINAL BOOTSTRAP INTERPRETATION
# =========================================================================

success_rate <-
  bootstrap_summary$
    SUCCESS_RATE_PERCENT[
      [1]
    ]


bootstrap_stability <- case_when(

  success_rate >= 95 ~
    "PASS",

  success_rate >= 80 ~
    "REVIEW",

  TRUE ~
    "CONCERN"
)


n_parameters_flagged <- sum(
  uncertainty_rows$
    PARAMETER_FLAG,
  na.rm = TRUE
)


bootstrap_qualification <- if (
  bootstrap_stability == "PASS" &&
  n_parameters_flagged == 0
) {

  "PASS"

} else {

  "REVIEW"
}


interpretation <- tibble(

  ITEM = c(

    "Bootstrap replicates attempted",

    "Successful bootstrap replicates",

    "Bootstrap success rate",

    "Bootstrap stability gate",

    "Parameters with final estimate outside empirical 95% CI",

    "Parameters with absolute median bias >20%",

    "Total parameters flagged",

    "AI08 bootstrap qualification"
  ),

  VALUE = c(

    as.character(
      N_BOOT
    ),

    as.character(
      bootstrap_summary$
        SUCCESSFUL_REPLICATES[
          [1]
        ]
    ),

    paste0(
      round(
        success_rate,
        2
      ),
      "%"
    ),

    bootstrap_stability,

    as.character(
      sum(
        !uncertainty_rows$
          FINAL_INSIDE_95CI,
        na.rm = TRUE
      )
    ),

    as.character(
      sum(
        uncertainty_rows$
          BIAS_GT_20_PERCENT,
        na.rm = TRUE
      )
    ),

    as.character(
      n_parameters_flagged
    ),

    bootstrap_qualification
  )
)


write_csv(
  interpretation,
  file.path(
    tables_dir,
    "ai08_bootstrap_500_interpretation.csv"
  )
)


cat("\n")
cat("FINAL BOOTSTRAP INTERPRETATION\n")
cat("------------------------------\n")

print(
  interpretation,
  n = Inf
)


cat("\n")
cat("============================================================\n")

cat(
  "AI08 BOOTSTRAP QUALIFICATION: ",
  bootstrap_qualification,
  "\n",
  sep = ""
)

cat("============================================================\n")

