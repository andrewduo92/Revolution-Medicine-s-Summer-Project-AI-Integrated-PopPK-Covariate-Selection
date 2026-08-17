
suppressPackageStartupMessages({
  library(nlmixr2est)
  library(rxode2)
  library(dplyr)
  library(readr)
  library(tibble)
})

cat("\n")
cat("============================================================\n")
cat("AI08 BOOTSTRAP SMOKE TEST - 20 REPLICATES\n")
cat("SUBJECT-LEVEL NONPARAMETRIC BOOTSTRAP\n")
cat("NOT FINAL QUALIFICATION\n")
cat("============================================================\n\n")


# =========================================================================
# SETTINGS
# =========================================================================

N_BOOT <- 20L
BOOT_SEED <- 20260816L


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

bootstrap_dir <- file.path(
  result_dir,
  "Bootstrap"
)

smoke_fit_dir <- file.path(
  bootstrap_dir,
  "SmokeFits"
)

dir.create(
  tables_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  smoke_fit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


# =========================================================================
# HELPERS
# =========================================================================

extract_message <- function(fit) {

  message <- tryCatch(
    fit$message,
    error = function(e) NULL
  )

  if (is.null(message)) {
    return("")
  }

  paste(
    as.character(message),
    collapse = " | "
  )
}


software_convergence_gate <- function(fit) {

  message <- extract_message(fit)

  if (!nzchar(message)) {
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
    message,
    ignore.case = TRUE
  )
}


safe_objf <- function(fit) {

  tryCatch(
    as.numeric(
      fit$objf[[1]]
    ),
    error = function(e) NA_real_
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
    "Final AI fit does not contain all expected fixed effects."
  )
}


cat("FINAL AI FIXED EFFECTS\n")
cat("----------------------\n")
print(
  final_fixed[
    expected_fixed
  ]
)


# =========================================================================
# BOOTSTRAP STARTING-MODEL AUDIT
# =========================================================================

start_ui <- rxode2::as.rxUi(
  final_fit
)

ini_df <- start_ui$iniDf

population_ini <- ini_df[
  !is.na(ini_df$ntheta) &
    !ini_df$fix,
  ,
  drop = FALSE
]


cat("\nBOOTSTRAP STARTING VALUES\n")
cat("-------------------------\n")

print(
  population_ini[
    ,
    intersect(
      c(
        "name",
        "ntheta",
        "lower",
        "est",
        "upper",
        "fix"
      ),
      names(population_ini)
    ),
    drop = FALSE
  ]
)


if (
  any(!is.finite(population_ini$est))
) {
  stop(
    "Non-finite bootstrap starting parameter detected."
  )
}


near_zero <- population_ini[
  abs(population_ini$est) < 1e-5,
  ,
  drop = FALSE
]


cat(
  "\nEstimated population parameters near zero: ",
  nrow(near_zero),
  "\n",
  sep = ""
)


if (nrow(near_zero) > 0) {

  print(near_zero)

  stop(
    "Bootstrap blocked because a fitted population parameter ",
    "would trigger the old zero-start scaling concern."
  )
}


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
  length(subject_ids) != 100
) {
  stop(
    "Unexpected AI cumulative event dataset dimensions."
  )
}


# =========================================================================
# FOCEI CONTROL
# =========================================================================

focei_control <- nlmixr2est::foceiControl(
  print = 0,
  maxOuterIterations = 5000,
  maxInnerIterations = 1000
)


# =========================================================================
# BOOTSTRAP LOOP
# =========================================================================

set.seed(
  BOOT_SEED
)


result_rows <- vector(
  "list",
  N_BOOT
)


parameter_rows <- vector(
  "list",
  N_BOOT
)


for (replicate_id in seq_len(N_BOOT)) {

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


  sampled_ids <- sample(
    subject_ids,
    size = length(subject_ids),
    replace = TRUE
  )


  boot_data <- lapply(
    seq_along(sampled_ids),
    function(i) {

      source_id <- sampled_ids[[i]]

      subject_data <- original_data[
        original_data$ID == source_id,
        ,
        drop = FALSE
      ]

      subject_data$ID <- i

      subject_data
    }
  ) %>%
    bind_rows()


  # -----------------------------------------------------------------------
  # Bootstrap dataset QC
  # -----------------------------------------------------------------------

  dataset_ok <- (
    nrow(boot_data) == 800 &&
    length(unique(boot_data$ID)) == 100 &&
    sum(boot_data$EVID == 1) == 100 &&
    sum(
      boot_data$EVID == 0 &
      boot_data$MDV == 0
    ) == 700
  )


  if (!dataset_ok) {
    stop(
      "Bootstrap dataset QC failed for replicate ",
      replicate_id
    )
  }


  # -----------------------------------------------------------------------
  # Fresh model copy starting from final fitted estimates
  # -----------------------------------------------------------------------

  boot_ui <- rxode2::as.rxUi(
    final_fit
  )


  # -----------------------------------------------------------------------
  # Fit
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
  # Failed fit
  # -----------------------------------------------------------------------

  if (inherits(boot_fit, "error")) {

    cat(
      "FIT FAILED: ",
      conditionMessage(boot_fit),
      "\n",
      sep = ""
    )


    result_rows[[replicate_id]] <- tibble(
      REPLICATE = replicate_id,
      FIT_SUCCESS = FALSE,
      SOFTWARE_CONVERGENCE_GATE = FALSE,
      OBJF = NA_real_,
      RUNTIME_MINUTES = runtime_minutes,
      N_UNIQUE_SOURCE_SUBJECTS =
        length(unique(sampled_ids)),
      FIT_MESSAGE = conditionMessage(
        boot_fit
      )
    )


    parameter_rows[[replicate_id]] <- NULL

    next
  }


  # -----------------------------------------------------------------------
  # Successful fit extraction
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
    all(expected_fixed %in% names(fixed)) &&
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
      ) %in% rownames(omega)
    ) &&
    is.finite(
      omega["eta_cl", "eta_cl"]
    ) &&
    is.finite(
      omega["eta_vc", "eta_vc"]
    )
  )


  convergence_ok <- software_convergence_gate(
    boot_fit
  )


  objf <- safe_objf(
    boot_fit
  )


  fit_success <- (
    fixed_ok &&
    omega_ok &&
    is.finite(objf)
  )


  message <- extract_message(
    boot_fit
  )


  cat(
    "FIT_SUCCESS: ",
    fit_success,
    "\n",
    sep = ""
  )

  cat(
    "SOFTWARE_CONVERGENCE_GATE: ",
    convergence_ok,
    "\n",
    sep = ""
  )

  cat(
    "OBJF: ",
    objf,
    "\n",
    sep = ""
  )

  cat(
    "MESSAGE: ",
    message,
    "\n",
    sep = ""
  )


  result_rows[[replicate_id]] <- tibble(
    REPLICATE = replicate_id,
    FIT_SUCCESS = fit_success,
    SOFTWARE_CONVERGENCE_GATE =
      convergence_ok,
    OBJF = objf,
    RUNTIME_MINUTES =
      runtime_minutes,
    N_UNIQUE_SOURCE_SUBJECTS =
      length(unique(sampled_ids)),
    FIT_MESSAGE = message
  )


  if (fit_success) {

    parameter_rows[[replicate_id]] <- tibble(

      REPLICATE = replicate_id,

      tka =
        unname(fixed["tka"]),

      tcl =
        unname(fixed["tcl"]),

      tvc =
        unname(fixed["tvc"]),

      tq =
        unname(fixed["tq"]),

      tvp =
        unname(fixed["tvp"]),

      prop.sd =
        unname(fixed["prop.sd"]),

      theta_crcl_cl =
        unname(fixed["theta_crcl_cl"]),

      theta_wt_cl =
        unname(fixed["theta_wt_cl"]),

      theta_wt_vc =
        unname(fixed["theta_wt_vc"]),

      omega_eta_cl_var =
        omega["eta_cl", "eta_cl"],

      omega_eta_vc_var =
        omega["eta_vc", "eta_vc"]
    )


    saveRDS(
      boot_fit,
      file.path(
        smoke_fit_dir,
        sprintf(
          "AI08_BOOT_SMOKE_%03d.rds",
          replicate_id
        )
      )
    )
  }
}


# =========================================================================
# COMBINE RESULTS
# =========================================================================

fit_results <- bind_rows(
  result_rows
)


parameter_results <- bind_rows(
  parameter_rows
)


write_csv(
  fit_results,
  file.path(
    tables_dir,
    "ai08_bootstrap_smoke_fit_summary.csv"
  )
)


write_csv(
  parameter_results,
  file.path(
    tables_dir,
    "ai08_bootstrap_smoke_parameter_estimates.csv"
  )
)


# =========================================================================
# SMOKE SUMMARY
# =========================================================================

successful <- fit_results %>%
  filter(
    FIT_SUCCESS,
    SOFTWARE_CONVERGENCE_GATE
  )


n_success <- nrow(
  successful
)


success_rate <- (
  100 *
  n_success /
  N_BOOT
)


smoke_summary <- tibble(
  MODEL = "AI_CUMULATIVE",
  BOOTSTRAP_REPLICATES = N_BOOT,
  SUCCESSFUL_REPLICATES = n_success,
  FAILED_OR_NONCONVERGED =
    N_BOOT - n_success,
  SUCCESS_RATE_PERCENT =
    success_rate,
  SEED = BOOT_SEED
)


cat("\n")
cat("============================================================\n")
cat("BOOTSTRAP SMOKE SUMMARY\n")
cat("============================================================\n")

print(
  smoke_summary
)


write_csv(
  smoke_summary,
  file.path(
    tables_dir,
    "ai08_bootstrap_smoke_summary.csv"
  )
)


# =========================================================================
# PARAMETER MEDIANS / BIAS
# =========================================================================

if (nrow(parameter_results) > 0) {

  final_parameter_values <- c(

    tka =
      final_fixed["tka"],

    tcl =
      final_fixed["tcl"],

    tvc =
      final_fixed["tvc"],

    tq =
      final_fixed["tq"],

    tvp =
      final_fixed["tvp"],

    prop.sd =
      final_fixed["prop.sd"],

    theta_crcl_cl =
      final_fixed["theta_crcl_cl"],

    theta_wt_cl =
      final_fixed["theta_wt_cl"],

    theta_wt_vc =
      final_fixed["theta_wt_vc"],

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


  parameter_names <- names(
    final_parameter_values
  )


  summary_rows <- lapply(
    parameter_names,
    function(parameter_name) {

      values <- parameter_results[[parameter_name]]

      final_value <- unname(
        final_parameter_values[
          parameter_name
        ]
      )


      bootstrap_median <- median(
        values,
        na.rm = TRUE
      )


      tibble(
        PARAMETER =
          parameter_name,

        FINAL_ESTIMATE =
          final_value,

        BOOTSTRAP_MEDIAN =
          bootstrap_median,

        PERCENT_BIAS =
          100 *
          (
            bootstrap_median -
            final_value
          ) /
          final_value,

        MIN =
          min(
            values,
            na.rm = TRUE
          ),

        MAX =
          max(
            values,
            na.rm = TRUE
          ),

        N_SUCCESS =
          sum(
            is.finite(values)
          )
      )
    }
  ) %>%
    bind_rows()


  write_csv(
    summary_rows,
    file.path(
      tables_dir,
      "ai08_bootstrap_smoke_parameter_summary.csv"
    )
  )


  cat("\n")
  cat("BOOTSTRAP PARAMETER SUMMARY\n")
  cat("---------------------------\n")

  print(
    summary_rows,
    n = Inf
  )


  cat("\n")
  cat("AI COVARIATE THETA SUMMARY\n")
  cat("--------------------------\n")

  print(
    summary_rows %>%
      filter(
        PARAMETER %in%
          c(
            "theta_crcl_cl",
            "theta_wt_cl",
            "theta_wt_vc"
          )
      ),
    n = Inf
  )
}


cat("\n")
cat("============================================================\n")
cat("AI08 20-REPLICATE BOOTSTRAP SMOKE TEST COMPLETE\n")
cat("NOT FINAL BOOTSTRAP QUALIFICATION\n")
cat("============================================================\n")

