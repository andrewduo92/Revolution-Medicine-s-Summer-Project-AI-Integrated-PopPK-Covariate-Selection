# build_longitudinal_poppk.R
#
# Purpose
# -------
# Convert a frozen subject-level ETA/covariate validation dataset into a
# longitudinal oral two-compartment PopPK dataset suitable for nlmixr2.
#
# Scientific design
# -----------------
# * ETA_CL and ETA_VC from the frozen scenario are treated as simulation truth.
# * Scenario stress structure is NOT re-applied here.
# * True ETAs are excluded from the model-fitting CSV to prevent leakage.
# * Separate subject- and record-level truth files are written for validation.
#
# Required packages:
#   rxode2
#   yaml
#
# The script is intentionally configuration-driven. Do not invent typical
# PK parameters, dose, sampling times, or RUV. Fill those from the original
# oral simulation/model lineage before generating frozen PopPK scenarios.

required_pkgs <- c("rxode2", "yaml")
missing_pkgs <- required_pkgs[
  !vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_pkgs) > 0L) {
  stop(
    "Install required packages first: ",
    paste(missing_pkgs, collapse = ", ")
  )
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}

assert_scalar_numeric <- function(x, name, positive = FALSE, nonnegative = FALSE) {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) || is.na(x) || !is.finite(x)) {
    stop(name, " must be one finite numeric value.")
  }
  if (positive && x <= 0) stop(name, " must be > 0.")
  if (nonnegative && x < 0) stop(name, " must be >= 0.")
  invisible(TRUE)
}

assert_numeric_vector <- function(x, name, allow_zero_length = FALSE) {
  if (is.null(x)) stop(name, " is missing.")
  if (!is.numeric(x)) stop(name, " must be numeric.")
  if (!allow_zero_length && length(x) == 0L) stop(name, " cannot be empty.")
  if (any(!is.finite(x))) stop(name, " contains non-finite values.")
  invisible(TRUE)
}

validate_subject_dataset <- function(df) {
  required <- c("ID", "ETA_CL", "ETA_VC")
  missing <- setdiff(required, names(df))
  if (length(missing) > 0L) {
    stop("Subject dataset is missing required columns: ",
         paste(missing, collapse = ", "))
  }

  if (anyNA(df$ID)) stop("ID contains missing values.")
  if (anyDuplicated(df$ID)) {
    stop("Subject-level input must have exactly one row per ID.")
  }
  if (anyNA(df$ETA_CL) || anyNA(df$ETA_VC)) {
    stop("ETA_CL and ETA_VC must not contain missing values.")
  }
  invisible(TRUE)
}

validate_config <- function(cfg) {
  # Model
  assert_scalar_numeric(cfg$model$typical$KA, "model.typical.KA", positive = TRUE)
  assert_scalar_numeric(cfg$model$typical$CL, "model.typical.CL", positive = TRUE)
  assert_scalar_numeric(cfg$model$typical$VC, "model.typical.VC", positive = TRUE)
  assert_scalar_numeric(cfg$model$typical$Q,  "model.typical.Q",  positive = TRUE)
  assert_scalar_numeric(cfg$model$typical$VP, "model.typical.VP", positive = TRUE)

  # Dosing
  assert_numeric_vector(cfg$dosing$times_h, "dosing.times_h")
  assert_numeric_vector(cfg$dosing$amounts_mg, "dosing.amounts_mg")
  if (length(cfg$dosing$times_h) != length(cfg$dosing$amounts_mg)) {
    stop("dosing.times_h and dosing.amounts_mg must have the same length.")
  }
  if (any(cfg$dosing$amounts_mg <= 0)) {
    stop("All dosing.amounts_mg values must be > 0.")
  }

  # Sampling
  assert_numeric_vector(cfg$sampling$times_h, "sampling.times_h")
  if (any(cfg$sampling$times_h < 0)) {
    stop("sampling.times_h must be >= 0.")
  }

  # RUV
  ruv_type <- tolower(cfg$residual_error$type %||% "")
  allowed <- c("proportional", "additive", "combined")
  if (!ruv_type %in% allowed) {
    stop("residual_error.type must be one of: ",
         paste(allowed, collapse = ", "))
  }

  if (ruv_type %in% c("proportional", "combined")) {
    assert_scalar_numeric(
      cfg$residual_error$prop_sd,
      "residual_error.prop_sd",
      nonnegative = TRUE
    )
  }

  if (ruv_type %in% c("additive", "combined")) {
    assert_scalar_numeric(
      cfg$residual_error$add_sd,
      "residual_error.add_sd",
      nonnegative = TRUE
    )
  }

  assert_scalar_numeric(
    cfg$simulation$seed,
    "simulation.seed",
    nonnegative = TRUE
  )

  invisible(TRUE)
}

make_oral_2cmt_model <- function() {
  rxode2::rxode2({
    CLi <- TVCL * exp(ETA_CL)
    VCi <- TVVC * exp(ETA_VC)

    Cc <- centr / VCi
    Cp <- peri / TVVP

    d/dt(depot) <- -TVKA * depot
    d/dt(centr) <- TVKA * depot - CLi * Cc - TVQ * Cc + TVQ * Cp
    d/dt(peri)  <- TVQ * Cc - TVQ * Cp

    IPRED <- Cc
  })
}

build_event_table <- function(cfg) {
  ev <- rxode2::et(
    amountUnits = "mg",
    timeUnits = "hours"
  )

  for (i in seq_along(cfg$dosing$times_h)) {
    ev <- rxode2::et(
      ev,
      time = cfg$dosing$times_h[[i]],
      amt = cfg$dosing$amounts_mg[[i]],
      cmt = "depot"
    )
  }

  ev <- rxode2::et(
    ev,
    time = sort(unique(cfg$sampling$times_h))
  )

  ev
}

apply_ruv <- function(ipred, cfg) {
  type <- tolower(cfg$residual_error$type)

  if (type == "proportional") {
    eps_prop <- stats::rnorm(length(ipred), 0, cfg$residual_error$prop_sd)
    eps_add <- rep(0, length(ipred))
    dv <- ipred * (1 + eps_prop)
  } else if (type == "additive") {
    eps_prop <- rep(0, length(ipred))
    eps_add <- stats::rnorm(length(ipred), 0, cfg$residual_error$add_sd)
    dv <- ipred + eps_add
  } else {
    eps_prop <- stats::rnorm(length(ipred), 0, cfg$residual_error$prop_sd)
    eps_add <- stats::rnorm(length(ipred), 0, cfg$residual_error$add_sd)
    dv <- ipred * (1 + eps_prop) + eps_add
  }

  # Concentrations cannot be negative. Keep the unclipped value in truth output.
  dv_clipped <- pmax(dv, 0)

  data.frame(
    DV = dv_clipped,
    DV_UNCLIPPED = dv,
    EPS_PROP = eps_prop,
    EPS_ADD = eps_add
  )
}

replicate_covariates <- function(subject_row, n) {
  excluded <- c("ETA_CL", "ETA_VC", "ETA_SOURCE")
  cov_names <- setdiff(names(subject_row), c("ID", excluded))
  if (length(cov_names) == 0L) {
    return(data.frame(row.names = seq_len(n)))
  }

  out <- subject_row[rep(1L, n), cov_names, drop = FALSE]
  rownames(out) <- NULL
  out
}

simulate_one_subject <- function(subject_row, model, cfg) {
  pars <- c(
    TVKA = cfg$model$typical$KA,
    TVCL = cfg$model$typical$CL,
    TVVC = cfg$model$typical$VC,
    TVQ  = cfg$model$typical$Q,
    TVVP = cfg$model$typical$VP,
    ETA_CL = subject_row$ETA_CL[[1]],
    ETA_VC = subject_row$ETA_VC[[1]]
  )

  ev <- build_event_table(cfg)

  solved <- rxode2::rxSolve(
    model,
    ev,
    params = pars,
    addDosing = TRUE
  )

  sol <- as.data.frame(solved)
  names(sol) <- toupper(names(sol))

  if (!"TIME" %in% names(sol)) {
    stop("rxSolve output did not contain TIME.")
  }
  if (!"IPRED" %in% names(sol)) {
    stop("rxSolve output did not contain IPRED.")
  }

  sample_times <- sort(unique(cfg$sampling$times_h))

  # Use only requested observation times for DV generation.
  obs <- sol[sol$TIME %in% sample_times, , drop = FALSE]

  # If rxSolve returns multiple rows at a time shared by a dose and sample,
  # retain rows corresponding to observations when EVID is available.
  if ("EVID" %in% names(obs)) {
    obs <- obs[is.na(obs$EVID) | obs$EVID == 0, , drop = FALSE]
  }

  # Guard against duplicate observation rows.
  obs <- obs[!duplicated(obs$TIME), , drop = FALSE]

  missing_times <- setdiff(sample_times, obs$TIME)
  if (length(missing_times) > 0L) {
    stop(
      "Could not recover all requested sampling times for ID ",
      subject_row$ID[[1]],
      ". Missing: ",
      paste(missing_times, collapse = ", ")
    )
  }

  obs <- obs[match(sample_times, obs$TIME), , drop = FALSE]

  ruv <- apply_ruv(obs$IPRED, cfg)

  cov_obs <- replicate_covariates(subject_row, nrow(obs))

  obs_fit <- cbind(
    data.frame(
      ID = subject_row$ID[[1]],
      TIME = obs$TIME,
      DV = ruv$DV,
      AMT = 0,
      EVID = 0L,
      CMT = 2L,
      MDV = 0L
    ),
    cov_obs
  )

  obs_truth <- data.frame(
    ID = subject_row$ID[[1]],
    TIME = obs$TIME,
    IPRED_TRUE = obs$IPRED,
    DV_UNCLIPPED = ruv$DV_UNCLIPPED,
    EPS_PROP = ruv$EPS_PROP,
    EPS_ADD = ruv$EPS_ADD
  )

  # Dose rows are created separately so the final model-fitting dataset has
  # conventional NONMEM/nlmixr2-style event columns.
  n_dose <- length(cfg$dosing$times_h)
  cov_dose <- replicate_covariates(subject_row, n_dose)

  dose_fit <- cbind(
    data.frame(
      ID = subject_row$ID[[1]],
      TIME = cfg$dosing$times_h,
      DV = NA_real_,
      AMT = cfg$dosing$amounts_mg,
      EVID = 1L,
      CMT = 1L,
      MDV = 1L
    ),
    cov_dose
  )

  fit <- rbind(dose_fit, obs_fit)
  fit <- fit[order(fit$TIME, -fit$EVID), , drop = FALSE]
  rownames(fit) <- NULL

  subject_truth <- data.frame(
    ID = subject_row$ID[[1]],
    ETA_CL_TRUE = subject_row$ETA_CL[[1]],
    ETA_VC_TRUE = subject_row$ETA_VC[[1]],
    CL_TRUE = cfg$model$typical$CL * exp(subject_row$ETA_CL[[1]]),
    VC_TRUE = cfg$model$typical$VC * exp(subject_row$ETA_VC[[1]]),
    KA_TRUE = cfg$model$typical$KA,
    Q_TRUE = cfg$model$typical$Q,
    VP_TRUE = cfg$model$typical$VP,
    ETA_SOURCE = if ("ETA_SOURCE" %in% names(subject_row)) {
      as.character(subject_row$ETA_SOURCE[[1]])
    } else {
      NA_character_
    }
  )

  list(
    fit = fit,
    subject_truth = subject_truth,
    record_truth = obs_truth
  )
}

build_longitudinal_poppk <- function(
  subject_csv,
  config_yml,
  output_dir,
  scenario_id = NULL
) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  subjects <- utils::read.csv(
    subject_csv,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  validate_subject_dataset(subjects)

  cfg <- yaml::read_yaml(config_yml)
  
  # YAML sequences may be imported as lists.
  # Normalize them to numeric vectors before validation.
  cfg$dosing$times_h <- as.numeric(unlist(cfg$dosing$times_h))
  cfg$dosing$amounts_mg <- as.numeric(unlist(cfg$dosing$amounts_mg))
  cfg$sampling$times_h <- as.numeric(unlist(cfg$sampling$times_h))
  
  validate_config(cfg)

  scenario_id <- scenario_id %||%
    tools::file_path_sans_ext(basename(subject_csv))

  set.seed(as.integer(cfg$simulation$seed))

  message("Compiling oral two-compartment rxode2 model...")
  model <- make_oral_2cmt_model()

  fit_list <- vector("list", nrow(subjects))
  subject_truth_list <- vector("list", nrow(subjects))
  record_truth_list <- vector("list", nrow(subjects))

  for (i in seq_len(nrow(subjects))) {
    if (i == 1L || i %% 10L == 0L || i == nrow(subjects)) {
      message("Simulating subject ", i, " / ", nrow(subjects))
    }

    ans <- simulate_one_subject(
      subject_row = subjects[i, , drop = FALSE],
      model = model,
      cfg = cfg
    )

    fit_list[[i]] <- ans$fit
    subject_truth_list[[i]] <- ans$subject_truth
    record_truth_list[[i]] <- ans$record_truth
  }

  fit <- do.call(rbind, fit_list)
  subject_truth <- do.call(rbind, subject_truth_list)
  record_truth <- do.call(rbind, record_truth_list)

  rownames(fit) <- NULL
  rownames(subject_truth) <- NULL
  rownames(record_truth) <- NULL

  # Preserve stable row ordering by subject/time, dose before observation.
  fit <- fit[order(fit$ID, fit$TIME, -fit$EVID), , drop = FALSE]

  # Write outputs.
  fit_file <- file.path(output_dir, "poppk_dataset.csv")
  subject_truth_file <- file.path(output_dir, "subject_truth.csv")
  record_truth_file <- file.path(output_dir, "record_truth.csv")
  manifest_file <- file.path(output_dir, "simulation_manifest.yml")

  utils::write.csv(fit, fit_file, row.names = FALSE, na = ".")
  utils::write.csv(subject_truth, subject_truth_file, row.names = FALSE)
  utils::write.csv(record_truth, record_truth_file, row.names = FALSE)

  manifest <- list(
    scenario_id = scenario_id,
    created = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    source_subject_csv = normalizePath(subject_csv, mustWork = TRUE),
    config_yml = normalizePath(config_yml, mustWork = TRUE),
    n_subjects = length(unique(fit$ID)),
    n_total_records = nrow(fit),
    n_dose_records = sum(fit$EVID == 1L),
    n_observation_records = sum(fit$EVID == 0L),
    model = list(
      route = "oral",
      compartments = 2L,
      absorption = "first_order",
      eta_mapping = list(
        CL = "ETA_CL",
        VC = "ETA_VC"
      )
    ),
    outputs = list(
      fitting_dataset = basename(fit_file),
      subject_truth = basename(subject_truth_file),
      record_truth = basename(record_truth_file)
    ),
    safeguards = list(
      true_etas_excluded_from_fitting_dataset = TRUE,
      eta_source_excluded_from_fitting_dataset = TRUE,
      scenario_stress_reapplied = FALSE
    )
  )

  yaml::write_yaml(manifest, manifest_file)

  message("")
  message("COMPLETE")
  message("  PopPK fitting dataset: ", fit_file)
  message("  Subject truth:         ", subject_truth_file)
  message("  Record truth:          ", record_truth_file)
  message("  Manifest:              ", manifest_file)

  invisible(
    list(
      dataset = fit,
      subject_truth = subject_truth,
      record_truth = record_truth,
      manifest = manifest
    )
  )
}

build_all_validation_scenarios <- function(
  app_root,
  config_yml,
  scenario_ids = c(
    "reference",
    "high_iiv",
    "linear_dependence",
    "low_frequency",
    "nonlinear_xor",
    "reduced_n50"
  )
) {
  input_root <- file.path(
    app_root,
    "examples",
    "validation_cohorts"
  )

  output_root <- file.path(
    app_root,
    "examples",
    "poppk_validation_scenarios"
  )

  dir.create(output_root, recursive = TRUE, showWarnings = FALSE)

  results <- list()

  for (scenario in scenario_ids) {
    subject_csv <- file.path(
      input_root,
      scenario,
      "dataset.csv"
    )

    if (!file.exists(subject_csv)) {
      warning("Skipping missing scenario file: ", subject_csv)
      next
    }

    message("")
    message("========================================")
    message("Scenario: ", scenario)
    message("========================================")

    out_dir <- file.path(output_root, scenario)

    results[[scenario]] <- build_longitudinal_poppk(
      subject_csv = subject_csv,
      config_yml = config_yml,
      output_dir = out_dir,
      scenario_id = scenario
    )
  }

  invisible(results)
}

# -------------------------------------------------------------------------
# EXAMPLE USAGE
# -------------------------------------------------------------------------
#
# source("R/build_longitudinal_poppk.R")
#
# build_all_validation_scenarios(
#   app_root = "/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_2",
#   config_yml = "/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_2/config/poppk_simulation.yml"
# )
#
# Or build only High IIV:
#
# build_longitudinal_poppk(
#   subject_csv = "/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_2/examples/validation_cohorts/high_iiv/dataset.csv",
#   config_yml = "/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_2/config/poppk_simulation.yml",
#   output_dir = "/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_2/examples/poppk_validation_scenarios/high_iiv",
#   scenario_id = "high_iiv"
# )
