#!/usr/bin/env Rscript

# =============================================================================
# AI07 — AI-Informed NLME Refit
#
# Purpose
# -------
# Consume the frozen AI06 model specification and formally challenge
# AUTO_TEST covariate effects inside an existing qualified nlmixr2 model.
#
# Design principles
# -----------------
# 1. Never reconstruct dosing.
# 2. Never reconstruct the structural PK model from scratch.
# 3. Start from the existing qualified/reference nlmixr2 fit.
# 4. Preserve existing structural, IIV, RUV, and classical covariate terms.
# 5. Add only the AI06 candidate effect.
# 6. Fit candidates individually first.
# 7. Build a cumulative model only from provisionally supported candidates.
# 8. Do NOT declare the AI-informed model final here.
#    GOF/VPC/NPDE/bootstrap/etc. belong in AI08.
#
# Version: 0.1.0
# =============================================================================


# -----------------------------------------------------------------------------
# Packages
# -----------------------------------------------------------------------------

required_packages <- c(
  "yaml",
  "nlmixr2",
  "rxode2"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  stop(
    "Missing required R packages:\n",
    paste(missing_packages, collapse = ", ")
  )
}

suppressPackageStartupMessages(
  library(nlmixr2)
)

suppressPackageStartupMessages(
  library(rxode2)
)


# -----------------------------------------------------------------------------
# Small helpers
# -----------------------------------------------------------------------------

`%||%` <- function(x, y) {
  if (
    is.null(x) ||
    length(x) == 0
  ) {
    y
  } else {
    x
  }
}


scalar_chr <- function(
  x,
  default = ""
) {
  if (
    is.null(x) ||
    length(x) == 0 ||
    all(is.na(x))
  ) {
    return(default)
  }

  value <- trimws(
    as.character(x[[1]])
  )

  if (!nzchar(value)) {
    default
  } else {
    value
  }
}


as_bool <- function(
  x,
  default = FALSE
) {
  if (
    is.null(x) ||
    length(x) == 0 ||
    is.na(x[[1]])
  ) {
    return(default)
  }

  if (is.logical(x[[1]])) {
    return(isTRUE(x[[1]]))
  }

  tolower(
    trimws(
      as.character(x[[1]])
    )
  ) %in% c(
    "true",
    "t",
    "1",
    "yes",
    "y"
  )
}


safe_numeric <- function(
  x,
  default = NA_real_
) {
  value <- suppressWarnings(
    as.numeric(x[[1]])
  )

  if (
    length(value) == 0 ||
    !is.finite(value)
  ) {
    default
  } else {
    value
  }
}


safe_file_name <- function(x) {
  x <- gsub(
    "[^A-Za-z0-9_.-]+",
    "_",
    as.character(x)
  )

  gsub(
    "_+",
    "_",
    x
  )
}


escape_regex <- function(x) {
  chars <- strsplit(
    as.character(x),
    "",
    fixed = TRUE
  )[[1]]

  special <- c(
    "\\",
    ".",
    "^",
    "$",
    "|",
    "(",
    ")",
    "[",
    "]",
    "{",
    "}",
    "*",
    "+",
    "?"
  )

  paste0(
    ifelse(
      chars %in% special,
      paste0("\\", chars),
      chars
    ),
    collapse = ""
  )
}


# -----------------------------------------------------------------------------
# Command-line parser
# -----------------------------------------------------------------------------

parse_config_argument <- function() {

  args <- commandArgs(
    trailingOnly = TRUE
  )

  config_index <- match(
    "--config",
    args
  )

  if (
    is.na(config_index) ||
    config_index == length(args)
  ) {
    stop(
      "Usage:\n",
      "Rscript src/R/ai07_nlme_refit.R ",
      "--config path/to/project.yml"
    )
  }

  normalizePath(
    args[[config_index + 1]],
    winslash = "/",
    mustWork = TRUE
  )
}


# -----------------------------------------------------------------------------
# Path resolution
# -----------------------------------------------------------------------------

resolve_config_path <- function(
  value,
  config_file,
  must_work = TRUE
) {

  value <- scalar_chr(value)

  if (!nzchar(value)) {
    return(NA_character_)
  }

  value <- path.expand(value)

  is_absolute <- grepl(
    "^/",
    value
  )

  if (!is_absolute) {
    value <- file.path(
      dirname(config_file),
      value
    )
  }

  normalizePath(
    value,
    winslash = "/",
    mustWork = must_work
  )
}


# -----------------------------------------------------------------------------
# Fit statistics
# -----------------------------------------------------------------------------

safe_fit_stat <- function(
  fit,
  statistic = c(
    "objf",
    "aic",
    "bic"
  )
) {

  statistic <- match.arg(
    statistic
  )

  if (
    inherits(
      fit,
      "ai07_failed_fit"
    )
  ) {
    return(NA_real_)
  }

  tryCatch(
    {
      if (statistic == "objf") {

        if (
          !is.null(fit$objf)
        ) {
          as.numeric(
            fit$objf[[1]]
          )

        } else if (
          !is.null(
            fit$objective
          )
        ) {
          as.numeric(
            fit$objective[[1]]
          )

        } else {
          NA_real_
        }

      } else if (
        statistic == "aic"
      ) {

        as.numeric(
          AIC(fit)
        )

      } else {

        as.numeric(
          BIC(fit)
        )
      }
    },
    error = function(e) {
      NA_real_
    }
  )
}


# -----------------------------------------------------------------------------
# Fit message / convergence software gate
# -----------------------------------------------------------------------------

extract_fit_message <- function(fit) {

  if (
    inherits(
      fit,
      "ai07_failed_fit"
    )
  ) {
    return(
      scalar_chr(
        fit$error
      )
    )
  }

  message <- tryCatch(
    fit$message,
    error = function(e) NULL
  )

  if (
    is.null(message)
  ) {
    return("")
  }

  paste(
    as.character(message),
    collapse = " | "
  )
}


software_convergence_gate <- function(fit) {

  if (
    inherits(
      fit,
      "ai07_failed_fit"
    )
  ) {
    return(FALSE)
  }

  message <- extract_fit_message(
    fit
  )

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


# -----------------------------------------------------------------------------
# rxode2 expression normalization
# -----------------------------------------------------------------------------

normalize_rx_expression <- function(x) {

  x <- scalar_chr(x)

  if (!nzchar(x)) {
    return("")
  }

  # AI06 v1.0.1 produced:
  #
  #   theta * I(LIVER_METS == 1)
  #
  # rxode2 supports logical comparisons directly:
  #
  #   theta * (LIVER_METS == 1)
  #
  # Same for character comparisons:
  #
  #   theta * (SEX == 'Male')
  #
  # Remove the R-only I() wrapper.

  gsub(
    "I\\(([^()]*)\\)",
    "(\\1)",
    x,
    perl = TRUE
  )
}


# -----------------------------------------------------------------------------
# Model assignment helpers
# -----------------------------------------------------------------------------

find_parameter_line <- function(
  model_lines,
  lhs
) {

  lhs <- scalar_chr(lhs)

  if (!grepl(
    "^[A-Za-z][A-Za-z0-9_.]*$",
    lhs
  )) {
    stop(
      "Unsupported model LHS name: ",
      lhs
    )
  }

  pattern <- paste0(
    "^\\s*",
    escape_regex(lhs),
    "\\s*(<-|=)"
  )

  which(
    grepl(
      pattern,
      model_lines,
      ignore.case = TRUE,
      perl = TRUE
    )
  )
}


split_assignment <- function(line) {

  match <- regexpr(
    "<-|=",
    line,
    perl = TRUE
  )

  if (
    match[[1]] < 1
  ) {
    stop(
      "Could not parse model assignment:\n",
      line
    )
  }

  operator_length <- attr(
    match,
    "match.length"
  )

  lhs <- trimws(
    substr(
      line,
      1,
      match[[1]] - 1
    )
  )

  rhs <- trimws(
    substr(
      line,
      match[[1]] + operator_length,
      nchar(line)
    )
  )

  list(
    lhs = lhs,
    rhs = rhs
  )
}


token_in_model_line <- function(
  token,
  line
) {

  token <- scalar_chr(token)

  if (!nzchar(token)) {
    return(FALSE)
  }

  pattern <- paste0(
    "(^|[^A-Za-z0-9_])",
    escape_regex(token),
    "([^A-Za-z0-9_]|$)"
  )

  grepl(
    pattern,
    line,
    ignore.case = TRUE,
    perl = TRUE
  )
}


# -----------------------------------------------------------------------------
# Parameter LHS mapping
# -----------------------------------------------------------------------------

model_lhs_for_parameter <- function(
  parameter,
  cfg
) {

  parameter <- scalar_chr(
    parameter
  )

  mapping <- (
    cfg$poppk$nlmixr_parameter_lhs
    %||%
    list()
  )

  mapped <- mapping[[parameter]]

  if (
    is.null(mapped)
  ) {
    parameter
  } else {
    scalar_chr(
      mapped,
      parameter
    )
  }
}


# -----------------------------------------------------------------------------
# Exact column match helper
# -----------------------------------------------------------------------------

find_column_case_insensitive <- function(
  data,
  requested
) {

  requested <- scalar_chr(
    requested
  )

  if (!nzchar(requested)) {
    return(NA_character_)
  }

  exact <- names(data)[
    names(data) == requested
  ]

  if (length(exact) == 1) {
    return(exact[[1]])
  }

  candidate <- names(data)[
    tolower(names(data)) ==
      tolower(requested)
  ]

  if (length(candidate) == 1) {
    return(candidate[[1]])
  }

  NA_character_
}


# -----------------------------------------------------------------------------
# Reference model UI
# -----------------------------------------------------------------------------

reference_ui_from_fit <- function(
  fit
) {

  tryCatch(
    rxode2::as.rxUi(
      fit
    ),
    error = function(e) {
      stop(
        "Could not convert the qualified nlmixr2 fit ",
        "to an rxUi model:\n",
        conditionMessage(e)
      )
    }
  )
}


# -----------------------------------------------------------------------------
# Candidate preflight
# -----------------------------------------------------------------------------

preflight_candidates <- function(
  specification,
  reference_fit,
  pk_data,
  cfg
) {

  reference_ui <- reference_ui_from_fit(
    reference_fit
  )

  reference_lines <- rxode2::modelExtract(
    reference_ui,
    endpoint = NA
  )

  rows <- vector(
    "list",
    nrow(specification)
  )

  for (
    i in seq_len(
      nrow(specification)
    )
  ) {

    row <- specification[
      i,
      ,
      drop = FALSE
    ]

    candidate_id <- scalar_chr(
      row$CANDIDATE_ID
    )

    parameter <- scalar_chr(
      row$PARAMETER
    )

    feature <- scalar_chr(
      row$FEATURE
    )

    source_feature <- scalar_chr(
      row$SOURCE_FEATURE
    )

    feature_type <- toupper(
      scalar_chr(
        row$FEATURE_TYPE,
        "MAIN"
      )
    )

    test_action <- toupper(
      scalar_chr(
        row$TEST_ACTION
      )
    )

    model_lhs <- model_lhs_for_parameter(
      parameter,
      cfg
    )

    parameter_lines <- find_parameter_line(
      reference_lines,
      model_lhs
    )

    parameter_line_found <- (
      length(parameter_lines) == 1
    )

    original_line <- if (
      parameter_line_found
    ) {
      reference_lines[
        parameter_lines[[1]]
      ]
    } else {
      ""
    }

    event_column <- find_column_case_insensitive(
      pk_data,
      source_feature
    )

    event_covariate_present <- (
      feature_type == "INTERACTION" ||
      nzchar(event_column)
    )

    already_present <- FALSE

    if (
      parameter_line_found &&
      feature_type != "INTERACTION"
    ) {

      already_present <- (
        token_in_model_line(
          source_feature,
          original_line
        ) ||
        token_in_model_line(
          feature,
          original_line
        )
      )
    }

    rx_expression <- normalize_rx_expression(
      row$EFFECT_EXPRESSION
    )

    status <- "NOT_REQUESTED"

    if (
      test_action == "SCIENTIFIC_REVIEW"
    ) {

      status <- "SCIENTIFIC_REVIEW"

    } else if (
      test_action != "AUTO_TEST"
    ) {

      status <- "NOT_TESTED"

    } else if (
      !parameter_line_found
    ) {

      status <- "BLOCKED_PARAMETER_LINE_NOT_FOUND"

    } else if (
      !event_covariate_present
    ) {

      status <- "BLOCKED_EVENT_COVARIATE_MISSING"

    } else if (
      !nzchar(rx_expression)
    ) {

      status <- "BLOCKED_EMPTY_EFFECT_EXPRESSION"

    } else if (
      already_present
    ) {

      status <- "AI_CONFIRMED_EXISTING_EFFECT"

    } else {

      status <- "READY_FOR_REFIT"
    }

    rows[[i]] <- data.frame(
      CANDIDATE_ID = candidate_id,
      TARGET = scalar_chr(
        row$TARGET
      ),
      PARAMETER = parameter,
      MODEL_LHS = model_lhs,
      FEATURE = feature,
      SOURCE_FEATURE = source_feature,
      FEATURE_TYPE = feature_type,
      FUNCTIONAL_FORM = scalar_chr(
        row$FUNCTIONAL_FORM
      ),
      TEST_ACTION = test_action,
      RX_EFFECT_EXPRESSION = rx_expression,
      PARAMETER_LINE_FOUND = parameter_line_found,
      EVENT_COVARIATE_PRESENT = event_covariate_present,
      EVENT_COVARIATE_COLUMN = (
        ifelse(
          is.na(event_column),
          "",
          event_column
        )
      ),
      ALREADY_PRESENT_IN_REFERENCE = already_present,
      ORIGINAL_PARAMETER_LINE = original_line,
      PREFLIGHT_STATUS = status,
      READY_FOR_REFIT = (
        status == "READY_FOR_REFIT"
      ),
      stringsAsFactors = FALSE
    )
  }

  do.call(
    rbind,
    rows
  )
}


# -----------------------------------------------------------------------------
# Build a modified nlmixr2/rxode2 model
# -----------------------------------------------------------------------------

build_ai_model <- function(
  reference_fit,
  candidate_table,
  cfg
) {

  if (
    nrow(candidate_table) < 1
  ) {
    stop(
      "No candidates supplied to build_ai_model()."
    )
  }

  ui <- reference_ui_from_fit(
    reference_fit
  )

  model_lines <- rxode2::modelExtract(
    ui,
    endpoint = NA
  )

  # ---------------------------------------------------------------------------
  # New AI theta values are initialized AFTER the modified model block is
  # assigned.
  #
  # rxode2 must first see the new theta names in the model equations so that
  # they are registered as population parameters. Their initial estimates are
  # then explicitly reset to the AI06 value, normally zero.
  # ---------------------------------------------------------------------------

  # ---------------------------------------------------------------------------
  # Modify each affected PK parameter.
  #
  # Example original:
  #
  #   CL <- exp(tcl + eta.cl)
  #
  # AI06 effect:
  #
  #   theta_wt_cl * log(WT / 71.549)
  #
  # Modified:
  #
  #   CL <- (exp(tcl + eta.cl)) *
  #         exp(theta_wt_cl * log(WT / 71.549))
  #
  # Existing classical covariate effects are retained because the complete
  # original RHS is wrapped rather than replaced.
  # ---------------------------------------------------------------------------

  parameters <- unique(
    candidate_table$PARAMETER
  )

  modification_rows <- list()

  modification_index <- 1L

  for (parameter in parameters) {

    parameter_rows <- candidate_table[
      candidate_table$PARAMETER ==
        parameter,
      ,
      drop = FALSE
    ]

    model_lhs <- model_lhs_for_parameter(
      parameter,
      cfg
    )

    index <- find_parameter_line(
      model_lines,
      model_lhs
    )

    if (
      length(index) != 1
    ) {
      stop(
        "Expected exactly one model assignment for ",
        model_lhs,
        "; found ",
        length(index),
        "."
      )
    }

    assignment <- split_assignment(
      model_lines[
        index[[1]]
      ]
    )

    original_line <- model_lines[
      index[[1]]
    ]

    effects <- vapply(
      parameter_rows$EFFECT_EXPRESSION,
      normalize_rx_expression,
      character(1)
    )

    effect_multiplier <- paste0(
      "exp(",
      effects,
      ")",
      collapse = " * "
    )

    new_line <- paste0(
      assignment$lhs,
      " <- (",
      assignment$rhs,
      ") * ",
      effect_multiplier
    )

    model_lines[
      index[[1]]
    ] <- new_line

    modification_rows[[
      modification_index
    ]] <- data.frame(
      PARAMETER = parameter,
      MODEL_LHS = model_lhs,
      ORIGINAL_LINE = original_line,
      MODIFIED_LINE = new_line,
      N_AI_EFFECTS = nrow(
        parameter_rows
      ),
      stringsAsFactors = FALSE
    )

    modification_index <- (
      modification_index + 1L
    )
  }

  # Replace the model block while retaining
  # the existing ini/IIV/RUV structure plus
  # the newly added theta definitions.

  model(ui) <- model_lines

  # ---------------------------------------------------------------------------
  # Initialize newly introduced AI theta parameters.
  #
  # At this point the modified model equations already reference each new
  # theta, so rxode2 can recognize them as population parameters.
  #
  # AI06 currently initializes new effects at zero so that:
  #
  #   exp(theta * effect) = 1
  #
  # when theta = 0, making the candidate model nested in the reference model.
  # ---------------------------------------------------------------------------

  theta_names <- vapply(
    seq_len(
      nrow(candidate_table)
    ),
    function(i) {
      scalar_chr(
        candidate_table$THETA_NAME[i]
      )
    },
    character(1)
  )

  theta_initials <- vapply(
    seq_len(
      nrow(candidate_table)
    ),
    function(i) {
      safe_numeric(
        candidate_table$INITIAL_THETA[i],
        0
      )
    },
    numeric(1)
  )

  if (
    anyDuplicated(theta_names)
  ) {
    stop(
      "Duplicate AI theta names supplied to build_ai_model(): ",
      paste(
        unique(
          theta_names[
            duplicated(theta_names)
          ]
        ),
        collapse = ", "
      )
    )
  }

  theta_values <- setNames(
    theta_initials,
    theta_names
  )

  ui <- rxode2::ini(
    ui,
    theta_values
  )

  # ---------------------------------------------------------------------------
  # Defensive validation:
  # confirm every AI theta exists in the final rxUi and has the requested
  # initial estimate.
  # ---------------------------------------------------------------------------

  ini_df <- ui$iniDf

  missing_theta <- setdiff(
    theta_names,
    ini_df$name
  )

  if (
    length(missing_theta) > 0
  ) {
    stop(
      "AI theta parameter(s) were not registered in rxUi: ",
      paste(
        missing_theta,
        collapse = ", "
      )
    )
  }

  for (
    i in seq_along(theta_names)
  ) {

    theta_name <- theta_names[[i]]

    theta_initial <- theta_initials[[i]]

    theta_index <- which(
      ini_df$name == theta_name
    )

    if (
      length(theta_index) != 1
    ) {
      stop(
        "Expected exactly one ini entry for AI theta '",
        theta_name,
        "'; found ",
        length(theta_index),
        "."
      )
    }

    actual_initial <- suppressWarnings(
      as.numeric(
        ini_df$est[
          theta_index[[1]]
        ]
      )
    )

    if (
      length(actual_initial) != 1 ||
      is.na(actual_initial) ||
      abs(
        actual_initial -
          theta_initial
      ) > 1e-12
    ) {
      stop(
        "AI theta '",
        theta_name,
        "' has unexpected initial value. Expected ",
        theta_initial,
        ", observed ",
        actual_initial,
        "."
      )
    }
  }

  list(
    ui = ui,
    model_lines = model_lines,
    modifications = do.call(
      rbind,
      modification_rows
    )
  )
}


# -----------------------------------------------------------------------------
# Save human-readable model snapshot
# -----------------------------------------------------------------------------

save_model_snapshot <- function(
  ui,
  model_id,
  models_dir
) {

  safe_id <- safe_file_name(
    model_id
  )

  file <- file.path(
    models_dir,
    paste0(
      safe_id,
      "_model.txt"
    )
  )

  snapshot <- capture.output(
    print(ui)
  )

  writeLines(
    snapshot,
    file
  )

  file
}


# -----------------------------------------------------------------------------
# Theta diagnostics
# -----------------------------------------------------------------------------

theta_diagnostics <- function(
  fit,
  candidate_table,
  subject_covariates
) {

  coefficient_values <- tryCatch(
    nlmixr2est::fixef(fit),
    error = function(e) numeric()
  )

  covariance_matrix <- tryCatch(
    stats::vcov(fit),
    error = function(e) NULL
  )

  rows <- vector(
    "list",
    nrow(candidate_table)
  )

  for (
    i in seq_len(
      nrow(candidate_table)
    )
  ) {

    row <- candidate_table[
      i,
      ,
      drop = FALSE
    ]

    theta_name <- scalar_chr(
      row$THETA_NAME
    )

    theta_estimate <- if (
      theta_name %in%
        names(coefficient_values)
    ) {
      as.numeric(
        coefficient_values[
          theta_name
        ]
      )
    } else {
      NA_real_
    }

    theta_se <- NA_real_

    if (
      !is.null(covariance_matrix) &&
      theta_name %in%
        rownames(covariance_matrix) &&
      theta_name %in%
        colnames(covariance_matrix)
    ) {

      variance <- covariance_matrix[
        theta_name,
        theta_name
      ]

      if (
        is.finite(variance) &&
        variance >= 0
      ) {
        theta_se <- sqrt(
          variance
        )
      }
    }

    theta_rse <- if (
      is.finite(theta_estimate) &&
      is.finite(theta_se) &&
      abs(theta_estimate) >
        .Machine$double.eps
    ) {

      100 *
        abs(
          theta_se /
            theta_estimate
        )

    } else {
      NA_real_
    }

    form <- scalar_chr(
      row$FUNCTIONAL_FORM
    )

    source_feature <- scalar_chr(
      row$SOURCE_FEATURE
    )

    reference_value <- safe_numeric(
      row$REFERENCE_VALUE,
      NA_real_
    )

    effect_p10 <- NA_real_
    effect_p90 <- NA_real_
    binary_effect_ratio <- NA_real_

    source_column <- find_column_case_insensitive(
      subject_covariates,
      source_feature
    )

    if (
      is.finite(theta_estimate) &&
      nzchar(source_column)
    ) {

      if (
        form == "POWER_CENTERED" &&
        is.finite(reference_value) &&
        reference_value > 0
      ) {

        values <- suppressWarnings(
          as.numeric(
            subject_covariates[[source_column]]
          )
        )

        values <- values[
          is.finite(values) &
            values > 0
        ]

        if (length(values) > 0) {

          p10 <- as.numeric(
            quantile(
              values,
              0.10,
              na.rm = TRUE
            )
          )

          p90 <- as.numeric(
            quantile(
              values,
              0.90,
              na.rm = TRUE
            )
          )

          effect_p10 <- exp(
            theta_estimate *
              log(
                p10 /
                  reference_value
              )
          )

          effect_p90 <- exp(
            theta_estimate *
              log(
                p90 /
                  reference_value
              )
          )
        }

      } else if (
        form == "LINEAR_CENTERED" &&
        is.finite(reference_value)
      ) {

        values <- suppressWarnings(
          as.numeric(
            subject_covariates[[source_column]]
          )
        )

        values <- values[
          is.finite(values)
        ]

        if (length(values) > 0) {

          p10 <- as.numeric(
            quantile(
              values,
              0.10,
              na.rm = TRUE
            )
          )

          p90 <- as.numeric(
            quantile(
              values,
              0.90,
              na.rm = TRUE
            )
          )

          effect_p10 <- exp(
            theta_estimate *
              (
                p10 -
                  reference_value
              )
          )

          effect_p90 <- exp(
            theta_estimate *
              (
                p90 -
                  reference_value
              )
          )
        }

      } else if (
        form == "EXPONENTIAL_BINARY"
      ) {

        binary_effect_ratio <- exp(
          theta_estimate
        )
      }
    }

    rows[[i]] <- data.frame(
      CANDIDATE_ID = scalar_chr(
        row$CANDIDATE_ID
      ),
      TARGET = scalar_chr(
        row$TARGET
      ),
      PARAMETER = scalar_chr(
        row$PARAMETER
      ),
      FEATURE = scalar_chr(
        row$FEATURE
      ),
      SOURCE_FEATURE = source_feature,
      FUNCTIONAL_FORM = form,
      THETA_NAME = theta_name,
      THETA_ESTIMATE = theta_estimate,
      THETA_SE = theta_se,
      THETA_RSE_PERCENT = theta_rse,
      EFFECT_AT_P10 = effect_p10,
      EFFECT_AT_P90 = effect_p90,
      BINARY_EFFECT_RATIO = binary_effect_ratio,
      stringsAsFactors = FALSE
    )
  }

  do.call(
    rbind,
    rows
  )
}


# -----------------------------------------------------------------------------
# Single model fitting helper
# -----------------------------------------------------------------------------

fit_ai_model <- function(
  model_id,
  model_type,
  candidate_table,
  reference_fit,
  pk_data,
  subject_covariates,
  cfg,
  control,
  dry_run,
  fits_dir,
  models_dir,
  logs_dir
) {

  started <- Sys.time()

  built <- tryCatch(
    build_ai_model(
      reference_fit,
      candidate_table,
      cfg
    ),
    error = function(e) e
  )

  if (
    inherits(
      built,
      "error"
    )
  ) {

    return(
      list(
        fit = structure(
          list(
            error = conditionMessage(
              built
            )
          ),
          class = "ai07_failed_fit"
        ),
        model_file = "",
        fit_file = "",
        modifications = data.frame(),
        theta = data.frame(),
        runtime_minutes = 0
      )
    )
  }

  model_file <- save_model_snapshot(
    built$ui,
    model_id,
    models_dir
  )

  modification_file <- file.path(
    logs_dir,
    paste0(
      safe_file_name(model_id),
      "_model_modifications.csv"
    )
  )

  write.csv(
    built$modifications,
    modification_file,
    row.names = FALSE
  )

  if (dry_run) {

    runtime_minutes <- as.numeric(
      difftime(
        Sys.time(),
        started,
        units = "mins"
      )
    )

    return(
      list(
        fit = NULL,
        model_file = model_file,
        fit_file = "",
        modifications = built$modifications,
        theta = data.frame(),
        runtime_minutes = runtime_minutes
      )
    )
  }

  # -------------------------------------------------------------------------
  # FOCEi zero-theta scaling compatibility.
  #
  # nlmixr2est 6.0.1 does not provide native zeroTheta handling.
  #
  # The AI covariate effects are scientifically initialized at exactly zero
  # so the candidate model is nested in the qualified reference model.
  #
  # Do NOT nudge these parameters away from zero. In older nlmixr2est
  # versions, a small nonzero initial value can generate pathological
  # automatic parameter scaling.
  #
  # Instead:
  #
  #   scientific theta start = 0
  #   estimation theta start = 0
  #   scaleC for zero-start AI theta = 1
  #
  # Existing parameters retain NA in the supplied scaleC vector so that
  # nlmixr2est continues to apply its normal scaling rules to them.
  # -------------------------------------------------------------------------

  fit_ui <- built$ui

  fit_control <- control

  zero_theta_supported <- (
    "zeroTheta" %in%
      names(
        formals(
          nlmixr2est::foceiControl
        )
      )
  )

  theta_names <- vapply(
    seq_len(
      nrow(candidate_table)
    ),
    function(i) {
      scalar_chr(
        candidate_table$THETA_NAME[i]
      )
    },
    character(1)
  )

  specified_initials <- vapply(
    seq_len(
      nrow(candidate_table)
    ),
    function(i) {
      safe_numeric(
        candidate_table$INITIAL_THETA[i],
        0
      )
    },
    numeric(1)
  )

  # Scientific and estimation starts are intentionally identical.
  estimation_initials <- specified_initials

  theta_positions <- rep(
    NA_integer_,
    length(theta_names)
  )

  requested_scale_c <- rep(
    NA_real_,
    length(theta_names)
  )

  unit_scale_applied <- rep(
    FALSE,
    length(theta_names)
  )


  if (!zero_theta_supported) {

    ini_df_fit <- fit_ui$iniDf

    # Determine each AI theta's positional ntheta index.
    for (
      j in seq_along(
        theta_names
      )
    ) {

      theta_index <- which(
        ini_df_fit$name ==
          theta_names[j]
      )

      if (
        length(theta_index) != 1
      ) {
        stop(
          "Expected exactly one ini entry for AI theta '",
          theta_names[j],
          "'; found ",
          length(theta_index),
          "."
        )
      }

      theta_position <- suppressWarnings(
        as.integer(
          ini_df_fit$ntheta[
            theta_index
          ]
        )
      )

      if (
        length(theta_position) != 1 ||
        is.na(theta_position) ||
        theta_position < 1
      ) {
        stop(
          "Could not determine ntheta position for AI theta '",
          theta_names[j],
          "'."
        )
      }

      theta_positions[j] <- theta_position
    }


    zero_start <- (
      abs(specified_initials) <=
        sqrt(.Machine$double.eps)
    )


    if (any(zero_start)) {

      n_theta <- max(
        ini_df_fit$ntheta,
        na.rm = TRUE
      )

      existing_scale_c <- fit_control$scaleC

      # ---------------------------------------------------------------------
      # nlmixr2est 6.0.1 validates any user-supplied scaleC vector before
      # FOCEi setup and does not permit NA values in that supplied vector.
      #
      # Resolve the normal theta-specific scaling values first from the
      # candidate rxUi, then override only zero-start AI theta positions
      # with unit scaling.
      #
      # Only the estimated THETA portion is supplied here. nlmixr2est will
      # internally append/pad the omega optimizer positions as needed.
      # ---------------------------------------------------------------------

      resolved_scale_c <- suppressWarnings(
        as.numeric(
          fit_ui$scaleCtheta
        )
      )

      if (
        length(resolved_scale_c) <
          n_theta
      ) {
        stop(
          "Could not resolve scaleC for all estimated population ",
          "theta parameters. Expected at least ",
          n_theta,
          " values; observed ",
          length(resolved_scale_c),
          "."
        )
      }

      scale_c_override <- resolved_scale_c[
        seq_len(
          n_theta
        )
      ]


      # Preserve an explicitly supplied existing scaleC, if one exists.
      # Current AI07 control normally has scaleC = NULL.

      if (
        !is.null(existing_scale_c) &&
        length(existing_scale_c) > 0
      ) {

        existing_scale_c <- as.numeric(
          existing_scale_c
        )

        n_existing <- min(
          length(existing_scale_c),
          n_theta
        )

        scale_c_override[
          seq_len(
            n_existing
          )
        ] <- existing_scale_c[
          seq_len(
            n_existing
          )
        ]
      }


      ai_zero_positions <- theta_positions[
        zero_start
      ]


      # The zero-start AI theta may legitimately remain unresolved at this
      # point; it will be explicitly set to scaleC = 1 below.
      #
      # Any OTHER unresolved/non-finite theta scale is a hard stop rather
      # than silently changing nlmixr2est's behavior.

      non_ai_positions <- setdiff(
        seq_len(
          n_theta
        ),
        ai_zero_positions
      )

      bad_non_ai_scale <- non_ai_positions[
        is.na(
          scale_c_override[
            non_ai_positions
          ]
        ) |
        !is.finite(
          scale_c_override[
            non_ai_positions
          ]
        ) |
        scale_c_override[
          non_ai_positions
        ] < 0
      ]

      if (
        length(bad_non_ai_scale) > 0
      ) {
        stop(
          "Could not safely resolve numeric scaleC for non-AI theta ",
          "position(s): ",
          paste(
            bad_non_ai_scale,
            collapse = ", "
          ),
          "."
        )
      }


      scale_c_override[
        theta_positions[
          zero_start
        ]
      ] <- 1.0


      fit_control$scaleC <- scale_c_override


      requested_scale_c[
        zero_start
      ] <- 1.0


      unit_scale_applied[
        zero_start
      ] <- TRUE


      cat(
        "AI07 compatibility: preserved zero-start theta(s) and ",
        "applied unit FOCEi scaleC: ",
        paste(
          theta_names[
            zero_start
          ],
          collapse = ", "
        ),
        "\n",
        sep = ""
      )
    }
  }


  # -------------------------------------------------------------------------
  # Estimation-start / scaling audit.
  # -------------------------------------------------------------------------

  start_audit <- data.frame(
    THETA_NAME = theta_names,
    SPECIFIED_INITIAL_THETA = specified_initials,
    ESTIMATION_INITIAL_THETA = estimation_initials,
    NATIVE_ZERO_THETA_SUPPORT = zero_theta_supported,
    COMPATIBILITY_NUDGE_APPLIED = FALSE,
    UNIT_SCALEC_APPLIED = unit_scale_applied,
    NTHETA_POSITION = theta_positions,
    REQUESTED_SCALEC = requested_scale_c,
    stringsAsFactors = FALSE
  )


  write.csv(
    start_audit,
    file.path(
      logs_dir,
      paste0(
        safe_file_name(model_id),
        "_estimation_start_audit.csv"
      )
    ),
    row.names = FALSE
  )


  if (any(unit_scale_applied)) {

    scale_c_audit <- data.frame(
      POSITION = seq_along(
        fit_control$scaleC
      ),
      SCALEC = as.numeric(
        fit_control$scaleC
      ),
      stringsAsFactors = FALSE
    )


    write.csv(
      scale_c_audit,
      file.path(
        logs_dir,
        paste0(
          safe_file_name(model_id),
          "_focei_scalec_audit.csv"
        )
      ),
      row.names = FALSE
    )
  }


  fit <- tryCatch(
    nlmixr2est::nlmixr2(
      fit_ui,
      data = pk_data,
      est = "focei",
      control = fit_control
    ),
    error = function(e) {

      structure(
        list(
          error = conditionMessage(e)
        ),
        class = "ai07_failed_fit"
      )
    }
  )

  runtime_minutes <- as.numeric(
    difftime(
      Sys.time(),
      started,
      units = "mins"
    )
  )

  fit_file <- ""

  theta <- data.frame()

  if (
    !inherits(
      fit,
      "ai07_failed_fit"
    )
  ) {

    fit_file <- file.path(
      fits_dir,
      paste0(
        safe_file_name(model_id),
        ".rds"
      )
    )

    saveRDS(
      fit,
      fit_file
    )

    theta <- theta_diagnostics(
      fit,
      candidate_table,
      subject_covariates
    )
  }

  list(
    fit = fit,
    model_file = model_file,
    fit_file = fit_file,
    modifications = built$modifications,
    theta = theta,
    runtime_minutes = runtime_minutes
  )
}


# -----------------------------------------------------------------------------
# Main
# -----------------------------------------------------------------------------

config_file <- parse_config_argument()

cfg <- yaml::read_yaml(
  config_file
)


# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

project_root <- resolve_config_path(
  cfg$project$root,
  config_file,
  must_work = TRUE
)

if (
  is.na(project_root)
) {
  stop(
    "project.root is required."
  )
}


event_file <- resolve_config_path(
  cfg$poppk$event_level_file,
  config_file,
  must_work = TRUE
)


qualified_fit_file <- resolve_config_path(
  cfg$poppk$qualified_fit_file,
  config_file,
  must_work = TRUE
)


if (
  is.na(event_file)
) {
  stop(
    "poppk.event_level_file is required for AI07."
  )
}


if (
  is.na(qualified_fit_file)
) {
  stop(
    "poppk.qualified_fit_file is required for AI07."
  )
}


ai06_file <- file.path(
  project_root,
  "results",
  "06_AI_Model_Specification",
  "Tables",
  "ai06_candidate_model_specification.csv"
)


if (!file.exists(ai06_file)) {
  stop(
    "AI07 requires the frozen AI06 specification:\n",
    ai06_file
  )
}


ai07_cfg <- (
  cfg$ai07
  %||%
  list()
)


dry_run <- as_bool(
  ai07_cfg$dry_run,
  TRUE
)


max_outer <- as.integer(
  ai07_cfg$max_outer_iterations
  %||%
  5000
)


max_inner <- as.integer(
  ai07_cfg$max_inner_iterations
  %||%
  1000
)


print_level <- as.integer(
  ai07_cfg$print
  %||%
  1
)


single_delta_ofv_threshold <- as.numeric(
  ai07_cfg$single_effect_delta_ofv_max
  %||%
  -3.84
)


require_bic_nonincrease <- as_bool(
  ai07_cfg$require_bic_nonincrease,
  TRUE
)


# -----------------------------------------------------------------------------
# Output directories
# -----------------------------------------------------------------------------

result_dir <- file.path(
  project_root,
  "results",
  "07_AI_NLME_Refit"
)


fits_dir <- file.path(
  result_dir,
  "Fits"
)


models_dir <- file.path(
  result_dir,
  "Models"
)


tables_dir <- file.path(
  result_dir,
  "Tables"
)


logs_dir <- file.path(
  result_dir,
  "Logs"
)


manifest_dir <- file.path(
  result_dir,
  "Manifests"
)


for (
  directory in c(
    result_dir,
    fits_dir,
    models_dir,
    tables_dir,
    logs_dir,
    manifest_dir
  )
) {
  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
}


# -----------------------------------------------------------------------------
# Load inputs
# -----------------------------------------------------------------------------

specification <- read.csv(
  ai06_file,
  stringsAsFactors = FALSE,
  check.names = FALSE
)


required_spec_columns <- c(
  "CANDIDATE_ID",
  "TARGET",
  "PARAMETER",
  "FEATURE",
  "SOURCE_FEATURE",
  "FEATURE_TYPE",
  "FUNCTIONAL_FORM",
  "THETA_NAME",
  "INITIAL_THETA",
  "EFFECT_EXPRESSION",
  "TEST_ACTION",
  "REQUIRES_REVIEW"
)


missing_spec_columns <- setdiff(
  required_spec_columns,
  names(specification)
)


if (
  length(missing_spec_columns) > 0
) {
  stop(
    "AI06 specification missing columns:\n",
    paste(
      missing_spec_columns,
      collapse = ", "
    )
  )
}


# -----------------------------------------------------------------------------
# Scientific-status safety interlock
#
# A real AI07 refit must never be launched from software smoke-test evidence.
# Dry-run model construction remains allowed so that the plumbing can be
# validated without performing NLME estimation.
# -----------------------------------------------------------------------------

if (!dry_run) {

  if (
    !"SCIENTIFIC_STATUS" %in%
      names(specification)
  ) {
    stop(
      "AI07 SAFETY INTERLOCK: ",
      "SCIENTIFIC_STATUS is missing from the AI06 specification. ",
      "Real NLME fitting is blocked. Run the full AI workflow and regenerate ",
      "AI05/AI06 before setting ai07.dry_run = false."
    )
  }

  auto_test_rows <- toupper(
    trimws(
      as.character(
        specification$TEST_ACTION
      )
    )
  ) == "AUTO_TEST"

  auto_status <- trimws(
    as.character(
      specification$SCIENTIFIC_STATUS[
        auto_test_rows
      ]
    )
  )

  missing_status <- (
    is.na(auto_status) |
      auto_status == ""
  )

  smoke_status <- grepl(
    "SMOKE",
    toupper(auto_status),
    fixed = TRUE
  )

  if (
    any(missing_status) ||
    any(smoke_status)
  ) {

    blocked_status <- unique(
      auto_status[
        missing_status |
          smoke_status
      ]
    )

    blocked_status[
      is.na(blocked_status) |
        blocked_status == ""
    ] <- "<MISSING>"

    stop(
      "AI07 SAFETY INTERLOCK: real NLME fitting is blocked. ",
      "One or more AUTO_TEST candidates were generated from smoke-test ",
      "or unqualified scientific evidence. Status value(s): ",
      paste(
        blocked_status,
        collapse = ", "
      ),
      ". Run XGBoost, SHAP, SGNN, Consensus, and AI06 in full scientific ",
      "mode before setting ai07.dry_run = false."
    )
  }
}


pk_data <- read.csv(
  event_file,
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = c(
    "",
    "NA",
    "."
  )
)


if (
  nrow(pk_data) == 0
) {
  stop(
    "Event-level PopPK dataset is empty."
  )
}


id_requested <- scalar_chr(
  cfg$poppk$id_column
  %||%
  cfg$input$id_column
  %||%
  "ID"
)


id_column <- find_column_case_insensitive(
  pk_data,
  id_requested
)


if (
  is.na(id_column)
) {
  stop(
    "Could not locate ID column in event dataset: ",
    id_requested
  )
}


subject_covariates <- pk_data[
  !duplicated(
    pk_data[[id_column]]
  ),
  ,
  drop = FALSE
]


reference_fit <- readRDS(
  qualified_fit_file
)


# -----------------------------------------------------------------------------
# Reference metrics
# -----------------------------------------------------------------------------

reference_objf <- safe_fit_stat(
  reference_fit,
  "objf"
)

reference_aic <- safe_fit_stat(
  reference_fit,
  "aic"
)

reference_bic <- safe_fit_stat(
  reference_fit,
  "bic"
)


reference_metrics <- data.frame(
  MODEL_ID = "QUALIFIED_REFERENCE",
  OBJF = reference_objf,
  AIC = reference_aic,
  BIC = reference_bic,
  FIT_FILE = qualified_fit_file,
  EVENT_FILE = event_file,
  stringsAsFactors = FALSE
)


write.csv(
  reference_metrics,
  file.path(
    tables_dir,
    "ai07_reference_model_metrics.csv"
  ),
  row.names = FALSE
)


# -----------------------------------------------------------------------------
# Candidate preflight
# -----------------------------------------------------------------------------

preflight <- preflight_candidates(
  specification,
  reference_fit,
  pk_data,
  cfg
)


write.csv(
  preflight,
  file.path(
    tables_dir,
    "ai07_candidate_preflight.csv"
  ),
  row.names = FALSE
)


blocked <- preflight[
  grepl(
    "^BLOCKED_",
    preflight$PREFLIGHT_STATUS
  ),
  ,
  drop = FALSE
]


if (
  nrow(blocked) > 0
) {

  write.csv(
    blocked,
    file.path(
      tables_dir,
      "ai07_blocked_candidates.csv"
    ),
    row.names = FALSE
  )

  stop(
    "AI07 preflight blocked one or more AUTO_TEST candidates. ",
    "Review ai07_blocked_candidates.csv before fitting."
  )
}


existing_effects <- preflight[
  preflight$PREFLIGHT_STATUS ==
    "AI_CONFIRMED_EXISTING_EFFECT",
  ,
  drop = FALSE
]


write.csv(
  existing_effects,
  file.path(
    tables_dir,
    "ai07_ai_confirmed_existing_effects.csv"
  ),
  row.names = FALSE
)


review_candidates <- preflight[
  preflight$PREFLIGHT_STATUS ==
    "SCIENTIFIC_REVIEW",
  ,
  drop = FALSE
]


write.csv(
  review_candidates,
  file.path(
    tables_dir,
    "ai07_scientific_review_candidates.csv"
  ),
  row.names = FALSE
)


ready_ids <- preflight$CANDIDATE_ID[
  preflight$READY_FOR_REFIT
]


ready_specification <- specification[
  specification$CANDIDATE_ID %in%
    ready_ids,
  ,
  drop = FALSE
]


# -----------------------------------------------------------------------------
# Optional controlled single-candidate AI07 test.
#
# When ai07.only_candidate_id is blank or absent, normal AI07 behavior is
# unchanged and all READY_FOR_REFIT candidates are processed.
#
# This is used during numerical validation so a single candidate can be
# challenged without launching the remaining automatic candidates.
# -----------------------------------------------------------------------------

only_candidate_id <- scalar_chr(
  ai07_cfg$only_candidate_id,
  ""
)

if (nzchar(only_candidate_id)) {

  if (
    !only_candidate_id %in%
      ready_specification$CANDIDATE_ID
  ) {
    stop(
      "ai07.only_candidate_id='",
      only_candidate_id,
      "' is not present among READY_FOR_REFIT candidates."
    )
  }

  ready_specification <- ready_specification[
    ready_specification$CANDIDATE_ID ==
      only_candidate_id,
    ,
    drop = FALSE
  ]

  cat(
    "AI07 controlled candidate filter active: ",
    only_candidate_id,
    "\n",
    sep = ""
  )
}



# -----------------------------------------------------------------------------
# FOCEI control
# -----------------------------------------------------------------------------

focei_control <- nlmixr2est::foceiControl(
  print = print_level,
  maxOuterIterations = max_outer,
  maxInnerIterations = max_inner
)


# -----------------------------------------------------------------------------
# Fit single candidates
# -----------------------------------------------------------------------------

single_rows <- list()

single_theta_rows <- list()

single_results <- list()


if (
  nrow(ready_specification) > 0
) {

  for (
    i in seq_len(
      nrow(ready_specification)
    )
  ) {

    candidate <- ready_specification[
      i,
      ,
      drop = FALSE
    ]

    candidate_id <- scalar_chr(
      candidate$CANDIDATE_ID
    )

    model_id <- paste0(
      "SINGLE__",
      candidate_id
    )

    cat(
      "\n",
      paste(
        rep(
          "=",
          80
        ),
        collapse = ""
      ),
      "\n",
      "AI07 candidate: ",
      candidate_id,
      "\n",
      sep = ""
    )

    result <- fit_ai_model(
      model_id = model_id,
      model_type = "single_effect",
      candidate_table = candidate,
      reference_fit = reference_fit,
      pk_data = pk_data,
      subject_covariates = subject_covariates,
      cfg = cfg,
      control = focei_control,
      dry_run = dry_run,
      fits_dir = fits_dir,
      models_dir = models_dir,
      logs_dir = logs_dir
    )

    single_results[[candidate_id]] <- result


    if (dry_run) {

      objf <- NA_real_
      aic <- NA_real_
      bic <- NA_real_
      delta_objf <- NA_real_
      delta_aic <- NA_real_
      delta_bic <- NA_real_
      provisional_pass <- FALSE

      if (
        inherits(
          result$fit,
          "ai07_failed_fit"
        )
      ) {

        fit_success <- FALSE
        convergence_ok <- FALSE
        fit_status <- "DRY_RUN_MODEL_BUILD_FAILED"

        error_text <- scalar_chr(
          result$fit$error,
          default = "Unknown model-build error."
        )

      } else {

        fit_success <- NA
        convergence_ok <- NA
        fit_status <- "DRY_RUN_MODEL_BUILT"
        error_text <- ""

      }

    } else {

      fit_success <- !inherits(
        result$fit,
        "ai07_failed_fit"
      )

      convergence_ok <- if (
        fit_success
      ) {
        software_convergence_gate(
          result$fit
        )
      } else {
        FALSE
      }

      objf <- safe_fit_stat(
        result$fit,
        "objf"
      )

      aic <- safe_fit_stat(
        result$fit,
        "aic"
      )

      bic <- safe_fit_stat(
        result$fit,
        "bic"
      )

      delta_objf <- (
        objf -
          reference_objf
      )

      delta_aic <- (
        aic -
          reference_aic
      )

      delta_bic <- (
        bic -
          reference_bic
      )

      bic_gate <- if (
        require_bic_nonincrease
      ) {
        is.finite(
          delta_bic
        ) &&
          delta_bic <= 0
      } else {
        TRUE
      }

      provisional_pass <- (
        fit_success &&
        convergence_ok &&
        is.finite(
          delta_objf
        ) &&
        delta_objf <=
          single_delta_ofv_threshold &&
        bic_gate
      )

      fit_status <- if (
        fit_success
      ) {
        "FIT_COMPLETED"
      } else {
        "FIT_FAILED"
      }

      error_text <- if (
        inherits(
          result$fit,
          "ai07_failed_fit"
        )
      ) {
        scalar_chr(
          result$fit$error
        )
      } else {
        ""
      }
    }


    single_rows[[length(single_rows) + 1L]] <- data.frame(
      MODEL_ID = model_id,
      CANDIDATE_ID = candidate_id,
      TARGET = scalar_chr(
        candidate$TARGET
      ),
      PARAMETER = scalar_chr(
        candidate$PARAMETER
      ),
      FEATURE = scalar_chr(
        candidate$FEATURE
      ),
      FUNCTIONAL_FORM = scalar_chr(
        candidate$FUNCTIONAL_FORM
      ),
      FIT_STATUS = fit_status,
      FIT_SUCCESS = fit_success,
      SOFTWARE_CONVERGENCE_GATE = convergence_ok,
      OBJF = objf,
      DELTA_OBJF_VS_REFERENCE = delta_objf,
      AIC = aic,
      DELTA_AIC_VS_REFERENCE = delta_aic,
      BIC = bic,
      DELTA_BIC_VS_REFERENCE = delta_bic,
      PROVISIONAL_PASS = provisional_pass,
      RUNTIME_MINUTES = result$runtime_minutes,
      MODEL_FILE = result$model_file,
      FIT_FILE = result$fit_file,
      FIT_MESSAGE = if (
        dry_run
      ) {
        ""
      } else {
        extract_fit_message(
          result$fit
        )
      },
      ERROR = error_text,
      stringsAsFactors = FALSE
    )


    if (
      nrow(result$theta) > 0
    ) {

      result$theta$MODEL_ID <- model_id

      single_theta_rows[[length(single_theta_rows) + 1L]] <- result$theta
    }
  }
}


single_summary <- if (
  length(single_rows) > 0
) {
  do.call(
    rbind,
    single_rows
  )
} else {
  data.frame()
}


single_theta <- if (
  length(single_theta_rows) > 0
) {
  do.call(
    rbind,
    single_theta_rows
  )
} else {
  data.frame()
}


write.csv(
  single_summary,
  file.path(
    tables_dir,
    "ai07_single_candidate_refit_summary.csv"
  ),
  row.names = FALSE
)


write.csv(
  single_theta,
  file.path(
    tables_dir,
    "ai07_single_candidate_theta_diagnostics.csv"
  ),
  row.names = FALSE
)


# -----------------------------------------------------------------------------
# Provisional candidates for cumulative model
# -----------------------------------------------------------------------------

if (
  dry_run ||
  nrow(single_summary) == 0
) {

  provisional_ids <- character()

} else {

  provisional_ids <- single_summary$CANDIDATE_ID[
    single_summary$PROVISIONAL_PASS %in%
      TRUE
  ]
}


provisional_candidates <- ready_specification[
  ready_specification$CANDIDATE_ID %in%
    provisional_ids,
  ,
  drop = FALSE
]


write.csv(
  provisional_candidates,
  file.path(
    tables_dir,
    "ai07_provisional_candidates.csv"
  ),
  row.names = FALSE
)


# -----------------------------------------------------------------------------
# Cumulative AI-informed model
# -----------------------------------------------------------------------------

cumulative_summary <- data.frame()


cumulative_theta <- data.frame()


if (
  !dry_run &&
  nrow(provisional_candidates) > 0
) {

  cat(
    "\n",
    paste(
      rep(
        "=",
        80
      ),
      collapse = ""
    ),
    "\n",
    "Fitting cumulative AI-informed model\n",
    sep = ""
  )


  cumulative_result <- fit_ai_model(
    model_id = "AI_CUMULATIVE",
    model_type = "cumulative",
    candidate_table = provisional_candidates,
    reference_fit = reference_fit,
    pk_data = pk_data,
    subject_covariates = subject_covariates,
    cfg = cfg,
    control = focei_control,
    dry_run = FALSE,
    fits_dir = fits_dir,
    models_dir = models_dir,
    logs_dir = logs_dir
  )


  cumulative_fit_success <- !inherits(
    cumulative_result$fit,
    "ai07_failed_fit"
  )


  cumulative_convergence <- if (
    cumulative_fit_success
  ) {
    software_convergence_gate(
      cumulative_result$fit
    )
  } else {
    FALSE
  }


  cumulative_objf <- safe_fit_stat(
    cumulative_result$fit,
    "objf"
  )


  cumulative_aic <- safe_fit_stat(
    cumulative_result$fit,
    "aic"
  )


  cumulative_bic <- safe_fit_stat(
    cumulative_result$fit,
    "bic"
  )


  cumulative_delta_objf <- (
    cumulative_objf -
      reference_objf
  )


  cumulative_delta_aic <- (
    cumulative_aic -
      reference_aic
  )


  cumulative_delta_bic <- (
    cumulative_bic -
      reference_bic
  )


  cumulative_ready_for_ai08 <- (
    cumulative_fit_success &&
    cumulative_convergence &&
    (
      !require_bic_nonincrease ||
      (
        is.finite(
          cumulative_delta_bic
        ) &&
        cumulative_delta_bic <= 0
      )
    )
  )


  cumulative_summary <- data.frame(
    MODEL_ID = "AI_CUMULATIVE",
    N_AI_EFFECTS = nrow(
      provisional_candidates
    ),
    CANDIDATES = paste(
      provisional_candidates$CANDIDATE_ID,
      collapse = ";"
    ),
    FIT_SUCCESS = cumulative_fit_success,
    SOFTWARE_CONVERGENCE_GATE = cumulative_convergence,
    OBJF = cumulative_objf,
    DELTA_OBJF_VS_REFERENCE = cumulative_delta_objf,
    AIC = cumulative_aic,
    DELTA_AIC_VS_REFERENCE = cumulative_delta_aic,
    BIC = cumulative_bic,
    DELTA_BIC_VS_REFERENCE = cumulative_delta_bic,
    READY_FOR_AI08_QUALIFICATION = cumulative_ready_for_ai08,
    RUNTIME_MINUTES = cumulative_result$runtime_minutes,
    MODEL_FILE = cumulative_result$model_file,
    FIT_FILE = cumulative_result$fit_file,
    FIT_MESSAGE = extract_fit_message(
      cumulative_result$fit
    ),
    stringsAsFactors = FALSE
  )


  cumulative_theta <- cumulative_result$theta


} else if (
  dry_run
) {

  cumulative_summary <- data.frame(
    MODEL_ID = "AI_CUMULATIVE",
    FIT_STATUS = "NOT_RUN_DRY_RUN",
    REASON = paste0(
      "AI07 dry_run=TRUE. ",
      "Single candidate models were generated but not fitted."
    ),
    stringsAsFactors = FALSE
  )


} else {

  cumulative_summary <- data.frame(
    MODEL_ID = "AI_CUMULATIVE",
    FIT_STATUS = "NOT_RUN",
    REASON = "No single candidate passed the provisional AI07 refit screen.",
    stringsAsFactors = FALSE
  )
}


write.csv(
  cumulative_summary,
  file.path(
    tables_dir,
    "ai07_cumulative_model_summary.csv"
  ),
  row.names = FALSE
)


write.csv(
  cumulative_theta,
  file.path(
    tables_dir,
    "ai07_cumulative_theta_diagnostics.csv"
  ),
  row.names = FALSE
)


# -----------------------------------------------------------------------------
# Audit
# -----------------------------------------------------------------------------

audit <- data.frame(
  STAGE = "AI07_NLME_REFIT",
  VERSION = "0.1.0",
  RUN_TIME = as.character(
    Sys.time()
  ),
  CONFIG_FILE = config_file,
  AI06_SPECIFICATION_FILE = ai06_file,
  EVENT_LEVEL_FILE = event_file,
  QUALIFIED_REFERENCE_FIT = qualified_fit_file,
  EVENT_FILE_MD5 = unname(
    tools::md5sum(
      event_file
    )
  ),
  REFERENCE_FIT_MD5 = unname(
    tools::md5sum(
      qualified_fit_file
    )
  ),
  N_AI06_CANDIDATES = nrow(
    specification
  ),
  N_READY_FOR_REFIT = nrow(
    ready_specification
  ),
  N_AI_CONFIRMED_EXISTING = nrow(
    existing_effects
  ),
  N_SCIENTIFIC_REVIEW = nrow(
    review_candidates
  ),
  DRY_RUN = dry_run,
  SINGLE_DELTA_OFV_THRESHOLD = single_delta_ofv_threshold,
  REQUIRE_BIC_NONINCREASE = require_bic_nonincrease,
  FINAL_MODEL_SELECTION_PERFORMED = FALSE,
  NEXT_STAGE = "AI08_MODEL_QUALIFICATION",
  stringsAsFactors = FALSE
)


write.csv(
  audit,
  file.path(
    tables_dir,
    "ai07_refit_audit.csv"
  ),
  row.names = FALSE
)


manifest <- list(
  stage = "AI07_NLME_REFIT",
  version = "0.1.0",
  config_file = config_file,
  source_ai06_specification = ai06_file,
  event_level_file = event_file,
  qualified_reference_fit = qualified_fit_file,
  dry_run = dry_run,
  estimation = list(
    method = "focei",
    max_outer_iterations = max_outer,
    max_inner_iterations = max_inner,
    print = print_level
  ),
  provisional_single_effect_rule = list(
    delta_ofv_max = single_delta_ofv_threshold,
    require_bic_nonincrease = require_bic_nonincrease
  ),
  counts = list(
    ai06_candidates = nrow(
      specification
    ),
    ready_for_refit = nrow(
      ready_specification
    ),
    ai_confirmed_existing = nrow(
      existing_effects
    ),
    scientific_review = nrow(
      review_candidates
    )
  ),
  final_model_selection_performed = FALSE,
  next_stage = "AI08_MODEL_QUALIFICATION"
)


yaml::write_yaml(
  manifest,
  file.path(
    manifest_dir,
    "ai07_refit_manifest.yml"
  )
)


# -----------------------------------------------------------------------------
# Final console summary
# -----------------------------------------------------------------------------

cat(
  "\n",
  paste(
    rep(
      "=",
      80
    ),
    collapse = ""
  ),
  "\n",
  "AI07 NLME refit complete\n",
  "Dry run: ",
  dry_run,
  "\n",
  "AI06 candidates: ",
  nrow(specification),
  "\n",
  "Ready for new refit: ",
  nrow(ready_specification),
  "\n",
  "AI-confirmed existing effects: ",
  nrow(existing_effects),
  "\n",
  "Scientific-review candidates: ",
  nrow(review_candidates),
  "\n",
  "Results: ",
  result_dir,
  "\n",
  sep = ""
)


if (!dry_run) {

  n_passing <- if (
    nrow(single_summary) > 0 &&
    "PROVISIONAL_PASS" %in%
      names(single_summary)
  ) {
    sum(
      single_summary$PROVISIONAL_PASS %in%
        TRUE,
      na.rm = TRUE
    )
  } else {
    0
  }

  cat(
    "Provisionally supported single effects: ",
    n_passing,
    "\n",
    sep = ""
  )
}


cat(
  "Final model selection performed: FALSE\n",
  "Next stage: AI08 model qualification\n",
  paste(
    rep(
      "=",
      80
    ),
    collapse = ""
  ),
  "\n",
  sep = ""
)
