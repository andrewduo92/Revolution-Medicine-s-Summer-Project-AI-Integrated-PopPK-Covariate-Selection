# ============================================================
# Custom Synthetic Cohort Builder v2
# Section 1: defaults, covariate editors, population generation
# ============================================================

.ccb_numvec <- function(x) {
  z <- trimws(unlist(strsplit(x, ",", fixed = TRUE)))
  z <- as.numeric(z)
  if (!length(z) || any(!is.finite(z))) {
    stop("Expected a comma-separated numeric vector.")
  }
  z
}

.ccb_continuous_defaults <- function() {
  data.frame(
    covariate = c(
      "AGE", "WT", "CRCL", "ALB", "ALT", "AST", "HGB",
      "TARGET_LESION_SUM"
    ),
    unit = c("years", "kg", "mL/min", "g/dL", "U/L", "U/L", "g/dL", "mm"),
    mean = c(60, 70, 95, 3.8, 25, 28, 12.5, 50),
    sd = c(12, 12, 25, 0.5, 10, 10, 1.5, 20),
    minimum = c(18, 40, 30, 2.0, 5, 5, 7, 5),
    maximum = c(90, 120, 180, 5.5, 100, 120, 18, 150),
    distribution = rep("normal", 8),
    mean_shift_sd = rep(0, 8),
    sd_multiplier = rep(1, 8),
    stringsAsFactors = FALSE
  )
}

.ccb_categorical_defaults <- function() {
  data.frame(
    covariate = c(
      "SEX", "ECOG", "PRIOR_IO", "PRIOR_DOCETAXEL",
      "SMOKING_HISTORY", "LIVER_METS"
    ),
    type = c("binary", "ordinal", "binary", "binary", "binary", "binary"),
    level0 = c(
      "Female", "Fully active", "No", "No", "No", "No"
    ),
    level1 = c(
      "Male", "Restricted but ambulatory", "Yes", "Yes", "Yes", "Yes"
    ),
    level2 = c(
      "", "Ambulatory; unable to work", "", "", "", ""
    ),
    p0 = c(0.50, 0.20, 0.50, 0.70, 0.75, 0.80),
    p1 = c(0.50, 0.60, 0.50, 0.30, 0.25, 0.20),
    p2 = c(0, 0.20, 0, 0, 0, 0),
    ordinal_shift = rep(0, 6),
    stringsAsFactors = FALSE
  )
}

.ccb_truth_defaults <- function() {
  data.frame(
    covariate = c("WT", "CRCL", "SMOKING_HISTORY", "LIVER_METS"),
    parameter = c("CL", "CL", "CL", "CL"),
    form = c("power", "power", "binary_multiplier", "binary_multiplier"),
    reference = c(70, 90, 1, 1),
    effect = c(0.75, 0.50, 1.20, 1.30),
    stringsAsFactors = FALSE
  )
}

.ccb_generate_continuous <- function(n, row) {
  mu <- row$mean + row$mean_shift_sd * row$sd
  sigma <- row$sd * row$sd_multiplier

  if (!is.finite(sigma) || sigma <= 0) {
    stop("Continuous covariate spread must be positive.")
  }

  distribution <- row$distribution

  if (identical(distribution, "normal")) {
    x <- stats::rnorm(n, mu, sigma)
  } else if (identical(distribution, "right_skew")) {
    z <- stats::rlnorm(n, meanlog = 0, sdlog = 0.55)
    z <- (z - mean(z)) / stats::sd(z)
    x <- mu + sigma * z
  } else if (identical(distribution, "left_skew")) {
    z <- stats::rlnorm(n, meanlog = 0, sdlog = 0.55)
    z <- -(z - mean(z)) / stats::sd(z)
    x <- mu + sigma * z
  } else if (identical(distribution, "bimodal")) {
    group <- stats::rbinom(n, 1, 0.5)
    x <- stats::rnorm(
      n,
      mean = mu + ifelse(group == 1, 0.75 * sigma, -0.75 * sigma),
      sd = 0.65 * sigma
    )
  } else {
    stop("Unknown continuous distribution: ", distribution)
  }

  x <- pmax(x, row$minimum)
  x <- pmin(x, row$maximum)
  x
}

.ccb_ordinal_probabilities <- function(shift) {
  shift <- max(-1, min(1, as.numeric(shift)))
  base <- c(0.20, 0.60, 0.20)
  scores <- c(-1, 0, 1)
  weights <- base * exp(1.5 * shift * scores)
  weights / sum(weights)
}

.ccb_population_v2 <- function(
    n,
    seed,
    continuous_settings,
    categorical_settings,
    stress = "none") {

  if (identical(stress, "reduced_n50")) {
    n <- 50L
  }

  set.seed(seed)
  pop <- data.frame(ID = seq_len(n), stringsAsFactors = FALSE)

  for (i in seq_len(nrow(continuous_settings))) {
    row <- continuous_settings[i, , drop = FALSE]
    pop[[row$covariate]] <- .ccb_generate_continuous(n, row)
  }

  for (i in seq_len(nrow(categorical_settings))) {
    row <- categorical_settings[i, , drop = FALSE]

    if (identical(row$type, "binary")) {
      pop[[row$covariate]] <- stats::rbinom(n, 1, row$p1)
    } else {
      pop[[row$covariate]] <- sample(
        c(0, 1, 2),
        n,
        replace = TRUE,
        prob = c(row$p0, row$p1, row$p2)
      )
    }
  }

  if (stress %in% c("low_frequency", "nonlinear_xor", "linear_dependence")) {
    needed <- c("SMOKING_HISTORY", "LIVER_METS")
    if (!all(needed %in% names(pop))) {
      stop("Selected stress profile requires SMOKING_HISTORY and LIVER_METS.")
    }
  }

  if (identical(stress, "low_frequency")) {
    k <- max(1L, round(0.05 * n))
    if (2 * k > n) stop("Sample size is too small for disjoint rare groups.")
    idx <- sample(seq_len(n), n, replace = FALSE)
    pop$SMOKING_HISTORY <- 0
    pop$LIVER_METS <- 0
    pop$SMOKING_HISTORY[idx[seq_len(k)]] <- 1
    pop$LIVER_METS[idx[(k + 1):(2 * k)]] <- 1
  }

  if (identical(stress, "nonlinear_xor")) {
    patterns <- matrix(
      c(0, 0,
        0, 1,
        1, 0,
        1, 1),
      byrow = TRUE,
      ncol = 2
    )
    grp <- rep(1:4, length.out = n)
    grp <- sample(grp, n, replace = FALSE)
    pop$SMOKING_HISTORY <- patterns[grp, 1]
    pop$LIVER_METS <- patterns[grp, 2]
  }

  if (identical(stress, "linear_dependence")) {
    pop$DEPENDENT_GROUP <- pop$SMOKING_HISTORY + pop$LIVER_METS
  }

  pop
}
