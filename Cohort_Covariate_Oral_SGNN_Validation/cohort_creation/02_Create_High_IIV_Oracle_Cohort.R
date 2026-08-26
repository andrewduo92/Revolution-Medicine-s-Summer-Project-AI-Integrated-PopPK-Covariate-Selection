# Create the paired High-IIV oracle cohort for SGNN validation.
#
# This script reuses the completed Reference subjects and covariates and changes
# only the CL interindividual-variability scale. The Reference latent normal
# draws are recovered and rescaled so the scenario is paired subject-by-subject.
#
# Run from Cohort_Covariate_Oral_SGNN_Validation with:
#   Rscript 02_Create_High_IIV_Oracle_Cohort.R

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
})

find_validation_root <- function(start = getwd()) {
  candidates <- unique(normalizePath(
    c(
      start,
      file.path(start, "Cohort_Covariate_Oral_SGNN_Validation"),
      file.path(start, "AI-integrated-PopPK-model", "Cohort_Covariate_Oral_SGNN_Validation"),
      file.path(path.expand("~"), "AI-integrated-PopPK-model", "Cohort_Covariate_Oral_SGNN_Validation")
    ),
    winslash = "/",
    mustWork = FALSE
  ))

  current <- normalizePath(start, winslash = "/", mustWork = FALSE)
  repeat {
    candidates <- unique(c(candidates, current))
    parent <- dirname(current)
    if (identical(parent, current)) break
    current <- parent
  }

  for (candidate in candidates) {
    reference_file <- file.path(candidate, "Reference", "reference_subject_truth.csv")
    if (file.exists(reference_file)) return(candidate)
  }

  stop(
    "Could not locate Cohort_Covariate_Oral_SGNN_Validation. ",
    "Run this script from the project or set the working directory there."
  )
}

validation_root <- find_validation_root()
reference_dir <- file.path(validation_root, "Reference")
high_iiv_dir <- file.path(validation_root, "High_IIV")
dir.create(high_iiv_dir, recursive = TRUE, showWarnings = FALSE)

reference_truth_path <- file.path(reference_dir, "reference_subject_truth.csv")
reference_oracle_path <- file.path(reference_dir, "reference_sgnn_input_oracle.csv")
reference_manifest_path <- file.path(reference_dir, "reference_truth_manifest.csv")

required_input_files <- c(
  reference_truth_path,
  reference_oracle_path,
  reference_manifest_path
)
if (!all(file.exists(required_input_files))) {
  missing_files <- required_input_files[!file.exists(required_input_files)]
  stop("Missing required Reference files:\n", paste(missing_files, collapse = "\n"))
}

reference_truth <- read_csv(reference_truth_path, show_col_types = FALSE)
reference_oracle <- read_csv(reference_oracle_path, show_col_types = FALSE)
reference_manifest <- read_csv(reference_manifest_path, show_col_types = FALSE)

required_truth_columns <- c(
  "ID",
  "ETA_CL_COV_TRUE",
  "ETA_CL_IIV_TRUE",
  "ETA_CL_TOTAL_TRUE",
  "ETA_VC_TOTAL_TRUE",
  "CL_TYP_TRUE",
  "CL_INDIVIDUAL_TRUE"
)
missing_truth_columns <- setdiff(required_truth_columns, names(reference_truth))
if (length(missing_truth_columns) > 0L) {
  stop(
    "Reference truth is missing columns: ",
    paste(missing_truth_columns, collapse = ", ")
  )
}

stopifnot(
  nrow(reference_truth) == 100L,
  !anyDuplicated(reference_truth$ID),
  setequal(reference_truth$ID, reference_oracle$ID)
)

# Reference CL IIV was simulated with log-SD 0.20.
omega_cl_reference <- 0.20

# High-IIV design: 120% coefficient of variation on a lognormal parameter.
# For a lognormal model, omega = sqrt(log(1 + CV^2)).
cl_iiv_cv_high <- 1.20
omega_cl_high <- sqrt(log1p(cl_iiv_cv_high^2))

# Recover the original standard-normal draw and rescale it. This preserves the
# exact subject ordering and random-number realization from the Reference cohort.
standard_normal_cl_draw <- reference_truth$ETA_CL_IIV_TRUE / omega_cl_reference

high_iiv_truth <- reference_truth |>
  mutate(
    SCENARIO = "High_IIV",
    OMEGA_CL_LOG_SD = omega_cl_high,
    CL_IIV_CV = cl_iiv_cv_high,
    ETA_CL_IIV_TRUE = standard_normal_cl_draw * omega_cl_high,
    ETA_CL_TOTAL_TRUE = ETA_CL_COV_TRUE + ETA_CL_IIV_TRUE,
    CL_INDIVIDUAL_TRUE = CL_TYP_TRUE * exp(ETA_CL_IIV_TRUE)
  ) |>
  relocate(SCENARIO, OMEGA_CL_LOG_SD, CL_IIV_CV, .after = ID)

# Protect the intended paired design.
stopifnot(
  isTRUE(all.equal(
    high_iiv_truth$ETA_CL_COV_TRUE,
    reference_truth$ETA_CL_COV_TRUE,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    high_iiv_truth$ETA_VC_TOTAL_TRUE,
    reference_truth$ETA_VC_TOTAL_TRUE,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    high_iiv_truth$ETA_CL_TOTAL_TRUE,
    high_iiv_truth$ETA_CL_COV_TRUE + high_iiv_truth$ETA_CL_IIV_TRUE,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    high_iiv_truth$ETA_CL_IIV_TRUE,
    log(high_iiv_truth$CL_INDIVIDUAL_TRUE / high_iiv_truth$CL_TYP_TRUE),
    tolerance = 1e-12
  ))
)

# Preserve the exact oracle-input column order from the Reference file.
high_iiv_oracle <- reference_oracle |>
  select(-ETA_CL, -ETA_VC, -ETA_SOURCE) |>
  left_join(
    high_iiv_truth |>
      select(
        ID,
        ETA_CL = ETA_CL_TOTAL_TRUE,
        ETA_VC = ETA_VC_TOTAL_TRUE
      ),
    by = "ID"
  ) |>
  mutate(ETA_SOURCE = "ORACLE_TRUE_TOTAL_ETA_HIGH_IIV")

# Restore the Reference oracle column order.
high_iiv_oracle <- high_iiv_oracle |>
  select(all_of(names(reference_oracle)))

stopifnot(
  nrow(high_iiv_oracle) == 100L,
  !anyDuplicated(high_iiv_oracle$ID),
  !anyNA(high_iiv_oracle),
  isTRUE(all.equal(
    high_iiv_oracle$ETA_CL,
    high_iiv_truth$ETA_CL_TOTAL_TRUE,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    high_iiv_oracle$ETA_VC,
    reference_oracle$ETA_VC,
    tolerance = 1e-12
  ))
)

high_iiv_manifest <- reference_manifest |>
  mutate(
    SCENARIO = "High_IIV",
    OMEGA_CL_LOG_SD = omega_cl_high,
    SCENARIO_NOTE = paste0(
      "Paired Reference subjects; CL IIV increased from log-SD ",
      format(omega_cl_reference, digits = 3),
      " to ",
      format(omega_cl_high, digits = 6),
      " (120% CV). Vc IIV and all covariate effects unchanged."
    )
  )

known_function_r2 <- function(observed, known_signal) {
  1 - sum((observed - known_signal)^2) /
    sum((observed - mean(observed))^2)
}

scenario_comparison <- tibble(
  SCENARIO = c("Reference", "High_IIV"),
  CL_IIV_CV = c(sqrt(exp(omega_cl_reference^2) - 1), cl_iiv_cv_high),
  OMEGA_CL_LOG_SD = c(omega_cl_reference, omega_cl_high),
  SD_ETA_CL_COV = c(
    sd(reference_truth$ETA_CL_COV_TRUE),
    sd(high_iiv_truth$ETA_CL_COV_TRUE)
  ),
  SD_ETA_CL_IIV = c(
    sd(reference_truth$ETA_CL_IIV_TRUE),
    sd(high_iiv_truth$ETA_CL_IIV_TRUE)
  ),
  SD_ETA_CL_TOTAL = c(
    sd(reference_truth$ETA_CL_TOTAL_TRUE),
    sd(high_iiv_truth$ETA_CL_TOTAL_TRUE)
  ),
  COR_ETA_CL_COV_TOTAL = c(
    cor(reference_truth$ETA_CL_COV_TRUE, reference_truth$ETA_CL_TOTAL_TRUE),
    cor(high_iiv_truth$ETA_CL_COV_TRUE, high_iiv_truth$ETA_CL_TOTAL_TRUE)
  ),
  KNOWN_FUNCTION_R2 = c(
    known_function_r2(
      reference_truth$ETA_CL_TOTAL_TRUE,
      reference_truth$ETA_CL_COV_TRUE
    ),
    known_function_r2(
      high_iiv_truth$ETA_CL_TOTAL_TRUE,
      high_iiv_truth$ETA_CL_COV_TRUE
    )
  )
)

scenario_spec <- tibble(
  SCENARIO = "High_IIV",
  N_SUBJECTS = nrow(high_iiv_truth),
  PAIRED_WITH = "Reference",
  REFERENCE_OMEGA_CL_LOG_SD = omega_cl_reference,
  HIGH_IIV_CL_CV = cl_iiv_cv_high,
  HIGH_IIV_OMEGA_CL_LOG_SD = omega_cl_high,
  OMEGA_VC_CHANGED = FALSE,
  COVARIATES_CHANGED = FALSE,
  TRUE_COVARIATE_EFFECTS_CHANGED = FALSE,
  ETA_VC_CHANGED = FALSE,
  CONSTRUCTION = (
    "ETA_CL_IIV_HIGH = (ETA_CL_IIV_REFERENCE / 0.20) * HIGH_OMEGA"
  )
)

write_csv(
  high_iiv_truth,
  file.path(high_iiv_dir, "high_iiv_subject_truth.csv")
)
write_csv(
  high_iiv_oracle,
  file.path(high_iiv_dir, "high_iiv_sgnn_input_oracle.csv")
)
write_csv(
  high_iiv_manifest,
  file.path(high_iiv_dir, "high_iiv_truth_manifest.csv")
)
write_csv(
  scenario_comparison,
  file.path(high_iiv_dir, "high_iiv_reference_comparison.csv")
)
write_csv(
  scenario_spec,
  file.path(high_iiv_dir, "high_iiv_scenario_spec.csv")
)

expected_files <- c(
  "high_iiv_subject_truth.csv",
  "high_iiv_sgnn_input_oracle.csv",
  "high_iiv_truth_manifest.csv",
  "high_iiv_reference_comparison.csv",
  "high_iiv_scenario_spec.csv"
)

output_check <- tibble(
  FILE = expected_files,
  EXISTS = file.exists(file.path(high_iiv_dir, expected_files)),
  PATH = file.path(high_iiv_dir, expected_files)
)
stopifnot(all(output_check$EXISTS))

cat("\nHIGH-IIV ORACLE COHORT CREATED\n")
cat(strrep("=", 50), "\n", sep = "")
cat("Validation root:", validation_root, "\n")
cat("High-IIV directory:", high_iiv_dir, "\n")
cat("Reference CL log-SD:", omega_cl_reference, "\n")
cat("High-IIV CL CV:", cl_iiv_cv_high, "\n")
cat("High-IIV CL log-SD:", round(omega_cl_high, 6), "\n\n")

print(scenario_comparison)
cat("\nOutput files:\n")
print(output_check)
