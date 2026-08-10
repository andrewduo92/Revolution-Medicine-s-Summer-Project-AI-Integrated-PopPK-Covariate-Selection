# Create a paired Reduced-N50 oracle cohort for SGNN validation.
#
# This script selects 50 subjects from the completed Reference cohort using a
# deterministic stratified sample. Stratification uses the two true binary CL
# covariates and sex so that the reduced sample retains representation of the
# main categorical groups without conditioning on ETA outcomes.
#
# No covariate values, ETA values, effect sizes, or IIV values are changed for
# selected subjects. Only the population size is reduced from N = 100 to N = 50.
#
# Run from Cohort_Covariate_Oral_SGNN_Validation with:
#   Rscript 10_Create_Reduced_N50_Oracle_Cohort.R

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
    reference_file <- file.path(candidate, "Reference", "reference_sgnn_input_oracle.csv")
    if (file.exists(reference_file)) return(candidate)
  }

  stop(
    "Could not locate Cohort_Covariate_Oral_SGNN_Validation. ",
    "Run this script from the project or set the working directory there."
  )
}

validation_root <- find_validation_root()
reference_dir <- file.path(validation_root, "Reference")
reduced_dir <- file.path(validation_root, "Reduced_N50")
dir.create(reduced_dir, recursive = TRUE, showWarnings = FALSE)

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

required_oracle_columns <- c(
  "ID", "SEX", "SMOKING_HISTORY", "LIVER_METS", "ETA_CL", "ETA_VC", "ETA_SOURCE"
)
missing_oracle_columns <- setdiff(required_oracle_columns, names(reference_oracle))
if (length(missing_oracle_columns) > 0L) {
  stop(
    "Reference oracle is missing columns: ",
    paste(missing_oracle_columns, collapse = ", ")
  )
}

stopifnot(
  nrow(reference_oracle) == 100L,
  nrow(reference_truth) == 100L,
  !anyDuplicated(reference_oracle$ID),
  !anyDuplicated(reference_truth$ID),
  setequal(reference_oracle$ID, reference_truth$ID)
)

TARGET_N <- 50L
SELECTION_SEED <- 20260850L

# Stratify only on observed categorical covariates. Do not stratify on ETA,
# outcomes, or continuous covariates, which would make the reduced scenario
# artificially favorable.
selection_frame <- reference_oracle |>
  transmute(
    ID,
    STRATUM = paste0(
      "SMK", SMOKING_HISTORY,
      "_LIV", LIVER_METS,
      "_SEX", SEX
    )
  )

stratum_plan <- selection_frame |>
  count(STRATUM, name = "N_REFERENCE") |>
  mutate(
    EXPECTED_N50 = N_REFERENCE * TARGET_N / nrow(reference_oracle),
    N_BASE = floor(EXPECTED_N50),
    FRACTIONAL_REMAINDER = EXPECTED_N50 - N_BASE
  )

remaining_slots <- TARGET_N - sum(stratum_plan$N_BASE)
if (remaining_slots < 0L) {
  stop("Internal allocation error: negative remaining slots.")
}

# Break equal largest-remainder ties reproducibly.
set.seed(SELECTION_SEED)
stratum_plan <- stratum_plan |>
  mutate(TIE_BREAKER = runif(n())) |>
  arrange(desc(FRACTIONAL_REMAINDER), TIE_BREAKER) |>
  mutate(
    EXTRA_SLOT = as.integer(row_number() <= remaining_slots),
    N_SELECTED = N_BASE + EXTRA_SLOT
  ) |>
  arrange(STRATUM)

if (sum(stratum_plan$N_SELECTED) != TARGET_N) {
  stop("Stratified allocation did not produce exactly 50 subjects.")
}

set.seed(SELECTION_SEED)
selected_ids <- selection_frame |>
  inner_join(stratum_plan |> select(STRATUM, N_SELECTED), by = "STRATUM") |>
  group_by(STRATUM) |>
  group_modify(~ {
    n_take <- unique(.x$N_SELECTED)
    if (length(n_take) != 1L || n_take < 0L || n_take > nrow(.x)) {
      stop("Invalid stratum sample size for ", unique(.x$STRATUM))
    }
    if (n_take == 0L) return(.x[0, , drop = FALSE])
    slice_sample(.x, n = n_take, replace = FALSE)
  }) |>
  ungroup() |>
  arrange(ID) |>
  pull(ID)

stopifnot(length(selected_ids) == TARGET_N, !anyDuplicated(selected_ids))

reduced_oracle <- reference_oracle |>
  filter(ID %in% selected_ids) |>
  arrange(ID) |>
  mutate(ETA_SOURCE = "ORACLE_TRUE_TOTAL_ETA_REDUCED_N50") |>
  select(all_of(names(reference_oracle)))

reduced_truth <- reference_truth |>
  filter(ID %in% selected_ids) |>
  arrange(ID) |>
  mutate(SCENARIO = "Reduced_N50", .after = ID)

stopifnot(
  nrow(reduced_oracle) == TARGET_N,
  nrow(reduced_truth) == TARGET_N,
  !anyDuplicated(reduced_oracle$ID),
  !anyDuplicated(reduced_truth$ID),
  setequal(reduced_oracle$ID, reduced_truth$ID),
  !anyNA(reduced_oracle)
)

# Confirm every selected value, except the documentation label ETA_SOURCE, is
# unchanged from Reference.
reference_selected <- reference_oracle |>
  filter(ID %in% selected_ids) |>
  arrange(ID)

comparison_columns <- setdiff(names(reference_oracle), "ETA_SOURCE")
for (column in comparison_columns) {
  if (!isTRUE(all.equal(
    reduced_oracle[[column]],
    reference_selected[[column]],
    tolerance = 1e-12,
    check.attributes = FALSE
  ))) {
    stop("Selected Reference values changed unexpectedly in column: ", column)
  }
}

reduced_manifest <- reference_manifest |>
  mutate(
    SCENARIO = "Reduced_N50",
    N_SUBJECTS = TARGET_N,
    SCENARIO_NOTE = paste0(
      "Deterministic stratified subset of 50 Reference subjects. ",
      "Stratified by SMOKING_HISTORY, LIVER_METS, and SEX; ",
      "all selected covariates, ETAs, effects, and IIV values unchanged."
    )
  )

known_function_r2 <- function(observed, known_signal) {
  1 - sum((observed - known_signal)^2) /
    sum((observed - mean(observed))^2)
}

reference_eta_cl_cov <- (
  0.75 * log(reference_oracle$WT / 70) +
    0.50 * log(reference_oracle$CRCL / 90) +
    log(1.20) * reference_oracle$SMOKING_HISTORY +
    log(1.30) * reference_oracle$LIVER_METS
)
reduced_eta_cl_cov <- (
  0.75 * log(reduced_oracle$WT / 70) +
    0.50 * log(reduced_oracle$CRCL / 90) +
    log(1.20) * reduced_oracle$SMOKING_HISTORY +
    log(1.30) * reduced_oracle$LIVER_METS
)

scenario_comparison <- tibble(
  SCENARIO = c("Reference", "Reduced_N50"),
  N_SUBJECTS = c(nrow(reference_oracle), nrow(reduced_oracle)),
  N_SMOKING_POSITIVE = c(
    sum(reference_oracle$SMOKING_HISTORY == 1),
    sum(reduced_oracle$SMOKING_HISTORY == 1)
  ),
  PROP_SMOKING_POSITIVE = c(
    mean(reference_oracle$SMOKING_HISTORY == 1),
    mean(reduced_oracle$SMOKING_HISTORY == 1)
  ),
  N_LIVER_METS_POSITIVE = c(
    sum(reference_oracle$LIVER_METS == 1),
    sum(reduced_oracle$LIVER_METS == 1)
  ),
  PROP_LIVER_METS_POSITIVE = c(
    mean(reference_oracle$LIVER_METS == 1),
    mean(reduced_oracle$LIVER_METS == 1)
  ),
  SD_ETA_CL_COV = c(sd(reference_eta_cl_cov), sd(reduced_eta_cl_cov)),
  SD_ETA_CL_TOTAL = c(sd(reference_oracle$ETA_CL), sd(reduced_oracle$ETA_CL)),
  COR_ETA_CL_COV_TOTAL = c(
    cor(reference_eta_cl_cov, reference_oracle$ETA_CL),
    cor(reduced_eta_cl_cov, reduced_oracle$ETA_CL)
  ),
  KNOWN_FUNCTION_R2 = c(
    known_function_r2(reference_oracle$ETA_CL, reference_eta_cl_cov),
    known_function_r2(reduced_oracle$ETA_CL, reduced_eta_cl_cov)
  ),
  SD_ETA_VC = c(sd(reference_oracle$ETA_VC), sd(reduced_oracle$ETA_VC))
)

stratum_distribution <- selection_frame |>
  mutate(SELECTED_N50 = ID %in% selected_ids) |>
  group_by(STRATUM) |>
  summarise(
    N_REFERENCE = n(),
    N_REDUCED_N50 = sum(SELECTED_N50),
    PROPORTION_REFERENCE = N_REFERENCE / nrow(reference_oracle),
    PROPORTION_REDUCED_N50 = N_REDUCED_N50 / TARGET_N,
    .groups = "drop"
  ) |>
  arrange(STRATUM)

selected_subjects <- reference_oracle |>
  filter(ID %in% selected_ids) |>
  transmute(
    ID,
    SEX,
    SMOKING_HISTORY,
    LIVER_METS,
    ETA_CL,
    ETA_VC
  ) |>
  arrange(ID)

scenario_spec <- tibble(
  SCENARIO = "Reduced_N50",
  N_REFERENCE = nrow(reference_oracle),
  N_SUBJECTS = TARGET_N,
  PAIRED_WITH = "Reference",
  SELECTION_SEED = SELECTION_SEED,
  STRATIFICATION_VARIABLES = "SMOKING_HISTORY;LIVER_METS;SEX",
  OUTCOME_USED_FOR_SELECTION = FALSE,
  CONTINUOUS_COVARIATES_CHANGED = FALSE,
  BINARY_COVARIATE_VALUES_CHANGED = FALSE,
  TRUE_COVARIATE_EFFECTS_CHANGED = FALSE,
  ETA_VALUES_CHANGED_FOR_SELECTED_SUBJECTS = FALSE,
  IIV_CHANGED_FOR_SELECTED_SUBJECTS = FALSE,
  CONSTRUCTION = (
    "Deterministic largest-remainder stratified sample of 50 Reference subjects"
  )
)

write_csv(
  reduced_truth,
  file.path(reduced_dir, "reduced_n50_subject_truth.csv")
)
write_csv(
  reduced_oracle,
  file.path(reduced_dir, "reduced_n50_sgnn_input_oracle.csv")
)
write_csv(
  reduced_manifest,
  file.path(reduced_dir, "reduced_n50_truth_manifest.csv")
)
write_csv(
  scenario_comparison,
  file.path(reduced_dir, "reduced_n50_reference_comparison.csv")
)
write_csv(
  stratum_distribution,
  file.path(reduced_dir, "reduced_n50_stratum_distribution.csv")
)
write_csv(
  selected_subjects,
  file.path(reduced_dir, "reduced_n50_selected_subjects.csv")
)
write_csv(
  scenario_spec,
  file.path(reduced_dir, "reduced_n50_scenario_spec.csv")
)

cat("\nREDUCED-N50 ORACLE COHORT CREATED\n")
cat("================================\n")
cat("Validation root:", validation_root, "\n")
cat("Selected subjects:", nrow(reduced_oracle), "\n")
cat("Selection seed:", SELECTION_SEED, "\n")
cat("Smoking positive:", sum(reduced_oracle$SMOKING_HISTORY == 1), "\n")
cat("Liver-mets positive:", sum(reduced_oracle$LIVER_METS == 1), "\n")
cat("Output directory:", reduced_dir, "\n\n")

print(scenario_comparison)
cat("\nStratum distribution:\n")
print(stratum_distribution)
