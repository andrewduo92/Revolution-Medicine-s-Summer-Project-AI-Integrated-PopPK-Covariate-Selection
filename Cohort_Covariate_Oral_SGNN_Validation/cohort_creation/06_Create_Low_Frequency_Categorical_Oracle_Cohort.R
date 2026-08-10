# Create the paired low-frequency categorical oracle cohort for SGNN validation.
#
# This script reuses the completed Reference subjects, continuous covariates,
# non-target binary/ordinal covariates, and oracle IIV realizations. It changes
# only the prevalence of the two true categorical CL covariates:
#
#   SMOKING_HISTORY: exactly 5 positive subjects (5%)
#   LIVER_METS:      exactly 5 positive subjects (5%)
#
# The positive subject sets are selected independently of the ETA values with a
# fixed seed and are intentionally disjoint. The CL oracle target is then
# recomputed using the unchanged effect sizes and unchanged Reference CL IIV.
# ETA_VC remains unchanged as the negative-control target.
#
# Run from Cohort_Covariate_Oral_SGNN_Validation with:
#   Rscript 06_Create_Low_Frequency_Categorical_Oracle_Cohort.R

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
      file.path(
        start,
        "AI-integrated-PopPK-model",
        "Cohort_Covariate_Oral_SGNN_Validation"
      ),
      file.path(
        path.expand("~"),
        "AI-integrated-PopPK-model",
        "Cohort_Covariate_Oral_SGNN_Validation"
      )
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
    reference_file <- file.path(
      candidate,
      "Reference",
      "reference_sgnn_input_oracle.csv"
    )
    if (file.exists(reference_file)) return(candidate)
  }

  stop(
    "Could not locate Cohort_Covariate_Oral_SGNN_Validation. ",
    "Run this script from the project or set the working directory there."
  )
}

validation_root <- find_validation_root()
reference_dir <- file.path(validation_root, "Reference")
scenario_dir <- file.path(
  validation_root,
  "Low_Frequency_Categorical"
)
dir.create(scenario_dir, recursive = TRUE, showWarnings = FALSE)

reference_oracle_path <- file.path(
  reference_dir,
  "reference_sgnn_input_oracle.csv"
)
reference_truth_path <- file.path(
  reference_dir,
  "reference_subject_truth.csv"
)
reference_manifest_path <- file.path(
  reference_dir,
  "reference_truth_manifest.csv"
)

required_input_files <- c(
  reference_oracle_path,
  reference_truth_path,
  reference_manifest_path
)

if (!all(file.exists(required_input_files))) {
  missing_files <- required_input_files[!file.exists(required_input_files)]
  stop(
    "Missing required Reference files:\n",
    paste(missing_files, collapse = "\n")
  )
}

reference_oracle <- read_csv(
  reference_oracle_path,
  show_col_types = FALSE
)
reference_truth <- read_csv(
  reference_truth_path,
  show_col_types = FALSE
)
reference_manifest <- read_csv(
  reference_manifest_path,
  show_col_types = FALSE
)

required_oracle_columns <- c(
  "ID",
  "WT",
  "CRCL",
  "SMOKING_HISTORY",
  "LIVER_METS",
  "ETA_CL",
  "ETA_VC",
  "ETA_SOURCE"
)
required_truth_columns <- c(
  "ID",
  "ETA_CL_COV_TRUE",
  "ETA_CL_IIV_TRUE",
  "ETA_CL_TOTAL_TRUE",
  "CL_TYP_TRUE",
  "CL_INDIVIDUAL_TRUE",
  "ETA_VC_TOTAL_TRUE"
)

missing_oracle_columns <- setdiff(
  required_oracle_columns,
  names(reference_oracle)
)
missing_truth_columns <- setdiff(
  required_truth_columns,
  names(reference_truth)
)

if (length(missing_oracle_columns) > 0L) {
  stop(
    "Reference oracle input is missing columns: ",
    paste(missing_oracle_columns, collapse = ", ")
  )
}
if (length(missing_truth_columns) > 0L) {
  stop(
    "Reference truth is missing columns: ",
    paste(missing_truth_columns, collapse = ", ")
  )
}

stopifnot(
  nrow(reference_oracle) == 100L,
  nrow(reference_truth) == 100L,
  !anyDuplicated(reference_oracle$ID),
  !anyDuplicated(reference_truth$ID),
  setequal(reference_oracle$ID, reference_truth$ID),
  all(reference_oracle$WT > 0),
  all(reference_oracle$CRCL > 0)
)

# Fixed independent assignment. The ten selected IDs are sampled without
# replacement, then split into two disjoint sets of five.
assignment_seed <- 20260805L
n_positive_each <- 5L
set.seed(assignment_seed)
selected_ids <- sample(
  sort(reference_oracle$ID),
  size = 2L * n_positive_each,
  replace = FALSE
)
smoking_positive_ids <- sort(selected_ids[seq_len(n_positive_each)])
liver_positive_ids <- sort(
  selected_ids[(n_positive_each + 1L):(2L * n_positive_each)]
)

assignment <- reference_oracle |>
  transmute(
    ID,
    WT_ORACLE = WT,
    CRCL_ORACLE = CRCL,
    REFERENCE_SMOKING_HISTORY = SMOKING_HISTORY,
    REFERENCE_LIVER_METS = LIVER_METS,
    SMOKING_HISTORY = as.integer(ID %in% smoking_positive_ids),
    LIVER_METS = as.integer(ID %in% liver_positive_ids),
    ETA_CL_COV_LOW_FREQUENCY = (
      0.75 * log(WT_ORACLE / 70.0)
      + 0.50 * log(CRCL_ORACLE / 90.0)
      + log(1.20) * SMOKING_HISTORY
      + log(1.30) * LIVER_METS
    )
  )

stopifnot(
  sum(assignment$SMOKING_HISTORY) == n_positive_each,
  sum(assignment$LIVER_METS) == n_positive_each,
  sum(
    assignment$SMOKING_HISTORY == 1L &
      assignment$LIVER_METS == 1L
  ) == 0L
)

# Recompute the systematic CL component using unchanged Reference effect sizes.
# Remove any overlapping descriptive columns first so the join has stable names.
low_frequency_truth <- reference_truth |>
  select(-any_of(c(
    "WT_ORACLE",
    "CRCL_ORACLE",
    "REFERENCE_SMOKING_HISTORY",
    "REFERENCE_LIVER_METS",
    "SMOKING_HISTORY",
    "LIVER_METS",
    "ETA_CL_COV_LOW_FREQUENCY"
  ))) |>
  left_join(assignment, by = "ID") |>
  mutate(
    SCENARIO = "Low_Frequency_Categorical",
    ETA_CL_COV_REFERENCE = ETA_CL_COV_TRUE,
    ETA_CL_TOTAL_REFERENCE = ETA_CL_TOTAL_TRUE,
    CL_TYP_REFERENCE = CL_TYP_TRUE,
    CL_INDIVIDUAL_REFERENCE = CL_INDIVIDUAL_TRUE,
    ETA_CL_COV_TRUE = ETA_CL_COV_LOW_FREQUENCY,
    ETA_CL_TOTAL_TRUE = ETA_CL_COV_TRUE + ETA_CL_IIV_TRUE,
    CL_TYP_TRUE = 5 * exp(ETA_CL_COV_TRUE),
    CL_INDIVIDUAL_TRUE = CL_TYP_TRUE * exp(ETA_CL_IIV_TRUE)
  ) |>
  relocate(
    SCENARIO,
    REFERENCE_SMOKING_HISTORY,
    REFERENCE_LIVER_METS,
    SMOKING_HISTORY,
    LIVER_METS,
    .after = ID
  )

# Protect the intended paired design.
stopifnot(
  isTRUE(all.equal(
    low_frequency_truth$ETA_CL_TOTAL_TRUE,
    low_frequency_truth$ETA_CL_COV_TRUE
      + low_frequency_truth$ETA_CL_IIV_TRUE,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    low_frequency_truth$ETA_CL_IIV_TRUE,
    reference_truth$ETA_CL_IIV_TRUE,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    low_frequency_truth$ETA_VC_TOTAL_TRUE,
    reference_truth$ETA_VC_TOTAL_TRUE,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    low_frequency_truth$ETA_CL_IIV_TRUE,
    log(
      low_frequency_truth$CL_INDIVIDUAL_TRUE
        / low_frequency_truth$CL_TYP_TRUE
    ),
    tolerance = 1e-12
  ))
)

eta_cl_map <- setNames(
  low_frequency_truth$ETA_CL_TOTAL_TRUE,
  low_frequency_truth$ID
)

low_frequency_oracle <- reference_oracle |>
  mutate(
    SMOKING_HISTORY = as.integer(ID %in% smoking_positive_ids),
    LIVER_METS = as.integer(ID %in% liver_positive_ids),
    ETA_CL = unname(eta_cl_map[as.character(ID)]),
    ETA_SOURCE = "ORACLE_TRUE_TOTAL_ETA_LOW_FREQUENCY_CATEGORICAL"
  ) |>
  select(all_of(names(reference_oracle)))

unchanged_oracle_columns <- setdiff(
  names(reference_oracle),
  c(
    "SMOKING_HISTORY",
    "LIVER_METS",
    "ETA_CL",
    "ETA_SOURCE"
  )
)

stopifnot(
  nrow(low_frequency_oracle) == 100L,
  !anyDuplicated(low_frequency_oracle$ID),
  !anyNA(low_frequency_oracle),
  sum(low_frequency_oracle$SMOKING_HISTORY) == 5L,
  sum(low_frequency_oracle$LIVER_METS) == 5L,
  sum(
    low_frequency_oracle$SMOKING_HISTORY == 1L &
      low_frequency_oracle$LIVER_METS == 1L
  ) == 0L,
  isTRUE(all.equal(
    low_frequency_oracle[unchanged_oracle_columns],
    reference_oracle[unchanged_oracle_columns],
    tolerance = 1e-12,
    check.attributes = FALSE
  )),
  isTRUE(all.equal(
    low_frequency_oracle$ETA_CL,
    low_frequency_truth$ETA_CL_TOTAL_TRUE,
    tolerance = 1e-12
  ))
)

# Preserve the same causal truth while documenting the low prevalence.
low_frequency_manifest <- reference_manifest |>
  mutate(
    SCENARIO = "Low_Frequency_Categorical",
    SCENARIO_PREVALENCE = case_when(
      COVARIATE == "SMOKING_HISTORY" ~ 0.05,
      COVARIATE == "LIVER_METS" ~ 0.05,
      TRUE ~ NA_real_
    ),
    SCENARIO_N_POSITIVE = case_when(
      COVARIATE == "SMOKING_HISTORY" ~ 5L,
      COVARIATE == "LIVER_METS" ~ 5L,
      TRUE ~ NA_integer_
    ),
    SCENARIO_NOTE = case_when(
      COVARIATE == "SMOKING_HISTORY" ~
        "True CL effect retained at 1.20 multiplier; exactly 5 positive subjects.",
      COVARIATE == "LIVER_METS" ~
        "True CL effect retained at 1.30 multiplier; exactly 5 positive subjects.",
      TRUE ~
        "Reference relationship retained; only the two true binary CL prevalences changed."
    )
  )

known_function_r2 <- function(observed, known_signal) {
  1 - sum((observed - known_signal)^2) /
    sum((observed - mean(observed))^2)
}

scenario_comparison <- tibble(
  SCENARIO = c("Reference", "Low_Frequency_Categorical"),
  N_SUBJECTS = c(nrow(reference_oracle), nrow(low_frequency_oracle)),
  N_SMOKING_POSITIVE = c(
    sum(reference_oracle$SMOKING_HISTORY),
    sum(low_frequency_oracle$SMOKING_HISTORY)
  ),
  PREVALENCE_SMOKING = c(
    mean(reference_oracle$SMOKING_HISTORY),
    mean(low_frequency_oracle$SMOKING_HISTORY)
  ),
  N_LIVER_METS_POSITIVE = c(
    sum(reference_oracle$LIVER_METS),
    sum(low_frequency_oracle$LIVER_METS)
  ),
  PREVALENCE_LIVER_METS = c(
    mean(reference_oracle$LIVER_METS),
    mean(low_frequency_oracle$LIVER_METS)
  ),
  N_BOTH_POSITIVE = c(
    sum(
      reference_oracle$SMOKING_HISTORY == 1L &
        reference_oracle$LIVER_METS == 1L
    ),
    sum(
      low_frequency_oracle$SMOKING_HISTORY == 1L &
        low_frequency_oracle$LIVER_METS == 1L
    )
  ),
  SD_ETA_CL_COV = c(
    sd(reference_truth$ETA_CL_COV_TRUE),
    sd(low_frequency_truth$ETA_CL_COV_TRUE)
  ),
  SD_ETA_CL_IIV = c(
    sd(reference_truth$ETA_CL_IIV_TRUE),
    sd(low_frequency_truth$ETA_CL_IIV_TRUE)
  ),
  SD_ETA_CL_TOTAL = c(
    sd(reference_truth$ETA_CL_TOTAL_TRUE),
    sd(low_frequency_truth$ETA_CL_TOTAL_TRUE)
  ),
  COR_ETA_CL_COV_TOTAL = c(
    cor(reference_truth$ETA_CL_COV_TRUE, reference_truth$ETA_CL_TOTAL_TRUE),
    cor(low_frequency_truth$ETA_CL_COV_TRUE, low_frequency_truth$ETA_CL_TOTAL_TRUE)
  ),
  KNOWN_FUNCTION_R2 = c(
    known_function_r2(
      reference_truth$ETA_CL_TOTAL_TRUE,
      reference_truth$ETA_CL_COV_TRUE
    ),
    known_function_r2(
      low_frequency_truth$ETA_CL_TOTAL_TRUE,
      low_frequency_truth$ETA_CL_COV_TRUE
    )
  )
)

category_distribution <- low_frequency_oracle |>
  count(
    SMOKING_HISTORY,
    LIVER_METS,
    name = "N_SUBJECTS"
  ) |>
  mutate(PROPORTION = N_SUBJECTS / sum(N_SUBJECTS)) |>
  arrange(desc(N_SUBJECTS), SMOKING_HISTORY, LIVER_METS)

positive_subjects <- bind_rows(
  tibble(
    COVARIATE = "SMOKING_HISTORY",
    ID = smoking_positive_ids
  ),
  tibble(
    COVARIATE = "LIVER_METS",
    ID = liver_positive_ids
  )
) |>
  arrange(COVARIATE, ID)

scenario_spec <- tibble(
  SCENARIO = "Low_Frequency_Categorical",
  N_SUBJECTS = nrow(low_frequency_oracle),
  PAIRED_WITH = "Reference",
  ASSIGNMENT_SEED = assignment_seed,
  N_POSITIVE_SMOKING_HISTORY = n_positive_each,
  N_POSITIVE_LIVER_METS = n_positive_each,
  PREVALENCE_EACH = n_positive_each / nrow(low_frequency_oracle),
  POSITIVE_SETS_DISJOINT = TRUE,
  SMOKING_POSITIVE_IDS = paste(smoking_positive_ids, collapse = ";"),
  LIVER_METS_POSITIVE_IDS = paste(liver_positive_ids, collapse = ";"),
  CONTINUOUS_COVARIATES_CHANGED = FALSE,
  OTHER_CATEGORICAL_COVARIATES_CHANGED = FALSE,
  ETA_CL_IIV_CHANGED = FALSE,
  ETA_VC_CHANGED = FALSE,
  TRUE_EFFECT_SIZES_CHANGED = FALSE,
  CONSTRUCTION = paste0(
    "Exactly five disjoint positives for each true binary CL covariate; ",
    "ETA_CL recomputed with original effect sizes and unchanged CL IIV."
  )
)

write_csv(
  low_frequency_truth,
  file.path(
    scenario_dir,
    "low_frequency_subject_truth.csv"
  )
)
write_csv(
  low_frequency_oracle,
  file.path(
    scenario_dir,
    "low_frequency_sgnn_input_oracle.csv"
  )
)
write_csv(
  low_frequency_manifest,
  file.path(
    scenario_dir,
    "low_frequency_truth_manifest.csv"
  )
)
write_csv(
  scenario_comparison,
  file.path(
    scenario_dir,
    "low_frequency_reference_comparison.csv"
  )
)
write_csv(
  category_distribution,
  file.path(
    scenario_dir,
    "low_frequency_category_distribution.csv"
  )
)
write_csv(
  positive_subjects,
  file.path(
    scenario_dir,
    "low_frequency_positive_subjects.csv"
  )
)
write_csv(
  scenario_spec,
  file.path(
    scenario_dir,
    "low_frequency_scenario_spec.csv"
  )
)

expected_files <- c(
  "low_frequency_subject_truth.csv",
  "low_frequency_sgnn_input_oracle.csv",
  "low_frequency_truth_manifest.csv",
  "low_frequency_reference_comparison.csv",
  "low_frequency_category_distribution.csv",
  "low_frequency_positive_subjects.csv",
  "low_frequency_scenario_spec.csv"
)

output_check <- tibble(
  FILE = expected_files,
  EXISTS = file.exists(file.path(scenario_dir, expected_files)),
  PATH = file.path(scenario_dir, expected_files)
)
stopifnot(all(output_check$EXISTS))

cat("\nLOW-FREQUENCY CATEGORICAL ORACLE COHORT CREATED\n")
cat(strrep("=", 58), "\n", sep = "")
cat("Validation root:", validation_root, "\n")
cat("Scenario directory:", scenario_dir, "\n")
cat("Assignment seed:", assignment_seed, "\n")
cat("Smoking positives:", paste(smoking_positive_ids, collapse = ", "), "\n")
cat("Liver-mets positives:", paste(liver_positive_ids, collapse = ", "), "\n")
cat("Overlap count: 0\n")
cat("\nReference comparison:\n")
print(scenario_comparison)
cat("\nLow-frequency category distribution:\n")
print(category_distribution)
cat("\nOutput files:\n")
print(output_check)
