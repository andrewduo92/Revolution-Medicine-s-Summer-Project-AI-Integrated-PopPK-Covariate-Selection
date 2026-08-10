# Create the paired nonlinear XOR oracle cohort for SGNN validation.
#
# This script reuses the completed Reference subjects, continuous covariates,
# non-target covariates, and oracle IIV realizations. It replaces the additive
# SMOKING_HISTORY and LIVER_METS effects with a balanced XOR-only CL effect:
#
#   XOR_STATUS = 1 when exactly one of SMOKING_HISTORY or LIVER_METS is 1
#   XOR_STATUS = 0 when both are 0 or both are 1
#
# Exactly 25 subjects are assigned to each binary combination. The SGNN input
# contains only SMOKING_HISTORY and LIVER_METS; XOR_STATUS is not supplied as a
# candidate feature. WT and CRCL retain their Reference effects, CL IIV and Vc
# IIV are unchanged, and ETA_VC remains the negative-control target.
#
# Run from Cohort_Covariate_Oral_SGNN_Validation with:
#   Rscript 08_Create_Nonlinear_XOR_Oracle_Cohort.R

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
scenario_dir <- file.path(validation_root, "Nonlinear_XOR")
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

# Fixed balanced assignment independent of the target values. The shuffled IDs
# are divided into four groups of 25: 00, 01, 10, and 11.
assignment_seed <- 20260806L
n_per_cell <- 25L
set.seed(assignment_seed)
shuffled_ids <- sample(
  sort(reference_oracle$ID),
  size = nrow(reference_oracle),
  replace = FALSE
)

cell_template <- tibble(
  ID = shuffled_ids,
  XOR_CELL = rep(c("00", "01", "10", "11"), each = n_per_cell),
  SMOKING_HISTORY = rep(c(0L, 0L, 1L, 1L), each = n_per_cell),
  LIVER_METS = rep(c(0L, 1L, 0L, 1L), each = n_per_cell)
) |>
  mutate(
    XOR_STATUS = as.integer(SMOKING_HISTORY != LIVER_METS)
  )

assignment <- reference_oracle |>
  transmute(
    ID,
    WT_ORACLE = WT,
    CRCL_ORACLE = CRCL,
    REFERENCE_SMOKING_HISTORY = SMOKING_HISTORY,
    REFERENCE_LIVER_METS = LIVER_METS
  ) |>
  left_join(cell_template, by = "ID") |>
  mutate(
    ETA_CL_CONTINUOUS_TRUE = (
      0.75 * log(WT_ORACLE / 70.0)
      + 0.50 * log(CRCL_ORACLE / 90.0)
    ),
    ETA_CL_XOR_TRUE = log(1.30) * XOR_STATUS,
    ETA_CL_COV_XOR = ETA_CL_CONTINUOUS_TRUE + ETA_CL_XOR_TRUE
  )

cell_check <- assignment |>
  count(
    SMOKING_HISTORY,
    LIVER_METS,
    XOR_STATUS,
    name = "N_SUBJECTS"
  ) |>
  arrange(SMOKING_HISTORY, LIVER_METS)

stopifnot(
  nrow(cell_check) == 4L,
  all(cell_check$N_SUBJECTS == n_per_cell),
  sum(assignment$XOR_STATUS) == 50L,
  mean(assignment$XOR_STATUS[assignment$SMOKING_HISTORY == 0L]) == 0.5,
  mean(assignment$XOR_STATUS[assignment$SMOKING_HISTORY == 1L]) == 0.5,
  mean(assignment$XOR_STATUS[assignment$LIVER_METS == 0L]) == 0.5,
  mean(assignment$XOR_STATUS[assignment$LIVER_METS == 1L]) == 0.5
)

# Recompute the systematic CL component while preserving the Reference IIV.
nonlinear_xor_truth <- reference_truth |>
  select(-any_of(c(
    "WT_ORACLE",
    "CRCL_ORACLE",
    "REFERENCE_SMOKING_HISTORY",
    "REFERENCE_LIVER_METS",
    "XOR_CELL",
    "SMOKING_HISTORY",
    "LIVER_METS",
    "XOR_STATUS",
    "ETA_CL_CONTINUOUS_TRUE",
    "ETA_CL_XOR_TRUE",
    "ETA_CL_COV_XOR"
  ))) |>
  left_join(assignment, by = "ID") |>
  mutate(
    SCENARIO = "Nonlinear_XOR",
    ETA_CL_COV_REFERENCE = ETA_CL_COV_TRUE,
    ETA_CL_TOTAL_REFERENCE = ETA_CL_TOTAL_TRUE,
    CL_TYP_REFERENCE = CL_TYP_TRUE,
    CL_INDIVIDUAL_REFERENCE = CL_INDIVIDUAL_TRUE,
    ETA_CL_COV_TRUE = ETA_CL_COV_XOR,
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
    XOR_STATUS,
    XOR_CELL,
    .after = ID
  )

stopifnot(
  isTRUE(all.equal(
    nonlinear_xor_truth$ETA_CL_TOTAL_TRUE,
    nonlinear_xor_truth$ETA_CL_COV_TRUE
      + nonlinear_xor_truth$ETA_CL_IIV_TRUE,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    nonlinear_xor_truth$ETA_CL_IIV_TRUE,
    reference_truth$ETA_CL_IIV_TRUE,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    nonlinear_xor_truth$ETA_VC_TOTAL_TRUE,
    reference_truth$ETA_VC_TOTAL_TRUE,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    nonlinear_xor_truth$ETA_CL_IIV_TRUE,
    log(
      nonlinear_xor_truth$CL_INDIVIDUAL_TRUE
        / nonlinear_xor_truth$CL_TYP_TRUE
    ),
    tolerance = 1e-12
  ))
)

eta_cl_map <- setNames(
  nonlinear_xor_truth$ETA_CL_TOTAL_TRUE,
  nonlinear_xor_truth$ID
)
smoking_map <- setNames(
  nonlinear_xor_truth$SMOKING_HISTORY,
  nonlinear_xor_truth$ID
)
liver_map <- setNames(
  nonlinear_xor_truth$LIVER_METS,
  nonlinear_xor_truth$ID
)

# XOR_STATUS is deliberately omitted from the SGNN input. The model must retain
# both original binary variables to represent the joint relationship.
nonlinear_xor_oracle <- reference_oracle |>
  mutate(
    SMOKING_HISTORY = unname(smoking_map[as.character(ID)]),
    LIVER_METS = unname(liver_map[as.character(ID)]),
    ETA_CL = unname(eta_cl_map[as.character(ID)]),
    ETA_SOURCE = "ORACLE_TRUE_TOTAL_ETA_NONLINEAR_XOR"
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
  nrow(nonlinear_xor_oracle) == 100L,
  !anyDuplicated(nonlinear_xor_oracle$ID),
  !anyNA(nonlinear_xor_oracle),
  isTRUE(all.equal(
    nonlinear_xor_oracle[unchanged_oracle_columns],
    reference_oracle[unchanged_oracle_columns],
    tolerance = 1e-12,
    check.attributes = FALSE
  )),
  isTRUE(all.equal(
    nonlinear_xor_oracle$ETA_CL,
    nonlinear_xor_truth$ETA_CL_TOTAL_TRUE,
    tolerance = 1e-12
  ))
)

# Update the truth manifest: SMOKING_HISTORY and LIVER_METS remain true features,
# but only through the joint XOR relationship; neither has a standalone main effect.
nonlinear_xor_manifest <- reference_manifest |>
  mutate(
    SCENARIO = "Nonlinear_XOR",
    IS_TRUE_EFFECT = case_when(
      TARGET == "ETA_CL" & COVARIATE %in% c(
        "WT",
        "CRCL",
        "SMOKING_HISTORY",
        "LIVER_METS"
      ) ~ TRUE,
      TARGET == "ETA_CL" ~ FALSE,
      TARGET == "ETA_VC" ~ FALSE,
      TRUE ~ IS_TRUE_EFFECT
    ),
    FUNCTIONAL_FORM = case_when(
      TARGET == "ETA_CL" & COVARIATE == "WT" ~ "Power",
      TARGET == "ETA_CL" & COVARIATE == "CRCL" ~ "Power",
      TARGET == "ETA_CL" & COVARIATE %in% c(
        "SMOKING_HISTORY",
        "LIVER_METS"
      ) ~ "Joint XOR interaction",
      TRUE ~ "None"
    ),
    TRUE_EFFECT_DESCRIPTION = case_when(
      TARGET == "ETA_CL" & COVARIATE == "WT" ~ "(WT / 70)^0.75",
      TARGET == "ETA_CL" & COVARIATE == "CRCL" ~ "(CRCL / 90)^0.50",
      TARGET == "ETA_CL" & COVARIATE %in% c(
        "SMOKING_HISTORY",
        "LIVER_METS"
      ) ~ paste0(
        "Joint 1.30 CL multiplier when exactly one of ",
        "SMOKING_HISTORY and LIVER_METS equals 1; no standalone main effect"
      ),
      TRUE ~ "No simulated effect"
    ),
    EXPECTED_VALIDATION_ROLE = case_when(
      TARGET == "ETA_CL" & COVARIATE %in% c("WT", "CRCL") ~
        "Known positive continuous feature",
      TARGET == "ETA_CL" & COVARIATE %in% c(
        "SMOKING_HISTORY",
        "LIVER_METS"
      ) ~ "Known nonlinear joint-effect feature",
      TARGET == "ETA_CL" ~ "Known negative feature",
      TARGET == "ETA_VC" ~ "Negative-control target feature",
      TRUE ~ EXPECTED_VALIDATION_ROLE
    )
  )

known_function_r2 <- function(observed, known_signal) {
  1 - sum((observed - known_signal)^2) /
    sum((observed - mean(observed))^2)
}

scenario_comparison <- tibble(
  SCENARIO = c("Reference", "Nonlinear_XOR"),
  N_SUBJECTS = c(nrow(reference_oracle), nrow(nonlinear_xor_oracle)),
  N_SMOKING_POSITIVE = c(
    sum(reference_oracle$SMOKING_HISTORY),
    sum(nonlinear_xor_oracle$SMOKING_HISTORY)
  ),
  N_LIVER_METS_POSITIVE = c(
    sum(reference_oracle$LIVER_METS),
    sum(nonlinear_xor_oracle$LIVER_METS)
  ),
  N_BOTH_POSITIVE = c(
    sum(
      reference_oracle$SMOKING_HISTORY == 1L &
        reference_oracle$LIVER_METS == 1L
    ),
    sum(
      nonlinear_xor_oracle$SMOKING_HISTORY == 1L &
        nonlinear_xor_oracle$LIVER_METS == 1L
    )
  ),
  N_XOR_POSITIVE = c(
    sum(reference_oracle$SMOKING_HISTORY != reference_oracle$LIVER_METS),
    sum(
      nonlinear_xor_oracle$SMOKING_HISTORY !=
        nonlinear_xor_oracle$LIVER_METS
    )
  ),
  SD_ETA_CL_COV = c(
    sd(reference_truth$ETA_CL_COV_TRUE),
    sd(nonlinear_xor_truth$ETA_CL_COV_TRUE)
  ),
  SD_ETA_CL_IIV = c(
    sd(reference_truth$ETA_CL_IIV_TRUE),
    sd(nonlinear_xor_truth$ETA_CL_IIV_TRUE)
  ),
  SD_ETA_CL_TOTAL = c(
    sd(reference_truth$ETA_CL_TOTAL_TRUE),
    sd(nonlinear_xor_truth$ETA_CL_TOTAL_TRUE)
  ),
  COR_ETA_CL_COV_TOTAL = c(
    cor(reference_truth$ETA_CL_COV_TRUE, reference_truth$ETA_CL_TOTAL_TRUE),
    cor(
      nonlinear_xor_truth$ETA_CL_COV_TRUE,
      nonlinear_xor_truth$ETA_CL_TOTAL_TRUE
    )
  ),
  KNOWN_FUNCTION_R2 = c(
    known_function_r2(
      reference_truth$ETA_CL_TOTAL_TRUE,
      reference_truth$ETA_CL_COV_TRUE
    ),
    known_function_r2(
      nonlinear_xor_truth$ETA_CL_TOTAL_TRUE,
      nonlinear_xor_truth$ETA_CL_COV_TRUE
    )
  )
)

xor_cell_distribution <- nonlinear_xor_truth |>
  group_by(
    SMOKING_HISTORY,
    LIVER_METS,
    XOR_STATUS,
    XOR_CELL
  ) |>
  summarise(
    N_SUBJECTS = n(),
    PROPORTION = n() / nrow(nonlinear_xor_truth),
    MEAN_ETA_CL_XOR_TRUE = mean(ETA_CL_XOR_TRUE),
    MEAN_ETA_CL_TOTAL_TRUE = mean(ETA_CL_TOTAL_TRUE),
    .groups = "drop"
  ) |>
  arrange(SMOKING_HISTORY, LIVER_METS)

xor_marginal_check <- tibble(
  CHECK = c(
    "E[XOR|SMOKING=0]",
    "E[XOR|SMOKING=1]",
    "Difference by SMOKING",
    "E[XOR|LIVER=0]",
    "E[XOR|LIVER=1]",
    "Difference by LIVER",
    "Cor(SMOKING, XOR component)",
    "Cor(LIVER, XOR component)",
    "Cor(SMOKING, total ETA_CL)",
    "Cor(LIVER, total ETA_CL)"
  ),
  VALUE = c(
    mean(assignment$XOR_STATUS[assignment$SMOKING_HISTORY == 0L]),
    mean(assignment$XOR_STATUS[assignment$SMOKING_HISTORY == 1L]),
    mean(assignment$XOR_STATUS[assignment$SMOKING_HISTORY == 1L]) -
      mean(assignment$XOR_STATUS[assignment$SMOKING_HISTORY == 0L]),
    mean(assignment$XOR_STATUS[assignment$LIVER_METS == 0L]),
    mean(assignment$XOR_STATUS[assignment$LIVER_METS == 1L]),
    mean(assignment$XOR_STATUS[assignment$LIVER_METS == 1L]) -
      mean(assignment$XOR_STATUS[assignment$LIVER_METS == 0L]),
    cor(assignment$SMOKING_HISTORY, assignment$ETA_CL_XOR_TRUE),
    cor(assignment$LIVER_METS, assignment$ETA_CL_XOR_TRUE),
    cor(
      nonlinear_xor_truth$SMOKING_HISTORY,
      nonlinear_xor_truth$ETA_CL_TOTAL_TRUE
    ),
    cor(
      nonlinear_xor_truth$LIVER_METS,
      nonlinear_xor_truth$ETA_CL_TOTAL_TRUE
    )
  )
)

assignment_output <- nonlinear_xor_truth |>
  select(
    ID,
    SMOKING_HISTORY,
    LIVER_METS,
    XOR_STATUS,
    XOR_CELL,
    ETA_CL_CONTINUOUS_TRUE,
    ETA_CL_XOR_TRUE,
    ETA_CL_IIV_TRUE,
    ETA_CL_TOTAL_TRUE
  ) |>
  arrange(XOR_CELL, ID)

scenario_spec <- tibble(
  SCENARIO = "Nonlinear_XOR",
  N_SUBJECTS = nrow(nonlinear_xor_oracle),
  PAIRED_WITH = "Reference",
  ASSIGNMENT_SEED = assignment_seed,
  N_PER_BINARY_CELL = n_per_cell,
  N_XOR_POSITIVE = sum(assignment$XOR_STATUS),
  XOR_EFFECT_MULTIPLIER = 1.30,
  XOR_LOG_EFFECT = log(1.30),
  XOR_STATUS_INCLUDED_AS_SGNN_FEATURE = FALSE,
  CONTINUOUS_COVARIATES_CHANGED = FALSE,
  OTHER_CATEGORICAL_COVARIATES_CHANGED = FALSE,
  ETA_CL_IIV_CHANGED = FALSE,
  ETA_VC_CHANGED = FALSE,
  CONSTRUCTION = paste0(
    "Balanced 25/25/25/25 SMOKING_HISTORY x LIVER_METS cells; ",
    "1.30 CL multiplier only when exactly one binary covariate is positive; ",
    "WT and CRCL effects and all IIV retained from Reference."
  )
)

write_csv(
  nonlinear_xor_truth,
  file.path(scenario_dir, "nonlinear_xor_subject_truth.csv")
)
write_csv(
  nonlinear_xor_oracle,
  file.path(scenario_dir, "nonlinear_xor_sgnn_input_oracle.csv")
)
write_csv(
  nonlinear_xor_manifest,
  file.path(scenario_dir, "nonlinear_xor_truth_manifest.csv")
)
write_csv(
  scenario_comparison,
  file.path(scenario_dir, "nonlinear_xor_reference_comparison.csv")
)
write_csv(
  xor_cell_distribution,
  file.path(scenario_dir, "nonlinear_xor_cell_distribution.csv")
)
write_csv(
  xor_marginal_check,
  file.path(scenario_dir, "nonlinear_xor_marginal_check.csv")
)
write_csv(
  assignment_output,
  file.path(scenario_dir, "nonlinear_xor_assignment.csv")
)
write_csv(
  scenario_spec,
  file.path(scenario_dir, "nonlinear_xor_scenario_spec.csv")
)

expected_files <- c(
  "nonlinear_xor_subject_truth.csv",
  "nonlinear_xor_sgnn_input_oracle.csv",
  "nonlinear_xor_truth_manifest.csv",
  "nonlinear_xor_reference_comparison.csv",
  "nonlinear_xor_cell_distribution.csv",
  "nonlinear_xor_marginal_check.csv",
  "nonlinear_xor_assignment.csv",
  "nonlinear_xor_scenario_spec.csv"
)

output_check <- tibble(
  FILE = expected_files,
  EXISTS = file.exists(file.path(scenario_dir, expected_files)),
  PATH = file.path(scenario_dir, expected_files)
)
stopifnot(all(output_check$EXISTS))

cat("\nNONLINEAR XOR ORACLE COHORT CREATED\n")
cat(strrep("=", 48), "\n", sep = "")
cat("Validation root:", validation_root, "\n")
cat("Scenario directory:", scenario_dir, "\n")
cat("Assignment seed:", assignment_seed, "\n")
cat("Subjects per binary cell:", n_per_cell, "\n")
cat("XOR-positive subjects:", sum(assignment$XOR_STATUS), "\n")
cat("XOR feature supplied to SGNN: FALSE\n")
cat("\nBalanced XOR cell distribution:\n")
print(xor_cell_distribution)
cat("\nMarginal XOR checks:\n")
print(xor_marginal_check)
cat("\nReference comparison:\n")
print(scenario_comparison)
cat("\nOutput files:\n")
print(output_check)
