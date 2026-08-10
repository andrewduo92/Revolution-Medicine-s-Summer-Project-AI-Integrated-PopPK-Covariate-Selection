# Create the paired linearly dependent oracle cohort for SGNN validation.
#
# This script reuses the completed Reference subjects, covariates, and oracle
# ETA targets. It adds one exactly dependent candidate feature:
#
#   DEPENDENT_GROUP = SMOKING_HISTORY + LIVER_METS
#
# Therefore the three-column block
#   {SMOKING_HISTORY, LIVER_METS, DEPENDENT_GROUP}
# has matrix rank 2 rather than 3.
#
# Run from Cohort_Covariate_Oral_SGNN_Validation with:
#   Rscript 04_Create_Linearly_Dependent_Oracle_Cohort.R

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
scenario_dir <- file.path(validation_root, "Linearly_Dependent")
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
  "SMOKING_HISTORY",
  "LIVER_METS",
  "ETA_CL",
  "ETA_VC",
  "ETA_SOURCE"
)
missing_oracle_columns <- setdiff(
  required_oracle_columns,
  names(reference_oracle)
)
if (length(missing_oracle_columns) > 0L) {
  stop(
    "Reference oracle input is missing columns: ",
    paste(missing_oracle_columns, collapse = ", ")
  )
}

stopifnot(
  nrow(reference_oracle) == 100L,
  !anyDuplicated(reference_oracle$ID),
  setequal(reference_oracle$ID, reference_truth$ID)
)

linearly_dependent_oracle <- reference_oracle |>
  mutate(
    DEPENDENT_GROUP = SMOKING_HISTORY + LIVER_METS,
    ETA_SOURCE = "ORACLE_TRUE_TOTAL_ETA_LINEARLY_DEPENDENT"
  ) |>
  relocate(DEPENDENT_GROUP, .after = LIVER_METS)

# Exact algebraic dependency check.
dependency_residual <- (
  linearly_dependent_oracle$DEPENDENT_GROUP
  - linearly_dependent_oracle$SMOKING_HISTORY
  - linearly_dependent_oracle$LIVER_METS
)

dependency_matrix <- as.matrix(
  linearly_dependent_oracle |>
    select(
      SMOKING_HISTORY,
      LIVER_METS,
      DEPENDENT_GROUP
    )
)

dependency_rank <- qr(dependency_matrix)$rank

stopifnot(
  max(abs(dependency_residual)) == 0,
  dependency_rank == 2L,
  all(linearly_dependent_oracle$DEPENDENT_GROUP %in% c(0, 1, 2)),
  isTRUE(all.equal(
    linearly_dependent_oracle$ETA_CL,
    reference_oracle$ETA_CL,
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    linearly_dependent_oracle$ETA_VC,
    reference_oracle$ETA_VC,
    tolerance = 1e-12
  ))
)

linearly_dependent_truth <- reference_truth |>
  left_join(
    linearly_dependent_oracle |>
      select(ID, DEPENDENT_GROUP),
    by = "ID"
  ) |>
  mutate(SCENARIO = "Linearly_Dependent") |>
  relocate(SCENARIO, DEPENDENT_GROUP, .after = ID)

# Preserve the Reference causal truth. DEPENDENT_GROUP was not used to generate
# ETA_CL; it is an exact proxy created from two causal binary covariates.
proxy_manifest <- tibble(
  TARGET = c("ETA_CL", "ETA_VC"),
  COVARIATE = "DEPENDENT_GROUP",
  IS_TRUE_EFFECT = FALSE,
  FUNCTIONAL_FORM = "Exact linear combination",
  TRUE_EFFECT_DESCRIPTION = c(
    "Not independently simulated; equals SMOKING_HISTORY + LIVER_METS",
    "No simulated Vc effect; equals SMOKING_HISTORY + LIVER_METS"
  ),
  EXPECTED_VALIDATION_ROLE = c(
    "Dependent proxy evaluated with group-aware identifiability scoring",
    "Negative-control target feature"
  )
)

linearly_dependent_manifest <- bind_rows(
  reference_manifest,
  proxy_manifest
) |>
  mutate(
    SCENARIO = "Linearly_Dependent",
    IS_DERIVED_DEPENDENT = COVARIATE == "DEPENDENT_GROUP",
    DEPENDENCE_GROUP = if_else(
      COVARIATE %in% c(
        "SMOKING_HISTORY",
        "LIVER_METS",
        "DEPENDENT_GROUP"
      ),
      "SMOKING_LIVER_LINEAR_GROUP",
      NA_character_
    ),
    PRIMARY_SCORING_ROLE = case_when(
      TARGET == "ETA_CL" & COVARIATE %in% c("WT", "CRCL") ~
        "Mandatory unique signal feature",
      TARGET == "ETA_CL" & COVARIATE %in% c(
        "SMOKING_HISTORY",
        "LIVER_METS",
        "DEPENDENT_GROUP"
      ) ~ "Member of rank-2 dependent signal group",
      TARGET == "ETA_VC" ~ "Negative-control feature",
      TRUE ~ "Ordinary null feature"
    )
  )

# Any two members of this three-feature group span the same two-dimensional
# column space as SMOKING_HISTORY and LIVER_METS. Selecting all three is a
# redundant but signal-complete representation.
equivalence_manifest <- tibble(
  TARGET = "ETA_CL",
  GROUP_NAME = "SMOKING_LIVER_LINEAR_GROUP",
  GROUP_MEMBERS = paste(
    c("SMOKING_HISTORY", "LIVER_METS", "DEPENDENT_GROUP"),
    collapse = ";"
  ),
  MATRIX_RANK = dependency_rank,
  MINIMUM_SELECTED_FOR_SPAN_RECOVERY = 2L,
  MANDATORY_OUTSIDE_GROUP = "WT;CRCL",
  ACCEPTABLE_REPRESENTATION = paste0(
    "WT and CRCL plus any two members of the dependent group; ",
    "all three group members is redundant but acceptable"
  ),
  EXACT_CAUSAL_SUPPORT_IDENTIFIABLE = FALSE
)


dependency_check <- tibble(
  SCENARIO = "Linearly_Dependent",
  N_SUBJECTS = nrow(linearly_dependent_oracle),
  DEPENDENCE_FORMULA = (
    "DEPENDENT_GROUP = SMOKING_HISTORY + LIVER_METS"
  ),
  MATRIX_RANK_THREE_COLUMNS = dependency_rank,
  EXPECTED_MATRIX_RANK = 2L,
  MAX_ABSOLUTE_DEPENDENCY_RESIDUAL = max(abs(dependency_residual)),
  ETA_CL_IDENTICAL_TO_REFERENCE = isTRUE(all.equal(
    linearly_dependent_oracle$ETA_CL,
    reference_oracle$ETA_CL,
    tolerance = 1e-12
  )),
  ETA_VC_IDENTICAL_TO_REFERENCE = isTRUE(all.equal(
    linearly_dependent_oracle$ETA_VC,
    reference_oracle$ETA_VC,
    tolerance = 1e-12
  ))
)

dependent_group_distribution <- (
  linearly_dependent_oracle |>
    count(
      SMOKING_HISTORY,
      LIVER_METS,
      DEPENDENT_GROUP,
      name = "N_SUBJECTS"
    ) |>
    arrange(
      SMOKING_HISTORY,
      LIVER_METS
    )
)

scenario_spec <- tibble(
  SCENARIO = "Linearly_Dependent",
  N_SUBJECTS = nrow(linearly_dependent_oracle),
  PAIRED_WITH = "Reference",
  NEW_FEATURE = "DEPENDENT_GROUP",
  NEW_FEATURE_FORMULA = (
    "SMOKING_HISTORY + LIVER_METS"
  ),
  ORIGINAL_COVARIATES_CHANGED = FALSE,
  ETA_CL_CHANGED = FALSE,
  ETA_VC_CHANGED = FALSE,
  TRUE_COVARIATE_EFFECTS_CHANGED = FALSE,
  FROZEN_SGNN_RULE_TO_BE_CHANGED = FALSE,
  PRIMARY_EVALUATION = (
    "Group-aware span recovery because exact support is not identifiable"
  )
)

write_csv(
  linearly_dependent_truth,
  file.path(
    scenario_dir,
    "linearly_dependent_subject_truth.csv"
  )
)
write_csv(
  linearly_dependent_oracle,
  file.path(
    scenario_dir,
    "linearly_dependent_sgnn_input_oracle.csv"
  )
)
write_csv(
  linearly_dependent_manifest,
  file.path(
    scenario_dir,
    "linearly_dependent_truth_manifest.csv"
  )
)
write_csv(
  equivalence_manifest,
  file.path(
    scenario_dir,
    "linearly_dependent_equivalence_manifest.csv"
  )
)
write_csv(
  dependency_check,
  file.path(
    scenario_dir,
    "linearly_dependent_dependency_check.csv"
  )
)
write_csv(
  dependent_group_distribution,
  file.path(
    scenario_dir,
    "linearly_dependent_group_distribution.csv"
  )
)
write_csv(
  scenario_spec,
  file.path(
    scenario_dir,
    "linearly_dependent_scenario_spec.csv"
  )
)

expected_files <- c(
  "linearly_dependent_subject_truth.csv",
  "linearly_dependent_sgnn_input_oracle.csv",
  "linearly_dependent_truth_manifest.csv",
  "linearly_dependent_equivalence_manifest.csv",
  "linearly_dependent_dependency_check.csv",
  "linearly_dependent_group_distribution.csv",
  "linearly_dependent_scenario_spec.csv"
)

output_check <- tibble(
  FILE = expected_files,
  EXISTS = file.exists(file.path(scenario_dir, expected_files)),
  PATH = file.path(scenario_dir, expected_files)
)
stopifnot(all(output_check$EXISTS))

cat("\nLINEARLY DEPENDENT ORACLE COHORT CREATED\n")
cat(strrep("=", 55), "\n", sep = "")
cat("Validation root:", validation_root, "\n")
cat("Scenario directory:", scenario_dir, "\n")
cat("Dependency formula: DEPENDENT_GROUP = SMOKING_HISTORY + LIVER_METS\n")
cat("Observed matrix rank:", dependency_rank, "(expected 2)\n")
cat("Maximum dependency residual:", max(abs(dependency_residual)), "\n\n")

print(dependency_check)
cat("\nDependent-group distribution:\n")
print(dependent_group_distribution)
cat("\nOutput files:\n")
print(output_check)
