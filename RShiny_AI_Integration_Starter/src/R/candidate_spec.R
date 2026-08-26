# Converts Stage-05 candidates into a generic pharmacometric candidate specification.
# This file deliberately does not hard-code an oral 2CMT model.

read_stage06_candidates <- function(path) {
  if (!file.exists(path)) stop("Stage-06 candidate file not found: ", path)
  utils::read.csv(path, check.names = FALSE)
}

candidate_to_parameter <- function(target, eta_target_map) {
  if (!target %in% names(eta_target_map)) {
    stop("No PopPK parameter mapping configured for target: ", target)
  }
  unname(eta_target_map[[target]])
}

build_candidate_specifications <- function(candidate_table, eta_target_map,
                                           continuous_covariates = character(),
                                           categorical_covariates = character()) {
  if (nrow(candidate_table) == 0) return(candidate_table)

  candidate_table$PARAMETER <- vapply(
    candidate_table$TARGET,
    candidate_to_parameter,
    FUN.VALUE = character(1),
    eta_target_map = eta_target_map
  )

  candidate_table$FORM_HINT <- vapply(seq_len(nrow(candidate_table)), function(i) {
    row <- candidate_table[i, , drop = FALSE]
    type <- toupper(ifelse(is.na(row$FEATURE_TYPE), "MAIN", row$FEATURE_TYPE))
    if (type == "INTERACTION") return("INTERACTION")
    if (row$FEATURE %in% categorical_covariates) return("BINARY_OR_CATEGORICAL")
    if (row$FEATURE %in% continuous_covariates) return("POWER_OR_LOG_LINEAR")
    "SCIENTIFIC_REVIEW"
  }, character(1))

  candidate_table
}
