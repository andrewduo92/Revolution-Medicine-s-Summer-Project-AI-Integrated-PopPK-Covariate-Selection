# Generic interface for Stage-06 covariate sensitivity analysis.
# The existing Oral 06C workflow can be wrapped behind this interface.

new_sensitivity_adapter <- function(name, compare_fits, theta_precision,
                                    iiv_review, shrinkage_review,
                                    classify_candidate) {
  fns <- list(
    compare_fits = compare_fits,
    theta_precision = theta_precision,
    iiv_review = iiv_review,
    shrinkage_review = shrinkage_review,
    classify_candidate = classify_candidate
  )
  if (!all(vapply(fns, is.function, logical(1)))) {
    stop("All sensitivity adapter components must be functions.")
  }
  structure(c(list(name = name), fns), class = "sensitivity_adapter")
}

validate_sensitivity_adapter <- function(adapter) {
  if (!inherits(adapter, "sensitivity_adapter")) stop("Object is not a sensitivity_adapter.")
  TRUE
}

# Expected classification values are intentionally aligned with the current
# sensitivity workflow:
#   SUPPORTED
#   BORDERLINE
#   NOT_SUPPORTED
