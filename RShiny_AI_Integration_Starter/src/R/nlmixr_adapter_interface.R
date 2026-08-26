# Interface between Arm 2 consensus and Arm 1 nlmixr2 model qualification.
# Route/model-specific implementations should satisfy this contract.

new_nlmixr_adapter <- function(name, build_model, fit_model, qualify_model) {
  stopifnot(is.function(build_model), is.function(fit_model), is.function(qualify_model))
  structure(
    list(
      name = name,
      build_model = build_model,
      fit_model = fit_model,
      qualify_model = qualify_model
    ),
    class = "nlmixr_adapter"
  )
}

validate_nlmixr_adapter <- function(adapter) {
  if (!inherits(adapter, "nlmixr_adapter")) stop("Object is not an nlmixr_adapter.")
  required <- c("build_model", "fit_model", "qualify_model")
  missing <- required[!vapply(adapter[required], is.function, logical(1))]
  if (length(missing)) stop("Adapter is missing callable components: ", paste(missing, collapse = ", "))
  TRUE
}

# Example usage:
# oral_2cmt_adapter <- new_nlmixr_adapter(
#   "oral_2cmt",
#   build_model = function(base_model, candidate_spec, project_config) { ... },
#   fit_model = function(model, pk_data, control) nlmixr2::nlmixr2(model, pk_data, est="focei", control=control),
#   qualify_model = function(fit, qualified_fit, project_config) { ... }
# )
