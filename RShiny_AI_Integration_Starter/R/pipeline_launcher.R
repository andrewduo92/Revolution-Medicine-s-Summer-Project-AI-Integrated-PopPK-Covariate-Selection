get_python_executable <- function() {
  env_python <- Sys.getenv("AI_PYTHON", unset = "")
  if (nzchar(env_python)) return(env_python)
  py <- Sys.which("python3")
  if (!nzchar(py)) py <- Sys.which("python")
  if (!nzchar(py)) stop("Python not found. Set AI_PYTHON to the desired interpreter.")
  unname(py)
}

new_pipeline_process <- function(app_root, config_path, stages = c("xgboost", "shap", "sgnn", "consensus")) {
  python <- get_python_executable()
  script <- file.path(app_root, "src", "python", "pipeline.py")
  args <- c(script, "--config", config_path, "--stages", paste(stages, collapse = ","))

  processx::process$new(
    command = python,
    args = args,
    wd = app_root,
    stdout = "|",
    stderr = "|",
    cleanup = TRUE,
    supervise = TRUE
  )
}

read_process_output <- function(proc) {
  if (is.null(proc)) return("")
  paste(proc$read_all_output_lines(), collapse = "\n")
}
