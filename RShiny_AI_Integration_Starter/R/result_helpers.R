read_result_csv <- function(project_root, relative_path) {
  path <- file.path(project_root, "results", relative_path)
  if (!file.exists(path)) return(NULL)
  utils::read.csv(path, check.names = FALSE)
}

result_exists <- function(project_root, relative_path) {
  file.exists(file.path(project_root, "results", relative_path))
}
