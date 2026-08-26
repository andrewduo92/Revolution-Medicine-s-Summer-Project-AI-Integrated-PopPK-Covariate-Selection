# AI-Assisted PopPK Platform v0.6
# Use a headless matplotlib backend for server-side Python jobs.
Sys.setenv(
  MPLBACKEND = "Agg"
)

args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
if (length(file_arg)) {
  script <- normalizePath(sub("^--file=", "", file_arg[[1]]), winslash = "/", mustWork = TRUE)
  app_dir <- dirname(script)
} else {
  app_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}
shiny::runApp(app_dir, host = "0.0.0.0", port = 3838)
