`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

slugify_project_name <- function(x) {
  x <- trimws(x)
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  if (!nzchar(x)) x <- "project"
  x
}

create_project_dirs <- function(app_root, project_name) {
  slug <- slugify_project_name(project_name)
  project_root <- file.path(app_root, "projects", slug)
  dirs <- c(
    project_root,
    file.path(project_root, "input"),
    file.path(project_root, "config"),
    file.path(project_root, "results"),
    file.path(project_root, "logs"),
    file.path(project_root, "reports")
  )
  invisible(lapply(dirs, dir.create, recursive = TRUE, showWarnings = FALSE))
  normalizePath(project_root, winslash = "/", mustWork = TRUE)
}

save_uploaded_dataset <- function(upload, project_root) {
  stopifnot(!is.null(upload$datapath))
  ext <- tolower(tools::file_ext(upload$name))
  if (ext != "csv") stop("Current version accepts CSV files only.")
  dest <- file.path(project_root, "input", "original_dataset.csv")
  ok <- file.copy(upload$datapath, dest, overwrite = TRUE)
  if (!ok) stop("Could not copy uploaded dataset into the project directory.")
  normalizePath(dest, winslash = "/", mustWork = TRUE)
}

copy_dataset_file <- function(src, project_root) {
  if (!file.exists(src)) stop("Dataset file does not exist: ", src)
  dest <- file.path(project_root, "input", "original_dataset.csv")
  if (!file.copy(src, dest, overwrite = TRUE)) {
    stop("Could not copy dataset into the project directory.")
  }
  normalizePath(dest, winslash = "/", mustWork = TRUE)
}

build_project_config <- function(project_root, dataset_file, scenario,
                                 id_column, time_column, dv_column,
                                 amt_column = "", evid_column = "",
                                 cmt_column = "", mdv_column = "",
                                 study_column = "", usubjid_column = "",
                                 day_column = "", datetime_column = "",
                                 occasion_column = "",
                                 data_source = "upload") {
  required <- c(id_column, time_column, dv_column)
  if (any(!nzchar(required))) stop("ID, TIME, and DV mappings are required.")

  list(
    project = list(
      name = basename(project_root),
      root = normalizePath(project_root, winslash = "/", mustWork = TRUE),
      created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
    ),
    dataset_source = data_source,
    scenario = scenario,
    input = list(dataset_file = dataset_file),
    mapping = list(
      study_id = study_column,
      usubjid = usubjid_column,
      id = id_column,
      time = time_column,
      day = day_column,
      datetime = datetime_column,
      dv = dv_column,
      amt = amt_column,
      evid = evid_column,
      cmt = cmt_column,
      mdv = mdv_column,
      occasion = occasion_column
    ),
    validation = list(
      current_stage = "01_Inspect_Dataset",
      future_stages = c(
        "02_Data_Checkout",
        "03_Model_Setup",
        "04_Base_Structural_Model",
        "05_IIV_RUV",
        "06_Parameter_Evaluation",
        "07_GOF",
        "08_ETA_Shrinkage",
        "09_VPC",
        "10_Bootstrap",
        "11_SCM_Covariate_Analysis",
        "12_Model_Qualification"
      )
    )
  )
}

write_project_config <- function(config, project_root) {
  path <- file.path(project_root, "config", "project.yml")
  yaml::write_yaml(config, path)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}
