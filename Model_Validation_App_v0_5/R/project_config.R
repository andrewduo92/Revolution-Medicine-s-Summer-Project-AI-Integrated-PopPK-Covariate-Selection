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

  if (!file.exists(src)) {
    stop(
      "Dataset file does not exist: ",
      src
    )
  }

  dest <- file.path(
    project_root,
    "input",
    "original_dataset.csv"
  )

  src_norm <- normalizePath(
    src,
    winslash = "/",
    mustWork = TRUE
  )

  dest_dir_norm <- normalizePath(
    dirname(dest),
    winslash = "/",
    mustWork = TRUE
  )

  dest_norm <- file.path(
    dest_dir_norm,
    basename(dest)
  )

  # When an existing project is reopened, the active source
  # may already be the project's own original_dataset.csv.
  # In that case there is nothing to copy.
  if (identical(src_norm, dest_norm)) {
    return(src_norm)
  }

  ok <- file.copy(
    src_norm,
    dest_norm,
    overwrite = TRUE
  )

  if (!isTRUE(ok)) {
    stop(
      "Could not copy dataset into the project directory."
    )
  }

  normalizePath(
    dest_norm,
    winslash = "/",
    mustWork = TRUE
  )
}

build_project_config <- function(project_root, dataset_file, scenario,
                                 id_column, time_column, dv_column,
                                 amt_column = "", evid_column = "",
                                 cmt_column = "", mdv_column = "",
                                 study_column = "", site_column = "",
                                 subjid_column = "", usubjid_column = "",
                                 armcd_column = "", arm_column = "",
                                 day_column = "", nomtime_column = "",
                                 tad_column = "", doseseq_column = "",
                                 datetime_column = "", occasion_column = "",
                                 route_column = "", dose_level_column = "",
                                 source_column = "",
                                 continuous_covariates = character(0),
                                 categorical_covariates = character(0),
                                 excluded_columns = character(0),
                                 unassigned_columns = character(0),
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
      site_id = site_column,
      subjid = subjid_column,
      usubjid = usubjid_column,
      armcd = armcd_column,
      arm = arm_column,
      id = id_column,
      day = day_column,
      nominal_time = nomtime_column,
      time = time_column,
      tad = tad_column,
      dose_sequence = doseseq_column,
      datetime = datetime_column,
      dv = dv_column,
      amt = amt_column,
      evid = evid_column,
      cmt = cmt_column,
      mdv = mdv_column,
      occasion = occasion_column,
      route = route_column,
      dose_level = dose_level_column,
      source = source_column
    ),
    covariates = list(
      continuous = as.list(continuous_covariates),
      categorical = as.list(categorical_covariates),
      excluded = as.list(excluded_columns),
      unassigned = as.list(unassigned_columns)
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
