slugify_project_name <- function(x) {
  x <- trimws(x)
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  if (!nzchar(x)) x <- "project"
  x
}

read_csv_header <- function(path) {
  names(utils::read.csv(path, nrows = 1, check.names = FALSE))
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

  invisible(
    lapply(
      dirs,
      dir.create,
      recursive = TRUE,
      showWarnings = FALSE
    )
  )

  project_root
}

save_uploaded_subject_file <- function(upload, project_root) {
  stopifnot(!is.null(upload$datapath))

  ext <- tools::file_ext(upload$name)

  if (tolower(ext) != "csv") {
    stop(
      "Starter implementation currently accepts CSV subject-level AI datasets."
    )
  }

  dest <- file.path(
    project_root,
    "input",
    "subject_level_ai_dataset.csv"
  )

  ok <- file.copy(
    upload$datapath,
    dest,
    overwrite = TRUE
  )

  if (!ok) {
    stop(
      "Could not copy uploaded dataset into project directory."
    )
  }

  normalizePath(
    dest,
    winslash = "/",
    mustWork = TRUE
  )
}

build_project_config <- function(
    project_root,
    subject_file,
    id_column,
    targets,
    continuous,
    categorical,
    sgnn_run_mode = "full",
    sgnn_device = "cpu",
    sgnn_python = "/opt/python/3.12/bin/python",
    sgnn_min_cell_count = 2,
    eta_target_map = NULL) {

  if (length(targets) < 1) {
    stop("Select at least one ETA target.")
  }

  if (length(c(continuous, categorical)) < 1) {
    stop("Select at least one covariate.")
  }

  overlap <- intersect(
    continuous,
    categorical
  )

  if (length(overlap)) {
    stop(
      "Covariates cannot be both continuous and categorical: ",
      paste(overlap, collapse = ", ")
    )
  }

  if (
    id_column %in%
      c(targets, continuous, categorical)
  ) {
    stop(
      "ID column cannot also be a target or covariate."
    )
  }

  if (
    !sgnn_run_mode %in%
      c("full", "smoke")
  ) {
    stop(
      "SGNN run mode must be 'full' or 'smoke'."
    )
  }

  if (
    !sgnn_device %in%
      c("cpu", "cuda")
  ) {
    stop(
      "SGNN device must be 'cpu' or 'cuda'."
    )
  }

  if (is.null(eta_target_map)) {
    eta_target_map <- stats::setNames(
      sub("^ETA_", "", targets),
      targets
    )
  }

  permuted_null_source <- ""

  if ("WT" %in% continuous) {
    permuted_null_source <- "WT"
  } else if (length(continuous) > 0) {
    permuted_null_source <- continuous[[1]]
  }

  list(
    project = list(
      name = basename(project_root),
      root = normalizePath(
        project_root,
        winslash = "/",
        mustWork = TRUE
      )
    ),

    input = list(
      subject_level_file = subject_file,
      id_column = id_column
    ),

    ai = list(
      targets = unname(targets),
      continuous_covariates = unname(continuous),
      categorical_covariates = unname(categorical),
      excluded_columns = list()
    ),

    xgboost = list(
      random_seed = 20260704,
      n_splits = 5,
      n_repeats = 10
    ),

    shap = list(
      random_seed = 20260704,
      n_splits = 5,
      n_repeats = 10
    ),

    sgnn = list(
      version = "3.0.1",
      run_mode = sgnn_run_mode,
      device = sgnn_device,
      python_executable = sgnn_python,

      base_seed = 20260704,
      null_seed = 20260704,

      min_interaction_cell_count =
        as.integer(sgnn_min_cell_count),

      interaction_covariates =
        unname(categorical),

      permuted_null_source =
        permuted_null_source,

      population_stratify_by =
        list()
    ),

    consensus = list(
      weights = list(
        xgb_permutation_top5 = 1.0,
        xgb_gain_top5 = 1.0,
        shap_stable = 1.5,
        sgnn_robust = 1.5
      ),

      strong_score_min = 4.0,
      moderate_score_min = 2.5,
      min_methods_main = 2
    ),

    poppk = list(
      eta_target_map =
        as.list(eta_target_map)
    )
  )
}

write_project_config <- function(
    config,
    project_root) {

  path <- file.path(
    project_root,
    "config",
    "project.yml"
  )

  yaml::write_yaml(
    config,
    path
  )

  normalizePath(
    path,
    winslash = "/",
    mustWork = TRUE
  )
}
