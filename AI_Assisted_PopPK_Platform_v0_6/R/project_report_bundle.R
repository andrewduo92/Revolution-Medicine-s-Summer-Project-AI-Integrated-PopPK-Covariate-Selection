# ============================================================
# PROJECT REPORT BUNDLE
#
# Builds an accumulated, downloadable ZIP report from the
# currently saved project artifacts.
#
# Historical validation directories are never modified.
# Only project outputs under:
#
#   projects/<project>/
#
# are collected.
# ============================================================


.prb_or <- function(x, y) {
  if (
    is.null(x) ||
    length(x) == 0 ||
    is.na(x[1]) ||
    !nzchar(as.character(x[1]))
  ) {
    return(y)
  }

  x
}


.prb_slug <- function(x) {

  x <- trimws(
    .prb_or(
      x,
      "project"
    )
  )

  x <- gsub(
    "[^A-Za-z0-9_-]+",
    "_",
    x
  )

  x <- gsub(
    "_+",
    "_",
    x
  )

  gsub(
    "^_|_$",
    "",
    x
  )
}


.prb_latest_dir <- function(path) {

  if (!dir.exists(path)) {
    return(NULL)
  }

  x <- list.dirs(
    path,
    recursive = FALSE,
    full.names = TRUE
  )

  if (!length(x)) {
    return(NULL)
  }

  info <- file.info(x)

  x[
    order(
      info$mtime,
      decreasing = TRUE
    )
  ][1]
}


.prb_latest_matching_dir <- function(
    path,
    pattern = "^run_") {

  if (!dir.exists(path)) {
    return(NULL)
  }

  x <- list.dirs(
    path,
    recursive = FALSE,
    full.names = TRUE
  )

  x <- x[
    grepl(
      pattern,
      basename(x)
    )
  ]

  if (!length(x)) {
    return(NULL)
  }

  info <- file.info(x)

  x[
    order(
      info$mtime,
      decreasing = TRUE
    )
  ][1]
}


.prb_copy_tree <- function(
    source,
    destination) {

  if (
    is.null(source) ||
    !file.exists(source)
  ) {
    return(FALSE)
  }

  dir.create(
    dirname(destination),
    recursive = TRUE,
    showWarnings = FALSE
  )


  if (dir.exists(source)) {

    dir.create(
      destination,
      recursive = TRUE,
      showWarnings = FALSE
    )

    files <- list.files(
      source,
      recursive = TRUE,
      full.names = TRUE,
      all.files = TRUE,
      no.. = TRUE
    )

    if (!length(files)) {
      return(TRUE)
    }

    for (f in files) {

      rel <- substring(
        f,
        nchar(source) + 2
      )

      target <- file.path(
        destination,
        rel
      )

      if (dir.exists(f)) {

        dir.create(
          target,
          recursive = TRUE,
          showWarnings = FALSE
        )

      } else {

        dir.create(
          dirname(target),
          recursive = TRUE,
          showWarnings = FALSE
        )

        file.copy(
          f,
          target,
          overwrite = TRUE
        )
      }
    }

    return(TRUE)
  }


  file.copy(
    source,
    destination,
    overwrite = TRUE
  )
}


.prb_manifest <- function(root) {

  files <- list.files(
    root,
    recursive = TRUE,
    full.names = TRUE,
    all.files = TRUE,
    no.. = TRUE
  )

  files <- files[
    file.info(files)$isdir %in% FALSE
  ]

  if (!length(files)) {

    return(
      data.frame(
        file = character(),
        size_bytes = numeric(),
        modified = character(),
        stringsAsFactors = FALSE
      )
    )
  }


  info <- file.info(files)


  data.frame(

    file = substring(
      files,
      nchar(root) + 2
    ),

    size_bytes = info$size,

    modified = format(
      info$mtime,
      "%Y-%m-%d %H:%M:%S"
    ),

    stringsAsFactors = FALSE
  )
}


.prb_stage_status <- function(path) {

  if (
    is.null(path) ||
    !dir.exists(path)
  ) {
    return("NOT AVAILABLE")
  }

  "AVAILABLE"
}


.prb_read_stage02_selected <- function(run_dir) {

  if (
    is.null(run_dir)
  ) {
    return(NULL)
  }

  path <- file.path(
    run_dir,
    "Tables",
    "stage02_selected_model.csv"
  )

  if (!file.exists(path)) {
    return(NULL)
  }


  tryCatch(
    utils::read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    error = function(e) NULL
  )
}


.prb_read_stage01_metrics <- function(run_dir) {

  if (
    is.null(run_dir)
  ) {
    return(NULL)
  }

  candidates <- c(
    file.path(
      run_dir,
      "Tables",
      "stage01_fit_metrics.csv"
    ),
    file.path(
      run_dir,
      "stage01_fit_metrics.csv"
    )
  )


  path <- candidates[
    file.exists(
      candidates
    )
  ]


  if (!length(path)) {
    return(NULL)
  }


  tryCatch(
    utils::read.csv(
      path[1],
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    error = function(e) NULL
  )
}


.prb_write_readme <- function(
    file,
    project_name,
    project_root,
    model_setup_dir,
    stage01_dir,
    stage02_dir,
    stage03_dir,
    stage04_dir,
    stage05_dir,
    stage06_dir,
    stage07_dir,
    stage08_dir) {

  stage01_metrics <-
    .prb_read_stage01_metrics(
      stage01_dir
    )


  stage02_selected <-
    .prb_read_stage02_selected(
      stage02_dir
    )


  stage01_summary <- "Not available."

  if (
    !is.null(stage01_metrics) &&
    nrow(stage01_metrics)
  ) {

    stage01_summary <- paste(
      paste0(
        stage01_metrics[[1]],
        " = ",
        signif(
          stage01_metrics[[2]],
          6
        )
      ),
      collapse = "; "
    )
  }


  stage02_summary <- "Not available."

  if (
    !is.null(stage02_selected) &&
    nrow(stage02_selected)
  ) {

    row <- stage02_selected[1, ]

    bits <- character()


    if (
      "candidate_id" %in%
      names(row)
    ) {

      bits <- c(
        bits,
        paste0(
          "Selected candidate: ",
          row$candidate_id
        )
      )
    }


    if (
      "iiv_structure" %in%
      names(row)
    ) {

      bits <- c(
        bits,
        paste0(
          "IIV: ",
          row$iiv_structure
        )
      )
    }


    if (
      "residual_error" %in%
      names(row)
    ) {

      bits <- c(
        bits,
        paste0(
          "RUV: ",
          row$residual_error
        )
      )
    }


    if (
      "BIC" %in%
      names(row)
    ) {

      bits <- c(
        bits,
        paste0(
          "BIC: ",
          signif(
            row$BIC,
            6
          )
        )
      )
    }


    stage02_summary <- paste(
      bits,
      collapse = "; "
    )
  }


  lines <- c(

    paste0(
      "# PopPK Project Report — ",
      project_name
    ),

    "",

    paste0(
      "**Generated:** ",
      format(
        Sys.time(),
        "%Y-%m-%d %H:%M:%S %Z"
      )
    ),

    "",

    "## Purpose",

    "",

    paste(
      "This ZIP is an accumulated project report generated",
      "from the saved outputs of the AI-assisted PopPK application."
    ),

    "",

    paste(
      "The archive contains project configuration, model setup,",
      "completed classical PopPK stages, supporting tables,",
      "model specifications, selected fits, and provenance files."
    ),

    "",

    "Historical validation source directories are not modified.",

    "",

    "## Workflow",

    "",

    "1. Project / Cohort",
    "2. Classical PopPK",
    "3. AI Integration",
    "4. Comparison / Reporting",

    "",

    "## Current Project Status",

    "",

    paste0(
      "- Model Setup: ",
      .prb_stage_status(
        model_setup_dir
      )
    ),

    paste0(
      "- Classical Stage 01 — Base Model: ",
      .prb_stage_status(
        stage01_dir
      )
    ),

    paste0(
      "- Classical Stage 02 — IIV / RUV / FOCEI: ",
      .prb_stage_status(
        stage02_dir
      )
    ),

    paste0(
      "- Classical Stage 03 — Parameter Uncertainty / Bootstrap: ",
      .prb_stage_status(
        stage03_dir
      )
    ),

    paste0(
      "- Classical Stage 04 — Model Diagnostics / GOF / VPC: ",
      .prb_stage_status(
        stage04_dir
      )
    ),

    paste0(
      "- Classical Stage 05 — ETA / Shrinkage: ",
      .prb_stage_status(
        stage05_dir
      )
    ),

    paste0(
      "- Classical Stage 06 — NPDE: ",
      .prb_stage_status(
        stage06_dir
      )
    ),

    paste0(
      "- Classical Stage 07 — SCM: ",
      .prb_stage_status(
        stage07_dir
      )
    ),

    paste0(
      "- Classical Stage 08 — Qualification / ETA Export: ",
      .prb_stage_status(
        stage08_dir
      )
    ),

    "",

    "## Classical Stage 01 Summary",

    "",

    stage01_summary,

    "",

    "## Classical Stage 02 Summary",

    "",

    stage02_summary,

    "",

    paste(
      "Stage 02 uses the lowest BIC among valid FOCEI",
      "candidate models as the production selection rule."
    ),

    "",

    "## Scientific Workflow Principle",

    "",

    paste(
      "ML finds patterns → Consensus prioritizes →",
      "nlmixr2 formally tests → Scientist decides."
    ),

    "",

    "## Reproducibility",

    "",

    paste(
      "See `project_manifest.csv` for the list of included files",
      "and `report_provenance.yml` for report-generation metadata."
    ),

    "",

    "## Project Source",

    "",

    paste0(
      "`",
      project_root,
      "`"
    )
  )


  writeLines(
    lines,
    file,
    useBytes = TRUE
  )
}


.prb_build_bundle <- function(
    app_root,
    project_name,
    destination_zip) {

  project_slug <-
    .prb_slug(
      project_name
    )


  project_root <- file.path(
    app_root,
    "projects",
    project_slug
  )


  if (!dir.exists(project_root)) {

    stop(
      paste(
        "Project directory does not exist:",
        project_root
      )
    )
  }


  staging <- tempfile(
    pattern = paste0(
      project_slug,
      "_report_"
    )
  )


  dir.create(
    staging,
    recursive = TRUE,
    showWarnings = FALSE
  )


  on.exit(
    unlink(
      staging,
      recursive = TRUE,
      force = TRUE
    ),
    add = TRUE
  )


  model_setup_root <- file.path(
    project_root,
    "model_setup"
  )


  model_setup_dir <-
    .prb_latest_dir(
      model_setup_root
    )


  stage01_root <- file.path(
    project_root,
    "classical_poppk",
    "01_Base_Model"
  )


  stage01_dir <-
    .prb_latest_matching_dir(
      stage01_root
    )


  stage02_root <- file.path(
    project_root,
    "classical_poppk",
    "02_IIV_RUV_FOCEI"
  )


  stage02_dir <-
    .prb_latest_matching_dir(
      stage02_root
    )


  stage03_root <- file.path(
    project_root,
    "classical_poppk",
    "03_Parameter_Uncertainty"
  )


  stage03_dir <-
    .prb_latest_matching_dir(
      stage03_root
    )


  stage04_root <- file.path(
    project_root,
    "classical_poppk",
    "04_Model_Diagnostics"
  )


  stage04_dir <-
    .prb_latest_matching_dir(
      stage04_root
    )


  stage05_root <- file.path(
    project_root,
    "classical_poppk",
    "05_ETA_Shrinkage"
  )


  stage05_dir <-
    .prb_latest_matching_dir(
      stage05_root
    )


  stage06_root <- file.path(
    project_root,
    "classical_poppk",
    "06_NPDE"
  )


  stage06_dir <-
    .prb_latest_matching_dir(
      stage06_root
    )


  stage07_root <- file.path(
    project_root,
    "classical_poppk",
    "07_SCM"
  )


  stage07_dir <-
    .prb_latest_matching_dir(
      stage07_root
    )


  stage08_root <- file.path(
    project_root,
    "classical_poppk",
    "08_Qualification_ETA_Export"
  )


  stage08_dir <-
    .prb_latest_matching_dir(
      stage08_root
    )


  # ----------------------------------------------------------
  # Project / Cohort
  # ----------------------------------------------------------

  cohort_destination <- file.path(
    staging,
    "01_Project_Cohort"
  )


  dir.create(
    cohort_destination,
    recursive = TRUE,
    showWarnings = FALSE
  )


  project_level_files <- list.files(
    project_root,
    full.names = TRUE,
    recursive = FALSE
  )


  project_level_files <- project_level_files[
    !basename(
      project_level_files
    ) %in%
    c(
      "classical_poppk",
      "model_setup"
    )
  ]


  for (f in project_level_files) {

    .prb_copy_tree(
      f,
      file.path(
        cohort_destination,
        basename(f)
      )
    )
  }


  if (!is.null(model_setup_dir)) {

    .prb_copy_tree(
      model_setup_dir,
      file.path(
        cohort_destination,
        "model_setup"
      )
    )
  }


  # ----------------------------------------------------------
  # Classical PopPK
  # ----------------------------------------------------------

  classical_destination <- file.path(
    staging,
    "02_Classical_PopPK"
  )


  dir.create(
    classical_destination,
    recursive = TRUE,
    showWarnings = FALSE
  )


  if (!is.null(stage01_dir)) {

    .prb_copy_tree(
      stage01_dir,
      file.path(
        classical_destination,
        "01_Base_Model"
      )
    )
  }


  if (!is.null(stage02_dir)) {

    .prb_copy_tree(
      stage02_dir,
      file.path(
        classical_destination,
        "02_IIV_RUV_FOCEI"
      )
    )
  }


  if (!is.null(stage03_dir)) {

    .prb_copy_tree(
      stage03_dir,
      file.path(
        classical_destination,
        "03_Parameter_Uncertainty"
      )
    )
  }


  if (!is.null(stage04_dir)) {

    .prb_copy_tree(
      stage04_dir,
      file.path(
        classical_destination,
        "04_Model_Diagnostics_GOF_VPC"
      )
    )
  }


  if (!is.null(stage05_dir)) {

    .prb_copy_tree(
      stage05_dir,
      file.path(
        classical_destination,
        "05_ETA_Shrinkage"
      )
    )
  }


  if (!is.null(stage06_dir)) {

    .prb_copy_tree(
      stage06_dir,
      file.path(
        classical_destination,
        "06_NPDE"
      )
    )
  }


  if (!is.null(stage07_dir)) {

    .prb_copy_tree(
      stage07_dir,
      file.path(
        classical_destination,
        "07_SCM"
      )
    )
  }


  if (!is.null(stage08_dir)) {

    .prb_copy_tree(
      stage08_dir,
      file.path(
        classical_destination,
        "08_Qualification_ETA_Export"
      )
    )
  }


  # Reserve future report sections.

  dir.create(
    file.path(
      staging,
      "03_AI_Integration"
    ),
    recursive = TRUE,
    showWarnings = FALSE
  )


  dir.create(
    file.path(
      staging,
      "04_Comparison_Reporting"
    ),
    recursive = TRUE,
    showWarnings = FALSE
  )


  # ----------------------------------------------------------
  # README / provenance
  # ----------------------------------------------------------

  .prb_write_readme(
    file = file.path(
      staging,
      "README.md"
    ),
    project_name = project_name,
    project_root = project_root,
    model_setup_dir = model_setup_dir,
    stage01_dir = stage01_dir,
    stage02_dir = stage02_dir,
    stage03_dir = stage03_dir,
    stage04_dir = stage04_dir,
    stage05_dir = stage05_dir,
    stage06_dir = stage06_dir,
    stage07_dir = stage07_dir,
    stage08_dir = stage08_dir
  )


  provenance <- list(

    project =
      project_name,

    project_slug =
      project_slug,

    generated =
      format(
        Sys.time(),
        "%Y-%m-%dT%H:%M:%S%z"
      ),

    application =
      "AI_Assisted_PopPK_Platform_v0_6",

    source_project_directory =
      normalizePath(
        project_root,
        winslash = "/",
        mustWork = TRUE
      ),

    bundle_policy =
      paste(
        "Latest saved Model Setup and latest completed",
        "run for each implemented analysis stage."
      )
  )


  yaml::write_yaml(
    provenance,
    file.path(
      staging,
      "report_provenance.yml"
    )
  )


  manifest <-
    .prb_manifest(
      staging
    )


  utils::write.csv(
    manifest,
    file.path(
      staging,
      "project_manifest.csv"
    ),
    row.names = FALSE
  )


  # Rebuild manifest once so README/provenance/manifest itself
  # are all represented.

  manifest <-
    .prb_manifest(
      staging
    )


  utils::write.csv(
    manifest,
    file.path(
      staging,
      "project_manifest.csv"
    ),
    row.names = FALSE
  )


  destination_zip <-
    normalizePath(
      destination_zip,
      winslash = "/",
      mustWork = FALSE
    )


  old_wd <- getwd()

  on.exit(
    setwd(
      old_wd
    ),
    add = TRUE
  )


  setwd(
    staging
  )


  files <- list.files(
    ".",
    recursive = TRUE,
    all.files = TRUE,
    no.. = TRUE
  )


  if (
    requireNamespace(
      "zip",
      quietly = TRUE
    )
  ) {

    zip::zipr(
      zipfile = destination_zip,
      files = files
    )

  } else {

    utils::zip(
      zipfile = destination_zip,
      files = files,
      flags = "-r9X"
    )
  }


  if (!file.exists(destination_zip)) {

    stop(
      "Project report ZIP was not created."
    )
  }


  invisible(
    list(
      zip = destination_zip,
      manifest = manifest,
      stage01 = stage01_dir,
      stage02 = stage02_dir,
      stage03 = stage03_dir,
      stage04 = stage04_dir,
      stage05 = stage05_dir,
      stage06 = stage06_dir,
      stage07 = stage07_dir,
      stage08 = stage08_dir
    )
  )
}


# ============================================================
# SHINY MODULE
# ============================================================

project_report_download_ui <- function(
    id,
    label = "Download Project Report ZIP") {

  ns <- shiny::NS(id)

  shiny::div(
    class = "project-report-download",

    shiny::downloadButton(
      ns("download"),
      label,
      class = "btn-success"
    )
  )
}


project_report_download_server <- function(
    id,
    app_root,
    project_name_reactive) {

  shiny::moduleServer(
    id,
    function(
      input,
      output,
      session) {

      output$download <-
        shiny::downloadHandler(

          filename = function() {

            project_name <-
              project_name_reactive()

            paste0(
              .prb_slug(
                project_name
              ),
              "_project_report_",
              format(
                Sys.time(),
                "%Y%m%d_%H%M%S"
              ),
              ".zip"
            )
          },

          contentType =
            "application/zip",

          content = function(file) {

            project_name <-
              project_name_reactive()

            shiny::req(
              nzchar(
                project_name
              )
            )

            .prb_build_bundle(
              app_root =
                app_root,

              project_name =
                project_name,

              destination_zip =
                file
            )
          }
        )
    }
  )
}
