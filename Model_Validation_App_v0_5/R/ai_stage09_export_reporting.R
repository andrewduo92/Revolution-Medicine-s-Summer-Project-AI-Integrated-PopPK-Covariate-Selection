# ============================================================
# AI09 -> Comparison / Reporting export
#
# Creates a stable project-scoped reporting snapshot under:
#
# projects/<project>/comparison_reporting/02_AI_Informed/
#
# No model fitting occurs here.
# This is reporting / provenance only.
# ============================================================


.ai9x_slug <- function(x) {

  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai9x_run_dirs <- function(root) {

  if (!dir.exists(root)) {
    return(character())
  }

  runs <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  runs <- runs[
    grepl(
      "^run_",
      basename(runs)
    )
  ]

  sort(
    runs,
    decreasing = TRUE
  )
}


.ai9x_latest_complete_ai09 <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai9x_slug(project_name),
    "ai_integration",
    "09_Final_Comparison"
  )

  runs <- .ai9x_run_dirs(root)

  for (run in runs) {

    required <- c(
      "Tables/ai09_three_model_comparison.csv",
      "Tables/ai09_covariate_effect_comparison.csv",
      "Tables/ai09_ai_qualification_summary.csv",
      "Tables/ai09_final_decision_summary.csv"
    )

    if (
      all(
        file.exists(
          file.path(
            run,
            required
          )
        )
      )
    ) {
      return(run)
    }
  }

  stop(
    "No completed AI09 run was found for project: ",
    project_name
  )
}


.ai9x_latest_complete_ai07 <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai9x_slug(project_name),
    "ai_integration",
    "07_AI_NLME_Refit"
  )

  runs <- .ai9x_run_dirs(root)

  for (run in runs) {

    if (
      file.exists(
        file.path(
          run,
          "Fits",
          "ai07_informed_fit.rds"
        )
      )
    ) {
      return(run)
    }
  }

  ""
}


.ai9x_latest_formal_ai08 <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .ai9x_slug(project_name),
    "ai_integration",
    "08_AI_Qualification"
  )

  runs <- .ai9x_run_dirs(root)

  for (run in runs) {

    path <- file.path(
      run,
      "Tables",
      "ai08_npde_summary.csv"
    )

    if (!file.exists(path)) {
      next
    }

    x <- tryCatch(
      utils::read.csv(
        path,
        stringsAsFactors = FALSE,
        check.names = FALSE
      ),
      error = function(e) NULL
    )

    if (
      !is.null(x) &&
      nrow(x) &&
      "n_sim" %in% names(x) &&
      suppressWarnings(
        as.numeric(
          x$n_sim[1]
        )
      ) >= 200
    ) {
      return(run)
    }
  }

  ""
}


.ai9x_unique_run_dir <- function(root) {

  dir.create(
    root,
    recursive = TRUE,
    showWarnings = FALSE
  )

  stamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  run <- file.path(
    root,
    paste0(
      "run_",
      stamp
    )
  )

  i <- 1L

  while (dir.exists(run)) {

    run <- file.path(
      root,
      paste0(
        "run_",
        stamp,
        "_",
        sprintf(
          "%02d",
          i
        )
      )
    )

    i <- i + 1L
  }

  dir.create(
    run,
    recursive = TRUE,
    showWarnings = FALSE
  )

  run
}


.ai9x_copy_if_exists <- function(
    source,
    destination,
    source_stage,
    manifest_rows) {

  if (!file.exists(source)) {
    return(manifest_rows)
  }

  dir.create(
    dirname(destination),
    recursive = TRUE,
    showWarnings = FALSE
  )

  ok <- file.copy(
    source,
    destination,
    overwrite = TRUE
  )

  if (!ok) {
    stop(
      "Could not copy reporting artifact: ",
      source
    )
  }

  row <- data.frame(
    source_stage = source_stage,
    source_path = normalizePath(
      source,
      winslash = "/",
      mustWork = TRUE
    ),
    reporting_file = basename(destination),
    size_bytes = as.numeric(
      file.info(destination)$size
    ),
    md5 = unname(
      tools::md5sum(destination)
    ),
    stringsAsFactors = FALSE
  )

  rbind(
    manifest_rows,
    row
  )
}


.ai9x_copy_figures <- function(
    source_dir,
    destination_dir,
    prefix,
    source_stage,
    manifest_rows) {

  if (!dir.exists(source_dir)) {
    return(manifest_rows)
  }

  files <- list.files(
    source_dir,
    full.names = TRUE,
    pattern = "\\.(png|jpg|jpeg|pdf)$",
    ignore.case = TRUE
  )

  if (!length(files)) {
    return(manifest_rows)
  }

  dir.create(
    destination_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  for (source in files) {

    destination <- file.path(
      destination_dir,
      paste0(
        prefix,
        "__",
        basename(source)
      )
    )

    manifest_rows <- .ai9x_copy_if_exists(
      source = source,
      destination = destination,
      source_stage = source_stage,
      manifest_rows = manifest_rows
    )
  }

  manifest_rows
}


.ai9x_export <- function(
    app_root,
    project_name) {

  project_slug <- .ai9x_slug(
    project_name
  )

  ai09_run <- .ai9x_latest_complete_ai09(
    app_root,
    project_name
  )

  ai07_run <- .ai9x_latest_complete_ai07(
    app_root,
    project_name
  )

  ai08_run <- .ai9x_latest_formal_ai08(
    app_root,
    project_name
  )


  reporting_root <- file.path(
    app_root,
    "projects",
    project_slug,
    "comparison_reporting",
    "02_AI_Informed"
  )

  output_dir <- .ai9x_unique_run_dir(
    reporting_root
  )

  tables_dir <- file.path(
    output_dir,
    "Tables"
  )

  figures_dir <- file.path(
    output_dir,
    "Figures"
  )

  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  dir.create(
    figures_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  manifest <- data.frame(
    source_stage = character(),
    source_path = character(),
    reporting_file = character(),
    size_bytes = numeric(),
    md5 = character(),
    stringsAsFactors = FALSE
  )


  # ----------------------------------------------------------
  # AI09 final-comparison tables
  # ----------------------------------------------------------

  ai09_tables <- c(
    "ai09_three_model_comparison.csv",
    "ai09_covariate_effect_comparison.csv",
    "ai09_ai_qualification_summary.csv",
    "ai09_final_decision_summary.csv",
    "ai09_novel_ai_discovered_relationships.csv",
    "ai09_liver_mets_drop_one_comparison.csv",
    "ai09_liver_mets_drop_one_lrt.csv",
    "ai09_drop_liver_mets_relationships.csv"
  )

  for (name in ai09_tables) {

    manifest <- .ai9x_copy_if_exists(
      source = file.path(
        ai09_run,
        "Tables",
        name
      ),
      destination = file.path(
        tables_dir,
        name
      ),
      source_stage = "AI09",
      manifest_rows = manifest
    )
  }


  # ----------------------------------------------------------
  # AI07 model-fit tables
  # ----------------------------------------------------------

  if (nzchar(ai07_run)) {

    ai07_tables <- c(
      "ai07_selected_relationships.csv",
      "ai07_covariate_effect_estimates.csv",
      "ai07_model_comparison.csv",
      "ai07_joint_lrt.csv",
      "ai07_eta_summary.csv",
      "ai07_eta_shrinkage.csv",
      "ai07_lineage.csv"
    )

    for (name in ai07_tables) {

      manifest <- .ai9x_copy_if_exists(
        source = file.path(
          ai07_run,
          "Tables",
          name
        ),
        destination = file.path(
          tables_dir,
          name
        ),
        source_stage = "AI07",
        manifest_rows = manifest
      )
    }


    manifest <- .ai9x_copy_figures(
      source_dir = file.path(
        ai07_run,
        "Figures"
      ),
      destination_dir = figures_dir,
      prefix = "AI07",
      source_stage = "AI07",
      manifest_rows = manifest
    )
  }


  # ----------------------------------------------------------
  # Formal AI08 qualification
  # ----------------------------------------------------------

  if (nzchar(ai08_run)) {

    ai08_tables <- c(
      "ai08_npde_summary.csv",
      "ai08_npde_gof_tests.csv",
      "ai08_npde_diagnostic_flags.csv",
      "ai08_npde_design_qc.csv",
      "ai08_qualification_decision.csv",
      "ai08_source_ai07_diagnostics.csv",
      "ai08_lineage.csv"
    )

    for (name in ai08_tables) {

      manifest <- .ai9x_copy_if_exists(
        source = file.path(
          ai08_run,
          "Tables",
          name
        ),
        destination = file.path(
          tables_dir,
          name
        ),
        source_stage = "AI08",
        manifest_rows = manifest
      )
    }


    manifest <- .ai9x_copy_figures(
      source_dir = file.path(
        ai08_run,
        "Figures"
      ),
      destination_dir = figures_dir,
      prefix = "AI08",
      source_stage = "AI08",
      manifest_rows = manifest
    )
  }


  # ----------------------------------------------------------
  # Provenance
  # ----------------------------------------------------------

  lineage <- data.frame(
    item = c(
      "Project",
      "Export type",
      "Source AI09 run",
      "Source AI07 run",
      "Source formal AI08 run",
      "Created"
    ),
    value = c(
      project_name,
      "AI-informed comparison/report snapshot",
      ai09_run,
      ai07_run,
      ai08_run,
      format(
        Sys.time(),
        "%Y-%m-%d %H:%M:%S %Z"
      )
    ),
    stringsAsFactors = FALSE
  )

  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "ai_reporting_lineage.csv"
    ),
    row.names = FALSE
  )

  utils::write.csv(
    manifest,
    file.path(
      output_dir,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )


  writeLines(
    c(
      "AI-Informed Comparison / Reporting Snapshot",
      "===========================================",
      "",
      paste0(
        "Project: ",
        project_name
      ),
      "",
      paste0(
        "Source AI09: ",
        ai09_run
      ),
      "",
      paste0(
        "Source AI07: ",
        ai07_run
      ),
      "",
      paste0(
        "Source formal AI08: ",
        ai08_run
      ),
      "",
      "This directory is a reporting snapshot.",
      "No model fitting or covariate selection occurs here.",
      "",
      "Machine learning prioritizes candidate relationships;",
      "scientist review defines the tested specification;",
      "nlmixr2 performs formal fitting; qualification confirms",
      "the resulting AI-informed model."
    ),
    file.path(
      output_dir,
      "README.txt"
    )
  )


  writeLines(
    output_dir,
    file.path(
      reporting_root,
      "LATEST.txt"
    )
  )


  list(
    status = "EXPORTED",
    output_dir = output_dir,
    source_ai09 = ai09_run,
    source_ai07 = ai07_run,
    source_ai08 = ai08_run,
    manifest = manifest
  )
}
