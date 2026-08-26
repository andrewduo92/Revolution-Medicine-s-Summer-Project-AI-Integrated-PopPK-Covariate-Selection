# ============================================================
# AI-Assisted PopPK Platform
# Local macOS Setup
#
# Run once:
#
#   Rscript setup_local_mac.R
#
# This script installs software dependencies only.
# It DOES NOT rerun PopPK models, XGBoost, SHAP, SGNN,
# bootstrap, NPDE, VPC, or AI qualification.
# ============================================================


options(
  repos =
    c(
      CRAN =
        "https://cloud.r-project.org"
    )
)


# ------------------------------------------------------------
# Determine application root
# ------------------------------------------------------------

get_script_dir <-
  function() {

    args <-
      commandArgs(
        trailingOnly = FALSE
      )


    file_arg <-
      grep(
        "^--file=",
        args,
        value = TRUE
      )


    if (length(file_arg)) {

      return(
        dirname(
          normalizePath(
            sub(
              "^--file=",
              "",
              file_arg[1]
            ),
            mustWork = TRUE
          )
        )
      )
    }


    frame_file <-
      tryCatch(
        sys.frame(1)$ofile,
        error =
          function(e) NULL
      )


    if (
      !is.null(frame_file) &&
      nzchar(frame_file)
    ) {

      return(
        dirname(
          normalizePath(
            frame_file,
            mustWork = TRUE
          )
        )
      )
    }


    normalizePath(
      getwd(),
      mustWork = TRUE
    )
  }


app_root <-
  get_script_dir()


setwd(
  app_root
)


cat(
  "\n============================================================\n"
)

cat(
  "AI-Assisted PopPK Platform — Local Mac Setup\n"
)

cat(
  "============================================================\n"
)

cat(
  "Application root:\n",
  app_root,
  "\n\n",
  sep = ""
)


# ------------------------------------------------------------
# R dependencies
# ------------------------------------------------------------

required_r_packages <-
  c(
    "shiny",
    "DT",
    "ggplot2",
    "yaml",
    "base64enc",
    "png",
    "zip",
    "jsonlite",
    "npde",
    "rxode2",
    "nlmixr2est",
    "nlmixr2"
  )


missing_r <-
  required_r_packages[
    !vapply(
      required_r_packages,
      requireNamespace,
      quietly = TRUE,
      FUN.VALUE = logical(1)
    )
  ]


cat(
  "===== R DEPENDENCIES =====\n"
)


if (!length(missing_r)) {

  cat(
    "All required R packages already installed.\n"
  )

} else {

  cat(
    "Installing missing R packages:\n"
  )

  cat(
    paste(
      paste0(
        "  - ",
        missing_r
      ),
      collapse = "\n"
    ),
    "\n\n"
  )


  install.packages(
    missing_r,
    dependencies = TRUE
  )
}


still_missing_r <-
  required_r_packages[
    !vapply(
      required_r_packages,
      requireNamespace,
      quietly = TRUE,
      FUN.VALUE = logical(1)
    )
  ]


if (length(still_missing_r)) {

  stop(
    paste(
      "The following R packages could not be installed:",
      paste(
        still_missing_r,
        collapse = ", "
      ),
      "\nReview the installation messages above.",
      "\nOn macOS, installation of compiled R packages may",
      "require Apple's Xcode Command Line Tools."
    )
  )
}


cat(
  "R package check: PASS\n\n"
)


# ------------------------------------------------------------
# Python discovery
# ------------------------------------------------------------

cat(
  "===== PYTHON ENVIRONMENT =====\n"
)


python_candidates <-
  c(
    Sys.which(
      "python3.12"
    ),
    Sys.which(
      "python3"
    ),
    Sys.which(
      "python"
    )
  )


python_candidates <-
  unique(
    python_candidates[
      nzchar(
        python_candidates
      )
    ]
  )


python_base <-
  if (length(python_candidates)) {
    python_candidates[1]
  } else {
    NA_character_
  }


# ------------------------------------------------------------
# If there is no Python installation, use reticulate to
# install Miniconda for this user.
# ------------------------------------------------------------

if (is.na(python_base)) {

  cat(
    paste(
      "Python was not found.",
      "Installing a Miniconda Python environment..."
    ),
    "\n"
  )


  if (
    !requireNamespace(
      "reticulate",
      quietly = TRUE
    )
  ) {

    install.packages(
      "reticulate"
    )
  }


  if (
    !requireNamespace(
      "reticulate",
      quietly = TRUE
    )
  ) {

    stop(
      "Could not install the reticulate R package."
    )
  }


  miniconda_dir <-
    file.path(
      app_root,
      ".miniconda"
    )


  if (
    !dir.exists(
      miniconda_dir
    )
  ) {

    reticulate::install_miniconda(
      path =
        miniconda_dir,
      update =
        TRUE
    )
  }


  conda_bin <-
    if (
      file.exists(
        file.path(
          miniconda_dir,
          "bin",
          "conda"
        )
      )
    ) {

      file.path(
        miniconda_dir,
        "bin",
        "conda"
      )

    } else {

      stop(
        paste(
          "Miniconda installation completed, but the",
          "conda executable could not be located."
        )
      )
    }


  env_name <-
    "ai_poppk_showcase_v05"


  available_envs <-
    tryCatch(
      reticulate::conda_list(
        conda =
          conda_bin
      ),
      error =
        function(e) NULL
    )


  env_exists <-
    !is.null(
      available_envs
    ) &&
    env_name %in%
      available_envs$name


  if (!env_exists) {

    reticulate::conda_create(
      envname =
        env_name,
      python_version =
        "3.12",
      conda =
        conda_bin
    )
  }


  python_base <-
    reticulate::conda_python(
      envname =
        env_name,
      conda =
        conda_bin
    )
}


if (
  is.na(python_base) ||
  !file.exists(python_base)
) {

  stop(
    "A usable Python executable could not be established."
  )
}


cat(
  "Base Python:\n",
  python_base,
  "\n",
  sep = ""
)


# ------------------------------------------------------------
# Prefer a local application .venv when possible.
#
# If Python came from the local Miniconda fallback, use the
# conda Python directly.
# ------------------------------------------------------------

using_local_miniconda <-
  grepl(
    fixed = TRUE,
    x =
      normalizePath(
        python_base,
        mustWork = FALSE
      ),
    pattern =
      normalizePath(
        file.path(
          app_root,
          ".miniconda"
        ),
        mustWork = FALSE
      )
  )


if (!using_local_miniconda) {

  venv_dir <-
    file.path(
      app_root,
      ".venv"
    )


  venv_python <-
    file.path(
      venv_dir,
      "bin",
      "python"
    )


  if (
    !file.exists(
      venv_python
    )
  ) {

    cat(
      "Creating local Python virtual environment...\n"
    )


    status <-
      system2(
        python_base,
        c(
          "-m",
          "venv",
          shQuote(
            venv_dir
          )
        )
      )


    if (
      !identical(
        status,
        0L
      ) &&
      !file.exists(
        venv_python
      )
    ) {

      stop(
        paste(
          "Could not create the local Python virtual",
          "environment."
        )
      )
    }
  }


  python_exe <-
    venv_python

} else {

  python_exe <-
    python_base
}


cat(
  "Application Python:\n",
  python_exe,
  "\n",
  sep = ""
)


# ------------------------------------------------------------
# Install / update pip packages
# ------------------------------------------------------------

requirements_file <-
  file.path(
    app_root,
    "requirements-mac.txt"
  )


if (!file.exists(requirements_file)) {

  stop(
    "requirements-mac.txt was not found."
  )
}


cat(
  "Upgrading pip...\n"
)


system2(
  python_exe,
  c(
    "-m",
    "pip",
    "install",
    "--upgrade",
    "pip",
    "setuptools",
    "wheel"
  )
)


cat(
  "Installing Python scientific dependencies...\n"
)


status <-
  system2(
    python_exe,
    c(
      "-m",
      "pip",
      "install",
      "-r",
      shQuote(
        requirements_file
      )
    )
  )


if (!identical(status, 0L)) {

  stop(
    "Python dependency installation failed."
  )
}


# ------------------------------------------------------------
# Verify Python imports
# ------------------------------------------------------------

python_check <-
  paste(
    c(
      "import numpy",
      "import pandas",
      "import scipy",
      "import matplotlib",
      "import sklearn",
      "import xgboost",
      "import shap",
      "print('PYTHON_IMPORT_CHECK=PASS')"
    ),
    collapse = "; "
  )


check_output <-
  system2(
    python_exe,
    c(
      "-c",
      shQuote(
        python_check
      )
    ),
    stdout = TRUE,
    stderr = TRUE
  )


cat(
  paste(
    check_output,
    collapse = "\n"
  ),
  "\n"
)


if (
  !any(
    grepl(
      "PYTHON_IMPORT_CHECK=PASS",
      check_output,
      fixed = TRUE
    )
  )
) {

  stop(
    "Python import verification failed."
  )
}


# ------------------------------------------------------------
# Record Python executable for run_local.R
# ------------------------------------------------------------

writeLines(
  normalizePath(
    python_exe,
    mustWork = TRUE
  ),
  file.path(
    app_root,
    ".showcase_python_path"
  )
)


Sys.setenv(
  AI_POPPK_PYTHON =
    normalizePath(
      python_exe,
      mustWork = TRUE
    )
)


cat(
  "Python dependency check: PASS\n\n"
)


# ------------------------------------------------------------
# Rebase copied Linux text metadata.
#
# IMPORTANT:
# This operates only on this portable showcase COPY.
#
# It replaces the old server application prefix with the
# current extracted Mac application directory.
#
# It does not modify RDS fit objects or scientific numerical
# values.
# ------------------------------------------------------------

cat(
  "===== PORTABLE PATH REBASE =====\n"
)


old_root <-
  paste0(
    "/home/aduong/",
    "AI-integrated-PopPK-model/",
    "Model_Validation_App_v0_5"
  )


project_root <-
  file.path(
    app_root,
    "projects",
    "oral_ai_validation"
  )


extensions <-
  c(
    "yml",
    "yaml",
    "json",
    "txt",
    "csv",
    "R",
    "r",
    "md"
  )


changed_files <-
  character()


if (dir.exists(project_root)) {

  files <-
    list.files(
      project_root,
      recursive = TRUE,
      full.names = TRUE
    )


  files <-
    files[
      tools::file_ext(
        files
      ) %in%
        extensions
    ]


  for (file in files) {

    raw <-
      tryCatch(
        readLines(
          file,
          warn = FALSE,
          encoding = "UTF-8"
        ),
        error =
          function(e) NULL
      )


    if (is.null(raw)) {
      next
    }


    updated <-
      gsub(
        old_root,
        app_root,
        raw,
        fixed = TRUE
      )


    if (!identical(raw, updated)) {

      writeLines(
        updated,
        file,
        useBytes = TRUE
      )


      changed_files <-
        c(
          changed_files,
          file
        )
    }
  }
}


cat(
  "Rebased metadata files:",
  length(
    changed_files
  ),
  "\n"
)


# ------------------------------------------------------------
# Showcase result verification
# ------------------------------------------------------------

cat(
  "\n===== SAVED SHOWCASE RESULTS =====\n"
)


required_artifacts <-
  c(

    CLASSICAL_STAGE08 =
      file.path(
        app_root,
        "projects",
        "oral_ai_validation",
        "classical_poppk",
        "08_Qualification_ETA_Export",
        "run_20260818_192939"
      ),


    AI06_FINAL_SPEC =
      file.path(
        app_root,
        "projects",
        "oral_ai_validation",
        "ai_integration",
        "06_AI_Model_Specification",
        "run_20260821_004849",
        "Tables",
        "ai06_final_specification.csv"
      ),


    AI07_M2_FROZEN_FIT =
      file.path(
        app_root,
        "projects",
        "oral_ai_validation",
        "ai_integration",
        "07_AI_NLME_Refit",
        "campaign_run_20260821_004849",
        "Final_Model",
        "Fits",
        "ai07_final_fit.rds"
      ),


    AI07_M2_MODEL =
      file.path(
        app_root,
        "projects",
        "oral_ai_validation",
        "ai_integration",
        "07_AI_NLME_Refit",
        "campaign_run_20260821_004849",
        "Final_Model",
        "Models",
        "ai07_final_model.R"
      ),


    AI08_M2_QUALIFICATION =
      file.path(
        app_root,
        "projects",
        "oral_ai_validation",
        "ai_integration",
        "08_AI_Qualification",
        "qualification_M2_campaign_run_20260821_004849"
      ),


    AI09_FINAL_COMPARISON =
      file.path(
        app_root,
        "projects",
        "oral_ai_validation",
        "ai_integration",
        "09_Final_Comparison",
        "run_20260821_145638",
        "Tables",
        "ai09_ai_method_evidence_matrix.csv"
      ),


    AI09_FINAL_MODEL_OUTCOME =
      file.path(
        app_root,
        "projects",
        "oral_ai_validation",
        "ai_integration",
        "09_Final_Comparison",
        "run_20260821_145638",
        "Tables",
        "ai09_final_model_outcome.csv"
      )
  )


showcase_ok <-
  TRUE


for (
  nm
  in names(
    required_artifacts
  )
) {

  ok <-
    file.exists(
      required_artifacts[[nm]]
    ) ||
    dir.exists(
      required_artifacts[[nm]]
    )


  cat(
    nm,
    ": ",
    if (ok) "PASS" else "MISSING",
    "\n",
    sep = ""
  )


  if (!ok) {
    showcase_ok <- FALSE
  }
}


if (!showcase_ok) {

  stop(
    "One or more saved showcase artifacts are missing."
  )
}


# ------------------------------------------------------------
# Parse important application source files
# ------------------------------------------------------------

cat(
  "\n===== APPLICATION SOURCE CHECK =====\n"
)


parse(
  file.path(
    app_root,
    "app.R"
  )
)


parse(
  file.path(
    app_root,
    "R",
    "ai_stage04_backend.R"
  )
)


parse(
  file.path(
    app_root,
    "R",
    "ai_stage07_nlme_refit.R"
  )
)


parse(
  file.path(
    app_root,
    "R",
    "ai_stage08_qualification.R"
  )
)


parse(
  file.path(
    app_root,
    "R",
    "ai_stage09_backend.R"
  )
)


cat(
  "Application R parse checks: PASS\n"
)


# ------------------------------------------------------------
# Done
# ------------------------------------------------------------

cat(
  "\n============================================================\n"
)

cat(
  "LOCAL MAC SETUP COMPLETE\n"
)

cat(
  "============================================================\n"
)

cat(
  "\nPython:\n",
  Sys.getenv(
    "AI_POPPK_PYTHON"
  ),
  "\n",
  sep = ""
)

cat(
  "\nSaved showcase results: PASS\n"
)

cat(
  "\nNext command:\n\n"
)

cat(
  "  Rscript run_local.R\n\n"
)

cat(
  "No model fitting or ML analysis was performed by setup.\n"
)
