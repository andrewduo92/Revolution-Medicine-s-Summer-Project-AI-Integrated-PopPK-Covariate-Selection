# ============================================================
# AI-Assisted PopPK Platform
# Local macOS Launcher
#
# Run:
#
#   Rscript run_local.R
#
# ============================================================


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


# ------------------------------------------------------------
# Dependency preflight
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


missing <-
  required_r_packages[
    !vapply(
      required_r_packages,
      requireNamespace,
      quietly = TRUE,
      FUN.VALUE = logical(1)
    )
  ]


if (length(missing)) {

  stop(
    paste(
      "Missing R packages:",
      paste(
        missing,
        collapse = ", "
      ),
      "\nRun setup first:",
      "\n\n  Rscript setup_local_mac.R\n"
    )
  )
}


# ------------------------------------------------------------
# Restore application Python configuration
# ------------------------------------------------------------

python_record <-
  file.path(
    app_root,
    ".showcase_python_path"
  )


if (file.exists(python_record)) {

  python_exe <-
    trimws(
      readLines(
        python_record,
        n = 1,
        warn = FALSE
      )
    )


  if (file.exists(python_exe)) {

    Sys.setenv(
      AI_POPPK_PYTHON =
        python_exe
    )
  }
}


# Fallback to local .venv
if (
  !nzchar(
    Sys.getenv(
      "AI_POPPK_PYTHON"
    )
  )
) {

  venv_python <-
    file.path(
      app_root,
      ".venv",
      "bin",
      "python"
    )


  if (file.exists(venv_python)) {

    Sys.setenv(
      AI_POPPK_PYTHON =
        normalizePath(
          venv_python,
          mustWork = TRUE
        )
    )
  }
}


if (
  !nzchar(
    Sys.getenv(
      "AI_POPPK_PYTHON"
    )
  )
) {

  stop(
    paste(
      "The application Python environment has not been",
      "configured.",
      "\nRun:",
      "\n\n  Rscript setup_local_mac.R\n"
    )
  )
}


cat(
  "\n============================================================\n"
)

cat(
  "AI-Assisted PopPK Platform\n"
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

cat(
  "Python:\n",
  Sys.getenv(
    "AI_POPPK_PYTHON"
  ),
  "\n\n",
  sep = ""
)

cat(
  paste(
    "Opening the completed oral_ai_validation showcase.",
    "Saved Classical and AI results are available immediately."
  ),
  "\n\n"
)


# ------------------------------------------------------------
# Launch Shiny
# ------------------------------------------------------------

port <-
  httpuv::randomPort()


cat(
  "Local URL: http://127.0.0.1:",
  port,
  "\n\n",
  sep = ""
)


shiny::runApp(
  appDir =
    app_root,
  host =
    "127.0.0.1",
  port =
    port,
  launch.browser =
    TRUE
)
