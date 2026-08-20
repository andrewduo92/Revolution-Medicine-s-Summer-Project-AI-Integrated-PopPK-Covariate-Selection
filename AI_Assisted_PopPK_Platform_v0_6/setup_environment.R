# ============================================================
# AI-Assisted PopPK Platform v0.6
# Environment Setup
#
# Run from the application directory:
#
#   source("setup_environment.R")
#
# This script:
#   1. checks/install required R packages
#   2. locates Python
#   3. creates an app-local .venv
#   4. installs the recorded Python requirements
#   5. performs dependency checks
# ============================================================


cat(
  "\n",
  "=============================================\n",
  "AI-Assisted PopPK Platform v0.6\n",
  "Environment Setup\n",
  "=============================================\n\n",
  sep = ""
)


APP_ROOT <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

# Jupyter/Posit sessions may export an interactive matplotlib
# backend such as module://matplotlib_inline.backend_inline.
# The platform generates figures server-side, so use the
# portable headless Agg backend for Python subprocesses.
Sys.setenv(
  MPLBACKEND = "Agg"
)


if (!file.exists(
  file.path(
    APP_ROOT,
    "app.R"
  )
)) {

  stop(
    paste(
      "app.R was not found in the current directory.",
      "Set the working directory to the",
      "AI_Assisted_PopPK_Platform_v0_6 folder first."
    )
  )
}


# ============================================================
# R packages
# ============================================================

required_r <- c(
  "shiny",
  "DT",
  "yaml",
  "ggplot2",
  "base64enc",
  "zip",
  "rxode2",
  "nlmixr2est",
  "npde"
)


installed <- vapply(
  required_r,
  requireNamespace,
  quietly = TRUE,
  FUN.VALUE = logical(1)
)


missing_r <- required_r[
  !installed
]


if (length(missing_r)) {

  cat(
    "Installing missing R packages:\n  ",
    paste(
      missing_r,
      collapse = "\n  "
    ),
    "\n\n",
    sep = ""
  )


  install.packages(
    missing_r,
    repos = "https://cloud.r-project.org"
  )

} else {

  cat(
    "R dependencies: OK\n"
  )
}


# Re-check after installation.

installed_after <- vapply(
  required_r,
  requireNamespace,
  quietly = TRUE,
  FUN.VALUE = logical(1)
)


if (!all(installed_after)) {

  stop(
    paste(
      "The following R packages remain unavailable:",
      paste(
        required_r[
          !installed_after
        ],
        collapse = ", "
      )
    )
  )
}


# ============================================================
# Python
# ============================================================

venv_python_linux <- file.path(
  APP_ROOT,
  ".venv",
  "bin",
  "python"
)


venv_python_windows <- file.path(
  APP_ROOT,
  ".venv",
  "Scripts",
  "python.exe"
)


existing_venv <- c(
  venv_python_linux,
  venv_python_windows
)


existing_venv <- existing_venv[
  file.exists(
    existing_venv
  )
]


if (length(existing_venv)) {

  python_bin <- existing_venv[1]

  cat(
    "Existing app-local Python environment found:\n  ",
    python_bin,
    "\n",
    sep = ""
  )

} else {

  system_python <- c(
    Sys.getenv(
      "POPPK_PYTHON",
      unset = ""
    ),
    unname(
      Sys.which(
        "python3"
      )
    ),
    unname(
      Sys.which(
        "python"
      )
    ),
    "/opt/python/3.12/bin/python"
  )


  system_python <- unique(
    system_python[
      nzchar(
        system_python
      )
    ]
  )


  system_python <- system_python[
    file.exists(
      system_python
    )
  ]


  if (!length(system_python)) {

    stop(
      paste(
        "No Python interpreter was found.",
        "Ask your Posit administrator for a Python 3",
        "installation or set POPPK_PYTHON."
      )
    )
  }


  system_python <- system_python[1]


  cat(
    "Creating app-local Python environment using:\n  ",
    system_python,
    "\n\n",
    sep = ""
  )


  status <- system2(
    system_python,
    c(
      "-m",
      "venv",
      shQuote(
        file.path(
          APP_ROOT,
          ".venv"
        )
      )
    )
  )


  if (!identical(
    status,
    0L
  )) {

    stop(
      "Python virtual-environment creation failed."
    )
  }


  candidates <- c(
    venv_python_linux,
    venv_python_windows
  )


  candidates <- candidates[
    file.exists(
      candidates
    )
  ]


  if (!length(candidates)) {

    stop(
      "The .venv was created but its Python executable was not found."
    )
  }


  python_bin <- candidates[1]
}


# IMPORTANT:
# Do not normalizePath() the virtual-environment Python
# executable. On Linux it is commonly a symlink to the
# base interpreter. Resolving that symlink would discard
# the virtual-environment context.
python_bin <- path.expand(
  python_bin
)

if (!file.exists(python_bin)) {
  stop(
    paste(
      "Selected Python executable does not exist:",
      python_bin
    )
  )
}


requirements <- file.path(
  APP_ROOT,
  "environment",
  "requirements.txt"
)


if (!file.exists(requirements)) {

  stop(
    "environment/requirements.txt was not found."
  )
}


cat(
  "\nInstalling Python dependencies...\n"
)


status <- system2(
  python_bin,
  c(
    "-m",
    "pip",
    "install",
    "--upgrade",
    "pip"
  )
)


if (!identical(
  status,
  0L
)) {

  warning(
    "pip upgrade returned a non-zero status."
  )
}


status <- system2(
  python_bin,
  c(
    "-m",
    "pip",
    "install",
    "-r",
    shQuote(
      requirements
    )
  )
)


if (!identical(
  status,
  0L
)) {

  stop(
    paste(
      "Python dependency installation failed.",
      "Review the pip output above."
    )
  )
}


# ============================================================
# Python smoke check
# ============================================================

check_code <- paste(
  c(
    "import numpy",
    "import pandas",
    "import scipy",
    "import sklearn",
    "import matplotlib",
    "import yaml",
    "import torch",
    "import xgboost",
    "import shap",
    "print('PYTHON DEPENDENCIES OK')"
  ),
  collapse = "; "
)


status <- system2(
  python_bin,
  c(
    "-c",
    shQuote(
      check_code
    )
  )
)


if (!identical(
  status,
  0L
)) {

  stop(
    "Python dependency smoke check failed."
  )
}


# ============================================================
# SGNN runtime
# ============================================================

sgnn_runner <- file.path(
  APP_ROOT,
  "vendor",
  "SGNN_V3_Integrated",
  "sgnn_v3.py"
)


if (!file.exists(
  sgnn_runner
)) {

  stop(
    paste(
      "SGNN V3.0.1 runner was not found:",
      sgnn_runner
    )
  )
}


# ============================================================
# Runtime directory
# ============================================================

dir.create(
  file.path(
    APP_ROOT,
    "projects"
  ),
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# Save local configuration
# ============================================================

env_file <- file.path(
  APP_ROOT,
  ".Renviron"
)


writeLines(
  paste0(
    "POPPK_PYTHON=",
    python_bin
  ),
  env_file
)


cat(
  "\n",
  "=============================================\n",
  "ENVIRONMENT READY\n",
  "=============================================\n",
  "R packages: OK\n",
  "Python: ",
  python_bin,
  "\n",
  "SGNN V3.0.1: FOUND\n",
  "\n",
  "Restart the R session before launching the app\n",
  "so POPPK_PYTHON is loaded from .Renviron.\n",
  "\n",
  "Then run:\n",
  "  source(\"run_app.R\")\n",
  "\n",
  sep = ""
)
