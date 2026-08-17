
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
})

cat("\n")
cat("============================================================\n")
cat("AI09 SOURCE SCHEMA AUDIT\n")
cat("READ ONLY - NO MODEL FITTING\n")
cat("============================================================\n\n")


# =========================================================================
# PATHS
# =========================================================================

classical_dir <- paste0(
  "../Model_Validation/Oral_2CMT/",
  "07_Final_Model_Qualification/Results/Tables"
)

ai_dir <- paste0(
  "projects/oral_ai_validation/results/",
  "08_AI_Model_Qualification/Tables"
)


source_files <- c(

  # Classical
  classical_fit =
    file.path(
      classical_dir,
      "oral_2cmt_final_fit_statistics.csv"
    ),

  classical_prediction =
    file.path(
      classical_dir,
      "oral_2cmt_final_prediction_metrics.csv"
    ),

  classical_eta =
    file.path(
      classical_dir,
      "oral_2cmt_final_eta_summary.csv"
    ),

  classical_residual_cov =
    file.path(
      classical_dir,
      "oral_2cmt_final_residual_covariate_summary.csv"
    ),

  classical_bootstrap =
    file.path(
      classical_dir,
      "oral_2cmt_final_bootstrap_summary.csv"
    ),

  classical_bootstrap_uncertainty =
    file.path(
      classical_dir,
      "oral_2cmt_final_bootstrap_parameter_uncertainty.csv"
    ),

  classical_qualification =
    file.path(
      classical_dir,
      "oral_2cmt_final_qualification_interpretation.csv"
    ),


  # AI08
  ai_fit =
    file.path(
      ai_dir,
      "ai08_fit_metrics.csv"
    ),

  ai_gof =
    file.path(
      ai_dir,
      "ai08_gof_metrics.csv"
    ),

  ai_eta =
    file.path(
      ai_dir,
      "ai08_eta_summary.csv"
    ),

  ai_iiv =
    file.path(
      ai_dir,
      "ai08_iiv_summary.csv"
    ),

  ai_shrinkage =
    file.path(
      ai_dir,
      "ai08_shrinkage_summary.csv"
    ),

  ai_residual_cov =
    file.path(
      ai_dir,
      "ai08_residual_covariate_summary.csv"
    ),

  ai_selected_residual =
    file.path(
      ai_dir,
      "ai08_ai_selected_residual_covariates.csv"
    ),

  ai_vpc =
    file.path(
      ai_dir,
      "ai08_vpc_summary.csv"
    ),

  ai_vpc_interpretation =
    file.path(
      ai_dir,
      "ai08_vpc_final_interpretation.csv"
    ),

  ai_npde =
    file.path(
      ai_dir,
      "ai08_npde_summary_200rep.csv"
    ),

  ai_bootstrap =
    file.path(
      ai_dir,
      "ai08_bootstrap_500_summary.csv"
    ),

  ai_bootstrap_uncertainty =
    file.path(
      ai_dir,
      "ai08_bootstrap_500_parameter_uncertainty.csv"
    ),

  ai_bootstrap_theta =
    file.path(
      ai_dir,
      "ai08_bootstrap_500_ai_theta_summary.csv"
    ),

  ai_bootstrap_interpretation =
    file.path(
      ai_dir,
      "ai08_bootstrap_500_interpretation.csv"
    )
)


# =========================================================================
# FILE EXISTENCE
# =========================================================================

missing_files <- source_files[
  !file.exists(source_files)
]


if (length(missing_files) > 0) {

  cat("MISSING FILES\n")
  cat("-------------\n")

  print(missing_files)

  stop(
    "AI09 source schema audit stopped because required files are missing."
  )
}


cat("All required AI09 source files found.\n\n")


# =========================================================================
# SCHEMA / CONTENT AUDIT
# =========================================================================

for (source_name in names(source_files)) {

  path <- source_files[[source_name]]

  cat("============================================================\n")
  cat(source_name, "\n")
  cat("============================================================\n")

  cat("FILE:\n")
  cat(path, "\n\n")

  dat <- read_csv(
    path,
    show_col_types = FALSE
  )

  cat("DIMENSIONS:\n")
  cat(
    nrow(dat),
    " rows x ",
    ncol(dat),
    " columns\n\n",
    sep = ""
  )

  cat("COLUMN NAMES:\n")
  print(
    names(dat)
  )

  cat("\nFIRST ROWS:\n")

  print(
    head(
      dat,
      10
    ),
    n = 10,
    width = Inf
  )

  cat("\n\n")
}


cat("============================================================\n")
cat("AI09 SOURCE SCHEMA AUDIT COMPLETE\n")
cat("NO FILES MODIFIED\n")
cat("NO MODEL FITTING PERFORMED\n")
cat("============================================================\n")

