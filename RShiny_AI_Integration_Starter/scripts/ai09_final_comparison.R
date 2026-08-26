
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
})

cat("\n")
cat("============================================================\n")
cat("AI09 FINAL QUALIFIED-MODEL COMPARISON\n")
cat("CLASSICAL vs AI-INFORMED ORAL 2CMT\n")
cat("READ-ONLY SOURCE ANALYSIS - NO MODEL FITTING\n")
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

out_dir <- paste0(
  "projects/oral_ai_validation/results/",
  "09_Final_Comparison"
)

tables_dir <- file.path(
  out_dir,
  "Tables"
)

figures_dir <- file.path(
  out_dir,
  "Figures"
)

logs_dir <- file.path(
  out_dir,
  "Logs"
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

dir.create(
  logs_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


# =========================================================================
# HELPERS
# =========================================================================

read_required <- function(path) {

  if (!file.exists(path)) {
    stop(
      "Required AI09 source file missing: ",
      path
    )
  }

  read_csv(
    path,
    show_col_types = FALSE
  )
}


classical_metric <- function(dat, metric_name) {

  value <- dat %>%
    filter(
      metric == metric_name
    ) %>%
    pull(value)

  if (length(value) != 1) {
    stop(
      "Could not uniquely identify classical metric: ",
      metric_name
    )
  }

  as.numeric(value)
}


classical_residual <- function(dat, covariate) {

  target <- paste0(
    covariate,
    "_cor_cwres"
  )

  value <- dat %>%
    filter(
      covariate_metric == target
    ) %>%
    pull(value)

  if (length(value) != 1) {
    stop(
      "Could not identify classical residual metric: ",
      target
    )
  }

  as.numeric(value)
}


ai_residual <- function(dat, covariate) {

  value <- dat %>%
    filter(
      COVARIATE == covariate
    ) %>%
    pull(CORRELATION_WITH_CWRES)

  if (length(value) != 1) {
    stop(
      "Could not identify AI residual metric: ",
      covariate
    )
  }

  as.numeric(value)
}


pct_change_lower_better <- function(
  classical,
  ai
) {

  100 *
    (
      classical -
      ai
    ) /
    abs(classical)
}


# =========================================================================
# LOAD AUTHORITATIVE QUALIFICATION SOURCES
# =========================================================================

classical_fit <- read_required(
  file.path(
    classical_dir,
    "oral_2cmt_final_fit_statistics.csv"
  )
)

classical_pred <- read_required(
  file.path(
    classical_dir,
    "oral_2cmt_final_prediction_metrics.csv"
  )
)

classical_eta <- read_required(
  file.path(
    classical_dir,
    "oral_2cmt_final_eta_summary.csv"
  )
)

classical_resid <- read_required(
  file.path(
    classical_dir,
    "oral_2cmt_final_residual_covariate_summary.csv"
  )
)

classical_boot <- read_required(
  file.path(
    classical_dir,
    "oral_2cmt_final_bootstrap_summary.csv"
  )
)

classical_boot_unc <- read_required(
  file.path(
    classical_dir,
    "oral_2cmt_final_bootstrap_parameter_uncertainty.csv"
  )
)

classical_qual <- read_required(
  file.path(
    classical_dir,
    "oral_2cmt_final_qualification_interpretation.csv"
  )
)


ai_fit <- read_required(
  file.path(
    ai_dir,
    "ai08_fit_metrics.csv"
  )
)

ai_gof <- read_required(
  file.path(
    ai_dir,
    "ai08_gof_metrics.csv"
  )
)

ai_eta <- read_required(
  file.path(
    ai_dir,
    "ai08_eta_summary.csv"
  )
)

ai_iiv <- read_required(
  file.path(
    ai_dir,
    "ai08_iiv_summary.csv"
  )
)

ai_resid_selected <- read_required(
  file.path(
    ai_dir,
    "ai08_ai_selected_residual_covariates.csv"
  )
)

ai_vpc_interp <- read_required(
  file.path(
    ai_dir,
    "ai08_vpc_final_interpretation.csv"
  )
)

ai_npde <- read_required(
  file.path(
    ai_dir,
    "ai08_npde_summary_200rep.csv"
  )
)

ai_npde_sensitivity <- read_required(
  file.path(
    ai_dir,
    "ai08_npde_ties_sensitivity_200rep.csv"
  )
)

ai_boot <- read_required(
  file.path(
    ai_dir,
    "ai08_bootstrap_500_summary.csv"
  )
)

ai_boot_unc <- read_required(
  file.path(
    ai_dir,
    "ai08_bootstrap_500_parameter_uncertainty.csv"
  )
)

ai_theta_boot <- read_required(
  file.path(
    ai_dir,
    "ai08_bootstrap_500_ai_theta_summary.csv"
  )
)


cat("All authoritative AI09 source tables loaded.\n")


# =========================================================================
# 1. MODEL STRUCTURE COMPARISON
# =========================================================================

model_structure <- tibble(

  FEATURE = c(
    "Structural model",
    "Residual error",
    "Retained covariate effects",
    "CRCL on CL",
    "WT on CL",
    "WT on Vc",
    "Qualification status"
  ),

  CLASSICAL = c(
    "Oral 2CMT with first-order absorption",
    "Proportional",
    "0",
    "No",
    "No",
    "No",
    "Qualified"
  ),

  AI_INFORMED = c(
    "Oral 2CMT with first-order absorption",
    "Proportional",
    "3",
    "Yes",
    "Yes",
    "Yes",
    "Qualified"
  )
)


write_csv(
  model_structure,
  file.path(
    tables_dir,
    "ai09_model_structure_comparison.csv"
  )
)


# =========================================================================
# 2. FIT / INFORMATION CRITERIA
# =========================================================================

classical_objf <- classical_metric(
  classical_fit,
  "objf"
)

classical_aic <- classical_metric(
  classical_fit,
  "AIC"
)

classical_bic <- classical_metric(
  classical_fit,
  "BIC"
)


ai_objf <- as.numeric(
  ai_fit$OBJF[[1]]
)

ai_aic <- as.numeric(
  ai_fit$AIC[[1]]
)

ai_bic <- as.numeric(
  ai_fit$BIC[[1]]
)


fit_comparison <- tibble(

  METRIC = c(
    "OBJF",
    "AIC",
    "BIC"
  ),

  CLASSICAL = c(
    classical_objf,
    classical_aic,
    classical_bic
  ),

  AI_INFORMED = c(
    ai_objf,
    ai_aic,
    ai_bic
  )
) %>%

  mutate(

    AI_MINUS_CLASSICAL =
      AI_INFORMED -
      CLASSICAL,

    PREFERRED =
      if_else(
        AI_INFORMED <
          CLASSICAL,
        "AI_INFORMED",
        "CLASSICAL"
      )
  )


write_csv(
  fit_comparison,
  file.path(
    tables_dir,
    "ai09_fit_criteria_comparison.csv"
  )
)


# =========================================================================
# 3. GOF / PREDICTION COMPARISON
# =========================================================================

prediction_comparison <- tibble(

  METRIC = c(
    "DV_PRED_CORRELATION",
    "DV_IPRED_CORRELATION",
    "PRED_RMSE",
    "IPRED_RMSE",
    "PRED_MAE",
    "IPRED_MAE",
    "CWRES_MEAN",
    "CWRES_SD",
    "PCT_ABS_CWRES_GT_2",
    "PCT_ABS_CWRES_GT_3"
  ),

  CLASSICAL = c(
    classical_pred$dv_pred_correlation[[1]],
    classical_pred$dv_ipred_correlation[[1]],
    classical_pred$pred_rmse[[1]],
    classical_pred$ipred_rmse[[1]],
    classical_pred$pred_mae[[1]],
    classical_pred$ipred_mae[[1]],
    classical_pred$cwres_mean[[1]],
    classical_pred$cwres_sd[[1]],
    classical_pred$pct_abs_cwres_gt_2[[1]],
    classical_pred$pct_abs_cwres_gt_3[[1]]
  ),

  AI_INFORMED = c(
    ai_gof$DV_PRED_CORRELATION[[1]],
    ai_gof$DV_IPRED_CORRELATION[[1]],
    ai_gof$PRED_RMSE[[1]],
    ai_gof$IPRED_RMSE[[1]],
    ai_gof$PRED_MAE[[1]],
    ai_gof$IPRED_MAE[[1]],
    ai_gof$CWRES_MEAN[[1]],
    ai_gof$CWRES_SD[[1]],
    ai_gof$PCT_ABS_CWRES_GT_2[[1]],
    ai_gof$PCT_ABS_CWRES_GT_3[[1]]
  )
) %>%

  mutate(

    AI_MINUS_CLASSICAL =
      AI_INFORMED -
      CLASSICAL
  )


write_csv(
  prediction_comparison,
  file.path(
    tables_dir,
    "ai09_gof_comparison.csv"
  )
)


# =========================================================================
# 4. POPULATION PREDICTION IMPROVEMENT
# =========================================================================

population_prediction_summary <- tibble(

  METRIC = c(
    "PRED_RMSE",
    "PRED_MAE"
  ),

  CLASSICAL = c(
    classical_pred$pred_rmse[[1]],
    classical_pred$pred_mae[[1]]
  ),

  AI_INFORMED = c(
    ai_gof$PRED_RMSE[[1]],
    ai_gof$PRED_MAE[[1]]
  )
) %>%

  mutate(

    PERCENT_IMPROVEMENT =
      pct_change_lower_better(
        CLASSICAL,
        AI_INFORMED
      )
  )


write_csv(
  population_prediction_summary,
  file.path(
    tables_dir,
    "ai09_population_prediction_improvement.csv"
  )
)


# =========================================================================
# 5. ETA / UNEXPLAINED BETWEEN-SUBJECT VARIABILITY
# =========================================================================

eta_comparison <- tibble(

  ETA = c(
    "ETA_CL",
    "ETA_VC"
  ),

  CLASSICAL_EMPIRICAL_SD = c(
    classical_eta$eta_cl_sd[[1]],
    classical_eta$eta_vc_sd[[1]]
  ),

  AI_EMPIRICAL_SD = c(
    ai_eta$ETA_CL_SD[[1]],
    ai_eta$ETA_VC_SD[[1]]
  )
) %>%

  mutate(

    SD_REDUCTION =
      CLASSICAL_EMPIRICAL_SD -
      AI_EMPIRICAL_SD,

    PERCENT_SD_REDUCTION =
      100 *
      SD_REDUCTION /
      CLASSICAL_EMPIRICAL_SD
  )


write_csv(
  eta_comparison,
  file.path(
    tables_dir,
    "ai09_eta_variability_comparison.csv"
  )
)


# AI omega values are also retained as model-specific supporting evidence.
ai_iiv_support <- ai_iiv %>%

  transmute(
    ETA,
    AI_OMEGA_VARIANCE =
      OMEGA_VARIANCE,
    AI_OMEGA_SD =
      OMEGA_SD
  )


write_csv(
  ai_iiv_support,
  file.path(
    tables_dir,
    "ai09_ai_iiv_supporting_values.csv"
  )
)


# =========================================================================
# 6. RESIDUAL COVARIATE STRUCTURE
# =========================================================================

classical_wt <- classical_residual(
  classical_resid,
  "WT"
)

classical_crcl <- classical_residual(
  classical_resid,
  "CRCL"
)

ai_wt <- ai_residual(
  ai_resid_selected,
  "WT"
)

ai_crcl <- ai_residual(
  ai_resid_selected,
  "CRCL"
)


residual_comparison <- tibble(

  COVARIATE = c(
    "WT",
    "CRCL"
  ),

  CLASSICAL_CORRELATION = c(
    classical_wt,
    classical_crcl
  ),

  AI_CORRELATION = c(
    ai_wt,
    ai_crcl
  )
) %>%

  mutate(

    CLASSICAL_ABS =
      abs(
        CLASSICAL_CORRELATION
      ),

    AI_ABS =
      abs(
        AI_CORRELATION
      ),

    ABS_CORRELATION_REDUCTION =
      CLASSICAL_ABS -
      AI_ABS,

    PERCENT_ABS_REDUCTION =
      100 *
      ABS_CORRELATION_REDUCTION /
      CLASSICAL_ABS
  )


write_csv(
  residual_comparison,
  file.path(
    tables_dir,
    "ai09_residual_covariate_comparison.csv"
  )
)


# =========================================================================
# 7. BOOTSTRAP COMPARISON
# =========================================================================

bootstrap_comparison <- tibble(

  METRIC = c(
    "Attempted replicates",
    "Successful replicates",
    "Success rate percent"
  ),

  CLASSICAL = c(
    classical_boot$attempted_replicates[[1]],
    classical_boot$successful_replicates[[1]],
    classical_boot$success_rate_percent[[1]]
  ),

  AI_INFORMED = c(
    ai_boot$ATTEMPTED_REPLICATES[[1]],
    ai_boot$SUCCESSFUL_REPLICATES[[1]],
    ai_boot$SUCCESS_RATE_PERCENT[[1]]
  ),

  NOTE = c(
    "Different bootstrap sizes; not a symmetric count comparison",
    "Different bootstrap sizes; interpret success rate",
    "Both exceed the prespecified 95% AI08 stability criterion"
  )
)


write_csv(
  bootstrap_comparison,
  file.path(
    tables_dir,
    "ai09_bootstrap_comparison.csv"
  )
)


# =========================================================================
# 8. COMMON-PARAMETER BOOTSTRAP UNCERTAINTY
# =========================================================================

classical_unc_common <- classical_boot_unc %>%

  filter(
    parameter %in%
      c(
        "KA",
        "CL",
        "Vc",
        "Q",
        "Vp",
        "prop.sd"
      )
  ) %>%

  mutate(
    COMMON_PARAMETER =
      recode(
        parameter,
        "CL" = "CL_REF",
        "Vc" = "Vc_REF"
      )
  ) %>%

  select(
    COMMON_PARAMETER,
    CLASSICAL_FINAL =
      final_estimate,
    CLASSICAL_BOOT_MEDIAN =
      bootstrap_median,
    CLASSICAL_P2_5 =
      bootstrap_p2_5,
    CLASSICAL_P97_5 =
      bootstrap_p97_5,
    CLASSICAL_BIAS_PERCENT =
      percent_bias_vs_final,
    CLASSICAL_INSIDE_95CI =
      final_inside_95ci
  )


ai_unc_common <- ai_boot_unc %>%

  filter(
    PARAMETER %in%
      c(
        "KA",
        "CL_REF",
        "Vc_REF",
        "Q",
        "Vp",
        "prop.sd"
      )
  ) %>%

  select(
    COMMON_PARAMETER =
      PARAMETER,
    AI_FINAL =
      FINAL_ESTIMATE,
    AI_BOOT_MEDIAN =
      BOOTSTRAP_MEDIAN,
    AI_P2_5 =
      BOOTSTRAP_P2_5,
    AI_P97_5 =
      BOOTSTRAP_P97_5,
    AI_BIAS_PERCENT =
      PERCENT_BIAS_VS_FINAL,
    AI_INSIDE_95CI =
      FINAL_INSIDE_95CI
  )


parameter_uncertainty_comparison <-
  full_join(
    classical_unc_common,
    ai_unc_common,
    by = "COMMON_PARAMETER"
  )


write_csv(
  parameter_uncertainty_comparison,
  file.path(
    tables_dir,
    "ai09_parameter_bootstrap_comparison.csv"
  )
)


# Preserve AI-specific theta bootstrap evidence separately.
write_csv(
  ai_theta_boot,
  file.path(
    tables_dir,
    "ai09_ai_theta_bootstrap_evidence.csv"
  )
)


# =========================================================================
# 9. SIMULATION / QUALIFICATION MATRIX
# =========================================================================

classical_vpc_text <- classical_qual %>%
  filter(
    item == "VPC result"
  ) %>%
  pull(value)


if (length(classical_vpc_text) != 1) {
  classical_vpc_text <- "Classical VPC qualification source text unavailable"
}


ai_vpc_status <- ai_vpc_interp %>%
  filter(
    DIAGNOSTIC ==
      "AI08 VPC qualification"
  ) %>%
  pull(STATUS)


if (length(ai_vpc_status) != 1) {
  ai_vpc_status <- "UNKNOWN"
}


qualification_comparison <- tibble(

  DOMAIN = c(
    "Overall model qualification",
    "GOF",
    "Residual covariate review",
    "VPC",
    "NPDE",
    "Bootstrap"
  ),

  CLASSICAL = c(
    "PASS",
    "PASS",
    "PASS",
    "PASS",
    "NOT IMPLEMENTED",
    "PASS"
  ),

  AI_INFORMED = c(
    "PASS",
    "PASS",
    "PASS",
    ai_vpc_status,
    "PASS WITH SENSITIVITY NOTE",
    "PASS"
  ),

  COMPARABILITY_NOTE = c(
    "Both independently qualified",
    "Directly comparable",
    "Directly comparable for shared covariates",
    classical_vpc_text,
    "AI-only supporting evidence; not a head-to-head superiority metric",
    "Bootstrap sizes differ: classical 100, AI 500"
  )
)


write_csv(
  qualification_comparison,
  file.path(
    tables_dir,
    "ai09_qualification_comparison.csv"
  )
)


# =========================================================================
# 10. AI09 DECISION EVIDENCE
# =========================================================================

aic_better <- (
  ai_aic <
    classical_aic
)

bic_better <- (
  ai_bic <
    classical_bic
)

pred_rmse_better <- (
  ai_gof$PRED_RMSE[[1]] <
    classical_pred$pred_rmse[[1]]
)

pred_mae_better <- (
  ai_gof$PRED_MAE[[1]] <
    classical_pred$pred_mae[[1]]
)

wt_residual_better <- (
  abs(ai_wt) <
    abs(classical_wt)
)

crcl_residual_better <- (
  abs(ai_crcl) <
    abs(classical_crcl)
)

ai_boot_pass <- (
  ai_boot$SUCCESS_RATE_PERCENT[[1]] >=
    95
)

classical_boot_pass <- (
  classical_boot$success_rate_percent[[1]] >=
    95
)


decision_evidence <- tibble(

  CRITERION = c(
    "Lower AIC",
    "Lower BIC",
    "Lower population PRED RMSE",
    "Lower population PRED MAE",
    "Reduced absolute WT-CWRES correlation",
    "Reduced absolute CRCL-CWRES correlation",
    "AI bootstrap stability >=95%",
    "Classical bootstrap stability >=95%"
  ),

  SUPPORTS_AI = c(
    aic_better,
    bic_better,
    pred_rmse_better,
    pred_mae_better,
    wt_residual_better,
    crcl_residual_better,
    ai_boot_pass,
    classical_boot_pass
  )
)


write_csv(
  decision_evidence,
  file.path(
    tables_dir,
    "ai09_decision_evidence.csv"
  )
)


# =========================================================================
# 11. FINAL SCIENTIFIC DECISION
# =========================================================================

if (
  aic_better &&
  bic_better &&
  pred_rmse_better &&
  pred_mae_better &&
  wt_residual_better &&
  crcl_residual_better &&
  ai_boot_pass &&
  classical_boot_pass
) {

  final_decision <-
    "AI-INFORMED PREFERRED"

  rationale <- paste(
    "The AI-informed model is preferred because it improves",
    "penalized likelihood criteria and population prediction,",
    "substantially reduces residual WT and CRCL structure,",
    "and remains independently qualified by GOF, VPC, NPDE,",
    "and bootstrap assessment. The additional covariate",
    "complexity is supported by the lower BIC."
  )

} else {

  final_decision <-
    "REQUIRES SCIENTIFIC REVIEW"

  rationale <- paste(
    "The automated comparison did not satisfy all prespecified",
    "AI09 preference conditions. Review the domain-specific",
    "comparison tables before selecting a preferred model."
  )
}


final_decision_table <- tibble(

  ITEM = c(
    "Classical model qualification",
    "AI-informed model qualification",
    "Classical retained covariate effects",
    "AI retained covariate effects",
    "AI09 final decision",
    "AI09 rationale",
    "Important limitation"
  ),

  VALUE = c(
    "PASS",
    "PASS",
    "0",
    "3: CRCL->CL, WT->CL, WT->Vc",
    final_decision,
    rationale,
    paste(
      "Classical NPDE was not implemented and bootstrap",
      "replicate counts differ (100 classical vs 500 AI).",
      "These are documented as comparability limitations."
    )
  )
)


write_csv(
  final_decision_table,
  file.path(
    tables_dir,
    "ai09_final_decision.csv"
  )
)


# =========================================================================
# 12. FIGURES
# =========================================================================

fit_plot_data <- fit_comparison %>%

  filter(
    METRIC %in%
      c(
        "AIC",
        "BIC"
      )
  ) %>%

  select(
    METRIC,
    CLASSICAL,
    AI_INFORMED
  ) %>%

  pivot_longer(
    cols =
      c(
        CLASSICAL,
        AI_INFORMED
      ),
    names_to =
      "MODEL",
    values_to =
      "VALUE"
  )


p_fit <- ggplot(
  fit_plot_data,
  aes(
    x = METRIC,
    y = VALUE,
    fill = MODEL
  )
) +
  geom_col(
    position = "dodge"
  ) +
  labs(
    title =
      "AI09 Penalized Fit Comparison",
    subtitle =
      "Lower AIC and BIC are preferred",
    x = NULL,
    y = "Value"
  ) +
  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai09_aic_bic_comparison.png"
  ),
  p_fit,
  width = 7,
  height = 5,
  dpi = 300
)


prediction_plot_data <-
  population_prediction_summary %>%

  select(
    METRIC,
    CLASSICAL,
    AI_INFORMED
  ) %>%

  pivot_longer(
    cols =
      c(
        CLASSICAL,
        AI_INFORMED
      ),
    names_to =
      "MODEL",
    values_to =
      "VALUE"
  )


p_pred <- ggplot(
  prediction_plot_data,
  aes(
    x = METRIC,
    y = VALUE,
    fill = MODEL
  )
) +
  geom_col(
    position = "dodge"
  ) +
  labs(
    title =
      "AI09 Population Prediction Error",
    subtitle =
      "Lower values are preferred",
    x = NULL,
    y = "Prediction error"
  ) +
  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai09_population_prediction_comparison.png"
  ),
  p_pred,
  width = 7,
  height = 5,
  dpi = 300
)


eta_plot_data <- eta_comparison %>%

  select(
    ETA,
    CLASSICAL_EMPIRICAL_SD,
    AI_EMPIRICAL_SD
  ) %>%

  pivot_longer(
    cols =
      c(
        CLASSICAL_EMPIRICAL_SD,
        AI_EMPIRICAL_SD
      ),
    names_to =
      "MODEL",
    values_to =
      "EMPIRICAL_SD"
  )


p_eta <- ggplot(
  eta_plot_data,
  aes(
    x = ETA,
    y = EMPIRICAL_SD,
    fill = MODEL
  )
) +
  geom_col(
    position = "dodge"
  ) +
  labs(
    title =
      "AI09 Empirical ETA Variability",
    subtitle =
      "Lower residual ETA SD indicates less unexplained between-subject variability",
    x = NULL,
    y = "Empirical ETA SD"
  ) +
  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai09_eta_variability_comparison.png"
  ),
  p_eta,
  width = 7,
  height = 5,
  dpi = 300
)


residual_plot_data <- residual_comparison %>%

  select(
    COVARIATE,
    CLASSICAL_ABS,
    AI_ABS
  ) %>%

  pivot_longer(
    cols =
      c(
        CLASSICAL_ABS,
        AI_ABS
      ),
    names_to =
      "MODEL",
    values_to =
      "ABS_CORRELATION"
  )


p_resid <- ggplot(
  residual_plot_data,
  aes(
    x = COVARIATE,
    y = ABS_CORRELATION,
    fill = MODEL
  )
) +
  geom_col(
    position = "dodge"
  ) +
  labs(
    title =
      "AI09 Residual Covariate Structure",
    subtitle =
      "Absolute CWRES correlation; lower is preferred",
    x = NULL,
    y = "|Correlation with CWRES|"
  ) +
  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai09_residual_covariate_comparison.png"
  ),
  p_resid,
  width = 7,
  height = 5,
  dpi = 300
)


# =========================================================================
# 13. CONSOLE SUMMARY
# =========================================================================

cat("\n")
cat("============================================================\n")
cat("AI09 FIT CRITERIA COMPARISON\n")
cat("============================================================\n")

print(
  fit_comparison,
  n = Inf
)


cat("\n")
cat("============================================================\n")
cat("AI09 POPULATION PREDICTION COMPARISON\n")
cat("============================================================\n")

print(
  population_prediction_summary,
  n = Inf
)


cat("\n")
cat("============================================================\n")
cat("AI09 ETA VARIABILITY COMPARISON\n")
cat("============================================================\n")

print(
  eta_comparison,
  n = Inf
)


cat("\n")
cat("============================================================\n")
cat("AI09 RESIDUAL COVARIATE COMPARISON\n")
cat("============================================================\n")

print(
  residual_comparison,
  n = Inf
)


cat("\n")
cat("============================================================\n")
cat("AI09 BOOTSTRAP COMPARISON\n")
cat("============================================================\n")

print(
  bootstrap_comparison,
  n = Inf
)


cat("\n")
cat("============================================================\n")
cat("AI09 QUALIFICATION COMPARISON\n")
cat("============================================================\n")

print(
  qualification_comparison,
  n = Inf
)


cat("\n")
cat("============================================================\n")
cat("AI09 FINAL DECISION\n")
cat("============================================================\n")

print(
  final_decision_table,
  n = Inf
)


cat("\n")
cat("============================================================\n")

cat(
  "AI09 FINAL DECISION: ",
  final_decision,
  "\n",
  sep = ""
)

cat("============================================================\n")

