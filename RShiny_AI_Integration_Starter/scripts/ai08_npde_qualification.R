
suppressPackageStartupMessages({
  library(npde)
  library(dplyr)
  library(readr)
  library(tibble)
  library(ggplot2)
})

cat("\n")
cat("============================================================\n")
cat("AI08 NPDE QUALIFICATION\n")
cat("200 EXISTING VALIDATED PK SIMULATIONS\n")
cat("NO NEW PK SIMULATIONS\n")
cat("============================================================\n\n")


# =========================================================================
# PATHS
# =========================================================================

event_file <- file.path(
  "..",
  "Model_Validation",
  "Oral_2CMT",
  "07_Final_Model_Qualification",
  "Results",
  "oral_2cmt_qualified_final_event_data_full_covariates.csv"
)

sim_file <- paste0(
  "projects/oral_ai_validation/results/",
  "08_AI_Model_Qualification/VPC/",
  "ai08_vpc_simulated_data_200rep.rds"
)

result_dir <- paste0(
  "projects/oral_ai_validation/results/",
  "08_AI_Model_Qualification"
)

tables_dir <- file.path(
  result_dir,
  "Tables"
)

figures_dir <- file.path(
  result_dir,
  "Figures"
)

npde_dir <- file.path(
  result_dir,
  "NPDE"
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
  npde_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


# =========================================================================
# OBSERVED DATA
# =========================================================================

event_data <- read_csv(
  event_file,
  show_col_types = FALSE
)

obs <- event_data %>%
  filter(
    EVID == 0,
    !is.na(DV)
  ) %>%
  transmute(
    ID = as.integer(ID),
    TIME = as.numeric(TIME),
    DV = as.numeric(DV)
  ) %>%
  arrange(
    ID,
    TIME
  )


if (nrow(obs) != 700) {
  stop(
    "Expected 700 observations; found ",
    nrow(obs)
  )
}


# =========================================================================
# EXISTING 200-REPLICATE SIMULATION DATA
# =========================================================================

if (!file.exists(sim_file)) {
  stop(
    "Validated VPC simulation file missing: ",
    sim_file
  )
}

sim_source <- readRDS(
  sim_file
) %>%
  mutate(
    SIM_ID = as.integer(SIM_ID),
    ID = as.integer(ID),
    TIME = as.numeric(TIME),
    DV_SIM = as.numeric(DV_SIM)
  ) %>%
  arrange(
    SIM_ID,
    ID,
    TIME
  )


if (
  n_distinct(sim_source$SIM_ID) != 200 ||
  nrow(sim_source) != 140000
) {
  stop(
    "Expected 200 x 700 = 140,000 simulation rows."
  )
}


# =========================================================================
# DESIGN QC
# =========================================================================

obs_design <- obs %>%
  select(
    ID,
    TIME
  )


design_qc <- sim_source %>%
  group_by(
    SIM_ID
  ) %>%
  group_split() %>%
  lapply(
    function(x) {

      sim_design <- x %>%
        ungroup() %>%
        select(
          ID,
          TIME
        )

      identical(
        obs_design,
        sim_design
      )
    }
  ) %>%
  unlist()


cat("DESIGN QC\n")
cat("---------\n")

cat(
  "Replicates matching observed design: ",
  sum(design_qc),
  " / 200\n",
  sep = ""
)


if (!all(design_qc)) {
  stop(
    "One or more simulation replicates do not match observed ID/TIME design."
  )
}


# =========================================================================
# INPUT FORMAT FOR npde
# =========================================================================

obs_npde <- data.frame(
  ID = obs$ID,
  TIME = obs$TIME,
  DV = obs$DV
)


sim_npde <- data.frame(
  ID = sim_source$ID,
  TIME = sim_source$TIME,
  DV_SIM = sim_source$DV_SIM
)


# =========================================================================
# HELPER: EXTRACT NPDE RESULTS
# =========================================================================

extract_npde <- function(object) {

  res <- as.data.frame(
    object["results"]["res"]
  )

  if (!"npde" %in% names(res)) {
    stop(
      "NPDE result column not found."
    )
  }

  res
}


# =========================================================================
# HELPER: EXTRACT GOF
# =========================================================================

extract_gof <- function(object) {

  x <- npde::gof.test(
    object,
    verbose = FALSE
  )

  p_values <- x$p.value

  names(p_values) <- trimws(
    names(p_values)
  )

  tibble(
    NPDE_MEAN = as.numeric(
      x$mean
    ),

    NPDE_SE_MEAN = as.numeric(
      x$se.mean
    ),

    NPDE_VARIANCE = as.numeric(
      x$var
    ),

    NPDE_SE_VARIANCE = as.numeric(
      x$se.var
    ),

    NPDE_SKEWNESS = as.numeric(
      x$skewness
    ),

    NPDE_KURTOSIS = as.numeric(
      x$kurtosis
    ),

    P_MEAN = as.numeric(
      p_values[
        "t-test"
      ]
    ),

    P_VARIANCE = as.numeric(
      p_values[
        "Fisher variance test"
      ]
    ),

    P_NORMALITY = as.numeric(
      p_values[
        "SW test of normality"
      ]
    ),

    P_GLOBAL = as.numeric(
      p_values[
        "Global test"
      ]
    ),

    N_OBSERVATIONS = as.integer(
      x$nobs
    )
  )
}


# =========================================================================
# PRIMARY NPDE
# ties = FALSE
# =========================================================================

cat("\n")
cat("============================================================\n")
cat("PRIMARY NPDE: ties = FALSE\n")
cat("============================================================\n")


set.seed(
  20260816L
)


npde_primary <- npde::autonpde(

  namobs = obs_npde,

  namsim = sim_npde,

  iid = "ID",

  ix = "TIME",

  iy = "DV",

  boolsave = FALSE,

  calc.npde = TRUE,

  calc.npd = FALSE,

  cens.method = "omit",

  decorr.method = "cholesky",

  ties = FALSE,

  verbose = FALSE
)


primary_results <- extract_npde(
  npde_primary
)


if (
  nrow(primary_results) != 700 ||
  any(!is.finite(primary_results$npde))
) {
  stop(
    "Primary NPDE did not produce 700 finite values."
  )
}


primary_gof <- extract_gof(
  npde_primary
) %>%
  mutate(
    ANALYSIS = "PRIMARY_TIES_FALSE",
    .before = 1
  )


cat("\nPRIMARY NPDE GOF\n")
cat("----------------\n")

print(
  primary_gof
)


# =========================================================================
# SENSITIVITY NPDE
# ties = TRUE
# =========================================================================

cat("\n")
cat("============================================================\n")
cat("SENSITIVITY NPDE: ties = TRUE\n")
cat("============================================================\n")


set.seed(
  20260816L
)


npde_ties <- npde::autonpde(

  namobs = obs_npde,

  namsim = sim_npde,

  iid = "ID",

  ix = "TIME",

  iy = "DV",

  boolsave = FALSE,

  calc.npde = TRUE,

  calc.npd = FALSE,

  cens.method = "omit",

  decorr.method = "cholesky",

  ties = TRUE,

  verbose = FALSE
)


ties_results <- extract_npde(
  npde_ties
)


if (
  nrow(ties_results) != 700 ||
  any(!is.finite(ties_results$npde))
) {
  stop(
    "Sensitivity NPDE did not produce 700 finite values."
  )
}


ties_gof <- extract_gof(
  npde_ties
) %>%
  mutate(
    ANALYSIS = "SENSITIVITY_TIES_TRUE",
    .before = 1
  )


cat("\nSENSITIVITY NPDE GOF\n")
cat("--------------------\n")

print(
  ties_gof
)


# =========================================================================
# COMBINE PRIMARY RESULTS WITH OBSERVATION DESIGN
# =========================================================================

diagnostic_data <- bind_cols(
  obs,
  primary_results %>%
    select(
      any_of(
        c(
          "ypred",
          "ycomp",
          "pd",
          "ydobs",
          "npde"
        )
      )
    )
)


# =========================================================================
# PRIMARY NPDE SUMMARY
# =========================================================================

primary_summary <- diagnostic_data %>%
  summarise(

    N = n(),

    MEAN = mean(
      npde
    ),

    SD = sd(
      npde
    ),

    VARIANCE = var(
      npde
    ),

    MEDIAN = median(
      npde
    ),

    MIN = min(
      npde
    ),

    MAX = max(
      npde
    ),

    N_ABS_GT_2 = sum(
      abs(npde) > 2
    ),

    PCT_ABS_GT_2 =
      100 *
      mean(
        abs(npde) > 2
      ),

    N_ABS_GT_3 = sum(
      abs(npde) > 3
    ),

    PCT_ABS_GT_3 =
      100 *
      mean(
        abs(npde) > 3
      )
  )


cat("\n")
cat("PRIMARY NPDE SUMMARY\n")
cat("--------------------\n")

print(
  primary_summary
)


# =========================================================================
# NPDE BY TIME
# =========================================================================

npde_by_time <- diagnostic_data %>%
  group_by(
    TIME
  ) %>%
  summarise(

    N = n(),

    NPDE_MEAN =
      mean(npde),

    NPDE_SD =
      sd(npde),

    NPDE_MEDIAN =
      median(npde),

    PCT_ABS_GT_2 =
      100 *
      mean(
        abs(npde) > 2
      ),

    .groups = "drop"
  )


cat("\n")
cat("NPDE BY TIME\n")
cat("------------\n")

print(
  npde_by_time,
  n = Inf
)


# =========================================================================
# TREND / CORRELATION DIAGNOSTICS
# =========================================================================

trend_summary <- tibble(

  NPDE_TIME_CORRELATION =
    cor(
      diagnostic_data$npde,
      diagnostic_data$TIME,
      method = "spearman"
    ),

  NPDE_PREDICTION_CORRELATION =
    cor(
      diagnostic_data$npde,
      diagnostic_data$ypred,
      method = "spearman"
    )
)


cat("\n")
cat("NPDE TREND SUMMARY\n")
cat("------------------\n")

print(
  trend_summary
)


# =========================================================================
# TIES SENSITIVITY
# =========================================================================

sensitivity_summary <- bind_rows(
  primary_gof,
  ties_gof
)


cat("\n")
cat("NPDE TIES SENSITIVITY SUMMARY\n")
cat("-----------------------------\n")

print(
  sensitivity_summary,
  width = Inf
)


# =========================================================================
# SAVE TABLES
# =========================================================================

write_csv(
  diagnostic_data,
  file.path(
    tables_dir,
    "ai08_npde_results_200rep.csv"
  )
)

write_csv(
  primary_summary,
  file.path(
    tables_dir,
    "ai08_npde_summary_200rep.csv"
  )
)

write_csv(
  npde_by_time,
  file.path(
    tables_dir,
    "ai08_npde_by_time_200rep.csv"
  )
)

write_csv(
  trend_summary,
  file.path(
    tables_dir,
    "ai08_npde_trend_summary_200rep.csv"
  )
)

write_csv(
  sensitivity_summary,
  file.path(
    tables_dir,
    "ai08_npde_ties_sensitivity_200rep.csv"
  )
)


saveRDS(
  npde_primary,
  file.path(
    npde_dir,
    "AI_CUMULATIVE_NPDE_200rep_primary.rds"
  )
)

saveRDS(
  npde_ties,
  file.path(
    npde_dir,
    "AI_CUMULATIVE_NPDE_200rep_ties_sensitivity.rds"
  )
)


# =========================================================================
# FIGURE 1: HISTOGRAM
# =========================================================================

p_hist <- ggplot(
  diagnostic_data,
  aes(
    x = npde
  )
) +

  geom_histogram(
    aes(
      y = after_stat(density)
    ),
    bins = 30
  ) +

  stat_function(
    fun = dnorm,
    args = list(
      mean = 0,
      sd = 1
    )
  ) +

  geom_vline(
    xintercept = 0,
    linetype = "dashed"
  ) +

  labs(
    title = "AI-Informed Model: NPDE Distribution",
    subtitle = "200 simulations; ties = FALSE",
    x = "NPDE",
    y = "Density"
  ) +

  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai08_npde_histogram.png"
  ),
  p_hist,
  width = 6,
  height = 5,
  dpi = 300
)


# =========================================================================
# FIGURE 2: QQ PLOT
# =========================================================================

p_qq <- ggplot(
  diagnostic_data,
  aes(
    sample = npde
  )
) +

  stat_qq() +

  stat_qq_line() +

  labs(
    title = "AI-Informed Model: NPDE QQ Plot",
    subtitle = "Reference distribution N(0,1)",
    x = "Theoretical Normal Quantiles",
    y = "Observed NPDE Quantiles"
  ) +

  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai08_npde_qq.png"
  ),
  p_qq,
  width = 6,
  height = 5,
  dpi = 300
)


# =========================================================================
# FIGURE 3: NPDE VS TIME
# =========================================================================

p_time <- ggplot(
  diagnostic_data,
  aes(
    x = TIME,
    y = npde
  )
) +

  geom_point(
    alpha = 0.4
  ) +

  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +

  geom_hline(
    yintercept = c(
      -2,
      2
    ),
    linetype = "dotted"
  ) +

  geom_smooth(
    method = "loess",
    se = TRUE
  ) +

  labs(
    title = "AI-Informed Model: NPDE vs Time",
    x = "Time",
    y = "NPDE"
  ) +

  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai08_npde_vs_time.png"
  ),
  p_time,
  width = 7,
  height = 5,
  dpi = 300
)


# =========================================================================
# FIGURE 4: NPDE VS POPULATION PREDICTION
# =========================================================================

p_pred <- ggplot(
  diagnostic_data,
  aes(
    x = ypred,
    y = npde
  )
) +

  geom_point(
    alpha = 0.4
  ) +

  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +

  geom_hline(
    yintercept = c(
      -2,
      2
    ),
    linetype = "dotted"
  ) +

  geom_smooth(
    method = "loess",
    se = TRUE
  ) +

  labs(
    title = "AI-Informed Model: NPDE vs Prediction",
    x = "Simulation-Based Population Prediction",
    y = "NPDE"
  ) +

  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai08_npde_vs_prediction.png"
  ),
  p_pred,
  width = 7,
  height = 5,
  dpi = 300
)


# =========================================================================
# AUDIT
# =========================================================================

audit <- tibble(

  MODEL =
    "AI_CUMULATIVE",

  NPDE_ENGINE =
    "CRAN_npde",

  NPDE_PACKAGE_VERSION =
    as.character(
      packageVersion("npde")
    ),

  SIMULATIONS_USED =
    200L,

  OBSERVATIONS =
    700L,

  NEW_PK_SIMULATIONS_PERFORMED =
    FALSE,

  DESIGN_MATCHED =
    all(design_qc),

  PRIMARY_TIES =
    FALSE,

  SENSITIVITY_TIES =
    TRUE,

  PRIMARY_NPDE_FINITE =
    all(
      is.finite(
        diagnostic_data$npde
      )
    )
)


write_csv(
  audit,
  file.path(
    tables_dir,
    "ai08_npde_qualification_audit.csv"
  )
)


cat("\n")
cat("NPDE AUDIT\n")
cat("----------\n")

print(
  audit
)


cat("\n")
cat("============================================================\n")
cat("AI08 NPDE 200-REPLICATE ASSESSMENT COMPLETE\n")
cat("NO NEW PK SIMULATIONS PERFORMED\n")
cat("QUALIFICATION INTERPRETATION REQUIRED\n")
cat("============================================================\n")

