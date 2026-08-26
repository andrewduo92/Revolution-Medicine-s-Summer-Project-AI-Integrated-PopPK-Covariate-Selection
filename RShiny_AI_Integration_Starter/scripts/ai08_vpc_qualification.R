
suppressPackageStartupMessages({
  library(rxode2)
  library(dplyr)
  library(readr)
  library(purrr)
  library(tibble)
  library(ggplot2)
})

cat("\n")
cat("============================================================\n")
cat("AI08 FINAL VPC QUALIFICATION - 200 REPLICATES\n")
cat("============================================================\n\n")


# =========================================================================
# SETTINGS
# =========================================================================

N_VPC <- 200L
VPC_SEED <- 20260706L

if ("setRxThreads" %in% getNamespaceExports("rxode2")) {
  rxode2::setRxThreads(1)
}


# =========================================================================
# PATHS
# =========================================================================

fit_file <- paste0(
  "projects/oral_ai_validation/results/",
  "07_AI_NLME_Refit/Fits/",
  "AI_CUMULATIVE.rds"
)

model_file <- paste0(
  "projects/oral_ai_validation/results/",
  "07_AI_NLME_Refit/Models/",
  "AI_CUMULATIVE_model.txt"
)

event_file <- file.path(
  "..",
  "Model_Validation",
  "Oral_2CMT",
  "07_Final_Model_Qualification",
  "Results",
  "oral_2cmt_qualified_final_event_data_full_covariates.csv"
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

vpc_dir <- file.path(
  result_dir,
  "VPC"
)

dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(vpc_dir, recursive = TRUE, showWarnings = FALSE)

simulation_file <- file.path(
  vpc_dir,
  "ai08_vpc_simulated_data_200rep.rds"
)


# =========================================================================
# LOAD FIT
# =========================================================================

if (!file.exists(fit_file)) {
  stop("AI cumulative fit missing: ", fit_file)
}

if (!file.exists(model_file)) {
  stop("AI cumulative model snapshot missing: ", model_file)
}

if (!file.exists(event_file)) {
  stop("Event data missing: ", event_file)
}

fit <- readRDS(fit_file)

if (!inherits(fit, "nlmixr2FitCore")) {
  stop("AI_CUMULATIVE.rds is not an nlmixr2 fit.")
}

fixed <- nlmixr2est::fixef(fit)

required_fixed <- c(
  "tka",
  "tcl",
  "tvc",
  "tq",
  "tvp",
  "prop.sd",
  "theta_crcl_cl",
  "theta_wt_cl",
  "theta_wt_vc"
)

missing_fixed <- setdiff(
  required_fixed,
  names(fixed)
)

if (length(missing_fixed) > 0) {
  stop(
    "Missing fixed effects: ",
    paste(missing_fixed, collapse = ", ")
  )
}


# =========================================================================
# EXTRACT CENTERING REFERENCES
# =========================================================================

model_text <- paste(
  readLines(model_file),
  collapse = " "
)

extract_reference <- function(variable) {

  pattern <- paste0(
    variable,
    "\\s*/\\s*([0-9]+(?:\\.[0-9]+)?)"
  )

  match_object <- regexec(
    pattern,
    model_text,
    perl = TRUE
  )

  matched <- regmatches(
    model_text,
    match_object
  )[[1]]

  if (length(matched) < 2) {
    stop(
      "Could not extract reference for ",
      variable
    )
  }

  as.numeric(matched[[2]])
}

crcl_ref <- extract_reference("CRCL")
wt_ref <- extract_reference("WT")


# =========================================================================
# EVENT DATA
# =========================================================================

event_data <- read_csv(
  event_file,
  show_col_types = FALSE
) %>%
  mutate(
    ID = as.integer(ID),
    TIME = as.numeric(TIME),
    EVID = as.integer(EVID),
    AMT = as.numeric(AMT),
    DV = as.numeric(DV),
    WT = as.numeric(WT),
    CRCL = as.numeric(CRCL)
  )


dose_records <- event_data %>%
  filter(
    EVID == 1,
    !is.na(AMT),
    AMT > 0
  )

dose_values <- sort(
  unique(dose_records$AMT)
)

if (length(dose_values) != 1) {
  stop(
    "Expected one common dose; found: ",
    paste(dose_values, collapse = ", ")
  )
}

dose_amount <- dose_values[[1]]


observed_data <- event_data %>%
  filter(
    EVID == 0,
    !is.na(DV)
  ) %>%
  select(
    ID,
    TIME,
    DV
  )


sampling_times <- sort(
  unique(observed_data$TIME)
)


subjects <- event_data %>%
  group_by(ID) %>%
  summarise(
    WT = first(WT[!is.na(WT)]),
    CRCL = first(CRCL[!is.na(CRCL)]),
    .groups = "drop"
  ) %>%
  arrange(ID)


if (
  nrow(subjects) != 100 ||
  nrow(observed_data) != 700 ||
  length(sampling_times) != 7 ||
  anyNA(subjects$WT) ||
  anyNA(subjects$CRCL)
) {
  stop("AI08 VPC input QC failed.")
}


# =========================================================================
# FITTED MODEL PARAMETERS
# =========================================================================

KA <- exp(unname(fixed["tka"]))
Q <- exp(unname(fixed["tq"]))
Vp <- exp(unname(fixed["tvp"]))

tcl <- unname(fixed["tcl"])
tvc <- unname(fixed["tvc"])

prop_sd <- unname(
  fixed["prop.sd"]
)

theta_crcl_cl <- unname(
  fixed["theta_crcl_cl"]
)

theta_wt_cl <- unname(
  fixed["theta_wt_cl"]
)

theta_wt_vc <- unname(
  fixed["theta_wt_vc"]
)


subjects <- subjects %>%
  mutate(

    CL_TYP =
      exp(tcl) *
      (CRCL / crcl_ref)^theta_crcl_cl *
      (WT / wt_ref)^theta_wt_cl,

    VC_TYP =
      exp(tvc) *
      (WT / wt_ref)^theta_wt_vc
  )


# =========================================================================
# OMEGA
# =========================================================================

omega <- as.matrix(
  fit$omega
)

omega <- omega[
  c("eta_cl", "eta_vc"),
  c("eta_cl", "eta_vc"),
  drop = FALSE
]

if (
  any(!is.finite(omega)) ||
  any(diag(omega) < 0)
) {
  stop("Invalid omega matrix.")
}

cat("Omega used for VPC:\n")
print(omega)


# =========================================================================
# ETA SIMULATION
# =========================================================================

draw_eta <- function(n) {

  z <- matrix(
    rnorm(n * 2),
    nrow = n,
    ncol = 2
  )

  eta <- z %*% chol(omega)

  eta <- as.data.frame(eta)

  names(eta) <- c(
    "ETA_CL_SIM",
    "ETA_VC_SIM"
  )

  eta
}


# =========================================================================
# STRUCTURAL MODEL
# =========================================================================

oral_2cmt_sim_model <- rxode2({

  cp = centr / Vc

  d/dt(depot) =
    -KA * depot

  d/dt(centr) =
    KA * depot -
    CL * cp -
    Q * cp +
    Q * peri / Vp

  d/dt(peri) =
    Q * cp -
    Q * peri / Vp
})


simulation_events <- eventTable() |>
  add.dosing(
    dose = dose_amount,
    start.time = 0,
    dosing.to = "depot"
  ) |>
  add.sampling(
    sampling_times
  )


# =========================================================================
# ONE VPC REPLICATE
# =========================================================================

simulate_one_replicate <- function(sim_id) {

  eta_df <- draw_eta(
    nrow(subjects)
  )

  subject_sim <- bind_cols(
    subjects,
    eta_df
  ) %>%
    mutate(

      CL_SIM =
        CL_TYP *
        exp(ETA_CL_SIM),

      VC_SIM =
        VC_TYP *
        exp(ETA_VC_SIM)
    )


  map_dfr(
    seq_len(nrow(subject_sim)),
    function(i) {

      s <- subject_sim[
        i,
        ,
        drop = FALSE
      ]

      solved <- rxSolve(
        oral_2cmt_sim_model,
        simulation_events,
        params = c(
          KA = KA,
          CL = s$CL_SIM[[1]],
          Vc = s$VC_SIM[[1]],
          Q = Q,
          Vp = Vp
        ),
        inits = c(
          depot = 0,
          centr = 0,
          peri = 0
        )
      ) %>%
        as.data.frame()


      solved <- solved[
        solved$time %in% sampling_times,
        ,
        drop = FALSE
      ]

      solved <- solved[
        !duplicated(solved$time),
        ,
        drop = FALSE
      ]

      solved <- solved[
        match(
          sampling_times,
          solved$time
        ),
        ,
        drop = FALSE
      ]


      if (
        nrow(solved) != length(sampling_times) ||
        anyNA(solved$cp)
      ) {
        stop(
          "Simulation recovery failed: replicate ",
          sim_id,
          ", ID ",
          s$ID[[1]]
        )
      }


      epsilon <- rnorm(
        length(sampling_times),
        mean = 0,
        sd = prop_sd
      )

      dv_sim <- solved$cp *
        (1 + epsilon)

      dv_sim <- pmax(
        dv_sim,
        0
      )


      tibble(
        SIM_ID = sim_id,
        ID = s$ID[[1]],
        TIME = sampling_times,
        PRED_SIM = solved$cp,
        DV_SIM = dv_sim
      )
    }
  )
}


# =========================================================================
# RUN / LOAD 200 VPC REPLICATES
# =========================================================================

if (file.exists(simulation_file)) {

  cat(
    "\nExisting 200-replicate simulation file found.\n"
  )

  vpc_simulated_data <- readRDS(
    simulation_file
  )

  existing_reps <- n_distinct(
    vpc_simulated_data$SIM_ID
  )

  if (existing_reps != N_VPC) {
    stop(
      "Existing VPC file contains ",
      existing_reps,
      " replicates instead of ",
      N_VPC,
      ". Remove it intentionally before rerunning."
    )
  }

} else {

  set.seed(VPC_SEED)

  cat("\nRUNNING 200-REPLICATE VPC\n")
  cat("-------------------------\n")

  vpc_simulated_data <- map_dfr(
    seq_len(N_VPC),
    function(sim_id) {

      cat(
        "VPC replicate ",
        sim_id,
        " of ",
        N_VPC,
        "\n",
        sep = ""
      )

      simulate_one_replicate(
        sim_id
      )
    }
  )

  saveRDS(
    vpc_simulated_data,
    simulation_file
  )
}


# =========================================================================
# SIMULATION QC
# =========================================================================

simulation_qc <- vpc_simulated_data %>%
  group_by(SIM_ID) %>%
  summarise(
    N_ROWS = n(),
    N_SUBJECTS = n_distinct(ID),
    N_TIMES = n_distinct(TIME),
    ALL_PRED_FINITE = all(is.finite(PRED_SIM)),
    ALL_DV_FINITE = all(is.finite(DV_SIM)),
    N_NEGATIVE_DV = sum(DV_SIM < 0),
    .groups = "drop"
  )


vpc_qc_pass <- (
  nrow(simulation_qc) == N_VPC &&
  all(simulation_qc$N_ROWS == 700) &&
  all(simulation_qc$N_SUBJECTS == 100) &&
  all(simulation_qc$N_TIMES == 7) &&
  all(simulation_qc$ALL_PRED_FINITE) &&
  all(simulation_qc$ALL_DV_FINITE) &&
  all(simulation_qc$N_NEGATIVE_DV == 0)
)


write_csv(
  simulation_qc,
  file.path(
    tables_dir,
    "ai08_vpc_replicate_qc.csv"
  )
)


if (!vpc_qc_pass) {
  stop("Final AI08 VPC simulation QC FAILED.")
}


simulation_summary <- tibble(
  MODEL = "AI_CUMULATIVE",
  N_REPLICATES = N_VPC,
  N_SUBJECTS_PER_REPLICATE = 100,
  N_TIMES = length(sampling_times),
  N_ROWS = nrow(vpc_simulated_data),
  SEED = VPC_SEED,
  DOSE_AMOUNT = dose_amount,
  CRCL_REFERENCE = crcl_ref,
  WT_REFERENCE = wt_ref,
  SIMULATION_QC_PASS = vpc_qc_pass
)

write_csv(
  simulation_summary,
  file.path(
    tables_dir,
    "ai08_vpc_simulation_summary.csv"
  )
)


# =========================================================================
# OBSERVED PERCENTILES
# =========================================================================

observed_percentiles <- observed_data %>%
  group_by(TIME) %>%
  summarise(
    N = n(),
    OBS_Q05 = quantile(
      DV,
      0.05,
      na.rm = TRUE
    ),
    OBS_Q50 = quantile(
      DV,
      0.50,
      na.rm = TRUE
    ),
    OBS_Q95 = quantile(
      DV,
      0.95,
      na.rm = TRUE
    ),
    OBS_MEAN = mean(
      DV,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

write_csv(
  observed_percentiles,
  file.path(
    tables_dir,
    "ai08_vpc_observed_percentiles.csv"
  )
)


# =========================================================================
# SIMULATED PERCENTILES BY REPLICATE
# =========================================================================

simulated_percentiles_by_replicate <-
  vpc_simulated_data %>%
  group_by(
    SIM_ID,
    TIME
  ) %>%
  summarise(

    SIM_Q05 = quantile(
      DV_SIM,
      0.05,
      na.rm = TRUE
    ),

    SIM_Q50 = quantile(
      DV_SIM,
      0.50,
      na.rm = TRUE
    ),

    SIM_Q95 = quantile(
      DV_SIM,
      0.95,
      na.rm = TRUE
    ),

    SIM_MEAN = mean(
      DV_SIM,
      na.rm = TRUE
    ),

    .groups = "drop"
  )


write_csv(
  simulated_percentiles_by_replicate,
  file.path(
    tables_dir,
    "ai08_vpc_simulated_percentiles_by_replicate.csv"
  )
)


# =========================================================================
# SIMULATION PERCENTILE INTERVALS
# =========================================================================

vpc_summary <-
  simulated_percentiles_by_replicate %>%
  group_by(TIME) %>%
  summarise(

    SIM_Q05_MEDIAN =
      median(SIM_Q05),

    SIM_Q05_LO =
      quantile(SIM_Q05, 0.025),

    SIM_Q05_HI =
      quantile(SIM_Q05, 0.975),

    SIM_Q50_MEDIAN =
      median(SIM_Q50),

    SIM_Q50_LO =
      quantile(SIM_Q50, 0.025),

    SIM_Q50_HI =
      quantile(SIM_Q50, 0.975),

    SIM_Q95_MEDIAN =
      median(SIM_Q95),

    SIM_Q95_LO =
      quantile(SIM_Q95, 0.025),

    SIM_Q95_HI =
      quantile(SIM_Q95, 0.975),

    SIM_MEAN_MEDIAN =
      median(SIM_MEAN),

    .groups = "drop"
  ) %>%
  left_join(
    observed_percentiles,
    by = "TIME"
  )


write_csv(
  vpc_summary,
  file.path(
    tables_dir,
    "ai08_vpc_summary.csv"
  )
)


# =========================================================================
# 90% PREDICTION INTERVAL COVERAGE
# =========================================================================

coverage_by_time <- observed_data %>%
  left_join(
    vpc_summary %>%
      select(
        TIME,
        SIM_Q05_MEDIAN,
        SIM_Q95_MEDIAN
      ),
    by = "TIME"
  ) %>%
  group_by(TIME) %>%
  summarise(

    N_OBSERVATIONS = n(),

    N_INSIDE_90_PI = sum(
      DV >= SIM_Q05_MEDIAN &
      DV <= SIM_Q95_MEDIAN
    ),

    PERCENT_INSIDE_90_PI =
      100 *
      mean(
        DV >= SIM_Q05_MEDIAN &
        DV <= SIM_Q95_MEDIAN
      ),

    .groups = "drop"
  )


write_csv(
  coverage_by_time,
  file.path(
    tables_dir,
    "ai08_vpc_coverage_by_time.csv"
  )
)


# =========================================================================
# PERCENTILE CHECK
# =========================================================================

percentile_check <- vpc_summary %>%
  transmute(

    TIME,

    OBS_Q05,
    SIM_Q05_LO,
    SIM_Q05_HI,

    OBS_Q05_INSIDE =
      OBS_Q05 >= SIM_Q05_LO &
      OBS_Q05 <= SIM_Q05_HI,

    OBS_Q50,
    SIM_Q50_LO,
    SIM_Q50_HI,

    OBS_Q50_INSIDE =
      OBS_Q50 >= SIM_Q50_LO &
      OBS_Q50 <= SIM_Q50_HI,

    OBS_Q95,
    SIM_Q95_LO,
    SIM_Q95_HI,

    OBS_Q95_INSIDE =
      OBS_Q95 >= SIM_Q95_LO &
      OBS_Q95 <= SIM_Q95_HI
  )


write_csv(
  percentile_check,
  file.path(
    tables_dir,
    "ai08_vpc_percentile_check.csv"
  )
)


# =========================================================================
# OVERALL VPC SUMMARY
# =========================================================================

coverage_overall <- coverage_by_time %>%
  summarise(

    N_TIME_POINTS = n(),

    MEDIAN_PERCENT_INSIDE_90_PI =
      median(PERCENT_INSIDE_90_PI),

    MIN_PERCENT_INSIDE_90_PI =
      min(PERCENT_INSIDE_90_PI),

    MAX_PERCENT_INSIDE_90_PI =
      max(PERCENT_INSIDE_90_PI)
  ) %>%
  mutate(

    N_Q05_OUTSIDE =
      sum(
        !percentile_check$OBS_Q05_INSIDE
      ),

    N_Q50_OUTSIDE =
      sum(
        !percentile_check$OBS_Q50_INSIDE
      ),

    N_Q95_OUTSIDE =
      sum(
        !percentile_check$OBS_Q95_INSIDE
      )
  )


write_csv(
  coverage_overall,
  file.path(
    tables_dir,
    "ai08_vpc_coverage_overall.csv"
  )
)


# =========================================================================
# QUALIFICATION RULE
#
# Mirrors the existing classical VPC interpretation:
# median coverage >= 80%
# no more than one timepoint outside each simulated percentile interval
# =========================================================================

median_coverage <-
  coverage_overall$MEDIAN_PERCENT_INSIDE_90_PI[[1]]

n_q05_out <-
  coverage_overall$N_Q05_OUTSIDE[[1]]

n_q50_out <-
  coverage_overall$N_Q50_OUTSIDE[[1]]

n_q95_out <-
  coverage_overall$N_Q95_OUTSIDE[[1]]


coverage_pass <- (
  median_coverage >= 80 &&
  median_coverage <= 100
)

q05_pass <- n_q05_out <= 1
q50_pass <- n_q50_out <= 1
q95_pass <- n_q95_out <= 1

vpc_pass <- (
  coverage_pass &&
  q05_pass &&
  q50_pass &&
  q95_pass
)


interpretation <- tibble(

  DIAGNOSTIC = c(
    "Median observed coverage inside simulated 90% PI",
    "Observed 5th percentile outside simulated interval",
    "Observed median outside simulated interval",
    "Observed 95th percentile outside simulated interval",
    "AI08 VPC qualification"
  ),

  VALUE = c(
    paste0(
      round(median_coverage, 2),
      "%"
    ),
    as.character(n_q05_out),
    as.character(n_q50_out),
    as.character(n_q95_out),
    ifelse(
      vpc_pass,
      "PASS",
      "REVIEW"
    )
  ),

  STATUS = c(
    ifelse(
      coverage_pass,
      "PASS",
      "REVIEW"
    ),
    ifelse(
      q05_pass,
      "PASS",
      "REVIEW"
    ),
    ifelse(
      q50_pass,
      "PASS",
      "REVIEW"
    ),
    ifelse(
      q95_pass,
      "PASS",
      "REVIEW"
    ),
    ifelse(
      vpc_pass,
      "PASS",
      "REVIEW"
    )
  )
)


write_csv(
  interpretation,
  file.path(
    tables_dir,
    "ai08_vpc_final_interpretation.csv"
  )
)


# =========================================================================
# FIGURES
# =========================================================================

p_vpc <- ggplot(
  vpc_summary,
  aes(x = TIME)
) +

  geom_ribbon(
    aes(
      ymin = SIM_Q05_LO,
      ymax = SIM_Q05_HI
    ),
    alpha = 0.15
  ) +

  geom_ribbon(
    aes(
      ymin = SIM_Q50_LO,
      ymax = SIM_Q50_HI
    ),
    alpha = 0.15
  ) +

  geom_ribbon(
    aes(
      ymin = SIM_Q95_LO,
      ymax = SIM_Q95_HI
    ),
    alpha = 0.15
  ) +

  geom_line(
    aes(y = SIM_Q05_MEDIAN),
    linetype = "dashed"
  ) +

  geom_line(
    aes(y = SIM_Q50_MEDIAN),
    linetype = "dashed"
  ) +

  geom_line(
    aes(y = SIM_Q95_MEDIAN),
    linetype = "dashed"
  ) +

  geom_line(
    aes(y = OBS_Q05),
    linewidth = 1
  ) +

  geom_line(
    aes(y = OBS_Q50),
    linewidth = 1
  ) +

  geom_line(
    aes(y = OBS_Q95),
    linewidth = 1
  ) +

  geom_point(
    aes(y = OBS_Q05)
  ) +

  geom_point(
    aes(y = OBS_Q50)
  ) +

  geom_point(
    aes(y = OBS_Q95)
  ) +

  labs(
    title = "AI-Informed Oral 2CMT Visual Predictive Check",
    subtitle = paste0(
      N_VPC,
      " simulation replicates"
    ),
    x = "Time",
    y = "Concentration"
  ) +

  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai08_vpc_percentile_plot.png"
  ),
  p_vpc,
  width = 8,
  height = 5,
  dpi = 300
)


vpc_summary_log <- vpc_summary %>%
  mutate(
    across(
      c(
        SIM_Q05_MEDIAN,
        SIM_Q05_LO,
        SIM_Q05_HI,
        SIM_Q50_MEDIAN,
        SIM_Q50_LO,
        SIM_Q50_HI,
        SIM_Q95_MEDIAN,
        SIM_Q95_LO,
        SIM_Q95_HI,
        OBS_Q05,
        OBS_Q50,
        OBS_Q95
      ),
      ~ pmax(.x, 1e-6)
    )
  )


p_vpc_log <- ggplot(
  vpc_summary_log,
  aes(x = TIME)
) +

  geom_ribbon(
    aes(
      ymin = SIM_Q05_LO,
      ymax = SIM_Q05_HI
    ),
    alpha = 0.15
  ) +

  geom_ribbon(
    aes(
      ymin = SIM_Q50_LO,
      ymax = SIM_Q50_HI
    ),
    alpha = 0.15
  ) +

  geom_ribbon(
    aes(
      ymin = SIM_Q95_LO,
      ymax = SIM_Q95_HI
    ),
    alpha = 0.15
  ) +

  geom_line(
    aes(y = SIM_Q05_MEDIAN),
    linetype = "dashed"
  ) +

  geom_line(
    aes(y = SIM_Q50_MEDIAN),
    linetype = "dashed"
  ) +

  geom_line(
    aes(y = SIM_Q95_MEDIAN),
    linetype = "dashed"
  ) +

  geom_line(
    aes(y = OBS_Q05),
    linewidth = 1
  ) +

  geom_line(
    aes(y = OBS_Q50),
    linewidth = 1
  ) +

  geom_line(
    aes(y = OBS_Q95),
    linewidth = 1
  ) +

  scale_y_log10() +

  labs(
    title = "AI-Informed Oral 2CMT VPC",
    subtitle = "Log-scale concentration axis",
    x = "Time",
    y = "Concentration, log10 scale"
  ) +

  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai08_vpc_percentile_plot_log_scale.png"
  ),
  p_vpc_log,
  width = 8,
  height = 5,
  dpi = 300
)


p_coverage <- ggplot(
  coverage_by_time,
  aes(
    x = TIME,
    y = PERCENT_INSIDE_90_PI
  )
) +

  geom_point() +
  geom_line() +

  geom_hline(
    yintercept = 90,
    linetype = "dashed"
  ) +

  geom_hline(
    yintercept = 80,
    linetype = "dotted"
  ) +

  labs(
    title = "AI-Informed Model: VPC Coverage",
    x = "Time",
    y = "Observed Data Inside Simulated 90% PI (%)"
  ) +

  theme_bw()


ggsave(
  file.path(
    figures_dir,
    "ai08_vpc_coverage_by_time.png"
  ),
  p_coverage,
  width = 7,
  height = 5,
  dpi = 300
)


# =========================================================================
# FINAL OUTPUT
# =========================================================================

cat("\n")
cat("VPC SIMULATION SUMMARY\n")
cat("----------------------\n")
print(simulation_summary)

cat("\n")
cat("VPC COVERAGE BY TIME\n")
cat("--------------------\n")
print(
  coverage_by_time,
  n = Inf
)

cat("\n")
cat("VPC PERCENTILE CHECK\n")
cat("--------------------\n")
print(
  percentile_check,
  n = Inf
)

cat("\n")
cat("VPC OVERALL SUMMARY\n")
cat("-------------------\n")
print(coverage_overall)

cat("\n")
cat("VPC FINAL INTERPRETATION\n")
cat("------------------------\n")
print(
  interpretation,
  n = Inf
)

cat("\n")
cat("============================================================\n")

if (vpc_pass) {

  cat("AI08 VPC QUALIFICATION: PASS\n")

} else {

  cat("AI08 VPC QUALIFICATION: REVIEW REQUIRED\n")
}

cat("============================================================\n")

