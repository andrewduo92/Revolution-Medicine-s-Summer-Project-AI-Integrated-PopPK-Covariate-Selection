required_packages <- c("rxode2", "tidyverse", "knitr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Install the following packages before rendering: ",
    paste(missing_packages, collapse = ", ")
  )
}

library(rxode2)
library(tidyverse)
library(knitr)

options(dplyr.summarise.inform = FALSE)

project_root <- normalizePath(".", winslash = "/", mustWork = FALSE)
reference_dir <- file.path(project_root, "Reference")
dir.create(reference_dir, recursive = TRUE, showWarnings = FALSE)

# Fixed, separated seeds improve reproducibility and make later use of
# common random numbers easier.
SEED_COVARIATES <- 20260803L
SEED_IIV <- 20260804L
SEED_RUV <- 20260805L

scenario_spec <- list(
  scenario = "Reference",
  n_subjects = 100L,
  dose = 100,
  sampling_times = c(0.5, 1, 2, 4, 8, 12, 24),
  tvka = 1.0,
  tvcl = 5.0,
  tvvc = 20.0,
  tvq = 3.0,
  tvvp = 30.0,
  omega_cl_log_sd = 0.20,
  omega_vc_log_sd = 0.20,
  proportional_error_sd = 0.15,
  theta_wt_cl = 0.75,
  theta_crcl_cl = 0.50,
  smoking_cl_multiplier = 1.20,
  liver_mets_cl_multiplier = 1.30
)

candidate_covariates <- c(
  "AGE",
  "SEX",
  "WT",
  "CRCL",
  "ECOG",
  "PRIOR_IO",
  "PRIOR_DOCETAXEL",
  "SMOKING_HISTORY",
  "LIVER_METS",
  "ALB",
  "ALT",
  "AST",
  "HGB",
  "TARGET_LESION_SUM"
)

true_cl_covariates <- c(
  "WT",
  "CRCL",
  "SMOKING_HISTORY",
  "LIVER_METS"
)

true_vc_covariates <- character(0)

set.seed(SEED_COVARIATES)

n_sub <- scenario_spec$n_subjects

covariates <- tibble(
  ID = seq_len(n_sub),

  # Demographics
  AGE = round(runif(n_sub, min = 45, max = 85)),
  SEX = sample(
    c("Male", "Female"),
    n_sub,
    replace = TRUE,
    prob = c(0.50, 0.50)
  ),

  # Body size and renal function
  WT = pmax(rnorm(n_sub, mean = 70, sd = 10), 40),
  CRCL = pmax(rnorm(n_sub, mean = 90, sd = 20), 25),

  # General oncology baseline status
  ECOG = rbinom(n_sub, size = 1, prob = 0.70),
  PRIOR_IO = rbinom(n_sub, size = 1, prob = 0.50),
  PRIOR_DOCETAXEL = rbinom(n_sub, size = 1, prob = 0.20),
  SMOKING_HISTORY = rbinom(n_sub, size = 1, prob = 0.40),
  LIVER_METS = rbinom(n_sub, size = 1, prob = 0.45),

  # Baseline laboratory measurements
  ALB = pmin(pmax(rnorm(n_sub, mean = 3.8, sd = 0.4), 2.5), 5.0),
  ALT = rlnorm(n_sub, meanlog = log(25), sdlog = 0.45),
  AST = rlnorm(n_sub, meanlog = log(28), sdlog = 0.45),
  HGB = pmin(pmax(rnorm(n_sub, mean = 11.5, sd = 1.5), 7.5), 16),

  # Tumor-burden proxy
  TARGET_LESION_SUM = rlnorm(n_sub, meanlog = log(60), sdlog = 0.50)
) |>
  mutate(
    SEX_MALE = as.integer(SEX == "Male")
  )

stopifnot(
  nrow(covariates) == n_sub,
  !anyDuplicated(covariates$ID),
  !anyNA(covariates)
)

kable(
  head(covariates, 10),
  digits = 3,
  caption = "Reference Cohort Covariates: First 10 Subjects"
)

set.seed(SEED_IIV)

subject_truth <- covariates |>
  mutate(
    # True covariate contribution on the log-CL scale.
    ETA_CL_COV_TRUE =
      scenario_spec$theta_wt_cl * log(WT / 70) +
      scenario_spec$theta_crcl_cl * log(CRCL / 90) +
      log(scenario_spec$smoking_cl_multiplier) * SMOKING_HISTORY +
      log(scenario_spec$liver_mets_cl_multiplier) * LIVER_METS,

    # No true Vc covariate effects in the Reference scenario.
    ETA_VC_COV_TRUE = 0,

    # Unexplained interindividual random effects.
    ETA_CL_IIV_TRUE = rnorm(
      n(),
      mean = 0,
      sd = scenario_spec$omega_cl_log_sd
    ),
    ETA_VC_IIV_TRUE = rnorm(
      n(),
      mean = 0,
      sd = scenario_spec$omega_vc_log_sd
    ),

    # Total base-model ETA targets.
    ETA_CL_TOTAL_TRUE = ETA_CL_COV_TRUE + ETA_CL_IIV_TRUE,
    ETA_VC_TOTAL_TRUE = ETA_VC_COV_TRUE + ETA_VC_IIV_TRUE,

    # Typical parameters conditional on true covariates.
    KA_TYP_TRUE = scenario_spec$tvka,
    CL_TYP_TRUE = scenario_spec$tvcl * exp(ETA_CL_COV_TRUE),
    VC_TYP_TRUE = scenario_spec$tvvc * exp(ETA_VC_COV_TRUE),
    Q_TYP_TRUE = scenario_spec$tvq,
    VP_TYP_TRUE = scenario_spec$tvvp,

    # Individual parameters used for concentration simulation.
    KA_INDIVIDUAL_TRUE = KA_TYP_TRUE,
    CL_INDIVIDUAL_TRUE = scenario_spec$tvcl * exp(ETA_CL_TOTAL_TRUE),
    VC_INDIVIDUAL_TRUE = scenario_spec$tvvc * exp(ETA_VC_TOTAL_TRUE),
    Q_INDIVIDUAL_TRUE = Q_TYP_TRUE,
    VP_INDIVIDUAL_TRUE = VP_TYP_TRUE
  )

# Algebraic identity checks protect the ETA definitions from accidental drift.
stopifnot(
  isTRUE(all.equal(
    subject_truth$ETA_CL_TOTAL_TRUE,
    log(subject_truth$CL_INDIVIDUAL_TRUE / scenario_spec$tvcl),
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    subject_truth$ETA_CL_IIV_TRUE,
    log(subject_truth$CL_INDIVIDUAL_TRUE / subject_truth$CL_TYP_TRUE),
    tolerance = 1e-12
  )),
  isTRUE(all.equal(
    subject_truth$ETA_VC_TOTAL_TRUE,
    log(subject_truth$VC_INDIVIDUAL_TRUE / scenario_spec$tvvc),
    tolerance = 1e-12
  ))
)

kable(
  subject_truth |>
    select(
      ID,
      ETA_CL_COV_TRUE,
      ETA_CL_IIV_TRUE,
      ETA_CL_TOTAL_TRUE,
      CL_TYP_TRUE,
      CL_INDIVIDUAL_TRUE,
      ETA_VC_TOTAL_TRUE,
      VC_INDIVIDUAL_TRUE
    ) |>
    slice_head(n = 10),
  digits = 4,
  caption = "Reference Subject-Level Truth: First 10 Subjects"
)

oral_2cmt_model <- rxode2({
  cp = centr / Vc

  d/dt(depot) = -KA * depot
  d/dt(centr) = KA * depot - CL * cp - Q * cp + Q * peri / Vp
  d/dt(peri) = Q * cp - Q * peri / Vp
})

set.seed(SEED_RUV)

simulate_subject <- function(subject_row) {
  event_table <- eventTable() |>
    add.dosing(
      dose = scenario_spec$dose,
      start.time = 0,
      dosing.to = "depot"
    ) |>
    add.sampling(scenario_spec$sampling_times)

  solved <- rxSolve(
    object = oral_2cmt_model,
    events = event_table,
    params = c(
      KA = subject_row$KA_INDIVIDUAL_TRUE,
      CL = subject_row$CL_INDIVIDUAL_TRUE,
      Vc = subject_row$VC_INDIVIDUAL_TRUE,
      Q = subject_row$Q_INDIVIDUAL_TRUE,
      Vp = subject_row$VP_INDIVIDUAL_TRUE
    ),
    inits = c(depot = 0, centr = 0, peri = 0)
  ) |>
    as_tibble()

  solved |>
    transmute(
      ID = subject_row$ID,
      TIME = time,
      IPRED_TRUE = cp,
      PROP_ERROR_DRAW = rnorm(
        n(),
        mean = 0,
        sd = scenario_spec$proportional_error_sd
      ),
      DV = IPRED_TRUE * (1 + PROP_ERROR_DRAW)
    )
}

observation_data <- map_dfr(
  split(subject_truth, subject_truth$ID),
  ~ simulate_subject(.x[1, , drop = FALSE])
)

stopifnot(
  nrow(observation_data) ==
    scenario_spec$n_subjects * length(scenario_spec$sampling_times),
  all(is.finite(observation_data$DV)),
  all(observation_data$DV > 0)
)

dose_records <- covariates |>
  transmute(
    ID,
    TIME = 0,
    EVID = 1L,
    AMT = scenario_spec$dose,
    CMT = 1L,
    MDV = 1L,
    DV = NA_real_,
    across(all_of(candidate_covariates)),
    SEX_MALE
  )

observation_records <- observation_data |>
  select(ID, TIME, DV) |>
  left_join(covariates, by = "ID") |>
  transmute(
    ID,
    TIME,
    EVID = 0L,
    AMT = 0,
    CMT = 2L,
    MDV = 0L,
    DV,
    across(all_of(candidate_covariates)),
    SEX_MALE
  )

reference_nlmixr_data <- bind_rows(
  dose_records,
  observation_records
) |>
  arrange(ID, TIME, desc(EVID))

stopifnot(
  nrow(reference_nlmixr_data) ==
    scenario_spec$n_subjects *
      (length(scenario_spec$sampling_times) + 1L),
  sum(reference_nlmixr_data$EVID == 1L) == scenario_spec$n_subjects,
  sum(reference_nlmixr_data$EVID == 0L) ==
    scenario_spec$n_subjects * length(scenario_spec$sampling_times),
  !any(c(
    "ETA_CL_TOTAL_TRUE",
    "ETA_VC_TOTAL_TRUE",
    "CL_INDIVIDUAL_TRUE",
    "VC_INDIVIDUAL_TRUE"
  ) %in% names(reference_nlmixr_data))
)

kable(
  reference_nlmixr_data |>
    filter(ID <= 2),
  digits = 4,
  caption = "nlmixr2 Long-Format Data: First Two Subjects"
)

reference_sgnn_input_oracle <- subject_truth |>
  transmute(
    ID,
    across(all_of(candidate_covariates)),
    ETA_CL = ETA_CL_TOTAL_TRUE,
    ETA_VC = ETA_VC_TOTAL_TRUE,
    ETA_SOURCE = "ORACLE_TRUE_TOTAL_ETA"
  )

reference_sgnn_input_ebe <- covariates |>
  transmute(
    ID,
    across(all_of(candidate_covariates)),
    ETA_CL = NA_real_,
    ETA_VC = NA_real_,
    ETA_SOURCE = "EBE_PLACEHOLDER",
    ETA_STATUS = "TO_BE_POPULATED_FROM_COVARIATE_FREE_NLMIXR2_BASE_MODEL"
  )

stopifnot(
  !anyNA(reference_sgnn_input_oracle),
  all(is.na(reference_sgnn_input_ebe$ETA_CL)),
  all(is.na(reference_sgnn_input_ebe$ETA_VC)),
  !any(c(
    "CL_TYP_TRUE",
    "CL_INDIVIDUAL_TRUE",
    "ETA_CL_IIV_TRUE"
  ) %in% names(reference_sgnn_input_oracle))
)

manifest_effect_details <- tribble(
  ~TARGET, ~COVARIATE, ~TRUE_PARAMETER, ~FUNCTIONAL_FORM, ~TRUE_EFFECT_VALUE, ~TRUE_EFFECT_DESCRIPTION,
  "ETA_CL", "WT", "CL", "Power", scenario_spec$theta_wt_cl, "(WT / 70)^0.75",
  "ETA_CL", "CRCL", "CL", "Power", scenario_spec$theta_crcl_cl, "(CRCL / 90)^0.50",
  "ETA_CL", "SMOKING_HISTORY", "CL", "Binary multiplier", scenario_spec$smoking_cl_multiplier, "1.20 when SMOKING_HISTORY = 1",
  "ETA_CL", "LIVER_METS", "CL", "Binary multiplier", scenario_spec$liver_mets_cl_multiplier, "1.30 when LIVER_METS = 1"
)

reference_truth_manifest <- crossing(
  TARGET = c("ETA_CL", "ETA_VC"),
  COVARIATE = candidate_covariates
) |>
  mutate(
    IS_TRUE_EFFECT = case_when(
      TARGET == "ETA_CL" & COVARIATE %in% true_cl_covariates ~ TRUE,
      TARGET == "ETA_VC" & COVARIATE %in% true_vc_covariates ~ TRUE,
      TRUE ~ FALSE
    ),
    TRUE_PARAMETER = if_else(IS_TRUE_EFFECT, str_remove(TARGET, "ETA_"), NA_character_),
    FUNCTIONAL_FORM = if_else(IS_TRUE_EFFECT, "Defined below", "None"),
    TRUE_EFFECT_VALUE = if_else(IS_TRUE_EFFECT, NA_real_, 0),
    TRUE_EFFECT_DESCRIPTION = if_else(IS_TRUE_EFFECT, "Defined below", "No simulated effect"),
    EXPECTED_VALIDATION_ROLE = case_when(
      IS_TRUE_EFFECT ~ "Known positive feature",
      TARGET == "ETA_VC" ~ "Negative-control target feature",
      TRUE ~ "Known negative feature"
    )
  ) |>
  select(
    -TRUE_PARAMETER,
    -FUNCTIONAL_FORM,
    -TRUE_EFFECT_VALUE,
    -TRUE_EFFECT_DESCRIPTION
  ) |>
  left_join(
    manifest_effect_details,
    by = c("TARGET", "COVARIATE")
  ) |>
  mutate(
    TRUE_PARAMETER = coalesce(TRUE_PARAMETER, if_else(IS_TRUE_EFFECT, str_remove(TARGET, "ETA_"), NA_character_)),
    FUNCTIONAL_FORM = coalesce(FUNCTIONAL_FORM, "None"),
    TRUE_EFFECT_VALUE = coalesce(TRUE_EFFECT_VALUE, 0),
    TRUE_EFFECT_DESCRIPTION = coalesce(TRUE_EFFECT_DESCRIPTION, "No simulated effect"),
    SCENARIO = scenario_spec$scenario,
    N_SUBJECTS = scenario_spec$n_subjects,
    DOSE = scenario_spec$dose,
    SAMPLING_TIMES = paste(scenario_spec$sampling_times, collapse = ";"),
    TVKA = scenario_spec$tvka,
    TVCL = scenario_spec$tvcl,
    TVVC = scenario_spec$tvvc,
    TVQ = scenario_spec$tvq,
    TVVP = scenario_spec$tvvp,
    OMEGA_CL_LOG_SD = scenario_spec$omega_cl_log_sd,
    OMEGA_VC_LOG_SD = scenario_spec$omega_vc_log_sd,
    PROPORTIONAL_ERROR_SD = scenario_spec$proportional_error_sd,
    SEED_COVARIATES = SEED_COVARIATES,
    SEED_IIV = SEED_IIV,
    SEED_RUV = SEED_RUV
  ) |>
  relocate(
    SCENARIO,
    TARGET,
    COVARIATE,
    IS_TRUE_EFFECT,
    TRUE_PARAMETER,
    FUNCTIONAL_FORM,
    TRUE_EFFECT_VALUE,
    TRUE_EFFECT_DESCRIPTION,
    EXPECTED_VALIDATION_ROLE
  )

stopifnot(
  sum(
    reference_truth_manifest$TARGET == "ETA_CL" &
      reference_truth_manifest$IS_TRUE_EFFECT
  ) == 4L,
  sum(
    reference_truth_manifest$TARGET == "ETA_VC" &
      reference_truth_manifest$IS_TRUE_EFFECT
  ) == 0L
)

kable(
  reference_truth_manifest |>
    select(
      TARGET,
      COVARIATE,
      IS_TRUE_EFFECT,
      FUNCTIONAL_FORM,
      TRUE_EFFECT_DESCRIPTION,
      EXPECTED_VALIDATION_ROLE
    ),
  caption = "Reference Scenario Truth Manifest"
)

continuous_covariates <- c(
  "AGE",
  "WT",
  "CRCL",
  "ALB",
  "ALT",
  "AST",
  "HGB",
  "TARGET_LESION_SUM"
)

binary_covariates <- c(
  "ECOG",
  "PRIOR_IO",
  "PRIOR_DOCETAXEL",
  "SMOKING_HISTORY",
  "LIVER_METS",
  "SEX_MALE"
)

continuous_summary <- covariates |>
  summarise(
    across(
      all_of(continuous_covariates),
      list(
        mean = mean,
        sd = sd,
        median = median,
        min = min,
        max = max
      )
    )
  ) |>
  pivot_longer(
    everything(),
    names_to = c("COVARIATE", "STATISTIC"),
    names_pattern = "(.*)_(mean|sd|median|min|max)$",
    values_to = "VALUE"
  ) |>
  pivot_wider(names_from = STATISTIC, values_from = VALUE)

binary_summary <- covariates |>
  summarise(
    across(
      all_of(binary_covariates),
      list(N_POSITIVE = ~ sum(.x == 1), PROPORTION_POSITIVE = mean)
    )
  ) |>
  pivot_longer(
    everything(),
    names_to = c("COVARIATE", "STATISTIC"),
    names_pattern = "(.*)_(N_POSITIVE|PROPORTION_POSITIVE)$",
    values_to = "VALUE"
  ) |>
  pivot_wider(names_from = STATISTIC, values_from = VALUE)

correlation_matrix <- covariates |>
  select(all_of(c(continuous_covariates, binary_covariates))) |>
  cor(use = "pairwise.complete.obs")

correlation_long <- as.data.frame(
  as.table(correlation_matrix),
  stringsAsFactors = FALSE
) |>
  as_tibble() |>
  transmute(
    COVARIATE_1 = as.character(Var1),
    COVARIATE_2 = as.character(Var2),
    CORRELATION = as.numeric(Freq)
  ) |>
  filter(COVARIATE_1 < COVARIATE_2) |>
  arrange(desc(abs(CORRELATION)))

kable(
  continuous_summary,
  digits = 3,
  caption = "Continuous Covariate Summary"
)

kable(
  binary_summary,
  digits = 3,
  caption = "Binary Covariate Summary"
)

kable(
  correlation_long |>
    slice_head(n = 15),
  digits = 3,
  caption = "Largest Absolute Pairwise Covariate Correlations"
)

eta_signal_summary <- subject_truth |>
  summarise(
    SD_ETA_CL_COV = sd(ETA_CL_COV_TRUE),
    SD_ETA_CL_IIV = sd(ETA_CL_IIV_TRUE),
    SD_ETA_CL_TOTAL = sd(ETA_CL_TOTAL_TRUE),
    SD_ETA_VC_IIV = sd(ETA_VC_IIV_TRUE),
    COR_ETA_CL_COV_TOTAL = cor(ETA_CL_COV_TRUE, ETA_CL_TOTAL_TRUE)
  )

kable(
  eta_signal_summary,
  digits = 4,
  caption = "ETA Signal and Noise Summary"
)

readr::write_csv(
  subject_truth,
  file.path(reference_dir, "reference_subject_truth.csv")
)

readr::write_csv(
  reference_sgnn_input_oracle,
  file.path(reference_dir, "reference_sgnn_input_oracle.csv")
)

readr::write_csv(
  reference_sgnn_input_ebe,
  file.path(reference_dir, "reference_sgnn_input_ebe.csv"),
  na = ""
)

readr::write_csv(
  reference_nlmixr_data,
  file.path(reference_dir, "reference_nlmixr_data.csv"),
  na = ""
)

readr::write_csv(
  reference_truth_manifest,
  file.path(reference_dir, "reference_truth_manifest.csv")
)

# Additional review tables are useful during validation but are not SGNN inputs.
readr::write_csv(
  continuous_summary,
  file.path(reference_dir, "reference_continuous_covariate_summary.csv")
)

readr::write_csv(
  binary_summary,
  file.path(reference_dir, "reference_binary_covariate_summary.csv")
)

readr::write_csv(
  correlation_long,
  file.path(reference_dir, "reference_covariate_correlation_review.csv")
)

expected_files <- c(
  "reference_subject_truth.csv",
  "reference_sgnn_input_oracle.csv",
  "reference_sgnn_input_ebe.csv",
  "reference_nlmixr_data.csv",
  "reference_truth_manifest.csv",
  "reference_continuous_covariate_summary.csv",
  "reference_binary_covariate_summary.csv",
  "reference_covariate_correlation_review.csv"
)

file_check <- tibble(
  FILE = expected_files,
  EXISTS = file.exists(file.path(reference_dir, expected_files)),
  PATH = file.path(reference_dir, expected_files)
)

stopifnot(all(file_check$EXISTS))

kable(
  file_check,
  caption = "Reference Scenario Output Files"
)

sessionInfo()
