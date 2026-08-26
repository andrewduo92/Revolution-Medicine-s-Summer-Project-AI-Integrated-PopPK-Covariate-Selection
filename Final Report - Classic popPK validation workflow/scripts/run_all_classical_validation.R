# ============================================================
# Final Report - Classical PopPK Validation Workflow
#
# Backend source:
#   Model_Validation_App_v0_5
#
# Frozen validation inputs:
#   Model_Validation_App_v0_2/examples/
#
# Runs:
#   Classical Stages 01 -> 08
#
# Scenarios:
#   reference
#   high_iiv
#   linear_dependence
#   low_frequency
#   nonlinear_xor
#   reduced_n50
#
# IMPORTANT:
#   Frozen validation datasets are READ ONLY.
#   Each scenario is copied into a new report project.
# ============================================================


options(
  stringsAsFactors = FALSE,
  warn = 1
)


# ============================================================
# PATHS
# ============================================================

REPO_ROOT <- normalizePath(
  getwd(),
  winslash = "/",
  mustWork = TRUE
)

SOURCE_APP <- file.path(
  REPO_ROOT,
  "Model_Validation_App_v0_5"
)

VALIDATION_LIBRARY <- file.path(
  REPO_ROOT,
  "Model_Validation_App_v0_2",
  "examples"
)

REPORT_ROOT <- file.path(
  REPO_ROOT,
  "Final Report - Classic popPK validation workflow"
)

LOG_ROOT <- file.path(
  REPORT_ROOT,
  "logs"
)

CHECKPOINT_ROOT <- file.path(
  REPORT_ROOT,
  "checkpoints"
)

SUMMARY_ROOT <- file.path(
  REPORT_ROOT,
  "summary"
)


dir.create(
  REPORT_ROOT,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  LOG_ROOT,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  CHECKPOINT_ROOT,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  SUMMARY_ROOT,
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# VALIDATION SETTINGS
#
# These intentionally reproduce the v0.5 application defaults.
# ============================================================

IIV_STRUCTURES <- c(
  "CL_VC",
  "CL_VC_Q_VP",
  "CL_VC_Q_VP_KA"
)

RUV_STRUCTURES <- c(
  "proportional",
  "additive",
  "combined"
)

ETA_SD <- 0.20
PROP_SD <- 0.15
ADD_SD <- 0.10

N_BOOTSTRAP <- 20
BOOTSTRAP_SEED <- 20260706

N_VPC <- 200
VPC_SEED <- 20260706

N_NPDE <- 200
NPDE_SEED <- 20260816

SCM_FORWARD_P <- 0.05
SCM_THETA_LIMIT <- 3


SCENARIOS <- c(
  "reference",
  "high_iiv",
  "linear_dependence",
  "low_frequency",
  "nonlinear_xor",
  "reduced_n50"
)


# ============================================================
# BASIC VALIDATION
# ============================================================

if (!dir.exists(SOURCE_APP)) {
  stop(
    "v0.5 source application not found: ",
    SOURCE_APP
  )
}

if (!dir.exists(VALIDATION_LIBRARY)) {
  stop(
    "Frozen validation library not found: ",
    VALIDATION_LIBRARY
  )
}


# ============================================================
# SOURCE THE FROZEN V0.5 BACKEND
# ============================================================

source(
  file.path(
    SOURCE_APP,
    "R",
    "project_config.R"
  )
)

source(
  file.path(
    SOURCE_APP,
    "R",
    "model_setup.R"
  )
)

source(
  file.path(
    SOURCE_APP,
    "R",
    "classical_stage02_backend.R"
  )
)

source(
  file.path(
    SOURCE_APP,
    "R",
    "classical_stage03_backend.R"
  )
)

source(
  file.path(
    SOURCE_APP,
    "R",
    "classical_stage04_backend.R"
  )
)

source(
  file.path(
    SOURCE_APP,
    "R",
    "classical_stage05_backend.R"
  )
)

source(
  file.path(
    SOURCE_APP,
    "R",
    "classical_stage06_backend.R"
  )
)

source(
  file.path(
    SOURCE_APP,
    "R",
    "classical_stage07_backend.R"
  )
)

source(
  file.path(
    SOURCE_APP,
    "R",
    "classical_stage08_backend.R"
  )
)

# Stage 01 lives here.
source(
  file.path(
    SOURCE_APP,
    "R",
    "classical_poppk.R"
  )
)



# ============================================================
# STAGE 06 SUBJECT-ID LINEAGE COMPATIBILITY
#
# nlmixr2 may internally renumber a subset cohort to 1..N.
# The frozen Reduced-N50 input intentionally preserves original
# subject IDs. Therefore Stage 06 validates one-to-one subject
# trajectories when IDs differ.
#
# Scientific safeguards retained:
#   * identical observation count
#   * one-to-one subject correspondence
#   * TIME agreement within 1e-10
#   * DV agreement within 1e-8
#
# The v0.5 source backend itself is NOT modified.
# ============================================================

.cp6_validate_fit_design <- function(
    fit,
    obs) {

  fit_data <-
    as.data.frame(
      fit
    )


  required <- c(
    "ID",
    "TIME",
    "DV"
  )


  missing <-
    setdiff(
      required,
      names(
        fit_data
      )
    )


  if (length(missing)) {

    stop(
      paste(
        "Selected Stage 02 fit does not expose:",
        paste(
          missing,
          collapse = ", "
        )
      )
    )
  }


  fit_obs <-
    fit_data[
      is.finite(
        suppressWarnings(
          as.numeric(
            fit_data$DV
          )
        )
      ),
      required,
      drop = FALSE
    ]


  for (nm in required) {

    fit_obs[[nm]] <-
      suppressWarnings(
        as.numeric(
          fit_obs[[nm]]
        )
      )

    obs[[nm]] <-
      suppressWarnings(
        as.numeric(
          obs[[nm]]
        )
      )
  }


  fit_obs <-
    fit_obs[
      order(
        fit_obs$ID,
        fit_obs$TIME,
        fit_obs$DV
      ),
      ,
      drop = FALSE
    ]


  obs_cmp <-
    obs[
      order(
        obs$ID,
        obs$TIME,
        obs$DV
      ),
      required,
      drop = FALSE
    ]


  rownames(
    fit_obs
  ) <- NULL

  rownames(
    obs_cmp
  ) <- NULL


  if (
    nrow(fit_obs) !=
    nrow(obs_cmp)
  ) {

    stop(
      paste0(
        "Stage 02 fit/data observation-count mismatch: fit=",
        nrow(fit_obs),
        ", event data=",
        nrow(obs_cmp),
        "."
      )
    )
  }


  time_ok <-
    isTRUE(
      all.equal(
        fit_obs$TIME,
        obs_cmp$TIME,
        tolerance = 1e-10,
        check.attributes = FALSE
      )
    )


  dv_ok <-
    isTRUE(
      all.equal(
        fit_obs$DV,
        obs_cmp$DV,
        tolerance = 1e-8,
        check.attributes = FALSE
      )
    )


  exact_id_ok <-
    isTRUE(
      all.equal(
        fit_obs$ID,
        obs_cmp$ID,
        tolerance = 0,
        check.attributes = FALSE
      )
    )


  # ----------------------------------------------------------
  # If original IDs are preserved, use the normal v0.5 rule.
  # ----------------------------------------------------------

  if (exact_id_ok) {

    id_ok <- TRUE

  } else {

    # --------------------------------------------------------
    # nlmixr2 subset-cohort compatibility:
    # verify a one-to-one subject trajectory mapping.
    # --------------------------------------------------------

    fit_ids <-
      sort(
        unique(
          fit_obs$ID
        )
      )


    input_ids <-
      sort(
        unique(
          obs_cmp$ID
        )
      )


    id_ok <-
      length(fit_ids) ==
      length(input_ids)


    if (id_ok) {

      for (i in seq_along(
        fit_ids
      )) {

        fit_subject <-
          fit_obs[
            fit_obs$ID ==
              fit_ids[[i]],
            ,
            drop = FALSE
          ]


        input_subject <-
          obs_cmp[
            obs_cmp$ID ==
              input_ids[[i]],
            ,
            drop = FALSE
          ]


        fit_subject <-
          fit_subject[
            order(
              fit_subject$TIME,
              fit_subject$DV
            ),
            ,
            drop = FALSE
          ]


        input_subject <-
          input_subject[
            order(
              input_subject$TIME,
              input_subject$DV
            ),
            ,
            drop = FALSE
          ]


        subject_ok <-
          nrow(fit_subject) ==
            nrow(input_subject) &&

          isTRUE(
            all.equal(
              fit_subject$TIME,
              input_subject$TIME,
              tolerance = 1e-10,
              check.attributes = FALSE
            )
          ) &&

          isTRUE(
            all.equal(
              fit_subject$DV,
              input_subject$DV,
              tolerance = 1e-8,
              check.attributes = FALSE
            )
          )


        if (!subject_ok) {

          id_ok <- FALSE

          break
        }
      }
    }


    if (id_ok) {

      message(
        paste(
          "Stage 06 lineage QC:",
          "Stage 02 fit uses internally reindexed subject IDs;",
          "one-to-one subject trajectories match the original",
          "stage02_model_input.csv IDs."
        )
      )
    }
  }


  if (
    !id_ok ||
    !time_ok ||
    !dv_ok
  ) {

    stop(
      paste(
        "Stage 02 selected fit and stage02_model_input.csv",
        "do not represent the same observation dataset.",
        "NPDE simulation was stopped."
      )
    )
  }


  data.frame(

    n_fit_observations =
      nrow(fit_obs),

    n_event_observations =
      nrow(obs_cmp),

    id_match =
      id_ok,

    time_match =
      time_ok,

    dv_match =
      dv_ok,

    overall_match =
      id_ok &&
      time_ok &&
      dv_ok,

    stringsAsFactors =
      FALSE
  )
}



# ============================================================
# RUN-LINEAGE TIMESTAMP COMPATIBILITY
#
# v0.5 normally compares run directory names:
#
#   run_YYYYMMDD_HHMMSS
#
# Stage 01 and Stage 02 can begin within the same second and
# therefore receive identical run names even though Stage 02
# finishes later.
#
# When run names differ, preserve the original v0.5 behavior.
# When they tie, use filesystem modification time as a
# high-resolution tie-breaker.
#
# The v0.5 source backend itself is NOT modified.
# ============================================================

.cp_restore_run_after <- function(
    child_run,
    parent_run) {

  if (
    is.null(child_run) ||
    is.null(parent_run) ||
    !length(child_run) ||
    !length(parent_run) ||
    is.na(child_run[1]) ||
    is.na(parent_run[1])
  ) {
    return(TRUE)
  }


  child_run <-
    as.character(
      child_run[1]
    )

  parent_run <-
    as.character(
      parent_run[1]
    )


  child_name <-
    basename(
      child_run
    )

  parent_name <-
    basename(
      parent_run
    )


  # Normal v0.5 behavior when timestamps differ.
  if (child_name > parent_name) {
    return(TRUE)
  }

  if (child_name < parent_name) {
    return(FALSE)
  }


  # Same-second run-name collision.
  # Use filesystem modification time as a tie-breaker.
  if (
    !file.exists(child_run) ||
    !file.exists(parent_run)
  ) {
    return(FALSE)
  }


  child_mtime <-
    file.info(
      child_run
    )$mtime[1]

  parent_mtime <-
    file.info(
      parent_run
    )$mtime[1]


  if (
    is.na(child_mtime) ||
    is.na(parent_mtime)
  ) {
    return(FALSE)
  }


  result <-
    isTRUE(
      child_mtime >
        parent_mtime
    )


  if (result) {

    message(
      paste(
        "Lineage QC:",
        "identical run timestamps resolved using filesystem mtime:",
        child_name,
        "is newer than its parent."
      )
    )
  }


  result
}


# ============================================================
# CHECK REQUIRED ENTRY POINTS
# ============================================================

required_functions <- c(
  ".cp_run_stage01",
  ".cp_run_stage02",
  ".cp_run_stage03",
  ".cp_run_stage04",
  ".cp_run_stage05",
  ".cp_run_stage06",
  ".cp_run_stage07",
  ".cp_run_stage08",
  "create_project_dirs",
  "copy_dataset_file",
  "build_project_config",
  "write_project_config"
)

missing_functions <- required_functions[
  !vapply(
    required_functions,
    exists,
    logical(1),
    mode = "function"
  )
]

if (length(missing_functions)) {
  stop(
    "Required backend functions are missing: ",
    paste(
      missing_functions,
      collapse = ", "
    )
  )
}


# ============================================================
# MAPPING
# ============================================================

make_mapping <- function() {

  list(
    study_id = "STUDYID",
    site_id = "SITEID",
    subjid = "SUBJID",
    usubjid = "USUBJID",
    armcd = "ARMCD",
    arm = "ARM",
    id = "ID",
    day = "DAY",
    nominal_time = "NOMTIME",
    time = "TIME",
    tad = "TAD",
    dose_sequence = "DOSESEQ",
    datetime = "",
    dv = "DV",
    amt = "AMT",
    evid = "EVID",
    cmt = "CMT",
    mdv = "MDV",
    occasion = "",
    route = "ROUTE",
    dose_level = "DOSE_LEVEL",
    source = "SOURCE"
  )
}


# ============================================================
# COVARIATE ROLES
# ============================================================

continuous_covariates <- function(scenario) {

  x <- c(
    "AGE",
    "WT",
    "CRCL",
    "ALB",
    "ALT",
    "AST",
    "HGB",
    "TARGET_LESION_SUM"
  )

  # Linear-dependence scenario adds an explicitly numeric,
  # unscaled dependent covariate.
  if (identical(
    scenario,
    "linear_dependence"
  )) {

    x <- c(
      x,
      "DEPENDENT_GROUP"
    )
  }

  x
}


categorical_covariates <- function() {

  c(
    "SEX",
    "ECOG",
    "PRIOR_IO",
    "PRIOR_DOCETAXEL",
    "SMOKING_HISTORY",
    "LIVER_METS"
  )
}


# ============================================================
# CHECKPOINT HELPERS
# ============================================================

checkpoint_path <- function(scenario) {

  file.path(
    CHECKPOINT_ROOT,
    paste0(
      scenario,
      ".rds"
    )
  )
}


new_checkpoint <- function(scenario) {

  list(
    scenario = scenario,
    started_at = format(
      Sys.time(),
      "%Y-%m-%d %H:%M:%S %Z"
    ),
    completed_at = NA_character_,
    status = "RUNNING",
    completed_stages = character(0),
    stage_outputs = list(),
    error = NA_character_
  )
}


read_checkpoint <- function(scenario) {

  path <- checkpoint_path(
    scenario
  )

  if (!file.exists(path)) {
    return(
      new_checkpoint(
        scenario
      )
    )
  }

  readRDS(
    path
  )
}


save_checkpoint <- function(x) {

  saveRDS(
    x,
    checkpoint_path(
      x$scenario
    )
  )

  invisible(
    x
  )
}


stage_complete <- function(
    checkpoint,
    stage) {

  stage %in%
    checkpoint$completed_stages
}


# ============================================================
# RESULT OUTPUT PATH HELPER
# ============================================================

result_output_dir <- function(result) {

  if (
    is.list(result) &&
    !is.null(result$output_dir)
  ) {

    return(
      as.character(
        result$output_dir
      )
    )
  }

  NA_character_
}


# ============================================================
# RUN ONE STAGE
# ============================================================

run_stage <- function(
    scenario,
    stage,
    checkpoint,
    expression) {

  if (
    stage_complete(
      checkpoint,
      stage
    )
  ) {

    cat(
      "\n",
      scenario,
      " ",
      stage,
      ": already COMPLETE - skipping\n",
      sep = ""
    )

    return(
      checkpoint
    )
  }


  cat(
    "\n============================================================\n"
  )

  cat(
    scenario,
    " - ",
    stage,
    "\n",
    sep = ""
  )

  cat(
    "============================================================\n"
  )


  started <- Sys.time()


  result <- eval.parent(
    substitute(
      expression
    )
  )


  elapsed <- as.numeric(
    difftime(
      Sys.time(),
      started,
      units = "mins"
    )
  )


  checkpoint$completed_stages <-
    unique(
      c(
        checkpoint$completed_stages,
        stage
      )
    )


  checkpoint$stage_outputs[[stage]] <-
    list(
      completed_at = format(
        Sys.time(),
        "%Y-%m-%d %H:%M:%S %Z"
      ),
      elapsed_minutes = elapsed,
      output_dir = result_output_dir(
        result
      )
    )


  save_checkpoint(
    checkpoint
  )


  cat(
    stage,
    " COMPLETE in ",
    round(
      elapsed,
      2
    ),
    " minutes\n",
    sep = ""
  )


  checkpoint
}


# ============================================================
# PROJECT SETUP
# ============================================================

prepare_project <- function(
    scenario,
    data,
    source_path) {

  project_name <- paste0(
    "classic_validation_",
    scenario
  )


  project_root <- file.path(
    REPORT_ROOT,
    "projects",
    project_name
  )


  # Existing project is preserved on restart.
  if (!dir.exists(project_root)) {

    project_root <-
      create_project_dirs(
        REPORT_ROOT,
        project_name
      )


    dataset_file <-
      copy_dataset_file(
        source_path,
        project_root
      )


    cfg <-
      build_project_config(

        project_root =
          project_root,

        dataset_file =
          dataset_file,

        scenario =
          scenario,

        id_column =
          "ID",

        time_column =
          "TIME",

        dv_column =
          "DV",

        amt_column =
          "AMT",

        evid_column =
          "EVID",

        cmt_column =
          "CMT",

        mdv_column =
          "MDV",

        study_column =
          "STUDYID",

        site_column =
          "SITEID",

        subjid_column =
          "SUBJID",

        usubjid_column =
          "USUBJID",

        armcd_column =
          "ARMCD",

        arm_column =
          "ARM",

        day_column =
          "DAY",

        nomtime_column =
          "NOMTIME",

        tad_column =
          "TAD",

        doseseq_column =
          "DOSESEQ",

        route_column =
          "ROUTE",

        dose_level_column =
          "DOSE_LEVEL",

        source_column =
          "SOURCE",

        continuous_covariates =
          continuous_covariates(
            scenario
          ),

        categorical_covariates =
          categorical_covariates(),

        excluded_columns =
          character(0),

        unassigned_columns =
          character(0),

        data_source =
          "frozen_validation_scenario"
      )


    write_project_config(
      cfg,
      project_root
    )

  } else {

    cfg_path <- file.path(
      project_root,
      "config",
      "project.yml"
    )

    if (!file.exists(cfg_path)) {

      stop(
        "Existing project has no project.yml: ",
        project_root
      )
    }


    cfg <-
      yaml::read_yaml(
        cfg_path
      )
  }


  list(
    project_name =
      project_name,

    project_root =
      project_root,

    config =
      cfg,

    mapping =
      cfg$mapping
  )
}


# ============================================================
# DATASET QC
# ============================================================

validate_dataset <- function(
    data,
    scenario) {

  required <- c(
    "ID",
    "TIME",
    "DV",
    "AMT",
    "EVID",
    "CMT",
    "MDV"
  )


  missing <- setdiff(
    required,
    names(
      data
    )
  )


  if (length(missing)) {

    stop(
      scenario,
      ": required columns missing: ",
      paste(
        missing,
        collapse = ", "
      )
    )
  }


  expected_n <- if (
    identical(
      scenario,
      "reduced_n50"
    )
  ) {
    50L
  } else {
    100L
  }


  actual_n <-
    length(
      unique(
        data$ID
      )
    )


  if (!identical(
    as.integer(actual_n),
    as.integer(expected_n)
  )) {

    stop(
      scenario,
      ": expected ",
      expected_n,
      " subjects but found ",
      actual_n
    )
  }


  TRUE
}



# ============================================================
# MODEL SETUP
#
# Reproduces the v0.5 "Save Model Setup" backend behavior.
# Stage 01 requires a saved Model Setup before fitting.
# ============================================================

ensure_model_setup <- function(
    scenario,
    data,
    project,
    dataset_name,
    source_path) {

  pname <-
    .ms_safe_name(
      project$project_name
    )


  if (!nzchar(pname)) {

    stop(
      scenario,
      ": invalid project name for Model Setup."
    )
  }


  setup_root <- file.path(
    REPORT_ROOT,
    "projects",
    pname,
    "model_setup"
  )


  # ----------------------------------------------------------
  # REUSE AN EXISTING VALID MODEL SETUP ON RESTART
  # ----------------------------------------------------------

  if (dir.exists(setup_root)) {

    existing <-
      list.dirs(
        setup_root,
        recursive = FALSE,
        full.names = TRUE
      )


    existing <-
      existing[
        file.exists(
          file.path(
            existing,
            "model_setup.yml"
          )
        )
      ]


    if (length(existing)) {

      info <-
        file.info(
          existing
        )


      existing <-
        existing[
          order(
            info$mtime,
            decreasing = TRUE
          )
        ]


      out_dir <-
        normalizePath(
          existing[[1]],
          winslash = "/",
          mustWork = TRUE
        )


      cat(
        "\nMODEL SETUP ALREADY SAVED - REUSING\n",
        "Scenario: ",
        scenario,
        "\nLocation: ",
        out_dir,
        "\n",
        sep = ""
      )


      return(
        list(
          output_dir = out_dir,
          spec_path = file.path(
            out_dir,
            "model_setup.yml"
          ),
          reused = TRUE
        )
      )
    }
  }


  # ----------------------------------------------------------
  # MODEL READINESS
  # ----------------------------------------------------------

  readiness <-
    .ms_readiness(
      data
    )


  if (any(
    readiness$status == "FAIL"
  )) {

    bad <-
      readiness$check[
        readiness$status == "FAIL"
      ]


    stop(
      scenario,
      ": Model readiness has unresolved FAIL checks: ",
      paste(
        bad,
        collapse = ", "
      )
    )
  }


  # ----------------------------------------------------------
  # V0.5 MODEL SETUP DEFAULTS
  # ----------------------------------------------------------

  input <- list(

    ka = 1.0,
    cl = 5.0,
    vc = 20.0,
    q = 3.0,
    vp = 30.0,

    iiv_candidates =
      IIV_STRUCTURES,

    ruv_candidates =
      RUV_STRUCTURES,

    omega_sd =
      ETA_SD,

    prop_sd =
      PROP_SD,

    add_sd =
      ADD_SD,

    criterion =
      "BIC",

    nonmem_iiv =
      "CL_VC",

    nonmem_ruv =
      "proportional"
  )


  input_values <- list(

    project_name =
      pname,

    ka =
      input$ka,

    cl =
      input$cl,

    vc =
      input$vc,

    q =
      input$q,

    vp =
      input$vp,

    iiv_candidates =
      input$iiv_candidates,

    ruv_candidates =
      input$ruv_candidates,

    criterion =
      input$criterion
  )


  # Use the copied project dataset as provenance when available.
  provenance_source <-
    project$config$input$dataset_file


  if (
    is.null(provenance_source) ||
    !length(provenance_source) ||
    !nzchar(
      as.character(
        provenance_source[[1]]
      )
    )
  ) {

    provenance_source <-
      source_path

  } else {

    provenance_source <-
      as.character(
        provenance_source[[1]]
      )
  }


  # ----------------------------------------------------------
  # CREATE MODEL SETUP RUN
  # ----------------------------------------------------------

  run_id <- paste0(
    "model_setup_",
    format(
      Sys.time(),
      "%Y%m%d_%H%M%S"
    )
  )


  out_dir <- file.path(
    setup_root,
    run_id
  )


  dir.create(
    out_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  spec_path <- file.path(
    out_dir,
    "model_setup.yml"
  )

  summary_path <- file.path(
    out_dir,
    "dataset_summary.csv"
  )

  readiness_path <- file.path(
    out_dir,
    "model_readiness.csv"
  )

  text_summary_path <- file.path(
    out_dir,
    "model_setup_summary.txt"
  )

  ctl_path <- file.path(
    out_dir,
    "nonmem_base_model.ctl"
  )

  nmdata_path <- file.path(
    out_dir,
    "nonmem_data.csv"
  )

  manifest_path <- file.path(
    out_dir,
    "model_setup_manifest.csv"
  )


  # ----------------------------------------------------------
  # WRITE EXACT MODEL SETUP ARTIFACT TYPES USED BY V0.5
  # ----------------------------------------------------------

  yaml::write_yaml(

    .ms_spec(
      data =
        data,

      dataset_name =
        dataset_name,

      source_path =
        provenance_source,

      project_name =
        pname,

      input =
        input
    ),

    spec_path
  )


  utils::write.csv(

    .ms_dataset_summary(
      data,
      dataset_name
    ),

    summary_path,

    row.names = FALSE
  )


  utils::write.csv(

    readiness,

    readiness_path,

    row.names = FALSE
  )


  writeLines(

    .ms_setup_summary_text(
      data,
      dataset_name,
      input_values
    ),

    text_summary_path
  )


  nonmem_text <-
    .ms_nonmem_control_stream(

      problem =
        paste(
          pname,
          "base model"
        ),

      ka =
        input$ka,

      cl =
        input$cl,

      vc =
        input$vc,

      q =
        input$q,

      vp =
        input$vp,

      iiv_candidate =
        input$nonmem_iiv,

      ruv =
        input$nonmem_ruv,

      omega_sd =
        input$omega_sd,

      prop_sd =
        input$prop_sd,

      add_sd =
        input$add_sd
    )


  writeLines(
    nonmem_text,
    ctl_path
  )


  .ms_write_nonmem_data(
    data,
    nmdata_path
  )


  manifest <- data.frame(

    file =
      basename(
        c(
          spec_path,
          summary_path,
          readiness_path,
          text_summary_path,
          ctl_path,
          nmdata_path
        )
      ),

    role =
      c(
        "Model setup specification",
        "Dataset summary",
        "Model readiness checks",
        "NONMEM-style setup summary",
        "NONMEM control-stream template",
        "NONMEM numeric input data"
      ),

    stringsAsFactors =
      FALSE
  )


  utils::write.csv(

    manifest,

    manifest_path,

    row.names = FALSE
  )


  cat(
    "\nMODEL SETUP SAVED\n",
    "Scenario: ",
    scenario,
    "\nProject: ",
    pname,
    "\nLocation: ",
    normalizePath(
      out_dir,
      winslash = "/",
      mustWork = TRUE
    ),
    "\n",
    sep = ""
  )


  list(

    output_dir =
      normalizePath(
        out_dir,
        winslash = "/",
        mustWork = TRUE
      ),

    spec_path =
      normalizePath(
        spec_path,
        winslash = "/",
        mustWork = TRUE
      ),

    nonmem_ctl =
      normalizePath(
        ctl_path,
        winslash = "/",
        mustWork = TRUE
      ),

    nonmem_data =
      normalizePath(
        nmdata_path,
        winslash = "/",
        mustWork = TRUE
      ),

    reused =
      FALSE
  )
}


# ============================================================
# RUN ONE SCENARIO
# ============================================================

run_scenario <- function(
    scenario) {

  log_path <- file.path(
    LOG_ROOT,
    paste0(
      scenario,
      ".log"
    )
  )


  zz <- file(
    log_path,
    open = "at"
  )


  sink(
    zz,
    split = TRUE
  )

  sink(
    zz,
    type = "message"
  )


  on.exit(
    {
      sink(
        type = "message"
      )

      sink()

      close(
        zz
      )
    },
    add = TRUE
  )


  cat(
    "\n\n============================================================\n"
  )

  cat(
    "SCENARIO: ",
    scenario,
    "\n",
    sep = ""
  )

  cat(
    "START: ",
    format(
      Sys.time(),
      "%Y-%m-%d %H:%M:%S %Z"
    ),
    "\n"
  )

  cat(
    "============================================================\n"
  )


  checkpoint <-
    read_checkpoint(
      scenario
    )


  if (
    identical(
      checkpoint$status,
      "COMPLETE"
    )
  ) {

    cat(
      "Scenario already COMPLETE - skipping.\n"
    )

    return(
      checkpoint
    )
  }


  source_path <- file.path(
    VALIDATION_LIBRARY,
    "poppk_validation_scenarios",
    scenario,
    "poppk_dataset_clinical.csv"
  )


  if (!file.exists(source_path)) {

    stop(
      "Frozen dataset not found: ",
      source_path
    )
  }


  data <-
    utils::read.csv(
      source_path,
      check.names = FALSE
    )


  validate_dataset(
    data,
    scenario
  )


  project <-
    prepare_project(
      scenario,
      data,
      source_path
    )


  # ----------------------------------------------------------
  # REQUIRED V0.5 MODEL SETUP
  # ----------------------------------------------------------

  model_setup <-
    ensure_model_setup(
      scenario = scenario,
      data = data,
      project = project,
      dataset_name = basename(source_path),
      source_path = source_path
    )


  project_name <-
    project$project_name


  mapping <-
    project$mapping


  dataset_name <-
    basename(
      source_path
    )


  checkpoint$status <-
    "RUNNING"

  checkpoint$error <-
    NA_character_

  save_checkpoint(
    checkpoint
  )


  # ----------------------------------------------------------
  # STAGE 01
  # ----------------------------------------------------------

  checkpoint <-
    run_stage(
      scenario,
      "Stage_01",
      checkpoint,

      .cp_run_stage01(
        data = data,
        mapping = mapping,
        app_root = REPORT_ROOT,
        project_name = project_name,
        dataset_name = dataset_name
      )
    )


  # ----------------------------------------------------------
  # STAGE 02
  # ----------------------------------------------------------

  checkpoint <-
    run_stage(
      scenario,
      "Stage_02",
      checkpoint,

      .cp_run_stage02(
        data = data,
        mapping = mapping,
        app_root = REPORT_ROOT,
        project_name = project_name,
        dataset_name = dataset_name,
        iiv_structures = IIV_STRUCTURES,
        ruv_structures = RUV_STRUCTURES,
        eta_sd = ETA_SD,
        prop_sd = PROP_SD,
        add_sd = ADD_SD
      )
    )


  # ----------------------------------------------------------
  # STAGE 03 - PARAMETER UNCERTAINTY / BOOTSTRAP
  # ----------------------------------------------------------

  checkpoint <-
    run_stage(
      scenario,
      "Stage_03",
      checkpoint,

      .cp_run_stage03(
        data = data,
        mapping = mapping,
        app_root = REPORT_ROOT,
        project_name = project_name,
        dataset_name = dataset_name,
        n_bootstrap = N_BOOTSTRAP,
        seed = BOOTSTRAP_SEED
      )
    )


  # ----------------------------------------------------------
  # STAGE 04 - GOF / VPC
  # ----------------------------------------------------------

  checkpoint <-
    run_stage(
      scenario,
      "Stage_04",
      checkpoint,

      .cp_run_stage04(
        app_root = REPORT_ROOT,
        project_name = project_name,
        dataset_name = dataset_name,
        n_vpc = N_VPC,
        seed = VPC_SEED
      )
    )


  # ----------------------------------------------------------
  # STAGE 05 - ETA / SHRINKAGE / AI EXPORT
  # ----------------------------------------------------------

  checkpoint <-
    run_stage(
      scenario,
      "Stage_05",
      checkpoint,

      .cp_run_stage05(
        app_root = REPORT_ROOT,
        project_name = project_name,
        dataset_name = dataset_name,
        shrinkage_caution = 20,
        shrinkage_review = 30
      )
    )


  # ----------------------------------------------------------
  # STAGE 06 - NPDE
  # ----------------------------------------------------------

  checkpoint <-
    run_stage(
      scenario,
      "Stage_06",
      checkpoint,

      .cp_run_stage06(
        app_root = REPORT_ROOT,
        project_name = project_name,
        dataset_name = dataset_name,
        n_sim = N_NPDE,
        seed = NPDE_SEED
      )
    )


  # ----------------------------------------------------------
  # STAGE 07 - SCM
  # ----------------------------------------------------------

  checkpoint <-
    run_stage(
      scenario,
      "Stage_07",
      checkpoint,

      .cp_run_stage07(
        app_root = REPORT_ROOT,
        project_name = project_name,
        dataset_name = dataset_name,
        forward_p = SCM_FORWARD_P,
        theta_limit = SCM_THETA_LIMIT,
        candidate_ids = NULL
      )
    )



  # ----------------------------------------------------------
  # STAGE 05 REFRESH AFTER STAGE 07
  #
  # Stage 08 intentionally rejects stale ETA / Shrinkage
  # artifacts. Refresh Stage 05 after the final Stage 07
  # lineage activity before creating the final qualification
  # package.
  # ----------------------------------------------------------

  checkpoint <-
    run_stage(
      scenario,
      "Stage_05_refresh",
      checkpoint,

      .cp_run_stage05(
        app_root = REPORT_ROOT,
        project_name = project_name,
        dataset_name = dataset_name,
        shrinkage_caution = 20,
        shrinkage_review = 30
      )
    )


  # ----------------------------------------------------------
  # STAGE 08 - FINAL QUALIFICATION
  # ----------------------------------------------------------

  checkpoint <-
    run_stage(
      scenario,
      "Stage_08",
      checkpoint,

      .cp_run_stage08(
        app_root = REPORT_ROOT,
        project_name = project_name,
        dataset_name = dataset_name
      )
    )


  checkpoint$status <-
    "COMPLETE"

  checkpoint$completed_at <-
    format(
      Sys.time(),
      "%Y-%m-%d %H:%M:%S %Z"
    )

  checkpoint$error <-
    NA_character_


  save_checkpoint(
    checkpoint
  )


  cat(
    "\nSCENARIO COMPLETE: ",
    scenario,
    "\n",
    sep = ""
  )


  checkpoint
}


# ============================================================
# PROVENANCE MANIFEST
# ============================================================

provenance <- data.frame(

  item = c(
    "Backend",
    "Backend directory",
    "Frozen validation library",
    "Report output root",
    "IIV candidate structures",
    "RUV candidate structures",
    "Initial ETA SD",
    "Initial proportional SD",
    "Initial additive SD",
    "Bootstrap replicates",
    "VPC simulations",
    "NPDE simulations",
    "Bootstrap seed",
    "VPC seed",
    "NPDE seed"
  ),

  value = c(
    "Model Validation App v0.5",
    SOURCE_APP,
    VALIDATION_LIBRARY,
    REPORT_ROOT,
    paste(
      IIV_STRUCTURES,
      collapse = "; "
    ),
    paste(
      RUV_STRUCTURES,
      collapse = "; "
    ),
    ETA_SD,
    PROP_SD,
    ADD_SD,
    N_BOOTSTRAP,
    N_VPC,
    N_NPDE,
    BOOTSTRAP_SEED,
    VPC_SEED,
    NPDE_SEED
  ),

  stringsAsFactors = FALSE
)


utils::write.csv(
  provenance,
  file.path(
    SUMMARY_ROOT,
    "classical_validation_provenance.csv"
  ),
  row.names = FALSE
)


# ============================================================
# RUN ALL SIX SCENARIOS
# ============================================================

results <- vector(
  "list",
  length(
    SCENARIOS
  )
)

names(
  results
) <- SCENARIOS


for (scenario in SCENARIOS) {

  cat(
    "\n\n############################################################\n"
  )

  cat(
    "# STARTING ",
    toupper(
      scenario
    ),
    "\n",
    sep = ""
  )

  cat(
    "############################################################\n"
  )


  results[[scenario]] <-
    tryCatch(

      {

        run_scenario(
          scenario
        )

      },

      error = function(e) {

        message(
          "\nERROR IN SCENARIO ",
          scenario,
          ": ",
          conditionMessage(
            e
          )
        )


        checkpoint <-
          read_checkpoint(
            scenario
          )


        checkpoint$status <-
          "FAILED"

        checkpoint$error <-
          conditionMessage(
            e
          )

        checkpoint$completed_at <-
          format(
            Sys.time(),
            "%Y-%m-%d %H:%M:%S %Z"
          )


        save_checkpoint(
          checkpoint
        )


        checkpoint
      }
    )
}


# ============================================================
# FINAL RUN STATUS TABLE
# ============================================================

status_table <-
  do.call(

    rbind,

    lapply(
      SCENARIOS,

      function(scenario) {

        x <-
          read_checkpoint(
            scenario
          )


        data.frame(

          scenario =
            scenario,

          status =
            x$status,

          stages_completed =
            paste(
              x$completed_stages,
              collapse = "; "
            ),

          n_stages_completed =
            length(
              x$completed_stages
            ),

          started_at =
            x$started_at,

          completed_at =
            x$completed_at,

          error =
            ifelse(
              is.na(
                x$error
              ),
              "",
              x$error
            ),

          stringsAsFactors =
            FALSE
        )
      }
    )
  )


utils::write.csv(

  status_table,

  file.path(
    SUMMARY_ROOT,
    "classical_validation_run_status.csv"
  ),

  row.names = FALSE
)


cat(
  "\n\n============================================================\n"
)

cat(
  "FINAL CLASSICAL VALIDATION RUN STATUS\n"
)

cat(
  "============================================================\n"
)

print(
  status_table,
  row.names = FALSE
)


cat(
  "\nResults saved under:\n",
  REPORT_ROOT,
  "\n",
  sep = ""
)


cat(
  "\nStatus table:\n",
  file.path(
    SUMMARY_ROOT,
    "classical_validation_run_status.csv"
  ),
  "\n",
  sep = ""
)
