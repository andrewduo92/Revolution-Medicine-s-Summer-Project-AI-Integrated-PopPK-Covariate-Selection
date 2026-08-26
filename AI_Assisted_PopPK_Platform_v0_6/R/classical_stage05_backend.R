# ============================================================
# Classical PopPK Stage 05
# ETA / Shrinkage / AI Handoff
#
# Purpose:
#   1. Extract one ETA row per subject from the selected
#      Stage 02 nlmixr2 fit.
#   2. Calculate SD-based ETA shrinkage.
#   3. Summarize ETA distributions and correlations.
#   4. Merge subject-level checked-out covariates.
#   5. Assess whether the EBE dataset is suitable for AI
#      covariate discovery.
#   6. Save an AI-ready subject-level dataset.
#
# No model refitting is performed.
# ============================================================


# ------------------------------------------------------------
# Generic helpers
# ------------------------------------------------------------

.cp5_latest_run <- function(
    root,
    required = character()) {

  if (!dir.exists(root)) {
    return(NULL)
  }

  runs <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  runs <- runs[
    grepl(
      "^run_[0-9]{8}_[0-9]{6}$",
      basename(runs)
    )
  ]

  if (!length(runs)) {
    return(NULL)
  }

  runs <- runs[
    order(
      basename(runs),
      decreasing = TRUE
    )
  ]

  if (!length(required)) {
    return(runs[1])
  }

  for (run_dir in runs) {

    if (
      all(
        file.exists(
          file.path(
            run_dir,
            required
          )
        )
      )
    ) {
      return(run_dir)
    }
  }

  NULL
}


.cp5_read_csv <- function(path) {

  if (!file.exists(path)) {
    return(data.frame())
  }

  utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}


.cp5_normalize_eta_name <- function(x) {

  gsub(
    "[^a-z0-9]",
    "",
    tolower(
      as.character(x)
    )
  )
}


.cp5_eta_target_name <- function(x) {

  nm <- tolower(
    as.character(x)
  )

  nm <- sub(
    "^eta[._]?",
    "",
    nm
  )

  nm <- gsub(
    "[^a-z0-9]+",
    "_",
    nm
  )

  paste0(
    "ETA_",
    toupper(nm)
  )
}


.cp5_numeric_summary <- function(x) {

  x <- suppressWarnings(
    as.numeric(x)
  )

  x <- x[
    is.finite(x)
  ]

  if (!length(x)) {

    return(
      c(
        n = 0,
        mean = NA_real_,
        sd = NA_real_,
        min = NA_real_,
        q025 = NA_real_,
        median = NA_real_,
        q975 = NA_real_,
        max = NA_real_
      )
    )
  }

  c(
    n =
      length(x),

    mean =
      mean(x),

    sd =
      if (length(x) > 1) {
        stats::sd(x)
      } else {
        NA_real_
      },

    min =
      min(x),

    q025 =
      as.numeric(
        stats::quantile(
          x,
          0.025,
          names = FALSE
        )
      ),

    median =
      stats::median(x),

    q975 =
      as.numeric(
        stats::quantile(
          x,
          0.975,
          names = FALSE
        )
      ),

    max =
      max(x)
  )
}


# ------------------------------------------------------------
# Stage 02 selected fit
# ------------------------------------------------------------

.cp5_stage02_input <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "02_IIV_RUV_FOCEI"
  )

  run_dir <-
    .cp5_latest_run(
      root,
      c(
        "Fits/stage02_selected_fit.rds",
        "Tables/stage02_selected_model.csv"
      )
    )

  if (is.null(run_dir)) {

    stop(
      "No complete Stage 02 selected-model run was found."
    )
  }


  fit_path <- file.path(
    run_dir,
    "Fits",
    "stage02_selected_fit.rds"
  )


  selected_model <-
    .cp5_read_csv(
      file.path(
        run_dir,
        "Tables",
        "stage02_selected_model.csv"
      )
    )


  list(
    run_dir = run_dir,
    fit_path = fit_path,
    fit = readRDS(fit_path),
    selected_model = selected_model
  )
}


# ------------------------------------------------------------
# Stage 04 prerequisite
# ------------------------------------------------------------

.cp5_stage04_status <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "04_Model_Diagnostics"
  )


  run_dir <-
    .cp5_latest_run(
      root,
      "Tables/stage04_integrated_assessment.csv"
    )


  if (is.null(run_dir)) {

    return(
      list(
        run_dir = NA_character_,
        status = "NOT RUN",
        pass = FALSE
      )
    )
  }


  tab <-
    .cp5_read_csv(
      file.path(
        run_dir,
        "Tables",
        "stage04_integrated_assessment.csv"
      )
    )


  status <- "REVIEW"


  if (
    nrow(tab) &&
    all(
      c(
        "component",
        "status"
      ) %in%
      names(tab)
    )
  ) {

    i <- which(
      grepl(
        "Overall",
        tab$component,
        ignore.case = TRUE
      )
    )

    if (length(i)) {

      status <-
        toupper(
          as.character(
            tab$status[i[1]]
          )
        )
    }
  }


  list(
    run_dir = run_dir,
    status = status,
    pass = identical(status, "PASS")
  )
}


# ------------------------------------------------------------
# ETA extraction
# ------------------------------------------------------------

.cp5_extract_subject_etas <- function(fit) {

  fit_table <-
    as.data.frame(
      fit,
      check.names = FALSE
    )


  if (!"ID" %in% names(fit_table)) {

    stop(
      paste(
        "Selected Stage 02 fit does not contain ID.",
        "Available columns:",
        paste(
          names(fit_table),
          collapse = ", "
        )
      )
    )
  }


  normalized <-
    .cp5_normalize_eta_name(
      names(fit_table)
    )


  eta_idx <- which(
    grepl(
      "^eta",
      normalized
    )
  )


  if (!length(eta_idx)) {

    stop(
      "No ETA columns were detected in the selected Stage 02 fit."
    )
  }


  eta_source_names <-
    names(fit_table)[eta_idx]


  eta_target_names <-
    vapply(
      eta_source_names,
      .cp5_eta_target_name,
      character(1)
    )


  if (
    anyDuplicated(
      eta_target_names
    )
  ) {

    stop(
      paste(
        "ETA source-column normalization created duplicate targets:",
        paste(
          eta_target_names[
            duplicated(
              eta_target_names
            )
          ],
          collapse = ", "
        )
      )
    )
  }


  out <-
    fit_table[
      ,
      c(
        "ID",
        eta_source_names
      ),
      drop = FALSE
    ]


  names(out) <-
    c(
      "ID",
      eta_target_names
    )


  out$ID <-
    as.character(
      out$ID
    )


  for (nm in eta_target_names) {

    out[[nm]] <-
      suppressWarnings(
        as.numeric(
          out[[nm]]
        )
      )
  }


  out <-
    unique(out)


  # Every subject must have exactly one unique ETA vector.
  counts <- table(
    out$ID
  )


  bad_ids <-
    names(counts)[
      counts > 1
    ]


  if (length(bad_ids)) {

    stop(
      paste(
        "Multiple distinct ETA vectors were found for subject(s):",
        paste(
          head(
            bad_ids,
            20
          ),
          collapse = ", "
        )
      )
    )
  }


  out <-
    out[
      order(
        out$ID
      ),
      ,
      drop = FALSE
    ]


  if (!nrow(out)) {
    stop(
      "No subject-level ETA records were created."
    )
  }


  for (nm in eta_target_names) {

    if (
      any(
        !is.finite(
          out[[nm]]
        )
      )
    ) {

      stop(
        paste0(
          "ETA target ",
          nm,
          " contains missing or non-finite values."
        )
      )
    }
  }


  list(

    data =
      out,

    source_columns =
      data.frame(
        source_column =
          eta_source_names,
        target =
          eta_target_names,
        stringsAsFactors = FALSE
      )
  )
}


# ------------------------------------------------------------
# ETA summaries
# ------------------------------------------------------------

.cp5_eta_summary <- function(
    eta_data,
    targets) {

  rows <- lapply(
    targets,
    function(target) {

      x <-
        .cp5_numeric_summary(
          eta_data[[target]]
        )


      data.frame(

        ETA =
          target,

        n =
          as.integer(
            x["n"]
          ),

        mean =
          x["mean"],

        sd =
          x["sd"],

        min =
          x["min"],

        q025 =
          x["q025"],

        median =
          x["median"],

        q975 =
          x["q975"],

        max =
          x["max"],

        stringsAsFactors = FALSE
      )
    }
  )


  do.call(
    rbind,
    rows
  )
}


# ------------------------------------------------------------
# Omega / shrinkage
# ------------------------------------------------------------

.cp5_get_omega <- function(fit) {

  omega <- fit$omega


  if (
    is.null(omega) ||
    !length(omega)
  ) {

    stop(
      "Omega matrix could not be obtained from the Stage 02 fit."
    )
  }


  omega <-
    as.matrix(
      omega
    )


  if (
    nrow(omega) != ncol(omega)
  ) {

    stop(
      "Stage 02 omega object is not a square matrix."
    )
  }


  omega
}


.cp5_match_omega_eta <- function(
    eta_target,
    omega_names) {

  target_norm <-
    .cp5_normalize_eta_name(
      eta_target
    )


  omega_norm <-
    .cp5_normalize_eta_name(
      omega_names
    )


  i <- match(
    target_norm,
    omega_norm
  )


  if (is.na(i)) {
    return(NA_integer_)
  }


  i
}


.cp5_shrinkage <- function(
    fit,
    eta_data,
    targets,
    caution_threshold = 20,
    review_threshold = 30) {

  omega <-
    .cp5_get_omega(
      fit
    )


  omega_names <-
    rownames(
      omega
    )


  if (is.null(omega_names)) {

    stop(
      "Omega matrix has no ETA row names."
    )
  }


  rows <- lapply(
    targets,
    function(target) {

      i <-
        .cp5_match_omega_eta(
          target,
          omega_names
        )


      if (is.na(i)) {

        return(
          data.frame(
            ETA = target,
            omega_variance = NA_real_,
            omega_sd = NA_real_,
            ebe_variance = stats::var(eta_data[[target]]),
            ebe_sd = stats::sd(eta_data[[target]]),
            shrink_sd_percent = NA_real_,
            shrink_variance_percent = NA_real_,
            classification = "REVIEW",
            stringsAsFactors = FALSE
          )
        )
      }


      omega_var <-
        as.numeric(
          omega[i, i]
        )


      omega_sd <-
        if (
          is.finite(omega_var) &&
          omega_var > 0
        ) {
          sqrt(
            omega_var
          )
        } else {
          NA_real_
        }


      ebe_var <-
        stats::var(
          eta_data[[target]]
        )


      ebe_sd <-
        stats::sd(
          eta_data[[target]]
        )


      shrink_sd <-
        if (
          is.finite(omega_sd) &&
          omega_sd > 0
        ) {

          100 *
            (
              1 -
              ebe_sd /
              omega_sd
            )

        } else {
          NA_real_
        }


      shrink_var <-
        if (
          is.finite(omega_var) &&
          omega_var > 0
        ) {

          100 *
            (
              1 -
              ebe_var /
              omega_var
            )

        } else {
          NA_real_
        }


      classification <-
        if (!is.finite(shrink_sd)) {

          "REVIEW"

        } else if (
          shrink_sd >
          review_threshold
        ) {

          "REVIEW"

        } else if (
          shrink_sd >=
          caution_threshold
        ) {

          "CAUTION"

        } else {

          "LOW"
        }


      data.frame(

        ETA =
          target,

        omega_variance =
          omega_var,

        omega_sd =
          omega_sd,

        ebe_variance =
          ebe_var,

        ebe_sd =
          ebe_sd,

        shrink_sd_percent =
          shrink_sd,

        shrink_variance_percent =
          shrink_var,

        classification =
          classification,

        stringsAsFactors = FALSE
      )
    }
  )


  do.call(
    rbind,
    rows
  )
}


# ------------------------------------------------------------
# Checked-out dataset / project covariates
# ------------------------------------------------------------

.cp5_latest_checkout <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "checkout"
  )


  if (!dir.exists(root)) {
    return(NULL)
  }


  dirs <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )


  dirs <- dirs[
    grepl(
      "^checkout_[0-9]{8}_[0-9]{6}$",
      basename(dirs)
    )
  ]


  dirs <- dirs[
    order(
      basename(dirs),
      decreasing = TRUE
    )
  ]


  for (d in dirs) {

    path <- file.path(
      d,
      "checked_out_dataset.csv"
    )

    if (file.exists(path)) {

      return(
        list(
          dir = d,
          path = path
        )
      )
    }
  }


  NULL
}


.cp5_project_config <- function(
    app_root,
    project_name) {

  path <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "config",
    "project.yml"
  )


  if (!file.exists(path)) {
    stop(
      "Project configuration file was not found: ",
      path
    )
  }


  list(
    path = path,
    config = yaml::read_yaml(path)
  )
}


.cp5_character_vector <- function(x) {

  if (
    is.null(x) ||
    !length(x)
  ) {
    return(character())
  }


  unname(
    unlist(
      x,
      use.names = FALSE
    )
  )
}



# ------------------------------------------------------------
# Stage 02 modeling dataset for subject-level covariates
# ------------------------------------------------------------

.cp5_stage02_model_input <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "02_IIV_RUV_FOCEI"
  )

  if (!dir.exists(root)) {
    return(NULL)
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

  if (!length(runs)) {
    return(NULL)
  }


  complete <- vapply(
    runs,
    function(run_dir) {

      all(
        file.exists(
          c(
            file.path(
              run_dir,
              "Fits",
              "stage02_selected_fit.rds"
            ),
            file.path(
              run_dir,
              "Tables",
              "stage02_model_input.csv"
            ),
            file.path(
              run_dir,
              "Tables",
              "stage02_selected_model.csv"
            )
          )
        )
      )
    },
    logical(1)
  )

  runs <- runs[
    complete
  ]

  if (!length(runs)) {
    return(NULL)
  }


  info <- file.info(
    runs
  )

  run_dir <- runs[
    order(
      info$mtime,
      decreasing = TRUE
    )
  ][1]


  list(
    dir =
      run_dir,

    path =
      file.path(
        run_dir,
        "Tables",
        "stage02_model_input.csv"
      ),

    fit_path =
      file.path(
        run_dir,
        "Fits",
        "stage02_selected_fit.rds"
      ),

    selected_model_path =
      file.path(
        run_dir,
        "Tables",
        "stage02_selected_model.csv"
      )
  )
}


.cp5_candidate_covariates <- function(config) {

  cov_cfg <-
    config$covariates


  continuous <-
    .cp5_character_vector(
      cov_cfg$continuous
    )


  categorical <-
    .cp5_character_vector(
      cov_cfg$categorical
    )


  unscaled <-
    .cp5_character_vector(
      cov_cfg$unscaled_numeric
    )


  excluded <-
    unique(
      c(
        .cp5_character_vector(
          cov_cfg$excluded
        ),
        "ETA_SOURCE"
      )
    )


  candidates <-
    unique(
      c(
        continuous,
        categorical,
        unscaled
      )
    )


  candidates <-
    setdiff(
      candidates,
      excluded
    )


  list(
    continuous = continuous,
    categorical = categorical,
    unscaled_numeric = unscaled,
    excluded = excluded,
    candidates = candidates
  )
}


.cp5_find_id_column <- function(
    config,
    data_names) {

  configured <-
    config$mapping$id


  if (
    !is.null(configured) &&
    length(configured) &&
    nzchar(
      as.character(
        configured
      )
    ) &&
    as.character(
      configured
    ) %in%
    data_names
  ) {

    return(
      as.character(
        configured
      )
    )
  }


  choices <- c(
    "ID",
    "id"
  )


  found <- choices[
    choices %in%
    data_names
  ]


  if (!length(found)) {
    stop(
      "Could not identify subject ID in the Stage 02 modeling dataset."
    )
  }


  found[1]
}


.cp5_subject_covariates <- function(
    checkout_data,
    id_column,
    candidates) {

  available <-
    intersect(
      candidates,
      names(checkout_data)
    )


  missing <-
    setdiff(
      candidates,
      names(checkout_data)
    )


  if (!length(available)) {

    consistency <-
      data.frame(
        covariate = candidates,
        available = FALSE,
        subject_invariant = NA,
        max_distinct_values_per_subject = NA_integer_,
        status = "MISSING",
        stringsAsFactors = FALSE
      )


    return(
      list(
        data =
          data.frame(
            ID =
              unique(
                as.character(
                  checkout_data[[id_column]]
                )
              ),
            stringsAsFactors = FALSE
          ),

        consistency =
          consistency,

        included =
          character(),

        excluded_time_varying =
          character(),

        missing =
          missing
      )
    )
  }


  ids <-
    unique(
      as.character(
        checkout_data[[id_column]]
      )
    )


  ids <- ids[
    !is.na(ids) &
    nzchar(ids)
  ]


  subject_data <-
    data.frame(
      ID =
        sort(ids),
      stringsAsFactors = FALSE
    )


  consistency_rows <- list()
  time_varying <- character()


  for (covariate in available) {

    max_distinct <- 0L


    values_by_id <- lapply(
      subject_data$ID,
      function(id) {

        x <-
          checkout_data[
            as.character(
              checkout_data[[id_column]]
            ) == id,
            covariate,
            drop = TRUE
          ]


        x <- x[
          !is.na(x)
        ]


        unique(x)
      }
    )


    n_distinct <-
      vapply(
        values_by_id,
        length,
        integer(1)
      )


    if (length(n_distinct)) {

      max_distinct <-
        max(
          n_distinct
        )
    }


    invariant <-
      max_distinct <= 1


    consistency_rows[[
      length(
        consistency_rows
      ) + 1
    ]] <-
      data.frame(

        covariate =
          covariate,

        available =
          TRUE,

        subject_invariant =
          invariant,

        max_distinct_values_per_subject =
          max_distinct,

        status =
          if (invariant) {
            "INCLUDED"
          } else {
            "TIME-VARYING_REVIEW"
          },

        stringsAsFactors = FALSE
      )


    if (invariant) {

      subject_data[[covariate]] <-
        vapply(
          values_by_id,
          function(x) {

            if (!length(x)) {
              return(NA_character_)
            }

            as.character(
              x[1]
            )
          },
          character(1)
        )

    } else {

      time_varying <-
        c(
          time_varying,
          covariate
        )
    }
  }


  if (length(missing)) {

    for (covariate in missing) {

      consistency_rows[[
        length(
          consistency_rows
        ) + 1
      ]] <-
        data.frame(
          covariate =
            covariate,
          available =
            FALSE,
          subject_invariant =
            NA,
          max_distinct_values_per_subject =
            NA_integer_,
          status =
            "MISSING",
          stringsAsFactors = FALSE
        )
    }
  }


  consistency <-
    do.call(
      rbind,
      consistency_rows
    )


  included <-
    consistency$covariate[
      consistency$status ==
      "INCLUDED"
    ]


  list(
    data =
      subject_data,
    consistency =
      consistency,
    included =
      included,
    excluded_time_varying =
      unique(
        time_varying
      ),
    missing =
      missing
  )
}


# ------------------------------------------------------------
# ETA figures
# ------------------------------------------------------------

.cp5_eta_figures <- function(
    eta_data,
    targets,
    figures_dir) {

  paths <- character()


  for (target in targets) {

    path <- file.path(
      figures_dir,
      paste0(
        "stage05_",
        tolower(target),
        "_distribution.png"
      )
    )


    grDevices::png(
      path,
      width = 950,
      height = 700,
      res = 130
    )


    graphics::hist(
      eta_data[[target]],
      breaks = "FD",
      main =
        paste(
          target,
          "Distribution"
        ),
      xlab =
        target
    )


    graphics::abline(
      v = 0,
      lty = 2
    )


    grDevices::dev.off()


    paths <- c(
      paths,
      path
    )
  }


  if (length(targets) >= 2) {

    path <- file.path(
      figures_dir,
      "stage05_eta_pair_plot.png"
    )


    grDevices::png(
      path,
      width = 900,
      height = 800,
      res = 130
    )


    graphics::plot(
      eta_data[[targets[1]]],
      eta_data[[targets[2]]],
      xlab =
        targets[1],
      ylab =
        targets[2],
      main =
        "Subject-Level ETA Relationship"
    )


    graphics::abline(
      h = 0,
      v = 0,
      lty = 3
    )


    grDevices::dev.off()


    paths <- c(
      paths,
      path
    )
  }


  paths
}


# ============================================================
# Main Stage 05 runner
# ============================================================

.cp_run_stage05 <- function(
    app_root,
    project_name,
    dataset_name,
    shrinkage_caution = 20,
    shrinkage_review = 30) {

  if (
    !is.numeric(shrinkage_caution) ||
    !is.numeric(shrinkage_review) ||
    shrinkage_caution < 0 ||
    shrinkage_review <=
      shrinkage_caution
  ) {

    stop(
      paste(
        "Shrinkage thresholds must satisfy",
        "0 <= caution < review."
      )
    )
  }


  stage02 <-
    .cp5_stage02_input(
      app_root,
      project_name
    )


  stage04 <-
    .cp5_stage04_status(
      app_root,
      project_name
    )


  eta <-
    .cp5_extract_subject_etas(
      stage02$fit
    )


  targets <-
    setdiff(
      names(
        eta$data
      ),
      "ID"
    )


  eta_summary <-
    .cp5_eta_summary(
      eta$data,
      targets
    )


  shrinkage <-
    .cp5_shrinkage(
      stage02$fit,
      eta$data,
      targets,
      caution_threshold =
        shrinkage_caution,
      review_threshold =
        shrinkage_review
    )


  eta_cor <-
    stats::cor(
      eta$data[
        ,
        targets,
        drop = FALSE
      ],
      use = "pairwise.complete.obs"
    )


  eta_cor_table <-
    data.frame(
      ETA =
        rownames(
          eta_cor
        ),
      eta_cor,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )


  model_source <-
    .cp5_stage02_model_input(
      app_root,
      project_name
    )


  if (is.null(model_source)) {

    stop(
      paste(
        "No complete Stage 02 modeling dataset was found.",
        "Complete Stage 02 before running ETA / Shrinkage."
      )
    )
  }


  covariate_data <-
    .cp5_read_csv(
      model_source$path
    )


  project_cfg <-
    .cp5_project_config(
      app_root,
      project_name
    )


  covariate_spec <-
    .cp5_candidate_covariates(
      project_cfg$config
    )


  id_column <-
    .cp5_find_id_column(
      project_cfg$config,
      names(
        covariate_data
      )
    )


  subject_covariates <-
    .cp5_subject_covariates(
      covariate_data,
      id_column,
      covariate_spec$candidates
    )


  ai_data <- merge(
    eta$data,
    subject_covariates$data,
    by = "ID",
    all.x = TRUE,
    sort = TRUE
  )


  if (
    nrow(ai_data) !=
    nrow(
      eta$data
    )
  ) {

    stop(
      "Subject-level ETA/covariate merge changed the subject count."
    )
  }


  eta_complete <-
    all(
      vapply(
        targets,
        function(x) {
          all(
            is.finite(
              ai_data[[x]]
            )
          )
        },
        logical(1)
      )
    )


  unique_subjects <-
    !anyDuplicated(
      ai_data$ID
    )


  shrink_classes <-
    as.character(
      shrinkage$classification
    )


  shrinkage_status <-
    if (
      any(
        shrink_classes ==
        "REVIEW"
      )
    ) {

      "REVIEW"

    } else if (
      any(
        shrink_classes ==
        "CAUTION"
      )
    ) {

      "READY WITH CAUTION"

    } else {

      "READY"
    }


  covariate_status <-
    if (
      length(
        subject_covariates$
          excluded_time_varying
      )
    ) {

      "REVIEW"

    } else if (
      !length(
        subject_covariates$
          included
      )
    ) {

      "REVIEW"

    } else {

      "READY"
    }


  overall_status <-
    if (
      !isTRUE(
        stage04$pass
      ) ||
      !unique_subjects ||
      !eta_complete ||
      identical(
        shrinkage_status,
        "REVIEW"
      ) ||
      identical(
        covariate_status,
        "REVIEW"
      )
    ) {

      "REVIEW"

    } else if (
      identical(
        shrinkage_status,
        "READY WITH CAUTION"
      )
    ) {

      "READY WITH CAUTION"

    } else {

      "READY FOR AI"
    }


  ai_pass <-
    overall_status %in%
    c(
      "READY FOR AI",
      "READY WITH CAUTION"
    )


  readiness <-
    data.frame(

      check = c(
        "Stage 04 model diagnostics",
        "One ETA row per subject",
        "Finite ETA targets",
        "ETA shrinkage",
        "Subject-level candidate covariates",
        "Overall AI handoff"
      ),

      value = c(
        stage04$status,
        nrow(
          eta$data
        ),
        length(
          targets
        ),
        shrinkage_status,
        length(
          subject_covariates$
            included
        ),
        overall_status
      ),

      status = c(
        if (
          stage04$pass
        ) {
          "PASS"
        } else {
          "REVIEW"
        },

        if (
          unique_subjects
        ) {
          "PASS"
        } else {
          "REVIEW"
        },

        if (
          eta_complete
        ) {
          "PASS"
        } else {
          "REVIEW"
        },

        if (
          identical(
            shrinkage_status,
            "REVIEW"
          )
        ) {
          "REVIEW"
        } else {
          "PASS"
        },

        covariate_status,

        if (ai_pass) {
          "PASS"
        } else {
          "REVIEW"
        }
      ),

      stringsAsFactors = FALSE
    )


  stamp <-
    format(
      Sys.time(),
      "%Y%m%d_%H%M%S"
    )


  output_dir <- file.path(
    app_root,
    "projects",
    .cp_slug(project_name),
    "classical_poppk",
    "05_ETA_Shrinkage",
    paste0(
      "run_",
      stamp
    )
  )


  tables_dir <-
    file.path(
      output_dir,
      "Tables"
    )


  figures_dir <-
    file.path(
      output_dir,
      "Figures"
    )


  exports_dir <-
    file.path(
      output_dir,
      "Exports"
    )


  models_dir <-
    file.path(
      output_dir,
      "Models"
    )


  for (
    d in c(
      tables_dir,
      figures_dir,
      exports_dir,
      models_dir
    )
  ) {

    dir.create(
      d,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }


  utils::write.csv(
    eta$data,
    file.path(
      exports_dir,
      "stage05_subject_eta_estimates.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    ai_data,
    file.path(
      exports_dir,
      "stage05_subject_level_ai_dataset.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    eta$source_columns,
    file.path(
      tables_dir,
      "stage05_eta_source_columns.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    eta_summary,
    file.path(
      tables_dir,
      "stage05_eta_summary.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    shrinkage,
    file.path(
      tables_dir,
      "stage05_eta_shrinkage.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    eta_cor_table,
    file.path(
      tables_dir,
      "stage05_eta_correlation.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    subject_covariates$consistency,
    file.path(
      tables_dir,
      "stage05_covariate_subject_consistency.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    readiness,
    file.path(
      tables_dir,
      "stage05_ai_readiness.csv"
    ),
    row.names = FALSE
  )


  figure_paths <-
    .cp5_eta_figures(
      eta$data,
      targets,
      figures_dir
    )


  selected_candidate <-
    if (
      nrow(
        stage02$selected_model
      ) &&
      "candidate_id" %in%
      names(
        stage02$selected_model
      )
    ) {

      as.character(
        stage02$
          selected_model$
          candidate_id[1]
      )

    } else {

      NA_character_
    }


  spec <- list(

    stage =
      "05 ETA / Shrinkage",

    project =
      project_name,

    dataset =
      dataset_name,

    stage02_run =
      stage02$run_dir,

    selected_stage02_fit =
      stage02$fit_path,

    selected_candidate =
      selected_candidate,

    stage04_run =
      stage04$run_dir,

    stage04_status =
      stage04$status,

    eta_targets =
      as.list(
        targets
      ),

    eta_source_columns =
      as.list(
        stats::setNames(
          eta$source_columns$
            source_column,
          eta$source_columns$
            target
        )
      ),

    shrinkage_method =
      paste(
        "SD shrinkage (%) =",
        "100 * (1 - SD(EBE) / sqrt(omega variance))"
      ),

    shrinkage_project_rules =
      list(
        low =
          paste0(
            "< ",
            shrinkage_caution,
            "%"
          ),

        caution =
          paste0(
            shrinkage_caution,
            "-",
            shrinkage_review,
            "%"
          ),

        review =
          paste0(
            "> ",
            shrinkage_review,
            "%"
          )
      ),

    stage02_model_input_file =
      model_source$path,

    stage02_model_input_run =
      model_source$dir,

    subject_covariate_source =
      "Stage 02 standardized modeling dataset",

    project_config =
      project_cfg$path,

    included_covariates =
      as.list(
        subject_covariates$
          included
      ),

    time_varying_covariates_excluded =
      as.list(
        subject_covariates$
          excluded_time_varying
      ),

    missing_candidate_covariates =
      as.list(
        subject_covariates$
          missing
      ),

    ai_handoff_file =
      file.path(
        exports_dir,
        "stage05_subject_level_ai_dataset.csv"
      ),

    overall_status =
      overall_status
  )


  yaml::write_yaml(
    spec,
    file.path(
      models_dir,
      "stage05_eta_handoff_spec.yml"
    )
  )


  readme <- c(

    "# Stage 05 — ETA / Shrinkage",

    "",

    paste0(
      "**Project:** ",
      project_name
    ),

    paste0(
      "**Dataset:** ",
      dataset_name
    ),

    paste0(
      "**Selected Stage 02 model:** ",
      selected_candidate
    ),

    "",

    "## Purpose",

    "",

    paste(
      "This stage extracts subject-level empirical Bayes",
      "ETA estimates from the selected Stage 02 nlmixr2 fit,",
      "assesses ETA shrinkage, and constructs the subject-level",
      "dataset used for AI covariate discovery."
    ),

    "",

    "## ETA targets",

    "",

    paste(
      targets,
      collapse = ", "
    ),

    "",

    "## Shrinkage",

    "",

    paste0(
      "Project caution threshold: ",
      shrinkage_caution,
      "%"
    ),

    paste0(
      "Project review threshold: ",
      shrinkage_review,
      "%"
    ),

    "",

    "## AI Handoff",

    "",

    paste0(
      "Overall status: ",
      overall_status
    ),

    paste0(
      "AI dataset: Exports/",
      "stage05_subject_level_ai_dataset.csv"
    )
  )


  writeLines(
    readme,
    file.path(
      output_dir,
      "README.md"
    )
  )


  manifest_files <- list.files(
    output_dir,
    recursive = TRUE,
    full.names = TRUE
  )


  manifest_files <-
    manifest_files[
      !file.info(
        manifest_files
      )$isdir
    ]


  manifest <-
    data.frame(
      artifact =
        basename(
          manifest_files
        ),
      path =
        manifest_files,
      stringsAsFactors = FALSE
    )


  utils::write.csv(
    manifest,
    file.path(
      output_dir,
      "output_manifest.csv"
    ),
    row.names = FALSE
  )


  list(

    selected_candidate =
      selected_candidate,

    selected_fit_path =
      stage02$fit_path,

    stage04 =
      stage04,

    eta =
      eta$data,

    eta_summary =
      eta_summary,

    shrinkage =
      shrinkage,

    eta_correlation =
      eta_cor_table,

    covariate_consistency =
      subject_covariates$
        consistency,

    ai_dataset =
      ai_data,

    readiness =
      readiness,

    overall_status =
      overall_status,

    ai_pass =
      ai_pass,

    figure_paths =
      figure_paths,

    output_dir =
      output_dir,

    ai_dataset_path =
      file.path(
        exports_dir,
        "stage05_subject_level_ai_dataset.csv"
      )
  )
}
