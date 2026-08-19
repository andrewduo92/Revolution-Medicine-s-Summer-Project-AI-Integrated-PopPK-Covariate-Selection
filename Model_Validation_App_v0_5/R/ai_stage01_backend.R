# ============================================================
# AI Integration - Stage AI01
# Subject-Level ETA + Covariate Dataset
#
# Scientific boundary:
#   - ETAs come from the latest Classical Stage 08 export.
#   - Covariates come from the Stage 08 selected-model input
#     from the SAME Stage 08 run.
#   - Only project-configured covariates are retained.
#   - Longitudinal PopPK event rows are never used directly
#     by the ML algorithms.
#
# Output:
#   projects/<project>/ai_integration/01_AI_Dataset/run_TIMESTAMP/
# ============================================================


.ai1_slug <- function(x) {

  x <- trimws(as.character(x))

  x <- gsub(
    "[^A-Za-z0-9_-]+",
    "_",
    x
  )

  x <- gsub(
    "_+",
    "_",
    x
  )

  x <- gsub(
    "^_|_$",
    "",
    x
  )

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.ai1_read_csv <- function(path) {

  if (
    is.null(path) ||
    !length(path) ||
    !file.exists(path)
  ) {
    stop(
      "Required AI01 CSV does not exist: ",
      path
    )
  }

  utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}


.ai1_require_classical_helpers <- function(app_root) {

  if (
    !exists(
      ".cp_slug",
      mode = "function",
      inherits = TRUE
    )
  ) {

    source(
      file.path(
        app_root,
        "R",
        "classical_poppk.R"
      ),
      local = .GlobalEnv
    )
  }


  if (
    !exists(
      ".cp7_project_config",
      mode = "function",
      inherits = TRUE
    ) ||
    !exists(
      ".cp7_configured_covariates",
      mode = "function",
      inherits = TRUE
    )
  ) {

    source(
      file.path(
        app_root,
        "R",
        "classical_stage07_backend.R"
      ),
      local = .GlobalEnv
    )
  }


  if (
    !exists(
      ".cp7_project_config",
      mode = "function",
      inherits = TRUE
    ) ||
    !exists(
      ".cp7_configured_covariates",
      mode = "function",
      inherits = TRUE
    )
  ) {

    stop(
      paste(
        "AI01 could not load the established",
        "project-covariate helpers."
      )
    )
  }


  invisible(TRUE)
}


.ai1_latest_stage08_run <- function(
    app_root,
    project_name) {

  stage_root <-
    file.path(
      app_root,
      "projects",
      .ai1_slug(
        project_name
      ),
      "classical_poppk",
      "08_Qualification_ETA_Export"
    )


  if (!dir.exists(stage_root)) {

    stop(
      paste(
        "Classical Stage 08 directory was not found:",
        stage_root
      )
    )
  }


  runs <-
    list.dirs(
      stage_root,
      full.names = TRUE,
      recursive = FALSE
    )


  runs <-
    runs[
      grepl(
        "^run_[0-9]{8}_[0-9]{6}$",
        basename(runs)
      )
    ]


  if (!length(runs)) {

    stop(
      paste(
        "No saved Stage 08 run was found under:",
        stage_root
      )
    )
  }


  runs <-
    sort(
      runs,
      decreasing = TRUE
    )


  required <- c(
    file.path(
      "Exports",
      "stage08_subject_eta_export.csv"
    ),
    file.path(
      "Data",
      "stage08_selected_model_input.csv"
    )
  )


  valid <-
    vapply(
      runs,
      function(run_dir) {

        all(
          file.exists(
            file.path(
              run_dir,
              required
            )
          )
        )
      },
      logical(1)
    )


  runs <-
    runs[
      valid
    ]


  if (!length(runs)) {

    stop(
      paste(
        "No Stage 08 run contains both the",
        "subject ETA export and selected-model input."
      )
    )
  }


  runs[1]
}


.ai1_stage08_inputs <- function(
    app_root,
    project_name) {

  run_dir <-
    .ai1_latest_stage08_run(
      app_root,
      project_name
    )


  list(

    run_dir =
      run_dir,

    eta_path =
      file.path(
        run_dir,
        "Exports",
        "stage08_subject_eta_export.csv"
      ),

    data_path =
      file.path(
        run_dir,
        "Data",
        "stage08_selected_model_input.csv"
      ),

    eta_qc_path =
      file.path(
        run_dir,
        "Tables",
        "stage08_eta_export_qc.csv"
      ),

    qualification_path =
      file.path(
        run_dir,
        "Tables",
        "stage08_qualification_decision.csv"
      )
  )
}


.ai1_unique_run_dir <- function(root) {

  dir.create(
    root,
    recursive = TRUE,
    showWarnings = FALSE
  )


  stamp <-
    format(
      Sys.time(),
      "%Y%m%d_%H%M%S"
    )


  candidate <-
    file.path(
      root,
      paste0(
        "run_",
        stamp
      )
    )


  if (!dir.exists(candidate)) {

    dir.create(
      candidate,
      recursive = TRUE,
      showWarnings = FALSE
    )

    return(candidate)
  }


  i <- 1L


  repeat {

    candidate <-
      file.path(
        root,
        paste0(
          "run_",
          stamp,
          "_",
          sprintf(
            "%02d",
            i
          )
        )
      )


    if (!dir.exists(candidate)) {

      dir.create(
        candidate,
        recursive = TRUE,
        showWarnings = FALSE
      )

      return(candidate)
    }


    i <- i + 1L
  }
}


.ai1_standardize_id <- function(x) {

  if (is.factor(x)) {
    x <- as.character(x)
  }


  if (is.numeric(x)) {

    if (
      all(
        is.finite(x)
      ) &&
      all(
        abs(
          x - round(x)
        ) < 1e-10
      )
    ) {

      return(
        as.character(
          as.integer(
            round(x)
          )
        )
      )
    }
  }


  trimws(
    as.character(
      x
    )
  )
}


.ai1_subject_covariates <- function(
    longitudinal_data,
    covariates) {

  if (!"ID" %in% names(longitudinal_data)) {
    stop(
      "Stage 08 selected-model input does not contain ID."
    )
  }


  missing_columns <-
    setdiff(
      covariates,
      names(
        longitudinal_data
      )
    )


  if (length(missing_columns)) {

    stop(
      paste0(
        "Configured covariate(s) missing from Stage 08 data: ",
        paste(
          missing_columns,
          collapse = ", "
        )
      )
    )
  }


  dat <-
    longitudinal_data[
      ,
      c(
        "ID",
        covariates
      ),
      drop = FALSE
    ]


  dat$ID <-
    .ai1_standardize_id(
      dat$ID
    )


  ids <-
    unique(
      dat$ID
    )


  subject_rows <-
    vector(
      "list",
      length(
        ids
      )
    )


  invariance_rows <-
    vector(
      "list",
      length(
        ids
      ) *
      length(
        covariates
      )
    )


  invariance_index <- 1L


  for (
    i in
    seq_along(
      ids
    )
  ) {

    id <-
      ids[i]


    x <-
      dat[
        dat$ID == id,
        ,
        drop = FALSE
      ]


    subject_row <-
      data.frame(
        ID = id,
        stringsAsFactors = FALSE
      )


    for (
      covariate in
      covariates
    ) {

      values <-
        x[[covariate]]


      non_missing <-
        values[
          !is.na(values) &
          trimws(
            as.character(values)
          ) != ""
        ]


      unique_values <-
        unique(
          non_missing
        )


      invariant <-
        length(
          unique_values
        ) <=
        1L


      invariance_rows[[invariance_index]] <-
        data.frame(

          ID =
            id,

          covariate =
            covariate,

          n_longitudinal_rows =
            nrow(x),

          n_nonmissing =
            length(
              non_missing
            ),

          n_unique_nonmissing =
            length(
              unique_values
            ),

          invariant =
            invariant,

          stringsAsFactors =
            FALSE
        )


      invariance_index <-
        invariance_index +
        1L


      if (!invariant) {

        stop(
          paste(
            "AI01 detected a non-time-invariant configured covariate:",
            covariate,
            "for subject",
            id
          )
        )
      }


      if (!length(unique_values)) {

        subject_row[[covariate]] <-
          NA

      } else {

        subject_row[[covariate]] <-
          unique_values[1]
      }
    }


    subject_rows[[i]] <-
      subject_row
  }


  subject_data <-
    do.call(
      rbind,
      subject_rows
    )


  rownames(
    subject_data
  ) <-
    NULL


  invariance <-
    do.call(
      rbind,
      invariance_rows[
        seq_len(
          invariance_index -
          1L
        )
      ]
    )


  rownames(
    invariance
  ) <-
    NULL


  list(
    subject_data =
      subject_data,
    invariance =
      invariance
  )
}


.ai1_covariate_dictionary <- function(
    data,
    covariates) {

  rows <-
    lapply(
      covariates,
      function(variable) {

        x <-
          data[[variable]]


        numeric_x <-
          suppressWarnings(
            as.numeric(
              x
            )
          )


        numeric_like <-
          sum(
            !is.na(x)
          ) ==
          sum(
            is.finite(
              numeric_x
            )
          )


        non_missing <-
          x[
            !is.na(x) &
            trimws(
              as.character(x)
            ) != ""
          ]


        data.frame(

          variable =
            variable,

          storage_class =
            class(x)[1],

          ai_type =
            if (numeric_like) {
              "numeric"
            } else {
              "categorical"
            },

          n =
            length(x),

          n_missing =
            sum(
              is.na(x) |
              trimws(
                as.character(x)
              ) ==
              ""
            ),

          missing_percent =
            100 *
            mean(
              is.na(x) |
              trimws(
                as.character(x)
              ) ==
              ""
            ),

          n_unique_nonmissing =
            length(
              unique(
                non_missing
              )
            ),

          minimum =
            if (
              numeric_like &&
              any(
                is.finite(
                  numeric_x
                )
              )
            ) {
              min(
                numeric_x[
                  is.finite(
                    numeric_x
                  )
                ]
              )
            } else {
              NA_real_
            },

          maximum =
            if (
              numeric_like &&
              any(
                is.finite(
                  numeric_x
                )
              )
            ) {
              max(
                numeric_x[
                  is.finite(
                    numeric_x
                  )
                ]
              )
            } else {
              NA_real_
            },

          stringsAsFactors =
            FALSE
        )
      }
    )


  out <-
    do.call(
      rbind,
      rows
    )


  rownames(out) <- NULL

  out
}


.ai1_eta_summary <- function(
    data,
    eta_columns) {

  rows <-
    lapply(
      eta_columns,
      function(variable) {

        x <-
          suppressWarnings(
            as.numeric(
              data[[variable]]
            )
          )


        data.frame(

          ETA =
            variable,

          n =
            length(x),

          n_finite =
            sum(
              is.finite(x)
            ),

          mean =
            mean(
              x[
                is.finite(x)
              ]
            ),

          sd =
            stats::sd(
              x[
                is.finite(x)
              ]
            ),

          min =
            min(
              x[
                is.finite(x)
              ]
            ),

          median =
            stats::median(
              x[
                is.finite(x)
              ]
            ),

          max =
            max(
              x[
                is.finite(x)
              ]
            ),

          stringsAsFactors =
            FALSE
        )
      }
    )


  out <-
    do.call(
      rbind,
      rows
    )


  rownames(out) <- NULL

  out
}


.ai1_manifest <- function(output_dir) {

  files <-
    list.files(
      output_dir,
      recursive = TRUE,
      full.names = TRUE,
      all.files = FALSE
    )


  files <-
    files[
      file.info(files)$isdir %in% FALSE
    ]


  files <-
    files[
      basename(files) !=
      "output_manifest.csv"
    ]


  if (!length(files)) {

    return(
      data.frame(
        relative_path = character(0),
        bytes = numeric(0),
        md5 = character(0),
        stringsAsFactors = FALSE
      )
    )
  }


  data.frame(

    relative_path =
      substring(
        files,
        nchar(output_dir) + 2L
      ),

    bytes =
      as.numeric(
        file.info(files)$size
      ),

    md5 =
      unname(
        tools::md5sum(
          files
        )
      ),

    stringsAsFactors =
      FALSE
  )
}


.ai1_run <- function(
    app_root,
    project_name) {

  .ai1_require_classical_helpers(
    app_root
  )


  input <-
    .ai1_stage08_inputs(
      app_root,
      project_name
    )


  eta <-
    .ai1_read_csv(
      input$eta_path
    )


  longitudinal <-
    .ai1_read_csv(
      input$data_path
    )


  if (!"ID" %in% names(eta)) {

    stop(
      "Stage 08 ETA export does not contain ID."
    )
  }


  eta_columns <-
    grep(
      "^ETA_",
      names(eta),
      value = TRUE
    )


  if (!length(eta_columns)) {

    stop(
      "Stage 08 ETA export does not contain ETA columns."
    )
  }


  eta$ID <-
    .ai1_standardize_id(
      eta$ID
    )


  if (
    any(
      is.na(eta$ID) |
      !nzchar(eta$ID)
    )
  ) {

    stop(
      "AI01 found missing subject IDs in the Stage 08 ETA export."
    )
  }


  if (
    anyDuplicated(
      eta$ID
    )
  ) {

    stop(
      "AI01 requires exactly one ETA row per subject."
    )
  }


  for (
    eta_name in
    eta_columns
  ) {

    eta[[eta_name]] <-
      suppressWarnings(
        as.numeric(
          eta[[eta_name]]
        )
      )


    if (
      any(
        !is.finite(
          eta[[eta_name]]
        )
      )
    ) {

      stop(
        paste(
          "AI01 found non-finite values in",
          eta_name
        )
      )
    }
  }


  project_config <-
    .cp7_project_config(
      app_root,
      project_name
    )


  covariate_config <-
    .cp7_configured_covariates(
      project_config$config
    )


  covariates <-
    covariate_config$all


  covariates <-
    unique(
      trimws(
        as.character(
          covariates
        )
      )
    )


  covariates <-
    covariates[
      nzchar(
        covariates
      )
    ]


  if (!length(covariates)) {

    stop(
      "No project-configured covariates were found for AI01."
    )
  }


  covariate_result <-
    .ai1_subject_covariates(
      longitudinal,
      covariates
    )


  subject_covariates <-
    covariate_result$subject_data


  eta_ids <-
    sort(
      unique(
        eta$ID
      )
    )


  covariate_ids <-
    sort(
      unique(
        subject_covariates$ID
      )
    )


  ids_match <-
    identical(
      eta_ids,
      covariate_ids
    )


  if (!ids_match) {

    missing_from_covariates <-
      setdiff(
        eta_ids,
        covariate_ids
      )


    missing_from_eta <-
      setdiff(
        covariate_ids,
        eta_ids
      )


    stop(
      paste0(
        "AI01 ETA/covariate subject IDs do not match. ",
        "Missing from covariates: ",
        if (length(missing_from_covariates)) {
          paste(
            missing_from_covariates,
            collapse = ", "
          )
        } else {
          "none"
        },
        "; missing from ETA export: ",
        if (length(missing_from_eta)) {
          paste(
            missing_from_eta,
            collapse = ", "
          )
        } else {
          "none"
        }
      )
    )
  }


  ai_data <-
    merge(
      eta[
        ,
        c(
          "ID",
          eta_columns
        ),
        drop = FALSE
      ],
      subject_covariates,
      by = "ID",
      all = FALSE,
      sort = FALSE
    )


  ai_data <-
    ai_data[
      match(
        eta$ID,
        ai_data$ID
      ),
      ,
      drop = FALSE
    ]


  rownames(ai_data) <- NULL


  covariate_dictionary <-
    .ai1_covariate_dictionary(
      ai_data,
      covariates
    )


  eta_summary <-
    .ai1_eta_summary(
      ai_data,
      eta_columns
    )


  covariate_missing_n <-
    sum(
      covariate_dictionary$n_missing
    )


  status <-
    if (
      nrow(ai_data) !=
      nrow(eta)
    ) {

      "FAIL"

    } else if (
      covariate_missing_n >
      0L
    ) {

      "REVIEW"

    } else {

      "READY FOR AI"
    }


  stage08_eta_qc <-
    if (
      file.exists(
        input$eta_qc_path
      )
    ) {
      .ai1_read_csv(
        input$eta_qc_path
      )
    } else {
      NULL
    }


  stage08_qualification <-
    if (
      file.exists(
        input$qualification_path
      )
    ) {
      .ai1_read_csv(
        input$qualification_path
      )
    } else {
      NULL
    }


  output_root <-
    file.path(
      app_root,
      "projects",
      .ai1_slug(
        project_name
      ),
      "ai_integration",
      "01_AI_Dataset"
    )


  output_dir <-
    .ai1_unique_run_dir(
      output_root
    )


  data_dir <-
    file.path(
      output_dir,
      "Data"
    )


  tables_dir <-
    file.path(
      output_dir,
      "Tables"
    )


  dir.create(
    data_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  dir.create(
    tables_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )


  ai_data_path <-
    file.path(
      data_dir,
      "ai01_subject_eta_covariates.csv"
    )


  utils::write.csv(
    ai_data,
    ai_data_path,
    row.names = FALSE
  )


  dataset_qc <-
    data.frame(

      metric = c(
        "AI01 status",
        "Stage 08 source run",
        "Subject rows",
        "Unique subjects",
        "ETA targets",
        "Configured covariates",
        "ETA/covariate IDs match",
        "Duplicate subject IDs",
        "Non-finite ETA values",
        "Missing configured covariate cells"
      ),

      value = c(
        status,
        basename(
          input$run_dir
        ),
        nrow(
          ai_data
        ),
        length(
          unique(
            ai_data$ID
          )
        ),
        length(
          eta_columns
        ),
        length(
          covariates
        ),
        ids_match,
        anyDuplicated(
          ai_data$ID
        ),
        sum(
          !is.finite(
            as.matrix(
              ai_data[
                ,
                eta_columns,
                drop = FALSE
              ]
            )
          )
        ),
        covariate_missing_n
      ),

      stringsAsFactors =
        FALSE
    )


  utils::write.csv(
    dataset_qc,
    file.path(
      tables_dir,
      "ai01_dataset_qc.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    covariate_dictionary,
    file.path(
      tables_dir,
      "ai01_covariate_dictionary.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    covariate_result$invariance,
    file.path(
      tables_dir,
      "ai01_subject_invariance_qc.csv"
    ),
    row.names = FALSE
  )


  utils::write.csv(
    eta_summary,
    file.path(
      tables_dir,
      "ai01_eta_summary.csv"
    ),
    row.names = FALSE
  )


  lineage <-
    data.frame(

      item = c(
        "Project",
        "AI01 status",
        "Stage 08 run",
        "Stage 08 ETA export",
        "Stage 08 selected-model input",
        "Stage 08 ETA export MD5",
        "Stage 08 selected-model input MD5",
        "ETA columns",
        "Configured covariates"
      ),

      value = c(
        project_name,
        status,
        input$run_dir,
        input$eta_path,
        input$data_path,
        unname(
          tools::md5sum(
            input$eta_path
          )
        ),
        unname(
          tools::md5sum(
            input$data_path
          )
        ),
        paste(
          eta_columns,
          collapse = ", "
        ),
        paste(
          covariates,
          collapse = ", "
        )
      ),

      stringsAsFactors =
        FALSE
    )


  utils::write.csv(
    lineage,
    file.path(
      tables_dir,
      "ai01_lineage.csv"
    ),
    row.names = FALSE
  )


  if (!is.null(stage08_eta_qc)) {

    utils::write.csv(
      stage08_eta_qc,
      file.path(
        tables_dir,
        "source_stage08_eta_export_qc.csv"
      ),
      row.names = FALSE
    )
  }


  if (!is.null(stage08_qualification)) {

    utils::write.csv(
      stage08_qualification,
      file.path(
        tables_dir,
        "source_stage08_qualification_decision.csv"
      ),
      row.names = FALSE
    )
  }


  readme <-
    c(
      "AI Integration - AI01 Subject-Level Dataset",
      "=============================================",
      "",
      paste0(
        "Project: ",
        project_name
      ),
      paste0(
        "Status: ",
        status
      ),
      paste0(
        "Source Stage 08 run: ",
        basename(
          input$run_dir
        )
      ),
      "",
      "Scientific boundary:",
      "- ETAs come from the saved Stage 08 subject ETA export.",
      "- Covariates come from the Stage 08 selected-model input from the same run.",
      "- Only project-configured covariates are included.",
      "- Longitudinal PopPK event rows are collapsed to one subject row before AI/ML use.",
      "- Subject-level covariates must be time-invariant.",
      "- ML methods do not consume longitudinal PopPK event records directly.",
      "",
      paste0(
        "Subjects: ",
        nrow(
          ai_data
        )
      ),
      paste0(
        "ETA targets: ",
        paste(
          eta_columns,
          collapse = ", "
        )
      ),
      paste0(
        "Candidate covariates: ",
        paste(
          covariates,
          collapse = ", "
        )
      ),
      "",
      "AI01 READY FOR AI means:",
      "- exactly one row per subject",
      "- ETA values are finite",
      "- ETA and covariate subject IDs match",
      "- configured covariates are time-invariant",
      "- no missing configured covariate cells",
      "",
      "AI01 does not perform covariate selection."
    )


  writeLines(
    readme,
    file.path(
      output_dir,
      "README.txt"
    )
  )


  manifest <-
    .ai1_manifest(
      output_dir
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

    status =
      status,

    output_dir =
      output_dir,

    data =
      ai_data,

    dataset_qc =
      dataset_qc,

    covariate_dictionary =
      covariate_dictionary,

    eta_summary =
      eta_summary,

    invariance =
      covariate_result$invariance,

    lineage =
      lineage,

    eta_columns =
      eta_columns,

    covariates =
      covariates,

    source_stage08_run =
      input$run_dir,

    data_path =
      ai_data_path
  )
}
