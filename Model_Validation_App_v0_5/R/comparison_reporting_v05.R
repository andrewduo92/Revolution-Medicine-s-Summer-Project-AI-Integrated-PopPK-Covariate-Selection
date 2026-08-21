# ============================================================
# Comparison / Reporting v0.5
#
# READ-ONLY reporting workspace.
#
# Modeling belongs in:
#   Tab 2 - Classical PopPK
#   Tab 3 - AI Integration
#
# This module performs no nlmixr2 fitting, SCM fitting,
# simulation, covariate selection, or qualification.
# ============================================================


.cr5_slug <- function(x) {

  x <- trimws(as.character(x)[1])
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)

  if (!nzchar(x)) {
    x <- "project"
  }

  x
}


.cr5_project_root <- function(
    app_root,
    project_name) {

  file.path(
    app_root,
    "projects",
    .cr5_slug(project_name)
  )
}


.cr5_run_dirs <- function(root) {

  if (!dir.exists(root)) {
    return(character())
  }

  x <- list.dirs(
    root,
    recursive = FALSE,
    full.names = TRUE
  )

  x <- x[
    grepl(
      "^run_",
      basename(x)
    )
  ]

  sort(
    x,
    decreasing = TRUE
  )
}


.cr5_latest_run <- function(root) {

  x <- .cr5_run_dirs(root)

  if (!length(x)) {
    return(NULL)
  }

  x[1]
}


.cr5_read_csv <- function(path) {

  if (
    is.null(path) ||
    !file.exists(path)
  ) {
    return(NULL)
  }

  tryCatch(
    utils::read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    error = function(e) NULL
  )
}


.cr5_find_csv <- function(
    root,
    patterns) {

  if (
    is.null(root) ||
    !dir.exists(root)
  ) {
    return("")
  }

  files <- list.files(
    root,
    recursive = TRUE,
    full.names = TRUE,
    pattern = "\\.csv$"
  )

  if (!length(files)) {
    return("")
  }

  for (pattern in patterns) {

    hit <- files[
      grepl(
        pattern,
        basename(files),
        ignore.case = TRUE
      )
    ]

    if (length(hit)) {
      return(hit[1])
    }
  }

  ""
}


.cr5_latest_stage08 <- function(
    app_root,
    project_name) {

  root <- file.path(
    .cr5_project_root(
      app_root,
      project_name
    ),
    "classical_poppk",
    "08_Qualification_ETA_Export"
  )

  .cr5_latest_run(root)
}


.cr5_latest_scm <- function(
    app_root,
    project_name) {

  root <- file.path(
    .cr5_project_root(
      app_root,
      project_name
    ),
    "comparison_reporting",
    "01_SCM_Informed"
  )

  .cr5_latest_run(root)
}


.cr5_latest_ai_reporting <- function(
    app_root,
    project_name) {

  root <- file.path(
    .cr5_project_root(
      app_root,
      project_name
    ),
    "comparison_reporting",
    "02_AI_Informed"
  )

  .cr5_latest_run(root)
}


.cr5_latest_ai09_direct <- function(
    app_root,
    project_name) {

  root <- file.path(
    .cr5_project_root(
      app_root,
      project_name
    ),
    "ai_integration",
    "09_Final_Comparison"
  )

  .cr5_latest_run(root)
}


.cr5_reporting_ai_root <- function(
    app_root,
    project_name) {

  # Prefer the explicit reporting snapshot created from AI09.
  x <- .cr5_latest_ai_reporting(
    app_root,
    project_name
  )

  if (!is.null(x)) {
    return(x)
  }

  # Direct AI09 fallback is read-only and is clearly shown
  # as not-yet-exported in the status panel.
  .cr5_latest_ai09_direct(
    app_root,
    project_name
  )
}


.cr5_table_by_pattern <- function(
    root,
    patterns) {

  path <- .cr5_find_csv(
    root,
    patterns
  )

  if (!nzchar(path)) {
    return(NULL)
  }

  .cr5_read_csv(path)
}


.cr5_files <- function(
    root,
    type = c(
      "table",
      "figure"
    )) {

  type <- match.arg(type)

  if (
    is.null(root) ||
    !dir.exists(root)
  ) {
    return(character())
  }

  pattern <-
    if (
      identical(
        type,
        "table"
      )
    ) {
      "\\.csv$"
    } else {
      "\\.(png|jpg|jpeg)$"
    }

  files <- list.files(
    root,
    recursive = TRUE,
    full.names = TRUE,
    pattern = pattern,
    ignore.case = TRUE
  )

  if (!length(files)) {
    return(character())
  }

  labels <- substring(
    files,
    nchar(root) + 2L
  )

  stats::setNames(
    files,
    labels
  )
}


.cr5_source_root <- function(
    app_root,
    project_name,
    source) {

  project_root <- .cr5_project_root(
    app_root,
    project_name
  )

  if (identical(
    source,
    "Classical"
  )) {

    # Entire Classical project tree is exposed to the explorer
    # so GOF, VPC, ETA and NPDE saved outputs can be reviewed.
    return(
      file.path(
        project_root,
        "classical_poppk"
      )
    )
  }


  if (identical(
    source,
    "SCM-Informed"
  )) {

    return(
      .cr5_latest_scm(
        app_root,
        project_name
      )
    )
  }


  if (identical(
    source,
    "AI-Informed"
  )) {

    return(
      .cr5_reporting_ai_root(
        app_root,
        project_name
      )
    )
  }


  NULL
}


.cr5_dt <- function(x) {

  DT::datatable(
    x,
    rownames = FALSE,
    options = list(
      pageLength = 15,
      scrollX = TRUE
    ),
    class = "compact stripe hover"
  )
}



# ============================================================
# Diagnostic comparison helpers
# ============================================================

.cr5_latest_classical_stage04 <- function(
    app_root,
    project_name) {

  .cr5_latest_run(
    file.path(
      .cr5_project_root(
        app_root,
        project_name
      ),
      "classical_poppk",
      "04_Model_Diagnostics"
    )
  )
}


.cr5_latest_classical_stage06 <- function(
    app_root,
    project_name) {

  .cr5_latest_run(
    file.path(
      .cr5_project_root(
        app_root,
        project_name
      ),
      "classical_poppk",
      "06_NPDE"
    )
  )
}


.cr5_latest_ai07 <- function(
    app_root,
    project_name) {

  .cr5_latest_run(
    file.path(
      .cr5_project_root(
        app_root,
        project_name
      ),
      "ai_integration",
      "07_AI_NLME_Refit"
    )
  )
}


.cr5_latest_formal_ai08 <- function(
    app_root,
    project_name) {

  root <- file.path(
    .cr5_project_root(
      app_root,
      project_name
    ),
    "ai_integration",
    "08_AI_Qualification"
  )

  runs <- .cr5_run_dirs(
    root
  )


  for (run in runs) {

    path <- file.path(
      run,
      "Tables",
      "ai08_npde_summary.csv"
    )

    x <- .cr5_read_csv(
      path
    )

    if (
      !is.null(x) &&
      nrow(x) &&
      "n_sim" %in% names(x)
    ) {

      n_sim <- suppressWarnings(
        as.numeric(
          x$n_sim[1]
        )
      )

      if (
        is.finite(n_sim) &&
        n_sim >= 200
      ) {

        return(run)
      }
    }
  }

  NULL
}


.cr5_diag_path <- function(
    app_root,
    project_name,
    model,
    diagnostic) {

  is_npde <-
    grepl(
      "^npde_",
      diagnostic
    )


  # ----------------------------------------------------------
  # Determine source run
  # ----------------------------------------------------------

  if (
    identical(
      model,
      "Classical"
    )
  ) {

    root <-
      if (is_npde) {

        .cr5_latest_classical_stage06(
          app_root,
          project_name
        )

      } else {

        .cr5_latest_classical_stage04(
          app_root,
          project_name
        )
      }


  } else if (
    identical(
      model,
      "SCM-Informed"
    )
  ) {

    root <- .cr5_latest_scm(
      app_root,
      project_name
    )


  } else if (
    identical(
      model,
      "AI-Informed"
    )
  ) {

    root <-
      if (is_npde) {

        .cr5_latest_formal_ai08(
          app_root,
          project_name
        )

      } else {

        .cr5_latest_ai07(
          app_root,
          project_name
        )
      }


  } else {

    return("")
  }


  if (
    is.null(root) ||
    !dir.exists(root)
  ) {
    return("")
  }


  # ----------------------------------------------------------
  # GOF / VPC
  # ----------------------------------------------------------

  common_files <- c(

    gof_dv_pred =
      "stage04_gof_dv_vs_pred.png",

    gof_dv_ipred =
      "stage04_gof_dv_vs_ipred.png",

    gof_cwres_pred =
      "stage04_gof_cwres_vs_pred.png",

    gof_cwres_time =
      "stage04_gof_cwres_vs_time.png",

    vpc_percentile =
      "stage04_vpc_percentile_plot.png",

    vpc_coverage =
      "stage04_vpc_coverage_by_time.png"
  )


  if (
    diagnostic %in%
      names(common_files)
  ) {

    path <- file.path(
      root,
      "Figures",
      unname(
        common_files[
          diagnostic
        ]
      )
    )

    if (file.exists(path)) {
      return(path)
    }

    return("")
  }


  # ----------------------------------------------------------
  # NPDE
  # ----------------------------------------------------------

  npde_suffix <- c(

    npde_distribution =
      "distribution.png",

    npde_qq =
      "qq.png",

    npde_prediction =
      "vs_prediction.png",

    npde_time =
      "vs_time.png"
  )


  if (
    !diagnostic %in%
      names(npde_suffix)
  ) {
    return("")
  }


  prefix <-
    if (
      identical(
        model,
        "Classical"
      )
    ) {

      "stage06_npde_"

    } else if (
      identical(
        model,
        "SCM-Informed"
      )
    ) {

      "scm_npde_"

    } else {

      "ai08_npde_"
    }


  path <- file.path(
    root,
    "Figures",
    paste0(
      prefix,
      unname(
        npde_suffix[
          diagnostic
        ]
      )
    )
  )


  if (file.exists(path)) {
    path
  } else {
    ""
  }
}



# ============================================================
# Quick cross-model comparison tables
# ============================================================

.cr5_metric <- function(
    tab,
    metric,
    column = "value") {

  if (
    is.null(tab) ||
    !"metric" %in% names(tab) ||
    !column %in% names(tab)
  ) {
    return(NA_real_)
  }

  i <- which(
    toupper(as.character(tab$metric)) ==
      toupper(metric)
  )

  if (!length(i)) {
    return(NA_real_)
  }

  suppressWarnings(
    as.numeric(
      tab[[column]][i[1]]
    )
  )
}


.cr5_quick_fit_table <- function(
    app_root,
    project_name) {

  classical <- .cr5_table_by_pattern(
    .cr5_latest_stage08(
      app_root,
      project_name
    ),
    c(
      "^stage08_fit_statistics"
    )
  )


  scm <- .cr5_table_by_pattern(
    .cr5_latest_scm(
      app_root,
      project_name
    ),
    c(
      "^scm_model_comparison"
    )
  )


  ai07 <- .cr5_table_by_pattern(
    .cr5_latest_ai07(
      app_root,
      project_name
    ),
    c(
      "^ai07_model_comparison"
    )
  )


  data.frame(
    Metric = c(
      "OBJF",
      "AIC",
      "BIC"
    ),

    Classical = c(
      .cr5_metric(
        classical,
        "OBJF"
      ),
      .cr5_metric(
        classical,
        "AIC"
      ),
      .cr5_metric(
        classical,
        "BIC"
      )
    ),

    `SCM-Informed` = c(
      .cr5_metric(
        scm,
        "OBJF",
        "scm_informed"
      ),
      .cr5_metric(
        scm,
        "AIC",
        "scm_informed"
      ),
      .cr5_metric(
        scm,
        "BIC",
        "scm_informed"
      )
    ),

    `AI-Informed` = c(
      .cr5_metric(
        ai07,
        "OBJF",
        "scm_informed"
      ),
      .cr5_metric(
        ai07,
        "AIC",
        "scm_informed"
      ),
      .cr5_metric(
        ai07,
        "BIC",
        "scm_informed"
      )
    ),

    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}


.cr5_latest_ai06 <- function(
    app_root,
    project_name) {

  .cr5_latest_run(
    file.path(
      .cr5_project_root(
        app_root,
        project_name
      ),
      "ai_integration",
      "06_AI_Model_Specification"
    )
  )
}


.cr5_norm_covariate <- function(x) {

  x <- toupper(
    as.character(x)
  )

  x[
    x == "SEX_MALE"
  ] <- "SEX"

  x
}


.cr5_relationship_matrix <- function(
    app_root,
    project_name) {

  classical <- .cr5_table_by_pattern(
    .cr5_latest_stage08(
      app_root,
      project_name
    ),
    c(
      "stage08_scm_forward_candidates"
    )
  )


  scm <- .cr5_table_by_pattern(
    .cr5_latest_scm(
      app_root,
      project_name
    ),
    c(
      "scm_selected_relationships"
    )
  )


  ai06_root <- .cr5_latest_ai06(
    app_root,
    project_name
  )


  evidence <- .cr5_table_by_pattern(
    ai06_root,
    c(
      "ai06_scientist_review_template"
    )
  )


  ai_selected <- .cr5_table_by_pattern(
    .cr5_latest_ai07(
      app_root,
      project_name
    ),
    c(
      "ai07_selected_relationships"
    )
  )


  keys <- character()


  if (
    !is.null(classical) &&
    nrow(classical)
  ) {

    keys <- c(
      keys,
      paste(
        tolower(
          classical$parameter
        ),
        .cr5_norm_covariate(
          classical$covariate
        ),
        sep = "||"
      )
    )
  }


  if (
    !is.null(ai_selected) &&
    nrow(ai_selected)
  ) {

    keys <- c(
      keys,
      paste(
        tolower(
          ai_selected$parameter
        ),
        .cr5_norm_covariate(
          ai_selected$source_covariate
        ),
        sep = "||"
      )
    )
  }


  keys <- unique(keys)


  out <- lapply(
    keys,
    function(key) {

      part <- strsplit(
        key,
        "\\|\\|"
      )[[1]]

      parameter <- part[1]
      covariate <- part[2]


      scm_screen <- FALSE
      scm_fitted <- FALSE
      ai_fit <- FALSE

      tree <- NA_character_
      sgnn <- NA_character_
      consensus <- NA_character_


      if (
        !is.null(classical) &&
        nrow(classical)
      ) {

        ii <- which(
          tolower(
            classical$parameter
          ) == parameter &
          .cr5_norm_covariate(
            classical$covariate
          ) == covariate
        )

        if (length(ii)) {

          scm_screen <- isTRUE(
            classical$passes_forward_rule[ii[1]]
          )
        }
      }


      if (
        !is.null(scm) &&
        nrow(scm)
      ) {

        ii <- which(
          tolower(
            scm$parameter
          ) == parameter &
          .cr5_norm_covariate(
            scm$covariate
          ) == covariate
        )

        scm_fitted <- length(ii) > 0L
      }


      if (
        !is.null(ai_selected) &&
        nrow(ai_selected)
      ) {

        ii <- which(
          tolower(
            ai_selected$parameter
          ) == parameter &
          .cr5_norm_covariate(
            ai_selected$source_covariate
          ) == covariate
        )

        ai_fit <- length(ii) > 0L
      }


      if (
        !is.null(evidence) &&
        nrow(evidence)
      ) {

        ii <- which(
          tolower(
            evidence$PARAMETER
          ) == parameter &
          .cr5_norm_covariate(
            evidence$SOURCE_COVARIATE
          ) == covariate
        )

        if (length(ii)) {

          tree <- as.character(
            evidence$TREE_EVIDENCE[ii[1]]
          )

          sgnn <- as.character(
            evidence$SGNN_EVIDENCE_CLASS[ii[1]]
          )

          consensus <- as.character(
            evidence$CONSENSUS_CLASS[ii[1]]
          )
        }
      }


      data.frame(
        Relationship =
          paste0(
            covariate,
            " -> ",
            toupper(parameter)
          ),

        `Classical SCM Screen` =
          if (scm_screen) "YES" else "NO",

        `SCM Fitted` =
          if (scm_fitted) "YES" else "NO",

        `XGB + SHAP Evidence` =
          tree,

        `SGNN Evidence` =
          sgnn,

        Consensus =
          consensus,

        `AI Fitted` =
          if (ai_fit) "YES" else "NO",

        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }
  )


  if (!length(out)) {
    return(data.frame())
  }

  do.call(
    rbind,
    out
  )
}


.cr5_bind_fill <- function(items) {

  items <- items[
    vapply(
      items,
      function(x) {
        !is.null(x) &&
          nrow(x)
      },
      logical(1)
    )
  ]

  if (!length(items)) {
    return(data.frame())
  }


  cols <- unique(
    unlist(
      lapply(
        items,
        names
      )
    )
  )


  items <- lapply(
    items,
    function(x) {

      missing <- setdiff(
        cols,
        names(x)
      )

      for (m in missing) {
        x[[m]] <- NA
      }

      x[
        ,
        cols,
        drop = FALSE
      ]
    }
  )


  do.call(
    rbind,
    items
  )
}


.cr5_eta_shrinkage_table <- function(
    app_root,
    project_name) {

  project_root <- .cr5_project_root(
    app_root,
    project_name
  )


  classical_root <- .cr5_latest_run(
    file.path(
      project_root,
      "classical_poppk",
      "05_ETA_Shrinkage"
    )
  )


  classical <- .cr5_table_by_pattern(
    classical_root,
    c(
      "eta_shrinkage"
    )
  )


  scm <- .cr5_table_by_pattern(
    .cr5_latest_scm(
      app_root,
      project_name
    ),
    c(
      "scm_eta_shrinkage"
    )
  )


  ai <- .cr5_table_by_pattern(
    .cr5_latest_ai07(
      app_root,
      project_name
    ),
    c(
      "ai07_eta_shrinkage"
    )
  )


  if (!is.null(classical)) {
    classical$Model <- "Classical"
  }

  if (!is.null(scm)) {
    scm$Model <- "SCM-Informed"
  }

  if (!is.null(ai)) {
    ai$Model <- "AI-Informed"
  }


  out <- .cr5_bind_fill(
    list(
      classical,
      scm,
      ai
    )
  )


  if (
    nrow(out) &&
    "Model" %in%
      names(out)
  ) {

    out <- out[
      ,
      c(
        "Model",
        setdiff(
          names(out),
          "Model"
        )
      ),
      drop = FALSE
    ]
  }


  out
}


# ============================================================
# UI
# ============================================================

comparison_reporting_v05_ui <- function(id) {

  ns <- shiny::NS(id)


  shiny::tagList(

    shiny::div(
      class = "section-card",

      shiny::fluidRow(

        shiny::column(
          width = 8,

          shiny::h3(
            "Model Comparison and Reporting"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Read-only review of completed Classical,",
              "SCM-informed and AI-informed analyses.",
              "No models are fitted from this workspace."
            )
          )
        ),

        shiny::column(
          width = 4,

          shiny::h5(
            "Active project"
          ),

          shiny::strong(
            shiny::textOutput(
              ns("project_name"),
              inline = TRUE
            )
          ),

          shiny::br(),

          shiny::actionButton(
            ns("refresh"),
            "Reload Saved Results"
          )
        )
      )
    ),


    shiny::tabsetPanel(
      id = ns("report_tabs"),


      # ======================================================
      # 1 Classical / SCM
      # ======================================================

      shiny::tabPanel(
        "Classical / SCM",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "Classical Reference Model"
          ),

          shiny::p(
            class = "subtle",
            "Read from the latest saved Classical Stage 08 package."
          ),

          shiny::uiOutput(
            ns("classical_source_status")
          ),

          shiny::fluidRow(

            shiny::column(
              6,
              shiny::h5(
                "Model Overview"
              ),
              DT::DTOutput(
                ns("classical_overview")
              )
            ),

            shiny::column(
              6,
              shiny::h5(
                "Fit Statistics"
              ),
              DT::DTOutput(
                ns("classical_fit")
              )
            )
          ),

          shiny::br(),

          shiny::h5(
            "Classical Qualification"
          ),

          DT::DTOutput(
            ns("classical_qualification")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "SCM-Informed Model"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "This section reads the existing saved",
              "scientist-selected SCM-informed model.",
              "SCM fitting is performed upstream, not here."
            )
          ),

          shiny::uiOutput(
            ns("scm_source_status")
          ),

          shiny::h5(
            "Original Classical vs SCM-Informed"
          ),

          DT::DTOutput(
            ns("scm_comparison")
          ),

          shiny::br(),

          shiny::h5(
            "Fitted Covariate Effects"
          ),

          DT::DTOutput(
            ns("scm_effects")
          ),

          shiny::br(),

          shiny::h5(
            "ETA Shrinkage"
          ),

          DT::DTOutput(
            ns("scm_shrinkage")
          ),

          shiny::br(),

          shiny::h5(
            "SCM NPDE / Qualification"
          ),

          DT::DTOutput(
            ns("scm_npde")
          )
        )
      ),


      # ======================================================
      # 2 AI-Informed
      # ======================================================

      shiny::tabPanel(

        "AI-Informed",

        shiny::br(),

        shiny::h3(
          "AI-Informed Analysis"
        ),

        shiny::p(
          paste(
            "Read-only presentation of the completed AI09",
            "evidence synthesis, scientist-selected NLME outcome,",
            "and AI08 qualification result.",
            "No models are fitted from this reporting workspace."
          )
        ),

        shiny::wellPanel(

          shiny::tags$b(
            "Final AI Method Comparison"
          ),

          shiny::tags$br(),

          shiny::tags$span(
            paste(
              "The AI workflow compares XGBoost, XGBoost + SHAP,",
              "and SGNN V3 evidence before scientist-directed",
              "formal NLME testing and qualification."
            )
          ),

          shiny::tags$br(),

          shiny::tags$span(
            paste(
              "XGBoost and SHAP represent the same tree-model",
              "evidence family. SGNN V3 provides an independent",
              "neural evidence stream."
            )
          )
        ),

        shiny::uiOutput(
          ns("cr_ai09_status")
        ),

        shiny::br(),

        shiny::fluidRow(

          shiny::column(

            width = 4,

            shiny::selectInput(
              ns("cr_ai09_target"),
              "Target",
              choices =
                c(
                  "ETA_CL",
                  "ETA_VC"
                ),
              selected =
                "ETA_CL"
            )
          )
        ),

        shiny::hr(),

        shiny::h4(
          "AI Evidence Matrix"
        ),

        shiny::p(
          paste(
            "Ranks and magnitudes are method-specific.",
            "XGBoost importance, SHAP magnitude, and SGNN",
            "stability metrics should not be interpreted as",
            "directly comparable numerical scales."
          ),
          class = "text-muted"
        ),

        shiny::tableOutput(
          ns("cr_ai09_evidence_matrix")
        ),

        shiny::br(),

        shiny::h4(
          "Method-Specific Evidence"
        ),

        shiny::fluidRow(

          shiny::column(

            width = 4,

            shiny::plotOutput(
              ns("cr_ai09_xgb_plot"),
              height = "470px"
            )
          ),

          shiny::column(

            width = 4,

            shiny::plotOutput(
              ns("cr_ai09_shap_plot"),
              height = "470px"
            )
          ),

          shiny::column(

            width = 4,

            shiny::plotOutput(
              ns("cr_ai09_sgnn_plot"),
              height = "470px"
            )
          )
        ),

        shiny::hr(),

        shiny::h4(
          "Scientist-Selected Relationships"
        ),

        shiny::p(
          paste(
            "These relationships were selected in AI06 for",
            "formal NLME evaluation. Selection is a scientific",
            "decision point and is not itself statistical proof."
          )
        ),

        shiny::tableOutput(
          ns("cr_ai09_selected_relationships")
        ),

        shiny::hr(),

        shiny::h4(
          "Frozen Final Model"
        ),

        shiny::tableOutput(
          ns("cr_ai09_final_model")
        ),

        shiny::uiOutput(
          ns("cr_ai09_final_interpretation")
        ),

        shiny::hr(),

        shiny::h4(
          "Evidence Provenance"
        ),

        shiny::tableOutput(
          ns("cr_ai09_source_manifest")
        ),

        shiny::br(),

        shiny::wellPanel(

          shiny::tags$b(
            "Scientific interpretation"
          ),

          shiny::tags$br(),

          shiny::tags$span(
            paste(
              "Machine-learning methods identify and prioritize",
              "candidate relationships. The scientist determines",
              "which relationships enter formal testing.",
              "nlmixr2 performs the NLME evaluation, and AI08",
              "qualifies the frozen model."
            )
          ),

          shiny::tags$br(),
          shiny::tags$br(),

          shiny::tags$span(
            paste(
              "Qualification of the frozen model does not imply",
              "that unrun alternative AI07 models or unselected",
              "relationships were inferior."
            )
          )
        )
      ),


      # ======================================================
      # 3 Diagnostic Comparison
      # ======================================================

      shiny::tabPanel(
        "Diagnostic Comparison",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "Cross-Model Diagnostic Comparison"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Compare the same saved diagnostic across the",
              "Classical, SCM-informed and AI-informed models.",
              "Plots are read from completed model runs;",
              "no refitting occurs here."
            )
          ),


          shiny::selectInput(
            ns("diag_comparison_type"),
            "Diagnostic",
            choices = c(

              "VPC Percentiles" =
                "vpc_percentile",

              "VPC Coverage by Time" =
                "vpc_coverage",

              "DV vs PRED" =
                "gof_dv_pred",

              "DV vs IPRED" =
                "gof_dv_ipred",

              "CWRES vs PRED" =
                "gof_cwres_pred",

              "CWRES vs TIME" =
                "gof_cwres_time",

              "NPDE Distribution" =
                "npde_distribution",

              "NPDE QQ Plot" =
                "npde_qq",

              "NPDE vs Prediction" =
                "npde_prediction",

              "NPDE vs Time" =
                "npde_time"
            ),
            selected = "vpc_percentile",
            width = "350px"
          ),


          shiny::uiOutput(
            ns("diag_availability")
          )
        ),


        shiny::fluidRow(

          shiny::column(
            4,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "Original Classical"
              ),

              shiny::imageOutput(
                ns("diag_classical"),
                width = "100%",
                height = "430px"
              )
            )
          ),


          shiny::column(
            4,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "SCM-Informed"
              ),

              shiny::imageOutput(
                ns("diag_scm"),
                width = "100%",
                height = "430px"
              )
            )
          ),


          shiny::column(
            4,

            shiny::div(
              class = "section-card",

              shiny::h4(
                "AI-Informed"
              ),

              shiny::imageOutput(
                ns("diag_ai"),
                width = "100%",
                height = "430px"
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Interpretation"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Use the plots together with OBJF, AIC, BIC,",
              "VPC coverage and formal NPDE results.",
              "A visually different plot alone should not be",
              "interpreted as proof of superior model performance."
            )
          )
        )
      ),


      # ======================================================
      # 4 Explorer
      # ======================================================

      shiny::tabPanel(
        "Cross-Model Explorer",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "Quick Comparison Tables"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Compact cross-model summaries for model fit,",
              "covariate evidence and ETA shrinkage."
            )
          ),

          shiny::selectInput(
            ns("quick_comparison_type"),
            "Comparison",
            choices = c(
              "Fit Statistics" = "fit",
              "Covariate Evidence" = "evidence",
              "ETA / Shrinkage" = "eta"
            ),
            selected = "fit",
            width = "300px"
          ),

          shiny::downloadButton(
            ns("download_quick_comparison"),
            "Download Table CSV"
          ),

          shiny::br(),
          shiny::br(),

          DT::DTOutput(
            ns("quick_comparison_table")
          )
        ),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "Artifact Explorer"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Review saved tables and figures across",
              "Classical, SCM-informed and AI-informed analyses."
            )
          ),

          shiny::fluidRow(

            shiny::column(
              4,

              shiny::selectInput(
                ns("explorer_source"),
                "Model / source",
                choices = c(
                  "Classical",
                  "SCM-Informed",
                  "AI-Informed"
                ),
                selected = "Classical"
              )
            ),

            shiny::column(
              3,

              shiny::radioButtons(
                ns("explorer_type"),
                "Artifact type",
                choices = c(
                  "Tables" = "table",
                  "Figures" = "figure"
                ),
                selected = "table",
                inline = TRUE
              )
            ),

            shiny::column(
              5,

              shiny::uiOutput(
                ns("explorer_file_ui")
              )
            )
          ),

          shiny::actionButton(
            ns("view_selected"),
            "View Selected",
            class = "btn-primary"
          ),

          shiny::actionButton(
            ns("view_all"),
            "View All"
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::uiOutput(
            ns("explorer_status")
          ),

          DT::DTOutput(
            ns("explorer_table")
          ),

          shiny::imageOutput(
            ns("explorer_figure"),
            height = "650px"
          ),

          shiny::uiOutput(
            ns("explorer_all")
          )
        )
      ),


      # ======================================================
      # 5 Model Export
      # ======================================================

      shiny::tabPanel(
        "Model Export",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "Final Model Export"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Generate an interoperability package from a",
              "finalized Classical, SCM-informed or AI-informed",
              "model."
            )
          ),

          shiny::div(
            class = "clinical-note",

            shiny::tags$b(
              "NONMEM template only"
            ),

            shiny::tags$br(),

            paste(
              "The generated NONMEM control stream is intended",
              "for external review and execution.",
              "This application does not run or validate NONMEM."
            )
          ),

          shiny::br(),

          shiny::selectInput(
            ns("model_export_choice"),
            "Model to export",
            choices = c(
              "Original Classical" = "classical",
              "SCM-Informed" = "scm",
              "AI-Informed" = "ai"
            ),
            selected = "ai",
            width = "350px"
          ),

          shiny::actionButton(
            ns("generate_model_export"),
            "Generate Export Package",
            class = "btn-primary"
          ),

          shiny::downloadButton(
            ns("download_model_export"),
            "Download Export ZIP"
          ),

          shiny::br(),
          shiny::br(),

          shiny::textOutput(
            ns("model_export_status")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Model Specification"
          ),

          DT::DTOutput(
            ns("model_export_summary")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Covariate Specification"
          ),

          DT::DTOutput(
            ns("model_export_covariates")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "Generated Files"
          ),

          DT::DTOutput(
            ns("model_export_manifest")
          )
        )
      )
    )
  )
}


# ============================================================
# SERVER
# ============================================================

comparison_reporting_v05_server <- function(
    id,
    app_root,
    project_name_reactive) {

  shiny::moduleServer(
    id,
    function(
      input,
      output,
      session) {


      refresh <- shiny::reactiveVal(
        0L
      )


      shiny::observeEvent(
        input$refresh,
        {

          refresh(
            refresh() + 1L
          )
        }
      )


      project_name <- shiny::reactive({

        x <- project_name_reactive()

        shiny::req(
          !is.null(x),
          nzchar(
            trimws(
              as.character(x)[1]
            )
          )
        )

        as.character(x)[1]
      })


      output$project_name <-
        shiny::renderText({

          project_name()
        })


      stage08 <- shiny::reactive({

        refresh()

        .cr5_latest_stage08(
          app_root,
          project_name()
        )
      })


      scm_run <- shiny::reactive({

        refresh()

        .cr5_latest_scm(
          app_root,
          project_name()
        )
      })


      ai_reporting <- shiny::reactive({

        refresh()

        .cr5_latest_ai_reporting(
          app_root,
          project_name()
        )
      })


      ai_root <- shiny::reactive({

        refresh()

        .cr5_reporting_ai_root(
          app_root,
          project_name()
        )
      })


      # ------------------------------------------------------
      # Classical
      # ------------------------------------------------------

      output$classical_source_status <-
        shiny::renderUI({

          x <- stage08()

          if (is.null(x)) {

            return(
              shiny::div(
                class = "clinical-note",
                "No completed Classical Stage 08 package detected."
              )
            )
          }

          shiny::div(
            class = "clinical-note",
            shiny::tags$b(
              "Source: "
            ),
            shiny::code(x)
          )
        })


      output$classical_overview <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            stage08(),
            c(
              "^stage08_final_model_overview"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "Classical model overview not detected."
            )
          )

          .cr5_dt(x)
        })


      output$classical_fit <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            stage08(),
            c(
              "^stage08_fit_statistics"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "Classical fit statistics not detected."
            )
          )

          .cr5_dt(x)
        })


      output$classical_qualification <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            stage08(),
            c(
              "qualification_stage_summary",
              "qualification_decision"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "Classical qualification table not detected."
            )
          )

          .cr5_dt(x)
        })


      # ------------------------------------------------------
      # SCM
      # ------------------------------------------------------

      output$scm_source_status <-
        shiny::renderUI({

          x <- scm_run()

          if (is.null(x)) {

            return(
              shiny::div(
                class = "clinical-note",
                paste(
                  "No saved SCM-informed reporting run detected.",
                  "Run SCM upstream in the Classical workflow."
                )
              )
            )
          }

          shiny::div(
            class = "clinical-note",
            shiny::tags$b(
              "Source: "
            ),
            shiny::code(x)
          )
        })


      output$scm_comparison <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            scm_run(),
            c(
              "scm_model_comparison",
              "model_comparison"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "SCM comparison table not detected."
            )
          )

          .cr5_dt(x)
        })


      output$scm_effects <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            scm_run(),
            c(
              "scm_covariate_effect_estimates",
              "covariate_effect"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "SCM covariate-effect table not detected."
            )
          )

          .cr5_dt(x)
        })


      output$scm_shrinkage <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            scm_run(),
            c(
              "scm_eta_shrinkage",
              "eta_shrinkage"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "SCM ETA shrinkage table not detected."
            )
          )

          .cr5_dt(x)
        })


      output$scm_npde <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            scm_run(),
            c(
              "scm_npde_summary",
              "scm_npde_gof",
              "npde"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "SCM NPDE table not detected."
            )
          )

          .cr5_dt(x)
        })


      # ------------------------------------------------------
      # AI
      # ------------------------------------------------------


      # ======================================================
      # Comparison / Reporting
      # AI-Informed — read-only AI09 reporting mirror
      #
      # Source:
      #   completed saved AI09 artifacts
      #
      # No ML execution.
      # No NLME fitting.
      # No qualification rerun.
      # ======================================================


      # ------------------------------------------------------
      # Resolve the current AI09 reporting run
      # ------------------------------------------------------

      .cr_ai09_project_value <-
        function() {

          candidates <-
            c(
              "project_name",
              "project_name_reactive",
              "active_project",
              "active_project_reactive"
            )


          for (nm in candidates) {

            obj <-
              get0(
                nm,
                inherits = TRUE
              )


            if (is.null(obj)) {
              next
            }


            value <-
              tryCatch(
                {

                  if (is.function(obj)) {
                    obj()
                  } else {
                    obj
                  }
                },
                error =
                  function(e) NULL
              )


            if (
              !is.null(value) &&
              length(value) &&
              nzchar(
                trimws(
                  as.character(
                    value[1]
                  )
                )
              )
            ) {

              return(
                trimws(
                  as.character(
                    value[1]
                  )
                )
              )
            }
          }


          NA_character_
        }


      .cr_ai09_app_root <-
        function() {

          value <-
            tryCatch(
              get(
                "app_root",
                inherits = TRUE
              ),
              error =
                function(e) NULL
            )


          if (
            !is.null(value) &&
            length(value) &&
            dir.exists(
              as.character(
                value[1]
              )
            )
          ) {

            return(
              normalizePath(
                as.character(
                  value[1]
                ),
                winslash = "/",
                mustWork = TRUE
              )
            )
          }


          normalizePath(
            ".",
            winslash = "/",
            mustWork = TRUE
          )
        }


      .cr_ai09_latest_run <-
        function() {

          root <-
            .cr_ai09_app_root()


          project_value <-
            .cr_ai09_project_value()


          # --------------------------------------------------
          # Preferred path:
          # active project
          # --------------------------------------------------

          candidate_roots <-
            character()


          if (
            !is.na(project_value) &&
            nzchar(project_value)
          ) {

            direct <-
              file.path(
                root,
                "projects",
                project_value,
                "ai_integration",
                "09_Final_Comparison"
              )


            candidate_roots <-
              c(
                candidate_roots,
                direct
              )


            if (
              exists(
                ".cp_slug",
                mode = "function",
                inherits = TRUE
              )
            ) {

              slug_value <-
                tryCatch(
                  .cp_slug(
                    project_value
                  ),
                  error =
                    function(e) NA_character_
                )


              if (
                !is.na(slug_value) &&
                nzchar(slug_value)
              ) {

                candidate_roots <-
                  c(
                    candidate_roots,
                    file.path(
                      root,
                      "projects",
                      slug_value,
                      "ai_integration",
                      "09_Final_Comparison"
                    )
                  )
              }
            }
          }


          # --------------------------------------------------
          # Portable fallback:
          # scan project directories for new AI09 artifacts.
          # --------------------------------------------------

          projects_root <-
            file.path(
              root,
              "projects"
            )


          if (dir.exists(projects_root)) {

            projects <-
              list.dirs(
                projects_root,
                full.names = TRUE,
                recursive = FALSE
              )


            candidate_roots <-
              c(
                candidate_roots,
                file.path(
                  projects,
                  "ai_integration",
                  "09_Final_Comparison"
                )
              )
          }


          candidate_roots <-
            unique(
              candidate_roots[
                dir.exists(
                  candidate_roots
                )
              ]
            )


          if (!length(candidate_roots)) {
            return(NULL)
          }


          runs <-
            unlist(
              lapply(
                candidate_roots,
                function(x) {

                  list.dirs(
                    x,
                    full.names = TRUE,
                    recursive = FALSE
                  )
                }
              ),
              use.names = FALSE
            )


          if (!length(runs)) {
            return(NULL)
          }


          matrix_paths <-
            file.path(
              runs,
              "Tables",
              "ai09_ai_method_evidence_matrix.csv"
            )


          keep <-
            file.exists(
              matrix_paths
            )


          runs <-
            runs[
              keep
            ]


          matrix_paths <-
            matrix_paths[
              keep
            ]


          if (!length(runs)) {
            return(NULL)
          }


          mtimes <-
            file.info(
              matrix_paths
            )$mtime


          runs[
            which.max(
              mtimes
            )
          ]
        }


      .cr_ai09_read <-
        function(filename) {

          run_dir <-
            .cr_ai09_latest_run()


          if (is.null(run_dir)) {
            return(NULL)
          }


          path <-
            file.path(
              run_dir,
              "Tables",
              filename
            )


          if (!file.exists(path)) {
            return(NULL)
          }


          tryCatch(
            utils::read.csv(
              path,
              stringsAsFactors = FALSE,
              check.names = FALSE
            ),
            error =
              function(e) NULL
          )
        }


      cr_ai09_matrix <-
        shiny::reactive({

          tab <-
            .cr_ai09_read(
              "ai09_ai_method_evidence_matrix.csv"
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          tab
        })


      cr_ai09_target_data <-
        shiny::reactive({

          tab <-
            cr_ai09_matrix()


          shiny::req(
            input$cr_ai09_target
          )


          tab[
            tab$TARGET ==
              input$cr_ai09_target,
            ,
            drop = FALSE
          ]
        })


      # ------------------------------------------------------
      # Status
      # ------------------------------------------------------

      output$cr_ai09_status <-
        shiny::renderUI({

          run_dir <-
            .cr_ai09_latest_run()


          if (is.null(run_dir)) {

            return(
              shiny::wellPanel(

                shiny::tags$b(
                  "AI09 reporting status: NOT AVAILABLE"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "A completed AI09 AI-method comparison",
                    "could not be located."
                  )
                )
              )
            )
          }


          tab <-
            .cr_ai09_read(
              "ai09_ai_method_evidence_matrix.csv"
            )


          n_rows <-
            if (
              is.null(tab)
            ) {
              0L
            } else {
              nrow(tab)
            }


          shiny::wellPanel(

            shiny::tags$b(
              "AI09 reporting status: READY"
            ),

            shiny::tags$br(),

            shiny::tags$span(
              paste(
                "Loaded",
                n_rows,
                "AI evidence relationships from",
                basename(run_dir)
              )
            ),

            shiny::tags$br(),

            shiny::tags$small(
              paste(
                "This reporting tab reads the completed",
                "AI09 artifacts directly and does not",
                "rerun any analysis."
              ),
              class =
                "text-muted"
            )
          )
        })


      # ------------------------------------------------------
      # Evidence matrix
      # ------------------------------------------------------

      output$cr_ai09_evidence_matrix <-
        shiny::renderTable({

          tab <-
            cr_ai09_target_data()


          if (
            "XGB_RANK" %in%
              names(tab)
          ) {

            tab <-
              tab[
                order(
                  suppressWarnings(
                    as.numeric(
                      tab$XGB_RANK
                    )
                  )
                ),
                ,
                drop = FALSE
              ]
          }


          numeric_cols <-
            intersect(
              c(
                "XGB_IMPORTANCE",
                "SHAP_MEAN_ABS",
                "SGNN_POPULATION_SELECTION_FREQUENCY",
                "SGNN_BEST_MEDIAN_RANK"
              ),
              names(tab)
            )


          for (nm in numeric_cols) {

            tab[[nm]] <-
              round(
                suppressWarnings(
                  as.numeric(
                    tab[[nm]]
                  )
                ),
                3
              )
          }


          wanted <-
            intersect(
              c(
                "SOURCE_COVARIATE",
                "XGB_RANK",
                "XGB_IMPORTANCE",
                "SHAP_RANK",
                "SHAP_MEAN_ABS",
                "XGB_SHAP_TREE_EVIDENCE",
                "SHAP_RELATIONSHIP",
                "SGNN_EVIDENCE_CLASS",
                "SGNN_POPULATION_SELECTION_FREQUENCY",
                "SGNN_POPULATION_STABLE",
                "SGNN_BEST_MEDIAN_RANK",
                "AI05_CONSENSUS_CLASS",
                "AI06_SELECTED",
                "AI07_FINAL_MODEL_RELATIONSHIP"
              ),
              names(tab)
            )


          out <-
            tab[
              ,
              wanted,
              drop = FALSE
            ]


          labels <-
            c(
              SOURCE_COVARIATE =
                "Covariate",

              XGB_RANK =
                "XGB Rank",

              XGB_IMPORTANCE =
                "XGB Importance",

              SHAP_RANK =
                "SHAP Rank",

              SHAP_MEAN_ABS =
                "Mean |SHAP|",

              XGB_SHAP_TREE_EVIDENCE =
                "XGB + SHAP",

              SHAP_RELATIONSHIP =
                "SHAP Relationship",

              SGNN_EVIDENCE_CLASS =
                "SGNN Evidence",

              SGNN_POPULATION_SELECTION_FREQUENCY =
                "SGNN Pop. Stability",

              SGNN_POPULATION_STABLE =
                "SGNN Stable",

              SGNN_BEST_MEDIAN_RANK =
                "SGNN Median Rank",

              AI05_CONSENSUS_CLASS =
                "Consensus",

              AI06_SELECTED =
                "Scientist Selected",

              AI07_FINAL_MODEL_RELATIONSHIP =
                "Frozen Model"
            )


          names(out) <-
            unname(
              labels[
                wanted
              ]
            )


          out
        },
        striped = TRUE,
        bordered = TRUE,
        spacing = "xs"
        )


      # ------------------------------------------------------
      # XGBoost plot
      # ------------------------------------------------------

      output$cr_ai09_xgb_plot <-
        shiny::renderPlot({

          tab <-
            cr_ai09_target_data()


          tab$XGB_IMPORTANCE <-
            suppressWarnings(
              as.numeric(
                tab$XGB_IMPORTANCE
              )
            )


          tab <-
            tab[
              is.finite(
                tab$XGB_IMPORTANCE
              ),
              ,
              drop = FALSE
            ]


          shiny::req(
            nrow(tab) > 0
          )


          tab <-
            tab[
              order(
                tab$XGB_IMPORTANCE
              ),
              ,
              drop = FALSE
            ]


          tab$SOURCE_COVARIATE <-
            factor(
              tab$SOURCE_COVARIATE,
              levels =
                tab$SOURCE_COVARIATE
            )


          ggplot2::ggplot(
            tab,
            ggplot2::aes(
              x =
                SOURCE_COVARIATE,
              y =
                XGB_IMPORTANCE
            )
          ) +
            ggplot2::geom_col() +
            ggplot2::coord_flip() +
            ggplot2::labs(
              title =
                paste(
                  input$cr_ai09_target,
                  "— XGBoost"
                ),
              subtitle =
                "Feature importance",
              x =
                NULL,
              y =
                "Importance"
            ) +
            ggplot2::theme_minimal()
        })


      # ------------------------------------------------------
      # XGBoost + SHAP plot
      # ------------------------------------------------------

      output$cr_ai09_shap_plot <-
        shiny::renderPlot({

          tab <-
            cr_ai09_target_data()


          tab$SHAP_MEAN_ABS <-
            suppressWarnings(
              as.numeric(
                tab$SHAP_MEAN_ABS
              )
            )


          tab <-
            tab[
              is.finite(
                tab$SHAP_MEAN_ABS
              ),
              ,
              drop = FALSE
            ]


          shiny::req(
            nrow(tab) > 0
          )


          tab <-
            tab[
              order(
                tab$SHAP_MEAN_ABS
              ),
              ,
              drop = FALSE
            ]


          tab$SOURCE_COVARIATE <-
            factor(
              tab$SOURCE_COVARIATE,
              levels =
                tab$SOURCE_COVARIATE
            )


          ggplot2::ggplot(
            tab,
            ggplot2::aes(
              x =
                SOURCE_COVARIATE,
              y =
                SHAP_MEAN_ABS
            )
          ) +
            ggplot2::geom_col() +
            ggplot2::coord_flip() +
            ggplot2::labs(
              title =
                paste(
                  input$cr_ai09_target,
                  "— XGBoost + SHAP"
                ),
              subtitle =
                "Mean absolute SHAP magnitude",
              x =
                NULL,
              y =
                "Mean |SHAP|"
            ) +
            ggplot2::theme_minimal()
        })


      # ------------------------------------------------------
      # SGNN V3 plot
      #
      # The dashed 0.70 line represents only the population
      # stability criterion. The final SGNN evidence class
      # remains authoritative.
      # ------------------------------------------------------

      output$cr_ai09_sgnn_plot <-
        shiny::renderPlot({

          tab <-
            cr_ai09_target_data()


          tab$SGNN_POPULATION_SELECTION_FREQUENCY <-
            suppressWarnings(
              as.numeric(
                tab$SGNN_POPULATION_SELECTION_FREQUENCY
              )
            )


          tab <-
            tab[
              is.finite(
                tab$SGNN_POPULATION_SELECTION_FREQUENCY
              ),
              ,
              drop = FALSE
            ]


          shiny::req(
            nrow(tab) > 0
          )


          tab <-
            tab[
              order(
                tab$SGNN_POPULATION_SELECTION_FREQUENCY
              ),
              ,
              drop = FALSE
            ]


          tab$SOURCE_COVARIATE <-
            factor(
              tab$SOURCE_COVARIATE,
              levels =
                tab$SOURCE_COVARIATE
            )


          ggplot2::ggplot(
            tab,
            ggplot2::aes(
              x =
                SOURCE_COVARIATE,
              y =
                SGNN_POPULATION_SELECTION_FREQUENCY
            )
          ) +
            ggplot2::geom_col() +
            ggplot2::geom_hline(
              yintercept =
                0.70,
              linetype =
                "dashed"
            ) +
            ggplot2::coord_flip() +
            ggplot2::labs(
              title =
                paste(
                  input$cr_ai09_target,
                  "— SGNN V3"
                ),
              subtitle =
                paste(
                  "Population selection frequency;",
                  "dashed line = 0.70 stability criterion"
                ),
              x =
                NULL,
              y =
                "Population Selection Frequency"
            ) +
            ggplot2::theme_minimal()
        })


      # ------------------------------------------------------
      # Scientist-selected relationships
      # ------------------------------------------------------

      output$cr_ai09_selected_relationships <-
        shiny::renderTable({

          tab <-
            cr_ai09_matrix()


          selected <-
            as.logical(
              tab$AI06_SELECTED
            )


          selected[
            is.na(selected)
          ] <-
            FALSE


          tab <-
            tab[
              selected,
              ,
              drop = FALSE
            ]


          shiny::req(
            nrow(tab) > 0
          )


          if (
            "AI06_QUEUE_ORDER" %in%
              names(tab)
          ) {

            tab <-
              tab[
                order(
                  tab$TARGET,
                  suppressWarnings(
                    as.numeric(
                      tab$AI06_QUEUE_ORDER
                    )
                  )
                ),
                ,
                drop = FALSE
              ]
          }


          wanted <-
            intersect(
              c(
                "TARGET",
                "SOURCE_COVARIATE",
                "XGB_RANK",
                "SHAP_RANK",
                "XGB_SHAP_TREE_EVIDENCE",
                "SGNN_EVIDENCE_CLASS",
                "AI05_CONSENSUS_CLASS",
                "AI06_SELECTED_FORM",
                "AI06_QUEUE_ORDER",
                "AI07_FINAL_MODEL_RELATIONSHIP"
              ),
              names(tab)
            )


          out <-
            tab[
              ,
              wanted,
              drop = FALSE
            ]


          labels <-
            c(
              TARGET =
                "Target",

              SOURCE_COVARIATE =
                "Covariate",

              XGB_RANK =
                "XGB Rank",

              SHAP_RANK =
                "SHAP Rank",

              XGB_SHAP_TREE_EVIDENCE =
                "XGB + SHAP",

              SGNN_EVIDENCE_CLASS =
                "SGNN",

              AI05_CONSENSUS_CLASS =
                "Consensus",

              AI06_SELECTED_FORM =
                "Selected Form",

              AI06_QUEUE_ORDER =
                "Queue Order",

              AI07_FINAL_MODEL_RELATIONSHIP =
                "Frozen Final Model"
            )


          names(out) <-
            unname(
              labels[
                wanted
              ]
            )


          out
        },
        striped = TRUE,
        bordered = TRUE,
        spacing = "xs"
        )


      # ------------------------------------------------------
      # Frozen final model + AI08 qualification
      # ------------------------------------------------------

      output$cr_ai09_final_model <-
        shiny::renderTable({

          tab <-
            .cr_ai09_read(
              "ai09_final_model_outcome.csv"
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          numeric_cols <-
            intersect(
              c(
                "DELTA_OBJF",
                "LRT_P_VALUE",
                "DELTA_AIC",
                "DELTA_BIC"
              ),
              names(tab)
            )


          for (nm in numeric_cols) {

            tab[[nm]] <-
              signif(
                suppressWarnings(
                  as.numeric(
                    tab[[nm]]
                  )
                ),
                5
              )
          }


          wanted <-
            intersect(
              c(
                "MODEL_ID",
                "COVARIATES",
                "MODEL_FORMS",
                "DELTA_OBJF",
                "LRT_P_VALUE",
                "DELTA_AIC",
                "DELTA_BIC",
                "GOF_STATUS",
                "AI08_QUALIFICATION_INTENSITY",
                "AI08_OVERALL_DISPOSITION",
                "AI08_ACCEPTABLE_COMPONENTS",
                "AI08_REQUIRED_COMPONENTS",
                "AI08_DECISION_AUTHORITY"
              ),
              names(tab)
            )


          out <-
            tab[
              ,
              wanted,
              drop = FALSE
            ]


          labels <-
            c(
              MODEL_ID =
                "Model",

              COVARIATES =
                "Frozen Relationship(s)",

              MODEL_FORMS =
                "Form",

              DELTA_OBJF =
                "ΔOBJF",

              LRT_P_VALUE =
                "LRT p-value",

              DELTA_AIC =
                "ΔAIC",

              DELTA_BIC =
                "ΔBIC",

              GOF_STATUS =
                "Development GOF",

              AI08_QUALIFICATION_INTENSITY =
                "Qualification Intensity",

              AI08_OVERALL_DISPOSITION =
                "AI08 Disposition",

              AI08_ACCEPTABLE_COMPONENTS =
                "Acceptable",

              AI08_REQUIRED_COMPONENTS =
                "Required",

              AI08_DECISION_AUTHORITY =
                "Decision Authority"
            )


          names(out) <-
            unname(
              labels[
                wanted
              ]
            )


          out
        },
        striped = TRUE,
        bordered = TRUE,
        spacing = "xs"
        )


      output$cr_ai09_final_interpretation <-
        shiny::renderUI({

          tab <-
            .cr_ai09_read(
              "ai09_final_model_outcome.csv"
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          model_id <-
            as.character(
              tab$MODEL_ID[1]
            )


          relationship <-
            as.character(
              tab$COVARIATES[1]
            )


          disposition <-
            as.character(
              tab$AI08_OVERALL_DISPOSITION[1]
            )


          intensity <-
            as.character(
              tab$AI08_QUALIFICATION_INTENSITY[1]
            )


          acceptable <-
            as.character(
              tab$AI08_ACCEPTABLE_COMPONENTS[1]
            )


          required <-
            as.character(
              tab$AI08_REQUIRED_COMPONENTS[1]
            )


          shiny::wellPanel(

            shiny::tags$b(
              paste(
                "Final workflow outcome:",
                model_id
              )
            ),

            shiny::tags$br(),

            shiny::tags$span(
              paste(
                relationship,
                "was frozen in AI07 for the current",
                "qualification cycle."
              )
            ),

            shiny::tags$br(),

            shiny::tags$span(
              paste(
                "AI08:",
                disposition,
                "|",
                intensity,
                "|",
                acceptable,
                "of",
                required,
                "required components acceptable."
              )
            ),

            shiny::tags$br(),
            shiny::tags$br(),

            shiny::tags$small(
              paste(
                "This reports the scientist-selected model",
                "qualified in the current workflow cycle.",
                "It is not a claim that unrun alternative",
                "AI07 combinations were inferior."
              ),
              class =
                "text-muted"
            )
          )
        })


      # ------------------------------------------------------
      # Provenance
      # ------------------------------------------------------

      output$cr_ai09_source_manifest <-
        shiny::renderTable({

          tab <-
            .cr_ai09_read(
              "ai09_ai_evidence_source_manifest.csv"
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          if (
            "ARTIFACT" %in%
              names(tab)
          ) {

            tab$ARTIFACT <-
              basename(
                tab$ARTIFACT
              )
          }


          wanted <-
            intersect(
              c(
                "STAGE",
                "ARTIFACT",
                "EXISTS"
              ),
              names(tab)
            )


          out <-
            tab[
              ,
              wanted,
              drop = FALSE
            ]


          labels <-
            c(
              STAGE =
                "Stage",

              ARTIFACT =
                "Artifact",

              EXISTS =
                "Available"
            )


          names(out) <-
            unname(
              labels[
                wanted
              ]
            )


          out
        },
        striped = TRUE,
        bordered = TRUE,
        spacing = "xs"
        )


      output$ai_source_status <-
        shiny::renderUI({

          snapshot <- ai_reporting()
          root <- ai_root()

          if (is.null(root)) {

            return(
              shiny::div(
                class = "clinical-note",
                paste(
                  "No AI09 comparison is available yet.",
                  "Complete AI09 in Tab 3 and export it to",
                  "Comparison / Reporting."
                )
              )
            )
          }


          if (!is.null(snapshot)) {

            shiny::div(
              class = "clinical-note",
              shiny::tags$b(
                "Exported reporting snapshot: "
              ),
              shiny::code(snapshot)
            )

          } else {

            shiny::div(
              class = "clinical-note",
              shiny::tags$b(
                "Direct AI09 preview: "
              ),
              shiny::code(root),
              shiny::tags$br(),
              paste(
                "This project has not yet been explicitly",
                "exported to Comparison / Reporting."
              )
            )
          }
        })


      output$ai_three_model <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            ai_root(),
            c(
              "ai09_three_model_comparison"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "AI09 three-model comparison not detected."
            )
          )

          .cr5_dt(x)
        })


      output$ai_effects <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            ai_root(),
            c(
              "ai09_covariate_effect_comparison",
              "ai07_covariate_effect"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "AI covariate-effect comparison not detected."
            )
          )

          .cr5_dt(x)
        })


      output$ai_qualification <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            ai_root(),
            c(
              "ai09_ai_qualification_summary",
              "ai08_npde_summary"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "AI qualification table not detected."
            )
          )

          .cr5_dt(x)
        })


      output$ai_decision <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            ai_root(),
            c(
              "ai09_final_decision_summary"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "AI09 final decision not detected."
            )
          )

          .cr5_dt(x)
        })


      output$ai_drop_one <-
        DT::renderDT({

          x <- .cr5_table_by_pattern(
            ai_root(),
            c(
              "ai09_liver_mets_drop_one_lrt",
              "drop_one"
            )
          )

          shiny::validate(
            shiny::need(
              !is.null(x),
              "No AI drop-one analysis detected."
            )
          )

          .cr5_dt(x)
        })


      # ------------------------------------------------------
      # Diagnostic comparison
      # ------------------------------------------------------

      diagnostic_file <- function(
          model) {

        .cr5_diag_path(
          app_root = app_root,
          project_name = project_name(),
          model = model,
          diagnostic =
            input$diag_comparison_type
        )
      }


      output$diag_availability <-
        shiny::renderUI({

          models <- c(
            "Classical",
            "SCM-Informed",
            "AI-Informed"
          )


          paths <- vapply(
            models,
            diagnostic_file,
            character(1)
          )


          available <- ifelse(
            nzchar(paths) &
              file.exists(paths),
            "AVAILABLE",
            "NOT AVAILABLE"
          )


          shiny::div(
            class = "clinical-note",

            shiny::tags$b(
              "Saved figure availability: "
            ),

            paste(
              paste0(
                models,
                " = ",
                available
              ),
              collapse = " | "
            )
          )
        })


      render_diagnostic_image <- function(
          model) {

        shiny::renderImage({

          path <- diagnostic_file(
            model
          )


          shiny::req(
            nzchar(path),
            file.exists(path)
          )


          list(
            src = path,
            contentType = "image/png",
            alt = paste(
              model,
              input$diag_comparison_type
            ),
            width = "100%"
          )

        },
        deleteFile = FALSE
        )
      }


      output$diag_classical <-
        render_diagnostic_image(
          "Classical"
        )


      output$diag_scm <-
        render_diagnostic_image(
          "SCM-Informed"
        )


      output$diag_ai <-
        render_diagnostic_image(
          "AI-Informed"
        )


      # ------------------------------------------------------
      # Quick comparison tables
      # ------------------------------------------------------

      quick_comparison_data <-
        shiny::reactive({

          type <- input$quick_comparison_type


          if (
            identical(
              type,
              "fit"
            )
          ) {

            return(
              .cr5_quick_fit_table(
                app_root,
                project_name()
              )
            )
          }


          if (
            identical(
              type,
              "evidence"
            )
          ) {

            return(
              .cr5_relationship_matrix(
                app_root,
                project_name()
              )
            )
          }


          .cr5_eta_shrinkage_table(
            app_root,
            project_name()
          )
        })


      output$quick_comparison_table <-
        DT::renderDT({

          x <- quick_comparison_data()

          shiny::validate(
            shiny::need(
              !is.null(x) &&
                nrow(x),
              "No comparison data are available."
            )
          )


          DT::datatable(
            x,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$download_quick_comparison <-
        shiny::downloadHandler(

          filename = function() {

            paste0(
              "cross_model_",
              input$quick_comparison_type,
              "_",
              .cr5_slug(
                project_name()
              ),
              ".csv"
            )
          },

          content = function(file) {

            utils::write.csv(
              quick_comparison_data(),
              file,
              row.names = FALSE
            )
          }
        )


      # ------------------------------------------------------
      # Explorer
      # ------------------------------------------------------

      explorer_root <- shiny::reactive({

        .cr5_source_root(
          app_root,
          project_name(),
          input$explorer_source
        )
      })


      explorer_choices <- shiny::reactive({

        .cr5_files(
          explorer_root(),
          input$explorer_type
        )
      })


      output$explorer_file_ui <-
        shiny::renderUI({

          choices <- explorer_choices()

          if (!length(choices)) {

            return(
              shiny::div(
                class = "clinical-note",
                "No matching saved artifacts detected."
              )
            )
          }

          shiny::selectInput(
            session$ns(
              "explorer_file"
            ),
            "Saved artifact",
            choices = choices
          )
        })


      selected_event <- shiny::eventReactive(
        input$view_selected,
        {

          input$explorer_file
        },
        ignoreInit = TRUE
      )


      output$explorer_status <-
        shiny::renderUI({

          path <- selected_event()

          if (
            is.null(path) ||
            !nzchar(path)
          ) {
            return(NULL)
          }

          shiny::div(
            class = "clinical-note",
            shiny::tags$b(
              "Selected artifact: "
            ),
            shiny::code(path)
          )
        })


      output$explorer_table <-
        DT::renderDT({

          shiny::req(
            identical(
              input$explorer_type,
              "table"
            )
          )

          path <- selected_event()

          shiny::req(
            path,
            file.exists(path)
          )

          x <- .cr5_read_csv(path)

          shiny::validate(
            shiny::need(
              !is.null(x),
              "Could not read selected table."
            )
          )

          .cr5_dt(x)
        })


      output$explorer_figure <-
        shiny::renderImage({

          shiny::req(
            identical(
              input$explorer_type,
              "figure"
            )
          )

          path <- selected_event()

          shiny::req(
            path,
            file.exists(path)
          )

          ext <- tolower(
            tools::file_ext(path)
          )

          mime <-
            if (
              ext %in%
                c(
                  "jpg",
                  "jpeg"
                )
            ) {
              "image/jpeg"
            } else {
              "image/png"
            }

          list(
            src = path,
            contentType = mime,
            alt = basename(path)
          )
        },
        deleteFile = FALSE
        )


      output$explorer_all <-
        shiny::renderUI({

          input$view_all

          if (
            input$view_all < 1L
          ) {
            return(NULL)
          }


          files <- explorer_choices()

          if (!length(files)) {

            return(
              shiny::div(
                class = "clinical-note",
                "No matching artifacts detected."
              )
            )
          }


          # Tables: show a compact manifest. Individual tables
          # remain selectable above to avoid rendering dozens of
          # large DT widgets simultaneously.

          if (
            identical(
              input$explorer_type,
              "table"
            )
          ) {

            manifest <- data.frame(
              Table = names(files),
              Path = unname(files),
              stringsAsFactors = FALSE
            )

            return(
              shiny::tagList(
                shiny::h4(
                  paste0(
                    "All saved tables (",
                    nrow(manifest),
                    ")"
                  )
                ),
                DT::DTOutput(
                  session$ns(
                    "explorer_all_table_manifest"
                  )
                )
              )
            )
          }


          # Figures: embed all images if base64enc is available.

          if (!requireNamespace(
            "base64enc",
            quietly = TRUE
          )) {

            return(
              shiny::div(
                class = "clinical-note",
                paste(
                  "View All figures requires package 'base64enc'.",
                  "Individual figure viewing remains available."
                )
              )
            )
          }


          images <- lapply(
            seq_along(files),
            function(i) {

              path <- unname(
                files[i]
              )

              ext <- tolower(
                tools::file_ext(path)
              )

              mime <-
                if (
                  ext %in%
                    c(
                      "jpg",
                      "jpeg"
                    )
                ) {
                  "image/jpeg"
                } else {
                  "image/png"
                }


              shiny::div(
                class = "section-card",

                shiny::h5(
                  names(files)[i]
                ),

                shiny::tags$img(
                  src = base64enc::dataURI(
                    file = path,
                    mime = mime
                  ),
                  style =
                    paste0(
                      "max-width:100%;",
                      "height:auto;"
                    )
                )
              )
            }
          )

          do.call(
            shiny::tagList,
            images
          )
        })


      output$explorer_all_table_manifest <-
        DT::renderDT({

          files <- explorer_choices()

          x <- data.frame(
            Table = names(files),
            Path = unname(files),
            stringsAsFactors = FALSE
          )

          .cr5_dt(x)
        })
      # ------------------------------------------------------
      # Model Export
      # ------------------------------------------------------

      model_export_result <-
        shiny::reactiveVal(
          NULL
        )


      shiny::observeEvent(
        input$generate_model_export,
        {

          result <- tryCatch(

            .me5_generate(
              app_root = app_root,
              project_name = project_name(),
              model_key = input$model_export_choice
            ),

            error = function(e) e
          )


          if (
            inherits(
              result,
              "error"
            )
          ) {

            model_export_result(
              NULL
            )

            shiny::showNotification(
              conditionMessage(
                result
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          model_export_result(
            result
          )


          shiny::showNotification(
            paste(
              result$model,
              "export package generated."
            ),
            type = "message",
            duration = 8
          )
        }
      )


      output$model_export_status <-
        shiny::renderText({

          x <- model_export_result()

          if (is.null(x)) {

            return(
              "No export package generated in this Shiny session."
            )
          }


          paste(
            x$status,
            "-",
            x$model,
            "-",
            x$output_dir
          )
        })


      output$model_export_summary <-
        DT::renderDT({

          x <- model_export_result()

          shiny::req(
            !is.null(x)
          )


          DT::datatable(
            x$summary,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$model_export_covariates <-
        DT::renderDT({

          x <- model_export_result()

          shiny::req(
            !is.null(x)
          )


          tab <- x$covariates


          if (!nrow(tab)) {

            tab <- data.frame(
              Status =
                "No covariate effects in Original Classical model.",
              stringsAsFactors = FALSE
            )
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$model_export_manifest <-
        DT::renderDT({

          x <- model_export_result()

          shiny::req(
            !is.null(x)
          )


          DT::datatable(
            x$manifest,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE
            ),
            class = "compact stripe hover"
          )
        })


      output$download_model_export <-
        shiny::downloadHandler(

          filename = function() {

            x <- model_export_result()

            if (is.null(x)) {

              return(
                "model_export.zip"
              )
            }


            basename(
              x$zip_path
            )
          },

          content = function(file) {

            x <- model_export_result()

            shiny::req(
              !is.null(x),
              file.exists(
                x$zip_path
              )
            )


            file.copy(
              x$zip_path,
              file,
              overwrite = TRUE
            )
          }
        )


    }
  )
}
