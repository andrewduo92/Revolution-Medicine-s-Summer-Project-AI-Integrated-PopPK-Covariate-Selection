# ============================================================
# AI Integration v0.5
# Stage-oriented execution workspace
#
# Scientific workflow:
#
# Classical Stage 05 ETA/Shrinkage
#             |
#             v
# AI01 subject ETA + covariate dataset
#        /              \
#       v                v
# AI02 XGBoost       AI04 SGNN
#       |
#       v
# AI03 SHAP
#        \              /
#         v            v
#          AI05 Consensus
#                 |
#                 v
#       AI06 Scientist Specification
#                 |
#                 v
#           AI07 NLME Refit
#                 |
#                 v
#         AI08 Qualification
#                 |
#                 v
#       AI09 Final Comparison
# ============================================================


# ------------------------------------------------------------
# Safe R string literal for background Rscript expressions
# ------------------------------------------------------------

.aiw_r_string <- function(x) {

  paste(
    deparse(
      as.character(x)[1]
    ),
    collapse = ""
  )
}


# ------------------------------------------------------------
# Generic backend launcher
# ------------------------------------------------------------

.aiw_backend_call <- function(
    app_root,
    backend_file,
    preferred_functions,
    arguments = list()) {

  path <- file.path(
    app_root,
    "R",
    backend_file
  )

  if (!file.exists(path)) {
    stop(
      "Backend file not found: ",
      path
    )
  }

  env <- new.env(
    parent = .GlobalEnv
  )

  sys.source(
    path,
    envir = env
  )

  available <- preferred_functions[
    vapply(
      preferred_functions,
      exists,
      logical(1),
      envir = env,
      mode = "function",
      inherits = FALSE
    )
  ]

  if (!length(available)) {

    all_functions <- ls(
      env,
      all.names = TRUE
    )

    run_functions <- all_functions[
      grepl(
        "^\\.ai[0-9]+.*run$",
        all_functions
      )
    ]

    if (length(run_functions) == 1L) {

      available <- run_functions

    } else {

      stop(
        paste(
          "Could not identify execution function in",
          backend_file
        )
      )
    }
  }

  fn <- get(
    available[1],
    envir = env,
    inherits = FALSE
  )

  formal_names <- names(
    formals(fn)
  )

  use_args <- arguments[
    names(arguments) %in%
      formal_names
  ]

  do.call(
    fn,
    use_args
  )
}


# ------------------------------------------------------------
# Classical Stage 05 AI source
# ------------------------------------------------------------

.aiw_latest_stage05_dataset <- function(
    app_root,
    project_name) {

  root <- file.path(
    app_root,
    "projects",
    .aiui_slug(project_name),
    "classical_poppk",
    "05_ETA_Shrinkage"
  )

  if (!dir.exists(root)) {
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

  preferred <- files[
    grepl(
      "subject.*level.*ai|subject.*eta|eta.*export",
      basename(files),
      ignore.case = TRUE
    )
  ]

  if (length(preferred)) {
    files <- preferred
  }

  info <- file.info(files)

  files[
    order(
      info$mtime,
      decreasing = TRUE
    )
  ][1]
}


# ------------------------------------------------------------
# Generic latest-stage result browser
# ------------------------------------------------------------

.aiw_stage_root <- function(
    app_root,
    project_name,
    stage_directory) {

  file.path(
    .aiui_ai_root(
      app_root,
      project_name
    ),
    stage_directory
  )
}


.aiw_latest_stage_run <- function(
    app_root,
    project_name,
    stage_directory) {

  root <- .aiw_stage_root(
    app_root,
    project_name,
    stage_directory
  )

  runs <- .aiui_run_dirs(
    root
  )

  if (!length(runs)) {
    return(NULL)
  }

  runs[1]
}


.aiw_csv_choices <- function(run_dir) {

  if (
    is.null(run_dir) ||
    !dir.exists(run_dir)
  ) {
    return(character())
  }

  files <- list.files(
    run_dir,
    recursive = TRUE,
    full.names = TRUE,
    pattern = "\\.csv$"
  )

  if (!length(files)) {
    return(character())
  }

  labels <- substring(
    files,
    nchar(run_dir) + 2L
  )

  stats::setNames(
    files,
    labels
  )
}


.aiw_manifest <- function(run_dir) {

  if (
    is.null(run_dir) ||
    !dir.exists(run_dir)
  ) {

    return(
      data.frame(
        File = character(),
        Size_KB = numeric(),
        stringsAsFactors = FALSE
      )
    )
  }

  files <- list.files(
    run_dir,
    recursive = TRUE,
    full.names = TRUE
  )

  info <- file.info(files)

  files <- files[
    !is.na(info$isdir) &
      !info$isdir
  ]

  if (!length(files)) {

    return(
      data.frame(
        File = character(),
        Size_KB = numeric(),
        stringsAsFactors = FALSE
      )
    )
  }

  data.frame(
    File =
      substring(
        files,
        nchar(run_dir) + 2L
      ),
    Size_KB =
      round(
        file.info(files)$size /
          1024,
        1
      ),
    stringsAsFactors = FALSE
  )
}


# ------------------------------------------------------------
# Stage browser UI
# ------------------------------------------------------------

.aiw_browser_ui <- function(
    ns,
    prefix) {

  shiny::tagList(

    shiny::fluidRow(

      shiny::column(
        width = 5,
        shiny::uiOutput(
          ns(
            paste0(
              prefix,
              "_selector"
            )
          )
        )
      ),

      shiny::column(
        width = 7,
        shiny::verbatimTextOutput(
          ns(
            paste0(
              prefix,
              "_run_path"
            )
          )
        )
      )
    ),

    DT::DTOutput(
      ns(
        paste0(
          prefix,
          "_preview"
        )
      )
    ),

    shiny::br(),

    shiny::tags$details(
      shiny::tags$summary(
        "Output manifest"
      ),

      DT::DTOutput(
        ns(
          paste0(
            prefix,
            "_manifest"
          )
        )
      )
    )
  )
}




# ============================================================
# AI evidence-chart helpers
#
# Display layer only.
# Reads existing saved AI artifacts.
# Does not run or refit any model.
# ============================================================


.aiw_latest_saved_run <- function(
    app_root,
    project_name,
    stage_dir,
    required_rel = NULL) {

  root <- .aiw_stage_root(
    app_root,
    project_name,
    stage_dir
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


  info <- file.info(runs)


  runs <- runs[
    order(
      info$mtime,
      decreasing = TRUE,
      na.last = TRUE
    )
  ]


  if (
    is.null(required_rel) ||
    !length(required_rel) ||
    !nzchar(required_rel)
  ) {
    return(runs[[1]])
  }


  for (run in runs) {

    candidate <- file.path(
      run,
      required_rel
    )


    if (file.exists(candidate)) {
      return(run)
    }
  }


  NULL
}



.aiw_read_saved_csv <- function(path) {

  if (
    is.null(path) ||
    !length(path) ||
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
    error = function(e) {
      NULL
    }
  )
}



.aiw_empty_plot <- function(message) {

  graphics::plot.new()

  graphics::text(
    0.5,
    0.5,
    message,
    cex = 1.05
  )

  invisible(NULL)
}



.aiw_ranked_barplot <- function(
    tab,
    value_col,
    label_col,
    rank_col = NULL,
    title = "",
    xlab = "",
    top_n = 12) {

  needed <- c(
    value_col,
    label_col
  )


  if (
    is.null(tab) ||
    !nrow(tab) ||
    !all(needed %in% names(tab))
  ) {

    .aiw_empty_plot(
      "No saved results available."
    )

    return(
      invisible(NULL)
    )
  }


  d <- tab


  d[[value_col]] <- suppressWarnings(
    as.numeric(
      d[[value_col]]
    )
  )


  keep <- (
    is.finite(d[[value_col]]) &
    !is.na(d[[label_col]]) &
    nzchar(
      as.character(
        d[[label_col]]
      )
    )
  )


  d <- d[
    keep,
    ,
    drop = FALSE
  ]


  if (!nrow(d)) {

    .aiw_empty_plot(
      "No values available for this target."
    )

    return(
      invisible(NULL)
    )
  }


  if (
    !is.null(rank_col) &&
    rank_col %in% names(d)
  ) {

    d[[rank_col]] <- suppressWarnings(
      as.numeric(
        d[[rank_col]]
      )
    )


    d <- d[
      order(
        d[[rank_col]],
        -d[[value_col]],
        na.last = TRUE
      ),
      ,
      drop = FALSE
    ]

  } else {

    d <- d[
      order(
        -d[[value_col]]
      ),
      ,
      drop = FALSE
    ]
  }


  d <- utils::head(
    d,
    top_n
  )


  d <- d[
    order(
      d[[value_col]]
    ),
    ,
    drop = FALSE
  ]


  values <- d[[value_col]]

  labels <- as.character(
    d[[label_col]]
  )


  xmax <- max(
    values,
    na.rm = TRUE
  )


  if (
    !is.finite(xmax) ||
    xmax <= 0
  ) {
    xmax <- 1
  }


  old_par <- graphics::par(
    no.readonly = TRUE
  )


  on.exit(
    graphics::par(old_par),
    add = TRUE
  )


  graphics::par(
    mar = c(
      5,
      11,
      4,
      4
    )
  )


  mids <- graphics::barplot(
    values,
    names.arg = labels,
    horiz = TRUE,
    las = 1,
    xlim = c(
      0,
      xmax * 1.35
    ),
    border = NA,
    xlab = xlab,
    main = title
  )


  annotation <- sprintf(
    "%.3f",
    values
  )


  if (
    !is.null(rank_col) &&
    rank_col %in% names(d)
  ) {

    ranks <- d[[rank_col]]


    annotation <- ifelse(
      is.finite(ranks),

      sprintf(
        "%.3f   Rank %s",
        values,
        format(
          ranks,
          trim = TRUE,
          scientific = FALSE
        )
      ),

      sprintf(
        "%.3f",
        values
      )
    )
  }


  graphics::text(
    x = values + xmax * 0.02,
    y = mids,
    labels = annotation,
    adj = 0,
    cex = 0.82
  )


  invisible(NULL)
}



.aiw_plot_sgnn_v3 <- function(
    final_tab,
    stage1_tab,
    target,
    top_n = 12) {

  required_final <- c(
    "TARGET",
    "FEATURE",
    "FEATURE_TYPE",
    "POPULATION_SELECTION_FREQUENCY"
  )


  if (
    is.null(final_tab) ||
    !nrow(final_tab) ||
    !all(
      required_final %in%
        names(final_tab)
    )
  ) {

    .aiw_empty_plot(
      "No SGNN V3 final evidence available."
    )

    return(
      invisible(NULL)
    )
  }


  d <- final_tab[
    toupper(
      as.character(
        final_tab$FEATURE_TYPE
      )
    ) == "MAIN" &
      as.character(
        final_tab$TARGET
      ) == target,
    ,
    drop = FALSE
  ]


  if (!nrow(d)) {

    .aiw_empty_plot(
      paste(
        "No SGNN V3 results for",
        target
      )
    )

    return(
      invisible(NULL)
    )
  }


  d$POP_STABILITY <- suppressWarnings(
    as.numeric(
      d$POPULATION_SELECTION_FREQUENCY
    )
  )


  # ----------------------------------------------------------
  # Feature label
  # ----------------------------------------------------------

  if (
    "SOURCE_FEATURE" %in%
      names(d)
  ) {

    d$DISPLAY_FEATURE <- as.character(
      d$SOURCE_FEATURE
    )

  } else {

    d$DISPLAY_FEATURE <- as.character(
      d$FEATURE
    )
  }


  bad_label <- (
    is.na(d$DISPLAY_FEATURE) |
    !nzchar(d$DISPLAY_FEATURE)
  )


  d$DISPLAY_FEATURE[bad_label] <-
    as.character(
      d$FEATURE[bad_label]
    )


  # ----------------------------------------------------------
  # Stage 1 gate statistics
  # ----------------------------------------------------------

  d$MEAN_GATE_SCORE <- NA_real_
  d$SD_GATE_SCORE <- NA_real_
  d$MEDIAN_RANK <- NA_real_


  if (
    !is.null(stage1_tab) &&
    nrow(stage1_tab) &&
    all(
      c(
        "TARGET",
        "FEATURE"
      ) %in%
        names(stage1_tab)
    )
  ) {

    final_key <- paste(
      d$TARGET,
      d$FEATURE,
      sep = "||"
    )


    stage1_key <- paste(
      stage1_tab$TARGET,
      stage1_tab$FEATURE,
      sep = "||"
    )


    hit <- match(
      final_key,
      stage1_key
    )


    if (
      "MEAN_GATE_SCORE" %in%
        names(stage1_tab)
    ) {

      d$MEAN_GATE_SCORE <-
        suppressWarnings(
          as.numeric(
            stage1_tab$MEAN_GATE_SCORE[
              hit
            ]
          )
        )
    }


    if (
      "SD_GATE_SCORE" %in%
        names(stage1_tab)
    ) {

      d$SD_GATE_SCORE <-
        suppressWarnings(
          as.numeric(
            stage1_tab$SD_GATE_SCORE[
              hit
            ]
          )
        )
    }


    if (
      "MEDIAN_RANK" %in%
        names(stage1_tab)
    ) {

      d$MEDIAN_RANK <-
        suppressWarnings(
          as.numeric(
            stage1_tab$MEDIAN_RANK[
              hit
            ]
          )
        )
    }
  }


  # ----------------------------------------------------------
  # Final SGNN evidence class
  # ----------------------------------------------------------

  if (
    "V3_CLASS" %in%
      names(d)
  ) {

    d$V3_DISPLAY_CLASS <-
      as.character(
        d$V3_CLASS
      )

  } else if (
    "EVIDENCE_CLASS" %in%
      names(d)
  ) {

    d$V3_DISPLAY_CLASS <-
      as.character(
        d$EVIDENCE_CLASS
      )

  } else {

    d$V3_DISPLAY_CLASS <- ""
  }


  # ----------------------------------------------------------
  # Order strongest stability first
  # ----------------------------------------------------------

  d <- d[
    order(
      -d$POP_STABILITY,
      -d$MEAN_GATE_SCORE,
      na.last = TRUE
    ),
    ,
    drop = FALSE
  ]


  d <- utils::head(
    d,
    top_n
  )


  d <- d[
    rev(
      seq_len(
        nrow(d)
      )
    ),
    ,
    drop = FALSE
  ]


  old_par <- graphics::par(
    no.readonly = TRUE
  )


  on.exit(
    graphics::par(old_par),
    add = TRUE
  )


  graphics::par(
    mfrow = c(
      1,
      2
    ),
    mar = c(
      5,
      10,
      4,
      3
    )
  )


  # ==========================================================
  # Panel 1
  # Population selection stability
  # ==========================================================

  stability <- d$POP_STABILITY

  stability[
    !is.finite(stability)
  ] <- 0


  mids1 <- graphics::barplot(
    stability,
    names.arg =
      d$DISPLAY_FEATURE,
    horiz = TRUE,
    las = 1,
    xlim = c(
      0,
      1.28
    ),
    border = NA,
    xlab =
      "Population selection frequency",
    main =
      paste(
        "SGNN Population Stability -",
        target
      )
  )


  graphics::abline(
    v = 0.70,
    lty = 2,
    lwd = 2
  )


  class_label <- paste0(
    sprintf(
      "%.2f",
      stability
    ),
    "  ",
    d$V3_DISPLAY_CLASS
  )


  graphics::text(
    x = pmin(
      stability + 0.025,
      1.04
    ),
    y = mids1,
    labels = class_label,
    adj = 0,
    cex = 0.77
  )


  # ==========================================================
  # Panel 2
  # Stage 1 gate-score mean +/- SD
  # ==========================================================

  gate_mean <- d$MEAN_GATE_SCORE

  gate_sd <- d$SD_GATE_SCORE


  gate_mean[
    !is.finite(gate_mean)
  ] <- 0


  gate_sd[
    !is.finite(gate_sd)
  ] <- 0


  lower <- pmax(
    0,
    gate_mean - gate_sd
  )


  upper <- pmin(
    1,
    gate_mean + gate_sd
  )


  mids2 <- graphics::barplot(
    gate_mean,
    names.arg =
      d$DISPLAY_FEATURE,
    horiz = TRUE,
    las = 1,
    xlim = c(
      0,
      1.20
    ),
    border = NA,
    xlab =
      "Mean SGNN gate score",
    main =
      paste(
        "SGNN Gate Score +/- SD -",
        target
      )
  )


  graphics::segments(
    x0 = lower,
    y0 = mids2,
    x1 = upper,
    y1 = mids2,
    lwd = 1.5
  )


  graphics::segments(
    x0 = lower,
    y0 = mids2 - 0.10,
    x1 = lower,
    y1 = mids2 + 0.10
  )


  graphics::segments(
    x0 = upper,
    y0 = mids2 - 0.10,
    x1 = upper,
    y1 = mids2 + 0.10
  )


  graphics::text(
    x = pmin(
      upper + 0.025,
      1.02
    ),
    y = mids2,
    labels = sprintf(
      "%.2f +/- %.2f",
      gate_mean,
      gate_sd
    ),
    adj = 0,
    cex = 0.77
  )


  invisible(NULL)
}




# ------------------------------------------------------------
# AI04 live runtime status
# ------------------------------------------------------------

.aiw_ai04_runtime_status <- function(
    app_root,
    project_name) {

  root <- .aiw_stage_root(
    app_root,
    project_name,
    "04_SGNN"
  )

  launcher_log <- file.path(
    root,
    "ui_ai04_full_launcher.log"
  )

  started_file <- file.path(
    root,
    "ui_ai04_full_started.txt"
  )

  started_time <- NA_real_

  if (file.exists(started_file)) {

    started_time <- as.numeric(
      file.info(started_file)$mtime
    )
  }


  # Find the newest SGNN execution log that belongs to
  # the current UI-launched run.

  execution_logs <- character()

  if (dir.exists(root)) {

    execution_logs <- list.files(
      root,
      recursive = TRUE,
      full.names = TRUE,
      pattern = "^ai04_execution[.]log$"
    )
  }


  execution_log <- ""

  if (length(execution_logs)) {

    mtimes <- as.numeric(
      file.info(execution_logs)$mtime
    )

    keep <- rep(
      TRUE,
      length(execution_logs)
    )

    if (is.finite(started_time)) {

      keep <- mtimes >=
        (
          started_time -
            5
        )
    }

    candidates <- execution_logs[
      keep
    ]

    if (length(candidates)) {

      candidate_mtimes <- as.numeric(
        file.info(candidates)$mtime
      )

      execution_log <- candidates[
        which.max(
          candidate_mtimes
        )
      ]
    }
  }


  log_path <-
    if (
      nzchar(execution_log) &&
      file.exists(execution_log)
    ) {

      execution_log

    } else if (
      file.exists(launcher_log)
    ) {

      launcher_log

    } else {

      ""
    }


  if (!nzchar(log_path)) {

    return(
      list(
        status = NULL,
        detail = "",
        log_path = "",
        lines = character()
      )
    )
  }


  lines <- readLines(
    log_path,
    warn = FALSE
  )

  launcher_lines <-
    if (file.exists(launcher_log)) {

      readLines(
        launcher_log,
        warn = FALSE
      )

    } else {

      character()
    }


  all_lines <- c(
    lines,
    launcher_lines
  )

  joined <- paste(
    all_lines,
    collapse = "\n"
  )


  # Completed full run.

  complete <- grepl(
    "\\[SGNN V3\\] completed|===== AI04 FULL STATUS =====",
    joined
  )


  if (complete) {

    return(
      list(
        status = "COMPLETE",
        detail = "Full SGNN run complete",
        log_path = log_path,
        lines = lines
      )
    )
  }


  # Launcher/backend error.

  failed <- grepl(
    "Execution halted|Error:|Error in |Traceback",
    joined
  )


  if (failed) {

    error_lines <- grep(
      "Error|Execution halted|Traceback",
      all_lines,
      value = TRUE
    )

    detail <-
      if (length(error_lines)) {

        tail(
          error_lines,
          1
        )

      } else {

        "SGNN execution stopped with an error."
      }


    return(
      list(
        status = "ERROR",
        detail = detail,
        log_path = log_path,
        lines = lines
      )
    )
  }


  # Get latest real x/y SGNN counter.

  progress_lines <- grep(
    "[0-9]+[[:space:]]*/[[:space:]]*[0-9]+",
    lines,
    value = TRUE
  )


  detail <-
    if (length(progress_lines)) {

      tail(
        progress_lines,
        1
      )

    } else {

      "SGNN process launched; waiting for first progress counter..."
    }


  list(
    status = "IN PROGRESS",
    detail = detail,
    log_path = log_path,
    lines = lines
  )
}


# ============================================================
# UI
# ============================================================

ai_integration_workspace_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    shiny::div(
      class = "section-card",

      shiny::fluidRow(

        shiny::column(
          width = 7,

          shiny::h3(
            "3 AI Integration"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "The AI workflow starts from subject-level",
              "ETA estimates and configured covariates generated",
              "from the completed Classical PopPK workflow."
            )
          )
        ),

        shiny::column(
          width = 3,

          shiny::h4(
            "Working project"
          ),

          shiny::strong(
            shiny::textOutput(
              ns("project_label"),
              inline = TRUE
            )
          )
        ),

        shiny::column(
          width = 2,

          shiny::br(),

          shiny::actionButton(
            ns("refresh"),
            "Reload Saved Results"
          )
        )
      )
    ),


    shiny::div(
      class = "section-card",

      shiny::h4(
        "AI Workflow"
      ),

      shiny::p(
        class = "subtle",
        paste(
          "Completed stages are restored automatically from",
          "the active project's saved artifacts and do not",
          "need to be rerun."
        )
      ),

      shiny::uiOutput(
        ns("stage_cards")
      )
    ),


    shiny::div(
      class = "section-card",

      shiny::tabsetPanel(
        id = ns("stage_tabs"),
        type = "hidden",


        # ====================================================
        # AI01
        # ====================================================

        shiny::tabPanel(
          "01 AI Dataset",

          shiny::br(),

          shiny::h3(
            "AI01 — Subject-Level ETA + Covariate Dataset"
          ),

          shiny::p(
            paste(
              "AI01 is the bridge from Classical Stage 05",
              "ETA / Shrinkage into the machine-learning workflow."
            )
          ),

          shiny::div(
            class = "clinical-note",

            shiny::tags$b(
              "Classical Stage 05 source"
            ),

            shiny::tags$br(),

            shiny::verbatimTextOutput(
              ns("stage05_source")
            )
          ),

          shiny::br(),

          shiny::actionButton(
            ns("run_ai01"),
            "Generate AI01 Dataset",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          .aiw_browser_ui(
            ns,
            "ai01"
          )
        ),


        # ====================================================
        # AI02
        # ====================================================

        shiny::tabPanel(
          "02 XGBoost",

          shiny::br(),

          shiny::h3(
            "AI02 — XGBoost Covariate Screening"
          ),

          shiny::p(
            paste(
              "XGBoost predicts ETA_CL and ETA_VC from the",
              "AI01 subject-level covariate matrix and ranks",
              "candidate covariates."
            )
          ),

          shiny::actionButton(
            ns("run_ai02"),
            "Run XGBoost",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          .aiw_browser_ui(
            ns,
            "ai02"
          ),

          shiny::hr(),

          shiny::h4(
            "XGBoost Covariate Importance"
          ),

          shiny::p(
            paste(
              "Horizontal bars show saved AI02",
              "source-covariate importance.",
              "Rank and importance are displayed",
              "without rerunning XGBoost."
            )
          ),

          shiny::selectInput(
            ns("ai02_plot_target"),
            "Target",
            choices = c(
              "ETA_CL",
              "ETA_VC"
            ),
            selected = "ETA_CL",
            width = "220px"
          ),

          shiny::plotOutput(
            ns("ai02_importance_plot"),
            height = "520px"
          )
        ),


        # ====================================================
        # AI03
        # ====================================================

        shiny::tabPanel(
          "03 XGB + SHAP",

          shiny::br(),

          shiny::h3(
            "AI03 — SHAP Interpretation"
          ),

          shiny::p(
            paste(
              "SHAP explains the exact AI02 XGBoost models.",
              "It provides covariate ranking, relationship shape,",
              "threshold hypotheses, and exploratory interactions."
            )
          ),

          shiny::actionButton(
            ns("run_ai03"),
            "Run XGBoost + SHAP",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::uiOutput(
            ns("ai03_progress")
          ),

          shiny::verbatimTextOutput(
            ns("ai03_live_log")
          ),

          shiny::br(),

          .aiw_browser_ui(
            ns,
            "ai03"
          ),

          shiny::hr(),

          shiny::h4(
            "XGBoost + SHAP Covariate Evidence"
          ),

          shiny::p(
            paste(
              "Horizontal bars show saved mean absolute SHAP",
              "contribution for each source covariate.",
              "SHAP values explain the exact AI02 XGBoost models.",
              "Rank and mean absolute SHAP value are displayed",
              "without rerunning XGBoost or SHAP."
            )
          ),

          shiny::selectInput(
            ns("ai03_plot_target"),
            "Target",
            choices = c(
              "ETA_CL",
              "ETA_VC"
            ),
            selected = "ETA_CL",
            width = "220px"
          ),

          shiny::plotOutput(
            ns("ai03_shap_plot"),
            height = "540px"
          )
        ),


        # ====================================================
        # AI04
        # ====================================================

        shiny::tabPanel(
          "04 SGNN",

          shiny::br(),

          shiny::h3(
            "AI04 — SGNN V3.0.1"
          ),

          shiny::div(
            class = "clinical-note",

            shiny::tags$b(
              "Integration / Testing"
            ),

            shiny::tags$br(),

            paste(
              "The integrated SGNN V3 workflow inherits frozen",
              "V2.x scientific settings, but V3 orchestration and",
              "generic encoding still require oracle-regression",
              "revalidation before production-validation labeling."
            )
          ),

          shiny::br(),

          shiny::fluidRow(

            shiny::column(
              3,

              shiny::actionButton(
                ns("run_ai04_prepare"),
                "Prepare Only"
              )
            ),

            shiny::column(
              3,

              shiny::actionButton(
                ns("run_ai04_smoke"),
                "Run Smoke"
              )
            ),

            shiny::column(
              4,

              shiny::actionButton(
                ns("run_ai04_full"),
                "Launch Full SGNN",
                class = "btn-primary"
              )
            )
          ),

          shiny::br(),

          shiny::uiOutput(
            ns("ai04_progress")
          ),

          shiny::verbatimTextOutput(
            ns("ai04_launcher_status")
          ),

          shiny::br(),

          .aiw_browser_ui(
            ns,
            "ai04"
          ),

          shiny::hr(),

          shiny::h4(
            "SGNN V3 Main-Effect Evidence"
          ),

          shiny::p(
            paste(
              "Population selection frequency summarizes",
              "SGNN V3 population stability.",
              "The dashed 0.70 line marks the population",
              "stability criterion.",
              "The second panel shows Stage 1 mean gate",
              "score plus or minus SD.",
              "Final ROBUST, UNCERTAIN, or NOT_SUPPORTED",
              "classification comes from saved SGNN V3",
              "final evidence."
            )
          ),

          shiny::selectInput(
            ns("ai04_plot_target"),
            "Target",
            choices = c(
              "ETA_CL",
              "ETA_VC"
            ),
            selected = "ETA_CL",
            width = "220px"
          ),

          shiny::plotOutput(
            ns("ai04_sgnn_plot"),
            height = "680px"
          )
        ),


        # ====================================================
        # AI05
        # ====================================================

        shiny::tabPanel(
          "05 Consensus",

          shiny::br(),

          shiny::h3(
            "AI05 — Evidence Consensus"
          ),

          shiny::p(
            paste(
              "XGBoost and SHAP are treated as one tree-model",
              "evidence family. SGNN provides an independent",
              "second evidence family."
            )
          ),

          shiny::actionButton(
            ns("run_ai05"),
            "Run Consensus",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          .aiw_browser_ui(
            ns,
            "ai05"
          ),

          shiny::hr(),

          shiny::h4(
            "Consensus Evidence Charts"
          ),

          shiny::p(
            paste(
              "These figures summarize the saved evidence used",
              "for AI-assisted covariate review.",
              "XGBoost and SHAP represent the tree-model",
              "evidence family, while SGNN provides an",
              "independent evidence family."
            )
          ),

          shiny::selectInput(
            ns("ai05_plot_target"),
            "Target",
            choices = c(
              "ETA_CL",
              "ETA_VC"
            ),
            selected = "ETA_CL",
            width = "220px"
          ),

          shiny::hr(),

          shiny::h4(
            "XGBoost Importance"
          ),

          shiny::p(
            paste(
              "Bars show saved XGBoost source-covariate",
              "importance with the corresponding rank."
            )
          ),

          shiny::plotOutput(
            ns("ai05_xgb_plot"),
            height = "520px"
          ),

          shiny::hr(),

          shiny::h4(
            "SHAP Contribution"
          ),

          shiny::p(
            paste(
              "Bars show mean absolute SHAP contribution",
              "for the selected target with SHAP rank."
            )
          ),

          shiny::plotOutput(
            ns("ai05_shap_plot"),
            height = "520px"
          ),

          shiny::hr(),

          shiny::h4(
            "SGNN V3 Evidence"
          ),

          shiny::p(
            paste(
              "The SGNN evidence figure contains two panels.",
              "Population selection frequency is shown with",
              "the 0.70 stability criterion.",
              "The second panel shows Stage 1 mean gate score",
              "plus or minus SD.",
              "The SD reflects gate-score variability and is",
              "not itself a statistical significance threshold.",
              "Final ROBUST, UNCERTAIN, or NOT_SUPPORTED",
              "classification comes from SGNN V3 final evidence."
            )
          ),

          shiny::plotOutput(
            ns("ai05_sgnn_plot"),
            height = "680px"
          )
        ),


        # ====================================================
        # AI06
        # ====================================================

        shiny::tabPanel(
          "06 Specification",

          shiny::br(),

          shiny::h3(
            "AI06 — User-Selected Covariates for NLME Analysis"
          ),

          shiny::br(),

          shiny::h4(
            "Evidence Review"
          ),

          shiny::p(
            paste(
              "Review the strongest covariate evidence before",
              "building the NLME evaluation queue.",
              "XGBoost and SHAP are displayed separately for",
              "interpretation but remain one tree-model",
              "evidence family in the consensus logic."
            )
          ),

                    shiny::selectInput(
            ns("ai06_evidence_target"),
            "Evidence target",
            choices = c(
              "ETA_CL",
              "ETA_VC"
            ),
            selected = "ETA_CL",
            width = "220px"
          ),

          shiny::br(),

shiny::fluidRow(

            shiny::column(
              width = 6,

              shiny::h4(
                "Classical SCM — Top 5 Controlled Screen"
              ),

              DT::DTOutput(
                ns("ai06_scm_top5")
              )
            ),

            shiny::column(
              width = 6,

              shiny::h4(
                "XGBoost — Top 5"
              ),

              DT::DTOutput(
                ns("ai06_xgb_top5")
              )
            )
          ),

          shiny::br(),

          shiny::fluidRow(

            shiny::column(
              width = 6,

              shiny::h4(
                "XGBoost + SHAP — Top 5"
              ),

              DT::DTOutput(
                ns("ai06_shap_top5")
              )
            ),

            shiny::column(
              width = 6,

              shiny::h4(
                "SGNN V3 — Top 5"
              ),

              DT::DTOutput(
                ns("ai06_sgnn_top5")
              )
            )
          ),

          shiny::hr(),


          shiny::h4(
            "Consensus Candidate Selection"
          ),

          shiny::p(
            paste(
              "Select covariates from the consensus evidence for",
              "formal NLME evaluation.",
              "Evidence prioritizes candidates, but the scientist",
              "determines which relationships advance to nlmixr2",
              "testing."
            )
          ),

          shiny::actionButton(
            ns("create_ai06"),
            "Load Consensus Candidates"
          ),

          shiny::br(),
          shiny::br(),

          shiny::selectInput(
            ns("candidate"),
            "Candidate relationship",
            choices = character()
          ),

          shiny::fluidRow(

            shiny::column(
              width = 4,

              shiny::checkboxInput(
                ns("include"),
                "Add to NLME evaluation",
                FALSE
              )
            ),

            shiny::column(
              width = 8,

              shiny::radioButtons(
                ns("ai06_spec_mode"),
                "Model specification",
                choices = c(
                  "Standard" = "STANDARD",
                  "Custom / Advanced" = "CUSTOM"
                ),
                selected = "STANDARD",
                inline = TRUE
              )
            )
          ),

          shiny::uiOutput(
            ns("ai06_model_spec_ui")
          ),

          shiny::br(),

          shiny::textAreaInput(
            ns("rationale"),
            "Scientist rationale (user input)",
            "",
            width = "100%",
            rows = 3,
            placeholder = paste(
              "Document why this covariate should or should not",
              "advance to formal NLME testing."
            )
          ),

          shiny::br(),

          shiny::actionButton(
            ns("save_candidate"),
            "Save Candidate Decision"
          ),

          shiny::br(),
          shiny::br(),

          shiny::hr(),

          shiny::h4(
            "Selected NLME Candidates"
          ),

          shiny::p(
            paste(
              "Candidates marked 'Add to NLME evaluation'",
              "will appear in this scientist-selected queue.",
              "The ordered cumulative NLME test plan will be",
              "created from this queue before AI07."
            )
          ),

          DT::DTOutput(
            ns("ai06_selected_queue")
          ),

          shiny::br(),

          shiny::h5(
            "Queue Order"
          ),

          shiny::p(
            paste(
              "Choose a selected candidate and adjust its",
              "position in the NLME evaluation waiting list."
            )
          ),

          shiny::selectInput(
            ns("ai06_queue_candidate"),
            "Queue candidate",
            choices = character(),
            width = "420px"
          ),

          shiny::actionButton(
            ns("ai06_queue_up"),
            "Move Up"
          ),

          shiny::actionButton(
            ns("ai06_queue_down"),
            "Move Down"
          ),

          shiny::actionButton(
            ns("ai06_queue_remove"),
            "Remove from Queue"
          ),

          shiny::br(),
          shiny::br(),

          shiny::actionButton(
            ns("finalize_ai06"),
            "Finalize AI06",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::p(
            "Detailed AI06 audit artifacts are preserved automatically when AI06 is finalized.",
            class = "text-muted"
          )
        ),


        # ====================================================
        # AI07
        # ====================================================

        shiny::tabPanel(
          "07 NLME Refit",

          shiny::br(),

          shiny::h3(
            "AI07 — AI-Informed NLME Candidate Evaluation"
          ),

          shiny::p(
            paste(
              "AI07 evaluates the scientist-finalized AI06",
              "covariates one NLME model at a time.",
              "Single-effect models are compared with the base",
              "model, followed by an ordered cumulative sequence."
            )
          ),

          shiny::wellPanel(

            shiny::tags$b(
              "Development principle"
            ),

            shiny::tags$br(),

            shiny::tags$span(
              paste(
                "Covariates are not automatically retained.",
                "Each candidate model will be fitted and reviewed",
                "using objective-function change, information",
                "criteria, parameter behavior, and diagnostics."
              )
            )
          ),

          shiny::h4(
            "Finalized AI06 Covariate Queue"
          ),

          DT::DTOutput(
            ns("ai07_ai06_queue")
          ),

          shiny::br(),

          shiny::h4(
            "NLME Model Evaluation Plan"
          ),

          shiny::p(
            paste(
              "Single-effect models test each selected covariate",
              "against the base model.",
              "Cumulative models then follow the scientist-defined",
              "AI06 queue order."
            )
          ),

          DT::DTOutput(
            ns("ai07_model_plan")
          ),

          shiny::br(),

          shiny::actionButton(
            ns("ai07_initialize_campaign"),
            "Initialize AI07 Campaign",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::h4(
            "Model Execution Selection"
          ),

          shiny::p(
            paste(
              "Choose one candidate model for an individual run",
              "or construct a sequential queue of candidate models.",
              "Queued models will execute one at a time."
            )
          ),

          shiny::radioButtons(
            ns("ai07_execution_mode"),
            "Execution mode",
            choices =
              c(
                "Run one model" =
                  "SINGLE",
                "Run selected queue sequentially" =
                  "QUEUE"
              ),
            selected =
              "SINGLE",
            inline =
              TRUE
          ),

          shiny::uiOutput(
            ns("ai07_execution_selector_ui")
          ),

          shiny::actionButton(
            ns("ai07_save_execution_queue"),
            "Save Run Selection",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::h5(
            "Saved Execution Queue"
          ),

          DT::DTOutput(
            ns("ai07_execution_queue_preview")
          ),

          shiny::br(),

          shiny::fluidRow(

            shiny::column(
              3,

              shiny::actionButton(
                ns("ai07_run_next_model"),
                "Run Next Model",
                class = "btn-primary"
              )
            ),

            shiny::column(
              4,

              shiny::actionButton(
                ns("ai07_run_entire_queue"),
                "Run Entire Saved Queue"
              )
            )
          ),

          shiny::br(),

          shiny::tags$p(
            paste(
              "Run Next Model executes only the first remaining",
              "model in the saved selection.",
              "Run Entire Saved Queue executes all remaining",
              "models sequentially, never in parallel."
            ),
            class = "text-muted"
          ),

          shiny::wellPanel(

            shiny::tags$b(
              "Execution rules"
            ),

            shiny::tags$br(),

            shiny::tags$span(
              paste(
                "M0 is the common SCM-compatible base reference",
                "and is fitted or reused automatically.",
                "Queue execution follows the model-plan order.",
                "Cumulative models require their defined parent",
                "model to be completed first."
              )
            ),

            shiny::tags$br(),

            shiny::tags$small(
              paste(
                "Saving a run selection does not fit any model.",
                "Actual NLME execution will be connected next."
              )
            )
          ),

          shiny::br(),

          shiny::hr(),

          shiny::h4(
            "AI07 Persistent Run Workspace"
          ),

          shiny::p(
            paste(
              "This table is saved to disk and will retain",
              "the status and results of each individual NLME",
              "candidate model as the campaign progresses."
            )
          ),

          DT::DTOutput(
            ns("ai07_campaign_summary")
          ),

          shiny::br(),

          shiny::hr(),

          shiny::h4(
            "Final AI07 Model Selection"
          ),

          shiny::p(
            paste(
              "Choose one completed AI07 model to freeze as the",
              "final AI-informed NLME model for independent AI08",
              "qualification."
            )
          ),

          shiny::selectInput(
            ns("ai07_final_model"),
            "Final model for AI08",
            choices =
              character()
          ),

          shiny::textAreaInput(
            ns("ai07_final_rationale"),
            "Scientist rationale",
            rows = 3,
            placeholder =
              paste(
                "Document why this completed model is being",
                "advanced to independent qualification."
              )
          ),

          shiny::actionButton(
            ns("ai07_finalize_for_ai08"),
            "Finalize Selected Model for AI08",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::tableOutput(
            ns("ai07_final_model_summary")
          ),

          shiny::br(),


          shiny::br(),


        ),


        # ====================================================
        # AI08
        # ====================================================

        shiny::tabPanel(
          "08 Qualification",

          shiny::br(),

          shiny::h3(
            "AI08 — Independent Final Model Qualification"
          ),

          shiny::p(
            paste(
              "AI08 independently qualifies the single frozen",
              "NLME model finalized in AI07.",
              "Model selection is complete before this stage;",
              "AI08 does not add, remove, or re-rank covariates."
            )
          ),

          shiny::wellPanel(

            shiny::tags$b(
              "Qualification principle"
            ),

            shiny::tags$br(),

            shiny::tags$span(
              paste(
                "The frozen AI07 fit and model specification are",
                "the immutable qualification inputs.",
                "GOF, VPC, bootstrap, NPDE, and parameter",
                "plausibility are evaluated as separate components."
              )
            )
          ),

          shiny::h4(
            "Frozen AI07 Final Model Intake"
          ),

          shiny::tableOutput(
            ns("ai08_final_model_intake")
          ),

          shiny::br(),

          shiny::h4(
            "Qualification Configuration"
          ),

          shiny::radioButtons(
            ns("ai08_intensity"),
            "Qualification intensity",
            choices =
              c(
                "Development" =
                  "DEVELOPMENT",
                "Formal" =
                  "FORMAL"
              ),
            selected =
              "DEVELOPMENT",
            inline =
              TRUE
          ),

          shiny::fluidRow(

            shiny::column(
              4,

              shiny::numericInput(
                ns("ai08_n_vpc"),
                "VPC simulations",
                value = 100,
                min = 2,
                step = 1
              )
            ),

            shiny::column(
              4,

              shiny::numericInput(
                ns("ai08_n_npde"),
                "NPDE simulations",
                value = 100,
                min = 2,
                step = 1
              )
            ),

            shiny::column(
              4,

              shiny::numericInput(
                ns("ai08_n_bootstrap"),
                "Bootstrap replicates",
                value = 100,
                min = 2,
                step = 1
              )
            )
          ),

          shiny::p(
            paste(
              "Development defaults are 100 / 100 / 100.",
              "Formal defaults are 500 / 500 / 500.",
              "These values may be changed before initialization."
            ),
            class = "text-muted"
          ),

          shiny::actionButton(
            ns("ai08_initialize_qualification"),
            "Initialize AI08 Qualification",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::h4(
            "Qualification Component Status"
          ),

          shiny::tableOutput(
            ns("ai08_component_status")
          ),

          shiny::br(),

          shiny::hr(),

          shiny::tabsetPanel(

            id =
              ns("ai08_qualification_tabs"),

            type =
              "tabs",


            # ==================================================
            # TAB 1 — FORMAL GOF
            # ==================================================

            shiny::tabPanel(

              "1. Formal GOF",

              shiny::br(),

              shiny::h4(
                "Formal Goodness-of-Fit"
              ),

              shiny::p(
                paste(
                  "Evaluate the frozen AI07 final model using the",
                  "validated observation-level GOF workflow.",
                  "This step does not refit the model and does not",
                  "perform simulation."
                )
              ),

              shiny::actionButton(
                ns("ai08_run_formal_gof"),
                "Run Formal GOF",
                class = "btn-primary"
              ),

              shiny::br(),
              shiny::br(),

              shiny::tableOutput(
                ns("ai08_formal_gof_summary")
              ),

              shiny::br(),

              shiny::hr(),

              shiny::h4(
                "M0 vs Final Model — Contextual GOF Comparison"
              ),

              shiny::p(
                paste(
                  "Side-by-side plots use identical axes to compare",
                  "the M0 base reference with the frozen final model.",
                  "This comparison is descriptive context and does not",
                  "replace the independent AI08 qualification decision."
                ),
                class = "text-muted"
              ),

              shiny::actionButton(
                ns("ai08_build_gof_comparison"),
                "Build M0 vs Final GOF Comparison"
              ),

              shiny::br(),
              shiny::br(),

              shiny::h5(
                "Final Model Improvement vs M0"
              ),

              shiny::p(
                paste(
                  "Positive improvement percentages indicate lower",
                  "error or residual-outlier frequency in the frozen",
                  "final model relative to M0."
                ),
                class = "text-muted"
              ),

              shiny::tableOutput(
                ns("ai08_gof_improvement_summary")
              ),

              shiny::br(),

              shiny::h5(
                "Observed vs Population Prediction"
              ),

              shiny::plotOutput(
                ns("ai08_gof_comparison_pred"),
                height = "430px"
              ),

              shiny::br(),

              shiny::h5(
                "Observed vs Individual Prediction"
              ),

              shiny::plotOutput(
                ns("ai08_gof_comparison_ipred"),
                height = "430px"
              ),

              shiny::br(),

              shiny::h5(
                "CWRES vs Population Prediction"
              ),

              shiny::plotOutput(
                ns("ai08_gof_comparison_cwres"),
                height = "430px"
              ),

              shiny::br()
            ),


            # ==================================================
            # TAB 2 — VPC
            # ==================================================

            shiny::tabPanel(

              "2. VPC",

              shiny::br(),

              shiny::h4(
                "Visual Predictive Check"
              ),

              shiny::p(
                paste(
                  "Assess whether simulations from the frozen",
                  "final model reproduce the observed",
                  "concentration-time distribution.",
                  "M0 is shown as contextual reference only."
                )
              ),

              shiny::wellPanel(

                shiny::tags$b(
                  "VPC execution"
                ),

                shiny::tags$br(),

                shiny::textOutput(
                  ns("ai08_vpc_run_configuration")
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "The same simulation count and random seed",
                    "are used for M0 and the frozen final model.",
                    "Only the final model contributes to the",
                    "AI08 VPC qualification status."
                  )
                )
              ),

              shiny::actionButton(
                ns("ai08_run_vpc"),
                "Run VPC",
                class = "btn-primary"
              ),

              shiny::br(),
              shiny::br(),

              shiny::h4(
                "VPC Qualification Summary"
              ),

              shiny::tableOutput(
                ns("ai08_vpc_model_summary")
              ),

              shiny::br(),

              shiny::h5(
                "Final Model vs M0 — Contextual Comparison"
              ),

              shiny::p(
                paste(
                  "For VPC, higher coverage is not automatically",
                  "better. Comparison is based on closeness to the",
                  "nominal 90% prediction-interval coverage and",
                  "the number of percentile-envelope misses."
                ),
                class = "text-muted"
              ),

              shiny::tableOutput(
                ns("ai08_vpc_contextual_comparison")
              ),

              shiny::br(),

              shiny::hr(),

              shiny::h4(
                "VPC Percentile Comparison"
              ),

              shiny::fluidRow(

                shiny::column(
                  6,

                  shiny::h5(
                    "M0 Base Reference"
                  ),

                  shiny::plotOutput(
                    ns("ai08_vpc_m0_percentile"),
                    height = "420px"
                  )
                ),

                shiny::column(
                  6,

                  shiny::h5(
                    "Final AI07 Model"
                  ),

                  shiny::plotOutput(
                    ns("ai08_vpc_final_percentile"),
                    height = "420px"
                  )
                )
              ),

              shiny::br(),

              shiny::h4(
                "VPC Coverage by Time"
              ),

              shiny::fluidRow(

                shiny::column(
                  6,

                  shiny::h5(
                    "M0 Base Reference"
                  ),

                  shiny::plotOutput(
                    ns("ai08_vpc_m0_coverage"),
                    height = "420px"
                  )
                ),

                shiny::column(
                  6,

                  shiny::h5(
                    "Final AI07 Model"
                  ),

                  shiny::plotOutput(
                    ns("ai08_vpc_final_coverage"),
                    height = "420px"
                  )
                )
              ),

              shiny::br(),

              shiny::h4(
                "VPC Percentile Comparison — Log Scale"
              ),

              shiny::fluidRow(

                shiny::column(
                  6,

                  shiny::h5(
                    "M0 Base Reference"
                  ),

                  shiny::plotOutput(
                    ns("ai08_vpc_m0_percentile_log"),
                    height = "420px"
                  )
                ),

                shiny::column(
                  6,

                  shiny::h5(
                    "Final AI07 Model"
                  ),

                  shiny::plotOutput(
                    ns("ai08_vpc_final_percentile_log"),
                    height = "420px"
                  )
                )
              ),

              shiny::br(),

              shiny::wellPanel(

                shiny::tags$b(
                  "Interpretation"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "M0 is a descriptive benchmark.",
                    "The frozen final model alone receives the",
                    "AI08 VPC PASS / REVIEW / FAIL disposition."
                  )
                )
              )
            ),


            # ==================================================
            # TAB 3 — BOOTSTRAP
            # ==================================================

            shiny::tabPanel(

              "3. Bootstrap",

              shiny::br(),

              shiny::h4(
                "Bootstrap Parameter Stability"
              ),

              shiny::p(
                paste(
                  "Evaluate parameter stability for the frozen",
                  "AI07 final model using subject-level",
                  "nonparametric bootstrap resampling with",
                  "replacement and repeated FOCEI refitting."
                )
              ),

              shiny::wellPanel(

                shiny::tags$b(
                  "Bootstrap execution"
                ),

                shiny::tags$br(),

                shiny::textOutput(
                  ns("ai08_bootstrap_run_configuration")
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "Each replicate preserves the complete",
                    "longitudinal event history of sampled subjects.",
                    "The exact frozen AI07 covariate model is retained."
                  )
                ),

                shiny::tags$br(),
                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "Completed replicates are checkpointed.",
                    "If the run is interrupted, clicking Run Bootstrap",
                    "again resumes from the remaining replicates."
                  )
                )
              ),

              shiny::actionButton(
                ns("ai08_run_bootstrap"),
                "Run Bootstrap",
                class = "btn-primary"
              ),

              shiny::br(),
              shiny::br(),

              shiny::h4(
                "Bootstrap Qualification Summary"
              ),

              shiny::tableOutput(
                ns("ai08_bootstrap_qualification_summary")
              ),

              shiny::br(),

              shiny::h4(
                "Parameter Stability"
              ),

              shiny::tableOutput(
                ns("ai08_bootstrap_parameter_summary")
              ),

              shiny::br(),

              shiny::h4(
                "Bootstrap Parameter Stability Figure"
              ),

              shiny::p(
                paste(
                  "Values are displayed relative to the frozen",
                  "final-model estimate.",
                  "The vertical reference at 1 represents exact",
                  "agreement with the final-model estimate."
                ),
                class = "text-muted"
              ),

              shiny::plotOutput(
                ns("ai08_bootstrap_stability_plot"),
                height = "620px"
              ),

              shiny::br(),

              shiny::wellPanel(

                shiny::tags$b(
                  "Qualification rules"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  "Successful bootstrap fits must be at least 80%."
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "Absolute bootstrap-median bias from the",
                    "final-model estimate must not exceed 25%."
                  )
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  "Bootstrap CV must not exceed 0.50."
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "Confidence-interval width greater than twice",
                    "the absolute final estimate is flagged for review."
                  )
                )
              )
            ),


            # ==================================================
            # TAB 4 — NPDE
            # ==================================================

            shiny::tabPanel(

              "4. NPDE",

              shiny::br(),

              shiny::h4(
                "Normalized Prediction Distribution Errors"
              ),

              shiny::p(
                paste(
                  "Evaluate predictive calibration of the frozen",
                  "AI07 final model using simulation-based NPDE.",
                  "NPDE is a predictive-calibration diagnostic and",
                  "is not a test of OBJF improvement."
                )
              ),

              shiny::wellPanel(

                shiny::tags$b(
                  "NPDE execution"
                ),

                shiny::tags$br(),

                shiny::textOutput(
                  ns("ai08_npde_run_configuration")
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "The currently frozen AI07 final model is",
                    "evaluated directly.",
                    "No NLME refitting occurs during NPDE."
                  )
                ),

                shiny::tags$br(),
                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "Development versus Formal is qualification",
                    "intensity metadata.",
                    "The NPDE component itself is reported as",
                    "PASS, REVIEW, or FAIL using the predefined",
                    "diagnostic criteria."
                  )
                )
              ),

              shiny::actionButton(
                ns("ai08_run_npde"),
                "Run NPDE",
                class = "btn-primary"
              ),

              shiny::br(),
              shiny::br(),

              shiny::h4(
                "NPDE Qualification Summary"
              ),

              shiny::tableOutput(
                ns("ai08_npde_qualification_summary")
              ),

              shiny::br(),

              shiny::h4(
                "Diagnostic Criteria"
              ),

              shiny::tableOutput(
                ns("ai08_npde_diagnostic_flags")
              ),

              shiny::br(),

              shiny::h4(
                "NPDE Global Tests"
              ),

              shiny::tableOutput(
                ns("ai08_npde_gof_tests")
              ),

              shiny::br(),

              shiny::hr(),

              shiny::h4(
                "NPDE Diagnostic Figures"
              ),

              shiny::fluidRow(

                shiny::column(
                  6,

                  shiny::h5(
                    "NPDE Distribution"
                  ),

                  shiny::plotOutput(
                    ns("ai08_npde_distribution_plot"),
                    height = "400px"
                  )
                ),

                shiny::column(
                  6,

                  shiny::h5(
                    "NPDE Q-Q Plot"
                  ),

                  shiny::plotOutput(
                    ns("ai08_npde_qq_plot"),
                    height = "400px"
                  )
                )
              ),

              shiny::br(),

              shiny::fluidRow(

                shiny::column(
                  6,

                  shiny::h5(
                    "NPDE vs Time"
                  ),

                  shiny::plotOutput(
                    ns("ai08_npde_time_plot"),
                    height = "400px"
                  )
                ),

                shiny::column(
                  6,

                  shiny::h5(
                    "NPDE vs Prediction"
                  ),

                  shiny::plotOutput(
                    ns("ai08_npde_prediction_plot"),
                    height = "400px"
                  )
                )
              ),

              shiny::br(),

              shiny::wellPanel(

                shiny::tags$b(
                  "Qualification criteria"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  "|NPDE mean| ≤ 0.10"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  "NPDE variance between 0.80 and 1.25"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  "Global NPDE p-value ≥ 0.01"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  "≤ 1% of observations with |NPDE| > 3"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  "|Spearman(NPDE, TIME)| ≤ 0.20"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  "|Spearman(NPDE, prediction)| ≤ 0.20"
                )
              )
            ),


            # ==================================================
            # TAB 5 — PARAMETER QUALIFICATION
            # ==================================================

            shiny::tabPanel(

              "5. Parameter Qualification",

              shiny::br(),

              shiny::h4(
                "Parameter Qualification"
              ),

              shiny::p(
                paste(
                  "Evaluate whether the currently frozen final-model",
                  "parameters are numerically plausible, stable under",
                  "bootstrap resampling, and supported by acceptable",
                  "ETA shrinkage."
                )
              ),

              shiny::wellPanel(

                shiny::tags$b(
                  "Parameter qualification evidence"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "Final-model parameter estimates are read directly",
                    "from the frozen fit."
                  )
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "Uncertainty is summarized from the completed AI08",
                    "nonparametric bootstrap using the bootstrap median,",
                    "95% percentile interval, median bias, and bootstrap CV."
                  )
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "ETA shrinkage is calculated from the frozen fit",
                    "and empirical Bayes estimates."
                  )
                ),

                shiny::tags$br(),
                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "Model-based SE and %RSE are not reported here",
                    "unless they are available through a separately",
                    "validated extraction pathway."
                  )
                )
              ),

              shiny::actionButton(
                ns("ai08_run_parameter_qualification"),
                "Analyze Parameters",
                class = "btn-primary"
              ),

              shiny::br(),
              shiny::br(),

              shiny::h4(
                "Parameter Qualification Summary"
              ),

              shiny::tableOutput(
                ns("ai08_parameter_qualification_summary")
              ),

              shiny::br(),

              shiny::h4(
                "Final-Model Parameters and Bootstrap Uncertainty"
              ),

              shiny::p(
                paste(
                  "Bootstrap uncertainty is shown explicitly and should",
                  "not be interpreted as model-based standard error."
                ),
                class = "text-muted"
              ),

              shiny::tableOutput(
                ns("ai08_parameter_estimates_table")
              ),

              shiny::br(),

              shiny::h4(
                "ETA Shrinkage"
              ),

              shiny::p(
                paste(
                  "Shrinkage classification follows the validated",
                  "Stage 05 convention: LOW below 20%,",
                  "CAUTION from 20% to 30%, and REVIEW above 30%",
                  "for SD shrinkage."
                ),
                class = "text-muted"
              ),

              shiny::tableOutput(
                ns("ai08_parameter_shrinkage_table")
              ),

              shiny::br(),

              shiny::h4(
                "Diagnostic Flags"
              ),

              shiny::tableOutput(
                ns("ai08_parameter_diagnostic_flags")
              ),

              shiny::br(),

              shiny::wellPanel(

                shiny::tags$b(
                  "Interpretation"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "The application provides numerical and stability",
                    "flags. Final scientific interpretation of parameter",
                    "plausibility remains investigator-controlled."
                  )
                )
              )
            ),


            # ==================================================
            # TAB 6 — OVERALL QUALIFICATION
            # ==================================================

            shiny::tabPanel(

              "6. Overall Qualification",

              shiny::br(),

              shiny::h4(
                "Overall Final-Model Qualification"
              ),

              shiny::p(
                paste(
                  "Integrate the completed independent qualification",
                  "components for the currently frozen AI07 final model."
                )
              ),

              shiny::wellPanel(

                shiny::tags$b(
                  "Overall qualification logic"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "Any required component FAIL produces",
                    "NOT QUALIFIED."
                  )
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "If no component fails but required work remains",
                    "unfinished, the disposition is INCOMPLETE."
                  )
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "If all components are complete but one or more",
                    "require review, the disposition is REVIEW REQUIRED."
                  )
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "If every required component is acceptable,",
                    "the disposition is QUALIFIED."
                  )
                )
              ),

              shiny::actionButton(
                ns("ai08_run_overall_qualification"),
                "Evaluate Overall Qualification",
                class = "btn-primary"
              ),

              shiny::br(),
              shiny::br(),

              shiny::h4(
                "Overall Qualification Summary"
              ),

              shiny::tableOutput(
                ns("ai08_overall_qualification_summary")
              ),

              shiny::br(),

              shiny::h4(
                "Qualification Component Matrix"
              ),

              shiny::tableOutput(
                ns("ai08_overall_component_matrix")
              ),

              shiny::br(),

              shiny::uiOutput(
                ns("ai08_overall_interpretation")
              ),

              shiny::br(),

              shiny::wellPanel(

                shiny::tags$b(
                  "Scientific decision authority"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "The automated disposition summarizes the predefined",
                    "qualification criteria.",
                    "Final scientific interpretation and acceptance remain",
                    "investigator-controlled."
                  )
                ),

                shiny::tags$br(),
                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "Qualification evaluates the model that was frozen",
                    "by AI07. It does not repeat model selection and does",
                    "not imply that untested alternative models are inferior."
                  )
                )
              )
            )
          ),

          shiny::br(),

          shiny::wellPanel(

            shiny::tags$b(
              "Initialization does not run qualification analyses."
            ),

            shiny::tags$br(),

            shiny::tags$span(
              paste(
                "After initialization, GOF, VPC, bootstrap,",
                "NPDE, and parameter plausibility will each have",
                "their own execution controls.",
                "This prevents unnecessary simulation and makes",
                "qualification progress explicit."
              )
            )
          )
        ),


        # ====================================================
        # AI09
        # ====================================================

        shiny::tabPanel(

              "09 Final Comparison",

              shiny::br(),

              shiny::h3(
                "AI09 — Final AI Method Comparison"
              ),

              shiny::p(
                paste(
                  "Compare the covariate evidence generated by",
                  "XGBoost, XGBoost + SHAP, and SGNN V3, then",
                  "connect that evidence to scientist selection,",
                  "formal NLME testing, and final qualification."
                )
              ),

              shiny::wellPanel(

                shiny::tags$b(
                  "Scientific interpretation"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "XGBoost and SHAP belong to the same tree-model",
                    "evidence family. SHAP explains the fitted XGBoost",
                    "model and is not counted as an independent second vote."
                  )
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "SGNN V3 provides an independent neural evidence",
                    "stream based on stability-selection behavior."
                  )
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "AI09 performs synthesis and reporting only.",
                    "No covariate is automatically accepted or rejected",
                    "by this comparison."
                  )
                )
              ),

              shiny::actionButton(
                ns("ai09_refresh_ai_comparison"),
                "Reload Saved Comparison",
                class = "btn-primary"
              ),

              shiny::br(),
              shiny::br(),

              shiny::uiOutput(
                ns("ai09_load_status")
              ),

              shiny::br(),

              shiny::h4(
                "Active AI Methods"
              ),

              shiny::tableOutput(
                ns("ai09_method_definition")
              ),

              shiny::hr(),

              shiny::fluidRow(

                shiny::column(

                  width = 4,

                  shiny::selectInput(
                    ns("ai09_target"),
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

              shiny::h4(
                "AI Evidence Matrix"
              ),

              shiny::p(
                paste(
                  "Ranks and magnitudes are interpreted within each",
                  "method. XGBoost importance, SHAP magnitude, and",
                  "SGNN gate/stability measures are not directly",
                  "comparable numerical scales."
                ),
                class = "text-muted"
              ),

              shiny::tableOutput(
                ns("ai09_ai_evidence_matrix")
              ),

              shiny::br(),

              shiny::h4(
                "Method-Specific Evidence Views"
              ),

              shiny::fluidRow(

                shiny::column(
                  width = 4,
                  shiny::plotOutput(
                    ns("ai09_xgb_plot"),
                    height = "480px"
                  )
                ),

                shiny::column(
                  width = 4,
                  shiny::plotOutput(
                    ns("ai09_shap_plot"),
                    height = "480px"
                  )
                ),

                shiny::column(
                  width = 4,
                  shiny::plotOutput(
                    ns("ai09_sgnn_plot"),
                    height = "480px"
                  )
                )
              ),

              shiny::hr(),

              shiny::h4(
                "Scientist Selection and Downstream Outcome"
              ),

              shiny::p(
                paste(
                  "AI06 records scientist-selected relationships.",
                  "AI07 performs formal nlmixr2 testing and freezes",
                  "the model selected for qualification.",
                  "AI08 independently qualifies that frozen model."
                )
              ),

              shiny::tableOutput(
                ns("ai09_selected_relationships")
              ),

              shiny::br(),

              shiny::h4(
                "Frozen Final-Model Outcome"
              ),

              shiny::tableOutput(
                ns("ai09_final_model_outcome")
              ),

              shiny::br(),

              shiny::uiOutput(
                ns("ai09_final_interpretation")
              ),

              shiny::hr(),

              shiny::h4(
                "Evidence Provenance"
              ),

              shiny::tableOutput(
                ns("ai09_source_manifest")
              ),

              shiny::br(),

              shiny::wellPanel(

                shiny::tags$b(
                  "Decision authority"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "ML identifies and prioritizes patterns.",
                    "The scientist selects relationships for testing.",
                    "nlmixr2 performs formal model testing.",
                    "Qualification evaluates the frozen model.",
                    "Final scientific interpretation remains",
                    "investigator-controlled."
                  )
                )
              )
            )
      )
    )
  )
}


# ============================================================
# SERVER
# ============================================================

ai_integration_workspace_server <- function(
    id,
    app_root,
    project_name_reactive) {

  shiny::moduleServer(
    id,
    function(
      input,
      output,
      session) {


      refresh_token <- shiny::reactiveVal(
        0L
      )

      ai06_state <- shiny::reactiveVal(
        NULL
      )

      ai06_info <- shiny::reactiveVal(
        NULL
      )

      ai03_launched <- shiny::reactiveVal(
        FALSE
      )

      ai04_launched <- shiny::reactiveVal(
        FALSE
      )


      project_name <- shiny::reactive({

        x <- project_name_reactive()

        shiny::req(
          !is.null(x),
          nzchar(
            trimws(
              as.character(x)
            )
          )
        )

        as.character(x)
      })


      output$project_label <-
        shiny::renderText({

          project_name()
        })


      bump_refresh <- function() {

        refresh_token(
          refresh_token() + 1L
        )
      }


      shiny::observeEvent(
        input$refresh,
        {

          bump_refresh()
        }
      )


      # ------------------------------------------------------
      # Workflow cards
      # ------------------------------------------------------

      output$stage_cards <-
        shiny::renderUI({

          refresh_token()

          tab <- .aiui_stage_status(
            app_root,
            project_name()
          )


          # Override AI04 saved-result status with live runtime
          # status while a full SGNN job is executing.

          ai04_runtime <- .aiw_ai04_runtime_status(
            app_root,
            project_name()
          )


          if (
            !is.null(ai04_runtime$status) &&
            identical(
              ai04_runtime$status,
              "IN PROGRESS"
            )
          ) {

            shiny::invalidateLater(
              2000,
              session
            )
          }


          i4 <- which(
            tab$Stage == "AI04"
          )


          if (
            length(i4) == 1L &&
            !is.null(
              ai04_runtime$status
            )
          ) {

            if (
              ai04_runtime$status %in%
                c(
                  "IN PROGRESS",
                  "ERROR"
                )
            ) {

              tab$Status[i4] <-
                ai04_runtime$status

              tab$Detail[i4] <-
                ai04_runtime$detail
            }
          }


          cards <- lapply(
            seq_len(
              nrow(tab)
            ),
            function(i) {

              status <- as.character(
                tab$Status[i]
              )


              bg <-
                if (
                  status %in%
                    c(
                      "COMPLETE",
                      "PASS",
                      "READY FOR AI07"
                    )
                ) {

                  "#edf7ed"

                } else if (
                  identical(
                    status,
                    "IN PROGRESS"
                  )
                ) {

                  "#eef5ff"

                } else if (
                  grepl(
                    "REVIEW|AWAITING|DEVELOPMENT",
                    status
                  )
                ) {

                  "#fff7e6"

                } else if (
                  identical(
                    status,
                    "ERROR"
                  )
                ) {

                  "#fdecec"

                } else {

                  "#f5f5f5"
                }


              input_id <- paste0(
                "goto_",
                tolower(
                  tab$Stage[i]
                )
              )


              shiny::column(
                width = 3,

                shiny::actionButton(
                  session$ns(
                    input_id
                  ),

                  label =
                    shiny::tagList(

                      shiny::div(
                        style =
                          "font-size:11px; opacity:0.7;",
                        tab$Stage[i]
                      ),

                      shiny::div(
                        style =
                          "font-weight:600; margin-top:2px;",
                        tab$Workflow[i]
                      ),

                      shiny::div(
                        style =
                          "margin-top:6px; font-size:12px;",
                        status
                      ),

                      if (
                        identical(
                          status,
                          "IN PROGRESS"
                        ) &&
                        nzchar(
                          tab$Detail[i]
                        )
                      ) {

                        shiny::div(
                          style =
                            paste0(
                              "margin-top:4px;",
                              "font-size:11px;",
                              "font-family:monospace;"
                            ),
                          tab$Detail[i]
                        )

                      } else {

                        NULL
                      }
                    ),

                  style =
                    paste0(
                      "width:100%;",
                      "text-align:left;",
                      "white-space:normal;",
                      "border:1px solid #d7dde5;",
                      "border-radius:8px;",
                      "padding:12px;",
                      "margin-bottom:10px;",
                      "min-height:105px;",
                      "background:",
                      bg,
                      ";",
                      "color:#222;"
                    )
                )
              )
            }
          )


          do.call(
            shiny::fluidRow,
            cards
          )
        })


      # ------------------------------------------------------
      # Stage-card navigation
      # ------------------------------------------------------

      stage_navigation <- c(
        ai01 = "01 AI Dataset",
        ai02 = "02 XGBoost",
        ai03 = "03 XGB + SHAP",
        ai04 = "04 SGNN",
        ai05 = "05 Consensus",
        ai06 = "06 Specification",
        ai07 = "07 NLME Refit",
        ai08 = "08 Qualification",
        ai09 = "09 Final Comparison"
      )


      for (stage_id in names(stage_navigation)) {

        local({

          current_id <- stage_id
          target <- stage_navigation[[current_id]]
          input_name <- paste0(
            "goto_",
            current_id
          )

          shiny::observeEvent(
            input[[input_name]],
            {

              shiny::updateTabsetPanel(
                session,
                "stage_tabs",
                selected = target
              )
            },
            ignoreInit = TRUE
          )
        })
      }


      # ------------------------------------------------------
      # Classical Stage 05 source
      # ------------------------------------------------------

      output$stage05_source <-
        shiny::renderText({

          path <- .aiw_latest_stage05_dataset(
            app_root,
            project_name()
          )

          if (!nzchar(path)) {

            return(
              paste(
                "No saved Stage 05 subject-level ETA dataset",
                "was detected for this project."
              )
            )
          }


          tab <- tryCatch(
            utils::read.csv(
              path,
              stringsAsFactors = FALSE,
              check.names = FALSE
            ),
            error = function(e) NULL
          )


          if (is.null(tab)) {
            return(path)
          }


          paste(
            paste0(
              "Source: ",
              path
            ),
            paste0(
              "Subjects: ",
              length(
                unique(
                  tab$ID
                )
              )
            ),
            paste0(
              "Rows: ",
              nrow(tab)
            ),
            paste0(
              "Columns: ",
              ncol(tab)
            ),
            sep = "\n"
          )
        })


      # ------------------------------------------------------
      # Generic stage browser registration
      # ------------------------------------------------------

      register_browser <- function(
          prefix,
          stage_directory,
          preferred = character()) {


        latest_run <- shiny::reactive({

          refresh_token()

          .aiw_latest_stage_run(
            app_root,
            project_name(),
            stage_directory
          )
        })


        output[[
          paste0(
            prefix,
            "_selector"
          )
        ]] <- shiny::renderUI({

          run <- latest_run()

          choices <- .aiw_csv_choices(
            run
          )

          if (!length(choices)) {

            return(
              shiny::div(
                class = "clinical-note",
                "No saved CSV results detected."
              )
            )
          }


          selected <- unname(
            choices[1]
          )


          if (length(preferred)) {

            values <- unname(
              choices
            )

            for (pattern in preferred) {

              hit <- values[
                grepl(
                  pattern,
                  basename(values),
                  ignore.case = TRUE
                )
              ]

              if (length(hit)) {

                selected <- hit[1]
                break
              }
            }
          }


          shiny::selectInput(
            session$ns(
              paste0(
                prefix,
                "_file"
              )
            ),
            "Saved result table",
            choices = choices,
            selected = selected
          )
        })


        output[[
          paste0(
            prefix,
            "_run_path"
          )
        ]] <- shiny::renderText({

          run <- latest_run()

          if (is.null(run)) {
            "No completed run detected."
          } else {
            run
          }
        })


        output[[
          paste0(
            prefix,
            "_preview"
          )
        ]] <- DT::renderDT({

          path <- input[[
            paste0(
              prefix,
              "_file"
            )
          ]]

          shiny::req(
            path,
            file.exists(path)
          )


          tab <- utils::read.csv(
            path,
            stringsAsFactors = FALSE,
            check.names = FALSE
          )


          # ==================================================
          # AI05 SGNN V3 display enhancement
          #
          # Legacy SGNN_RANK and SGNN_SCORE are intentionally
          # blank in SGNN V3 final consensus evidence.
          #
          # For display only, enrich AI05 with:
          #
          #   SGNN_MEDIAN_RANK
          #   SGNN_MEAN_GATE_SCORE
          #   SGNN_GATE_SD
          #   SGNN_POPULATION_STABILITY
          #
          # Existing saved AI05 CSV is NOT modified.
          # ==================================================

          if (
            identical(
              prefix,
              "ai05"
            ) &&
            identical(
              basename(path),
              "ai05_main_effect_consensus.csv"
            )
          ) {

            ai04_run <-
              .aiw_latest_saved_run(
                app_root =
                  app_root,
                project_name =
                  project_name(),
                stage_dir =
                  "04_SGNN",
                required_rel =
                  file.path(
                    "Tables",
                    "v3_stage1_main_stability.csv"
                  )
              )


            if (!is.null(ai04_run)) {

              stage1 <-
                .aiw_read_saved_csv(
                  file.path(
                    ai04_run,
                    "Tables",
                    "v3_stage1_main_stability.csv"
                  )
                )


              if (
                !is.null(stage1) &&
                nrow(stage1) &&
                all(
                  c(
                    "TARGET",
                    "FEATURE"
                  ) %in%
                    names(stage1)
                ) &&
                all(
                  c(
                    "TARGET",
                    "SGNN_FEATURE"
                  ) %in%
                    names(tab)
                )
              ) {

                tab_key <- paste(
                  tab$TARGET,
                  tab$SGNN_FEATURE,
                  sep = "||"
                )


                stage1_key <- paste(
                  stage1$TARGET,
                  stage1$FEATURE,
                  sep = "||"
                )


                hit <- match(
                  tab_key,
                  stage1_key
                )


                if (
                  "MEDIAN_RANK" %in%
                    names(stage1)
                ) {

                  tab$SGNN_MEDIAN_RANK <-
                    suppressWarnings(
                      as.numeric(
                        stage1$MEDIAN_RANK[
                          hit
                        ]
                      )
                    )
                }


                if (
                  "MEAN_GATE_SCORE" %in%
                    names(stage1)
                ) {

                  tab$SGNN_MEAN_GATE_SCORE <-
                    suppressWarnings(
                      as.numeric(
                        stage1$MEAN_GATE_SCORE[
                          hit
                        ]
                      )
                    )
                }


                if (
                  "SD_GATE_SCORE" %in%
                    names(stage1)
                ) {

                  tab$SGNN_GATE_SD <-
                    suppressWarnings(
                      as.numeric(
                        stage1$SD_GATE_SCORE[
                          hit
                        ]
                      )
                    )
                }
              }
            }


            # ------------------------------------------------
            # Rename population stability for clarity
            # ------------------------------------------------

            if (
              "SGNN_STABILITY" %in%
                names(tab)
            ) {

              names(tab)[
                names(tab) ==
                  "SGNN_STABILITY"
              ] <-
                "SGNN_POPULATION_STABILITY"
            }


            # ------------------------------------------------
            # Remove blank legacy SGNN V3 fields from display
            # ------------------------------------------------

            if (
              "SGNN_RANK" %in%
                names(tab)
            ) {

              tab$SGNN_RANK <- NULL
            }


            if (
              "SGNN_SCORE" %in%
                names(tab)
            ) {

              tab$SGNN_SCORE <- NULL
            }


            # ------------------------------------------------
            # Reorder SGNN fields beside SGNN_FEATURE
            # ------------------------------------------------

            preferred_order <- c(
              "TARGET",
              "SOURCE_COVARIATE",

              "XGB_IMPORTANCE",
              "XGB_RANK",

              "SHAP_MEAN_ABS",
              "SHAP_RANK",

              "SGNN_FEATURE",
              "SGNN_MEDIAN_RANK",
              "SGNN_MEAN_GATE_SCORE",
              "SGNN_GATE_SD",
              "SGNN_POPULATION_STABILITY",
              "SGNN_SUPPORT",
              "SGNN_EVIDENCE_CLASS",

              "SHAP_THRESHOLD",
              "SHAP_RELATIONSHIP",
              "SHAP_POPPK_FORM",

              "TREE_EVIDENCE",
              "CONSENSUS_CLASS",

              "SCIENTIST_DECISION",
              "SCIENTIST_RATIONALE"
            )


            preferred_order <-
              preferred_order[
                preferred_order %in%
                  names(tab)
              ]


            remaining <-
              setdiff(
                names(tab),
                preferred_order
              )


            tab <- tab[
              ,
              c(
                preferred_order,
                remaining
              ),
              drop = FALSE
            ]
          }


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              pageLength = 15,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


        output[[
          paste0(
            prefix,
            "_manifest"
          )
        ]] <- DT::renderDT({

          DT::datatable(
            .aiw_manifest(
              latest_run()
            ),
            rownames = FALSE,
            options = list(
              pageLength = 12,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })
      }


      register_browser(
        "ai01",
        "01_AI_Dataset",
        c(
          "subject_eta_covariates"
        )
      )

      register_browser(
        "ai02",
        "02_XGBoost",
        c(
          "source_covariate_importance",
          "performance"
        )
      )


      # ======================================================
      # AI02 saved XGBoost importance chart
      #
      # Reads the latest completed AI02 result only.
      # Does NOT rerun XGBoost.
      # ======================================================

      output$ai02_importance_plot <-
        shiny::renderPlot({

          target <- input$ai02_plot_target

          if (
            is.null(target) ||
            !length(target) ||
            !nzchar(target)
          ) {
            target <- "ETA_CL"
          }


          run <-
            .aiw_latest_saved_run(
              app_root =
                app_root,
              project_name =
                project_name(),
              stage_dir =
                "02_XGBoost",
              required_rel =
                file.path(
                  "Tables",
                  "ai02_source_covariate_importance.csv"
                )
            )


          if (is.null(run)) {

            .aiw_empty_plot(
              "No completed AI02 XGBoost run detected."
            )

            return(
              invisible(NULL)
            )
          }


          path_importance <-
            file.path(
              run,
              "Tables",
              "ai02_source_covariate_importance.csv"
            )


          tab <-
            .aiw_read_saved_csv(
              path_importance
            )


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            .aiw_empty_plot(
              "AI02 source-covariate importance table is unavailable."
            )

            return(
              invisible(NULL)
            )
          }


          required_cols <- c(
            "target",
            "source_covariate",
            "importance",
            "rank"
          )


          if (
            !all(
              required_cols %in%
                names(tab)
            )
          ) {

            .aiw_empty_plot(
              paste(
                "AI02 importance table is missing expected columns:",
                paste(
                  setdiff(
                    required_cols,
                    names(tab)
                  ),
                  collapse = ", "
                )
              )
            )

            return(
              invisible(NULL)
            )
          }


          tab <-
            tab[
              as.character(
                tab$target
              ) == target,
              ,
              drop = FALSE
            ]


          if (!nrow(tab)) {

            .aiw_empty_plot(
              paste(
                "No saved XGBoost importance results for",
                target
              )
            )

            return(
              invisible(NULL)
            )
          }


          .aiw_ranked_barplot(
            tab = tab,
            value_col =
              "importance",
            label_col =
              "source_covariate",
            rank_col =
              "rank",
            title =
              paste(
                "XGBoost Covariate Importance -",
                target
              ),
            xlab =
              "XGBoost feature importance",
            top_n = 12
          )
        })


      register_browser(
        "ai03",
        "03_SHAP",
        c(
          "source_covariate_shap_importance",
          "relationship"
        )
      )


      # ======================================================
      # AI03 saved XGBoost + SHAP evidence visualization
      #
      # Reads the existing completed AI03 artifact only.
      # Does NOT rerun XGBoost or SHAP.
      # ======================================================

      output$ai03_shap_plot <-
        shiny::renderPlot({

          target <- input$ai03_plot_target


          if (
            is.null(target) ||
            !length(target) ||
            !nzchar(target)
          ) {
            target <- "ETA_CL"
          }


          run <-
            .aiw_latest_saved_run(
              app_root =
                app_root,
              project_name =
                project_name(),
              stage_dir =
                "03_SHAP",
              required_rel =
                file.path(
                  "Tables",
                  "ai03_source_covariate_shap_importance.csv"
                )
            )


          if (is.null(run)) {

            .aiw_empty_plot(
              "No completed AI03 SHAP run detected."
            )

            return(
              invisible(NULL)
            )
          }


          shap_path <-
            file.path(
              run,
              "Tables",
              "ai03_source_covariate_shap_importance.csv"
            )


          tab <-
            .aiw_read_saved_csv(
              shap_path
            )


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            .aiw_empty_plot(
              "AI03 SHAP importance table is unavailable."
            )

            return(
              invisible(NULL)
            )
          }


          required_cols <- c(
            "target",
            "source_covariate",
            "mean_abs_shap",
            "rank"
          )


          if (
            !all(
              required_cols %in%
                names(tab)
            )
          ) {

            .aiw_empty_plot(
              paste(
                "AI03 SHAP table is missing expected columns:",
                paste(
                  setdiff(
                    required_cols,
                    names(tab)
                  ),
                  collapse = ", "
                )
              )
            )

            return(
              invisible(NULL)
            )
          }


          tab <-
            tab[
              as.character(
                tab$target
              ) == target,
              ,
              drop = FALSE
            ]


          if (!nrow(tab)) {

            .aiw_empty_plot(
              paste(
                "No saved SHAP results for",
                target
              )
            )

            return(
              invisible(NULL)
            )
          }


          .aiw_ranked_barplot(
            tab = tab,
            value_col =
              "mean_abs_shap",
            label_col =
              "source_covariate",
            rank_col =
              "rank",
            title =
              paste(
                "XGBoost + SHAP Covariate Evidence -",
                target
              ),
            xlab =
              "Mean absolute SHAP value",
            top_n = 12
          )
        })


      register_browser(
        "ai04",
        "04_SGNN",
        c(
          "evidence_summary",
          "final_evidence"
        )
      )


      # ======================================================
      # AI04 saved SGNN V3 evidence visualization
      #
      # Reads existing completed SGNN artifacts only.
      # Does NOT rerun SGNN.
      # ======================================================

      output$ai04_sgnn_plot <-
        shiny::renderPlot({

          target <- input$ai04_plot_target


          if (
            is.null(target) ||
            !length(target) ||
            !nzchar(target)
          ) {
            target <- "ETA_CL"
          }


          run <-
            .aiw_latest_saved_run(
              app_root =
                app_root,
              project_name =
                project_name(),
              stage_dir =
                "04_SGNN",
              required_rel =
                file.path(
                  "Tables",
                  "sgnn_v3_final_evidence.csv"
                )
            )


          if (is.null(run)) {

            .aiw_empty_plot(
              "No completed SGNN V3 full run detected."
            )

            return(
              invisible(NULL)
            )
          }


          final_path <-
            file.path(
              run,
              "Tables",
              "sgnn_v3_final_evidence.csv"
            )


          stage1_path <-
            file.path(
              run,
              "Tables",
              "v3_stage1_main_stability.csv"
            )


          final_tab <-
            .aiw_read_saved_csv(
              final_path
            )


          stage1_tab <-
            .aiw_read_saved_csv(
              stage1_path
            )


          if (
            is.null(final_tab) ||
            !nrow(final_tab)
          ) {

            .aiw_empty_plot(
              "SGNN V3 final evidence table is unavailable."
            )

            return(
              invisible(NULL)
            )
          }


          .aiw_plot_sgnn_v3(
            final_tab =
              final_tab,
            stage1_tab =
              stage1_tab,
            target =
              target,
            top_n = 12
          )
        })


      register_browser(
        "ai05",
        "05_Consensus",
        c(
          "main_effect_consensus"
        )
      )


      # ======================================================
      # AI05 saved consensus evidence charts
      #
      # Display layer only.
      # Reads completed saved artifacts.
      # Does NOT rerun XGBoost, SHAP, SGNN, or nlmixr2.
      # ======================================================


      # ------------------------------------------------------
      # AI05 XGBoost importance
      # ------------------------------------------------------

      output$ai05_xgb_plot <-
        shiny::renderPlot({

          target <- input$ai05_plot_target


          if (
            is.null(target) ||
            !length(target) ||
            !nzchar(target)
          ) {
            target <- "ETA_CL"
          }


          run <-
            .aiw_latest_saved_run(
              app_root =
                app_root,
              project_name =
                project_name(),
              stage_dir =
                "05_Consensus",
              required_rel =
                file.path(
                  "Tables",
                  "ai05_main_effect_consensus.csv"
                )
            )


          if (is.null(run)) {

            .aiw_empty_plot(
              "No completed AI05 consensus run detected."
            )

            return(
              invisible(NULL)
            )
          }


          tab <-
            .aiw_read_saved_csv(
              file.path(
                run,
                "Tables",
                "ai05_main_effect_consensus.csv"
              )
            )


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            .aiw_empty_plot(
              "AI05 consensus table is unavailable."
            )

            return(
              invisible(NULL)
            )
          }


          needed <- c(
            "TARGET",
            "SOURCE_COVARIATE",
            "XGB_IMPORTANCE",
            "XGB_RANK"
          )


          if (
            !all(
              needed %in%
                names(tab)
            )
          ) {

            .aiw_empty_plot(
              paste(
                "AI05 table is missing XGBoost columns:",
                paste(
                  setdiff(
                    needed,
                    names(tab)
                  ),
                  collapse = ", "
                )
              )
            )

            return(
              invisible(NULL)
            )
          }


          tab <-
            tab[
              as.character(
                tab$TARGET
              ) == target,
              ,
              drop = FALSE
            ]


          .aiw_ranked_barplot(
            tab = tab,
            value_col =
              "XGB_IMPORTANCE",
            label_col =
              "SOURCE_COVARIATE",
            rank_col =
              "XGB_RANK",
            title =
              paste(
                "XGBoost Evidence -",
                target
              ),
            xlab =
              "XGBoost importance",
            top_n = 12
          )
        })



      # ------------------------------------------------------
      # AI05 SHAP contribution
      # ------------------------------------------------------

      output$ai05_shap_plot <-
        shiny::renderPlot({

          target <- input$ai05_plot_target


          if (
            is.null(target) ||
            !length(target) ||
            !nzchar(target)
          ) {
            target <- "ETA_CL"
          }


          run <-
            .aiw_latest_saved_run(
              app_root =
                app_root,
              project_name =
                project_name(),
              stage_dir =
                "05_Consensus",
              required_rel =
                file.path(
                  "Tables",
                  "ai05_main_effect_consensus.csv"
                )
            )


          if (is.null(run)) {

            .aiw_empty_plot(
              "No completed AI05 consensus run detected."
            )

            return(
              invisible(NULL)
            )
          }


          tab <-
            .aiw_read_saved_csv(
              file.path(
                run,
                "Tables",
                "ai05_main_effect_consensus.csv"
              )
            )


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            .aiw_empty_plot(
              "AI05 consensus table is unavailable."
            )

            return(
              invisible(NULL)
            )
          }


          needed <- c(
            "TARGET",
            "SOURCE_COVARIATE",
            "SHAP_MEAN_ABS",
            "SHAP_RANK"
          )


          if (
            !all(
              needed %in%
                names(tab)
            )
          ) {

            .aiw_empty_plot(
              paste(
                "AI05 table is missing SHAP columns:",
                paste(
                  setdiff(
                    needed,
                    names(tab)
                  ),
                  collapse = ", "
                )
              )
            )

            return(
              invisible(NULL)
            )
          }


          tab <-
            tab[
              as.character(
                tab$TARGET
              ) == target,
              ,
              drop = FALSE
            ]


          .aiw_ranked_barplot(
            tab = tab,
            value_col =
              "SHAP_MEAN_ABS",
            label_col =
              "SOURCE_COVARIATE",
            rank_col =
              "SHAP_RANK",
            title =
              paste(
                "SHAP Contribution -",
                target
              ),
            xlab =
              "Mean absolute SHAP value",
            top_n = 12
          )
        })



      # ------------------------------------------------------
      # AI05 SGNN V3 evidence
      # ------------------------------------------------------

      output$ai05_sgnn_plot <-
        shiny::renderPlot({

          target <- input$ai05_plot_target


          if (
            is.null(target) ||
            !length(target) ||
            !nzchar(target)
          ) {
            target <- "ETA_CL"
          }


          run <-
            .aiw_latest_saved_run(
              app_root =
                app_root,
              project_name =
                project_name(),
              stage_dir =
                "04_SGNN",
              required_rel =
                file.path(
                  "Tables",
                  "sgnn_v3_final_evidence.csv"
                )
            )


          if (is.null(run)) {

            .aiw_empty_plot(
              "No completed SGNN V3 run detected."
            )

            return(
              invisible(NULL)
            )
          }


          final_path <-
            file.path(
              run,
              "Tables",
              "sgnn_v3_final_evidence.csv"
            )


          stage1_path <-
            file.path(
              run,
              "Tables",
              "v3_stage1_main_stability.csv"
            )


          final_tab <-
            .aiw_read_saved_csv(
              final_path
            )


          stage1_tab <-
            .aiw_read_saved_csv(
              stage1_path
            )


          if (
            is.null(final_tab) ||
            !nrow(final_tab)
          ) {

            .aiw_empty_plot(
              "SGNN V3 final evidence table is unavailable."
            )

            return(
              invisible(NULL)
            )
          }


          .aiw_plot_sgnn_v3(
            final_tab =
              final_tab,
            stage1_tab =
              stage1_tab,
            target =
              target,
            top_n = 12
          )
        })


      
      # ======================================================
      # AI06 evidence review:
      # saved XGBoost and SHAP Top-5 tables
      #
      # Display only. No model reruns.
      # ======================================================

      output$ai06_xgb_top5 <-
        DT::renderDT({

          target <- input$ai06_evidence_target

          if (
            is.null(target) ||
            !nzchar(target)
          ) {
            target <- "ETA_CL"
          }


          run <-
            .aiw_latest_saved_run(
              app_root =
                app_root,
              project_name =
                project_name(),
              stage_dir =
                "02_XGBoost",
              required_rel =
                file.path(
                  "Tables",
                  "ai02_source_covariate_importance.csv"
                )
            )


          if (is.null(run)) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "No completed AI02 XGBoost run found."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          tab <-
            .aiw_read_saved_csv(
              file.path(
                run,
                "Tables",
                "ai02_source_covariate_importance.csv"
              )
            )


          required <- c(
            "target",
            "source_covariate",
            "importance",
            "rank"
          )


          if (
            is.null(tab) ||
            !nrow(tab) ||
            !all(
              required %in%
                names(tab)
            )
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "XGBoost importance table is unavailable."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          tab <-
            tab[
              toupper(
                as.character(
                  tab$target
                )
              ) == toupper(target),
              ,
              drop = FALSE
            ]


          if (!nrow(tab)) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    paste(
                      "No XGBoost results for",
                      target
                    )
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          rank_value <-
            suppressWarnings(
              as.numeric(
                tab$rank
              )
            )

          importance_value <-
            suppressWarnings(
              as.numeric(
                tab$importance
              )
            )


          tab <-
            tab[
              order(
                rank_value,
                -importance_value,
                na.last = TRUE
              ),
              ,
              drop = FALSE
            ]


          tab <-
            utils::head(
              tab,
              5L
            )


          display <-
            data.frame(
              Rank =
                suppressWarnings(
                  as.numeric(
                    tab$rank
                  )
                ),
              Covariate =
                as.character(
                  tab$source_covariate
                ),
              Importance =
                signif(
                  suppressWarnings(
                    as.numeric(
                      tab$importance
                    )
                  ),
                  4
                ),
              stringsAsFactors = FALSE
            )


          DT::datatable(
            display,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              ordering = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$ai06_shap_top5 <-
        DT::renderDT({

          target <- input$ai06_evidence_target

          if (
            is.null(target) ||
            !nzchar(target)
          ) {
            target <- "ETA_CL"
          }


          run <-
            .aiw_latest_saved_run(
              app_root =
                app_root,
              project_name =
                project_name(),
              stage_dir =
                "03_SHAP",
              required_rel =
                file.path(
                  "Tables",
                  "ai03_source_covariate_shap_importance.csv"
                )
            )


          if (is.null(run)) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "No completed AI03 SHAP run found."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          tab <-
            .aiw_read_saved_csv(
              file.path(
                run,
                "Tables",
                "ai03_source_covariate_shap_importance.csv"
              )
            )


          required <- c(
            "target",
            "source_covariate",
            "mean_abs_shap",
            "rank"
          )


          if (
            is.null(tab) ||
            !nrow(tab) ||
            !all(
              required %in%
                names(tab)
            )
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "SHAP importance table is unavailable."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          tab <-
            tab[
              toupper(
                as.character(
                  tab$target
                )
              ) == toupper(target),
              ,
              drop = FALSE
            ]


          if (!nrow(tab)) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    paste(
                      "No SHAP results for",
                      target
                    )
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          rank_value <-
            suppressWarnings(
              as.numeric(
                tab$rank
              )
            )

          shap_value <-
            suppressWarnings(
              as.numeric(
                tab$mean_abs_shap
              )
            )


          tab <-
            tab[
              order(
                rank_value,
                -shap_value,
                na.last = TRUE
              ),
              ,
              drop = FALSE
            ]


          tab <-
            utils::head(
              tab,
              5L
            )


          display <-
            data.frame(
              Rank =
                suppressWarnings(
                  as.numeric(
                    tab$rank
                  )
                ),
              Covariate =
                as.character(
                  tab$source_covariate
                ),
              `Mean |SHAP|` =
                signif(
                  suppressWarnings(
                    as.numeric(
                      tab$mean_abs_shap
                    )
                  ),
                  4
                ),
              check.names = FALSE,
              stringsAsFactors = FALSE
            )


          DT::datatable(
            display,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              ordering = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })



      # ======================================================
      # AI06 evidence review:
      # saved SGNN V3 Top-5 main-effect evidence
      #
      # Uses final SGNN V3 evidence plus Stage 1 stability
      # diagnostics. Display only. No SGNN rerun.
      # ======================================================

      output$ai06_sgnn_top5 <-
        DT::renderDT({

          target <- input$ai06_evidence_target

          if (
            is.null(target) ||
            !nzchar(target)
          ) {
            target <- "ETA_CL"
          }


          run <-
            .aiw_latest_saved_run(
              app_root =
                app_root,
              project_name =
                project_name(),
              stage_dir =
                "04_SGNN",
              required_rel =
                file.path(
                  "Tables",
                  "sgnn_v3_final_evidence.csv"
                )
            )


          if (is.null(run)) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "No completed AI04 SGNN V3 run found."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          final_path <-
            file.path(
              run,
              "Tables",
              "sgnn_v3_final_evidence.csv"
            )


          stage1_path <-
            file.path(
              run,
              "Tables",
              "v3_stage1_main_stability.csv"
            )


          final_tab <-
            .aiw_read_saved_csv(
              final_path
            )


          stage1_tab <-
            .aiw_read_saved_csv(
              stage1_path
            )


          if (
            is.null(final_tab) ||
            !nrow(final_tab)
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "SGNN V3 final evidence table is unavailable."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          # --------------------------------------------------
          # Main effects only
          # --------------------------------------------------

          if (
            "FEATURE_TYPE" %in%
              names(final_tab)
          ) {

            final_tab <-
              final_tab[
                toupper(
                  as.character(
                    final_tab$FEATURE_TYPE
                  )
                ) == "MAIN",
                ,
                drop = FALSE
              ]
          }


          if (
            "TARGET" %in%
              names(final_tab)
          ) {

            final_tab <-
              final_tab[
                toupper(
                  as.character(
                    final_tab$TARGET
                  )
                ) == toupper(target),
                ,
                drop = FALSE
              ]
          }


          if (!nrow(final_tab)) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    paste(
                      "No SGNN V3 main-effect evidence for",
                      target
                    )
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          # --------------------------------------------------
          # Standardize display covariate
          # --------------------------------------------------

          if (
            "SOURCE_FEATURE" %in%
              names(final_tab)
          ) {

            final_tab$.DISPLAY_COVARIATE <-
              as.character(
                final_tab$SOURCE_FEATURE
              )

          } else {

            final_tab$.DISPLAY_COVARIATE <-
              as.character(
                final_tab$FEATURE
              )
          }


          missing_source <-
            is.na(
              final_tab$.DISPLAY_COVARIATE
            ) |
            !nzchar(
              trimws(
                final_tab$.DISPLAY_COVARIATE
              )
            )


          if (
            any(missing_source) &&
            "FEATURE" %in%
              names(final_tab)
          ) {

            final_tab$.DISPLAY_COVARIATE[
              missing_source
            ] <-
              as.character(
                final_tab$FEATURE[
                  missing_source
                ]
              )
          }


          # --------------------------------------------------
          # Join Stage 1 gate statistics
          # TARGET + FEATURE is the canonical join
          # --------------------------------------------------

          if (
            !is.null(stage1_tab) &&
            nrow(stage1_tab) &&
            all(
              c(
                "TARGET",
                "FEATURE"
              ) %in%
                names(stage1_tab)
            ) &&
            all(
              c(
                "TARGET",
                "FEATURE"
              ) %in%
                names(final_tab)
            )
          ) {

            keep_cols <-
              intersect(
                c(
                  "TARGET",
                  "FEATURE",
                  "MEAN_GATE_SCORE",
                  "SD_GATE_SCORE",
                  "MEDIAN_RANK"
                ),
                names(stage1_tab)
              )


            stage1_join <-
              stage1_tab[
                ,
                keep_cols,
                drop = FALSE
              ]


            final_tab <-
              merge(
                final_tab,
                stage1_join,
                by = c(
                  "TARGET",
                  "FEATURE"
                ),
                all.x = TRUE,
                sort = FALSE
              )
          }


          # --------------------------------------------------
          # Population stability
          # --------------------------------------------------

          if (
            "POPULATION_SELECTION_FREQUENCY" %in%
              names(final_tab)
          ) {

            pop_stability <-
              suppressWarnings(
                as.numeric(
                  final_tab$
                    POPULATION_SELECTION_FREQUENCY
                )
              )

          } else if (
            "STABILITY" %in%
              names(final_tab)
          ) {

            pop_stability <-
              suppressWarnings(
                as.numeric(
                  final_tab$STABILITY
                )
              )

          } else {

            pop_stability <-
              rep(
                NA_real_,
                nrow(final_tab)
              )
          }


          # --------------------------------------------------
          # Final evidence class
          # V3_CLASS is authoritative when present
          # --------------------------------------------------

          if (
            "V3_CLASS" %in%
              names(final_tab)
          ) {

            evidence_class <-
              as.character(
                final_tab$V3_CLASS
              )

          } else if (
            "EVIDENCE_CLASS" %in%
              names(final_tab)
          ) {

            evidence_class <-
              as.character(
                final_tab$EVIDENCE_CLASS
              )

          } else {

            evidence_class <-
              rep(
                "",
                nrow(final_tab)
              )
          }


          median_rank <-
            if (
              "MEDIAN_RANK" %in%
                names(final_tab)
            ) {

              suppressWarnings(
                as.numeric(
                  final_tab$MEDIAN_RANK
                )
              )

            } else {

              rep(
                NA_real_,
                nrow(final_tab)
              )
            }


          mean_gate <-
            if (
              "MEAN_GATE_SCORE" %in%
                names(final_tab)
            ) {

              suppressWarnings(
                as.numeric(
                  final_tab$MEAN_GATE_SCORE
                )
              )

            } else {

              rep(
                NA_real_,
                nrow(final_tab)
              )
            }


          gate_sd <-
            if (
              "SD_GATE_SCORE" %in%
                names(final_tab)
            ) {

              suppressWarnings(
                as.numeric(
                  final_tab$SD_GATE_SCORE
                )
              )

            } else {

              rep(
                NA_real_,
                nrow(final_tab)
              )
            }


          # --------------------------------------------------
          # Rank by final SGNN evidence first, then stability
          # --------------------------------------------------

          class_order <-
            c(
              ROBUST = 1,
              UNCERTAIN = 2,
              NOT_SUPPORTED = 3
            )


          class_priority <-
            unname(
              class_order[
                toupper(
                  evidence_class
                )
              ]
            )


          class_priority[
            is.na(class_priority)
          ] <- 4


          final_tab$.POP_STABILITY <-
            pop_stability

          final_tab$.EVIDENCE_CLASS <-
            evidence_class

          final_tab$.MEDIAN_RANK <-
            median_rank

          final_tab$.MEAN_GATE <-
            mean_gate

          final_tab$.GATE_SD <-
            gate_sd

          final_tab$.CLASS_PRIORITY <-
            class_priority


          final_tab <-
            final_tab[
              order(
                final_tab$.CLASS_PRIORITY,
                -final_tab$.POP_STABILITY,
                final_tab$.MEDIAN_RANK,
                -final_tab$.MEAN_GATE,
                final_tab$.DISPLAY_COVARIATE,
                na.last = TRUE
              ),
              ,
              drop = FALSE
            ]


          final_tab <-
            utils::head(
              final_tab,
              5L
            )


          display <-
            data.frame(
              Covariate =
                as.character(
                  final_tab$.DISPLAY_COVARIATE
                ),

              `Population Stability` =
                round(
                  final_tab$.POP_STABILITY,
                  3
                ),

              `Median Rank` =
                round(
                  final_tab$.MEDIAN_RANK,
                  2
                ),

              `Mean Gate Score` =
                round(
                  final_tab$.MEAN_GATE,
                  3
                ),

              `Gate SD` =
                round(
                  final_tab$.GATE_SD,
                  3
                ),

              `Evidence Class` =
                as.character(
                  final_tab$.EVIDENCE_CLASS
                ),

              check.names = FALSE,
              stringsAsFactors = FALSE
            )


          DT::datatable(
            display,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              ordering = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })



      # ======================================================
      # AI06 evidence review:
      # Classical SCM Forward Candidates
      #
      # Reads saved Classical Stage 08 packaged evidence first.
      # Falls back to saved Stage 07 forward candidates.
      #
      # Display only. No SCM or nlmixr2 rerun.
      # ======================================================

      # ======================================================
      # AI06 evidence review:
      # Classical Stage 07 Ranked Controlled Covariate Screen
      #
      # Uses the validated Stage 07 ranked-valid candidate table.
      # Shows the Top 5 candidates regardless of whether they
      # pass the formal forward-inclusion rule.
      #
      # Display only. No SCM or nlmixr2 rerun.
      # ======================================================

      output$ai06_scm_top5 <-
        DT::renderDT({

          # --------------------------------------------------
          # Current project
          # --------------------------------------------------

          project_value <-
            trimws(
              as.character(
                project_name()
              )
            )


          project_slug <-
            gsub(
              "[^A-Za-z0-9_-]+",
              "_",
              project_value
            )


          stage_root <-
            file.path(
              app_root,
              "projects",
              project_slug,
              "classical_poppk",
              "07_SCM"
            )


          # --------------------------------------------------
          # Find newest Stage 07 run containing the validated
          # ranked controlled-screen table
          # --------------------------------------------------

          scm_path <- NULL


          if (dir.exists(stage_root)) {

            runs <-
              list.dirs(
                stage_root,
                recursive = FALSE,
                full.names = TRUE
              )


            if (length(runs)) {

              run_mtime <-
                file.info(runs)$mtime


              runs <-
                runs[
                  order(
                    run_mtime,
                    decreasing = TRUE,
                    na.last = TRUE
                  )
                ]


              for (run_dir in runs) {

                candidate_path <-
                  file.path(
                    run_dir,
                    "Tables",
                    "stage07_ranked_valid_candidates.csv"
                  )


                if (file.exists(candidate_path)) {

                  scm_path <-
                    candidate_path

                  break
                }
              }
            }
          }


          if (is.null(scm_path)) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    paste(
                      "No saved Stage 07 Ranked Controlled",
                      "Covariate Screen was found."
                    )
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          # --------------------------------------------------
          # Read saved validated screen
          # --------------------------------------------------

          tab <-
            .aiw_read_saved_csv(
              scm_path
            )


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "Stage 07 Ranked Controlled Screen is empty."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          required <-
            c(
              "candidate_id",
              "delta_objf",
              "p_value",
              "theta_cov"
            )


          if (
            !all(
              required %in%
                names(tab)
            )
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    paste(
                      "Controlled screen is missing:",
                      paste(
                        setdiff(
                          required,
                          names(tab)
                        ),
                        collapse = ", "
                      )
                    )
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          # --------------------------------------------------
          # Sort by positive Delta OBJF improvement
          # --------------------------------------------------

          tab$.DELTA_OBJF <-
            suppressWarnings(
              as.numeric(
                tab$delta_objf
              )
            )


          tab <-
            tab[
              order(
                -tab$.DELTA_OBJF,
                na.last = TRUE
              ),
              ,
              drop = FALSE
            ]


          tab <-
            utils::head(
              tab,
              5L
            )


          # --------------------------------------------------
          # Decode candidate IDs
          #
          # WT_on_cl       -> WT / CL
          # CRCL_on_cl     -> CRCL / CL
          # SEX_MALE_on_vc -> SEX_MALE / Vc
          # --------------------------------------------------

          candidate_id <-
            as.character(
              tab$candidate_id
            )


          parameter <-
            ifelse(
              grepl(
                "_on_cl$",
                candidate_id,
                ignore.case = TRUE
              ),
              "CL",
              ifelse(
                grepl(
                  "_on_vc$",
                  candidate_id,
                  ignore.case = TRUE
                ),
                "Vc",
                ""
              )
            )


          covariate <-
            sub(
              "_on_(cl|vc)$",
              "",
              candidate_id,
              ignore.case = TRUE
            )


          # --------------------------------------------------
          # Formal Stage 07 forward-rule result
          # --------------------------------------------------

          forward_rule <-
            if (
              "passes_forward_rule" %in%
                names(tab)
            ) {

              raw <-
                tolower(
                  trimws(
                    as.character(
                      tab$passes_forward_rule
                    )
                  )
                )


              ifelse(
                raw %in%
                  c(
                    "true",
                    "t",
                    "1",
                    "yes",
                    "y"
                  ),
                "PASS",
                "FAIL"
              )

            } else {

              rep(
                "",
                nrow(tab)
              )
            }


          # --------------------------------------------------
          # AIC sanity result
          # --------------------------------------------------

          aic_sanity <-
            if (
              "aic_sanity_pass" %in%
                names(tab)
            ) {

              raw <-
                tolower(
                  trimws(
                    as.character(
                      tab$aic_sanity_pass
                    )
                  )
                )


              ifelse(
                raw %in%
                  c(
                    "true",
                    "t",
                    "1",
                    "yes",
                    "y"
                  ),
                "PASS",
                "FAIL"
              )

            } else {

              rep(
                "",
                nrow(tab)
              )
            }


          candidate_aic <-
            if (
              "candidate_AIC" %in%
                names(tab)
            ) {

              suppressWarnings(
                as.numeric(
                  tab$candidate_AIC
                )
              )

            } else {

              rep(
                NA_real_,
                nrow(tab)
              )
            }


          # --------------------------------------------------
          # Scientist-facing display
          # --------------------------------------------------

          display <-
            data.frame(

              Rank =
                seq_len(
                  nrow(tab)
                ),

              Parameter =
                parameter,

              Covariate =
                covariate,

              `Delta OBJF` =
                round(
                  suppressWarnings(
                    as.numeric(
                      tab$delta_objf
                    )
                  ),
                  3
                ),

              `p-value` =
                signif(
                  suppressWarnings(
                    as.numeric(
                      tab$p_value
                    )
                  ),
                  3
                ),

              Theta =
                round(
                  suppressWarnings(
                    as.numeric(
                      tab$theta_cov
                    )
                  ),
                  3
                ),

              `Candidate AIC` =
                round(
                  candidate_aic,
                  3
                ),

              `AIC Sanity` =
                aic_sanity,

              `Forward Rule` =
                forward_rule,

              check.names = FALSE,
              stringsAsFactors = FALSE
            )


          DT::datatable(
            display,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              ordering = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


register_browser(
        "ai06",
        "06_AI_Model_Specification",
        c(
          "final_specification",
          "scientist_review"
        )
      )

      register_browser(
        "ai07",
        "07_AI_NLME_Refit",
        c(
          "model_comparison",
          "covariate_effect"
        )
      )

      register_browser(
        "ai08",
        "08_AI_Qualification",
        c(
          "npde_summary",
          "qualification_decision"
        )
      )

      register_browser(
        "ai09",
        "09_Final_Comparison",
        c(
          "three_model_comparison",
          "final_decision"
        )
      )


      # ------------------------------------------------------
      # Common run wrapper
      # ------------------------------------------------------

      run_backend <- function(
          backend_file,
          preferred,
          arguments,
          message_text) {

        result <- tryCatch(

          shiny::withProgress(
            message = message_text,
            value = 0.1,
            {

              x <- .aiw_backend_call(
                app_root =
                  app_root,
                backend_file =
                  backend_file,
                preferred_functions =
                  preferred,
                arguments =
                  arguments
              )

              shiny::incProgress(
                0.9
              )

              x
            }
          ),

          error = function(e) e
        )


        if (
          inherits(
            result,
            "error"
          )
        ) {

          shiny::showNotification(
            conditionMessage(
              result
            ),
            type = "error",
            duration = NULL
          )

          return(NULL)
        }


        shiny::showNotification(
          "Stage completed.",
          type = "message"
        )

        bump_refresh()

        result
      }


      # ------------------------------------------------------
      # AI01
      # ------------------------------------------------------

      shiny::observeEvent(
        input$run_ai01,
        {

          run_backend(
            "ai_stage01_backend.R",
            c(
              ".ai1_run"
            ),
            list(
              app_root =
                app_root,
              project_name =
                project_name()
            ),
            "Generating AI01 subject-level dataset..."
          )
        }
      )


      # ------------------------------------------------------
      # AI02
      # ------------------------------------------------------

      shiny::observeEvent(
        input$run_ai02,
        {

          run_backend(
            "ai_stage02_backend.R",
            c(
              ".ai2_run"
            ),
            list(
              app_root =
                app_root,
              project_name =
                project_name()
            ),
            "Running XGBoost..."
          )
        }
      )


      # ------------------------------------------------------
      # AI03
      # Background SHAP execution with live status polling
      # ------------------------------------------------------

      shiny::observeEvent(
        input$run_ai03,
        {

          log_path <- file.path(
            .aiui_ai_root(
              app_root,
              project_name()
            ),
            "03_SHAP",
            "ui_ai03_launcher.log"
          )

          dir.create(
            dirname(log_path),
            recursive = TRUE,
            showWarnings = FALSE
          )


          # Do not launch another SHAP job if the current log
          # still appears active from this Shiny session.

          if (isTRUE(
            ai03_launched()
          )) {

            shiny::showNotification(
              paste(
                "A SHAP job has already been launched",
                "from this Shiny session."
              ),
              type = "warning"
            )

            return()
          }


          expr <- paste0(

            "app_root <- ",
            .aiw_r_string(app_root),
            ";",

            "cat('===== AI03 STARTED =====\\n');",

            "source(file.path(app_root,'R','ai_stage03_backend.R'));",

            "result <- .ai3_run(",
            "app_root=app_root,",
            "project_name=",
            .aiw_r_string(project_name()),
            ");",

            "cat('\\n===== AI03 STATUS =====\\n');",
            "print(result$status);",

            "cat('\\n===== AI03 OUTPUT =====\\n');",
            "print(result$output_dir);",

            "cat('\\n===== AI03 COMPLETE =====\\n');"
          )


          status <- tryCatch(

            system2(
              "Rscript",
              c(
                "-e",
                shQuote(expr)
              ),
              stdout = log_path,
              stderr = log_path,
              wait = FALSE
            ),

            error = function(e) e
          )


          if (
            inherits(
              status,
              "error"
            )
          ) {

            shiny::showNotification(
              conditionMessage(status),
              type = "error",
              duration = NULL
            )

          } else {

            ai03_launched(TRUE)

            shiny::showNotification(
              paste(
                "SHAP launched in the background.",
                "This page will update automatically."
              ),
              type = "message",
              duration = 8
            )
          }
        }
      )


      output$ai03_progress <-
        shiny::renderUI({

          shiny::invalidateLater(
            1500,
            session
          )

          log_path <- file.path(
            .aiui_ai_root(
              app_root,
              project_name()
            ),
            "03_SHAP",
            "ui_ai03_launcher.log"
          )


          if (!file.exists(log_path)) {

            return(
              shiny::div(
                class = "clinical-note",
                "No UI-launched SHAP job."
              )
            )
          }


          lines <- readLines(
            log_path,
            warn = FALSE
          )

          joined <- paste(
            lines,
            collapse = "\n"
          )


          complete <- grepl(
            "===== AI03 COMPLETE =====",
            joined,
            fixed = TRUE
          )

          failed <- grepl(
            "Execution halted|Error in |Traceback",
            joined
          )


          if (complete) {

            ai03_launched(FALSE)

            return(
              shiny::tagList(

                shiny::tags$b(
                  "SHAP complete"
                ),

                shiny::tags$progress(
                  value = 100,
                  max = 100,
                  style =
                    "width:100%; height:18px;"
                ),

                shiny::div(
                  class = "subtle",
                  "Saved AI03 results are ready."
                )
              )
            )
          }


          if (failed) {

            ai03_launched(FALSE)

            return(
              shiny::div(
                class = "clinical-note",
                shiny::tags$b(
                  "SHAP job stopped with an error."
                ),
                shiny::tags$br(),
                "See the live log below."
              )
            )
          }


          shiny::tagList(

            shiny::tags$b(
              "SHAP running"
            ),

            # No false percentage: this is intentionally
            # indeterminate until the worker exposes exact
            # unit-level progress.

            shiny::tags$progress(
              max = 100,
              style =
                "width:100%; height:18px;"
            ),

            shiny::div(
              class = "subtle",
              paste(
                "The Shiny session remains responsive.",
                "Results will reload after completion."
              )
            )
          )
        })


      output$ai03_live_log <-
        shiny::renderText({

          shiny::invalidateLater(
            1500,
            session
          )

          log_path <- file.path(
            .aiui_ai_root(
              app_root,
              project_name()
            ),
            "03_SHAP",
            "ui_ai03_launcher.log"
          )


          if (!file.exists(log_path)) {
            return("")
          }


          x <- readLines(
            log_path,
            warn = FALSE
          )
paste(
            tail(
              x,
              12
            ),
            collapse = "\n"
          )
        })


      # ------------------------------------------------------
      # AI04 prepare / smoke
      # ------------------------------------------------------

      shiny::observeEvent(
        input$run_ai04_prepare,
        {

          run_backend(
            "ai_stage04_backend.R",
            c(
              ".ai4_run"
            ),
            list(
              app_root =
                app_root,
              project_name =
                project_name(),
              run_mode =
                "prepare",
              device =
                "cpu"
            ),
            "Preparing SGNN..."
          )
        }
      )


      shiny::observeEvent(
        input$run_ai04_smoke,
        {

          root <- .aiw_stage_root(
            app_root,
            project_name(),
            "04_SGNN"
          )

          dir.create(
            root,
            recursive = TRUE,
            showWarnings = FALSE
          )


          runtime <- .aiw_ai04_runtime_status(
            app_root,
            project_name()
          )


          if (
            !is.null(runtime$status) &&
            identical(
              runtime$status,
              "IN PROGRESS"
            )
          ) {

            shiny::showNotification(
              "An SGNN job is already in progress.",
              type = "warning"
            )

            return()
          }


          log_path <- file.path(
            root,
            "ui_ai04_smoke_launcher.log"
          )

          worker_script <- file.path(
            root,
            "ui_ai04_smoke_worker.R"
          )

          started_file <- file.path(
            root,
            "ui_ai04_full_started.txt"
          )


          if (file.exists(log_path)) {
            unlink(log_path)
          }


          writeLines(
            format(
              Sys.time(),
              "%Y-%m-%d %H:%M:%S %Z"
            ),
            started_file
          )


          worker_lines <- c(

            paste0(
              "app_root <- ",
              .aiw_r_string(
                app_root
              )
            ),

            paste0(
              "project_name <- ",
              .aiw_r_string(
                project_name()
              )
            ),

            "cat('===== AI04 SMOKE STARTED =====\\n')",

            paste0(
              "source(file.path(",
              "app_root, 'R', ",
              "'ai_stage04_backend.R'))"
            ),

            paste0(
              "result <- .ai4_run(",
              "app_root = app_root, ",
              "project_name = project_name, ",
              "run_mode = 'smoke', ",
              "device = 'cpu')"
            ),

            "cat('\\n===== AI04 SMOKE STATUS =====\\n')",

            "print(result$status)",

            "cat('\\n===== AI04 SMOKE OUTPUT =====\\n')",

            "print(result$output_dir)",

            "cat('\\n===== AI04 SMOKE COMPLETE =====\\n')"
          )


          writeLines(
            worker_lines,
            worker_script,
            useBytes = TRUE
          )


          status <- tryCatch(

            system2(
              "Rscript",
              args = worker_script,
              stdout = log_path,
              stderr = log_path,
              wait = FALSE
            ),

            error = function(e) e
          )


          if (
            inherits(
              status,
              "error"
            )
          ) {

            shiny::showNotification(
              conditionMessage(
                status
              ),
              type = "error",
              duration = NULL
            )

          } else {

            ai04_launched(
              TRUE
            )

            shiny::showNotification(
              paste(
                "SGNN smoke test launched in the background.",
                "The application will remain responsive."
              ),
              type = "message",
              duration = 8
            )

            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # AI04 full - launch in background
      #
      # A physical worker R script is written and executed.
      # This avoids locale-dependent quoting problems in
      # Rscript -e expressions.
      # ------------------------------------------------------

      shiny::observeEvent(
        input$run_ai04_full,
        {

          runtime <- .aiw_ai04_runtime_status(
            app_root,
            project_name()
          )


          if (
            !is.null(
              runtime$status
            ) &&
            identical(
              runtime$status,
              "IN PROGRESS"
            )
          ) {

            shiny::showNotification(
              "A full SGNN run is already in progress.",
              type = "warning"
            )

            return()
          }


          root <- .aiw_stage_root(
            app_root,
            project_name(),
            "04_SGNN"
          )


          dir.create(
            root,
            recursive = TRUE,
            showWarnings = FALSE
          )


          log_path <- file.path(
            root,
            "ui_ai04_full_launcher.log"
          )


          worker_script <- file.path(
            root,
            "ui_ai04_full_worker.R"
          )


          started_file <- file.path(
            root,
            "ui_ai04_full_started.txt"
          )


          # Clear stale launcher output.

          if (file.exists(log_path)) {
            unlink(log_path)
          }


          writeLines(
            format(
              Sys.time(),
              "%Y-%m-%d %H:%M:%S %Z"
            ),
            started_file
          )


          worker_lines <- c(

            paste0(
              "app_root <- ",
              .aiw_r_string(
                app_root
              )
            ),

            paste0(
              "project_name <- ",
              .aiw_r_string(
                project_name()
              )
            ),

            "cat('===== AI04 FULL STARTED =====\\n')",

            paste0(
              "source(file.path(",
              "app_root, 'R', ",
              "'ai_stage04_backend.R'))"
            ),

            paste0(
              "result <- .ai4_run(",
              "app_root = app_root, ",
              "project_name = project_name, ",
              "run_mode = 'full', ",
              "device = 'cpu')"
            ),

            "cat('\\n===== AI04 FULL STATUS =====\\n')",

            "print(result$status)",

            "cat('\\n===== AI04 OUTPUT =====\\n')",

            "print(result$output_dir)",

            "cat('\\n===== AI04 FULL COMPLETE =====\\n')"
          )


          writeLines(
            worker_lines,
            worker_script,
            useBytes = TRUE
          )


          status <- tryCatch(

            system2(
              "Rscript",
              args =
                worker_script,
              stdout =
                log_path,
              stderr =
                log_path,
              wait =
                FALSE
            ),

            error =
              function(e) e
          )


          if (
            inherits(
              status,
              "error"
            )
          ) {

            shiny::showNotification(
              conditionMessage(
                status
              ),
              type = "error",
              duration = NULL
            )

          } else {

            ai04_launched(
              TRUE
            )

            shiny::showNotification(
              paste(
                "Full SGNN launched.",
                "Progress will update from the SGNN execution log."
              ),
              type = "message",
              duration = 8
            )

            bump_refresh()
          }
        }
      )


      output$ai04_progress <-
        shiny::renderUI({

          runtime <- .aiw_ai04_runtime_status(
            app_root,
            project_name()
          )


          if (
            !is.null(runtime$status) &&
            identical(
              runtime$status,
              "IN PROGRESS"
            )
          ) {

            shiny::invalidateLater(
              1500,
              session
            )
          }


          if (is.null(
            runtime$status
          )) {

            return(
              shiny::div(
                class = "clinical-note",
                "No full SGNN run launched from the UI."
              )
            )
          }


          if (identical(
            runtime$status,
            "IN PROGRESS"
          )) {

            return(
              shiny::div(
                style =
                  paste0(
                    "border:1px solid #bdd3ee;",
                    "background:#eef5ff;",
                    "border-radius:8px;",
                    "padding:12px;",
                    "margin:8px 0 12px 0;"
                  ),

                shiny::div(
                  style =
                    "font-weight:700;",
                  "SGNN V3.0.1 - Integration/Testing"
                ),

                shiny::div(
                  style =
                    paste0(
                      "font-weight:700;",
                      "margin-top:5px;"
                    ),
                  "IN PROGRESS"
                ),

                shiny::div(
                  style =
                    paste0(
                      "font-family:monospace;",
                      "font-size:14px;",
                      "margin-top:7px;"
                    ),
                  runtime$detail
                )
              )
            )
          }


          if (identical(
            runtime$status,
            "COMPLETE"
          )) {

            ai04_launched(
              FALSE
            )

            return(
              shiny::div(
                style =
                  paste0(
                    "border:1px solid #acd0ad;",
                    "background:#edf7ed;",
                    "border-radius:8px;",
                    "padding:12px;",
                    "margin:8px 0 12px 0;"
                  ),

                shiny::tags$b(
                  "SGNN V3.0.1 - Integration/Testing"
                ),

                shiny::tags$br(),

                shiny::tags$b(
                  "COMPLETE"
                )
              )
            )
          }


          shiny::div(
            style =
              paste0(
                "border:1px solid #e0abab;",
                "background:#fdecec;",
                "border-radius:8px;",
                "padding:12px;",
                "margin:8px 0 12px 0;"
              ),

            shiny::tags$b(
              "SGNN V3.0.1 - Integration/Testing"
            ),

            shiny::tags$br(),

            shiny::tags$b(
              "ERROR"
            ),

            shiny::tags$br(),

            runtime$detail
          )
        })


      output$ai04_launcher_status <-
        shiny::renderText({

          runtime <- .aiw_ai04_runtime_status(
            app_root,
            project_name()
          )


          # Poll only while an SGNN job is genuinely running.
          # Once COMPLETE or ERROR is observed, polling stops.

          if (
            !is.null(runtime$status) &&
            identical(
              runtime$status,
              "IN PROGRESS"
            )
          ) {

            shiny::invalidateLater(
              1500,
              session
            )
          }


          if (
            is.null(runtime$status) ||
            !length(runtime$lines)
          ) {

            return("")
          }


          if (
            runtime$status %in%
              c(
                "COMPLETE",
                "ERROR"
              )
          ) {

            ai04_launched(
              FALSE
            )
          }


          paste(
            tail(
              runtime$lines,
              12
            ),
            collapse = "\n"
          )
        })


      # ------------------------------------------------------
      # AI05
      # ------------------------------------------------------

      shiny::observeEvent(
        input$run_ai05,
        {

          run_backend(
            "ai_stage05_consensus.R",
            c(
              ".ai5_run"
            ),
            list(
              app_root =
                app_root,
              project_name =
                project_name()
            ),
            "Building AI05 consensus..."
          )
        }
      )


      # ------------------------------------------------------
      # AI06
      # ------------------------------------------------------

      load_ai06 <- function() {

        info <- .aiui_latest_ai06(
          app_root,
          project_name()
        )

        ai06_info(
          info
        )


        if (is.null(info)) {

          ai06_state(
            NULL
          )

          shiny::updateSelectInput(
            session,
            "candidate",
            choices = character()
          )

          return()
        }


        # ==================================================
        # AI06 finalized review persistence
        #
        # Once AI06 has been finalized, reload the completed
        # scientist-review record rather than reverting to the
        # original blank review template.
        #
        # This preserves:
        #   INCLUDE
        #   NLME_QUEUE_ORDER
        #   SPEC_MODE
        #   SELECTED_FORM
        #   reference / scale / threshold / level
        #   scientist rationale
        # ==================================================

        completed_path <-
          file.path(
            info$run_dir,
            "Tables",
            "ai06_scientist_review_completed.csv"
          )


        completed_tab <-
          if (
            file.exists(
              completed_path
            )
          ) {

            tryCatch(
              utils::read.csv(
                completed_path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )

          } else {

            NULL
          }


        tab <-
          if (
            !is.null(completed_tab) &&
            nrow(completed_tab)
          ) {

            completed_tab

          } else if (
            !is.null(
              info$template
            )
          ) {

            info$template

          } else {

            info$final
          }


        # ==================================================
        # AI06 persistent NLME queue order
        #
        # Preserve an existing queue order when available.
        # For older AI06 artifacts without the field, initialize
        # included candidates in their existing table order.
        # ==================================================

        if (
          !is.null(tab) &&
          nrow(tab)
        ) {

          if (
            !"NLME_QUEUE_ORDER" %in%
              names(tab)
          ) {

            tab$NLME_QUEUE_ORDER <-
              rep(
                NA_integer_,
                nrow(tab)
              )


            if (
              "INCLUDE" %in%
                names(tab)
            ) {

              include_value <-
                tolower(
                  trimws(
                    as.character(
                      tab$INCLUDE
                    )
                  )
                )


              included <-
                which(
                  include_value %in%
                    c(
                      "true",
                      "t",
                      "1",
                      "yes",
                      "y"
                    )
                )


              if (length(included)) {

                tab$NLME_QUEUE_ORDER[
                  included
                ] <-
                  seq_along(
                    included
                  )
              }
            }
          }


          tab$NLME_QUEUE_ORDER <-
            suppressWarnings(
              as.integer(
                tab$NLME_QUEUE_ORDER
              )
            )
        }


        ai06_state(
          tab
        )


        if (
          !is.null(tab) &&
          nrow(tab)
        ) {

          labels <- paste(
            tab$TARGET,
            tab$SOURCE_COVARIATE,
            tab$CONSENSUS_CLASS,
            sep = " | "
          )

          shiny::updateSelectInput(
            session,
            "candidate",
            choices =
              stats::setNames(
                seq_len(
                  nrow(tab)
                ),
                labels
              ),
            selected = 1
          )
        }
      }


      shiny::observeEvent(
        list(
          project_name(),
          input$refresh
        ),
        {

          load_ai06()
        },
        ignoreInit = FALSE
      )


      shiny::observeEvent(
        input$create_ai06,
        {

          result <- run_backend(
            "ai_stage06_specification.R",
            c(
              ".ai6_create_template"
            ),
            list(
              app_root =
                app_root,
              project_name =
                project_name()
            ),
            "Creating AI06 scientist-review template..."
          )

          if (!is.null(result)) {
            load_ai06()
          }
        }
      )


      # ======================================================
      # AI06 standard/custom model specification server
      #
      # STANDARD:
      #   continuous positive -> POWER_MEDIAN
      #   continuous non-positive -> CENTERED_10_MEDIAN
      #   binary -> BINARY_LEVEL
      #
      # CUSTOM:
      #   exposes all AI07-supported transform controls
      #
      # ML/SHAP suggestions are displayed as evidence only.
      # They do not automatically dictate the NLME model form.
      # ======================================================


      # ------------------------------------------------------
      # Current subject-level AI dataset
      # ------------------------------------------------------

      ai06_subject_data <-
        shiny::reactive({

          project_value <-
            trimws(
              as.character(
                project_name()
              )
            )


          project_slug <-
            gsub(
              "[^A-Za-z0-9_-]+",
              "_",
              project_value
            )


          project_root <-
            file.path(
              app_root,
              "projects",
              project_slug
            )


          preferred <-
            file.path(
              project_root,
              "input",
              "subject_level_ai_dataset.csv"
            )


          candidates <-
            character()


          if (file.exists(preferred)) {

            candidates <-
              c(
                candidates,
                preferred
              )
          }


          stage05_candidates <-
            list.files(
              project_root,
              pattern =
                "stage05_subject_level_ai_dataset[.]csv$",
              recursive = TRUE,
              full.names = TRUE
            )


          if (length(stage05_candidates)) {

            mtimes <-
              file.info(
                stage05_candidates
              )$mtime


            stage05_candidates <-
              stage05_candidates[
                order(
                  mtimes,
                  decreasing = TRUE,
                  na.last = TRUE
                )
              ]


            candidates <-
              c(
                candidates,
                stage05_candidates
              )
          }


          candidates <-
            unique(
              candidates
            )


          if (!length(candidates)) {
            return(NULL)
          }


          for (candidate_path in candidates) {

            tab <-
              tryCatch(
                utils::read.csv(
                  candidate_path,
                  stringsAsFactors = FALSE,
                  check.names = FALSE
                ),
                error =
                  function(e) NULL
              )


            if (
              !is.null(tab) &&
              nrow(tab)
            ) {

              return(tab)
            }
          }


          NULL
        })


      # ------------------------------------------------------
      # Determine the STANDARD model specification
      # ------------------------------------------------------

      ai06_standard_spec <-
        function(
          row,
          data = NULL) {

          covariate <-
            trimws(
              as.character(
                row$SOURCE_COVARIATE[1]
              )
            )


          result <-
            list(
              valid = FALSE,
              kind = "",
              form = "",
              reference_value = NA_real_,
              reference_display = "",
              scale_value = NA_real_,
              threshold_value = NA_real_,
              level_value = "",
              level_display = "",
              note = ""
            )


          if (
            !nzchar(covariate)
          ) {

            result$note <-
              "No source covariate is available."

            return(result)
          }


          if (
            is.null(data) ||
            !covariate %in%
              names(data)
          ) {

            result$note <-
              paste(
                "The source dataset is unavailable for automatic",
                "covariate-type detection.",
                "Use Custom / Advanced specification."
              )

            return(result)
          }


          x <-
            data[[covariate]]


          x <-
            x[
              !is.na(x)
            ]


          if (!length(x)) {

            result$note <-
              paste(
                "No non-missing values are available for",
                covariate
              )

            return(result)
          }


          x_character <-
            trimws(
              as.character(x)
            )


          x_character <-
            x_character[
              nzchar(x_character)
            ]


          levels_observed <-
            unique(
              x_character
            )


          # --------------------------------------------------
          # Binary covariate
          # --------------------------------------------------

          if (
            length(levels_observed) == 2L
          ) {

            result$valid <- TRUE
            result$kind <- "BINARY"
            result$form <- "BINARY_LEVEL"


            if (
              "1" %in%
                levels_observed
            ) {

              effect_level <- "1"

            } else {

              counts <-
                table(
                  factor(
                    x_character,
                    levels =
                      levels_observed
                  )
                )


              # Use the less frequent category as the modeled
              # effect when no explicit 0/1 coding exists.
              effect_level <-
                names(
                  counts
                )[
                  which.min(
                    counts
                  )
                ]
            }


            result$level_value <-
              effect_level


            result$level_display <-
              paste0(
                effect_level,
                " vs all other observed levels"
              )


            result$reference_display <-
              paste(
                setdiff(
                  levels_observed,
                  effect_level
                ),
                collapse = ", "
              )


            result$note <-
              paste(
                "Standard binary categorical main effect.",
                "AI07 estimates the selected level relative",
                "to the remaining reference level."
              )


            return(result)
          }


          # --------------------------------------------------
          # Numeric continuous covariate
          # --------------------------------------------------

          x_numeric <-
            suppressWarnings(
              as.numeric(
                x_character
              )
            )


          if (
            length(x_numeric) &&
            all(
              is.finite(
                x_numeric
              )
            ) &&
            length(
              unique(
                x_numeric
              )
            ) > 2L
          ) {

            reference <-
              stats::median(
                x_numeric,
                na.rm = TRUE
              )


            result$valid <- TRUE
            result$kind <- "CONTINUOUS"


            if (
              is.finite(reference) &&
              reference > 0 &&
              all(
                x_numeric > 0
              )
            ) {

              result$form <-
                "POWER_MEDIAN"


              result$reference_display <-
                paste0(
                  "Automatic cohort median (preview: ",
                  format(
                    round(
                      reference,
                      3
                    ),
                    trim = TRUE
                  ),
                  ")"
                )


              result$note <-
                paste(
                  "Standard normalized power relationship.",
                  "AI07 calculates the subject-level cohort",
                  "median automatically during fitting."
                )

            } else {

              result$form <-
                "CENTERED_10_MEDIAN"


              result$reference_display <-
                paste0(
                  "Automatic cohort median (preview: ",
                  format(
                    round(
                      reference,
                      3
                    ),
                    trim = TRUE
                  ),
                  ")"
                )


              result$scale_value <- 10


              result$note <-
                paste(
                  "Values are not all positive, so the standard",
                  "fallback is median centering with scale 10."
                )
            }


            return(result)
          }


          # --------------------------------------------------
          # More than two non-numeric levels
          # --------------------------------------------------

          result$note <-
            paste(
              covariate,
              "does not fit the automatic continuous or binary",
              "standard specification.",
              "Use Custom / Advanced specification."
            )


          result
        }


      # ------------------------------------------------------
      # Current candidate row
      # ------------------------------------------------------

      ai06_candidate_row <-
        shiny::reactive({

          tab <- ai06_state()


          shiny::req(
            !is.null(tab),
            nrow(tab),
            input$candidate
          )


          i <-
            suppressWarnings(
              as.integer(
                input$candidate
              )
            )


          shiny::req(
            is.finite(i),
            i >= 1L,
            i <= nrow(tab)
          )


          tab[
            i,
            ,
            drop = FALSE
          ]
        })


      # ------------------------------------------------------
      # Dynamic scientist-facing model specification
      # ------------------------------------------------------

      output$ai06_model_spec_ui <-
        shiny::renderUI({

          row <-
            ai06_candidate_row()


          mode <-
            if (
              is.null(
                input$ai06_spec_mode
              ) ||
              !nzchar(
                input$ai06_spec_mode
              )
            ) {

              "STANDARD"

            } else {

              input$ai06_spec_mode
            }


          ai_suggested <-
            if (
              "AI_SUGGESTED_FORM" %in%
                names(row) &&
              !is.na(
                row$AI_SUGGESTED_FORM[1]
              )
            ) {

              as.character(
                row$AI_SUGGESTED_FORM[1]
              )

            } else {

              ""
            }


          shap_relationship <-
            if (
              "SHAP_RELATIONSHIP" %in%
                names(row) &&
              !is.na(
                row$SHAP_RELATIONSHIP[1]
              )
            ) {

              as.character(
                row$SHAP_RELATIONSHIP[1]
              )

            } else {

              ""
            }


          shap_threshold <-
            if (
              "SHAP_THRESHOLD" %in%
                names(row)
            ) {

              suppressWarnings(
                as.numeric(
                  row$SHAP_THRESHOLD[1]
                )
              )

            } else {

              NA_real_
            }


          evidence_ui <-
            shiny::wellPanel(

              shiny::tags$b(
                "AI evidence for context"
              ),

              shiny::tags$br(),

              shiny::tags$span(
                paste0(
                  "AI suggested form: ",
                  ifelse(
                    nzchar(ai_suggested),
                    ai_suggested,
                    "None"
                  )
                )
              ),

              shiny::tags$br(),

              shiny::tags$span(
                paste0(
                  "SHAP relationship: ",
                  ifelse(
                    nzchar(shap_relationship),
                    shap_relationship,
                    "None"
                  )
                )
              ),

              if (
                is.finite(
                  shap_threshold
                )
              ) {

                shiny::tagList(
                  shiny::tags$br(),
                  shiny::tags$span(
                    paste0(
                      "SHAP suggested threshold: ",
                      round(
                        shap_threshold,
                        3
                      )
                    )
                  )
                )

              } else {

                NULL
              },

              shiny::tags$br(),

              shiny::tags$small(
                paste(
                  "These AI findings are supporting evidence.",
                  "They do not automatically determine the",
                  "NLME model form."
                )
              )
            )


          # ==================================================
          # STANDARD MODE
          # ==================================================

          if (
            identical(
              mode,
              "STANDARD"
            )
          ) {

            spec <-
              ai06_standard_spec(
                row,
                ai06_subject_data()
              )


            if (!isTRUE(spec$valid)) {

              return(
                shiny::tagList(

                  shiny::wellPanel(
                    shiny::tags$b(
                      "Standard specification unavailable"
                    ),
                    shiny::tags$br(),
                    shiny::tags$span(
                      spec$note
                    )
                  ),

                  evidence_ui
                )
              )
            }


            if (
              identical(
                spec$kind,
                "CONTINUOUS"
              )
            ) {

              standard_panel <-
                shiny::wellPanel(

                  shiny::tags$b(
                    "Standard NLME specification"
                  ),

                  shiny::tags$br(),

                  shiny::tags$span(
                    paste0(
                      "Model form: ",
                      if (
                        identical(
                          spec$form,
                          "POWER_MEDIAN"
                        )
                      ) {
                        "Power model normalized to cohort median"
                      } else {
                        "Median-centered continuous model"
                      }
                    )
                  ),

                  shiny::tags$br(),

                  shiny::tags$span(
                    paste0(
                      "AI07 form: ",
                      spec$form
                    )
                  ),

                  shiny::tags$br(),

                  shiny::tags$span(
                    paste0(
                      "Reference: ",
                      spec$reference_display
                    )
                  ),

                  if (
                    is.finite(
                      spec$scale_value
                    )
                  ) {

                    shiny::tagList(
                      shiny::tags$br(),
                      shiny::tags$span(
                        paste0(
                          "Scale: ",
                          spec$scale_value
                        )
                      )
                    )

                  } else {

                    NULL
                  },

                  shiny::tags$br(),

                  shiny::tags$small(
                    spec$note
                  )
                )

            } else {

              standard_panel <-
                shiny::wellPanel(

                  shiny::tags$b(
                    "Standard NLME specification"
                  ),

                  shiny::tags$br(),

                  shiny::tags$span(
                    "Model form: Categorical main effect"
                  ),

                  shiny::tags$br(),

                  shiny::tags$span(
                    paste0(
                      "AI07 form: ",
                      spec$form
                    )
                  ),

                  shiny::tags$br(),

                  shiny::tags$span(
                    paste0(
                      "Reference level: ",
                      spec$reference_display
                    )
                  ),

                  shiny::tags$br(),

                  shiny::tags$span(
                    paste0(
                      "Effect level: ",
                      spec$level_value
                    )
                  ),

                  shiny::tags$br(),

                  shiny::tags$small(
                    spec$note
                  )
                )
            }


            return(
              shiny::tagList(
                standard_panel,
                evidence_ui
              )
            )
          }


          # ==================================================
          # CUSTOM / ADVANCED MODE
          # ==================================================

          selected_form <-
            if (
              "SELECTED_FORM" %in%
                names(row) &&
              !is.na(
                row$SELECTED_FORM[1]
              ) &&
              nzchar(
                trimws(
                  as.character(
                    row$SELECTED_FORM[1]
                  )
                )
              )
            ) {

              as.character(
                row$SELECTED_FORM[1]
              )

            } else {

              ""
            }


          numeric_row_value <-
            function(name) {

              if (
                !name %in%
                  names(row)
              ) {
                return(
                  NA_real_
                )
              }


              suppressWarnings(
                as.numeric(
                  row[[name]][1]
                )
              )
            }


          level_value <-
            if (
              "SELECTED_LEVEL" %in%
                names(row) &&
              !is.na(
                row$SELECTED_LEVEL[1]
              )
            ) {

              as.character(
                row$SELECTED_LEVEL[1]
              )

            } else {

              ""
            }


          shiny::tagList(

            shiny::wellPanel(

              shiny::tags$b(
                "Custom / Advanced NLME specification"
              ),

              shiny::tags$br(),

              shiny::tags$small(
                paste(
                  "Use these controls only when deliberately",
                  "overriding the standard parameterization."
                )
              ),

              shiny::selectInput(
                session$ns("selected_form"),
                "NLME model form",
                choices =
                  c(
                    "Select..." = "",
                    "Power — automatic median" =
                      "POWER_MEDIAN",
                    "Power — custom reference" =
                      "POWER_CUSTOM",
                    "Centered / 10 — automatic median" =
                      "CENTERED_10_MEDIAN",
                    "Centered — custom reference and scale" =
                      "CENTERED_CUSTOM",
                    "Threshold / piecewise binary effect" =
                      "THRESHOLD",
                    "Categorical level effect" =
                      "BINARY_LEVEL"
                  ),
                selected =
                  selected_form
              ),

              shiny::fluidRow(

                shiny::column(
                  3,

                  shiny::numericInput(
                    session$ns("reference_value"),
                    "Reference value",
                    numeric_row_value(
                      "REFERENCE_VALUE"
                    )
                  )
                ),

                shiny::column(
                  3,

                  shiny::numericInput(
                    session$ns("scale_value"),
                    "Scale",
                    numeric_row_value(
                      "SCALE_VALUE"
                    )
                  )
                ),

                shiny::column(
                  3,

                  shiny::numericInput(
                    session$ns("threshold"),
                    "Threshold value",
                    numeric_row_value(
                      "SELECTED_THRESHOLD"
                    )
                  )
                ),

                shiny::column(
                  3,

                  shiny::textInput(
                    session$ns("selected_level"),
                    "Effect category / level",
                    level_value
                  )
                )
              )
            ),

            evidence_ui
          )
        })


      shiny::observeEvent(
        input$candidate,
        {

          tab <- ai06_state()

          shiny::req(
            !is.null(tab),
            nrow(tab),
            input$candidate
          )

          i <- as.integer(
            input$candidate
          )

          row <- tab[
            i,
            ,
            drop = FALSE
          ]


          saved_mode <-
            if (
              "SPEC_MODE" %in%
                names(row) &&
              !is.na(
                row$SPEC_MODE[1]
              ) &&
              as.character(
                row$SPEC_MODE[1]
              ) %in%
                c(
                  "STANDARD",
                  "CUSTOM"
                )
            ) {

              as.character(
                row$SPEC_MODE[1]
              )

            } else {

              current_form <-
                if (
                  "SELECTED_FORM" %in%
                    names(row) &&
                  !is.na(
                    row$SELECTED_FORM[1]
                  )
                ) {

                  toupper(
                    trimws(
                      as.character(
                        row$SELECTED_FORM[1]
                      )
                    )
                  )

                } else {

                  ""
                }


              if (
                current_form %in%
                  c(
                    "POWER_CUSTOM",
                    "CENTERED_CUSTOM",
                    "THRESHOLD"
                  )
              ) {

                "CUSTOM"

              } else {

                "STANDARD"
              }
            }


          shiny::updateRadioButtons(
            session,
            "ai06_spec_mode",
            selected =
              saved_mode
          )


          shiny::updateCheckboxInput(
            session,
            "include",
            value =
              isTRUE(
                as.logical(
                  row$INCLUDE[1]
                )
              )
          )


          shiny::updateSelectInput(
            session,
            "selected_form",
            selected =
              ifelse(
                is.na(
                  row$SELECTED_FORM[1]
                ),
                "",
                as.character(
                  row$SELECTED_FORM[1]
                )
              )
          )


          numeric_value <- function(name) {

            if (!name %in%
                names(row)) {
              return(
                NA_real_
              )
            }

            suppressWarnings(
              as.numeric(
                row[[name]][1]
              )
            )
          }


          shiny::updateNumericInput(
            session,
            "reference_value",
            value =
              numeric_value(
                "REFERENCE_VALUE"
              )
          )

          shiny::updateNumericInput(
            session,
            "scale_value",
            value =
              numeric_value(
                "SCALE_VALUE"
              )
          )

          shiny::updateNumericInput(
            session,
            "threshold",
            value =
              numeric_value(
                "SELECTED_THRESHOLD"
              )
          )


          shiny::updateTextInput(
            session,
            "selected_level",
            value =
              if (
                is.na(
                  row$SELECTED_LEVEL[1]
                )
              ) {
                ""
              } else {
                as.character(
                  row$SELECTED_LEVEL[1]
                )
              }
          )


          shiny::updateTextAreaInput(
            session,
            "rationale",
            value =
              if (
                is.na(
                  row$SCIENTIST_RATIONALE[1]
                )
              ) {
                ""
              } else {
                as.character(
                  row$SCIENTIST_RATIONALE[1]
                )
              }
          )
        }
      )


      save_candidate <- function() {

        tab <- ai06_state()


        # --------------------------------------------------
        # Persistent scientist-selected NLME queue ordering
        # --------------------------------------------------

        if (
          !is.null(tab) &&
          nrow(tab) &&
          !"NLME_QUEUE_ORDER" %in%
            names(tab)
        ) {

          tab$NLME_QUEUE_ORDER <-
            rep(
              NA_integer_,
              nrow(tab)
            )
        }


        if (
          is.null(tab) ||
          !nrow(tab) ||
          is.null(
            input$candidate
          )
        ) {

          return(
            FALSE
          )
        }


        i <- as.integer(
          input$candidate
        )


        tab$INCLUDE[i] <-
          isTRUE(
            input$include
          )

        if (
          !"SPEC_MODE" %in%
            names(tab)
        ) {

          tab$SPEC_MODE <-
            rep(
              "STANDARD",
              nrow(tab)
            )
        }


        spec_mode <-
          if (
            is.null(
              input$ai06_spec_mode
            ) ||
            !nzchar(
              input$ai06_spec_mode
            )
          ) {

            "STANDARD"

          } else {

            input$ai06_spec_mode
          }


        tab$SPEC_MODE[i] <-
          spec_mode


        if (
          identical(
            spec_mode,
            "STANDARD"
          )
        ) {

          standard <-
            ai06_standard_spec(
              tab[
                i,
                ,
                drop = FALSE
              ],
              ai06_subject_data()
            )


          if (!isTRUE(
            standard$valid
          )) {

            shiny::showNotification(
              standard$note,
              type = "error",
              duration = NULL
            )

            return(
              FALSE
            )
          }


          tab$SELECTED_FORM[i] <-
            standard$form


          tab$REFERENCE_VALUE[i] <-
            standard$reference_value


          tab$SCALE_VALUE[i] <-
            standard$scale_value


          tab$SELECTED_THRESHOLD[i] <-
            standard$threshold_value


          tab$SELECTED_LEVEL[i] <-
            standard$level_value

        } else {

          selected_form_value <-
            if (
              is.null(
                input$selected_form
              )
            ) {
              ""
            } else {
              input$selected_form
            }


          if (!nzchar(
            selected_form_value
          )) {

            shiny::showNotification(
              paste(
                "Choose an NLME model form for the",
                "Custom / Advanced specification."
              ),
              type = "error"
            )

            return(
              FALSE
            )
          }


          tab$SELECTED_FORM[i] <-
            selected_form_value


          tab$REFERENCE_VALUE[i] <-
            suppressWarnings(
              as.numeric(
                input$reference_value
              )
            )


          tab$SCALE_VALUE[i] <-
            suppressWarnings(
              as.numeric(
                input$scale_value
              )
            )


          tab$SELECTED_THRESHOLD[i] <-
            suppressWarnings(
              as.numeric(
                input$threshold
              )
            )


          tab$SELECTED_LEVEL[i] <-
            if (
              is.null(
                input$selected_level
              )
            ) {
              ""
            } else {
              input$selected_level
            }
        }


        tab$SCIENTIST_RATIONALE[i] <-
          if (
            is.null(
              input$rationale
            )
          ) {
            ""
          } else {
            input$rationale
          }


        # --------------------------------------------------
        # Queue-order behavior
        #
        # A newly included candidate is appended to the queue.
        # An excluded candidate is removed.
        # Remaining entries are renumbered 1..N.
        # --------------------------------------------------

        tab$NLME_QUEUE_ORDER <-
          suppressWarnings(
            as.integer(
              tab$NLME_QUEUE_ORDER
            )
          )


        if (
          isTRUE(
            input$include
          )
        ) {

          current_order <-
            tab$NLME_QUEUE_ORDER[i]


          if (
            is.na(current_order)
          ) {

            existing_order <-
              tab$NLME_QUEUE_ORDER[
                is.finite(
                  tab$NLME_QUEUE_ORDER
                )
              ]


            next_order <-
              if (length(existing_order)) {

                max(
                  existing_order,
                  na.rm = TRUE
                ) + 1L

              } else {

                1L
              }


            tab$NLME_QUEUE_ORDER[i] <-
              next_order
          }

        } else {

          tab$NLME_QUEUE_ORDER[i] <-
            NA_integer_
        }


        # --------------------------------------------------
        # Normalize selected queue to contiguous order
        # --------------------------------------------------

        include_value <-
          tolower(
            trimws(
              as.character(
                tab$INCLUDE
              )
            )
          )


        included <-
          which(
            include_value %in%
              c(
                "true",
                "t",
                "1",
                "yes",
                "y"
              )
          )


        if (length(included)) {

          existing <-
            tab$NLME_QUEUE_ORDER[
              included
            ]


          # Candidates without a valid stored order are placed
          # after those already ordered.
          fallback <-
            seq_along(
              included
            ) +
            if (
              any(
                is.finite(existing)
              )
            ) {
              max(
                existing[
                  is.finite(existing)
                ],
                na.rm = TRUE
              )
            } else {
              0L
            }


          sort_key <-
            ifelse(
              is.finite(existing),
              existing,
              fallback
            )


          ordered_rows <-
            included[
              order(
                sort_key,
                included
              )
            ]


          tab$NLME_QUEUE_ORDER[] <-
            NA_integer_


          tab$NLME_QUEUE_ORDER[
            ordered_rows
          ] <-
            seq_along(
              ordered_rows
            )
        }


        ai06_state(
          tab
        )

        TRUE
      }


      shiny::observeEvent(
        input$save_candidate,
        {

          if (
            save_candidate()
          ) {

            shiny::showNotification(
              "Candidate decision saved in the review session.",
              type = "message"
            )
          }
        }
      )


      # ======================================================
      # AI06 Selected NLME Candidates
      #
      # Live scientist-selected queue derived from ai06_state().
      # No model fitting occurs here.
      #
      # Candidate ordering is currently inherited from the
      # AI06 review table. Explicit scientist queue ordering
      # will be added separately.
      # ======================================================

      # ======================================================
      # AI06 queue-order controls server
      #
      # Scientist-controlled ordering of selected NLME
      # candidates. No NLME fitting occurs in AI06.
      # ======================================================

      normalize_ai06_queue <-
        function(tab) {

          if (
            is.null(tab) ||
            !nrow(tab)
          ) {
            return(tab)
          }


          if (
            !"NLME_QUEUE_ORDER" %in%
              names(tab)
          ) {

            tab$NLME_QUEUE_ORDER <-
              rep(
                NA_integer_,
                nrow(tab)
              )
          }


          if (
            !"INCLUDE" %in%
              names(tab)
          ) {

            return(tab)
          }


          include_value <-
            tolower(
              trimws(
                as.character(
                  tab$INCLUDE
                )
              )
            )


          included <-
            which(
              include_value %in%
                c(
                  "true",
                  "t",
                  "1",
                  "yes",
                  "y"
                )
            )


          tab$NLME_QUEUE_ORDER <-
            suppressWarnings(
              as.integer(
                tab$NLME_QUEUE_ORDER
              )
            )


          if (!length(included)) {

            tab$NLME_QUEUE_ORDER[] <-
              NA_integer_

            return(tab)
          }


          current <-
            tab$NLME_QUEUE_ORDER[
              included
            ]


          finite_current <-
            current[
              is.finite(current)
            ]


          start_after <-
            if (length(finite_current)) {

              max(
                finite_current,
                na.rm = TRUE
              )

            } else {

              0L
            }


          missing_order <-
            which(
              !is.finite(current)
            )


          if (length(missing_order)) {

            current[
              missing_order
            ] <-
              start_after +
              seq_along(
                missing_order
              )
          }


          ordered_rows <-
            included[
              order(
                current,
                included
              )
            ]


          tab$NLME_QUEUE_ORDER[] <-
            NA_integer_


          tab$NLME_QUEUE_ORDER[
            ordered_rows
          ] <-
            seq_along(
              ordered_rows
            )


          tab
        }


      # ------------------------------------------------------
      # Keep Queue Candidate selector synchronized
      # ------------------------------------------------------

      shiny::observe({

        tab <- ai06_state()


        if (
          is.null(tab) ||
          !nrow(tab) ||
          !"INCLUDE" %in%
            names(tab)
        ) {

          shiny::updateSelectInput(
            session,
            "ai06_queue_candidate",
            choices = character()
          )

          return()
        }


        tab <-
          normalize_ai06_queue(
            tab
          )


        include_value <-
          tolower(
            trimws(
              as.character(
                tab$INCLUDE
              )
            )
          )


        selected_rows <-
          which(
            include_value %in%
              c(
                "true",
                "t",
                "1",
                "yes",
                "y"
              )
          )


        if (!length(selected_rows)) {

          shiny::updateSelectInput(
            session,
            "ai06_queue_candidate",
            choices = character()
          )

          return()
        }


        selected_rows <-
          selected_rows[
            order(
              tab$NLME_QUEUE_ORDER[
                selected_rows
              ]
            )
          ]


        labels <-
          paste0(
            tab$NLME_QUEUE_ORDER[
              selected_rows
            ],
            ". ",
            tab$SOURCE_COVARIATE[
              selected_rows
            ],
            " -> ",
            tab$PARAMETER[
              selected_rows
            ]
          )


        choices <-
          stats::setNames(
            selected_rows,
            labels
          )


        current <-
          input$ai06_queue_candidate


        selected_value <-
          if (
            !is.null(current) &&
            current %in%
              as.character(
                selected_rows
              )
          ) {

            current

          } else {

            as.character(
              selected_rows[1]
            )
          }


        shiny::updateSelectInput(
          session,
          "ai06_queue_candidate",
          choices = choices,
          selected = selected_value
        )
      })


      # ------------------------------------------------------
      # Move selected queue candidate UP
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai06_queue_up,
        {

          tab <- ai06_state()

          shiny::req(
            !is.null(tab),
            nrow(tab),
            input$ai06_queue_candidate
          )


          tab <-
            normalize_ai06_queue(
              tab
            )


          i <-
            as.integer(
              input$ai06_queue_candidate
            )


          shiny::req(
            is.finite(i),
            i >= 1L,
            i <= nrow(tab)
          )


          current_order <-
            suppressWarnings(
              as.integer(
                tab$NLME_QUEUE_ORDER[i]
              )
            )


          if (
            !is.finite(current_order) ||
            current_order <= 1L
          ) {

            shiny::showNotification(
              "Candidate is already first in the queue.",
              type = "message"
            )

            return()
          }


          swap_row <-
            which(
              tab$NLME_QUEUE_ORDER ==
                current_order - 1L
            )


          if (!length(swap_row)) {
            return()
          }


          tab$NLME_QUEUE_ORDER[
            swap_row[1]
          ] <-
            current_order


          tab$NLME_QUEUE_ORDER[i] <-
            current_order - 1L


          tab <-
            normalize_ai06_queue(
              tab
            )


          ai06_state(
            tab
          )


          shiny::updateSelectInput(
            session,
            "ai06_queue_candidate",
            selected =
              as.character(i)
          )
        }
      )


      # ------------------------------------------------------
      # Move selected queue candidate DOWN
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai06_queue_down,
        {

          tab <- ai06_state()

          shiny::req(
            !is.null(tab),
            nrow(tab),
            input$ai06_queue_candidate
          )


          tab <-
            normalize_ai06_queue(
              tab
            )


          i <-
            as.integer(
              input$ai06_queue_candidate
            )


          shiny::req(
            is.finite(i),
            i >= 1L,
            i <= nrow(tab)
          )


          current_order <-
            suppressWarnings(
              as.integer(
                tab$NLME_QUEUE_ORDER[i]
              )
            )


          max_order <-
            suppressWarnings(
              max(
                tab$NLME_QUEUE_ORDER,
                na.rm = TRUE
              )
            )


          if (
            !is.finite(current_order) ||
            !is.finite(max_order) ||
            current_order >= max_order
          ) {

            shiny::showNotification(
              "Candidate is already last in the queue.",
              type = "message"
            )

            return()
          }


          swap_row <-
            which(
              tab$NLME_QUEUE_ORDER ==
                current_order + 1L
            )


          if (!length(swap_row)) {
            return()
          }


          tab$NLME_QUEUE_ORDER[
            swap_row[1]
          ] <-
            current_order


          tab$NLME_QUEUE_ORDER[i] <-
            current_order + 1L


          tab <-
            normalize_ai06_queue(
              tab
            )


          ai06_state(
            tab
          )


          shiny::updateSelectInput(
            session,
            "ai06_queue_candidate",
            selected =
              as.character(i)
          )
        }
      )


      # ------------------------------------------------------
      # Remove selected candidate from queue
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai06_queue_remove,
        {

          tab <- ai06_state()

          shiny::req(
            !is.null(tab),
            nrow(tab),
            input$ai06_queue_candidate
          )


          i <-
            as.integer(
              input$ai06_queue_candidate
            )


          shiny::req(
            is.finite(i),
            i >= 1L,
            i <= nrow(tab)
          )


          removed_covariate <-
            as.character(
              tab$SOURCE_COVARIATE[i]
            )


          tab$INCLUDE[i] <-
            FALSE


          if (
            "NLME_QUEUE_ORDER" %in%
              names(tab)
          ) {

            tab$NLME_QUEUE_ORDER[i] <-
              NA_integer_
          }


          tab <-
            normalize_ai06_queue(
              tab
            )


          ai06_state(
            tab
          )


          # If this is also the currently displayed review
          # candidate, keep its checkbox synchronized.
          if (
            !is.null(input$candidate) &&
            suppressWarnings(
              as.integer(
                input$candidate
              )
            ) == i
          ) {

            shiny::updateCheckboxInput(
              session,
              "include",
              value = FALSE
            )
          }


          shiny::showNotification(
            paste(
              removed_covariate,
              "removed from the NLME queue."
            ),
            type = "message"
          )
        }
      )


      output$ai06_selected_queue <-
        DT::renderDT({

          tab <- ai06_state()


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    paste(
                      "Load Consensus Candidates and mark",
                      "relationships for NLME evaluation."
                    )
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          # --------------------------------------------------
          # Resolve INCLUDE robustly
          # --------------------------------------------------

          if (
            !"INCLUDE" %in%
              names(tab)
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "AI06 review table does not contain INCLUDE."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          include_value <-
            tolower(
              trimws(
                as.character(
                  tab$INCLUDE
                )
              )
            )


          keep <-
            include_value %in%
              c(
                "true",
                "t",
                "1",
                "yes",
                "y"
              )


          selected <-
            tab[
              keep,
              ,
              drop = FALSE
            ]


          # --------------------------------------------------
          # Respect persistent scientist-selected queue order
          # --------------------------------------------------

          if (
            nrow(selected) &&
            "NLME_QUEUE_ORDER" %in%
              names(selected)
          ) {

            selected$.QUEUE_ORDER <-
              suppressWarnings(
                as.integer(
                  selected$NLME_QUEUE_ORDER
                )
              )


            selected <-
              selected[
                order(
                  selected$.QUEUE_ORDER,
                  na.last = TRUE
                ),
                ,
                drop = FALSE
              ]
          }


          # --------------------------------------------------
          # Empty queue
          # --------------------------------------------------

          if (!nrow(selected)) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    paste(
                      "No covariates are currently selected.",
                      "Choose a candidate, check",
                      "'Add to NLME evaluation', and click",
                      "'Save Candidate Decision'."
                    )
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          # --------------------------------------------------
          # Safe column helper
          # --------------------------------------------------

          get_chr <-
            function(name) {

              if (name %in% names(selected)) {

                return(
                  as.character(
                    selected[[name]]
                  )
                )
              }

              rep(
                "",
                nrow(selected)
              )
            }


          get_num <-
            function(name) {

              if (name %in% names(selected)) {

                return(
                  suppressWarnings(
                    as.numeric(
                      selected[[name]]
                    )
                  )
                )
              }

              rep(
                NA_real_,
                nrow(selected)
              )
            }


          # --------------------------------------------------
          # Scientist-facing queue
          # --------------------------------------------------

          display <-
            data.frame(

              Order =
                if (
                  "NLME_QUEUE_ORDER" %in%
                    names(selected)
                ) {

                  suppressWarnings(
                    as.integer(
                      selected$NLME_QUEUE_ORDER
                    )
                  )

                } else {

                  seq_len(
                    nrow(selected)
                  )
                },

              Target =
                get_chr(
                  "TARGET"
                ),

              Parameter =
                get_chr(
                  "PARAMETER"
                ),

              Covariate =
                get_chr(
                  "SOURCE_COVARIATE"
                ),

              Consensus =
                get_chr(
                  "CONSENSUS_CLASS"
                ),

              `Model Form` =
                get_chr(
                  "SELECTED_FORM"
                ),

              Reference =
                round(
                  get_num(
                    "REFERENCE_VALUE"
                  ),
                  3
                ),

              Threshold =
                round(
                  get_num(
                    "SELECTED_THRESHOLD"
                  ),
                  3
                ),

              Level =
                get_chr(
                  "SELECTED_LEVEL"
                ),

              `Scientist Rationale` =
                get_chr(
                  "SCIENTIST_RATIONALE"
                ),

              check.names = FALSE,
              stringsAsFactors = FALSE
            )


          DT::datatable(
            display,
            rownames = FALSE,
            selection = "none",
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              ordering = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$ai06_review <-
        DT::renderDT({

          tab <- ai06_state()

          shiny::req(
            !is.null(tab),
            nrow(tab)
          )

          wanted <- c(
            "INCLUDE",
            "NLME_QUEUE_ORDER",
            "TARGET",
            "PARAMETER",
            "SOURCE_COVARIATE",
            "CONSENSUS_CLASS",
            "TREE_EVIDENCE",
            "SGNN_EVIDENCE_CLASS",
            "AI_SUGGESTED_FORM",
            "SELECTED_FORM",
            "SELECTED_THRESHOLD",
            "SELECTED_LEVEL",
            "SCIENTIST_RATIONALE"
          )

          wanted <- intersect(
            wanted,
            names(tab)
          )

          DT::datatable(
            tab[
              ,
              wanted,
              drop = FALSE
            ],
            rownames = FALSE,
            options = list(
              pageLength = 15,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      shiny::observeEvent(
        input$finalize_ai06,
        {

          save_candidate()

          info <- ai06_info()
          tab <- ai06_state()

          shiny::req(
            !is.null(info),
            !is.null(tab),
            nrow(tab)
          )


          completed <- file.path(
            info$run_dir,
            "Tables",
            "ai06_scientist_review_completed.csv"
          )


          utils::write.csv(
            tab,
            completed,
            row.names = FALSE
          )


          result <- .aiw_backend_call(
            app_root =
              app_root,
            backend_file =
              "ai_stage06_specification.R",
            preferred_functions =
              c(
                ".ai6_finalize_specification"
              ),
            arguments =
              list(
                review_csv =
                  completed
              )
          )


          shiny::showNotification(
            result$status,
            type = "message"
          )

          bump_refresh()
          load_ai06()
        }
      )


      # ------------------------------------------------------
      # AI07
      # ------------------------------------------------------


      # ======================================================
      # AI07 finalized AI06 queue
      #
      # Read-only planning display.
      # No NLME fitting occurs here.
      # ======================================================

      ai07_finalized_spec <-
        shiny::reactive({

          refresh_token()


          info <-
            .aiui_latest_ai06(
              app_root,
              project_name()
            )


          if (is.null(info)) {
            return(NULL)
          }


          tab <-
            info$final


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            final_path <-
              file.path(
                info$run_dir,
                "Tables",
                "ai06_final_specification.csv"
              )


            if (
              file.exists(
                final_path
              )
            ) {

              tab <-
                tryCatch(
                  utils::read.csv(
                    final_path,
                    stringsAsFactors = FALSE,
                    check.names = FALSE
                  ),
                  error =
                    function(e) NULL
                )
            }
          }


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {
            return(NULL)
          }


          # ----------------------------------------------
          # Only finalized included relationships
          # ----------------------------------------------

          if (
            "INCLUDE" %in%
              names(tab)
          ) {

            include_value <-
              tolower(
                trimws(
                  as.character(
                    tab$INCLUDE
                  )
                )
              )


            tab <-
              tab[
                include_value %in%
                  c(
                    "true",
                    "t",
                    "1",
                    "yes",
                    "y"
                  ),
                ,
                drop = FALSE
              ]
          }


          if (!nrow(tab)) {
            return(NULL)
          }


          # ----------------------------------------------
          # Respect scientist-defined queue order
          # ----------------------------------------------

          if (
            "NLME_QUEUE_ORDER" %in%
              names(tab)
          ) {

            tab$.QUEUE_ORDER <-
              suppressWarnings(
                as.integer(
                  tab$NLME_QUEUE_ORDER
                )
              )


            tab <-
              tab[
                order(
                  tab$.QUEUE_ORDER,
                  na.last = TRUE
                ),
                ,
                drop = FALSE
              ]

          } else {

            tab$.QUEUE_ORDER <-
              seq_len(
                nrow(tab)
              )
          }


          rownames(tab) <- NULL

          tab
        })


      output$ai07_ai06_queue <-
        DT::renderDT({

          tab <-
            ai07_finalized_spec()


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    paste(
                      "No finalized AI06 covariate queue was found.",
                      "Finalize AI06 before starting AI07."
                    )
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          get_chr <-
            function(name) {

              if (name %in% names(tab)) {
                return(
                  as.character(
                    tab[[name]]
                  )
                )
              }

              rep(
                "",
                nrow(tab)
              )
            }


          display <-
            data.frame(

              Order =
                tab$.QUEUE_ORDER,

              Target =
                get_chr(
                  "TARGET"
                ),

              Parameter =
                toupper(
                  get_chr(
                    "PARAMETER"
                  )
                ),

              Covariate =
                get_chr(
                  "SOURCE_COVARIATE"
                ),

              `Model Form` =
                get_chr(
                  "SELECTED_FORM"
                ),

              `Specification Mode` =
                get_chr(
                  "SPEC_MODE"
                ),

              check.names = FALSE,
              stringsAsFactors = FALSE
            )


          DT::datatable(
            display,
            rownames = FALSE,
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              ordering = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      # ======================================================
      # AI07 model-evaluation plan
      #
      # Example for queue A, B, C:
      #
      # M0 BASE
      # M1 A
      # M2 B
      # M3 C
      # M4 A + B
      # M5 A + B + C
      #
      # Single-effect models use M0 as parent.
      # Cumulative models use the preceding cumulative model.
      # ======================================================

      ai07_model_plan <-
        shiny::reactive({

          tab <-
            ai07_finalized_spec()


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {
            return(NULL)
          }


          covariates <-
            as.character(
              tab$SOURCE_COVARIATE
            )


          parameters <-
            toupper(
              as.character(
                tab$PARAMETER
              )
            )


          forms <-
            as.character(
              tab$SELECTED_FORM
            )


          n <-
            length(
              covariates
            )


          # --------------------------------------------------
          # Helper labels
          # --------------------------------------------------

          effect_label <-
            function(i) {

              paste0(
                covariates[i],
                " -> ",
                parameters[i]
              )
            }


          combination_key <-
            function(index) {

              paste(
                sort(
                  as.integer(
                    index
                  )
                ),
                collapse = ","
              )
            }


          combination_label <-
            function(index) {

              paste(
                vapply(
                  index,
                  effect_label,
                  character(1)
                ),
                collapse = " + "
              )
            }


          combination_forms <-
            function(index) {

              paste(
                forms[index],
                collapse = " + "
              )
            }


          make_row <-
            function(
              model_id,
              model_type,
              parent_model,
              index,
              added_index = NA_integer_) {

              data.frame(

                MODEL_ID =
                  model_id,

                MODEL_TYPE =
                  model_type,

                PARENT_MODEL =
                  parent_model,

                EFFECT_COUNT =
                  length(index),

                SPEC_ROWS =
                  combination_key(
                    index
                  ),

                COVARIATES =
                  combination_label(
                    index
                  ),

                ADDED_EFFECT =
                  if (
                    length(added_index) &&
                    is.finite(
                      added_index
                    )
                  ) {

                    effect_label(
                      added_index
                    )

                  } else {

                    ""
                  },

                MODEL_FORMS =
                  combination_forms(
                    index
                  ),

                STATUS =
                  "WAITING",

                stringsAsFactors =
                  FALSE
              )
            }


          rows <-
            list()


          # ==================================================
          # M0 base
          # ==================================================

          rows[[1]] <-
            data.frame(

              MODEL_ID =
                "M0",

              MODEL_TYPE =
                "BASE",

              PARENT_MODEL =
                "",

              EFFECT_COUNT =
                0L,

              SPEC_ROWS =
                "",

              COVARIATES =
                "Base model",

              ADDED_EFFECT =
                "",

              MODEL_FORMS =
                "",

              STATUS =
                "BASE AVAILABLE",

              stringsAsFactors =
                FALSE
            )


          # key -> model ID lookup
          lookup <-
            character()


          model_counter <-
            1L


          # ==================================================
          # Singles
          #
          # Preserve:
          # M1 = queue position 1
          # M2 = queue position 2
          # M3 = queue position 3
          # ==================================================

          for (
            i in seq_len(n)
          ) {

            model_id <-
              paste0(
                "M",
                model_counter
              )


            rows[[
              length(rows) + 1L
            ]] <-
              make_row(
                model_id =
                  model_id,
                model_type =
                  "SINGLE",
                parent_model =
                  "M0",
                index =
                  i,
                added_index =
                  i
              )


            lookup[
              combination_key(i)
            ] <-
              model_id


            model_counter <-
              model_counter + 1L
          }


          # ==================================================
          # Scientist-ordered cumulative path
          #
          # With 3 covariates:
          #
          # M4 = 1 + 2
          # M5 = 1 + 2 + 3
          #
          # This preserves the already-existing model IDs.
          # ==================================================

          if (n >= 2L) {

            for (
              k in 2:n
            ) {

              index <-
                seq_len(k)


              parent_index <-
                seq_len(
                  k - 1L
                )


              parent_key <-
                combination_key(
                  parent_index
                )


              parent_id <-
                unname(
                  lookup[
                    parent_key
                  ]
                )


              if (
                is.na(parent_id) ||
                !nzchar(parent_id)
              ) {

                stop(
                  paste(
                    "Could not resolve cumulative parent for",
                    combination_key(index)
                  )
                )
              }


              model_id <-
                paste0(
                  "M",
                  model_counter
                )


              rows[[
                length(rows) + 1L
              ]] <-
                make_row(
                  model_id =
                    model_id,
                  model_type =
                    "CUMULATIVE",
                  parent_model =
                    parent_id,
                  index =
                    index,
                  added_index =
                    k
                )


              lookup[
                combination_key(
                  index
                )
              ] <-
                model_id


              model_counter <-
                model_counter + 1L
            }
          }


          # ==================================================
          # Remaining unique combinations
          #
          # For 3 covariates this adds:
          #
          # M6 = positions 1 + 3
          # M7 = positions 2 + 3
          #
          # Existing cumulative combinations are skipped.
          # ==================================================

          if (n >= 2L) {

            for (
              subset_size in 2:n
            ) {

              subsets <-
                utils::combn(
                  seq_len(n),
                  subset_size,
                  simplify = FALSE
                )


              for (
                index in subsets
              ) {

                key <-
                  combination_key(
                    index
                  )


                if (
                  key %in%
                    names(
                      lookup
                    )
                ) {

                  next
                }


                # Deterministic nested parent:
                # remove highest queue-order member.

                parent_index <-
                  index[
                    -length(index)
                  ]


                added_index <-
                  index[
                    length(index)
                  ]


                parent_key <-
                  combination_key(
                    parent_index
                  )


                parent_id <-
                  unname(
                    lookup[
                      parent_key
                    ]
                  )


                if (
                  is.na(parent_id) ||
                  !nzchar(parent_id)
                ) {

                  stop(
                    paste(
                      "Could not resolve combination parent for",
                      key
                    )
                  )
                }


                model_id <-
                  paste0(
                    "M",
                    model_counter
                  )


                rows[[
                  length(rows) + 1L
                ]] <-
                  make_row(
                    model_id =
                      model_id,
                    model_type =
                      "COMBINATION",
                    parent_model =
                      parent_id,
                    index =
                      index,
                    added_index =
                      added_index
                  )


                lookup[
                  key
                ] <-
                  model_id


                model_counter <-
                  model_counter + 1L
              }
            }
          }


          plan <-
            do.call(
              rbind,
              rows
            )


          rownames(plan) <-
            NULL


          plan
        })


      output$ai07_model_plan <-
        DT::renderDT({

          plan <-
            ai07_model_plan()


          if (
            is.null(plan) ||
            !nrow(plan)
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "No AI07 model evaluation plan is available."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          display <-
            plan[
              ,
              c(
                "MODEL_ID",
                "MODEL_TYPE",
                "PARENT_MODEL",
                "COVARIATES",
                "ADDED_EFFECT",
                "MODEL_FORMS",
                "STATUS"
              ),
              drop = FALSE
            ]


          names(display) <-
            c(
              "Model",
              "Type",
              "Parent",
              "Covariates",
              "Added Effect",
              "Model Form(s)",
              "Status"
            )


          DT::datatable(
            display,
            rownames = FALSE,
            selection = "none",
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              ordering = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      # ======================================================
      # AI07 persistent campaign initialization
      #
      # Creates only the campaign files and model-status table.
      # No nlmixr2 model is fitted here.
      # ======================================================

      shiny::observeEvent(
        input$ai07_initialize_campaign,
        {

          result <-
            run_backend(
              "ai_stage07_nlme_refit.R",
              c(
                ".ai7_initialize_campaign"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name()
              ),
              "Initializing AI07 model campaign..."
            )


          if (!is.null(result)) {

            shiny::showNotification(
              result$status,
              type = "message"
            )


            bump_refresh()
          }
        }
      )


      # ======================================================
      # Resolve campaign linked to the latest finalized AI06
      # ======================================================

      ai07_campaign_info <-
        shiny::reactive({

          refresh_token()


          ai06 <-
            .aiui_latest_ai06(
              app_root,
              project_name()
            )


          if (
            is.null(ai06) ||
            is.null(ai06$run_dir) ||
            !nzchar(
              ai06$run_dir
            )
          ) {

            return(NULL)
          }


          project_value <-
            trimws(
              as.character(
                project_name()
              )
            )


          project_slug <-
            gsub(
              "[^A-Za-z0-9_-]+",
              "_",
              project_value
            )


          source_run <-
            basename(
              ai06$run_dir
            )


          campaign_root <-
            file.path(
              app_root,
              "projects",
              project_slug,
              "ai_integration",
              "07_AI_NLME_Refit",
              paste0(
                "campaign_",
                source_run
              )
            )


          summary_path <-
            file.path(
              campaign_root,
              "Tables",
              "ai07_model_run_summary.csv"
            )


          plan_path <-
            file.path(
              campaign_root,
              "Tables",
              "ai07_model_plan.csv"
            )


          list(
            campaign_root =
              campaign_root,
            summary_path =
              summary_path,
            plan_path =
              plan_path
          )
        })


      # ======================================================
      # Persistent campaign run-summary display
      # ======================================================

      output$ai07_campaign_summary <-
        DT::renderDT({

          info <-
            ai07_campaign_info()


          if (
            is.null(info) ||
            !file.exists(
              info$summary_path
            )
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    paste(
                      "AI07 campaign has not been initialized.",
                      "Click 'Initialize AI07 Campaign'."
                    )
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          tab <-
            tryCatch(
              utils::read.csv(
                info$summary_path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "AI07 campaign summary is unavailable."
                ),
                rownames = FALSE,
                options = list(
                  dom = "t"
                )
              )
            )
          }


          wanted <-
            c(
              "MODEL_ID",
              "MODEL_TYPE",
              "PARENT_MODEL",
              "COVARIATES",
              "ADDED_EFFECT",
              "STATUS",
              "OBJF",
              "DELTA_OBJF",
              "DELTA_DF",
              "LRT_P_VALUE",
              "AIC",
              "DELTA_AIC",
              "BIC",
              "DELTA_BIC",
              "GOF_STATUS"
            )


          wanted <-
            intersect(
              wanted,
              names(tab)
            )


          display <-
            tab[
              ,
              wanted,
              drop = FALSE
            ]


          pretty_names <-
            c(
              MODEL_ID =
                "Model",
              MODEL_TYPE =
                "Type",
              PARENT_MODEL =
                "Parent",
              COVARIATES =
                "Covariates",
              ADDED_EFFECT =
                "Added Effect",
              STATUS =
                "Status",
              OBJF =
                "OBJF",
              DELTA_OBJF =
                "Delta OBJF",
              DELTA_DF =
                "Delta df",
              LRT_P_VALUE =
                "LRT p-value",
              AIC =
                "AIC",
              DELTA_AIC =
                "Delta AIC",
              BIC =
                "BIC",
              DELTA_BIC =
                "Delta BIC",
              GOF_STATUS =
                "GOF"
            )


          names(display) <-
            unname(
              pretty_names[
                wanted
              ]
            )


          DT::datatable(
            display,
            rownames = FALSE,
            selection = "none",
            options = list(
              paging = FALSE,
              searching = FALSE,
              info = FALSE,
              ordering = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      # ======================================================
      # AI07 model execution selection
      #
      # This section only constructs and saves a persistent
      # execution queue.
      #
      # No nlmixr2 fitting occurs here.
      # ======================================================


      # ------------------------------------------------------
      # Campaign-frozen model plan
      # ------------------------------------------------------

      ai07_execution_plan <-
        shiny::reactive({

          refresh_token()


          info <-
            ai07_campaign_info()


          # Prefer the campaign-frozen plan once initialized.

          if (
            !is.null(info) &&
            file.exists(
              info$plan_path
            )
          ) {

            tab <-
              tryCatch(
                utils::read.csv(
                  info$plan_path,
                  stringsAsFactors = FALSE,
                  check.names = FALSE
                ),
                error =
                  function(e) NULL
              )


            if (
              !is.null(tab) &&
              nrow(tab)
            ) {

              return(tab)
            }
          }


          # Before initialization, display the live AI06 plan.

          ai07_model_plan()
        })


      # ------------------------------------------------------
      # Persistent execution queue path
      # ------------------------------------------------------

      ai07_execution_queue_path <-
        shiny::reactive({

          info <-
            ai07_campaign_info()


          if (is.null(info)) {
            return(NULL)
          }


          file.path(
            info$campaign_root,
            "Tables",
            "ai07_execution_queue.csv"
          )
        })


      # ------------------------------------------------------
      # Read existing saved execution queue
      # ------------------------------------------------------

      ai07_saved_execution_queue <-
        shiny::reactive({

          refresh_token()


          path <-
            ai07_execution_queue_path()


          if (
            is.null(path) ||
            !file.exists(path)
          ) {

            return(NULL)
          }


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            return(NULL)
          }


          tab
        })


      # ------------------------------------------------------
      # Dynamic single-model / queue selector
      # ------------------------------------------------------

      output$ai07_execution_selector_ui <-
        shiny::renderUI({

          plan <-
            ai07_execution_plan()


          if (
            is.null(plan) ||
            !nrow(plan)
          ) {

            return(
              shiny::tags$p(
                "No AI07 model plan is available."
              )
            )
          }


          required <-
            c(
              "MODEL_ID",
              "MODEL_TYPE",
              "COVARIATES"
            )


          if (
            !all(
              required %in%
                names(plan)
            )
          ) {

            return(
              shiny::tags$p(
                "AI07 model plan is missing required columns."
              )
            )
          }


          # M0 is handled automatically and is therefore not
          # available as a scientist-selected execution model.

          candidates <-
            plan[
              plan$MODEL_ID != "M0",
              ,
              drop = FALSE
            ]


          if (!nrow(candidates)) {

            return(
              shiny::tags$p(
                "No candidate models are available."
              )
            )
          }


          labels <-
            paste0(
              candidates$MODEL_ID,
              " | ",
              candidates$MODEL_TYPE,
              " | ",
              candidates$COVARIATES
            )


          choices <-
            stats::setNames(
              as.character(
                candidates$MODEL_ID
              ),
              labels
            )


          saved <-
            ai07_saved_execution_queue()


          saved_ids <-
            character()


          saved_mode <-
            ""


          if (
            !is.null(saved) &&
            nrow(saved)
          ) {

            if (
              "MODEL_ID" %in%
                names(saved)
            ) {

              saved_ids <-
                as.character(
                  saved$MODEL_ID
                )
            }


            if (
              "EXECUTION_MODE" %in%
                names(saved)
            ) {

              saved_mode <-
                as.character(
                  saved$EXECUTION_MODE[1]
                )
            }
          }


          mode <-
            if (
              is.null(
                input$ai07_execution_mode
              ) ||
              !nzchar(
                input$ai07_execution_mode
              )
            ) {

              "SINGLE"

            } else {

              input$ai07_execution_mode
            }


          # ==================================================
          # ONE MODEL
          # ==================================================

          if (
            identical(
              mode,
              "SINGLE"
            )
          ) {

            selected_id <-
              if (
                identical(
                  saved_mode,
                  "SINGLE"
                ) &&
                length(saved_ids) &&
                saved_ids[1] %in%
                  candidates$MODEL_ID
              ) {

                saved_ids[1]

              } else {

                as.character(
                  candidates$MODEL_ID[1]
                )
              }


            return(
              shiny::selectInput(
                session$ns(
                  "ai07_single_model"
                ),
                "Model to run",
                choices =
                  choices,
                selected =
                  selected_id
              )
            )
          }


          # ==================================================
          # QUEUED MODE
          # ==================================================

          selected_ids <-
            if (
              identical(
                saved_mode,
                "QUEUE"
              )
            ) {

              intersect(
                saved_ids,
                as.character(
                  candidates$MODEL_ID
                )
              )

            } else {

              character()
            }


          shiny::tagList(

            shiny::checkboxGroupInput(
              session$ns(
                "ai07_queue_models"
              ),
              "Models to run sequentially",
              choices =
                choices,
              selected =
                selected_ids
            ),

            shiny::tags$small(
              paste(
                "Execution order is fixed by the AI07 model plan,",
                "not by the order in which boxes are checked."
              )
            )
          )
        })


      # ------------------------------------------------------
      # Save selected execution queue
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai07_save_execution_queue,
        {

          info <-
            ai07_campaign_info()


          if (
            is.null(info) ||
            !file.exists(
              info$plan_path
            ) ||
            !file.exists(
              info$summary_path
            )
          ) {

            shiny::showNotification(
              paste(
                "Initialize the AI07 campaign before saving",
                "an execution queue."
              ),
              type = "error"
            )

            return()
          }


          plan <-
            utils::read.csv(
              info$plan_path,
              stringsAsFactors = FALSE,
              check.names = FALSE
            )


          summary <-
            utils::read.csv(
              info$summary_path,
              stringsAsFactors = FALSE,
              check.names = FALSE
            )


          candidates <-
            plan[
              plan$MODEL_ID != "M0",
              ,
              drop = FALSE
            ]


          mode <-
            if (
              is.null(
                input$ai07_execution_mode
              ) ||
              !nzchar(
                input$ai07_execution_mode
              )
            ) {

              "SINGLE"

            } else {

              input$ai07_execution_mode
            }


          selected_ids <-
            if (
              identical(
                mode,
                "SINGLE"
              )
            ) {

              input$ai07_single_model

            } else {

              input$ai07_queue_models
            }


          selected_ids <-
            unique(
              as.character(
                selected_ids
              )
            )


          selected_ids <-
            selected_ids[
              nzchar(
                selected_ids
              )
            ]


          selected_ids <-
            selected_ids[
              selected_ids %in%
                candidates$MODEL_ID
            ]


          if (!length(selected_ids)) {

            shiny::showNotification(
              "Select at least one AI07 candidate model.",
              type = "error"
            )

            return()
          }


          # --------------------------------------------------
          # ALWAYS preserve AI07 model-plan order.
          # --------------------------------------------------

          selected_ids <-
            as.character(
              candidates$MODEL_ID[
                candidates$MODEL_ID %in%
                  selected_ids
              ]
            )


          selected <-
            candidates[
              match(
                selected_ids,
                candidates$MODEL_ID
              ),
              ,
              drop = FALSE
            ]


          # --------------------------------------------------
          # Current persisted model status lookup
          # --------------------------------------------------

          status_lookup <-
            stats::setNames(
              as.character(
                summary$STATUS
              ),
              as.character(
                summary$MODEL_ID
              )
            )


          dependency_status <-
            character(
              nrow(selected)
            )


          for (
            i in seq_len(
              nrow(selected)
            )
          ) {

            parent <-
              as.character(
                selected$PARENT_MODEL[i]
              )


            if (
              is.na(parent) ||
              !nzchar(parent) ||
              identical(
                parent,
                "M0"
              )
            ) {

              # M0 is fitted/reused automatically.

              dependency_status[i] <-
                "READY"

              next
            }


            parent_status <-
              if (
                parent %in%
                  names(
                    status_lookup
                  )
              ) {

                toupper(
                  trimws(
                    status_lookup[
                      parent
                    ]
                  )
                )

              } else {

                ""
              }


            # Parent already completed previously.

            if (
              startsWith(
                parent_status,
                "COMPLETE"
              )
            ) {

              dependency_status[i] <-
                "READY"

              next
            }


            # Parent is part of this new queue and occurs earlier.

            parent_position <-
              match(
                parent,
                selected$MODEL_ID
              )


            if (
              !is.na(
                parent_position
              ) &&
              parent_position < i
            ) {

              dependency_status[i] <-
                paste0(
                  "QUEUED PARENT: ",
                  parent
                )

              next
            }


            # Otherwise the cumulative model is blocked.

            dependency_status[i] <-
              paste0(
                "BLOCKED - complete ",
                parent,
                " first"
              )
          }


          queue <-
            data.frame(

              EXECUTION_ORDER =
                seq_len(
                  nrow(selected)
                ),

              EXECUTION_MODE =
                rep(
                  mode,
                  nrow(selected)
                ),

              MODEL_ID =
                as.character(
                  selected$MODEL_ID
                ),

              MODEL_TYPE =
                as.character(
                  selected$MODEL_TYPE
                ),

              PARENT_MODEL =
                as.character(
                  selected$PARENT_MODEL
                ),

              COVARIATES =
                as.character(
                  selected$COVARIATES
                ),

              ADDED_EFFECT =
                as.character(
                  selected$ADDED_EFFECT
                ),

              MODEL_FORMS =
                as.character(
                  selected$MODEL_FORMS
                ),

              DEPENDENCY_STATUS =
                dependency_status,

              QUEUE_STATUS =
                rep(
                  "QUEUED",
                  nrow(selected)
                ),

              stringsAsFactors = FALSE
            )


          queue_path <-
            file.path(
              info$campaign_root,
              "Tables",
              "ai07_execution_queue.csv"
            )


          utils::write.csv(
            queue,
            queue_path,
            row.names = FALSE
          )


          shiny::showNotification(
            paste0(
              "AI07 run selection saved: ",
              paste(
                queue$MODEL_ID,
                collapse = ", "
              )
            ),
            type = "message"
          )


          bump_refresh()
        }
      )


      # ------------------------------------------------------
      # Saved execution queue display
      # ------------------------------------------------------

      output$ai07_execution_queue_preview <-
        DT::renderDT({

          queue <-
            ai07_saved_execution_queue()


          if (
            is.null(queue) ||
            !nrow(queue)
          ) {

            return(
              DT::datatable(
                data.frame(
                  Message =
                    "No AI07 run selection has been saved."
                ),
                rownames = FALSE,
                options =
                  list(
                    dom = "t"
                  )
              )
            )
          }


          wanted <-
            c(
              "EXECUTION_ORDER",
              "MODEL_ID",
              "MODEL_TYPE",
              "PARENT_MODEL",
              "COVARIATES",
              "ADDED_EFFECT",
              "DEPENDENCY_STATUS",
              "QUEUE_STATUS"
            )


          wanted <-
            intersect(
              wanted,
              names(queue)
            )


          display <-
            queue[
              ,
              wanted,
              drop = FALSE
            ]


          labels <-
            c(
              EXECUTION_ORDER =
                "Order",
              MODEL_ID =
                "Model",
              MODEL_TYPE =
                "Type",
              PARENT_MODEL =
                "Parent",
              COVARIATES =
                "Covariates",
              ADDED_EFFECT =
                "Added Effect",
              DEPENDENCY_STATUS =
                "Dependency",
              QUEUE_STATUS =
                "Queue Status"
            )


          names(display) <-
            unname(
              labels[
                wanted
              ]
            )


          DT::datatable(
            display,
            rownames = FALSE,
            selection = "none",
            options =
              list(
                paging = FALSE,
                searching = FALSE,
                info = FALSE,
                ordering = FALSE,
                scrollX = TRUE
              ),
            class =
              "compact stripe hover"
          )
        })


      # ======================================================
      # AI07 saved-queue execution
      #
      # Run Next:
      #   executes exactly one remaining candidate.
      #
      # Run Entire Queue:
      #   repeatedly resolves the next remaining candidate
      #   and executes models sequentially.
      #
      # M0 is automatically fitted/reused by the backend.
      # VPC is intentionally not executed.
      # ======================================================


      ai07_resolve_next_execution <-
        function() {

          info <-
            ai07_campaign_info()


          if (is.null(info)) {

            return(
              list(
                ok = FALSE,
                message =
                  "Initialize the AI07 campaign first."
              )
            )
          }


          queue_path <-
            file.path(
              info$campaign_root,
              "Tables",
              "ai07_execution_queue.csv"
            )


          if (
            !file.exists(
              queue_path
            )
          ) {

            return(
              list(
                ok = FALSE,
                message =
                  "Save an AI07 run selection first."
              )
            )
          }


          if (
            !file.exists(
              info$summary_path
            )
          ) {

            return(
              list(
                ok = FALSE,
                message =
                  "AI07 campaign summary is missing."
              )
            )
          }


          queue <-
            tryCatch(
              utils::read.csv(
                queue_path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          summary <-
            tryCatch(
              utils::read.csv(
                info$summary_path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          if (
            is.null(queue) ||
            !nrow(queue)
          ) {

            return(
              list(
                ok = FALSE,
                message =
                  "Saved AI07 execution queue is empty."
              )
            )
          }


          if (
            is.null(summary) ||
            !nrow(summary)
          ) {

            return(
              list(
                ok = FALSE,
                message =
                  "AI07 campaign summary is unavailable."
              )
            )
          }


          required_queue <-
            c(
              "MODEL_ID",
              "PARENT_MODEL"
            )


          if (
            !all(
              required_queue %in%
                names(queue)
            )
          ) {

            return(
              list(
                ok = FALSE,
                message =
                  "Saved AI07 execution queue is invalid."
              )
            )
          }


          # --------------------------------------------------
          # Preserve saved execution order
          # --------------------------------------------------

          if (
            "EXECUTION_ORDER" %in%
              names(queue)
          ) {

            queue$.ORDER <-
              suppressWarnings(
                as.integer(
                  queue$EXECUTION_ORDER
                )
              )


            queue <-
              queue[
                order(
                  queue$.ORDER,
                  na.last = TRUE
                ),
                ,
                drop = FALSE
              ]
          }


          summary_status <-
            stats::setNames(
              toupper(
                trimws(
                  as.character(
                    summary$STATUS
                  )
                )
              ),
              as.character(
                summary$MODEL_ID
              )
            )


          # --------------------------------------------------
          # Synchronize queue completion against persistent
          # campaign summary.
          #
          # This avoids re-running models already completed
          # in a previous app session.
          # --------------------------------------------------

          if (
            !"QUEUE_STATUS" %in%
              names(queue)
          ) {

            queue$QUEUE_STATUS <-
              rep(
                "QUEUED",
                nrow(queue)
              )
          }


          for (
            i in seq_len(
              nrow(queue)
            )
          ) {

            model_id <-
              as.character(
                queue$MODEL_ID[i]
              )


            if (
              model_id %in%
                names(
                  summary_status
                ) &&
              startsWith(
                summary_status[
                  model_id
                ],
                "COMPLETE"
              )
            ) {

              queue$QUEUE_STATUS[i] <-
                "COMPLETE"
            }
          }


          utils::write.csv(
            queue[
              ,
              setdiff(
                names(queue),
                ".ORDER"
              ),
              drop = FALSE
            ],
            queue_path,
            row.names = FALSE
          )


          remaining <-
            which(
              toupper(
                trimws(
                  as.character(
                    queue$QUEUE_STATUS
                  )
                )
              ) !=
                "COMPLETE"
            )


          if (!length(remaining)) {

            return(
              list(
                ok = FALSE,
                complete = TRUE,
                message =
                  "All models in the saved AI07 queue are complete."
              )
            )
          }


          i <-
            remaining[1]


          model_id <-
            as.character(
              queue$MODEL_ID[i]
            )


          parent_id <-
            trimws(
              as.character(
                queue$PARENT_MODEL[i]
              )
            )


          # --------------------------------------------------
          # M0 dependency is always handled automatically.
          # --------------------------------------------------

          if (
            !nzchar(parent_id) ||
            identical(
              parent_id,
              "M0"
            )
          ) {

            return(
              list(
                ok = TRUE,
                complete = FALSE,
                model_id =
                  model_id,
                parent_id =
                  parent_id,
                queue =
                  queue
              )
            )
          }


          parent_status <-
            if (
              parent_id %in%
                names(
                  summary_status
                )
            ) {

              summary_status[
                parent_id
              ]

            } else {

              ""
            }


          # --------------------------------------------------
          # Parent already completed.
          # --------------------------------------------------

          if (
            startsWith(
              parent_status,
              "COMPLETE"
            )
          ) {

            return(
              list(
                ok = TRUE,
                complete = FALSE,
                model_id =
                  model_id,
                parent_id =
                  parent_id,
                queue =
                  queue
              )
            )
          }


          # --------------------------------------------------
          # Parent not complete.
          #
          # If the parent is earlier in the same saved queue,
          # that earlier model should have been the first
          # remaining row. Reaching this point therefore means
          # the current model is genuinely blocked.
          # --------------------------------------------------

          return(
            list(
              ok = FALSE,
              complete = FALSE,
              model_id =
                model_id,
              parent_id =
                parent_id,
              message =
                paste0(
                  model_id,
                  " is blocked because parent ",
                  parent_id,
                  " has not been completed."
                )
            )
          )
        }


      # ======================================================
      # Run exactly one model
      # ======================================================

      shiny::observeEvent(
        input$ai07_run_next_model,
        {

          next_model <-
            ai07_resolve_next_execution()


          if (!isTRUE(
            next_model$ok
          )) {

            shiny::showNotification(
              next_model$message,
              type =
                if (
                  isTRUE(
                    next_model$complete
                  )
                ) {
                  "message"
                } else {
                  "error"
                }
            )

            return()
          }


          model_id <-
            next_model$model_id


          shiny::showNotification(
            paste(
              "Starting AI07",
              model_id
            ),
            type = "message"
          )


          result <-
            run_backend(
              "ai_stage07_nlme_refit.R",
              c(
                ".ai7_run_campaign_model"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name(),
                model_id =
                  model_id
              ),
              paste(
                "Running AI07",
                model_id,
                "..."
              )
            )


          if (!is.null(result)) {

            shiny::showNotification(
              paste(
                result$status,
                "| GOF:",
                result$gof_status
              ),
              type = "message"
            )
          }


          bump_refresh()
        }
      )


      # ======================================================
      # Run all remaining models sequentially
      # ======================================================

      shiny::observeEvent(
        input$ai07_run_entire_queue,
        {

          completed_this_run <-
            character()


          repeat {

            next_model <-
              ai07_resolve_next_execution()


            # ----------------------------------------------
            # Queue finished successfully.
            # ----------------------------------------------

            if (
              !isTRUE(
                next_model$ok
              ) &&
              isTRUE(
                next_model$complete
              )
            ) {

              shiny::showNotification(
                if (
                  length(
                    completed_this_run
                  )
                ) {

                  paste0(
                    "AI07 saved queue complete: ",
                    paste(
                      completed_this_run,
                      collapse = ", "
                    )
                  )

                } else {

                  next_model$message
                },
                type = "message",
                duration = NULL
              )


              break
            }


            # ----------------------------------------------
            # Dependency / queue error.
            # ----------------------------------------------

            if (!isTRUE(
              next_model$ok
            )) {

              shiny::showNotification(
                paste(
                  "AI07 queue stopped:",
                  next_model$message
                ),
                type = "error",
                duration = NULL
              )


              break
            }


            model_id <-
              next_model$model_id


            shiny::showNotification(
              paste(
                "Running queued AI07 model",
                model_id
              ),
              type = "message"
            )


            result <-
              tryCatch(
                run_backend(
                  "ai_stage07_nlme_refit.R",
                  c(
                    ".ai7_run_campaign_model"
                  ),
                  list(
                    app_root =
                      app_root,
                    project_name =
                      project_name(),
                    model_id =
                      model_id
                  ),
                  paste(
                    "Running AI07",
                    model_id,
                    "..."
                  )
                ),
                error =
                  function(e) {

                    shiny::showNotification(
                      paste(
                        "AI07 queue stopped at",
                        model_id,
                        ":",
                        conditionMessage(e)
                      ),
                      type = "error",
                      duration = NULL
                    )


                    NULL
                  }
              )


            if (is.null(result)) {

              break
            }


            completed_this_run <-
              c(
                completed_this_run,
                model_id
              )


            bump_refresh()
          }
        }
      )


      # ======================================================
      # AI07 final model selection for AI08
      # ======================================================


      ai07_completed_models <-
        shiny::reactive({

          refresh_token()


          info <-
            ai07_campaign_info()


          if (
            is.null(info) ||
            !file.exists(
              info$summary_path
            )
          ) {

            return(NULL)
          }


          tab <-
            tryCatch(
              utils::read.csv(
                info$summary_path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          if (
            is.null(tab) ||
            !nrow(tab) ||
            !"MODEL_ID" %in%
              names(tab) ||
            !"STATUS" %in%
              names(tab)
          ) {

            return(NULL)
          }


          status <-
            toupper(
              trimws(
                as.character(
                  tab$STATUS
                )
              )
            )


          keep <-
            tab$MODEL_ID != "M0" &
            startsWith(
              status,
              "COMPLETE"
            )


          tab <-
            tab[
              keep,
              ,
              drop = FALSE
            ]


          if (!nrow(tab)) {
            return(NULL)
          }


          tab
        })


      shiny::observe({

        tab <-
          ai07_completed_models()


        if (
          is.null(tab) ||
          !nrow(tab)
        ) {

          shiny::updateSelectInput(
            session,
            "ai07_final_model",
            choices =
              character(),
            selected =
              character()
          )

          return()
        }


        covariates <-
          if (
            "COVARIATES" %in%
              names(tab)
          ) {

            as.character(
              tab$COVARIATES
            )

          } else {

            rep(
              "",
              nrow(tab)
            )
          }


        labels <-
          paste0(
            tab$MODEL_ID,
            " | ",
            covariates
          )


        choices <-
          stats::setNames(
            as.character(
              tab$MODEL_ID
            ),
            labels
          )


        # User can explicitly choose any COMPLETE model.
        # If M2 exists, present it as the default for this
        # current development campaign; otherwise use first.
        default_model <-
          if (
            "M2" %in%
              tab$MODEL_ID
          ) {

            "M2"

          } else {

            as.character(
              tab$MODEL_ID[1]
            )
          }


        current <-
          isolate(
            input$ai07_final_model
          )


        selected <-
          if (
            !is.null(current) &&
            current %in%
              tab$MODEL_ID
          ) {

            current

          } else {

            default_model
          }


        shiny::updateSelectInput(
          session,
          "ai07_final_model",
          choices =
            choices,
          selected =
            selected
        )
      })


      # ------------------------------------------------------
      # Freeze selected completed model
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai07_finalize_for_ai08,
        {

          model_id <-
            trimws(
              as.character(
                input$ai07_final_model
              )
            )


          if (!nzchar(model_id)) {

            shiny::showNotification(
              "Select a completed AI07 model first.",
              type = "error"
            )

            return()
          }


          result <-
            run_backend(
              "ai_stage07_nlme_refit.R",
              c(
                ".ai7_finalize_model_for_ai08"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name(),
                model_id =
                  model_id,
                scientist_rationale =
                  input$ai07_final_rationale
              ),
              paste(
                "Finalizing AI07",
                model_id,
                "for AI08..."
              )
            )


          if (!is.null(result)) {

            shiny::showNotification(
              paste(
                result$model_id,
                result$status
              ),
              type = "message",
              duration = NULL
            )


            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # Display frozen final-model record
      # ------------------------------------------------------

      output$ai07_final_model_summary <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai07_campaign_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$campaign_root,
              "Tables",
              "ai07_final_model_selection.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            utils::read.csv(
              path,
              stringsAsFactors = FALSE,
              check.names = FALSE
            )


          wanted <-
            c(
              "MODEL_ID",
              "COVARIATES",
              "MODEL_FORMS",
              "OBJF",
              "DELTA_OBJF",
              "LRT_P_VALUE",
              "AIC",
              "BIC",
              "GOF_STATUS",
              "AI08_STATUS"
            )


          wanted <-
            intersect(
              wanted,
              names(tab)
            )


          out <-
            tab[
              ,
              wanted,
              drop = FALSE
            ]


          names(out) <-
            c(
              MODEL_ID =
                "Model",
              COVARIATES =
                "Covariates",
              MODEL_FORMS =
                "Model Form(s)",
              OBJF =
                "OBJF",
              DELTA_OBJF =
                "Delta OBJF",
              LRT_P_VALUE =
                "LRT p-value",
              AIC =
                "AIC",
              BIC =
                "BIC",
              GOF_STATUS =
                "GOF",
              AI08_STATUS =
                "Status"
            )[
              wanted
            ]


          out
        })


      shiny::observeEvent(
        input$run_ai07,
        {

          run_backend(
            "ai_stage07_nlme_refit.R",
            c(
              ".ai7_run"
            ),
            list(
              app_root =
                app_root,
              project_name =
                project_name(),
              n_vpc =
                as.integer(
                  input$ai07_vpc
                ),
              vpc_seed =
                20260821
            ),
            "Running AI07 nlmixr2 refit..."
          )
        }
      )


      # ------------------------------------------------------
      # AI08
      # ------------------------------------------------------

      # ======================================================
      # AI08 redesigned independent-qualification workspace
      # ======================================================


      # ------------------------------------------------------
      # Frozen AI07 final-model intake
      #
      # Read directly from the persistent AI07 campaign.
      # No fitting occurs here.
      # ------------------------------------------------------

      ai08_frozen_ai07_intake <-
        shiny::reactive({

          refresh_token()


          info <-
            ai07_campaign_info()


          if (
            is.null(info) ||
            is.null(
              info$campaign_root
            )
          ) {

            return(NULL)
          }


          selection_path <-
            file.path(
              info$campaign_root,
              "Tables",
              "ai07_final_model_selection.csv"
            )


          specification_path <-
            file.path(
              info$campaign_root,
              "Tables",
              "ai07_final_model_specification.csv"
            )


          frozen_fit_path <-
            file.path(
              info$campaign_root,
              "Final_Model",
              "Fits",
              "ai07_final_fit.rds"
            )


          frozen_model_path <-
            file.path(
              info$campaign_root,
              "Final_Model",
              "Models",
              "ai07_final_model.R"
            )


          if (
            !file.exists(
              selection_path
            ) ||
            !file.exists(
              specification_path
            ) ||
            !file.exists(
              frozen_fit_path
            )
          ) {

            return(NULL)
          }


          selection <-
            tryCatch(
              utils::read.csv(
                selection_path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          specification <-
            tryCatch(
              utils::read.csv(
                specification_path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          if (
            is.null(selection) ||
            !nrow(selection) ||
            is.null(specification) ||
            !nrow(specification)
          ) {

            return(NULL)
          }


          list(

            campaign_root =
              info$campaign_root,

            campaign_name =
              basename(
                info$campaign_root
              ),

            selection_path =
              selection_path,

            specification_path =
              specification_path,

            frozen_fit_path =
              frozen_fit_path,

            frozen_model_path =
              if (
                file.exists(
                  frozen_model_path
                )
              ) {
                frozen_model_path
              } else {
                ""
              },

            selection =
              selection,

            specification =
              specification
          )
        })


      # ------------------------------------------------------
      # Frozen-model display
      # ------------------------------------------------------

      output$ai08_final_model_intake <-
        shiny::renderTable({

          x <-
            ai08_frozen_ai07_intake()


          if (is.null(x)) {

            return(
              data.frame(
                Item =
                  "Status",
                Value =
                  paste(
                    "No frozen AI07 final model was found.",
                    "Finalize one COMPLETE AI07 model before",
                    "starting AI08."
                  ),
                stringsAsFactors = FALSE
              )
            )
          }


          row <-
            x$selection[
              1,
              ,
              drop = FALSE
            ]


          get_value <-
            function(name) {

              if (
                name %in%
                  names(row) &&
                length(
                  row[[name]]
                ) &&
                !is.na(
                  row[[name]][1]
                )
              ) {

                as.character(
                  row[[name]][1]
                )

              } else {

                ""
              }
            }


          data.frame(

            Item =
              c(
                "Model",
                "Covariates",
                "Model form(s)",
                "AI07 status",
                "OBJF",
                "Delta OBJF",
                "Delta df",
                "LRT p-value",
                "AIC",
                "Delta AIC",
                "BIC",
                "Delta BIC",
                "Development GOF",
                "Scientist rationale",
                "AI08 handoff"
              ),

            Value =
              c(
                get_value(
                  "MODEL_ID"
                ),
                get_value(
                  "COVARIATES"
                ),
                get_value(
                  "MODEL_FORMS"
                ),
                get_value(
                  "STATUS"
                ),
                get_value(
                  "OBJF"
                ),
                get_value(
                  "DELTA_OBJF"
                ),
                get_value(
                  "DELTA_DF"
                ),
                get_value(
                  "LRT_P_VALUE"
                ),
                get_value(
                  "AIC"
                ),
                get_value(
                  "DELTA_AIC"
                ),
                get_value(
                  "BIC"
                ),
                get_value(
                  "DELTA_BIC"
                ),
                get_value(
                  "GOF_STATUS"
                ),
                get_value(
                  "SCIENTIST_RATIONALE"
                ),
                get_value(
                  "AI08_STATUS"
                )
              ),

            stringsAsFactors =
              FALSE
          )
        },
        striped = TRUE,
        bordered = TRUE,
        spacing = "xs"
        )


      # ------------------------------------------------------
      # Development / formal presets
      #
      # The user can still modify the numeric values after the
      # preset is loaded.
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai08_intensity,
        {

          intensity <-
            toupper(
              trimws(
                as.character(
                  input$ai08_intensity
                )
              )
            )


          if (
            identical(
              intensity,
              "FORMAL"
            )
          ) {

            shiny::updateNumericInput(
              session,
              "ai08_n_vpc",
              value = 500
            )


            shiny::updateNumericInput(
              session,
              "ai08_n_npde",
              value = 500
            )


            shiny::updateNumericInput(
              session,
              "ai08_n_bootstrap",
              value = 500
            )

          } else {

            shiny::updateNumericInput(
              session,
              "ai08_n_vpc",
              value = 100
            )


            shiny::updateNumericInput(
              session,
              "ai08_n_npde",
              value = 100
            )


            shiny::updateNumericInput(
              session,
              "ai08_n_bootstrap",
              value = 100
            )
          }
        },
        ignoreInit = TRUE
      )


      # ------------------------------------------------------
      # Resolve stable AI08 qualification workspace
      # ------------------------------------------------------

      ai08_qualification_info <-
        shiny::reactive({

          refresh_token()


          intake <-
            ai08_frozen_ai07_intake()


          if (is.null(intake)) {
            return(NULL)
          }


          selection <-
            intake$selection


          if (
            !"MODEL_ID" %in%
              names(selection)
          ) {

            return(NULL)
          }


          model_id <-
            trimws(
              as.character(
                selection$MODEL_ID[1]
              )
            )


          if (!nzchar(model_id)) {
            return(NULL)
          }


          slug_value <-
            function(x) {

              x <-
                trimws(
                  as.character(
                    x
                  )
                )


              x <-
                gsub(
                  "[^A-Za-z0-9_-]+",
                  "_",
                  x
                )


              x <-
                gsub(
                  "_+",
                  "_",
                  x
                )


              x <-
                gsub(
                  "^_|_$",
                  "",
                  x
                )


              if (!nzchar(x)) {
                x <- "value"
              }


              x
            }


          project_slug <-
            slug_value(
              project_name()
            )


          workspace_name <-
            paste0(
              "qualification_",
              slug_value(
                model_id
              ),
              "_",
              slug_value(
                intake$campaign_name
              )
            )


          root <-
            file.path(
              app_root,
              "projects",
              project_slug,
              "ai_integration",
              "08_AI_Qualification",
              workspace_name
            )


          list(

            root =
              root,

            tables_dir =
              file.path(
                root,
                "Tables"
              ),

            configuration_path =
              file.path(
                root,
                "Tables",
                "ai08_qualification_configuration.csv"
              ),

            component_status_path =
              file.path(
                root,
                "Tables",
                "ai08_component_status.csv"
              ),

            lineage_path =
              file.path(
                root,
                "Tables",
                "ai08_qualification_lineage.csv"
              )
          )
        })


      # ------------------------------------------------------
      # Initialize qualification workspace
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai08_initialize_qualification,
        {

          intake <-
            ai08_frozen_ai07_intake()


          if (is.null(intake)) {

            shiny::showNotification(
              paste(
                "AI08 cannot initialize because no frozen",
                "AI07 final model is available."
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          result <-
            run_backend(
              "ai_stage08_qualification.R",
              c(
                ".ai8_initialize_qualification"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name(),
                intensity =
                  input$ai08_intensity,
                n_vpc =
                  as.integer(
                    input$ai08_n_vpc
                  ),
                n_npde =
                  as.integer(
                    input$ai08_n_npde
                  ),
                n_bootstrap =
                  as.integer(
                    input$ai08_n_bootstrap
                  )
              ),
              "Initializing AI08 qualification workspace..."
            )


          if (!is.null(result)) {

            shiny::showNotification(
              paste(
                result$model_id,
                result$status
              ),
              type = "message"
            )


            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # Persistent component-status display
      # ------------------------------------------------------

      output$ai08_component_status <-
        shiny::renderTable({

          info <-
            ai08_qualification_info()


          if (
            is.null(info) ||
            !file.exists(
              info$component_status_path
            )
          ) {

            return(
              data.frame(

                Component =
                  c(
                    "Final Model Intake",
                    "Formal GOF",
                    "VPC",
                    "Bootstrap",
                    "NPDE",
                    "Parameter Plausibility",
                    "Overall Qualification"
                  ),

                Status =
                  c(
                    "READY",
                    "NOT INITIALIZED",
                    "NOT INITIALIZED",
                    "NOT INITIALIZED",
                    "NOT INITIALIZED",
                    "NOT INITIALIZED",
                    "INCOMPLETE"
                  ),

                Detail =
                  c(
                    "Frozen AI07 model available",
                    "",
                    "",
                    "",
                    "",
                    "",
                    ""
                  ),

                stringsAsFactors =
                  FALSE
              )
            )
          }


          tab <-
            tryCatch(
              utils::read.csv(
                info$component_status_path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            return(
              data.frame(
                Component =
                  "Status",
                Status =
                  "ERROR",
                Detail =
                  "AI08 component-status artifact could not be read.",
                stringsAsFactors = FALSE
              )
            )
          }


          component_labels <-
            c(
              FINAL_MODEL_INTAKE =
                "Final Model Intake",
              FORMAL_GOF =
                "Formal GOF",
              VPC =
                "VPC",
              BOOTSTRAP =
                "Bootstrap",
              NPDE =
                "NPDE",
              PARAMETER_PLAUSIBILITY =
                "Parameter Plausibility",
              OVERALL_QUALIFICATION =
                "Overall Qualification"
            )


          if (
            "COMPONENT" %in%
              names(tab)
          ) {

            pretty <-
              component_labels[
                as.character(
                  tab$COMPONENT
                )
              ]


            missing_label <-
              is.na(
                pretty
              )


            pretty[
              missing_label
            ] <-
              as.character(
                tab$COMPONENT[
                  missing_label
                ]
              )


            tab$COMPONENT <-
              unname(
                pretty
              )
          }


          wanted <-
            intersect(
              c(
                "COMPONENT",
                "STATUS",
                "DETAIL",
                "COMPLETED_AT"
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
              COMPONENT =
                "Component",
              STATUS =
                "Status",
              DETAIL =
                "Detail",
              COMPLETED_AT =
                "Completed At"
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


      # ======================================================
      # AI08 Formal GOF
      # ======================================================


      shiny::observeEvent(
        input$ai08_run_formal_gof,
        {

          info <-
            ai08_qualification_info()


          if (
            is.null(info) ||
            !file.exists(
              info$component_status_path
            )
          ) {

            shiny::showNotification(
              paste(
                "Initialize AI08 Qualification before",
                "running Formal GOF."
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          result <-
            run_backend(
              "ai_stage08_qualification.R",
              c(
                ".ai8_run_formal_gof"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name()
              ),
              "Running AI08 Formal GOF..."
            )


          if (!is.null(result)) {

            shiny::showNotification(
              paste(
                "AI08 Formal GOF:",
                result$status
              ),
              type =
                if (
                  identical(
                    toupper(
                      as.character(
                        result$status
                      )
                    ),
                    "PASS"
                  )
                ) {
                  "message"
                } else {
                  "warning"
                },
              duration = NULL
            )


            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # Persistent Formal GOF summary
      # ------------------------------------------------------

      output$ai08_formal_gof_summary <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          # --------------------------------------------------
          # Prefer the contextual M0-vs-final comparison table.
          #
          # If it has not yet been built, fall back to the
          # independently qualified final-model-only table.
          # --------------------------------------------------

          comparison_path <-
            file.path(
              info$root,
              "Tables",
              "Formal_GOF",
              "ai08_gof_model_comparison_summary.csv"
            )


          final_only_path <-
            file.path(
              info$root,
              "Tables",
              "ai08_formal_gof_summary.csv"
            )


          path <-
            if (
              file.exists(
                comparison_path
              )
            ) {

              comparison_path

            } else {

              final_only_path
            }


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          # --------------------------------------------------
          # Display formatting
          # --------------------------------------------------

          numeric_columns <-
            intersect(
              c(
                "PRED_BIAS",
                "PRED_RMSE",
                "IPRED_BIAS",
                "IPRED_RMSE",
                "PCT_ABS_CWRES_GT_2",
                "PCT_ABS_CWRES_GT_3"
              ),
              names(tab)
            )


          for (
            nm in numeric_columns
          ) {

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
                "MODEL_ID",
                "ROLE",
                "STATUS",
                "N_OBSERVATIONS",
                "PRED_BIAS",
                "PRED_RMSE",
                "IPRED_BIAS",
                "IPRED_RMSE",
                "PCT_ABS_CWRES_GT_2",
                "PCT_ABS_CWRES_GT_3",
                "DETAIL"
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

              ROLE =
                "Role",

              STATUS =
                "Status",

              N_OBSERVATIONS =
                "N Observations",

              PRED_BIAS =
                "PRED Bias",

              PRED_RMSE =
                "PRED RMSE",

              IPRED_BIAS =
                "IPRED Bias",

              IPRED_RMSE =
                "IPRED RMSE",

              PCT_ABS_CWRES_GT_2 =
                "% |CWRES| > 2",

              PCT_ABS_CWRES_GT_3 =
                "% |CWRES| > 3",

              DETAIL =
                "Interpretation"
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
      # Quantitative improvement versus M0
      # ------------------------------------------------------

      output$ai08_gof_improvement_summary <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "Formal_GOF",
              "ai08_gof_improvement_vs_m0.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          if (
            "M0_VALUE" %in%
              names(tab)
          ) {

            tab$M0_VALUE <-
              round(
                as.numeric(
                  tab$M0_VALUE
                ),
                3
              )
          }


          if (
            "FINAL_VALUE" %in%
              names(tab)
          ) {

            tab$FINAL_VALUE <-
              round(
                as.numeric(
                  tab$FINAL_VALUE
                ),
                3
              )
          }


          if (
            "IMPROVEMENT_PCT" %in%
              names(tab)
          ) {

            tab$IMPROVEMENT_PCT <-
              round(
                as.numeric(
                  tab$IMPROVEMENT_PCT
                ),
                1
              )
          }


          wanted <-
            intersect(
              c(
                "METRIC",
                "M0_VALUE",
                "FINAL_VALUE",
                "IMPROVEMENT_PCT",
                "INTERPRETATION"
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
              METRIC =
                "Metric",
              M0_VALUE =
                "M0",
              FINAL_VALUE =
                "Final Model",
              IMPROVEMENT_PCT =
                "Improvement vs M0 (%)",
              INTERPRETATION =
                "Interpretation"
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


      # ======================================================
      # AI08 contextual M0 vs Final GOF comparison
      # ======================================================


      shiny::observeEvent(
        input$ai08_build_gof_comparison,
        {

          info <-
            ai08_qualification_info()


          if (
            is.null(info) ||
            !file.exists(
              info$component_status_path
            )
          ) {

            shiny::showNotification(
              paste(
                "Initialize AI08 Qualification before",
                "building the GOF comparison."
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          formal_summary <-
            file.path(
              info$root,
              "Tables",
              "ai08_formal_gof_summary.csv"
            )


          if (!file.exists(formal_summary)) {

            shiny::showNotification(
              paste(
                "Run Formal GOF before building",
                "the M0 vs final comparison."
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          result <-
            run_backend(
              "ai_stage08_qualification.R",
              c(
                ".ai8_build_gof_comparison"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name()
              ),
              "Building M0 vs final GOF comparison..."
            )


          if (!is.null(result)) {

            shiny::showNotification(
              paste(
                "M0 vs",
                result$model_id,
                "GOF comparison complete."
              ),
              type = "message"
            )


            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # Persistent comparison plot loader
      # ------------------------------------------------------

      ai08_gof_comparison_plot <-
        function(filename) {

          shiny::renderPlot({

            refresh_token()


            info <-
              ai08_qualification_info()


            shiny::req(
              !is.null(info)
            )


            path <-
              file.path(
                info$root,
                "Figures",
                "Formal_GOF",
                filename
              )


            shiny::req(
              file.exists(path)
            )


            img <-
              png::readPNG(
                path
              )


            graphics::par(
              mar = c(
                0,
                0,
                0,
                0
              )
            )


            graphics::plot.new()


            graphics::rasterImage(
              img,
              0,
              0,
              1,
              1
            )
          })
        }


      output$ai08_gof_comparison_pred <-
        ai08_gof_comparison_plot(
          "ai08_gof_comparison_dv_vs_pred.png"
        )


      output$ai08_gof_comparison_ipred <-
        ai08_gof_comparison_plot(
          "ai08_gof_comparison_dv_vs_ipred.png"
        )


      output$ai08_gof_comparison_cwres <-
        ai08_gof_comparison_plot(
          "ai08_gof_comparison_cwres_vs_pred.png"
        )


      # ======================================================
      # AI08 VPC
      # ======================================================


      # ------------------------------------------------------
      # Display frozen VPC configuration
      # ------------------------------------------------------

      output$ai08_vpc_run_configuration <-
        shiny::renderText({

          n_vpc <-
            suppressWarnings(
              as.integer(
                input$ai08_n_vpc
              )
            )


          if (
            !is.finite(n_vpc) ||
            n_vpc < 2L
          ) {

            return(
              "Enter a VPC simulation count of at least 2."
            )
          }


          paste0(
            "VPC simulations for this run: ",
            n_vpc,
            " per model (M0 and final model)."
          )
        })


      # ------------------------------------------------------
      # Run VPC
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai08_run_vpc,
        {

          info <-
            ai08_qualification_info()


          if (
            is.null(info) ||
            !file.exists(
              info$component_status_path
            )
          ) {

            shiny::showNotification(
              paste(
                "Initialize AI08 Qualification before",
                "running VPC."
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          result <-
            run_backend(
              "ai_stage08_qualification.R",
              c(
                ".ai8_run_vpc"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name(),
                n_vpc =
                  as.integer(
                    input$ai08_n_vpc
                  ),
                seed =
                  20260823
              ),
              "Running AI08 VPC for M0 and final model..."
            )


          if (!is.null(result)) {

            shiny::showNotification(
              paste(
                "AI08 VPC:",
                result$status,
                "|",
                result$n_vpc,
                "simulations per model"
              ),
              type =
                if (
                  identical(
                    toupper(
                      as.character(
                        result$status
                      )
                    ),
                    "PASS"
                  )
                ) {
                  "message"
                } else {
                  "warning"
                },
              duration = NULL
            )


            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # Persistent two-model VPC summary
      # ------------------------------------------------------

      output$ai08_vpc_model_summary <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "VPC",
              "ai08_vpc_model_comparison_summary.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          numeric_columns <-
            intersect(
              c(
                "MEDIAN_90PI_COVERAGE_PCT",
                "ABS_DEVIATION_FROM_90_PCT",
                "Q05_OUTSIDE_ENVELOPE",
                "Q50_OUTSIDE_ENVELOPE",
                "Q95_OUTSIDE_ENVELOPE",
                "TOTAL_PERCENTILE_MISSES"
              ),
              names(tab)
            )


          for (nm in numeric_columns) {

            tab[[nm]] <-
              round(
                suppressWarnings(
                  as.numeric(
                    tab[[nm]]
                  )
                ),
                2
              )
          }


          wanted <-
            intersect(
              c(
                "MODEL_ID",
                "ROLE",
                "QUALIFICATION_STATUS",
                "VPC_DIAGNOSTIC_ASSESSMENT",
                "N_SIM",
                "MEDIAN_90PI_COVERAGE_PCT",
                "ABS_DEVIATION_FROM_90_PCT",
                "Q05_OUTSIDE_ENVELOPE",
                "Q50_OUTSIDE_ENVELOPE",
                "Q95_OUTSIDE_ENVELOPE",
                "TOTAL_PERCENTILE_MISSES"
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

              ROLE =
                "Role",

              QUALIFICATION_STATUS =
                "AI08 Status",

              VPC_DIAGNOSTIC_ASSESSMENT =
                "VPC Assessment",

              N_SIM =
                "Simulations",

              MEDIAN_90PI_COVERAGE_PCT =
                "Median 90% PI Coverage (%)",

              ABS_DEVIATION_FROM_90_PCT =
                "Deviation from 90%",

              Q05_OUTSIDE_ENVELOPE =
                "5th %ile Misses",

              Q50_OUTSIDE_ENVELOPE =
                "Median Misses",

              Q95_OUTSIDE_ENVELOPE =
                "95th %ile Misses",

              TOTAL_PERCENTILE_MISSES =
                "Total Misses"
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
      # Contextual final-model vs M0 comparison
      # ------------------------------------------------------

      output$ai08_vpc_contextual_comparison <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "VPC",
              "ai08_vpc_contextual_comparison_vs_m0.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          for (
            nm in intersect(
              c(
                "M0_VALUE",
                "FINAL_VALUE"
              ),
              names(tab)
            )
          ) {

            tab[[nm]] <-
              round(
                suppressWarnings(
                  as.numeric(
                    tab[[nm]]
                  )
                ),
                2
              )
          }


          wanted <-
            intersect(
              c(
                "METRIC",
                "M0_VALUE",
                "FINAL_VALUE",
                "INTERPRETATION"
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
              METRIC =
                "Metric",

              M0_VALUE =
                "M0",

              FINAL_VALUE =
                "Final Model",

              INTERPRETATION =
                "Interpretation"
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
      # Persistent VPC figure loader
      # ------------------------------------------------------

      ai08_vpc_plot <-
        function(
          model_type =
            c(
              "M0",
              "FINAL"
            ),
          filename) {

          model_type <-
            match.arg(
              model_type
            )


          shiny::renderPlot({

            refresh_token()


            info <-
              ai08_qualification_info()


            intake <-
              ai08_frozen_ai07_intake()


            shiny::req(
              !is.null(info),
              !is.null(intake)
            )


            final_model_id <-
              as.character(
                intake$selection$MODEL_ID[1]
              )


            model_dir <-
              if (
                identical(
                  model_type,
                  "M0"
                )
              ) {

                "M0"

              } else {

                final_model_id
              }


            path <-
              file.path(
                info$root,
                "Figures",
                "VPC",
                model_dir,
                filename
              )


            shiny::req(
              file.exists(path)
            )


            img <-
              png::readPNG(
                path
              )


            graphics::par(
              mar =
                c(
                  0,
                  0,
                  0,
                  0
                )
            )


            graphics::plot.new()


            graphics::rasterImage(
              img,
              0,
              0,
              1,
              1
            )
          })
        }


      output$ai08_vpc_m0_percentile <-
        ai08_vpc_plot(
          "M0",
          "stage04_vpc_percentile_plot.png"
        )


      output$ai08_vpc_final_percentile <-
        ai08_vpc_plot(
          "FINAL",
          "stage04_vpc_percentile_plot.png"
        )


      output$ai08_vpc_m0_coverage <-
        ai08_vpc_plot(
          "M0",
          "stage04_vpc_coverage_by_time.png"
        )


      output$ai08_vpc_final_coverage <-
        ai08_vpc_plot(
          "FINAL",
          "stage04_vpc_coverage_by_time.png"
        )


      output$ai08_vpc_m0_percentile_log <-
        ai08_vpc_plot(
          "M0",
          "stage04_vpc_percentile_plot_log_scale.png"
        )


      output$ai08_vpc_final_percentile_log <-
        ai08_vpc_plot(
          "FINAL",
          "stage04_vpc_percentile_plot_log_scale.png"
        )


      # ======================================================
      # AI08 Bootstrap
      # ======================================================


      # ------------------------------------------------------
      # Live bootstrap configuration
      # ------------------------------------------------------

      output$ai08_bootstrap_run_configuration <-
        shiny::renderText({

          n_bootstrap <-
            suppressWarnings(
              as.integer(
                input$ai08_n_bootstrap
              )
            )


          if (
            !is.finite(n_bootstrap) ||
            n_bootstrap < 1L
          ) {

            return(
              "Enter a positive bootstrap replicate count."
            )
          }


          paste0(
            "Bootstrap replicates for this run: ",
            n_bootstrap,
            " for the frozen final model only."
          )
        })


      # ------------------------------------------------------
      # Execute / resume Bootstrap
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai08_run_bootstrap,
        {

          info <-
            ai08_qualification_info()


          if (
            is.null(info) ||
            !file.exists(
              info$component_status_path
            )
          ) {

            shiny::showNotification(
              paste(
                "Initialize AI08 Qualification before",
                "running Bootstrap."
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          n_bootstrap <-
            suppressWarnings(
              as.integer(
                input$ai08_n_bootstrap
              )
            )


          if (
            !is.finite(n_bootstrap) ||
            n_bootstrap < 1L
          ) {

            shiny::showNotification(
              "Bootstrap replicate count must be positive.",
              type = "error",
              duration = NULL
            )

            return()
          }


          result <-
            run_backend(
              "ai_stage08_qualification.R",
              c(
                ".ai8_run_bootstrap"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name(),
                n_bootstrap =
                  n_bootstrap,
                seed =
                  20260824
              ),
              paste(
                "Running AI08 Bootstrap:",
                n_bootstrap,
                "replicates..."
              )
            )


          if (!is.null(result)) {

            shiny::showNotification(
              paste0(
                "AI08 Bootstrap: ",
                result$status,
                " | ",
                result$n_successful,
                "/",
                result$n_bootstrap,
                " successful fits (",
                round(
                  result$percent_successful,
                  1
                ),
                "%)"
              ),
              type =
                if (
                  identical(
                    toupper(
                      as.character(
                        result$status
                      )
                    ),
                    "PASS"
                  )
                ) {
                  "message"
                } else {
                  "warning"
                },
              duration = NULL
            )


            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # Persistent qualification summary
      # ------------------------------------------------------

      output$ai08_bootstrap_qualification_summary <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "ai08_bootstrap_qualification_summary.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          if (
            "PERCENT_SUCCESSFUL" %in%
              names(tab)
          ) {

            tab$PERCENT_SUCCESSFUL <-
              round(
                as.numeric(
                  tab$PERCENT_SUCCESSFUL
                ),
                1
              )
          }


          wanted <-
            intersect(
              c(
                "MODEL_ID",
                "STATUS",
                "N_ATTEMPTED",
                "N_SUCCESSFUL",
                "N_FAILED",
                "PERCENT_SUCCESSFUL",
                "PARAMETERS_FLAGGED"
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

              STATUS =
                "Status",

              N_ATTEMPTED =
                "Attempted",

              N_SUCCESSFUL =
                "Successful",

              N_FAILED =
                "Failed",

              PERCENT_SUCCESSFUL =
                "Success (%)",

              PARAMETERS_FLAGGED =
                "Parameters Flagged"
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
      # Persistent parameter stability table
      # ------------------------------------------------------

      output$ai08_bootstrap_parameter_summary <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "Bootstrap",
              "ai08_bootstrap_parameter_summary.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          numeric_columns <-
            intersect(
              c(
                "final_estimate",
                "bootstrap_median",
                "bootstrap_q025",
                "bootstrap_q975",
                "percent_bias_from_final",
                "bootstrap_cv_pct"
              ),
              names(tab)
            )


          for (nm in numeric_columns) {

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
                "parameter",
                "parameter_type",
                "n_successful",
                "final_estimate",
                "bootstrap_median",
                "bootstrap_q025",
                "bootstrap_q975",
                "percent_bias_from_final",
                "bootstrap_cv_pct",
                "stability_flag"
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
              parameter =
                "Parameter",

              parameter_type =
                "Type",

              n_successful =
                "N",

              final_estimate =
                "Final Estimate",

              bootstrap_median =
                "Bootstrap Median",

              bootstrap_q025 =
                "2.5%",

              bootstrap_q975 =
                "97.5%",

              percent_bias_from_final =
                "Median Bias (%)",

              bootstrap_cv_pct =
                "Bootstrap CV (%)",

              stability_flag =
                "Stability"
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
      # Persistent bootstrap stability figure
      # ------------------------------------------------------

      output$ai08_bootstrap_stability_plot <-
        shiny::renderPlot({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Figures",
              "Bootstrap",
              "ai08_bootstrap_relative_parameter_stability.png"
            )


          shiny::req(
            file.exists(path)
          )


          img <-
            png::readPNG(
              path
            )


          graphics::par(
            mar =
              c(
                0,
                0,
                0,
                0
              )
          )


          graphics::plot.new()


          graphics::rasterImage(
            img,
            0,
            0,
            1,
            1
          )
        })


      # ======================================================
      # AI08 NPDE
      # ======================================================


      # ------------------------------------------------------
      # Live NPDE configuration
      # ------------------------------------------------------

      output$ai08_npde_run_configuration <-
        shiny::renderText({

          n_sim <-
            suppressWarnings(
              as.integer(
                input$ai08_n_npde
              )
            )


          if (
            !is.finite(n_sim) ||
            n_sim < 2L
          ) {

            return(
              "Enter an NPDE simulation count of at least 2."
            )
          }


          intensity <-
            if (
              identical(
                input$ai08_intensity,
                "formal"
              )
            ) {
              "FORMAL"
            } else {
              "DEVELOPMENT"
            }


          paste0(
            "NPDE simulations for this run: ",
            n_sim,
            " | Qualification intensity: ",
            intensity,
            " | Frozen final model only."
          )
        })


      # ------------------------------------------------------
      # Execute NPDE
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai08_run_npde,
        {

          info <-
            ai08_qualification_info()


          if (
            is.null(info) ||
            !file.exists(
              info$component_status_path
            )
          ) {

            shiny::showNotification(
              paste(
                "Initialize AI08 Qualification before",
                "running NPDE."
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          n_sim <-
            suppressWarnings(
              as.integer(
                input$ai08_n_npde
              )
            )


          if (
            !is.finite(n_sim) ||
            n_sim < 2L
          ) {

            shiny::showNotification(
              "NPDE simulation count must be at least 2.",
              type = "error",
              duration = NULL
            )

            return()
          }


          result <-
            run_backend(
              "ai_stage08_qualification.R",
              c(
                ".ai8_run_npde"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name(),
                n_sim =
                  n_sim,
                seed =
                  20260825
              ),
              paste(
                "Running AI08 NPDE:",
                n_sim,
                "simulations..."
              )
            )


          if (!is.null(result)) {

            shiny::showNotification(
              paste0(
                "AI08 NPDE: ",
                result$status,
                " | n=",
                result$n_sim,
                " | mean=",
                round(
                  result$npde_mean,
                  3
                ),
                " | variance=",
                round(
                  result$npde_variance,
                  3
                ),
                " | flags=",
                result$n_flags
              ),
              type =
                if (
                  identical(
                    toupper(
                      as.character(
                        result$status
                      )
                    ),
                    "PASS"
                  )
                ) {
                  "message"
                } else {
                  "warning"
                },
              duration = NULL
            )


            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # Persistent NPDE qualification summary
      # ------------------------------------------------------

      output$ai08_npde_qualification_summary <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "ai08_npde_qualification_summary.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          numeric_columns <-
            intersect(
              c(
                "NPDE_MEAN",
                "NPDE_VARIANCE",
                "GLOBAL_P_VALUE",
                "ABS_NPDE_GT_3_PCT",
                "SPEARMAN_NPDE_TIME",
                "SPEARMAN_NPDE_PREDICTION"
              ),
              names(tab)
            )


          for (nm in numeric_columns) {

            tab[[nm]] <-
              round(
                suppressWarnings(
                  as.numeric(
                    tab[[nm]]
                  )
                ),
                4
              )
          }


          wanted <-
            intersect(
              c(
                "MODEL_ID",
                "QUALIFICATION_INTENSITY",
                "STATUS",
                "N_SIM",
                "N_OBSERVATIONS",
                "N_NPDE",
                "NPDE_MEAN",
                "NPDE_VARIANCE",
                "GLOBAL_P_VALUE",
                "ABS_NPDE_GT_3_PCT",
                "SPEARMAN_NPDE_TIME",
                "SPEARMAN_NPDE_PREDICTION",
                "N_DIAGNOSTIC_FLAGS"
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

              QUALIFICATION_INTENSITY =
                "Intensity",

              STATUS =
                "Status",

              N_SIM =
                "Simulations",

              N_OBSERVATIONS =
                "Observations",

              N_NPDE =
                "Finite NPDE",

              NPDE_MEAN =
                "NPDE Mean",

              NPDE_VARIANCE =
                "NPDE Variance",

              GLOBAL_P_VALUE =
                "Global p",

              ABS_NPDE_GT_3_PCT =
                "% |NPDE| > 3",

              SPEARMAN_NPDE_TIME =
                "Spearman vs Time",

              SPEARMAN_NPDE_PREDICTION =
                "Spearman vs Prediction",

              N_DIAGNOSTIC_FLAGS =
                "Flags"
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
      # Diagnostic criteria
      # ------------------------------------------------------

      output$ai08_npde_diagnostic_flags <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "NPDE",
              "ai08_npde_diagnostic_flags.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          wanted <-
            intersect(
              c(
                "diagnostic_item",
                "value",
                "review_rule",
                "flag_for_review"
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
              diagnostic_item =
                "Diagnostic",

              value =
                "Observed Value",

              review_rule =
                "Review Rule",

              flag_for_review =
                "Flagged"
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
      # Global NPDE tests
      # ------------------------------------------------------

      output$ai08_npde_gof_tests <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "NPDE",
              "ai08_npde_gof_tests.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          numeric_cols <-
            names(tab)[
              vapply(
                tab,
                is.numeric,
                logical(1)
              )
            ]


          for (nm in numeric_cols) {

            tab[[nm]] <-
              round(
                tab[[nm]],
                4
              )
          }


          tab
        },
        striped = TRUE,
        bordered = TRUE,
        spacing = "xs"
        )


      # ------------------------------------------------------
      # NPDE figure lookup
      #
      # The historical NPDE helper may use slightly different
      # filenames. Search by figure meaning instead of
      # hardcoding one exact filename.
      # ------------------------------------------------------

      ai08_npde_find_figure <-
        function(
          patterns) {

          info <-
            ai08_qualification_info()


          if (is.null(info)) {
            return("")
          }


          figures_dir <-
            file.path(
              info$root,
              "Figures",
              "NPDE"
            )


          if (!dir.exists(figures_dir)) {
            return("")
          }


          files <-
            list.files(
              figures_dir,
              pattern = "\\.png$",
              full.names = TRUE,
              recursive = TRUE
            )


          if (!length(files)) {
            return("")
          }


          base <-
            tolower(
              basename(
                files
              )
            )


          for (pattern in patterns) {

            hit <-
              which(
                grepl(
                  pattern,
                  base,
                  ignore.case = TRUE
                )
              )


            if (length(hit)) {
              return(
                files[hit[1]]
              )
            }
          }


          ""
        }


      ai08_npde_plot <-
        function(
          patterns) {

          shiny::renderPlot({

            refresh_token()


            path <-
              ai08_npde_find_figure(
                patterns
              )


            shiny::req(
              nzchar(path),
              file.exists(path)
            )


            img <-
              png::readPNG(
                path
              )


            graphics::par(
              mar =
                c(
                  0,
                  0,
                  0,
                  0
                )
            )


            graphics::plot.new()


            graphics::rasterImage(
              img,
              0,
              0,
              1,
              1
            )
          })
        }


      output$ai08_npde_distribution_plot <-
        ai08_npde_plot(
          c(
            "hist",
            "distribution",
            "density"
          )
        )


      output$ai08_npde_qq_plot <-
        ai08_npde_plot(
          c(
            "qq",
            "q_q",
            "normal"
          )
        )


      output$ai08_npde_time_plot <-
        ai08_npde_plot(
          c(
            "vs_time",
            "time"
          )
        )


      output$ai08_npde_prediction_plot <-
        ai08_npde_plot(
          c(
            "vs_pred",
            "prediction",
            "pred"
          )
        )


      # ======================================================
      # AI08 Parameter Qualification
      # ======================================================


      # ------------------------------------------------------
      # Execute parameter qualification
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai08_run_parameter_qualification,
        {

          info <-
            ai08_qualification_info()


          if (
            is.null(info) ||
            !file.exists(
              info$component_status_path
            )
          ) {

            shiny::showNotification(
              paste(
                "Initialize AI08 Qualification before",
                "analyzing parameters."
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          result <-
            run_backend(
              "ai_stage08_qualification.R",
              c(
                ".ai8_run_parameter_qualification"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name()
              ),
              "Analyzing frozen final-model parameters..."
            )


          if (!is.null(result)) {

            shiny::showNotification(
              paste0(
                "AI08 Parameter Qualification: ",
                result$status,
                " | ",
                result$n_parameters,
                " parameters | ",
                result$n_parameter_review,
                " review | ",
                result$n_parameter_fail,
                " fail | ",
                result$n_shrinkage_review,
                " shrinkage review"
              ),
              type =
                if (
                  identical(
                    toupper(
                      as.character(
                        result$status
                      )
                    ),
                    "PASS"
                  )
                ) {
                  "message"
                } else if (
                  identical(
                    toupper(
                      as.character(
                        result$status
                      )
                    ),
                    "FAIL"
                  )
                ) {
                  "error"
                } else {
                  "warning"
                },
              duration = NULL
            )


            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # Persistent qualification summary
      # ------------------------------------------------------

      output$ai08_parameter_qualification_summary <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "ai08_parameter_qualification_summary.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          wanted <-
            intersect(
              c(
                "MODEL_ID",
                "STATUS",
                "N_PARAMETERS",
                "N_PARAMETER_FAIL",
                "N_PARAMETER_REVIEW",
                "N_ETA",
                "N_SHRINKAGE_REVIEW",
                "BOOTSTRAP_UNCERTAINTY_AVAILABLE"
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

              STATUS =
                "Status",

              N_PARAMETERS =
                "Parameters",

              N_PARAMETER_FAIL =
                "Parameter Fail",

              N_PARAMETER_REVIEW =
                "Parameter Review",

              N_ETA =
                "ETA Terms",

              N_SHRINKAGE_REVIEW =
                "Shrinkage Review",

              BOOTSTRAP_UNCERTAINTY_AVAILABLE =
                "Bootstrap Available"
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
      # Final parameter estimates + bootstrap uncertainty
      # ------------------------------------------------------

      output$ai08_parameter_estimates_table <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "Parameter_Qualification",
              "ai08_parameter_estimates_and_uncertainty.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          numeric_columns <-
            intersect(
              c(
                "estimate_natural_scale",
                "iiv_cv_percent",
                "exp_theta_per_transform_unit",
                "bootstrap_median",
                "bootstrap_q025",
                "bootstrap_q975",
                "bootstrap_median_bias_percent",
                "bootstrap_cv_percent"
              ),
              names(tab)
            )


          for (nm in numeric_columns) {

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
                "parameter",
                "parameter_family",
                "estimate_natural_scale",
                "iiv_cv_percent",
                "exp_theta_per_transform_unit",
                "bootstrap_n",
                "bootstrap_median",
                "bootstrap_q025",
                "bootstrap_q975",
                "bootstrap_median_bias_percent",
                "bootstrap_cv_percent",
                "bootstrap_stability",
                "numerical_status",
                "parameter_status"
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
              parameter =
                "Parameter",

              parameter_family =
                "Family",

              estimate_natural_scale =
                "Final Estimate",

              iiv_cv_percent =
                "IIV CV (%)",

              exp_theta_per_transform_unit =
                "exp(theta)",

              bootstrap_n =
                "Bootstrap N",

              bootstrap_median =
                "Bootstrap Median",

              bootstrap_q025 =
                "2.5%",

              bootstrap_q975 =
                "97.5%",

              bootstrap_median_bias_percent =
                "Median Bias (%)",

              bootstrap_cv_percent =
                "Bootstrap CV (%)",

              bootstrap_stability =
                "Bootstrap Stability",

              numerical_status =
                "Numerical",

              parameter_status =
                "Parameter Status"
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
      # ETA shrinkage
      # ------------------------------------------------------

      output$ai08_parameter_shrinkage_table <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "Parameter_Qualification",
              "ai08_eta_shrinkage.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          numeric_columns <-
            intersect(
              c(
                "omega_variance",
                "omega_sd",
                "ebe_variance",
                "ebe_sd",
                "shrink_sd_percent",
                "shrink_variance_percent"
              ),
              names(tab)
            )


          for (nm in numeric_columns) {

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
                "ETA",
                "omega_variance",
                "omega_sd",
                "ebe_variance",
                "ebe_sd",
                "shrink_sd_percent",
                "shrink_variance_percent",
                "classification",
                "qualification_status"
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
              ETA =
                "ETA",

              omega_variance =
                "Omega Variance",

              omega_sd =
                "Omega SD",

              ebe_variance =
                "EBE Variance",

              ebe_sd =
                "EBE SD",

              shrink_sd_percent =
                "SD Shrinkage (%)",

              shrink_variance_percent =
                "Variance Shrinkage (%)",

              classification =
                "Classification",

              qualification_status =
                "Status"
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
      # Diagnostic flags
      # ------------------------------------------------------

      output$ai08_parameter_diagnostic_flags <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "Parameter_Qualification",
              "ai08_parameter_diagnostic_flags.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          wanted <-
            intersect(
              c(
                "ITEM_TYPE",
                "ITEM",
                "STATUS",
                "DETAIL"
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
              ITEM_TYPE =
                "Type",

              ITEM =
                "Item",

              STATUS =
                "Status",

              DETAIL =
                "Detail"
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


      # ======================================================
      # AI08 Overall Qualification
      # ======================================================


      shiny::observeEvent(
        input$ai08_run_overall_qualification,
        {

          info <-
            ai08_qualification_info()


          if (
            is.null(info) ||
            !file.exists(
              info$component_status_path
            )
          ) {

            shiny::showNotification(
              paste(
                "Initialize AI08 Qualification before",
                "evaluating overall qualification."
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          result <-
            run_backend(
              "ai_stage08_qualification.R",
              c(
                ".ai8_run_overall_qualification"
              ),
              list(
                app_root =
                  app_root,
                project_name =
                  project_name()
              ),
              "Evaluating overall AI08 qualification..."
            )


          if (!is.null(result)) {

            shiny::showNotification(
              paste0(
                "AI08 Overall Qualification: ",
                result$status,
                " | ",
                result$acceptable_components,
                "/",
                result$required_components,
                " acceptable"
              ),
              type =
                if (
                  identical(
                    result$status,
                    "QUALIFIED"
                  )
                ) {

                  "message"

                } else if (
                  identical(
                    result$status,
                    "NOT QUALIFIED"
                  )
                ) {

                  "error"

                } else {

                  "warning"
                },
              duration = NULL
            )


            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # Overall summary
      # ------------------------------------------------------

      output$ai08_overall_qualification_summary <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "ai08_overall_qualification_summary.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          wanted <-
            intersect(
              c(
                "MODEL_ID",
                "QUALIFICATION_INTENSITY",
                "OVERALL_DISPOSITION",
                "REQUIRED_COMPONENTS",
                "ACCEPTABLE_COMPONENTS",
                "REVIEW_COMPONENTS",
                "FAILED_COMPONENTS",
                "INCOMPLETE_COMPONENTS",
                "DECISION_AUTHORITY"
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

              QUALIFICATION_INTENSITY =
                "Intensity",

              OVERALL_DISPOSITION =
                "Overall Disposition",

              REQUIRED_COMPONENTS =
                "Required",

              ACCEPTABLE_COMPONENTS =
                "Acceptable",

              REVIEW_COMPONENTS =
                "Review",

              FAILED_COMPONENTS =
                "Failed",

              INCOMPLETE_COMPONENTS =
                "Incomplete",

              DECISION_AUTHORITY =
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


      # ------------------------------------------------------
      # Required-component matrix
      # ------------------------------------------------------

      output$ai08_overall_component_matrix <-
        shiny::renderTable({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "Overall_Qualification",
              "ai08_overall_component_matrix.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          wanted <-
            intersect(
              c(
                "DISPLAY_LABEL",
                "STATUS",
                "QUALIFICATION_CLASS",
                "DETAIL",
                "COMPLETED_AT"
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
              DISPLAY_LABEL =
                "Component",

              STATUS =
                "Component Status",

              QUALIFICATION_CLASS =
                "Overall Classification",

              DETAIL =
                "Detail",

              COMPLETED_AT =
                "Completed At"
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
      # Interpretation panel
      # ------------------------------------------------------

      output$ai08_overall_interpretation <-
        shiny::renderUI({

          refresh_token()


          info <-
            ai08_qualification_info()


          shiny::req(
            !is.null(info)
          )


          path <-
            file.path(
              info$root,
              "Tables",
              "ai08_overall_qualification_summary.csv"
            )


          shiny::req(
            file.exists(path)
          )


          tab <-
            tryCatch(
              utils::read.csv(
                path,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ),
              error =
                function(e) NULL
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          disposition <-
            as.character(
              tab$OVERALL_DISPOSITION[1]
            )


          intensity <-
            as.character(
              tab$QUALIFICATION_INTENSITY[1]
            )


          detail <-
            as.character(
              tab$DETAIL[1]
            )


          interpretation <-
            if (
              identical(
                disposition,
                "QUALIFIED"
              )
            ) {

              paste(
                "All required AI08 qualification components are",
                "acceptable for the frozen final model.",
                "The model is QUALIFIED within the current",
                intensity,
                "qualification campaign."
              )

            } else if (
              identical(
                disposition,
                "REVIEW REQUIRED"
              )
            ) {

              paste(
                "All required analyses are complete, but one or more",
                "components require scientist review before the frozen",
                "model can be considered qualified."
              )

            } else if (
              identical(
                disposition,
                "NOT QUALIFIED"
              )
            ) {

              paste(
                "At least one required qualification component failed.",
                "The frozen final model is NOT QUALIFIED under the",
                "current qualification criteria."
              )

            } else {

              paste(
                "The overall qualification remains INCOMPLETE because",
                "one or more required components have not reached a",
                "completed qualification disposition."
              )
            }


          shiny::wellPanel(

            shiny::h4(
              paste(
                "Overall Disposition:",
                disposition
              )
            ),

            shiny::p(
              interpretation
            ),

            shiny::tags$small(
              detail,
              class = "text-muted"
            )
          )
        })


      shiny::observeEvent(
        input$run_ai08_dev,
        {

          run_backend(
            "ai_stage08_qualification.R",
            c(
              ".ai8_run"
            ),
            list(
              app_root =
                app_root,
              project_name =
                project_name(),
              n_sim =
                20L,
              seed =
                20260822
            ),
            "Running development AI08 qualification..."
          )
        }
      )


      shiny::observeEvent(
        input$run_ai08_formal,
        {

          run_backend(
            "ai_stage08_qualification.R",
            c(
              ".ai8_run"
            ),
            list(
              app_root =
                app_root,
              project_name =
                project_name(),
              n_sim =
                200L,
              seed =
                20260822
            ),
            "Running formal AI08 qualification..."
          )
        }
      )


      output$ai08_formal_summary <-
        shiny::renderTable({

          refresh_token()

          x <- .aiui_latest_formal_ai08(
            app_root,
            project_name()
          )

          shiny::req(
            !is.null(x),
            !is.null(
              x$summary
            )
          )

          wanted <- c(
            "n_sim",
            "run_type",
            "diagnostic_status",
            "qualification_status",
            "npde_mean",
            "npde_variance",
            "P_GLOBAL",
            "abs_npde_gt_3_pct",
            "spearman_npde_time",
            "spearman_npde_prediction"
          )

          wanted <- intersect(
            wanted,
            names(
              x$summary
            )
          )

          x$summary[
            ,
            wanted,
            drop = FALSE
          ]

        },
        striped = TRUE,
        bordered = TRUE
        )


      # ------------------------------------------------------
      # AI09 - Build Final Comparison
      # ------------------------------------------------------

      shiny::observeEvent(
        input$run_ai09,
        {

          run_backend(
            "ai_stage09_backend.R",
            c(
              ".ai9_run"
            ),
            list(
              app_root = app_root,
              project_name = project_name()
            ),
            "Building AI09 final comparison..."
          )
        }
      )


      # ------------------------------------------------------
      # AI09 -> Comparison / Reporting export
      # ------------------------------------------------------

      ai09_export_path <- shiny::reactiveVal(
        ""
      )


      shiny::observeEvent(
        input$export_ai09_reporting,
        {

          source(
            file.path(
              app_root,
              "R",
              "ai_stage09_export_reporting.R"
            ),
            local = .GlobalEnv
          )


          result <- tryCatch(

            .ai9x_export(
              app_root = app_root,
              project_name = project_name()
            ),

            error = function(e) e
          )


          if (
            inherits(
              result,
              "error"
            )
          ) {

            shiny::showNotification(
              conditionMessage(
                result
              ),
              type = "error",
              duration = NULL
            )

            return()
          }


          ai09_export_path(
            result$output_dir
          )


          shiny::showNotification(
            "AI09 exported to Comparison / Reporting.",
            type = "message",
            duration = 8
          )
        }
      )


      output$ai09_export_status <-
        shiny::renderText({

          path <- ai09_export_path()

          if (!nzchar(path)) {

            return(
              paste(
                "No reporting export created in this",
                "Shiny session yet."
              )
            )
          }

          paste(
            "Reporting snapshot:",
            path
          )
        })


      # ------------------------------------------------------
      # AI09 display
      # ------------------------------------------------------

      final_results <- shiny::reactive({

        refresh_token()
        input$refresh_ai09

        .aiui_final_results(
          app_root,
          project_name()
        )
      })



      # ======================================================
      # AI09 — AI-only method comparison
      #
      # Stable saved-artifact reader.
      #
      # IMPORTANT:
      #   * no ML execution
      #   * no NLME fitting
      #   * no AI08 rerun
      #   * no classical / SCM input
      # ======================================================


      ai09_refresh_counter <-
        shiny::reactiveVal(
          0L
        )


      # ------------------------------------------------------
      # Resolve the actual current project directory.
      #
      # Prefer project_name() exactly as stored on disk.
      # Only fall back to .cp_slug() if necessary.
      # ------------------------------------------------------

      ai09_project_dir <-
        function() {

          raw_name <-
            as.character(
              project_name()
            )


          direct <-
            file.path(
              app_root,
              "projects",
              raw_name
            )


          if (dir.exists(direct)) {
            return(direct)
          }


          if (
            exists(
              ".cp_slug",
              mode = "function"
            )
          ) {

            slug_name <-
              .cp_slug(
                raw_name
              )


            slug_path <-
              file.path(
                app_root,
                "projects",
                slug_name
              )


            if (dir.exists(slug_path)) {
              return(slug_path)
            }
          }


          NULL
        }


      # ------------------------------------------------------
      # Find latest AI09 run containing the NEW evidence matrix.
      #
      # We intentionally search by artifact rather than by the
      # run-directory name.
      # ------------------------------------------------------

      ai09_latest_ai_run <-
        function() {

          project_dir <-
            ai09_project_dir()


          if (is.null(project_dir)) {
            return(NULL)
          }


          root <-
            file.path(
              project_dir,
              "ai_integration",
              "09_Final_Comparison"
            )


          if (!dir.exists(root)) {
            return(NULL)
          }


          runs <-
            list.dirs(
              root,
              full.names = TRUE,
              recursive = FALSE
            )


          if (!length(runs)) {
            return(NULL)
          }


          evidence_paths <-
            file.path(
              runs,
              "Tables",
              "ai09_ai_method_evidence_matrix.csv"
            )


          keep <-
            file.exists(
              evidence_paths
            )


          runs <-
            runs[
              keep
            ]


          evidence_paths <-
            evidence_paths[
              keep
            ]


          if (!length(runs)) {
            return(NULL)
          }


          mtimes <-
            file.info(
              evidence_paths
            )$mtime


          runs[
            which.max(
              mtimes
            )
          ]
        }


      # ------------------------------------------------------
      # Generic AI09 table reader
      # ------------------------------------------------------

      ai09_read_table <-
        function(filename) {

          run_dir <-
            ai09_latest_ai_run()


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


      # ------------------------------------------------------
      # Reload button
      #
      # This only rereads SAVED evidence.
      # ------------------------------------------------------

      shiny::observeEvent(
        input$ai09_refresh_ai_comparison,
        {

          ai09_refresh_counter(
            ai09_refresh_counter() + 1L
          )


          run_dir <-
            ai09_latest_ai_run()


          if (is.null(run_dir)) {

            shiny::showNotification(
              paste(
                "No AI09 AI-only comparison artifact was found."
              ),
              type = "error",
              duration = NULL
            )

          } else {

            shiny::showNotification(
              paste(
                "Reloaded saved AI09 comparison:",
                basename(run_dir)
              ),
              type = "message"
            )
          }
        }
      )


      # ------------------------------------------------------
      # Visible status
      # ------------------------------------------------------

      output$ai09_load_status <-
        shiny::renderUI({

          ai09_refresh_counter()


          run_dir <-
            ai09_latest_ai_run()


          if (is.null(run_dir)) {

            return(
              shiny::wellPanel(

                shiny::tags$b(
                  "AI09 data status: NOT AVAILABLE"
                ),

                shiny::tags$br(),

                shiny::tags$span(
                  paste(
                    "No run containing",
                    "ai09_ai_method_evidence_matrix.csv",
                    "was found."
                  )
                )
              )
            )
          }


          matrix <-
            ai09_read_table(
              "ai09_ai_method_evidence_matrix.csv"
            )


          n_rows <-
            if (
              is.null(matrix)
            ) {
              0L
            } else {
              nrow(matrix)
            }


          shiny::wellPanel(

            shiny::tags$b(
              "AI09 data status: READY"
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
                "Saved evidence only:",
                "XGBoost, XGBoost + SHAP, SGNN V3,",
                "AI06, AI07, and AI08."
              ),
              class = "text-muted"
            )
          )
        })


      # ------------------------------------------------------
      # Main evidence matrix
      # ------------------------------------------------------

      ai09_matrix_data <-
        shiny::reactive({

          ai09_refresh_counter()


          tab <-
            ai09_read_table(
              "ai09_ai_method_evidence_matrix.csv"
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          tab
        })


      ai09_target_matrix <-
        shiny::reactive({

          tab <-
            ai09_matrix_data()


          shiny::req(
            input$ai09_target
          )


          tab[
            tab$TARGET ==
              input$ai09_target,
            ,
            drop = FALSE
          ]
        })


      # ------------------------------------------------------
      # Method definitions
      # ------------------------------------------------------

      output$ai09_method_definition <-
        shiny::renderTable({

          ai09_refresh_counter()


          tab <-
            ai09_read_table(
              "ai09_ai_method_definition.csv"
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          wanted <-
            intersect(
              c(
                "METHOD",
                "EVIDENCE_ROLE",
                "NOTES"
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
              METHOD =
                "Method",

              EVIDENCE_ROLE =
                "Evidence Role",

              NOTES =
                "Interpretation"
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
      # Evidence matrix table
      # ------------------------------------------------------

      output$ai09_ai_evidence_matrix <-
        shiny::renderTable({

          tab <-
            ai09_target_matrix()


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


          numeric_columns <-
            intersect(
              c(
                "XGB_IMPORTANCE",
                "SHAP_MEAN_ABS",
                "SGNN_POPULATION_SELECTION_FREQUENCY",
                "SGNN_BEST_MEDIAN_RANK"
              ),
              names(tab)
            )


          for (nm in numeric_columns) {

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
                "XGB+SHAP Evidence",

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
                "AI06 Selected",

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

      output$ai09_xgb_plot <-
        shiny::renderPlot({

          tab <-
            ai09_target_matrix()


          shiny::req(
            nrow(tab) > 0
          )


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
                  input$ai09_target,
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
      # SHAP plot
      # ------------------------------------------------------

      output$ai09_shap_plot <-
        shiny::renderPlot({

          tab <-
            ai09_target_matrix()


          shiny::req(
            nrow(tab) > 0
          )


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
                  input$ai09_target,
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
      # SGNN plot
      #
      # 0.70 = population stability criterion only.
      # Final EVIDENCE_CLASS remains authoritative.
      # ------------------------------------------------------

      output$ai09_sgnn_plot <-
        shiny::renderPlot({

          tab <-
            ai09_target_matrix()


          shiny::req(
            nrow(tab) > 0
          )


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
                  input$ai09_target,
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
      # AI06 selected relationships
      # ------------------------------------------------------

      output$ai09_selected_relationships <-
        shiny::renderTable({

          tab <-
            ai09_matrix_data()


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
                "Tree Evidence",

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
      # Final model outcome
      # ------------------------------------------------------

      output$ai09_final_model_outcome <-
        shiny::renderTable({

          ai09_refresh_counter()


          tab <-
            ai09_read_table(
              "ai09_final_model_outcome.csv"
            )


          shiny::req(
            !is.null(tab),
            nrow(tab) > 0
          )


          numeric_columns <-
            intersect(
              c(
                "DELTA_OBJF",
                "LRT_P_VALUE",
                "DELTA_AIC",
                "DELTA_BIC"
              ),
              names(tab)
            )


          for (nm in numeric_columns) {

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


      # ------------------------------------------------------
      # Final interpretation
      # ------------------------------------------------------

      output$ai09_final_interpretation <-
        shiny::renderUI({

          ai09_refresh_counter()


          tab <-
            ai09_read_table(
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


          covariates <-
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


          shiny::wellPanel(

            shiny::h4(
              paste(
                "Frozen model:",
                model_id
              )
            ),

            shiny::p(
              paste(
                "Frozen relationship(s):",
                covariates
              )
            ),

            shiny::p(
              paste(
                "AI08 disposition:",
                disposition,
                "within the",
                intensity,
                "qualification campaign."
              )
            ),

            shiny::p(
              paste(
                "This summarizes the model selected and frozen",
                "for the current workflow cycle.",
                "It does not imply that unrun AI07 combination",
                "models or unselected relationships were inferior."
              ),
              class = "text-muted"
            )
          )
        })


      # ------------------------------------------------------
      # Evidence provenance
      # ------------------------------------------------------

      output$ai09_source_manifest <-
        shiny::renderTable({

          ai09_refresh_counter()


          tab <-
            ai09_read_table(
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


      output$ai09_models <-
        shiny::renderTable({

          x <- final_results()

          shiny::req(
            !is.null(x),
            !is.null(
              x$models
            )
          )

          x$models

        },
        striped = TRUE,
        bordered = TRUE
        )


      output$ai09_effects <-
        shiny::renderTable({

          x <- final_results()

          shiny::req(
            !is.null(x),
            !is.null(
              x$effects
            )
          )

          x$effects

        },
        striped = TRUE,
        bordered = TRUE
        )


      output$ai09_qualification <-
        shiny::renderTable({

          x <- final_results()

          shiny::req(
            !is.null(x),
            !is.null(
              x$qualification
            )
          )

          x$qualification

        },
        striped = TRUE,
        bordered = TRUE
        )


      output$ai09_decision <-
        shiny::renderTable({

          x <- final_results()

          shiny::req(
            !is.null(x),
            !is.null(
              x$decision
            )
          )

          x$decision

        },
        striped = TRUE,
        bordered = TRUE
        )


      output$ai09_drop_one <-
        shiny::renderTable({

          x <- final_results()

          shiny::req(
            !is.null(x),
            !is.null(
              x$liver_drop
            )
          )

          x$liver_drop

        },
        striped = TRUE,
        bordered = TRUE
        )
    }
  )
}
