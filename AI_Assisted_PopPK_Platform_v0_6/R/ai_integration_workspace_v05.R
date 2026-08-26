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
          )
        ),


        # ====================================================
        # AI06
        # ====================================================

        shiny::tabPanel(
          "06 Specification",

          shiny::br(),

          shiny::h3(
            "AI06 — Scientist Model Specification"
          ),

          shiny::p(
            paste(
              "Machine learning does not automatically retain",
              "covariates. The scientist selects relationships",
              "and model forms before nlmixr2 fitting."
            )
          ),

          shiny::actionButton(
            ns("create_ai06"),
            "Create Scientist Review Template"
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
              3,

              shiny::checkboxInput(
                ns("include"),
                "Include",
                FALSE
              )
            ),

            shiny::column(
              3,

              shiny::selectInput(
                ns("selected_form"),
                "Selected model form",
                choices = c(
                  "",
                  "POWER_MEDIAN",
                  "POWER_CUSTOM",
                  "CENTERED_10_MEDIAN",
                  "CENTERED_CUSTOM",
                  "THRESHOLD",
                  "BINARY_LEVEL"
                )
              )
            ),

            shiny::column(
              2,

              shiny::numericInput(
                ns("reference_value"),
                "Reference",
                NA_real_
              )
            ),

            shiny::column(
              2,

              shiny::numericInput(
                ns("scale_value"),
                "Scale",
                NA_real_
              )
            )
          ),

          shiny::fluidRow(

            shiny::column(
              3,

              shiny::numericInput(
                ns("threshold"),
                "Threshold",
                NA_real_
              )
            ),

            shiny::column(
              3,

              shiny::textInput(
                ns("selected_level"),
                "Selected categorical level",
                ""
              )
            ),

            shiny::column(
              6,

              shiny::textAreaInput(
                ns("rationale"),
                "Scientist rationale",
                "",
                width = "100%"
              )
            )
          ),

          shiny::actionButton(
            ns("save_candidate"),
            "Save Candidate Decision"
          ),

          shiny::actionButton(
            ns("finalize_ai06"),
            "Finalize AI06",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          DT::DTOutput(
            ns("ai06_review")
          ),

          shiny::br(),

          .aiw_browser_ui(
            ns,
            "ai06"
          )
        ),


        # ====================================================
        # AI07
        # ====================================================

        shiny::tabPanel(
          "07 NLME Refit",

          shiny::br(),

          shiny::h3(
            "AI07 — AI-Informed nlmixr2 Refit"
          ),

          shiny::numericInput(
            ns("ai07_vpc"),
            "Development VPC simulations",
            value = 20,
            min = 2
          ),

          shiny::actionButton(
            ns("run_ai07"),
            "Run AI07 Refit",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          .aiw_browser_ui(
            ns,
            "ai07"
          )
        ),


        # ====================================================
        # AI08
        # ====================================================

        shiny::tabPanel(
          "08 Qualification",

          shiny::br(),

          shiny::h3(
            "AI08 — Independent Qualification"
          ),

          shiny::fluidRow(

            shiny::column(
              4,

              shiny::actionButton(
                ns("run_ai08_dev"),
                "Development NPDE (20)"
              )
            ),

            shiny::column(
              4,

              shiny::actionButton(
                ns("run_ai08_formal"),
                "Formal NPDE (200)",
                class = "btn-primary"
              )
            )
          ),

          shiny::br(),

          shiny::h4(
            "Latest Formal Qualification"
          ),

          shiny::tableOutput(
            ns("ai08_formal_summary")
          ),

          shiny::br(),

          .aiw_browser_ui(
            ns,
            "ai08"
          )
        ),


        # ====================================================
        # AI09
        # ====================================================

        shiny::tabPanel(
          "09 Final Comparison",

          shiny::br(),

          shiny::h3(
            "AI09 — Final Integrated Model Comparison"
          ),

          shiny::p(
            paste(
              "Original Classical vs SCM-Informed vs",
              "AI-Informed model."
            )
          ),

          shiny::actionButton(
            ns("run_ai09"),
            "Build Final Comparison",
            icon = shiny::icon("play"),
            class = "btn-primary"
          ),

          shiny::actionButton(
            ns("refresh_ai09"),
            "Reload AI09 Results"
          ),

          shiny::actionButton(
            ns("export_ai09_reporting"),
            "Export to Comparison / Report",
            class = "btn-primary"
          ),

          shiny::br(),
          shiny::br(),

          shiny::textOutput(
            ns("ai09_export_status")
          ),

          shiny::br(),

          shiny::h4(
            "Three-Model Comparison"
          ),

          shiny::div(
            style = paste0(
              "width:100%;",
              "max-width:100%;",
              "overflow-x:auto;",
              "overflow-y:hidden;",
              "-webkit-overflow-scrolling:touch;"
            ),

            shiny::tableOutput(
              ns("ai09_models")
            )
          ),

          shiny::h4(
            "Covariate Effects"
          ),

          shiny::div(
            style = paste0(
              "width:100%;",
              "max-width:100%;",
              "overflow-x:auto;",
              "overflow-y:hidden;",
              "-webkit-overflow-scrolling:touch;"
            ),

            shiny::tableOutput(
              ns("ai09_effects")
            )
          ),

          shiny::h4(
            "AI Qualification"
          ),

          shiny::div(
            style = paste0(
              "width:100%;",
              "max-width:100%;",
              "overflow-x:auto;",
              "overflow-y:hidden;",
              "-webkit-overflow-scrolling:touch;"
            ),

            shiny::tableOutput(
              ns("ai09_qualification")
            )
          ),

          shiny::h4(
            "Final Decision"
          ),

          shiny::div(
            style = paste0(
              "width:100%;",
              "max-width:100%;",
              "overflow-x:auto;",
              "overflow-y:hidden;",
              "-webkit-overflow-scrolling:touch;"
            ),

            shiny::tableOutput(
              ns("ai09_decision")
            )
          ),

          shiny::h4(
            "Novel AI-Discovered Relationship"
          ),

          shiny::div(
            style = paste0(
              "width:100%;",
              "max-width:100%;",
              "overflow-x:auto;",
              "overflow-y:hidden;",
              "-webkit-overflow-scrolling:touch;"
            ),

            shiny::tableOutput(
              ns("ai09_drop_one")
            )
          ),

          shiny::br(),

          .aiw_browser_ui(
            ns,
            "ai09"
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

      register_browser(
        "ai03",
        "03_SHAP",
        c(
          "source_covariate_shap_importance",
          "relationship"
        )
      )

      register_browser(
        "ai04",
        "04_SGNN",
        c(
          "evidence_summary",
          "final_evidence"
        )
      )

      register_browser(
        "ai05",
        "05_Consensus",
        c(
          "main_effect_consensus"
        )
      )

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


        tab <-
          if (
            !is.null(
              info$template
            )
          ) {
            info$template
          } else {
            info$final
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

        tab$SELECTED_FORM[i] <-
          input$selected_form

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
          input$selected_level

        tab$SCIENTIST_RATIONALE[i] <-
          input$rationale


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


      output$ai06_review <-
        DT::renderDT({

          tab <- ai06_state()

          shiny::req(
            !is.null(tab),
            nrow(tab)
          )

          wanted <- c(
            "INCLUDE",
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
