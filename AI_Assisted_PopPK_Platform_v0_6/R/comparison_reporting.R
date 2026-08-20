# ============================================================
# Comparison / Reporting
# Phase 1
#
# Purpose:
#   Present the Classical PopPK progression using saved,
#   project-specific Stage 08 qualification outputs.
#
# Architecture:
#
#   Original Classical
#          |
#          v
#   Qualification evidence
#          |
#          v
#   Stage 07 SCM findings
#          |
#          v
#   Scientist-selected SCM relationships
#          |
#          v
#   Future SCM-informed NLME refit
#          |
#          v
#   Classical vs SCM vs AI comparison
#
# Phase 1 is READ-ONLY with respect to model fitting.
# It does not modify Classical Stages 01-08.
# ============================================================


.cr_slug <- function(x) {

  x <- trimws(
    as.character(x)[1]
  )

  if (!nzchar(x)) {
    return("")
  }

  if (
    exists(
      ".prb_slug",
      mode = "function",
      inherits = TRUE
    )
  ) {
    return(
      .prb_slug(x)
    )
  }

  x <- gsub(
    "[^A-Za-z0-9._-]+",
    "_",
    x
  )

  gsub(
    "^_+|_+$",
    "",
    x
  )
}


.cr_latest_stage08 <- function(
    app_root,
    project_name) {

  slug <- .cr_slug(
    project_name
  )

  if (!nzchar(slug)) {
    return(NULL)
  }


  stage_root <- file.path(
    app_root,
    "projects",
    slug,
    "classical_poppk",
    "08_Qualification_ETA_Export"
  )


  if (!dir.exists(stage_root)) {
    return(NULL)
  }


  dirs <- list.dirs(
    stage_root,
    full.names = TRUE,
    recursive = FALSE
  )


  dirs <- dirs[
    grepl(
      "^run_",
      basename(dirs)
    )
  ]


  if (!length(dirs)) {

    decision <- file.path(
      stage_root,
      "Tables",
      "stage08_qualification_decision.csv"
    )

    if (file.exists(decision)) {
      return(stage_root)
    }

    return(NULL)
  }


  complete <- dirs[
    file.exists(
      file.path(
        dirs,
        "Tables",
        "stage08_qualification_decision.csv"
      )
    )
  ]


  if (!length(complete)) {
    return(NULL)
  }


  info <- file.info(
    complete
  )


  complete[
    order(
      info$mtime,
      decreasing = TRUE
    )
  ][1]
}


.cr_read_stage08 <- function(
    run_dir,
    filename) {

  if (
    is.null(run_dir) ||
    !dir.exists(run_dir)
  ) {
    return(NULL)
  }


  path <- file.path(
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
    error = function(e) NULL
  )
}


.cr_lookup <- function(
    tab,
    patterns,
    default = "Not available") {

  if (
    is.null(tab) ||
    !nrow(tab) ||
    ncol(tab) < 2
  ) {
    return(default)
  }


  keys <- tolower(
    as.character(
      tab[[1]]
    )
  )


  for (pattern in patterns) {

    hit <- grep(
      pattern,
      keys,
      ignore.case = TRUE
    )

    if (length(hit)) {

      value <- tab[
        hit[1],
        2,
        drop = TRUE
      ]

      if (
        length(value) &&
        !is.na(value)
      ) {
        return(
          as.character(value)
        )
      }
    }
  }


  default
}


.cr_scm_labels <- function(tab) {

  if (
    is.null(tab) ||
    !nrow(tab)
  ) {
    return(character())
  }


  nm <- tolower(
    names(tab)
  )


  cov_idx <- grep(
    "covariate",
    nm
  )[1]


  par_idx <- grep(
    "parameter|target",
    nm
  )[1]


  if (
    !is.na(cov_idx) &&
    !is.na(par_idx)
  ) {

    labels <- paste0(
      tab[[cov_idx]],
      " -> ",
      tab[[par_idx]]
    )

  } else {

    candidate_idx <- grep(
      "candidate|relationship",
      nm
    )[1]


    if (!is.na(candidate_idx)) {

      labels <- as.character(
        tab[[candidate_idx]]
      )

    } else {

      labels <- paste(
        "SCM candidate",
        seq_len(
          nrow(tab)
        )
      )
    }
  }


  stats::setNames(
    as.character(
      seq_len(
        nrow(tab)
      )
    ),
    labels
  )
}


comparison_reporting_ui <- function(id) {

  ns <- shiny::NS(id)


  shiny::tagList(

    shiny::div(
      class = "section-card",

      shiny::h3(
        "Model Progression and Comparison"
      ),

      shiny::p(
        class = "subtle",
        paste(
          "Compare the qualified Classical PopPK reference model,",
          "scientist-selected SCM-informed refinement, and the",
          "future AI-informed NLME model."
        )
      ),

      shiny::uiOutput(
        ns("stage08_source")
      )
    ),


    shiny::tabsetPanel(

      id = ns("model_comparison_tabs"),

      selected = "Classical Model",


      # ======================================================
      # TAB 1 - CLASSICAL MODEL
      # ======================================================

      shiny::tabPanel(
        "Classical Model",

        shiny::br(),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "A. Classical PopPK Baseline"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "The completed Stage 02 selected model remains",
              "the Classical reference model."
            )
          ),

          shiny::fluidRow(

            shiny::column(
              6,

              shiny::h5(
                "Selected Model"
              ),

              DT::DTOutput(
                ns("baseline_overview")
              )
            ),

            shiny::column(
              6,

              shiny::h5(
                "Fit Statistics"
              ),

              DT::DTOutput(
                ns("baseline_fit")
              )
            )
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "B. Classical Qualification Progression"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Qualification evidence integrated by",
              "Classical Stage 08."
            )
          ),

          DT::DTOutput(
            ns("qualification_progression")
          )
        ),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "C. Stage 07 SCM Findings"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Forward-screen relationships are candidates for",
              "scientist review. Stage 07 does not automatically",
              "retain covariates."
            )
          ),

          DT::DTOutput(
            ns("scm_candidates")
          )
        )
      ),


      # ======================================================
      # TAB 2 - SCM-INFORMED MODEL
      # ======================================================

      shiny::tabPanel(
        "SCM-Informed Model",

        shiny::br(),


        # ----------------------------------------------------
        # D
        # ----------------------------------------------------

        shiny::div(
          class = "section-card",

          shiny::h4(
            "D. Scientist-Selected Model Specification"
          ),

          shiny::div(
            class = "clinical-note",

            shiny::tags$b(
              "Scientist-controlled refinement"
            ),

            shiny::tags$br(),

            paste(
              "Select one or more Stage 07 forward-screen",
              "relationships. Selected effects are fitted",
              "simultaneously in one multivariable NLME model."
            )
          ),

          shiny::br(),

          shiny::uiOutput(
            ns("scm_selection_ui")
          ),

          shiny::br(),

          shiny::h5(
            "Selected Relationships"
          ),

          DT::DTOutput(
            ns("selected_scm")
          ),

          shiny::br(),

          shiny::radioButtons(
            ns("scm_run_mode"),
            "Diagnostic run",
            choices = c(
              "Development - 20 simulations" = "development",
              "Formal comparison - 200 simulations" = "formal"
            ),
            selected = "development",
            inline = TRUE
          ),

          shiny::actionButton(
            ns("run_scm_model"),
            "Fit SCM-Informed Model",
            icon = shiny::icon("play"),
            class = "btn-primary"
          ),

          shiny::span(
            style = "margin-left:15px;",

            shiny::tags$b(
              shiny::textOutput(
                ns("scm_model_status"),
                inline = TRUE
              )
            )
          ),

          shiny::br(),
          shiny::br(),

          shiny::p(
            class = "subtle",
            paste(
              "Current development configuration performs the",
              "multivariable FOCEI refit followed by ETA,",
              "shrinkage, GOF and VPC evaluation."
            )
          )
        ),


        # ----------------------------------------------------
        # E
        # ----------------------------------------------------

        shiny::div(
          class = "section-card",

          shiny::h4(
            "E. Original vs SCM-Informed Model"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Positive improvement values represent lower",
              "OBJF, AIC or BIC for the SCM-informed model."
            )
          ),

          DT::DTOutput(
            ns("comparison_matrix")
          ),

          shiny::br(),

          shiny::uiOutput(
            ns("scm_joint_test_ui")
          ),

          shiny::br(),

          shiny::h5(
            "Fitted Covariate Effects"
          ),

          DT::DTOutput(
            ns("scm_theta_estimates")
          )
        ),


        # ----------------------------------------------------
        # F
        # ----------------------------------------------------

        shiny::div(
          class = "section-card",

          shiny::h4(
            "F. GOF Comparison"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Goodness-of-fit diagnostics for the original",
              "Classical model and SCM-informed model."
            )
          ),

          shiny::fluidRow(

            shiny::column(
              6,

              shiny::h5(
                "Original Classical"
              ),

              shiny::uiOutput(
                ns("classical_gof_panel")
              )
            ),

            shiny::column(
              6,

              shiny::h5(
                "SCM-Informed"
              ),

              shiny::uiOutput(
                ns("scm_gof_panel")
              )
            )
          )
        ),


        # ----------------------------------------------------
        # G
        # ----------------------------------------------------

        shiny::div(
          class = "section-card",

          shiny::h4(
            "G. VPC Comparison"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Visual predictive checks before and after",
              "SCM-informed refinement."
            )
          ),

          shiny::fluidRow(

            shiny::column(
              6,

              shiny::h5(
                "Original Classical"
              ),

              shiny::uiOutput(
                ns("classical_vpc_panel")
              )
            ),

            shiny::column(
              6,

              shiny::h5(
                "SCM-Informed"
              ),

              shiny::uiOutput(
                ns("scm_vpc_panel")
              )
            )
          )
        ),


        # ----------------------------------------------------
        # H
        # ----------------------------------------------------

        shiny::div(
          class = "section-card",

          shiny::h4(
            "H. ETA / Shrinkage / NPDE Comparison"
          ),

          shiny::p(
            class = "subtle",
            paste(
              "Evaluate whether SCM covariates explain",
              "interindividual variability without degrading",
              "individual or predictive diagnostics."
            )
          ),


          shiny::h5(
            "Original Classical ETA QC"
          ),

          DT::DTOutput(
            ns("eta_qc")
          ),


          shiny::br(),


          shiny::uiOutput(
            ns("scm_extended_diagnostics_status")
          ),

          shiny::br(),

          shiny::h5(
            "SCM-Informed NPDE Summary"
          ),

          DT::DTOutput(
            ns("scm_npde_summary")
          ),


          shiny::br(),


          shiny::fluidRow(

            shiny::column(
              6,

              shiny::h5(
                "Original Classical NPDE"
              ),

              shiny::uiOutput(
                ns("classical_npde_panel")
              )
            ),

            shiny::column(
              6,

              shiny::h5(
                "SCM-Informed NPDE"
              ),

              shiny::uiOutput(
                ns("scm_npde_panel")
              )
            )
          )
        )
      ),


      # ======================================================
      # TAB 3 - AI-INFORMED MODEL
      # ======================================================

      shiny::tabPanel(
        "AI-Informed Model",

        shiny::br(),


        shiny::div(
          class = "section-card",

          shiny::h4(
            "I. Final Three-Model Comparison"
          ),

          shiny::div(
            class = "clinical-note",

            shiny::tags$b(
              "Final comparison target"
            ),

            shiny::tags$br(),

            paste(
              "Original Classical vs SCM-Informed Classical",
              "vs AI-Informed NLME."
            )
          ),

          shiny::br(),

          shiny::p(
            paste(
              "AI results will populate here from the existing",
              "AI Integration workflow after the AI-informed",
              "NLME model has been independently qualified."
            )
          ),

          shiny::uiOutput(
            ns("ai_comparison_status")
          )
        )
      )
    )
  )
}


comparison_reporting_server <- function(
    id,
    app_root,
    project_name_reactive) {

  shiny::moduleServer(

    id,

    function(input, output, session) {


      # ======================================================
      # SCM-informed model state
      # ======================================================

      scm_result <-
        shiny::reactiveVal(
          NULL
        )


      scm_status <-
        shiny::reactiveVal(
          "NOT RUN"
        )


      stage08_dir <- shiny::reactive({

        project_name <-
          project_name_reactive()


        if (
          is.null(project_name) ||
          !nzchar(
            trimws(
              as.character(project_name)[1]
            )
          )
        ) {
          return(NULL)
        }


        .cr_latest_stage08(
          app_root = app_root,
          project_name = project_name
        )
      })


      read_stage08 <- function(filename) {

        .cr_read_stage08(
          stage08_dir(),
          filename
        )
      }


      output$stage08_source <-
        shiny::renderUI({

          path <- stage08_dir()


          if (is.null(path)) {

            return(
              shiny::div(
                class = "clinical-note",
                shiny::tags$b(
                  "Stage 08 package not detected"
                ),
                shiny::tags$br(),
                paste(
                  "Complete Classical Stage 08 for the active",
                  "project before using the comparison workspace."
                )
              )
            )
          }


          shiny::div(
            class = "clinical-note",

            shiny::tags$b(
              "Classical source package"
            ),

            shiny::tags$br(),

            shiny::code(
              path
            )
          )
        })


      output$baseline_overview <-
        DT::renderDT({

          tab <- read_stage08(
            "stage08_final_model_overview.csv"
          )


          shiny::validate(
            shiny::need(
              !is.null(tab),
              "Stage 08 model overview is not available."
            )
          )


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


      output$baseline_fit <-
        DT::renderDT({

          tab <- read_stage08(
            "stage08_fit_statistics.csv"
          )


          shiny::validate(
            shiny::need(
              !is.null(tab),
              "Stage 08 fit statistics are not available."
            )
          )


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


      output$qualification_progression <-
        DT::renderDT({

          tab <- read_stage08(
            "stage08_qualification_stage_summary.csv"
          )


          shiny::validate(
            shiny::need(
              !is.null(tab),
              "Stage 08 qualification summary is not available."
            )
          )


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


      scm_table <- shiny::reactive({

        read_stage08(
          "stage08_scm_forward_candidates.csv"
        )
      })


      output$scm_candidates <-
        DT::renderDT({

          tab <- scm_table()


          shiny::validate(
            shiny::need(
              !is.null(tab),
              "No Stage 07 SCM forward candidates are available."
            )
          )


          DT::datatable(
            tab,
            rownames = FALSE,
            options = list(
              pageLength = 10,
              searching = FALSE,
              info = FALSE,
              scrollX = TRUE
            ),
            class = "compact stripe hover"
          )
        })


      output$scm_selection_ui <-
        shiny::renderUI({

          tab <- scm_table()


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            return(
              shiny::div(
                class = "clinical-note",
                "No SCM candidates are currently available for selection."
              )
            )
          }


          shiny::checkboxGroupInput(
            session$ns(
              "scm_selected_rows"
            ),
            "Relationships to carry forward",
            choices = .cr_scm_labels(
              tab
            ),
            selected = character()
          )
        })


      output$selected_scm <-
        DT::renderDT({

          tab <- scm_table()


          shiny::validate(
            shiny::need(
              !is.null(tab),
              "No SCM candidate table is available."
            )
          )


          selected <-
            input$scm_selected_rows


          if (!length(selected)) {

            empty <- data.frame(
              Status =
                "No SCM relationships selected",
              stringsAsFactors = FALSE
            )


            return(
              DT::datatable(
                empty,
                rownames = FALSE,
                options = list(
                  paging = FALSE,
                  searching = FALSE,
                  info = FALSE
                )
              )
            )
          }


          idx <- suppressWarnings(
            as.integer(
              selected
            )
          )


          idx <- idx[
            !is.na(idx) &
            idx >= 1 &
            idx <= nrow(tab)
          ]


          DT::datatable(
            tab[
              idx,
              ,
              drop = FALSE
            ],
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


      # ======================================================
      # Phase 2 - scientist-selected SCM-informed NLME refit
      # ======================================================

      shiny::observeEvent(
        input$run_scm_model,
        {

          selected_rows <-
            input$scm_selected_rows


          if (!length(selected_rows)) {

            shiny::showNotification(
              "Select at least one Stage 07 relationship.",
              type = "warning",
              duration = 5
            )

            return(
              invisible(NULL)
            )
          }


          tab <- scm_table()


          if (
            is.null(tab) ||
            !nrow(tab)
          ) {

            shiny::showNotification(
              "Stage 07 SCM candidate table is not available.",
              type = "error",
              duration = 6
            )

            return(
              invisible(NULL)
            )
          }


          idx <-
            suppressWarnings(
              as.integer(
                selected_rows
              )
            )


          idx <- idx[
            is.finite(idx) &
            idx >= 1 &
            idx <= nrow(tab)
          ]


          if (!length(idx)) {

            shiny::showNotification(
              "No valid SCM relationships were selected.",
              type = "error",
              duration = 6
            )

            return(
              invisible(NULL)
            )
          }


          candidate_ids <-
            as.character(
              tab$candidate_id[
                idx
              ]
            )


          project_name <-
            project_name_reactive()


          scm_status(
            paste0(
              "RUNNING - ",
              length(candidate_ids),
              " relationship(s)"
            )
          )


          shiny::showNotification(
            paste(
              "Running SCM-informed model:",
              paste(
                candidate_ids,
                collapse = ", "
              )
            ),
            type = "message",
            duration = NULL,
            id = "scm-model-run"
          )


          n_diagnostic_sim <-
            if (
              identical(
                input$scm_run_mode,
                "formal"
              )
            ) {
              200L
            } else {
              20L
            }


          result <-
            tryCatch(

              .cscm_run(
                app_root =
                  app_root,
                project_name =
                  project_name,
                selected_candidate_ids =
                  candidate_ids,

                # Development comparison setting.
                # Formal VPC settings can be exposed later.
                n_vpc =
                  n_diagnostic_sim,

                vpc_seed =
                  20260819L
              ),

              error = function(e) e
            )


          shiny::removeNotification(
            "scm-model-run"
          )


          if (
            inherits(
              result,
              "error"
            )
          ) {

            scm_result(
              NULL
            )

            scm_status(
              paste0(
                "ERROR - ",
                conditionMessage(result)
              )
            )


            shiny::showNotification(
              conditionMessage(result),
              type = "error",
              duration = 10
            )

            return(
              invisible(NULL)
            )
          }


          npde_result <-
            tryCatch(

              .cscm_run_npde(
                app_root =
                  app_root,

                project_name =
                  project_name,

                scm_result =
                  result,

                n_sim =
                  n_diagnostic_sim,

                seed =
                  20260820L
              ),

              error = function(e) e
            )


          if (
            inherits(
              npde_result,
              "error"
            )
          ) {

            result$npde <-
              NULL

            result$npde_status <-
              paste0(
                "ERROR - ",
                conditionMessage(
                  npde_result
                )
              )


            shiny::showNotification(
              paste(
                "SCM model completed, but NPDE requires review:",
                conditionMessage(
                  npde_result
                )
              ),
              type = "warning",
              duration = 10
            )

          } else {

            result$npde <-
              npde_result

            result$npde_status <-
              npde_result$qualification_status
          }


          scm_result(
            result
          )


          scm_status(

            if (
              !is.null(
                result$npde
              )
            ) {

              paste0(
                "COMPLETE - NPDE ",
                result$npde$qualification_status
              )

            } else {

              "COMPLETE - NPDE REVIEW"
            }
          )


          shiny::showNotification(
            "SCM-informed model and requested diagnostics completed.",
            type = "message",
            duration = 6
          )
        }
      )


      output$scm_model_status <-
        shiny::renderText({

          scm_status()
        })


      # ======================================================
      # E. Original vs SCM-informed model
      # ======================================================

      output$comparison_matrix <-
        DT::renderDT({

          x <- scm_result()


          if (!is.null(x)) {

            tab <- x$comparison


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

          } else {

            fit <- read_stage08(
              "stage08_fit_statistics.csv"
            )


            baseline <- data.frame(

              metric = c(
                "OBJF",
                "AIC",
                "BIC"
              ),

              Original_Classical = c(

                .cr_lookup(
                  fit,
                  c("^objf$", "objective")
                ),

                .cr_lookup(
                  fit,
                  c("^aic$")
                ),

                .cr_lookup(
                  fit,
                  c("^bic$")
                )
              ),

              SCM_Informed =
                rep(
                  "NOT RUN",
                  3
                ),

              stringsAsFactors = FALSE
            )


            DT::datatable(
              baseline,
              rownames = FALSE,
              options = list(
                paging = FALSE,
                searching = FALSE,
                info = FALSE,
                scrollX = TRUE
              ),
              class = "compact stripe hover"
            )
          }
        })


      # ======================================================
      # E. Joint test and covariate effects
      # ======================================================

      output$scm_joint_test_ui <-
        shiny::renderUI({

          x <- scm_result()


          if (is.null(x)) {

            return(
              shiny::div(
                class = "clinical-note",
                paste(
                  "Fit an SCM-informed model to calculate the",
                  "joint likelihood-ratio comparison."
                )
              )
            )
          }


          test <- x$joint_test


          if (
            is.null(test) ||
            !nrow(test)
          ) {

            return(
              shiny::div(
                class = "clinical-note",
                "Joint likelihood-ratio result is not available."
              )
            )
          }


          shiny::div(
            class = "clinical-note",

            shiny::tags$b(
              "Joint SCM likelihood-ratio test"
            ),

            shiny::tags$br(),

            paste0(
              "Effects: ",
              test$n_covariate_effects[1],
              " | Delta OBJF: ",
              format(
                test$delta_objf[1],
                digits = 5
              ),
              " | df: ",
              test$lrt_df[1],
              " | p = ",
              format(
                test$joint_lrt_p_value[1],
                scientific = TRUE,
                digits = 4
              )
            )
          )
        })


      output$scm_theta_estimates <-
        DT::renderDT({

          x <- scm_result()


          shiny::validate(
            shiny::need(
              !is.null(x),
              "Fit an SCM-informed model to estimate covariate effects."
            )
          )


          DT::datatable(
            x$theta_estimates,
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


      # ======================================================
      # GOF / VPC figure helpers
      # ======================================================

      .cr_latest_saved_stage <- function(stage_name) {

        slug <-
          .cr_slug(
            project_name_reactive()
          )


        root <-
          file.path(
            app_root,
            "projects",
            slug,
            "classical_poppk",
            stage_name
          )


        if (!dir.exists(root)) {
          return(NULL)
        }


        runs <-
          list.dirs(
            root,
            recursive = FALSE,
            full.names = TRUE
          )


        runs <-
          runs[
            grepl(
              "^run_",
              basename(runs)
            )
          ]


        if (!length(runs)) {
          return(root)
        }


        info <-
          file.info(
            runs
          )


        runs[
          order(
            info$mtime,
            decreasing = TRUE
          )
        ][1]
      }


      .cr_stage_figure_panel <- function(
          run_dir,
          pattern,
          empty_message) {

        if (
          is.null(run_dir) ||
          !dir.exists(run_dir)
        ) {

          return(
            shiny::div(
              class = "clinical-note",
              empty_message
            )
          )
        }


        figures_dir <-
          file.path(
            run_dir,
            "Figures"
          )


        files <-
          list.files(
            figures_dir,
            pattern = pattern,
            full.names = TRUE,
            ignore.case = TRUE
          )


        if (!length(files)) {

          return(
            shiny::div(
              class = "clinical-note",
              empty_message
            )
          )
        }


        shiny::tagList(
          lapply(
            files,
            function(f) {

              shiny::div(
                style = "margin-bottom:18px;",

                shiny::tags$b(
                  basename(f)
                ),

                shiny::br(),

                .comparison_image(
                  f
                )
              )
            }
          )
        )
      }


      .comparison_image <- function(path) {

        if (
          is.null(path) ||
          !file.exists(path)
        ) {

          return(
            shiny::div(
              class = "clinical-note",
              "Figure not available."
            )
          )
        }


        shiny::tags$img(
          src = session$fileUrl(
            name =
              paste0(
                "comparison_",
                basename(path)
              ),
            file =
              path,
            contentType =
              "image/png"
          ),
          style =
            "width:100%; height:auto;"
        )
      }


      output$classical_gof_panel <-
        shiny::renderUI({

          .cr_stage_figure_panel(

            .cr_latest_saved_stage(
              "04_Model_Diagnostics_GOF_VPC"
            ),

            "^stage04_gof_.*\\.png$",

            "Classical Stage 04 GOF figures were not detected."
          )
        })


      output$classical_vpc_panel <-
        shiny::renderUI({

          .cr_stage_figure_panel(

            .cr_latest_saved_stage(
              "04_Model_Diagnostics_GOF_VPC"
            ),

            "^stage04_vpc_.*\\.png$",

            "Classical Stage 04 VPC figures were not detected."
          )
        })


      output$classical_npde_panel <-
        shiny::renderUI({

          .cr_stage_figure_panel(

            .cr_latest_saved_stage(
              "06_NPDE"
            ),

            "^stage06_npde_.*\\.png$",

            "Classical Stage 06 NPDE figures were not detected."
          )
        })


      output$scm_npde_panel <-
        shiny::renderUI({

          x <- scm_result()


          if (is.null(x)) {

            return(
              shiny::div(
                class = "clinical-note",
                "Run an SCM-informed model before evaluating SCM NPDE."
              )
            )
          }


          npde_files <-
            list.files(
              file.path(
                x$output_dir,
                "Figures"
              ),
              pattern = "npde.*\\.png$",
              full.names = TRUE,
              ignore.case = TRUE
            )


          if (!length(npde_files)) {

            return(
              shiny::div(
                class = "clinical-note",
                paste(
                  "SCM-specific NPDE has not yet been generated.",
                  "ETA/shrinkage, GOF and VPC are available."
                )
              )
            )
          }


          shiny::tagList(
            lapply(
              npde_files,
              function(f) {

                shiny::div(
                  style = "margin-bottom:18px;",

                  shiny::tags$b(
                    basename(f)
                  ),

                  shiny::br(),

                  .comparison_image(
                    f
                  )
                )
              }
            )
          )
        })


      output$scm_gof_panel <-
        shiny::renderUI({

          x <- scm_result()


          if (is.null(x)) {

            return(
              shiny::div(
                class = "clinical-note",
                "Run an SCM-informed model to generate GOF diagnostics."
              )
            )
          }


          figures_dir <-
            file.path(
              x$output_dir,
              "Figures"
            )


          files <- list.files(
            figures_dir,
            pattern = "gof.*\\.png$",
            full.names = TRUE,
            ignore.case = TRUE
          )


          if (!length(files)) {

            return(
              shiny::div(
                class = "clinical-note",
                "SCM GOF figures were not detected."
              )
            )
          }


          shiny::tagList(
            lapply(
              files,
              function(f) {

                shiny::div(
                  style = "margin-bottom:18px;",

                  shiny::tags$b(
                    basename(f)
                  ),

                  shiny::br(),

                  .comparison_image(
                    f
                  )
                )
              }
            )
          )
        })


      output$scm_vpc_panel <-
        shiny::renderUI({

          x <- scm_result()


          if (is.null(x)) {

            return(
              shiny::div(
                class = "clinical-note",
                "Run an SCM-informed model to generate VPC diagnostics."
              )
            )
          }


          figures_dir <-
            file.path(
              x$output_dir,
              "Figures"
            )


          files <- list.files(
            figures_dir,
            pattern = "vpc.*\\.png$",
            full.names = TRUE,
            ignore.case = TRUE
          )


          if (!length(files)) {

            return(
              shiny::div(
                class = "clinical-note",
                "SCM VPC figures were not detected."
              )
            )
          }


          shiny::tagList(
            lapply(
              files,
              function(f) {

                shiny::div(
                  style = "margin-bottom:18px;",

                  shiny::tags$b(
                    basename(f)
                  ),

                  shiny::br(),

                  .comparison_image(
                    f
                  )
                )
              }
            )
          )
        })


      # ======================================================
      # H. ETA / Shrinkage / NPDE
      # ======================================================

      output$scm_extended_diagnostics_status <-
        shiny::renderUI({

          x <- scm_result()


          if (is.null(x)) {

            return(
              shiny::div(
                class = "clinical-note",
                paste(
                  "SCM-informed ETA, shrinkage and NPDE",
                  "results are not available yet."
                )
              )
            )
          }


          shiny::tagList(

            shiny::h5(
              "SCM-Informed ETA Summary"
            ),

            DT::datatable(
              x$eta_summary,
              rownames = FALSE,
              options = list(
                paging = FALSE,
                searching = FALSE,
                info = FALSE,
                scrollX = TRUE
              ),
              class = "compact stripe hover"
            ),

            shiny::br(),

            shiny::h5(
              "SCM-Informed Shrinkage"
            ),

            DT::datatable(
              x$shrinkage,
              rownames = FALSE,
              options = list(
                paging = FALSE,
                searching = FALSE,
                info = FALSE,
                scrollX = TRUE
              ),
              class = "compact stripe hover"
            ),

            shiny::br(),

            shiny::div(
              class = "clinical-note",

              shiny::tags$b(
                "NPDE"
              ),

              shiny::tags$br(),

              paste(
                "Formal SCM-informed NPDE is intentionally",
                "not run yet. Stage 06 currently loads the",
                "Stage 02 fit internally and must first be",
                "generalized to accept an arbitrary fitted model."
              )
            )
          )
        })


      output$scm_npde_summary <-
        DT::renderDT({

          x <- scm_result()


          shiny::validate(
            shiny::need(
              !is.null(x) &&
              !is.null(x$npde),
              "Run an SCM-informed model to generate NPDE."
            )
          )


          DT::datatable(
            x$npde$summary,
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


      output$ai_comparison_status <-
        shiny::renderUI({

          shiny::div(
            class = "clinical-note",

            shiny::tags$b(
              "AI-informed comparison"
            ),

            shiny::tags$br(),

            paste(
              "The Classical and SCM-informed comparison workflow",
              "is being established first. AI07/AI08/AI09 results",
              "will populate this tab without rewriting their",
              "existing provenance."
            )
          )
        })


      output$eta_qc <-
        DT::renderDT({

          tab <- read_stage08(
            "stage08_eta_export_qc.csv"
          )


          shiny::validate(
            shiny::need(
              !is.null(tab),
              "Stage 08 ETA QC is not available."
            )
          )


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
    }
  )
}
