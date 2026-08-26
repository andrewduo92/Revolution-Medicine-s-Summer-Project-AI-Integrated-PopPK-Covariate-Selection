# ============================================================
# AI Integration v0.5 - Shiny UI modules
# ============================================================


ai_integration_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    shiny::fluidRow(

      shiny::column(
        width = 5,

        shiny::selectInput(
          ns("project"),
          "Project",
          choices = character()
        )
      ),

      shiny::column(
        width = 3,

        shiny::br(),

        shiny::actionButton(
          ns("refresh"),
          "Refresh AI Status"
        )
      )
    ),


    shiny::hr(),


    shiny::h3(
      "AI Integration Workflow"
    ),

    shiny::p(
      paste(
        "ML identifies and prioritizes patterns;",
        "the scientist specifies the model;",
        "nlmixr2 formally tests the relationships;",
        "and independent diagnostics qualify the result."
      )
    ),

    shiny::tableOutput(
      ns("stage_status")
    ),


    shiny::hr(),


    shiny::h3(
      "AI05 - Consensus"
    ),

    shiny::p(
      paste(
        "XGBoost and SHAP are treated as one tree-model",
        "evidence family. SGNN is the independent evidence family."
      )
    ),

    shiny::actionButton(
      ns("run_ai05"),
      "Run AI05 Consensus"
    ),

    shiny::br(),
    shiny::br(),

    shiny::tableOutput(
      ns("ai05_preview")
    ),


    shiny::hr(),


    shiny::h3(
      "AI06 - Scientist Model Specification"
    ),

    shiny::actionButton(
      ns("create_ai06"),
      "Create / Refresh Review Template"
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
        width = 3,

        shiny::checkboxInput(
          ns("include"),
          "Include in AI-informed model",
          FALSE
        )
      ),

      shiny::column(
        width = 3,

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
        width = 2,

        shiny::numericInput(
          ns("reference_value"),
          "Reference",
          value = NA_real_
        )
      ),

      shiny::column(
        width = 2,

        shiny::numericInput(
          ns("scale_value"),
          "Scale",
          value = NA_real_
        )
      )
    ),


    shiny::fluidRow(

      shiny::column(
        width = 3,

        shiny::numericInput(
          ns("threshold"),
          "Threshold",
          value = NA_real_
        )
      ),

      shiny::column(
        width = 3,

        shiny::textInput(
          ns("selected_level"),
          "Selected level",
          value = ""
        )
      ),

      shiny::column(
        width = 6,

        shiny::textAreaInput(
          ns("rationale"),
          "Scientist rationale",
          value = "",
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
      "Finalize AI06 Specification"
    ),

    shiny::br(),
    shiny::br(),

    shiny::tableOutput(
      ns("ai06_preview")
    ),


    shiny::hr(),


    shiny::h3(
      "AI07 - AI-Informed nlmixr2 Refit"
    ),

    shiny::numericInput(
      ns("ai07_vpc"),
      "Development VPC simulations",
      value = 20,
      min = 2,
      step = 1
    ),

    shiny::actionButton(
      ns("run_ai07"),
      "Run AI07 Refit"
    ),


    shiny::hr(),


    shiny::h3(
      "AI08 - Independent Qualification"
    ),

    shiny::fluidRow(

      shiny::column(
        width = 3,

        shiny::actionButton(
          ns("run_ai08_dev"),
          "Run Development NPDE (20)"
        )
      ),

      shiny::column(
        width = 3,

        shiny::actionButton(
          ns("run_ai08_formal"),
          "Run Formal NPDE (200)"
        )
      )
    ),

    shiny::br(),

    shiny::tableOutput(
      ns("ai08_summary")
    ),


    shiny::hr(),


    shiny::h3(
      "AI09 - Final Comparison"
    ),

    shiny::textOutput(
      ns("ai09_status")
    )
  )
}



ai_integration_server <- function(
    id,
    app_root) {

  shiny::moduleServer(
    id,
    function(
      input,
      output,
      session) {


      refresh_token <-
        shiny::reactiveVal(0L)


      ai06_state <-
        shiny::reactiveVal(NULL)


      ai06_info <-
        shiny::reactiveVal(NULL)


      projects <- .aiui_projects(
        app_root
      )


      shiny::updateSelectInput(
        session,
        "project",
        choices = projects,
        selected =
          if (
            "a_new_project" %in%
            projects
          ) {
            "a_new_project"
          } else if (
            length(projects)
          ) {
            projects[1]
          } else {
            character()
          }
      )


      project_name <- shiny::reactive({

        shiny::req(
          input$project
        )

        input$project
      })


      bump_refresh <- function() {

        refresh_token(
          refresh_token() + 1L
        )
      }


      output$stage_status <-
        shiny::renderTable({

          refresh_token()

          .aiui_stage_status(
            app_root,
            project_name()
          )

        },
        striped = TRUE,
        bordered = TRUE,
        spacing = "s"
        )


      # ------------------------------------------------------
      # AI05
      # ------------------------------------------------------

      shiny::observeEvent(
        input$run_ai05,
        {

          shiny::withProgress(
            message =
              "Running AI05 consensus...",
            value = 0.2,
            {

              source(
                file.path(
                  app_root,
                  "R",
                  "ai_stage05_consensus.R"
                ),
                local = .GlobalEnv
              )

              result <- .ai5_run(
                app_root =
                  app_root,
                project_name =
                  project_name()
              )

              shiny::incProgress(
                0.8
              )

              shiny::showNotification(
                paste(
                  "AI05:",
                  result$status
                ),
                type = "message"
              )
            }
          )

          bump_refresh()
        }
      )


      output$ai05_preview <-
        shiny::renderTable({

          refresh_token()

          x <- .aiui_latest_ai05(
            app_root,
            project_name()
          )

          shiny::req(
            !is.null(x),
            !is.null(x$table)
          )

          tab <- x$table

          wanted <- c(
            "TARGET",
            "SOURCE_COVARIATE",
            "XGB_RANK",
            "SHAP_RANK",
            "TREE_EVIDENCE",
            "SGNN_EVIDENCE_CLASS",
            "SGNN_STABILITY",
            "CONSENSUS_CLASS",
            "SHAP_RELATIONSHIP",
            "SHAP_THRESHOLD"
          )

          wanted <- intersect(
            wanted,
            names(tab)
          )

          tab[
            ,
            wanted,
            drop = FALSE
          ]

        },
        striped = TRUE,
        bordered = TRUE,
        spacing = "xs"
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

          return(
            invisible(NULL)
          )
        }


        tab <-
          if (
            !is.null(info$template)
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

          choices <- stats::setNames(
            seq_len(
              nrow(tab)
            ),
            labels
          )

          shiny::updateSelectInput(
            session,
            "candidate",
            choices = choices,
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

          source(
            file.path(
              app_root,
              "R",
              "ai_stage06_specification.R"
            ),
            local = .GlobalEnv
          )

          result <- .ai6_create_template(
            app_root =
              app_root,
            project_name =
              project_name()
          )

          shiny::showNotification(
            paste(
              "AI06:",
              result$status
            ),
            type = "message"
          )

          bump_refresh()
          load_ai06()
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

          shiny::req(
            is.finite(i),
            i >= 1L,
            i <= nrow(tab)
          )


          row <- tab[
            i,
            ,
            drop = FALSE
          ]


          include <-
            isTRUE(
              as.logical(
                row$INCLUDE[1]
              )
            )


          shiny::updateCheckboxInput(
            session,
            "include",
            value = include
          )


          selected_form <-
            if (
              "SELECTED_FORM" %in%
              names(row) &&
              !is.na(
                row$SELECTED_FORM[1]
              )
            ) {
              as.character(
                row$SELECTED_FORM[1]
              )
            } else {
              ""
            }


          shiny::updateSelectInput(
            session,
            "selected_form",
            selected = selected_form
          )


          value_or_na <- function(
              column) {

            if (
              !column %in%
              names(row)
            ) {
              return(
                NA_real_
              )
            }

            suppressWarnings(
              as.numeric(
                row[[column]][1]
              )
            )
          }


          shiny::updateNumericInput(
            session,
            "reference_value",
            value =
              value_or_na(
                "REFERENCE_VALUE"
              )
          )

          shiny::updateNumericInput(
            session,
            "scale_value",
            value =
              value_or_na(
                "SCALE_VALUE"
              )
          )

          shiny::updateNumericInput(
            session,
            "threshold",
            value =
              value_or_na(
                "SELECTED_THRESHOLD"
              )
          )


          level <-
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


          shiny::updateTextInput(
            session,
            "selected_level",
            value = level
          )


          rationale <-
            if (
              "SCIENTIST_RATIONALE" %in%
              names(row) &&
              !is.na(
                row$SCIENTIST_RATIONALE[1]
              )
            ) {
              as.character(
                row$SCIENTIST_RATIONALE[1]
              )
            } else {
              ""
            }


          shiny::updateTextAreaInput(
            session,
            "rationale",
            value = rationale
          )
        }
      )


      save_current_candidate <- function() {

        tab <- ai06_state()

        if (
          is.null(tab) ||
          !nrow(tab) ||
          is.null(input$candidate)
        ) {
          return(FALSE)
        }


        i <- suppressWarnings(
          as.integer(
            input$candidate
          )
        )


        if (
          !is.finite(i) ||
          i < 1L ||
          i > nrow(tab)
        ) {
          return(FALSE)
        }


        tab$INCLUDE[i] <-
          isTRUE(
            input$include
          )

        tab$SELECTED_FORM[i] <-
          as.character(
            input$selected_form
          )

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
          as.character(
            input$selected_level
          )

        tab$SCIENTIST_RATIONALE[i] <-
          as.character(
            input$rationale
          )


        ai06_state(
          tab
        )

        TRUE
      }


      shiny::observeEvent(
        input$save_candidate,
        {

          if (
            save_current_candidate()
          ) {

            shiny::showNotification(
              "Candidate decision saved in the current review session.",
              type = "message"
            )
          }
        }
      )


      output$ai06_preview <-
        shiny::renderTable({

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


          tab[
            ,
            wanted,
            drop = FALSE
          ]

        },
        striped = TRUE,
        bordered = TRUE,
        spacing = "xs"
        )


      shiny::observeEvent(
        input$finalize_ai06,
        {

          save_current_candidate()

          info <- ai06_info()
          tab <- ai06_state()

          shiny::req(
            !is.null(info),
            !is.null(tab),
            nrow(tab)
          )


          completed_path <- file.path(
            info$run_dir,
            "Tables",
            "ai06_scientist_review_completed.csv"
          )


          utils::write.csv(
            tab,
            completed_path,
            row.names = FALSE
          )


          source(
            file.path(
              app_root,
              "R",
              "ai_stage06_specification.R"
            ),
            local = .GlobalEnv
          )


          result <-
            tryCatch(

              .ai6_finalize_specification(
                review_csv =
                  completed_path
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

          } else {

            shiny::showNotification(
              result$status,
              type = "message"
            )

            bump_refresh()
            load_ai06()
          }
        }
      )


      # ------------------------------------------------------
      # AI07
      # ------------------------------------------------------

      shiny::observeEvent(
        input$run_ai07,
        {

          source(
            file.path(
              app_root,
              "R",
              "ai_stage07_nlme_refit.R"
            ),
            local = .GlobalEnv
          )


          shiny::withProgress(
            message =
              "Running AI07 nlmixr2 refit...",
            value = 0.1,
            {

              result <-
                tryCatch(

                  .ai7_run(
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

                  error = function(e) e
                )


              shiny::incProgress(
                0.9
              )
            }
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

          } else {

            shiny::showNotification(
              paste(
                "AI07:",
                result$status
              ),
              type = "message"
            )

            bump_refresh()
          }
        }
      )


      # ------------------------------------------------------
      # AI08
      # ------------------------------------------------------

      run_ai08 <- function(
          n_sim) {

        source(
          file.path(
            app_root,
            "R",
            "ai_stage08_qualification.R"
          ),
          local = .GlobalEnv
        )


        result <- tryCatch(

          .ai8_run(
            app_root =
              app_root,
            project_name =
              project_name(),
            n_sim =
              as.integer(
                n_sim
              ),
            seed =
              20260822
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

        } else {

          shiny::showNotification(
            paste(
              "AI08:",
              result$qualification_status
            ),
            type = "message"
          )

          bump_refresh()
        }
      }


      shiny::observeEvent(
        input$run_ai08_dev,
        {

          shiny::withProgress(
            message =
              "Running development AI08 NPDE...",
            value = 0.2,
            {

              run_ai08(
                20L
              )

              shiny::incProgress(
                0.8
              )
            }
          )
        }
      )


      shiny::observeEvent(
        input$run_ai08_formal,
        {

          shiny::withProgress(
            message =
              paste(
                "Running formal AI08 NPDE.",
                "The Shiny session will remain busy until completion..."
              ),
            value = 0.1,
            {

              run_ai08(
                200L
              )

              shiny::incProgress(
                0.9
              )
            }
          )
        }
      )


      output$ai08_summary <-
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
      # AI09
      # ------------------------------------------------------

      output$ai09_status <-
        shiny::renderText({

          refresh_token()

          x <- .aiui_final_results(
            app_root,
            project_name()
          )

          if (is.null(x)) {

            return(
              "AI09 final comparison has not been generated."
            )
          }

          paste(
            "AI09 available:",
            basename(
              x$run_dir
            )
          )
        })
    }
  )
}



ai_informed_results_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    shiny::fluidRow(

      shiny::column(
        width = 5,

        shiny::selectInput(
          ns("project"),
          "Project",
          choices = character()
        )
      ),

      shiny::column(
        width = 3,

        shiny::br(),

        shiny::actionButton(
          ns("refresh"),
          "Refresh Results"
        )
      )
    ),


    shiny::hr(),

    shiny::h2(
      "Final Integrated Model Comparison"
    ),

    shiny::p(
      paste(
        "Original Classical vs SCM-Informed vs AI-Informed.",
        "AI methods prioritize relationships; scientist review",
        "and nlmixr2 determine the formally tested model."
      )
    ),

    shiny::h3(
      "Three-Model Comparison"
    ),

    shiny::tableOutput(
      ns("models")
    ),


    shiny::h3(
      "Covariate Effect Comparison"
    ),

    shiny::tableOutput(
      ns("effects")
    ),


    shiny::h3(
      "Formal AI Qualification"
    ),

    shiny::tableOutput(
      ns("qualification")
    ),


    shiny::h3(
      "Final Decision"
    ),

    shiny::tableOutput(
      ns("decision")
    ),


    shiny::h3(
      "Novel AI-Discovered Relationship"
    ),

    shiny::tableOutput(
      ns("liver_drop")
    ),


    shiny::hr(),

    shiny::textOutput(
      ns("run_path")
    )
  )
}



ai_informed_results_server <- function(
    id,
    app_root) {

  shiny::moduleServer(
    id,
    function(
      input,
      output,
      session) {


      refresh_token <-
        shiny::reactiveVal(0L)


      projects <-
        .aiui_projects(
          app_root
        )


      shiny::updateSelectInput(
        session,
        "project",
        choices = projects,
        selected =
          if (
            "a_new_project" %in%
            projects
          ) {
            "a_new_project"
          } else if (
            length(projects)
          ) {
            projects[1]
          } else {
            character()
          }
      )


      shiny::observeEvent(
        input$refresh,
        {

          refresh_token(
            refresh_token() + 1L
          )
        }
      )


      result <- shiny::reactive({

        refresh_token()

        shiny::req(
          input$project
        )

        .aiui_final_results(
          app_root,
          input$project
        )
      })


      output$models <-
        shiny::renderTable({

          x <- result()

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


      output$effects <-
        shiny::renderTable({

          x <- result()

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


      output$qualification <-
        shiny::renderTable({

          x <- result()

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


      output$decision <-
        shiny::renderTable({

          x <- result()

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


      output$liver_drop <-
        shiny::renderTable({

          x <- result()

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


      output$run_path <-
        shiny::renderText({

          x <- result()

          if (is.null(x)) {

            return(
              "No completed AI09 result is available."
            )
          }

          paste(
            "AI09 source:",
            x$run_dir
          )
        })
    }
  )
}
