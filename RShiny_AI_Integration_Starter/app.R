library(shiny)
library(yaml)
library(processx)

APP_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(APP_ROOT, "R", "project_config.R"))
source(file.path(APP_ROOT, "R", "pipeline_launcher.R"))
source(file.path(APP_ROOT, "R", "result_helpers.R"))

ui <- fluidPage(
  titlePanel("AI-Assisted PopPK - AI Integration Arm"),
  sidebarLayout(
    sidebarPanel(
      textInput("project_name", "Project name", value = "demo_project"),
      fileInput("subject_file", "Subject-level AI dataset (CSV)", accept = ".csv"),
      actionButton("inspect", "1. Inspect dataset"),
      hr(),
      uiOutput("mapping_ui"),
      tags$div(
        style = "padding: 10px; border: 1px solid #cccccc; border-radius: 6px; margin-bottom: 12px;",
        tags$strong("SGNN V3.0.1"),
        tags$p(
          "Integrated stochastic-gate neural-network covariate screening.",
          style = "margin-top: 6px; margin-bottom: 8px;"
        ),
        selectInput(
          "sgnn_run_mode",
          "SGNN execution mode",
          choices = c(
            "Full analysis - scientific workflow" = "full",
            "Smoke/test - software testing only" = "smoke"
          ),
          selected = "full"
        ),
        selectInput(
          "sgnn_device",
          "SGNN device",
          choices = c("CPU" = "cpu"),
          selected = "cpu"
        ),
        numericInput(
          "sgnn_min_cell_count",
          "Minimum subjects per interaction cell",
          value = 2,
          min = 1,
          step = 1
        ),
        textInput(
          "sgnn_python",
          "SGNN Python interpreter",
          value = "/opt/python/3.12/bin/python"
        )
      ),
      actionButton("save_project", "2. Save project configuration"),
      hr(),
      checkboxGroupInput(
        "stages", "AI stages",
        choices = c(
          "XGBoost" = "xgboost",
          "SHAP" = "shap",
          "SGNN V3.0.1" = "sgnn",
          "Consensus" = "consensus"
        ),
        selected = c("xgboost", "shap", "sgnn", "consensus")
      ),
      actionButton("run_pipeline", "3. Run selected AI stages"),
      actionButton("stop_pipeline", "Stop job")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Dataset", tableOutput("preview")),
        tabPanel("Project", verbatimTextOutput("project_status")),
        tabPanel("Run log", verbatimTextOutput("run_log")),
        tabPanel("Consensus", tableOutput("consensus_table")),
        tabPanel("Stage 06 handoff", tableOutput("stage06_table"))
      )
    )
  )
)

server <- function(input, output, session) {
  state <- reactiveValues(
    columns = NULL,
    preview = NULL,
    project_root = NULL,
    subject_file = NULL,
    config_path = NULL,
    proc = NULL,
    log = ""
  )

  observeEvent(input$inspect, {
    req(input$subject_file)
    dat <- utils::read.csv(input$subject_file$datapath, nrows = 20, check.names = FALSE)
    state$preview <- dat
    state$columns <- names(dat)
  })

  output$preview <- renderTable({
    req(state$preview)
    state$preview
  }, striped = TRUE, bordered = TRUE)

  output$mapping_ui <- renderUI({
    req(state$columns)
    cols <- state$columns
    tagList(
      selectInput("id_column", "ID column", choices = cols, selected = if ("ID" %in% cols) "ID" else cols[1]),
      selectizeInput("targets", "ETA target columns", choices = cols, multiple = TRUE,
                     selected = cols[grepl("^ETA", cols, ignore.case = TRUE)]),
      selectizeInput("continuous", "Continuous covariates", choices = cols, multiple = TRUE),
      selectizeInput("categorical", "Categorical covariates", choices = cols, multiple = TRUE)
    )
  })

  observeEvent(input$save_project, {
    req(input$subject_file, input$id_column, input$targets)
    project_root <- create_project_dirs(APP_ROOT, input$project_name)
    subject_file <- save_uploaded_subject_file(input$subject_file, project_root)
    cfg <- build_project_config(
      project_root = project_root,
      subject_file = subject_file,
      id_column = input$id_column,
      targets = input$targets,
      continuous = input$continuous %||% character(),
      categorical = input$categorical %||% character(),
      sgnn_run_mode = input$sgnn_run_mode,
      sgnn_device = input$sgnn_device,
      sgnn_python = input$sgnn_python,
      sgnn_min_cell_count = input$sgnn_min_cell_count
    )
    state$project_root <- project_root
    state$subject_file <- subject_file
    state$config_path <- write_project_config(cfg, project_root)
    state$log <- paste0("Saved project configuration: ", state$config_path)
  })

  `%||%` <- function(x, y) if (is.null(x)) y else x

  output$project_status <- renderText({
    if (is.null(state$config_path)) return("No project configuration saved yet.")
    paste(
      "Project root:", state$project_root,
      "Config:", state$config_path,
      sep = "\n"
    )
  })

  observeEvent(input$run_pipeline, {
    req(state$config_path)
    if (!is.null(state$proc) && state$proc$is_alive()) {
      showNotification("A pipeline job is already running.", type = "warning")
      return()
    }
    req(length(input$stages) > 0)
    state$log <- "Starting AI pipeline..."
    state$proc <- new_pipeline_process(APP_ROOT, state$config_path, input$stages)
  })

  observeEvent(input$stop_pipeline, {
    if (!is.null(state$proc) && state$proc$is_alive()) {
      state$proc$kill()
      state$log <- paste(state$log, "Pipeline stopped by user.", sep = "\n")
    }
  })

  observe({
    invalidateLater(1000, session)
    proc <- state$proc
    if (is.null(proc)) return()
    lines <- proc$read_output_lines()
    if (length(lines)) state$log <- paste(c(state$log, lines), collapse = "\n")
    if (!proc$is_alive()) {
      err <- proc$read_error_lines()
      if (length(err)) state$log <- paste(c(state$log, err), collapse = "\n")
    }
  })

  output$run_log <- renderText(state$log)

  output$consensus_table <- renderTable({
    req(state$project_root)
    read_result_csv(state$project_root, file.path("05_Consensus", "Tables", "revised_consensus_covariate_ranking.csv"))
  }, striped = TRUE, bordered = TRUE)

  output$stage06_table <- renderTable({
    req(state$project_root)
    read_result_csv(state$project_root, file.path("05_Consensus", "Tables", "stage_06_candidate_covariates.csv"))
  }, striped = TRUE, bordered = TRUE)
}

shinyApp(ui, server)
