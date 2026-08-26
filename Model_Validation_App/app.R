library(shiny)
library(yaml)

APP_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(APP_ROOT, "R", "project_config.R"))
source(file.path(APP_ROOT, "R", "stage_manager.R"))
source(file.path(APP_ROOT, "R", "report_bundle.R"))

scenario_cfg <- yaml::read_yaml(file.path(APP_ROOT, "config", "scenarios.yml"))
scenario_choices <- stats::setNames(names(scenario_cfg), vapply(scenario_cfg, `[[`, character(1), "label"))

ui <- fluidPage(
  titlePanel("PopPK Model Validation - Smoke Test"),
  sidebarLayout(
    sidebarPanel(
      textInput("project_name", "Project name", value = "oral_validation_smoke_test"),
      selectInput("scenario", "Validation scenario", choices = scenario_choices),
      helpText("Start with the reference oral model. The other scenarios are already represented for later validation testing."),
      fileInput("dataset", "PopPK dataset (CSV)", accept = ".csv"),
      actionButton("inspect", "1. Inspect dataset"),
      hr(),
      uiOutput("mapping_ui"),
      actionButton("save_project", "2. Save project"),
      hr(),
      actionButton("run_smoke", "3. Run Stage 00 smoke test"),
      checkboxInput(
        "include_raw",
        "Include raw dataset in ChatGPT ZIP",
        value = FALSE
      ),
      helpText("Leave this off for real clinical data unless data governance explicitly permits external sharing."),
      uiOutput("download_ui")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Dataset Preview", tableOutput("preview")),
        tabPanel("Project", verbatimTextOutput("project_status")),
        tabPanel(
          "Stage 00 Summary",
          h4("Connectivity status"),
          verbatimTextOutput("stage_status"),
          h4("Small report"),
          uiOutput("stage_report")
        ),
        tabPanel("Details", tableOutput("stage_summary"), hr(), tableOutput("dictionary")),
        tabPanel("Run Log", verbatimTextOutput("run_log"))
      )
    )
  )
)

server <- function(input, output, session) {
  state <- reactiveValues(
    preview = NULL,
    columns = NULL,
    project_root = NULL,
    dataset_file = NULL,
    config_path = NULL,
    stage = NULL,
    bundle_path = NULL,
    log = ""
  )

  observeEvent(input$inspect, {
    req(input$dataset)
    tryCatch({
      dat <- utils::read.csv(input$dataset$datapath, nrows = 30, check.names = FALSE)
      state$preview <- dat
      state$columns <- names(dat)
      state$log <- paste0("Dataset inspected successfully: ", input$dataset$name)
    }, error = function(e) {
      state$log <- paste0("Inspection failed: ", conditionMessage(e))
      showNotification(conditionMessage(e), type = "error")
    })
  })

  output$preview <- renderTable({
    req(state$preview)
    state$preview
  }, striped = TRUE, bordered = TRUE)

  output$mapping_ui <- renderUI({
    req(state$columns)
    cols <- state$columns
    guess <- function(candidates, fallback = "") {
      hit <- candidates[candidates %in% cols]
      if (length(hit)) hit[[1]] else fallback
    }
    tagList(
      selectInput("id_column", "Subject ID", choices = cols,
                  selected = guess(c("ID", "USUBJID", "SUBJID"), cols[[1]])),
      selectInput("time_column", "Time", choices = cols,
                  selected = guess(c("TIME", "TAD", "NTIME"), cols[[1]])),
      selectInput("dv_column", "Observation / DV", choices = cols,
                  selected = guess(c("DV", "CONC", "Y"), cols[[1]])),
      selectInput("amt_column", "Dose / AMT (optional)", choices = c("Not mapped" = "", cols),
                  selected = guess(c("AMT", "DOSE"), "")),
      selectInput("evid_column", "Event indicator / EVID (optional)", choices = c("Not mapped" = "", cols),
                  selected = guess(c("EVID"), ""))
    )
  })

  observeEvent(input$save_project, {
    req(input$dataset, input$id_column, input$time_column, input$dv_column)
    tryCatch({
      project_root <- create_project_dirs(APP_ROOT, input$project_name)
      dataset_file <- save_uploaded_dataset(input$dataset, project_root)
      cfg <- build_project_config(
        project_root = project_root,
        dataset_file = dataset_file,
        scenario = input$scenario,
        id_column = input$id_column,
        time_column = input$time_column,
        dv_column = input$dv_column,
        amt_column = input$amt_column %||% "",
        evid_column = input$evid_column %||% ""
      )
      config_path <- write_project_config(cfg, project_root)

      state$project_root <- project_root
      state$dataset_file <- dataset_file
      state$config_path <- config_path
      state$stage <- NULL
      state$bundle_path <- NULL
      state$log <- paste(
        "Project saved successfully.",
        paste0("Project root: ", project_root),
        paste0("Config: ", config_path),
        sep = "\n"
      )
    }, error = function(e) {
      state$log <- paste0("Project save failed: ", conditionMessage(e))
      showNotification(conditionMessage(e), type = "error")
    })
  })

  output$project_status <- renderText({
    if (is.null(state$config_path)) return("No project saved yet.")
    paste(
      paste0("Project root: ", state$project_root),
      paste0("Scenario: ", input$scenario),
      paste0("Config: ", state$config_path),
      sep = "\n"
    )
  })

  observeEvent(input$run_smoke, {
    req(state$config_path)
    tryCatch({
      state$log <- paste(state$log, "Running Stage 00 smoke test...", sep = "\n")
      state$stage <- run_smoke_stage(state$project_root, state$config_path)
      state$bundle_path <- make_stage_review_bundle(
        state$project_root,
        stage_id = "00_Smoke_Test",
        include_raw_data = isTRUE(input$include_raw)
      )
      state$log <- paste(
        state$log,
        "Stage 00 completed.",
        paste0("Review ZIP: ", state$bundle_path),
        sep = "\n"
      )
      showNotification("Stage 00 smoke test completed.", type = "message")
    }, error = function(e) {
      state$log <- paste(state$log, paste0("Stage 00 failed: ", conditionMessage(e)), sep = "\n")
      showNotification(conditionMessage(e), type = "error")
    })
  })

  output$stage_status <- renderText({
    if (is.null(state$stage)) return("Not run yet.")
    paste(
      "STATUS: COMPLETE",
      "This confirms file upload, mapping, project creation, result writing, report generation, and ZIP generation.",
      "No nlmixr2 model has been fit yet.",
      sep = "\n"
    )
  })

  output$stage_report <- renderUI({
    req(state$stage)
    tags$pre(style = "white-space: pre-wrap;", state$stage$report)
  })

  output$stage_summary <- renderTable({
    req(state$stage)
    state$stage$summary
  }, striped = TRUE, bordered = TRUE)

  output$dictionary <- renderTable({
    req(state$stage)
    head(state$stage$dictionary, 50)
  }, striped = TRUE, bordered = TRUE)

  output$run_log <- renderText(state$log)

  output$download_ui <- renderUI({
    req(state$bundle_path)
    downloadButton("download_bundle", "Download ChatGPT Review ZIP")
  })

  output$download_bundle <- downloadHandler(
    filename = function() {
      paste0(slugify_project_name(input$project_name), "_Stage_00_ChatGPT_Review.zip")
    },
    content = function(file) {
      req(state$bundle_path)
      file.copy(state$bundle_path, file, overwrite = TRUE)
    }
  )
}

shinyApp(ui, server)
