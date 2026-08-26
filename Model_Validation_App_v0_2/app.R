library(shiny)
library(yaml)
library(DT)

APP_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(APP_ROOT, "R", "project_config.R"))
source(file.path(APP_ROOT, "R", "stage_manager.R"))
source(file.path(APP_ROOT, "R", "report_bundle.R"))

scenario_cfg <- yaml::read_yaml(file.path(APP_ROOT, "config", "scenarios.yml"))
validation_examples <- scenario_cfg$examples
negative_control <- scenario_cfg$negative_control
example_choices <- stats::setNames(
  names(validation_examples),
  vapply(validation_examples, `[[`, character(1), "label")
)

scenario_table <- data.frame(
  Scenario = vapply(validation_examples, `[[`, character(1), "label"),
  Statistic = vapply(validation_examples, `[[`, character(1), "statistic"),
  `Final interpretation` = vapply(validation_examples, `[[`, character(1), "interpretation"),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
scenario_table <- rbind(
  scenario_table,
  data.frame(
    Scenario = negative_control$label,
    Statistic = negative_control$statistic,
    `Final interpretation` = negative_control$interpretation,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
)

compact_table_options <- list(
  scrollX = TRUE,
  scrollY = "260px",
  paging = FALSE,
  searching = FALSE,
  info = FALSE,
  ordering = FALSE
)

ui <- fluidPage(
  tags$head(
    tags$style(HTML("\n      .well { background-color: #f8f9fa; }\n      .small-note { color: #666; font-size: 12px; }\n      .section-card { border: 1px solid #ddd; border-radius: 6px; padding: 15px; margin-bottom: 15px; }\n      .status-pill { display: inline-block; padding: 3px 8px; border-radius: 10px; background: #eef3f7; font-size: 12px; }\n    "))
  ),

  titlePanel("PopPK Model Validation"),

  fluidRow(
    column(
      width = 4,
      textInput("project_name", "Project name", value = "oral_validation_project")
    ),
    column(
      width = 8,
      div(
        class = "section-card",
        strong("Current development scope: "),
        "dataset ingestion, inspection, project creation, smoke-test reporting, and review ZIP generation. nlmixr2 model fitting is added in later stages."
      )
    )
  ),

  tabsetPanel(
    id = "dataset_source_tab",

    tabPanel(
      "Upload Dataset",
      br(),
      fluidRow(
        column(
          width = 5,
          h4("Upload PopPK Dataset"),
          fileInput("dataset", "PopPK dataset (CSV)", accept = ".csv"),
          actionButton("inspect_upload", "1. Inspect Dataset", class = "btn-primary"),
          tags$p(class = "small-note", "Use this mode for user-supplied data. No synthetic truth or validation scenario is assumed.")
        ),
        column(
          width = 7,
          h4("Production workflow"),
          tags$pre("Upload CSV\n   ↓\n01 Inspect Dataset\n   ↓\n02 Data Checkout\n   ↓\n03 Model Setup\n   ↓\nnlmixr2 Model Validation")
        )
      )
    ),

    tabPanel(
      "Validation Examples",
      br(),
      fluidRow(
        column(
          width = 4,
          selectInput("example_id", "Built-in synthetic validation example", choices = example_choices),
          uiOutput("example_description"),
          actionButton("load_example", "Load Validation Example", class = "btn-primary"),
          tags$p(class = "small-note", "Built-in examples are frozen, read-only validation datasets. Their CSV files will be installed under examples/validation_cohorts/.")
        ),
        column(
          width = 8,
          h4("Validation suite"),
          DTOutput("scenario_summary")
        )
      )
    ),

    tabPanel(
      "Cohort Builder",
      br(),
      fluidRow(
        column(
          width = 4,
          selectInput("custom_route", "Route", choices = c("Oral", "IV"), selected = "Oral"),
          numericInput("custom_n", "Number of subjects", value = 100, min = 10, step = 10),
          numericInput("custom_iiv_cl", "IIV - CL (placeholder)", value = 0.30, min = 0, step = 0.05),
          numericInput("custom_iiv_vc", "IIV - Vc (placeholder)", value = 0.30, min = 0, step = 0.05),
          numericInput("custom_ruv", "RUV (placeholder)", value = 0.20, min = 0, step = 0.05)
        ),
        column(
          width = 4,
          h4("Optional stress features"),
          checkboxInput("custom_high_iiv", "Higher IIV", FALSE),
          checkboxInput("custom_linear_dep", "Correlated / dependent predictors", FALSE),
          checkboxInput("custom_rare_cat", "Low-frequency categorical covariates", FALSE),
          checkboxInput("custom_xor", "Nonlinear XOR interaction", FALSE),
          checkboxInput("custom_reduced_n", "Reduced sample size", FALSE)
        ),
        column(
          width = 4,
          h4("Builder status"),
          p("The UI is intentionally present now, but cohort generation is not yet wired."),
          p("Next we will connect these controls to the existing frozen synthetic-cohort / stress-scenario generator instead of inventing new simulation rules."),
          actionButton("save_custom_spec", "Save Cohort Specification")
        )
      ),
      verbatimTextOutput("custom_spec_status")
    )
  ),

  hr(),
  h3("01 - Inspect Dataset"),

  fluidRow(
    column(
      width = 7,
      h4("Dataset preview"),
      DTOutput("preview")
    ),
    column(
      width = 5,
      h4("Column mapping"),
      uiOutput("mapping_ui"),
      actionButton("save_project", "2. Save Project"),
      br(), br(),
      actionButton("run_smoke", "3. Run Stage 00 Smoke Test"),
      checkboxInput("include_raw", "Include raw dataset in ChatGPT ZIP", value = FALSE),
      tags$p(class = "small-note", "Leave raw data out unless governance permits external sharing."),
      uiOutput("download_ui")
    )
  ),

  br(),
  h4("Dataset inspection summary"),
  DTOutput("inspection_summary"),

  br(),
  tabsetPanel(
    tabPanel("Project", verbatimTextOutput("project_status")),
    tabPanel(
      "Stage 00 Summary",
      h4("Connectivity status"),
      verbatimTextOutput("stage_status"),
      h4("Small report"),
      uiOutput("stage_report")
    ),
    tabPanel("Details", DTOutput("stage_summary"), hr(), DTOutput("dictionary")),
    tabPanel("Run Log", verbatimTextOutput("run_log"))
  )
)

server <- function(input, output, session) {
  state <- reactiveValues(
    preview = NULL,
    full_data = NULL,
    columns = NULL,
    dataset_name = NULL,
    data_source = NULL,
    scenario = NULL,
    project_root = NULL,
    dataset_file = NULL,
    config_path = NULL,
    stage = NULL,
    bundle_path = NULL,
    log = ""
  )

  inspect_dataset <- function(path, display_name, source_type, scenario_id) {
    dat <- utils::read.csv(path, check.names = FALSE)
    state$full_data <- dat
    state$preview <- utils::head(dat, 100)
    state$columns <- names(dat)
    state$dataset_name <- display_name
    state$data_source <- source_type
    state$scenario <- scenario_id
    state$project_root <- NULL
    state$dataset_file <- NULL
    state$config_path <- NULL
    state$stage <- NULL
    state$bundle_path <- NULL
    state$log <- paste0("Dataset inspected successfully: ", display_name)
  }

  observeEvent(input$inspect_upload, {
    req(input$dataset)
    tryCatch({
      inspect_dataset(
        input$dataset$datapath,
        input$dataset$name,
        source_type = "upload",
        scenario_id = "user_upload"
      )
    }, error = function(e) {
      state$log <- paste0("Inspection failed: ", conditionMessage(e))
      showNotification(conditionMessage(e), type = "error")
    })
  })

  observeEvent(input$load_example, {
    req(input$example_id)
    tryCatch({
      candidates <- c(
        file.path(APP_ROOT, "examples", "validation_cohorts", input$example_id, "dataset.csv"),
        file.path(APP_ROOT, "examples", "validation_cohorts", input$example_id, "original_dataset.csv")
      )
      src <- candidates[file.exists(candidates)]
      if (!length(src)) {
        stop(
          "UI is ready, but the frozen CSV for '", input$example_id,
          "' has not yet been installed. Add it under examples/validation_cohorts/",
          input$example_id, "/dataset.csv."
        )
      }
      inspect_dataset(
        src[[1]],
        basename(src[[1]]),
        source_type = "built_in_example",
        scenario_id = input$example_id
      )
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "warning", duration = NULL)
      state$log <- conditionMessage(e)
    })
  })

  output$scenario_summary <- renderDT({
    datatable(
      scenario_table,
      rownames = FALSE,
      options = list(
        pageLength = 7,
        lengthChange = FALSE,
        searching = FALSE,
        ordering = FALSE,
        autoWidth = TRUE,
        scrollX = TRUE
      )
    )
  })

  output$example_description <- renderUI({
    req(input$example_id)
    x <- validation_examples[[input$example_id]]
    div(
      class = "section-card",
      tags$span(class = "status-pill", x$category),
      tags$p(strong("Subjects: "), x$n_subjects),
      tags$p(strong("Scenario statistic: "), x$statistic),
      tags$p(strong("Purpose: "), x$description),
      tags$p(strong("Final interpretation: "), x$interpretation),
      tags$p(strong("Synthetic truth: "), "Available")
    )
  })

  output$preview <- renderDT({
    req(state$preview)
    datatable(
      state$preview,
      rownames = FALSE,
      options = compact_table_options,
      class = "compact stripe hover"
    )
  })

  output$mapping_ui <- renderUI({
    req(state$columns)
    cols <- state$columns
    guess <- function(candidates, fallback = "") {
      upper_cols <- toupper(cols)
      upper_candidates <- toupper(candidates)
      idx <- match(upper_candidates, upper_cols, nomatch = 0)
      idx <- idx[idx > 0]
      if (length(idx)) cols[[idx[[1]]]] else fallback
    }
    tagList(
      selectInput("id_column", "Subject ID", choices = cols,
                  selected = guess(c("ID", "USUBJID", "SUBJID"), cols[[1]])),
      selectInput("time_column", "Time", choices = cols,
                  selected = guess(c("TIME", "TAD", "NTIME"), cols[[1]])),
      selectInput("dv_column", "Observation / DV", choices = cols,
                  selected = guess(c("DV", "CONC", "CP", "Y"), cols[[1]])),
      selectInput("amt_column", "Dose / AMT (optional)", choices = c("Not mapped" = "", cols),
                  selected = guess(c("AMT", "DOSE"), "")),
      selectInput("evid_column", "Event indicator / EVID (optional)", choices = c("Not mapped" = "", cols),
                  selected = guess(c("EVID"), ""))
    )
  })

  inspection_summary_reactive <- reactive({
    req(state$full_data, input$id_column, input$time_column, input$dv_column)
    dat <- state$full_data

    safe_range <- function(x) {
      x <- suppressWarnings(as.numeric(x))
      if (all(is.na(x))) return("NA")
      paste0(signif(min(x, na.rm = TRUE), 5), " to ", signif(max(x, na.rm = TRUE), 5))
    }

    id <- dat[[input$id_column]]
    tm <- dat[[input$time_column]]
    dv <- dat[[input$dv_column]]

    data.frame(
      Metric = c(
        "Dataset source",
        "Dataset",
        "Total records",
        "Columns",
        "Subjects",
        "Missing ID",
        "Missing TIME",
        "Missing DV",
        "TIME range",
        "DV range",
        "AMT mapped",
        "EVID mapped"
      ),
      Result = c(
        state$data_source,
        state$dataset_name,
        nrow(dat),
        ncol(dat),
        length(unique(id[!is.na(id)])),
        sum(is.na(id)),
        sum(is.na(tm)),
        sum(is.na(dv)),
        safe_range(tm),
        safe_range(dv),
        ifelse(nzchar(input$amt_column %||% ""), "Yes", "No"),
        ifelse(nzchar(input$evid_column %||% ""), "Yes", "No")
      ),
      Assessment = c(
        "Info", "Info", "Info", "Info", "Info",
        ifelse(sum(is.na(id)) == 0, "OK", "Review"),
        ifelse(sum(is.na(tm)) == 0, "OK", "Review"),
        ifelse(sum(is.na(dv)) == 0, "OK", "Review"),
        "Info", "Info",
        ifelse(nzchar(input$amt_column %||% ""), "Mapped", "Not mapped"),
        ifelse(nzchar(input$evid_column %||% ""), "Mapped", "Not mapped")
      ),
      stringsAsFactors = FALSE
    )
  })

  output$inspection_summary <- renderDT({
    req(state$full_data)
    datatable(
      inspection_summary_reactive(),
      rownames = FALSE,
      options = list(
        paging = FALSE,
        searching = FALSE,
        ordering = FALSE,
        info = FALSE,
        autoWidth = TRUE
      ),
      class = "compact stripe hover"
    )
  })

  observeEvent(input$save_project, {
    req(state$full_data, input$id_column, input$time_column, input$dv_column)
    tryCatch({
      project_root <- create_project_dirs(APP_ROOT, input$project_name)

      if (identical(state$data_source, "upload")) {
        req(input$dataset)
        dataset_file <- save_uploaded_dataset(input$dataset, project_root)
      } else if (identical(state$data_source, "built_in_example")) {
        dataset_file <- copy_example_dataset(APP_ROOT, state$scenario, project_root)
      } else {
        stop("Current project save supports uploaded data and installed built-in examples.")
      }

      cfg <- build_project_config(
        project_root = project_root,
        dataset_file = dataset_file,
        scenario = state$scenario %||% "user_upload",
        id_column = input$id_column,
        time_column = input$time_column,
        dv_column = input$dv_column,
        amt_column = input$amt_column %||% "",
        evid_column = input$evid_column %||% "",
        data_source = state$data_source %||% "upload"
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
        paste0("Dataset source: ", state$data_source),
        paste0("Scenario: ", state$scenario),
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
      paste0("Dataset source: ", state$data_source),
      paste0("Scenario: ", state$scenario),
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
      "This confirms data ingestion, mapping, project creation, result writing, report generation, and ZIP generation.",
      "No nlmixr2 model has been fit yet.",
      sep = "\n"
    )
  })

  output$stage_report <- renderUI({
    req(state$stage)
    tags$pre(style = "white-space: pre-wrap;", state$stage$report)
  })

  output$stage_summary <- renderDT({
    req(state$stage)
    datatable(state$stage$summary, rownames = FALSE,
              options = list(paging = FALSE, searching = FALSE, info = FALSE))
  })

  output$dictionary <- renderDT({
    req(state$stage)
    datatable(state$stage$dictionary, rownames = FALSE,
              options = list(scrollX = TRUE, scrollY = "320px", paging = FALSE))
  })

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

  observeEvent(input$save_custom_spec, {
    spec_dir <- file.path(APP_ROOT, "custom_cohort_specs")
    dir.create(spec_dir, recursive = TRUE, showWarnings = FALSE)
    spec <- list(
      project_name = input$project_name,
      created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
      route = input$custom_route,
      n_subjects = input$custom_n,
      iiv = list(CL = input$custom_iiv_cl, Vc = input$custom_iiv_vc),
      ruv = input$custom_ruv,
      stress_features = list(
        high_iiv = isTRUE(input$custom_high_iiv),
        linear_dependence = isTRUE(input$custom_linear_dep),
        low_frequency_categorical = isTRUE(input$custom_rare_cat),
        nonlinear_xor = isTRUE(input$custom_xor),
        reduced_n = isTRUE(input$custom_reduced_n)
      ),
      generator_status = "NOT_YET_CONNECTED"
    )
    path <- file.path(spec_dir, paste0(slugify_project_name(input$project_name), "_cohort_spec.yml"))
    yaml::write_yaml(spec, path)
    showNotification("Cohort specification saved. Generator is not connected yet.", type = "message")
  })

  output$custom_spec_status <- renderText({
    "Cohort Builder controls are available for UI development. Generation will be connected to the existing validated cohort/stress-scenario code in the next phase."
  })
}

shinyApp(ui, server)
