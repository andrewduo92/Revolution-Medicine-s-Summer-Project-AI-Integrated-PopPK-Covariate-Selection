library(shiny)
library(yaml)
library(DT)

APP_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(APP_ROOT, "R", "project_config.R"))
source(file.path(APP_ROOT, "R", "stage_manager.R"))
source(file.path(APP_ROOT, "R", "report_bundle.R"))

# v0.3 can either own the validation library or reuse the existing v0.2 library.
local_library <- file.path(APP_ROOT, "examples")
sibling_v02_library <- file.path(dirname(APP_ROOT), "Model_Validation_App_v0_2", "examples")
DATA_LIBRARY_ROOT <- if (dir.exists(file.path(local_library, "poppk_validation_scenarios"))) {
  local_library
} else if (dir.exists(file.path(sibling_v02_library, "poppk_validation_scenarios"))) {
  normalizePath(sibling_v02_library, winslash = "/", mustWork = TRUE)
} else {
  local_library
}

scenario_cfg <- yaml::read_yaml(file.path(APP_ROOT, "config", "scenarios.yml"))
validation_examples <- scenario_cfg$examples
negative_control <- scenario_cfg$negative_control
example_choices <- stats::setNames(
  names(validation_examples),
  vapply(validation_examples, `[[`, character(1), "label")
)

`%in_or_false%` <- function(x, table) {
  if (is.null(x) || !nzchar(x)) FALSE else x %in% table
}

scenario_poppk_path <- function(id) {
  file.path(DATA_LIBRARY_ROOT, "poppk_validation_scenarios", id, "poppk_dataset.csv")
}

scenario_truth_path <- function(id) {
  file.path(DATA_LIBRARY_ROOT, "poppk_validation_scenarios", id, "subject_truth.csv")
}

scenario_ai_path <- function(id) {
  file.path(DATA_LIBRARY_ROOT, "validation_cohorts", id, "dataset.csv")
}

scenario_availability <- function(id) {
  c(
    poppk = file.exists(scenario_poppk_path(id)),
    truth = file.exists(scenario_truth_path(id)),
    ai = file.exists(scenario_ai_path(id))
  )
}

scenario_table <- do.call(
  rbind,
  lapply(names(validation_examples), function(id) {
    x <- validation_examples[[id]]
    av <- scenario_availability(id)
    data.frame(
      Scenario = x$label,
      Subjects = x$n_subjects,
      Records = x$n_records,
      `PopPK data` = ifelse(av[["poppk"]], "Available", "Missing"),
      `Oracle AI data` = ifelse(av[["ai"]], "Available", "Missing"),
      `Final interpretation` = x$interpretation,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
)

core_columns <- c("ID", "TIME", "DV", "AMT", "EVID", "CMT", "MDV")

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background: #fbfcfd; }
      .container-fluid { max-width: 1500px; }
      .section-card { background: white; border: 1px solid #dfe5ea; border-radius: 8px; padding: 16px; margin-bottom: 16px; }
      .subtle { color: #69757f; font-size: 12px; }
      .metric-title { font-size: 12px; color: #69757f; text-transform: uppercase; letter-spacing: .03em; }
      .metric-value { font-size: 24px; font-weight: 600; }
      .stepbar { display:flex; gap:6px; flex-wrap:wrap; margin: 12px 0 18px 0; }
      .step { border-radius: 14px; padding: 5px 10px; background:#edf1f4; color:#65717b; font-size:12px; }
      .step.active { background:#243447; color:white; font-weight:600; }
      .status-ok { color:#1f6f43; font-weight:600; }
      .status-review { color:#9a6700; font-weight:600; }
      .scenario-box { background:#f8fafb; border-left:4px solid #66788a; padding:12px 14px; margin-top:10px; }
      .btn-primary { background-color:#243447; border-color:#243447; }
      .nav-tabs>li.active>a, .nav-tabs>li.active>a:focus { font-weight:600; }
      table.dataTable tbody td { vertical-align: top; }
    "))
  ),

  fluidRow(
    column(8, h2("PopPK Model Validation"), p(class="subtle", "R Shiny validation workflow — nlmixr2 engine first")),
    column(4, br(), textInput("project_name", "Project name", value = "oral_validation_project"))
  ),

  div(
    class = "stepbar",
    span(class="step active", "01 Inspect Dataset"),
    span(class="step", "02 Data Checkout"),
    span(class="step", "03 Model Setup"),
    span(class="step", "04 Base Model"),
    span(class="step", "05 IIV / RUV"),
    span(class="step", "06 Parameters"),
    span(class="step", "07 GOF"),
    span(class="step", "08 ETA / Shrinkage"),
    span(class="step", "09 VPC"),
    span(class="step", "10 Bootstrap"),
    span(class="step", "11 SCM"),
    span(class="step", "12 Qualification")
  ),

  div(
    class = "section-card",
    h4("Choose dataset source"),
    tabsetPanel(
      id = "source_tab",
      tabPanel(
        "Upload PopPK CSV",
        br(),
        fluidRow(
          column(
            5,
            fileInput("dataset", "Longitudinal PopPK dataset", accept = ".csv"),
            actionButton("inspect_upload", "Inspect uploaded dataset", class = "btn-primary"),
            p(class="subtle", "For user data, no synthetic truth or expected answer is assumed.")
          ),
          column(
            7,
            h5("Expected model-data structure"),
            tags$code("ID, TIME, DV, AMT, EVID, CMT, MDV + covariates"),
            p(class="subtle", "Column mapping is confirmed after loading; uploaded data do not need to use these exact names.")
          )
        )
      ),
      tabPanel(
        "Built-In Validation Scenarios",
        br(),
        fluidRow(
          column(
            4,
            selectInput("example_id", "Scenario", choices = example_choices),
            uiOutput("scenario_card"),
            actionButton("load_scenario", "Load PopPK scenario", class = "btn-primary")
          ),
          column(
            8,
            DTOutput("scenario_table"),
            p(class="subtle", "Each scenario links a longitudinal PopPK dataset to its frozen oracle ETA/covariate dataset. The Model Validation arm loads the longitudinal file.")
          )
        )
      ),
      tabPanel(
        "Create Custom Cohort",
        br(),
        fluidRow(
          column(
            4,
            selectInput("custom_route", "Route", c("Oral", "IV"), "Oral"),
            numericInput("custom_n", "Subjects", 100, min=10, step=10),
            numericInput("custom_iiv_cl", "IIV CL", 0.20, min=0, step=0.05),
            numericInput("custom_iiv_vc", "IIV Vc", 0.20, min=0, step=0.05),
            numericInput("custom_ruv", "Proportional RUV", 0.15, min=0, step=0.05)
          ),
          column(
            4,
            h5("Optional stress features"),
            checkboxInput("custom_high_iiv", "High IIV", FALSE),
            checkboxInput("custom_linear_dep", "Dependent predictors", FALSE),
            checkboxInput("custom_rare_cat", "Low-frequency categorical effects", FALSE),
            checkboxInput("custom_xor", "Nonlinear XOR", FALSE),
            checkboxInput("custom_reduced_n", "Reduced N", FALSE)
          ),
          column(
            4,
            h5("Status"),
            p("This panel is preserved for the custom cohort builder."),
            p(class="subtle", "Generation is intentionally not connected in v0.3; we will connect it to the validated simulation lineage after the inspection UI is approved."),
            actionButton("save_custom_spec", "Save specification")
          )
        ),
        verbatimTextOutput("custom_spec_status")
      )
    )
  ),

  uiOutput("inspect_ui")
)

server <- function(input, output, session) {
  state <- reactiveValues(
    data = NULL,
    dataset_name = NULL,
    source_type = NULL,
    scenario_id = NULL,
    source_path = NULL,
    project_root = NULL,
    dataset_file = NULL,
    config_path = NULL,
    stage = NULL,
    bundle_path = NULL,
    log = ""
  )

  guess_col <- function(cols, candidates, fallback = "") {
    idx <- match(toupper(candidates), toupper(cols), nomatch = 0)
    idx <- idx[idx > 0]
    if (length(idx)) cols[[idx[[1]]]] else fallback
  }

  load_data <- function(path, display_name, source_type, scenario_id) {
    dat <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
    state$data <- dat
    state$dataset_name <- display_name
    state$source_type <- source_type
    state$scenario_id <- scenario_id
    state$source_path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    state$project_root <- NULL
    state$dataset_file <- NULL
    state$config_path <- NULL
    state$stage <- NULL
    state$bundle_path <- NULL
    state$log <- paste0("Loaded: ", display_name)
  }

  observeEvent(input$inspect_upload, {
    req(input$dataset)
    tryCatch({
      load_data(input$dataset$datapath, input$dataset$name, "upload", "user_upload")
    }, error=function(e) showNotification(conditionMessage(e), type="error"))
  })

  observeEvent(input$load_scenario, {
    req(input$example_id)
    path <- scenario_poppk_path(input$example_id)
    if (!file.exists(path)) {
      showNotification(
        paste0("PopPK scenario file not found: ", path),
        type="error", duration=NULL
      )
      return()
    }
    load_data(path, paste0(validation_examples[[input$example_id]]$label, " — poppk_dataset.csv"), "built_in_poppk_scenario", input$example_id)
  })

  output$scenario_table <- renderDT({
    datatable(
      scenario_table,
      rownames = FALSE,
      options = list(
        pageLength = 6,
        lengthChange = FALSE,
        searching = FALSE,
        ordering = FALSE,
        info = FALSE,
        scrollX = TRUE
      ),
      class = "compact stripe hover"
    )
  })

  output$scenario_card <- renderUI({
    req(input$example_id)
    x <- validation_examples[[input$example_id]]
    av <- scenario_availability(input$example_id)
    div(
      class="scenario-box",
      tags$div(tags$b(x$category)),
      tags$div(paste0(x$n_subjects, " subjects · ", x$n_records, " records")),
      tags$p(class="subtle", x$description),
      tags$p(tags$b("Interpretation: "), x$interpretation),
      tags$p(tags$b("PopPK longitudinal: "), ifelse(av[["poppk"]], "Available", "Missing")),
      tags$p(tags$b("Subject truth: "), ifelse(av[["truth"]], "Available", "Missing")),
      tags$p(tags$b("Oracle AI dataset: "), ifelse(av[["ai"]], "Available", "Missing"))
    )
  })

  output$inspect_ui <- renderUI({
    req(state$data)
    tagList(
      div(
        class="section-card",
        fluidRow(
          column(8, h3("01 — Inspect Dataset"), p(class="subtle", paste0(state$dataset_name, " · source: ", state$source_type))),
          column(4, br(), uiOutput("quick_metrics"))
        ),
        fluidRow(
          column(
            7,
            h4("Dataset preview"),
            DTOutput("preview"),
            p(class="subtle", "Compact preview only. Scroll vertically and horizontally to inspect the data; the full file is retained for analysis.")
          ),
          column(
            5,
            h4("Column mapping"),
            uiOutput("mapping_ui"),
            actionButton("save_project", "Save project", class="btn-primary")
          )
        )
      ),
      div(
        class="section-card",
        h4("Dataset inspection summary"),
        DTOutput("inspection_summary"),
        br(),
        tabsetPanel(
          tabPanel("Column details", DTOutput("column_details")),
          tabPanel("Scenario / provenance", uiOutput("provenance_ui")),
          tabPanel(
            "Developer smoke test",
            p(class="subtle", "Stage 00 remains available as a developer connectivity check; it is not part of the scientific validation workflow."),
            actionButton("run_smoke", "Run Stage 00 smoke test"),
            checkboxInput("include_raw", "Include raw dataset in ChatGPT ZIP", FALSE),
            uiOutput("download_ui"),
            verbatimTextOutput("stage_status"),
            uiOutput("stage_report")
          ),
          tabPanel("Run log", verbatimTextOutput("run_log"))
        )
      ),
      div(
        class="section-card",
        fluidRow(
          column(8, tags$b("Next stage: 02 — Data Checkout"), p(class="subtle", "We will wire formal structural checks and stage-level reporting here after you approve this layout.")),
          column(4, actionButton("continue_checkout", "Continue to Data Checkout (next build)", disabled="disabled"))
        )
      )
    )
  })

  output$quick_metrics <- renderUI({
    req(state$data)
    dat <- state$data
    id_col <- guess_col(names(dat), c("ID", "USUBJID", "SUBJID"), "")
    n_subj <- if (nzchar(id_col)) length(unique(dat[[id_col]][!is.na(dat[[id_col]])])) else NA
    fluidRow(
      column(4, div(class="metric-title", "Subjects"), div(class="metric-value", n_subj)),
      column(4, div(class="metric-title", "Records"), div(class="metric-value", nrow(dat))),
      column(4, div(class="metric-title", "Columns"), div(class="metric-value", ncol(dat)))
    )
  })

  output$preview <- renderDT({
    req(state$data)
    datatable(
      head(state$data, 120),
      rownames = FALSE,
      options = list(
        scrollX = TRUE,
        scrollY = "255px",
        paging = FALSE,
        searching = FALSE,
        ordering = FALSE,
        info = FALSE
      ),
      class="compact stripe hover"
    )
  })

  output$mapping_ui <- renderUI({
    req(state$data)
    cols <- names(state$data)
    tagList(
      selectInput("id_column", "Subject ID", cols, selected=guess_col(cols, c("ID", "USUBJID", "SUBJID"), cols[[1]])),
      selectInput("time_column", "Time", cols, selected=guess_col(cols, c("TIME", "TAD", "NTIME"), cols[[1]])),
      selectInput("dv_column", "Observation / DV", cols, selected=guess_col(cols, c("DV", "CONC", "CP", "Y"), cols[[1]])),
      selectInput("amt_column", "Dose / AMT", c("Not mapped"="", cols), selected=guess_col(cols, c("AMT", "DOSE"), "")),
      selectInput("evid_column", "Event / EVID", c("Not mapped"="", cols), selected=guess_col(cols, "EVID", "")),
      selectInput("cmt_column", "Compartment / CMT", c("Not mapped"="", cols), selected=guess_col(cols, "CMT", "")),
      selectInput("mdv_column", "Missing-DV flag / MDV", c("Not mapped"="", cols), selected=guess_col(cols, "MDV", ""))
    )
  })

  inspection_data <- reactive({
    req(state$data, input$id_column, input$time_column, input$dv_column)
    dat <- state$data
    id <- dat[[input$id_column]]
    tm <- suppressWarnings(as.numeric(dat[[input$time_column]]))
    dv <- suppressWarnings(as.numeric(dat[[input$dv_column]]))

    evid_mapped <- nzchar(input$evid_column %||% "") && input$evid_column %in% names(dat)
    amt_mapped <- nzchar(input$amt_column %||% "") && input$amt_column %in% names(dat)
    cmt_mapped <- nzchar(input$cmt_column %||% "") && input$cmt_column %in% names(dat)
    mdv_mapped <- nzchar(input$mdv_column %||% "") && input$mdv_column %in% names(dat)

    if (evid_mapped) {
      evid <- suppressWarnings(as.numeric(dat[[input$evid_column]]))
      obs <- evid == 0
      dose <- evid == 1
    } else {
      obs <- rep(TRUE, nrow(dat))
      dose <- rep(FALSE, nrow(dat))
    }

    obs_times <- tm[obs & !is.na(tm)]
    sample_times <- sort(unique(obs_times))
    sample_text <- if (length(sample_times) <= 10) paste(sample_times, collapse=", ") else paste0(length(sample_times), " unique times")

    dose_amt_text <- "Not mapped"
    if (amt_mapped && any(dose, na.rm=TRUE)) {
      amts <- sort(unique(suppressWarnings(as.numeric(dat[[input$amt_column]][dose]))))
      amts <- amts[is.finite(amts) & amts > 0]
      if (length(amts)) dose_amt_text <- paste(amts, collapse=", ")
    }

    dose_time_text <- "Not mapped"
    if (evid_mapped && any(dose, na.rm=TRUE)) {
      dts <- sort(unique(tm[dose & !is.na(tm)]))
      dose_time_text <- paste(dts, collapse=", ")
    }

    duplicate_key <- duplicated(data.frame(id=id, time=tm, evid=if (evid_mapped) evid else 0))

    rows <- data.frame(
      Check = c(
        "Subjects", "Total records", "Dose records", "Observation records",
        "Missing ID", "Missing TIME", "Missing observation DV", "Duplicate ID/TIME/EVID rows",
        "Sampling times", "Dose time(s)", "Dose amount(s)", "CMT mapped", "MDV mapped"
      ),
      Result = c(
        length(unique(id[!is.na(id)])), nrow(dat), sum(dose, na.rm=TRUE), sum(obs, na.rm=TRUE),
        sum(is.na(id)), sum(is.na(tm)), sum(is.na(dv[obs])), sum(duplicate_key, na.rm=TRUE),
        sample_text, dose_time_text, dose_amt_text, ifelse(cmt_mapped, "Yes", "No"), ifelse(mdv_mapped, "Yes", "No")
      ),
      Assessment = c(
        "Info", "Info", ifelse(evid_mapped, "OK", "Review"), "Info",
        ifelse(sum(is.na(id))==0, "OK", "Review"),
        ifelse(sum(is.na(tm))==0, "OK", "Review"),
        ifelse(sum(is.na(dv[obs]))==0, "OK", "Review"),
        ifelse(sum(duplicate_key, na.rm=TRUE)==0, "OK", "Review"),
        "Info", ifelse(evid_mapped, "OK", "Review"), ifelse(amt_mapped, "OK", "Review"),
        ifelse(cmt_mapped, "OK", "Review"), ifelse(mdv_mapped, "OK", "Review")
      ),
      stringsAsFactors = FALSE
    )
    rows
  })

  output$inspection_summary <- renderDT({
    datatable(
      inspection_data(), rownames=FALSE,
      options=list(paging=FALSE, searching=FALSE, ordering=FALSE, info=FALSE, scrollX=TRUE),
      class="compact stripe hover"
    )
  })

  output$column_details <- renderDT({
    req(state$data)
    dat <- state$data
    detail <- data.frame(
      Column=names(dat),
      Class=vapply(dat, function(x) paste(class(x), collapse="/"), character(1)),
      Missing=vapply(dat, function(x) sum(is.na(x)), numeric(1)),
      Unique=vapply(dat, function(x) length(unique(x)), numeric(1)),
      stringsAsFactors=FALSE
    )
    datatable(detail, rownames=FALSE, options=list(scrollX=TRUE, scrollY="280px", paging=FALSE, searching=FALSE, info=FALSE), class="compact stripe hover")
  })

  output$provenance_ui <- renderUI({
    req(state$data)
    if (identical(state$source_type, "built_in_poppk_scenario")) {
      x <- validation_examples[[state$scenario_id]]
      truth <- scenario_truth_path(state$scenario_id)
      ai <- scenario_ai_path(state$scenario_id)
      tagList(
        h5(x$label),
        p(tags$b("Category: "), x$category),
        p(tags$b("Expected validation interpretation: "), x$interpretation),
        p(tags$b("Longitudinal source: "), state$source_path),
        p(tags$b("Subject-truth file: "), ifelse(file.exists(truth), truth, "Missing")),
        p(tags$b("Linked oracle AI dataset: "), ifelse(file.exists(ai), ai, "Missing")),
        p(class="subtle", "Built-in files are treated as read-only validation assets. Project creation copies the longitudinal dataset into a normal project folder before analysis."),
        hr(),
        p(tags$b("ETA_VC negative control: "), negative_control$interpretation)
      )
    } else {
      tagList(
        h5("User-uploaded dataset"),
        p(tags$b("Source file: "), state$dataset_name),
        p(class="subtle", "No known synthetic truth or expected scenario interpretation is assigned to user data.")
      )
    }
  })

  observeEvent(input$save_project, {
    req(state$data, input$id_column, input$time_column, input$dv_column)
    tryCatch({
      project_root <- create_project_dirs(APP_ROOT, input$project_name)
      if (identical(state$source_type, "upload")) {
        req(input$dataset)
        dataset_file <- save_uploaded_dataset(input$dataset, project_root)
      } else {
        dataset_file <- copy_dataset_file(state$source_path, project_root)
      }

      cfg <- build_project_config(
        project_root=project_root,
        dataset_file=dataset_file,
        scenario=state$scenario_id %||% "user_upload",
        id_column=input$id_column,
        time_column=input$time_column,
        dv_column=input$dv_column,
        amt_column=input$amt_column %||% "",
        evid_column=input$evid_column %||% "",
        cmt_column=input$cmt_column %||% "",
        mdv_column=input$mdv_column %||% "",
        data_source=state$source_type %||% "upload"
      )
      state$project_root <- project_root
      state$dataset_file <- dataset_file
      state$config_path <- write_project_config(cfg, project_root)
      state$log <- paste("Project saved.", paste0("Root: ", project_root), paste0("Config: ", state$config_path), sep="\n")
      showNotification("Project saved successfully.", type="message")
    }, error=function(e) {
      state$log <- conditionMessage(e)
      showNotification(conditionMessage(e), type="error")
    })
  })

  observeEvent(input$run_smoke, {
    req(state$config_path)
    tryCatch({
      state$stage <- run_smoke_stage(state$project_root, state$config_path)
      state$bundle_path <- make_stage_review_bundle(state$project_root, "00_Smoke_Test", isTRUE(input$include_raw))
      state$log <- paste(state$log, "Stage 00 developer smoke test complete.", paste0("Review ZIP: ", state$bundle_path), sep="\n")
      showNotification("Developer smoke test complete.", type="message")
    }, error=function(e) showNotification(conditionMessage(e), type="error"))
  })

  output$stage_status <- renderText({
    if (is.null(state$stage)) "Not run in this session." else "STATUS: COMPLETE"
  })

  output$stage_report <- renderUI({
    req(state$stage)
    tags$pre(style="white-space:pre-wrap;", state$stage$report)
  })

  output$download_ui <- renderUI({
    req(state$bundle_path)
    downloadButton("download_bundle", "Download ChatGPT Review ZIP")
  })

  output$download_bundle <- downloadHandler(
    filename=function() paste0(slugify_project_name(input$project_name), "_Stage_00_ChatGPT_Review.zip"),
    content=function(file) file.copy(state$bundle_path, file, overwrite=TRUE)
  )

  output$run_log <- renderText(state$log)

  observeEvent(input$save_custom_spec, {
    spec_dir <- file.path(APP_ROOT, "custom_cohort_specs")
    dir.create(spec_dir, recursive=TRUE, showWarnings=FALSE)
    spec <- list(
      project_name=input$project_name,
      created_at=format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
      route=input$custom_route,
      n_subjects=input$custom_n,
      iiv=list(CL=input$custom_iiv_cl, Vc=input$custom_iiv_vc),
      ruv=input$custom_ruv,
      stress_features=list(
        high_iiv=isTRUE(input$custom_high_iiv),
        linear_dependence=isTRUE(input$custom_linear_dep),
        low_frequency_categorical=isTRUE(input$custom_rare_cat),
        nonlinear_xor=isTRUE(input$custom_xor),
        reduced_n=isTRUE(input$custom_reduced_n)
      ),
      generator_status="NOT_YET_CONNECTED"
    )
    path <- file.path(spec_dir, paste0(slugify_project_name(input$project_name), "_cohort_spec.yml"))
    yaml::write_yaml(spec, path)
    showNotification(paste0("Specification saved: ", path), type="message")
  })

  output$custom_spec_status <- renderText("Custom cohort generation is intentionally not connected in v0.3.")
}

shinyApp(ui, server)
