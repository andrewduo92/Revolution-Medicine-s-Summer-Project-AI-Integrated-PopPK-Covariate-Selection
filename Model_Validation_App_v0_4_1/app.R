library(shiny)
library(yaml)
library(DT)

APP_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(APP_ROOT, "R", "project_config.R"))
source(file.path(APP_ROOT, "R", "stage_manager.R"))
source(file.path(APP_ROOT, "R", "report_bundle.R"))

# v0.4 can either own the validation library or reuse the existing v0.2 library.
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
  scenario_dir <- file.path(DATA_LIBRARY_ROOT, "poppk_validation_scenarios", id)
  clinical_path <- file.path(scenario_dir, "poppk_dataset_clinical.csv")
  original_path <- file.path(scenario_dir, "poppk_dataset.csv")

  # Prefer the clinical-style representation when it exists, but retain a
  # backwards-compatible fallback to the original validated PopPK dataset.
  if (file.exists(clinical_path)) clinical_path else original_path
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
      `Cohort modification` = x$modification_short,
      `Expected output` = x$expected_output,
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
      .scenario-box ul { padding-left: 20px; margin-bottom: 8px; }
      .scenario-box li { margin-bottom: 3px; }
      .scenario-heading { font-size:11px; color:#69757f; text-transform:uppercase; letter-spacing:.04em; margin-top:10px; font-weight:600; }
      .clinical-note { background:#f4f7fa; border:1px solid #e1e7ec; border-radius:6px; padding:10px 12px; }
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
            tags$code("STUDYID, SITEID, SUBJID, USUBJID, ARM, ID, DAY, NOMTIME, TIME, TAD, DOSESEQ, DV, AMT, EVID, CMT, MDV, ROUTE, DOSE_LEVEL, SOURCE + covariates"),
            p(class="subtle", "Repeated dosing, long follow-up, sparse PK sampling, and pooled multi-study data are supported by the inspection layer. Column mapping is confirmed after loading; uploaded data do not need these exact names."),
            div(class="clinical-note", tags$b("Clinical-style datasets"), tags$br(), "Dose records may greatly outnumber PK observations. Dose interruptions, dose changes, and irregular sampling are summarized rather than automatically treated as errors.")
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
            p(class="subtle", "Scenario descriptions now document what was changed in the cohort. Expected output is kept separate from the cohort construction. Each scenario links a longitudinal PopPK dataset to its frozen oracle ETA/covariate dataset.")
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
            p(class="subtle", "Generation is intentionally not connected in v0.4; we will connect it to the validated simulation lineage after the inspection UI is approved."),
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


  mapped_value <- function(x, cols) {
    !is.null(x) && length(x) == 1 && nzchar(x) && x %in% cols
  }

  mapped_role_values <- reactive({
    req(state$data)
    cols <- names(state$data)
    vals <- c(
      STUDYID = input$study_column %||% "",
      SITEID = input$site_column %||% "",
      SUBJID = input$subjid_column %||% "",
      USUBJID = input$usubjid_column %||% "",
      ARMCD = input$armcd_column %||% "",
      ARM = input$arm_column %||% "",
      ID = input$id_column %||% "",
      DAY = input$day_column %||% "",
      NOMTIME = input$nomtime_column %||% "",
      TIME = input$time_column %||% "",
      TAD = input$tad_column %||% "",
      DOSESEQ = input$doseseq_column %||% "",
      DATETIME = input$datetime_column %||% "",
      DV = input$dv_column %||% "",
      AMT = input$amt_column %||% "",
      EVID = input$evid_column %||% "",
      CMT = input$cmt_column %||% "",
      MDV = input$mdv_column %||% "",
      OCC = input$occasion_column %||% "",
      ROUTE = input$route_column %||% "",
      DOSE_LEVEL = input$dose_level_column %||% "",
      SOURCE = input$source_column %||% ""
    )
    vals[vals %in% cols & nzchar(vals)]
  })

  auto_covariate_roles <- reactive({
    req(state$data)
    dat <- state$data
    cols <- names(dat)

    # Auto-detect all standard clinical/model columns first so they are not
    # accidentally offered as scientific covariates.
    reserved <- unique(c(
      guess_col(cols, c("STUDYID", "STUDY", "STUDY_ID"), ""),
      guess_col(cols, c("SITEID", "SITE", "SITE_ID"), ""),
      guess_col(cols, c("SUBJID", "SUBJECT", "SUBJECT_ID"), ""),
      guess_col(cols, c("USUBJID", "SUBJECT_KEY"), ""),
      guess_col(cols, c("ARMCD", "ARM_CODE"), ""),
      guess_col(cols, c("ARM", "TREATMENT_ARM"), ""),
      guess_col(cols, c("ID", "MODEL_ID"), ""),
      guess_col(cols, c("DAY", "STUDYDAY", "DY"), ""),
      guess_col(cols, c("NOMTIME", "NOMINAL_TIME", "NTIME"), ""),
      guess_col(cols, c("TIME", "ACTTIME", "ACTUAL_TIME"), ""),
      guess_col(cols, c("TAD", "TIME_AFTER_DOSE"), ""),
      guess_col(cols, c("DOSESEQ", "DOSE_SEQ", "DOSE_NUMBER"), ""),
      guess_col(cols, c("DATETIME", "DATE_TIME", "DTC"), ""),
      guess_col(cols, c("DV", "CONC", "CP", "Y"), ""),
      guess_col(cols, c("AMT", "DOSE"), ""),
      guess_col(cols, "EVID", ""),
      guess_col(cols, "CMT", ""),
      guess_col(cols, "MDV", ""),
      guess_col(cols, c("OCC", "OCCASION"), ""),
      guess_col(cols, c("ROUTE", "ROUTE_OF_ADMIN"), ""),
      guess_col(cols, c("DOSE_LEVEL", "DOSELEVEL", "DOSEGRP"), ""),
      guess_col(cols, c("SOURCE", "DATA_SOURCE"), "")
    ))
    reserved <- reserved[nzchar(reserved)]

    candidates <- setdiff(cols, reserved)

    # Known binary/discrete clinical covariates should remain categorical even
    # when represented numerically as 0/1.
    categorical_names <- c(
      "SEX", "RACE", "ETHNIC", "ETHNICITY", "ECOG",
      "PRIOR_IO", "PRIOR_DOCETAXEL", "SMOKING_HISTORY",
      "LIVER_METS", "DEPENDENT_GROUP", "FORMULATION",
      "FASTED", "FED", "COUNTRY", "STUDY_PART", "DISEASE_GROUP"
    )

    continuous <- character(0)
    categorical <- character(0)

    for (nm in candidates) {
      x <- dat[[nm]]
      nunique <- length(unique(x[!is.na(x)]))

      if (toupper(nm) %in% categorical_names) {
        categorical <- c(categorical, nm)
      } else if (is.numeric(x) || is.integer(x)) {
        if (nunique > 10) continuous <- c(continuous, nm)
        else categorical <- c(categorical, nm)
      } else if (is.logical(x) || is.factor(x) || is.character(x)) {
        categorical <- c(categorical, nm)
      }
    }

    list(
      continuous = unique(continuous),
      categorical = unique(categorical),
      excluded = character(0)
    )
  })

  current_covariate_roles <- reactive({
    req(state$data)
    auto <- auto_covariate_roles()
    continuous <- input$continuous_covariates
    categorical <- input$categorical_covariates
    excluded <- input$excluded_columns

    # Before the dynamic controls initialize, retain the automatic suggestions.
    if (is.null(continuous)) continuous <- auto$continuous
    if (is.null(categorical)) categorical <- auto$categorical
    if (is.null(excluded)) excluded <- auto$excluded

    list(
      continuous = unique(continuous %||% character(0)),
      categorical = unique(categorical %||% character(0)),
      excluded = unique(excluded %||% character(0))
    )
  })

  column_role_table_data <- reactive({
    req(state$data)
    dat <- state$data
    cols <- names(dat)
    mapped <- mapped_role_values()
    cov_roles <- current_covariate_roles()

    role_for <- function(nm) {
      hit <- names(mapped)[mapped == nm]
      if (length(hit)) return(paste0("Mapped: ", hit[[1]]))
      if (nm %in% cov_roles$continuous) return("Continuous covariate")
      if (nm %in% cov_roles$categorical) return("Categorical covariate")
      if (nm %in% cov_roles$excluded) return("Exclude / metadata")
      "Unassigned"
    }

    data.frame(
      Column = cols,
      Role = vapply(cols, role_for, character(1)),
      Class = vapply(dat, function(x) paste(class(x), collapse = "/"), character(1)),
      Missing = vapply(dat, function(x) sum(is.na(x)), numeric(1)),
      Unique = vapply(dat, function(x) length(unique(x[!is.na(x)])), numeric(1)),
      stringsAsFactors = FALSE
    )
  })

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
    load_data(path, paste0(validation_examples[[input$example_id]]$label, " — ", basename(path)), "built_in_poppk_scenario", input$example_id)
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
    line_list <- function(lines) {
      if (is.null(lines) || !length(lines)) return(NULL)
      tags$ul(lapply(lines, tags$li))
    }
    div(
      class="scenario-box",
      tags$div(tags$b(x$category)),
      tags$div(paste0(x$n_subjects, " subjects · ", x$n_records, " records")),
      tags$p(class="subtle", x$description),
      tags$div(class="scenario-heading", "Cohort modification"),
      line_list(x$modification_lines),
      tags$div(class="scenario-heading", "Unchanged from reference"),
      line_list(x$unchanged_lines),
      tags$div(class="scenario-heading", "Expected output"),
      tags$p(x$expected_output),
      tags$hr(),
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
          column(7, h3("01 — Inspect Dataset"), p(class="subtle", paste0(state$dataset_name, " · source: ", state$source_type))),
          column(5, br(), uiOutput("quick_metrics"))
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
          tabPanel("Study summary", DTOutput("study_summary")),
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
    cols <- names(dat)
    study_col <- guess_col(cols, c("STUDYID", "STUDY", "STUDY_ID"), "")
    usubjid_col <- guess_col(cols, c("USUBJID", "SUBJECT_KEY"), "")
    id_col <- guess_col(cols, c("ID", "SUBJID", "SUBJECT"), "")
    if (nzchar(usubjid_col)) {
      subject_key <- as.character(dat[[usubjid_col]])
    } else if (nzchar(study_col) && nzchar(id_col)) {
      subject_key <- paste(dat[[study_col]], dat[[id_col]], sep="::")
    } else if (nzchar(id_col)) {
      subject_key <- as.character(dat[[id_col]])
    } else {
      subject_key <- rep(NA_character_, nrow(dat))
    }
    n_subj <- length(unique(subject_key[!is.na(subject_key)]))
    n_studies <- if (nzchar(study_col)) length(unique(dat[[study_col]][!is.na(dat[[study_col]])])) else 1
    fluidRow(
      column(3, div(class="metric-title", "Studies"), div(class="metric-value", n_studies)),
      column(3, div(class="metric-title", "Subjects"), div(class="metric-value", n_subj)),
      column(3, div(class="metric-title", "Records"), div(class="metric-value", nrow(dat))),
      column(3, div(class="metric-title", "Columns"), div(class="metric-value", ncol(dat)))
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
    dat <- state$data
    cols <- names(dat)
    auto <- auto_covariate_roles()

    mapped_defaults <- unique(c(
      guess_col(cols, c("STUDYID", "STUDY", "STUDY_ID"), ""),
      guess_col(cols, c("SITEID", "SITE", "SITE_ID"), ""),
      guess_col(cols, c("SUBJID", "SUBJECT", "SUBJECT_ID"), ""),
      guess_col(cols, c("USUBJID", "SUBJECT_KEY"), ""),
      guess_col(cols, c("ARMCD", "ARM_CODE"), ""),
      guess_col(cols, c("ARM", "TREATMENT_ARM"), ""),
      guess_col(cols, c("ID", "MODEL_ID"), ""),
      guess_col(cols, c("DAY", "STUDYDAY", "DY"), ""),
      guess_col(cols, c("NOMTIME", "NOMINAL_TIME", "NTIME"), ""),
      guess_col(cols, c("TIME", "ACTTIME", "ACTUAL_TIME"), ""),
      guess_col(cols, c("TAD", "TIME_AFTER_DOSE"), ""),
      guess_col(cols, c("DOSESEQ", "DOSE_SEQ", "DOSE_NUMBER"), ""),
      guess_col(cols, c("DATETIME", "DATE_TIME", "DTC"), ""),
      guess_col(cols, c("DV", "CONC", "CP", "Y"), ""),
      guess_col(cols, c("AMT", "DOSE"), ""),
      guess_col(cols, "EVID", ""),
      guess_col(cols, "CMT", ""),
      guess_col(cols, "MDV", ""),
      guess_col(cols, c("OCC", "OCCASION"), ""),
      guess_col(cols, c("ROUTE", "ROUTE_OF_ADMIN"), ""),
      guess_col(cols, c("DOSE_LEVEL", "DOSELEVEL", "DOSEGRP"), ""),
      guess_col(cols, c("SOURCE", "DATA_SOURCE"), "")
    ))
    mapped_defaults <- mapped_defaults[nzchar(mapped_defaults)]
    cov_choices <- setdiff(cols, mapped_defaults)

    tabsetPanel(
      type = "tabs",
      tabPanel(
        "Core PK",
        br(),
        selectInput("id_column", "Model subject ID *", cols, selected=guess_col(cols, c("ID", "MODEL_ID", "SUBJID", "SUBJECT"), cols[[1]])),
        selectInput("time_column", "Continuous model time *", cols, selected=guess_col(cols, c("TIME", "ACTTIME", "ACTUAL_TIME"), cols[[1]])),
        selectInput("dv_column", "Observation / DV *", cols, selected=guess_col(cols, c("DV", "CONC", "CP", "Y"), cols[[1]])),
        selectInput("amt_column", "Dose / AMT", c("Not mapped"="", cols), selected=guess_col(cols, c("AMT", "DOSE"), "")),
        selectInput("evid_column", "Event / EVID", c("Not mapped"="", cols), selected=guess_col(cols, "EVID", "")),
        selectInput("cmt_column", "Compartment / CMT", c("Not mapped"="", cols), selected=guess_col(cols, "CMT", "")),
        selectInput("mdv_column", "Missing-DV flag / MDV", c("Not mapped"="", cols), selected=guess_col(cols, "MDV", "")),
        p(class="subtle", "* Required for the current inspection/project workflow.")
      ),
      tabPanel(
        "Study / subject",
        br(),
        selectInput("study_column", "Study ID / STUDYID", c("Not mapped"="", cols), selected=guess_col(cols, c("STUDYID", "STUDY", "STUDY_ID"), "")),
        selectInput("site_column", "Site ID / SITEID", c("Not mapped"="", cols), selected=guess_col(cols, c("SITEID", "SITE", "SITE_ID"), "")),
        selectInput("subjid_column", "Within-study subject ID / SUBJID", c("Not mapped"="", cols), selected=guess_col(cols, c("SUBJID", "SUBJECT", "SUBJECT_ID"), "")),
        selectInput("usubjid_column", "Global subject ID / USUBJID", c("Not mapped"="", cols), selected=guess_col(cols, c("USUBJID", "SUBJECT_KEY"), "")),
        selectInput("armcd_column", "Arm code / ARMCD", c("Not mapped"="", cols), selected=guess_col(cols, c("ARMCD", "ARM_CODE"), "")),
        selectInput("arm_column", "Arm description / ARM", c("Not mapped"="", cols), selected=guess_col(cols, c("ARM", "TREATMENT_ARM"), "")),
        p(class="subtle", "Identifiers and treatment-arm fields are retained for provenance and pooled-study checks; they are not automatically treated as covariates.")
      ),
      tabPanel(
        "Dose / time metadata",
        br(),
        selectInput("day_column", "Study day / DAY", c("Not mapped"="", cols), selected=guess_col(cols, c("DAY", "STUDYDAY", "DY"), "")),
        selectInput("nomtime_column", "Nominal time / NOMTIME", c("Not mapped"="", cols), selected=guess_col(cols, c("NOMTIME", "NOMINAL_TIME", "NTIME"), "")),
        selectInput("tad_column", "Time after dose / TAD", c("Not mapped"="", cols), selected=guess_col(cols, c("TAD", "TIME_AFTER_DOSE"), "")),
        selectInput("doseseq_column", "Dose sequence / DOSESEQ", c("Not mapped"="", cols), selected=guess_col(cols, c("DOSESEQ", "DOSE_SEQ", "DOSE_NUMBER"), "")),
        selectInput("datetime_column", "Original date/time", c("Not mapped"="", cols), selected=guess_col(cols, c("DATETIME", "DATE_TIME", "DTC"), "")),
        selectInput("occasion_column", "Occasion / OCC", c("Not mapped"="", cols), selected=guess_col(cols, c("OCC", "OCCASION"), "")),
        selectInput("route_column", "Route / ROUTE", c("Not mapped"="", cols), selected=guess_col(cols, c("ROUTE", "ROUTE_OF_ADMIN"), "")),
        selectInput("dose_level_column", "Dose level / DOSE_LEVEL", c("Not mapped"="", cols), selected=guess_col(cols, c("DOSE_LEVEL", "DOSELEVEL", "DOSEGRP"), "")),
        selectInput("source_column", "Data source / SOURCE", c("Not mapped"="", cols), selected=guess_col(cols, c("SOURCE", "DATA_SOURCE"), ""))
      ),
      tabPanel(
        "Covariates",
        br(),
        p(class="subtle", "Every remaining column can be classified. Auto-detection is a starting suggestion only; confirm these roles before modeling."),
        selectizeInput(
          "continuous_covariates", "Continuous covariates",
          choices = cov_choices,
          selected = intersect(auto$continuous, cov_choices),
          multiple = TRUE,
          options = list(plugins = list("remove_button"))
        ),
        selectizeInput(
          "categorical_covariates", "Categorical / discrete covariates",
          choices = cov_choices,
          selected = intersect(auto$categorical, cov_choices),
          multiple = TRUE,
          options = list(plugins = list("remove_button"))
        ),
        selectizeInput(
          "excluded_columns", "Exclude / metadata",
          choices = cov_choices,
          selected = intersect(auto$excluded, cov_choices),
          multiple = TRUE,
          options = list(plugins = list("remove_button"))
        ),
        uiOutput("role_counts")
      )
    )
  })

  output$role_counts <- renderUI({
    req(state$data)
    roles <- column_role_table_data()
    counts <- table(roles$Role)
    unassigned <- if ("Unassigned" %in% names(counts)) counts[["Unassigned"]] else 0
    cont <- if ("Continuous covariate" %in% names(counts)) counts[["Continuous covariate"]] else 0
    catn <- if ("Categorical covariate" %in% names(counts)) counts[["Categorical covariate"]] else 0
    excl <- if ("Exclude / metadata" %in% names(counts)) counts[["Exclude / metadata"]] else 0
    div(
      class="clinical-note",
      tags$b("Column-role status"), tags$br(),
      paste0("Continuous covariates: ", cont, " · Categorical: ", catn,
             " · Excluded: ", excl, " · Unassigned: ", unassigned)
    )
  })

  inspection_data <- reactive({
    req(state$data, input$id_column, input$time_column, input$dv_column)
    dat <- state$data
    id <- dat[[input$id_column]]
    tm <- suppressWarnings(as.numeric(dat[[input$time_column]]))
    dv <- suppressWarnings(as.numeric(dat[[input$dv_column]]))

    mapped <- function(x) {
      !is.null(x) && nzchar(x) && x %in% names(dat)
    }

    study_mapped <- mapped(input$study_column)
    usubjid_mapped <- mapped(input$usubjid_column)
    site_mapped <- mapped(input$site_column)
    subjid_mapped <- mapped(input$subjid_column)
    armcd_mapped <- mapped(input$armcd_column)
    arm_mapped <- mapped(input$arm_column)
    day_mapped <- mapped(input$day_column)
    nomtime_mapped <- mapped(input$nomtime_column)
    tad_mapped <- mapped(input$tad_column)
    doseseq_mapped <- mapped(input$doseseq_column)
    datetime_mapped <- mapped(input$datetime_column)
    evid_mapped <- mapped(input$evid_column)
    amt_mapped <- mapped(input$amt_column)
    cmt_mapped <- mapped(input$cmt_column)
    mdv_mapped <- mapped(input$mdv_column)
    occ_mapped <- mapped(input$occasion_column)
    route_mapped <- mapped(input$route_column)
    dose_level_mapped <- mapped(input$dose_level_column)
    source_mapped <- mapped(input$source_column)

    study <- if (study_mapped) as.character(dat[[input$study_column]]) else rep("Single study", nrow(dat))
    if (usubjid_mapped) {
      subject_key <- as.character(dat[[input$usubjid_column]])
    } else if (study_mapped) {
      subject_key <- paste(study, id, sep="::")
    } else {
      subject_key <- as.character(id)
    }

    if (evid_mapped) {
      evid <- suppressWarnings(as.numeric(dat[[input$evid_column]]))
      obs <- evid == 0
      dose <- evid == 1
    } else {
      evid <- rep(0, nrow(dat))
      obs <- rep(TRUE, nrow(dat))
      dose <- rep(FALSE, nrow(dat))
    }

    n_studies <- length(unique(study[!is.na(study)]))
    n_subjects <- length(unique(subject_key[!is.na(subject_key)]))
    obs_times <- tm[obs & !is.na(tm)]
    sample_times <- sort(unique(obs_times))
    sample_text <- if (length(sample_times) <= 12) paste(sample_times, collapse=", ") else paste0(length(sample_times), " unique observation times")

    dose_amt_text <- "Not mapped"
    if (amt_mapped && any(dose, na.rm=TRUE)) {
      amts <- sort(unique(suppressWarnings(as.numeric(dat[[input$amt_column]][dose]))))
      amts <- amts[is.finite(amts) & amts > 0]
      if (length(amts)) dose_amt_text <- if (length(amts) <= 8) paste(amts, collapse=", ") else paste0(length(amts), " unique dose amounts")
    }

    dose_time_text <- "Not mapped"
    if (evid_mapped && any(dose, na.rm=TRUE)) {
      dts <- sort(unique(tm[dose & !is.na(tm)]))
      dose_time_text <- if (length(dts) <= 10) paste(dts, collapse=", ") else paste0(length(dts), " unique dose times")
    }

    # Repeated-dose summaries use the global subject key rather than bare ID.
    dose_counts <- numeric(0)
    repeated_subjects <- 0
    median_doses <- NA_real_
    median_interval <- NA_real_
    if (evid_mapped && any(dose, na.rm=TRUE)) {
      dose_counts <- table(subject_key[dose])
      repeated_subjects <- sum(dose_counts > 1)
      median_doses <- stats::median(as.numeric(dose_counts))

      dose_frame <- data.frame(subject_key=subject_key[dose], time=tm[dose], stringsAsFactors=FALSE)
      dose_frame <- dose_frame[is.finite(dose_frame$time) & !is.na(dose_frame$subject_key), , drop=FALSE]
      if (nrow(dose_frame) > 1) {
        intervals <- unlist(lapply(split(dose_frame$time, dose_frame$subject_key), function(x) {
          x <- sort(unique(x))
          if (length(x) < 2) numeric(0) else diff(x)
        }))
        intervals <- intervals[is.finite(intervals) & intervals > 0]
        if (length(intervals)) median_interval <- stats::median(intervals)
      }
    }

    cmt_for_key <- if (cmt_mapped) as.character(dat[[input$cmt_column]]) else ""
    duplicate_key <- duplicated(data.frame(
      study=study,
      subject=subject_key,
      time=tm,
      evid=evid,
      cmt=cmt_for_key,
      stringsAsFactors=FALSE
    ))

    time_range <- if (any(is.finite(tm))) {
      paste0(format(min(tm, na.rm=TRUE), trim=TRUE), " to ", format(max(tm, na.rm=TRUE), trim=TRUE))
    } else "Unavailable"

    rows <- data.frame(
      Check = c(
        "Studies", "Subjects", "Total records", "Dose records", "Observation records",
        "Subjects with >1 dose", "Median doses / dosed subject", "Median positive dose interval",
        "Model-time range", "Observation sampling times", "Dose time(s)", "Dose amount(s)",
        "Missing subject ID", "Missing TIME", "Missing observation DV", "Duplicate study/subject/TIME/EVID/CMT rows",
        "STUDYID mapped", "SITEID mapped", "SUBJID mapped", "USUBJID mapped", "ARMCD mapped", "ARM mapped",
        "Study day mapped", "Nominal time mapped", "TAD mapped", "Dose sequence mapped", "Date/time mapped",
        "CMT mapped", "MDV mapped", "OCC mapped", "ROUTE mapped", "DOSE_LEVEL mapped", "SOURCE mapped",
        "Continuous covariates", "Categorical covariates", "Excluded columns", "Unassigned columns"
      ),
      Result = c(
        n_studies, n_subjects, nrow(dat), sum(dose, na.rm=TRUE), sum(obs, na.rm=TRUE),
        repeated_subjects,
        ifelse(is.na(median_doses), "Not available", median_doses),
        ifelse(is.na(median_interval), "Not available", median_interval),
        time_range, sample_text, dose_time_text, dose_amt_text,
        sum(is.na(id)), sum(is.na(tm)), sum(is.na(dv[obs])), sum(duplicate_key, na.rm=TRUE),
        ifelse(study_mapped, "Yes", "No"), ifelse(site_mapped, "Yes", "No"),
        ifelse(subjid_mapped, "Yes", "No"), ifelse(usubjid_mapped, "Yes", "No"),
        ifelse(armcd_mapped, "Yes", "No"), ifelse(arm_mapped, "Yes", "No"),
        ifelse(day_mapped, "Yes", "No"), ifelse(nomtime_mapped, "Yes", "No"),
        ifelse(tad_mapped, "Yes", "No"), ifelse(doseseq_mapped, "Yes", "No"),
        ifelse(datetime_mapped, "Yes", "No"), ifelse(cmt_mapped, "Yes", "No"),
        ifelse(mdv_mapped, "Yes", "No"), ifelse(occ_mapped, "Yes", "No"),
        ifelse(route_mapped, "Yes", "No"), ifelse(dose_level_mapped, "Yes", "No"),
        ifelse(source_mapped, "Yes", "No"),
        length(current_covariate_roles()$continuous),
        length(current_covariate_roles()$categorical),
        length(current_covariate_roles()$excluded),
        sum(column_role_table_data()$Role == "Unassigned")
      ),
      Assessment = c(
        "Info", "Info", "Info", ifelse(evid_mapped, "OK", "Review"), "Info",
        "Info", "Info", "Info", "Info", "Info", ifelse(evid_mapped, "OK", "Review"), ifelse(amt_mapped, "OK", "Review"),
        ifelse(sum(is.na(id))==0, "OK", "Review"),
        ifelse(sum(is.na(tm))==0, "OK", "Review"),
        ifelse(sum(is.na(dv[obs]))==0, "OK", "Review"),
        ifelse(sum(duplicate_key, na.rm=TRUE)==0, "OK", "Review"),
        ifelse(study_mapped, "Info", "Optional"), ifelse(site_mapped, "Info", "Optional"),
        ifelse(subjid_mapped, "Info", "Optional"), ifelse(usubjid_mapped, "Info", "Optional"),
        ifelse(armcd_mapped, "Info", "Optional"), ifelse(arm_mapped, "Info", "Optional"),
        ifelse(day_mapped, "Info", "Optional"), ifelse(nomtime_mapped, "Info", "Optional"),
        ifelse(tad_mapped, "Info", "Optional"), ifelse(doseseq_mapped, "Info", "Optional"),
        ifelse(datetime_mapped, "Info", "Optional"), ifelse(cmt_mapped, "OK", "Review"),
        ifelse(mdv_mapped, "OK", "Review"), ifelse(occ_mapped, "Info", "Optional"),
        ifelse(route_mapped, "Info", "Optional"), ifelse(dose_level_mapped, "Info", "Optional"),
        ifelse(source_mapped, "Info", "Optional"),
        "Info", "Info", "Info",
        ifelse(sum(column_role_table_data()$Role == "Unassigned") == 0, "OK", "Review")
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
    datatable(
      column_role_table_data(),
      rownames=FALSE,
      options=list(scrollX=TRUE, scrollY="320px", paging=FALSE, searching=TRUE, info=FALSE),
      class="compact stripe hover"
    )
  })

  output$study_summary <- renderDT({
    req(state$data, input$id_column, input$time_column, input$dv_column)
    dat <- state$data
    mapped <- function(x) !is.null(x) && nzchar(x) && x %in% names(dat)
    study <- if (mapped(input$study_column)) as.character(dat[[input$study_column]]) else rep("Single study", nrow(dat))
    id <- dat[[input$id_column]]
    subject_key <- if (mapped(input$usubjid_column)) {
      as.character(dat[[input$usubjid_column]])
    } else if (mapped(input$study_column)) {
      paste(study, id, sep="::")
    } else as.character(id)
    evid <- if (mapped(input$evid_column)) suppressWarnings(as.numeric(dat[[input$evid_column]])) else rep(0, nrow(dat))
    amt <- if (mapped(input$amt_column)) suppressWarnings(as.numeric(dat[[input$amt_column]])) else rep(NA_real_, nrow(dat))
    dv <- suppressWarnings(as.numeric(dat[[input$dv_column]]))
    tm <- suppressWarnings(as.numeric(dat[[input$time_column]]))

    groups <- split(seq_len(nrow(dat)), study)
    out <- do.call(rbind, lapply(names(groups), function(st) {
      ix <- groups[[st]]
      ev <- evid[ix]
      dose_ix <- ix[ev == 1]
      obs_ix <- ix[ev == 0]
      dose_levels <- sort(unique(amt[dose_ix]))
      dose_levels <- dose_levels[is.finite(dose_levels) & dose_levels > 0]
      data.frame(
        Study = st,
        Subjects = length(unique(subject_key[ix][!is.na(subject_key[ix])])),
        Records = length(ix),
        Doses = length(dose_ix),
        `PK observations` = length(obs_ix),
        `Dose levels` = if (length(dose_levels)) paste(dose_levels, collapse=", ") else "Not mapped",
        `TIME min` = if (any(is.finite(tm[ix]))) min(tm[ix], na.rm=TRUE) else NA,
        `TIME max` = if (any(is.finite(tm[ix]))) max(tm[ix], na.rm=TRUE) else NA,
        `Missing obs DV` = sum(is.na(dv[obs_ix])),
        check.names=FALSE,
        stringsAsFactors=FALSE
      )
    }))
    datatable(out, rownames=FALSE, options=list(scrollX=TRUE, paging=FALSE, searching=FALSE, ordering=FALSE, info=FALSE), class="compact stripe hover")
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
        p(tags$b("Cohort modification: "), x$modification_short),
        p(tags$b("Expected output: "), x$expected_output),
        p(tags$b("Longitudinal source: "), state$source_path),
        p(tags$b("Subject-truth file: "), ifelse(file.exists(truth), truth, "Missing")),
        p(tags$b("Linked oracle AI dataset: "), ifelse(file.exists(ai), ai, "Missing")),
        p(class="subtle", "Built-in files are treated as read-only validation assets. Project creation copies the longitudinal dataset into a normal project folder before analysis."),
        hr(),
        p(tags$b("ETA_VC negative control: "), negative_control$description),
        p(tags$b("Expected output: "), negative_control$expected_output)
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
      roles <- current_covariate_roles()
      overlap_ct <- intersect(roles$continuous, roles$categorical)
      overlap_ce <- intersect(roles$continuous, roles$excluded)
      overlap_te <- intersect(roles$categorical, roles$excluded)
      overlap <- unique(c(overlap_ct, overlap_ce, overlap_te))
      if (length(overlap)) {
        stop("A column cannot have multiple covariate/exclusion roles: ", paste(overlap, collapse=", "))
      }

      reserved <- unname(mapped_role_values())
      reserved_overlap <- intersect(unique(c(roles$continuous, roles$categorical, roles$excluded)), reserved)
      if (length(reserved_overlap)) {
        stop("Mapped structural/metadata columns cannot also be assigned a covariate/exclusion role: ", paste(reserved_overlap, collapse=", "))
      }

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
        study_column=input$study_column %||% "",
        site_column=input$site_column %||% "",
        subjid_column=input$subjid_column %||% "",
        usubjid_column=input$usubjid_column %||% "",
        armcd_column=input$armcd_column %||% "",
        arm_column=input$arm_column %||% "",
        day_column=input$day_column %||% "",
        nomtime_column=input$nomtime_column %||% "",
        tad_column=input$tad_column %||% "",
        doseseq_column=input$doseseq_column %||% "",
        datetime_column=input$datetime_column %||% "",
        occasion_column=input$occasion_column %||% "",
        route_column=input$route_column %||% "",
        dose_level_column=input$dose_level_column %||% "",
        source_column=input$source_column %||% "",
        continuous_covariates=roles$continuous,
        categorical_covariates=roles$categorical,
        excluded_columns=roles$excluded,
        unassigned_columns=column_role_table_data()$Column[column_role_table_data()$Role == "Unassigned"],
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

  output$custom_spec_status <- renderText("Custom cohort generation is intentionally not connected in v0.4.")
}

shinyApp(ui, server)
