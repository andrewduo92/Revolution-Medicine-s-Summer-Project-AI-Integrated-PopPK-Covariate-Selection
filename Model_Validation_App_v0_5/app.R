library(shiny)
library(yaml)
library(DT)

APP_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(APP_ROOT, "R", "project_config.R"))
source(file.path(APP_ROOT, "R", "stage_manager.R"))
source(file.path(APP_ROOT, "R", "report_bundle.R"))
source(file.path(APP_ROOT, "R", "project_report_bundle.R"))
source(file.path(APP_ROOT, "R", "integration_results.R"))
source(file.path(APP_ROOT, "R", "custom_cohort_builder.R"))
source(file.path(APP_ROOT, "R", "data_checkout.R"))
source(file.path(APP_ROOT, "R", "model_setup.R"))
source(file.path(APP_ROOT, "R", "classical_poppk.R"))

# v0.5 preserves the v0.4 cohort/data viewer and can reuse the frozen v0.2 library.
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

status_badge <- function(text, class = "status-neutral") {
  span(class = paste("status-badge", class), text)
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background: #f7f9fb; }
      .container-fluid { max-width: 1600px; }
      .app-title { margin-bottom: 0; }
      .app-kicker { color:#69757f; margin-top:2px; }
      .section-card { background: white; border: 1px solid #dfe5ea; border-radius: 10px; padding: 18px; margin-bottom: 16px; box-shadow:0 1px 2px rgba(20,30,40,.03); }
      .subtle { color: #69757f; font-size: 12px; }
      .metric-title { font-size: 11px; color: #69757f; text-transform: uppercase; letter-spacing: .05em; }
      .metric-value { font-size: 24px; font-weight: 650; }
      .stepbar { display:flex; gap:6px; flex-wrap:wrap; margin: 10px 0 14px 0; }
      .step { border-radius: 14px; padding: 5px 10px; background:#edf1f4; color:#65717b; font-size:12px; }
      .step.active { background:#243447; color:white; font-weight:600; }
      .step.ai { background:#e9eef5; color:#334a62; }
      .status-ok { color:#1f6f43; font-weight:600; }
      .status-review { color:#9a6700; font-weight:600; }
      .status-badge { border-radius:12px; padding:3px 8px; font-size:11px; font-weight:600; display:inline-block; }
      .status-neutral { background:#edf1f4; color:#596875; }
      .status-pass { background:#e7f4ec; color:#1f6f43; }
      .status-plan { background:#fff4d9; color:#8a6200; }
      .scenario-box { background:#f8fafb; border-left:4px solid #66788a; padding:12px 14px; margin-top:10px; }
      .scenario-box ul { padding-left: 20px; margin-bottom: 8px; }
      .scenario-box li { margin-bottom: 3px; }
      .scenario-heading { font-size:11px; color:#69757f; text-transform:uppercase; letter-spacing:.04em; margin-top:10px; font-weight:600; }
      .clinical-note { background:#f4f7fa; border:1px solid #e1e7ec; border-radius:6px; padding:10px 12px; }
      .science-rule { background:#243447; color:white; padding:12px 16px; border-radius:8px; font-weight:600; text-align:center; margin-bottom:16px; }
      .phase-card { border:1px solid #dfe5ea; border-radius:8px; padding:12px; min-height:112px; background:white; }
      .phase-number { color:#69757f; font-size:11px; text-transform:uppercase; letter-spacing:.05em; }
      .phase-title { font-size:16px; font-weight:650; margin:2px 0 6px 0; }
      .btn-primary { background-color:#243447; border-color:#243447; }
      .nav-tabs>li.active>a, .nav-tabs>li.active>a:focus { font-weight:600; }
      .workspace-tabs > .nav-tabs { margin-bottom:16px; }
      table.dataTable tbody td { vertical-align: top; }
      pre { background:#f7f9fb; border-color:#e1e7ec; }
    "))
  ),

  fluidRow(
    column(
      8,
      h2(class="app-title", "AI-Assisted PopPK Platform v0.5"),
      p(class="app-kicker", "Classical nlmixr2 validation + subject-level AI covariate discovery + formal AI-informed NLME confirmation")
    ),
    column(
      4,
      br(),
      div(
        id = "project-file-toolbar",
        class = "section-card",
        style = "padding:10px 12px; margin-bottom:0;",
        fluidRow(
          column(
            7,
            textInput(
              "project_name",
              "Working project name",
              value = "oral_ai_validation"
            )
          ),
          column(
            5,
            tags$label("Project file"),
            div(
              style = "display:flex; gap:6px; align-items:center; padding-top:2px;",
              actionButton(
                "project_new",
                label = NULL,
                icon = icon("file"),
                title = "Create new project"
              ),
              actionButton(
                "project_open",
                label = NULL,
                icon = icon("folder-open"),
                title = "Open saved project"
              ),
              actionButton(
                "project_save_toolbar",
                label = NULL,
                icon = icon("save"),
                title = "Save current project",
                class = "btn-primary"
              )
            )
          )
        ),
        div(
          class = "subtle",
          textOutput("project_path_status", inline = TRUE)
        )
      )
    )
  ),

  div(class="science-rule", "ML finds patterns  →  Consensus prioritizes  →  nlmixr2 formally tests  →  Scientist decides"),

  fluidRow(
    column(3, div(class="phase-card", div(class="phase-number", "Phase 1"), div(class="phase-title", "Project / Cohort"), p(class="subtle", "PopPK event data, mapping, cohort viewer, validation scenarios."))),
    column(3, div(class="phase-card", div(class="phase-number", "Phase 2"), div(class="phase-title", "Classical PopPK"), p(class="subtle", "Base model, IIV/RUV, GOF, VPC, SCM, bootstrap, NPDE, qualification, ETA export."))),
    column(3, div(class="phase-card", div(class="phase-number", "Phase 3"), div(class="phase-title", "AI Integration"), p(class="subtle", "XGBoost, SHAP, SGNN V3.0.1, consensus, specification, NLME refit, qualification."))),
    column(3, div(class="phase-card", div(class="phase-number", "Phase 4"), div(class="phase-title", "Comparison / Report"), p(class="subtle", "Classical vs AI-informed evidence with scientist review and export.")))
  ),
  br(),

  div(
    class = "workspace-tabs",
    tabsetPanel(
      id = "workspace",

      tabPanel(
      "1 Project / Cohort",

      shiny::div(
        class = "section-card",
        shiny::div(
          style = "display:flex; justify-content:space-between; align-items:center; gap:16px; flex-wrap:wrap;",
          shiny::div(
            shiny::tags$b("Accumulated Project Report"),
            shiny::div(
              class = "subtle",
              "Download the latest saved results and supporting project documents as one ZIP archive."
            )
          ),
          project_report_download_ui("report_project")
        )
      ),

      div(
        class = "section-card",
        h4("Project / cohort setup path"),
        div(
          class = "stepbar",
          actionLink(
            "goto_project_inspect",
            "01 Inspect Data",
            class = "step active project-step-nav",
            onclick = "
              document.querySelectorAll('.project-step-nav')
                .forEach(function(x){x.classList.remove('active');});
              this.classList.add('active');
              setTimeout(function(){
                var el = document.getElementById('project_stage_tabs');
                if (el) {
                  el.scrollIntoView({
                    behavior: 'smooth',
                    block: 'start'
                  });
                }
              }, 100);
            "
          ),
          actionLink(
            "goto_project_checkout",
            "02 Data Checkout",
            class = "step project-step-nav",
            onclick = "
              document.querySelectorAll('.project-step-nav')
                .forEach(function(x){x.classList.remove('active');});
              this.classList.add('active');
              setTimeout(function(){
                var el = document.getElementById('project_stage_tabs');
                if (el) {
                  el.scrollIntoView({
                    behavior: 'smooth',
                    block: 'start'
                  });
                }
              }, 100);
            "
          ),
          actionLink(
            "goto_project_model",
            "03 Model Setup",
            class = "step project-step-nav",
            onclick = "
              document.querySelectorAll('.project-step-nav')
                .forEach(function(x){x.classList.remove('active');});
              this.classList.add('active');
              setTimeout(function(){
                var el = document.getElementById('project_stage_tabs');
                if (el) {
                  el.scrollIntoView({
                    behavior: 'smooth',
                    block: 'start'
                  });
                }
              }, 100);
            "
          )
        ),
        p(
          class="subtle",
          "Project / Cohort owns dataset inspection, data checkout, and model setup. Model fitting begins in Classical PopPK."
        )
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
                p(class="subtle", "Frozen synthetic scenarios stay read-only. The longitudinal PopPK representation and the subject-level oracle AI representation remain separate assets.")
              )
            )
          ),
          custom_cohort_ui("custom_cohort")
        )
      ),
      tabsetPanel(
    id = "project_stage_tabs",
    selected = "01 Inspect Data",
    tabPanel(
      "01 Inspect Data",
      uiOutput("inspect_ui")
    ),
    data_checkout_ui("data_checkout"),
    model_setup_ui("model_setup")
  )
    ),

    shiny::tabPanel(
      "2 Classical PopPK",

      shiny::div(
        class = "section-card",
        shiny::div(
          style = "display:flex; justify-content:space-between; align-items:center; gap:16px; flex-wrap:wrap;",
          shiny::div(
            shiny::tags$b("Accumulated Project Report"),
            shiny::div(
              class = "subtle",
              "Download the latest saved results and supporting project documents as one ZIP archive."
            )
          ),
          project_report_download_ui("report_classical")
        )
      ),

      classical_poppk_ui("classical_poppk")
    ),

    tabPanel(
      "3 AI Integration",

      shiny::div(
        class = "section-card",
        shiny::div(
          style = "display:flex; justify-content:space-between; align-items:center; gap:16px; flex-wrap:wrap;",
          shiny::div(
            shiny::tags$b("Accumulated Project Report"),
            shiny::div(
              class = "subtle",
              "Download the latest saved results and supporting project documents as one ZIP archive."
            )
          ),
          project_report_download_ui("report_ai")
        )
      ),

      div(class="section-card",
        fluidRow(
          column(5, h4("AI project"), selectInput("ai_project", "Existing validated/project result set", choices = character(0))),
          column(7, h4("Data boundary"), div(class="clinical-note", tags$b("Required separation"), tags$br(), "The AI stages consume one-row-per-subject ETA + covariate data. They do not consume longitudinal PopPK event rows directly."))
        ),
        div(
          class="stepbar",
          span(class="step ai", "AI01 Dataset"), span(class="step ai", "AI02 XGBoost"), span(class="step ai", "AI03 SHAP"),
          span(class="step ai", "AI04 SGNN V3.0.1"), span(class="step ai", "AI05 Consensus"), span(class="step ai", "AI06 Specification"),
          span(class="step ai", "AI07 NLME Refit"), span(class="step ai", "AI08 Qualification"), span(class="step ai", "AI09 Comparison")
        )
      ),
      div(class="section-card", h4("AI workflow status"), DTOutput("ai_status_table")),
      div(class="section-card",
        tabsetPanel(
          tabPanel("Consensus", br(), uiOutput("consensus_table_selector"), DTOutput("consensus_preview")),
          tabPanel("AI07 NLME Refit", br(), uiOutput("ai07_table_selector"), DTOutput("ai07_table_preview"), br(), DTOutput("ai07_manifest")),
          tabPanel(
            "AI08 Qualification", br(),
            fluidRow(column(6, uiOutput("ai08_table_selector")), column(6, uiOutput("ai08_figure_selector"))),
            DTOutput("ai08_table_preview"),
            br(), imageOutput("ai08_figure", height="520px")
          ),
          tabPanel(
            "AI09 Final Comparison", br(),
            fluidRow(column(6, uiOutput("ai09_table_selector")), column(6, uiOutput("ai09_figure_selector"))),
            DTOutput("ai09_table_preview"),
            br(), imageOutput("ai09_figure", height="520px")
          )
        )
      )
    ),

    tabPanel(
      "4 Comparison / Reporting",

      shiny::div(
        class = "section-card",
        shiny::div(
          style = "display:flex; justify-content:space-between; align-items:center; gap:16px; flex-wrap:wrap;",
          shiny::div(
            shiny::tags$b("Accumulated Project Report"),
            shiny::div(
              class = "subtle",
              "Download the latest saved results and supporting project documents as one ZIP archive."
            )
          ),
          project_report_download_ui("report_comparison")
        )
      ),

      fluidRow(
        column(4, div(class="section-card", div(class="metric-title", "Current AI09 decision"), div(class="metric-value", textOutput("ai09_decision")))),
        column(
          4,
          div(
            class="section-card",
            div(class="metric-title", "Classical NPDE"),
            div(
              class="metric-value",
              textOutput("classical_npde_status")
            ),
            p(
              class="subtle",
              "Current classical qualification status read from the validated NPDE backend."
            )
          )
        ),
        column(4, div(class="section-card", div(class="metric-title", "Classical bootstrap target"), div(class="metric-value", textOutput("classical_bootstrap_target"))))
      ),
      div(class="section-card",
        h4("Qualification parity"),
        tags$ul(
          tags$li(
            "Classical NPDE is now validated and can be surfaced alongside AI NPDE."
          ),
          tags$li(
            "Use a project-level bootstrap setting (100 / 200 / 500 / 1000) for future runs while preserving the actual replicate count used by completed runs."
          ),
          tags$li(
            "Preserve historical AI09 provenance rather than silently rewriting the original comparison checkpoint."
          ),
          tags$li(
            "Compare only independently qualified models; AI preference must not imply the classical model failed."
          ),
          tags$li(
            "Keep scientist review explicit before final model acceptance."
          )
        )
      ),
      div(class="section-card",
        h4("Integrated project paths"),
        verbatimTextOutput("integration_paths"),
        p(class="subtle", "The v0.5 shell reads sibling validated result directories in place. Large bootstrap/VPC artifacts are not duplicated into this app folder.")
      ),
      div(class="section-card",
        h4("Reporting / export direction"),
        p("Deterministic result tables, figures, settings, stage status, and provenance should be exported first. A future reporting assistant can summarize those structured outputs but should not change model code or final covariate decisions."),
        status_badge("Deterministic workflow first", "status-pass")
      )
    )
    )
  )
)

server <- function(input, output, session) {

  # ==========================================================
  # Accumulated Project Report downloads
  #
  # All four top-level tabs use the same project-level report
  # builder. The ZIP reflects the latest saved project state.
  # ==========================================================

  project_report_download_server(
    "report_project",
    app_root = APP_ROOT,
    project_name_reactive = shiny::reactive({
      input$project_name
    })
  )

  project_report_download_server(
    "report_classical",
    app_root = APP_ROOT,
    project_name_reactive = shiny::reactive({
      input$project_name
    })
  )

  project_report_download_server(
    "report_ai",
    app_root = APP_ROOT,
    project_name_reactive = shiny::reactive({
      input$project_name
    })
  )

  project_report_download_server(
    "report_comparison",
    app_root = APP_ROOT,
    project_name_reactive = shiny::reactive({
      input$project_name
    })
  )


  # ----------------------------------------------------------
  # Classical PopPK
  # Protected Stage 01 integration shell
  # ----------------------------------------------------------

  classical_poppk_server(
    "classical_poppk",

    app_root = APP_ROOT,

    data_reactive = reactive({
      state$data
    }),

    dataset_name_reactive = reactive({
      state$dataset_name
    }),

    project_name_reactive = reactive({
      input$project_name
    }),

    mapping_reactive = reactive({

      list(
        id =
          input$id_column %||% "ID",

        time =
          input$time_column %||% "TIME",

        dv =
          input$dv_column %||% "DV",

        amt =
          input$amt_column %||% "AMT",

        evid =
          input$evid_column %||% "EVID",

        cmt =
          input$cmt_column %||% "CMT",

        mdv =
          input$mdv_column %||% "MDV"
      )
    })
  )



  # ==========================================================
  # PROJECT / COHORT TOP NAVIGATION
  # ==========================================================

  observeEvent(
    input$goto_project_inspect,
    {
      updateTabsetPanel(
        session,
        "project_stage_tabs",
        selected = "01 Inspect Data"
      )
    }
  )

  observeEvent(
    input$goto_project_checkout,
    {
      updateTabsetPanel(
        session,
        "project_stage_tabs",
        selected = "02 Data Checkout"
      )
    }
  )

  observeEvent(
    input$goto_project_model,
    {
      updateTabsetPanel(
        session,
        "project_stage_tabs",
        selected = "03 Model Setup"
      )
    }
  )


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

  # --------------------------------------------------------
  # Custom synthetic cohort integration
  # --------------------------------------------------------

  # --------------------------------------------------------
  # Data Checkout integration
  # --------------------------------------------------------

  # --------------------------------------------------------
  # Model Setup integration
  # --------------------------------------------------------

  model_setup_result <- model_setup_server(
    "model_setup",
    source_data = reactive(state$data),
    dataset_name = reactive({
      x <- state$dataset_name
      if (is.null(x)) "" else x
    }),
    source_path = reactive({
      x <- state$source_path
      if (is.null(x)) "" else x
    }),
    project_name = reactive({
      x <- input$project_name
      if (is.null(x)) "" else x
    }),
    app_root = APP_ROOT
  )


  data_checkout_result <- data_checkout_server(
    "data_checkout",
    source_data = reactive(state$data),
    project_name = reactive({
      x <- input$project_name
      if (is.null(x)) "" else x
    }),
    app_root = APP_ROOT
  )

  observeEvent(
    data_checkout_result(),
    {
      x <- data_checkout_result()
      req(!is.null(x), x$dataset_path)

      # Promote the checked-out dataset without destroying the
      # current project association.
      state$data <- x$data
      state$dataset_name <- paste0(
        "Checked-out analysis dataset - ",
        basename(x$output_dir)
      )
      state$source_type <- "data_checkout"
      state$scenario_id <- "checked_out"
      state$source_path <- x$dataset_path
      state$dataset_file <- x$dataset_path
      state$stage <- NULL
      state$bundle_path <- NULL
      state$log <- paste(
        state$log,
        paste0("Data Checkout complete: ", x$output_dir),
        sep = "\n"
      )

      showNotification(
        paste(
          "Data Checkout complete. Analysis dataset loaded from",
          x$output_dir
        ),
        type = "message",
        duration = 8
      )
    },
    ignoreInit = TRUE
  )

  observeEvent(input$continue_checkout, {
    updateTabsetPanel(
      session,
      "project_cohort_stage",
      selected = "Data Checkout"
    )
  })


  custom_cohort_result <- custom_cohort_server(
    "custom_cohort",
    app_root = APP_ROOT,
    project_name = shiny::reactive(input$project_name)
  )

  observeEvent(
    custom_cohort_result(),
    {

      x <- custom_cohort_result()

      req(
        !is.null(x),
        x$dataset_path
      )

      load_data(
        path = x$dataset_path,
        display_name = paste0(
          "Custom synthetic cohort — ",
          basename(x$output_dir)
        ),
        source_type = "custom_cohort",
        scenario_id = "custom_generated"
      )

      showNotification(
        paste(
          "Custom cohort generated and loaded:",
          basename(x$output_dir)
        ),
        type = "message"
      )
    },
    ignoreInit = TRUE
  )


  # --------------------------------------------------------
  # Project file toolbar: New / Open / Save
  # --------------------------------------------------------

  list_saved_projects <- function() {
    root <- file.path(APP_ROOT, "projects")
    if (!dir.exists(root)) return(character(0))

    dirs <- list.dirs(
      root,
      recursive = FALSE,
      full.names = TRUE
    )

    dirs <- dirs[
      file.exists(
        file.path(
          dirs,
          "config",
          "project.yml"
        )
      )
    ]

    if (!length(dirs)) return(character(0))

    labels <- basename(dirs)
    stats::setNames(labels, labels)
  }

  output$project_path_status <- renderText({
    if (!is.null(state$project_root) && nzchar(state$project_root)) {
      paste0("Saved project: ", state$project_root)
    } else {
      "Not saved to a project folder yet."
    }
  })

  observeEvent(input$project_new, {
    state$data <- NULL
    state$dataset_name <- NULL
    state$source_type <- NULL
    state$scenario_id <- NULL
    state$source_path <- NULL
    state$project_root <- NULL
    state$dataset_file <- NULL
    state$config_path <- NULL
    state$stage <- NULL
    state$bundle_path <- NULL
    state$log <- "New project created. Load or generate a cohort to continue."

    updateTextInput(
      session,
      "project_name",
      value = "new_project"
    )

    showNotification(
      "New project created. Choose a dataset source or create a custom cohort.",
      type = "message"
    )
  })

  observeEvent(input$project_open, {
    choices <- list_saved_projects()

    if (!length(choices)) {
      showNotification(
        paste0(
          "No saved projects were found under ",
          file.path(APP_ROOT, "projects")
        ),
        type = "warning"
      )
      return()
    }

    showModal(
      modalDialog(
        title = "Open project",
        selectInput(
          "project_open_choice",
          "Saved project",
          choices = choices,
          selected = choices[[1]]
        ),
        p(
          class = "subtle",
          paste0(
            "Project library: ",
            file.path(APP_ROOT, "projects")
          )
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(
            "project_open_confirm",
            "Open",
            class = "btn-primary"
          )
        ),
        easyClose = TRUE
      )
    )
  })

  observeEvent(input$project_open_confirm, {
    req(input$project_open_choice)

    tryCatch({
      project_root <- file.path(
        APP_ROOT,
        "projects",
        input$project_open_choice
      )

      config_path <- file.path(
        project_root,
        "config",
        "project.yml"
      )

      if (!file.exists(config_path)) {
        stop("Project config not found: ", config_path)
      }

      cfg <- yaml::read_yaml(config_path)

      dataset_path <- cfg$input$dataset_file %||% ""

      if (!nzchar(dataset_path) || !file.exists(dataset_path)) {
        fallback <- file.path(
          project_root,
          "input",
          "original_dataset.csv"
        )
        if (!file.exists(fallback)) {
          stop("Saved project dataset was not found.")
        }
        dataset_path <- fallback
      }

      load_data(
        path = dataset_path,
        display_name = paste0(
          "Saved project - ",
          basename(project_root)
        ),
        source_type = "saved_project",
        scenario_id = cfg$scenario %||% "saved_project"
      )

      state$project_root <- normalizePath(
        project_root,
        winslash = "/",
        mustWork = TRUE
      )
      state$dataset_file <- normalizePath(
        dataset_path,
        winslash = "/",
        mustWork = TRUE
      )
      state$config_path <- normalizePath(
        config_path,
        winslash = "/",
        mustWork = TRUE
      )
      state$log <- paste0(
        "Opened project: ",
        state$project_root
      )

      updateTextInput(
        session,
        "project_name",
        value = cfg$project$name %||% basename(project_root)
      )

      updateTabsetPanel(
        session,
        "workspace",
        selected = "1 Project / Cohort"
      )

      session$onFlushed(
        function() {
          mapping <- cfg$mapping %||% list()

          mapping_inputs <- c(
            study_id = "study_column",
            site_id = "site_column",
            subjid = "subjid_column",
            usubjid = "usubjid_column",
            armcd = "armcd_column",
            arm = "arm_column",
            id = "id_column",
            day = "day_column",
            nominal_time = "nomtime_column",
            time = "time_column",
            tad = "tad_column",
            dose_sequence = "doseseq_column",
            datetime = "datetime_column",
            dv = "dv_column",
            amt = "amt_column",
            evid = "evid_column",
            cmt = "cmt_column",
            mdv = "mdv_column",
            occasion = "occasion_column",
            route = "route_column",
            dose_level = "dose_level_column",
            source = "source_column"
          )

          for (nm in names(mapping_inputs)) {
            value <- mapping[[nm]] %||% ""
            updateSelectInput(
              session,
              mapping_inputs[[nm]],
              selected = value
            )
          }

          covs <- cfg$covariates %||% list()

          updateSelectizeInput(
            session,
            "continuous_covariates",
            selected = unlist(covs$continuous %||% list()),
            server = FALSE
          )

          updateSelectizeInput(
            session,
            "categorical_covariates",
            selected = unlist(covs$categorical %||% list()),
            server = FALSE
          )

          updateSelectizeInput(
            session,
            "excluded_columns",
            selected = unlist(covs$excluded %||% list()),
            server = FALSE
          )
        },
        once = TRUE
      )

      removeModal()

      showNotification(
        paste0(
          "Opened project: ",
          basename(project_root)
        ),
        type = "message"
      )

    }, error = function(e) {
      showNotification(
        conditionMessage(e),
        type = "error",
        duration = NULL
      )
    })
  })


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
          column(4, actionButton("continue_checkout", "Continue to Data Checkout", class="btn-primary"))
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

  observeEvent(list(input$save_project, input$project_save_toolbar), {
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

  output$custom_spec_status <- renderText("Custom cohort specification capture is available; generation is not yet connected in v0.5.")

  # ---- v0.5 integrated classical + AI results shell ----
  paths <- integration_paths(APP_ROOT)

  observe({
    projects <- list_ai_projects(paths$ai_app_root)
    choices <- if (length(projects)) stats::setNames(projects, projects) else c("No projects detected" = "")
    selected <- if ("oral_ai_validation" %in% projects) "oral_ai_validation" else if (length(projects)) projects[[1]] else ""
    updateSelectInput(session, "ai_project", choices = choices, selected = selected)
  })

  ai_project_root <- reactive({
    if (!nzchar(paths$ai_app_root) || is.null(input$ai_project) || !nzchar(input$ai_project)) return("")
    file.path(paths$ai_app_root, "projects", input$ai_project)
  })

  output$classical_status_table <- renderDT({
    datatable(
      classical_status_table(paths$classical_root),
      rownames = FALSE,
      options = list(paging = FALSE, searching = FALSE, info = FALSE, scrollX = TRUE),
      class = "compact stripe hover"
    )
  })

  classical_selected_dir <- reactive({
    req(input$classical_stage_select)
    defs <- classical_stage_definitions()
    i <- match(input$classical_stage_select, defs$Stage)
    if (is.na(i)) return("")
    find_classical_stage_dir(paths$classical_root, defs$Pattern[[i]], defs$DetailPattern[[i]])
  })

  output$classical_stage_path <- renderText({
    p <- classical_selected_dir()
    if (nzchar(p)) p else "No matching result directory detected yet."
  })

  output$classical_stage_files <- renderDT({
    datatable(
      stage_manifest(classical_selected_dir()),
      rownames = FALSE,
      options = list(pageLength = 12, scrollX = TRUE),
      class = "compact stripe hover"
    )
  })

  observeEvent(input$save_integration_settings, {
    path <- save_integration_settings(APP_ROOT, input$classical_bootstrap_reps, 500L)
    project_copy <- ""
    if (!is.null(state$project_root) && nzchar(state$project_root) && dir.exists(file.path(state$project_root, "config"))) {
      project_copy <- file.path(state$project_root, "config", "integration_settings.yml")
      file.copy(path, project_copy, overwrite = TRUE)
    }
    msg <- if (nzchar(project_copy)) paste("v0.5 settings saved:", path, "Project copy:", project_copy, sep = "\n") else paste("v0.5 settings saved:", path)
    state$log <- paste(state$log, msg, sep = "\n")
    showNotification("v0.5 integration settings saved.", type = "message")
  })

  output$integration_settings_status <- renderText({
    path <- file.path(APP_ROOT, "config", "integration_settings.yml")
    if (file.exists(path)) paste("Current settings:", path) else "Settings not yet saved."
  })

  output$classical_smoke_status <- renderText({

    if (
      is.null(input$run_classical_smoke) ||
      input$run_classical_smoke < 1
    ) {
      return("Smoke test not run yet.")
    }

    x <- classical_integration_smoke(
      paths$classical_root
    )

    paste(
      paste0(
        ifelse(x$Pass, "PASS", "FAIL"),
        " — ",
        x$Check,
        ": ",
        x$Detail
      ),
      collapse = "\n"
    )
  })

  output$ai_status_table <- renderDT({
    datatable(
      ai_status_table(ai_project_root()),
      rownames = FALSE,
      options = list(paging = FALSE, searching = FALSE, info = FALSE, scrollX = TRUE),
      class = "compact stripe hover"
    )
  })

  build_selector <- function(output_id, input_id, root, label, preferred = character(0)) {
    output[[output_id]] <- renderUI({
      choices <- stage_table_choices(root())
      if (!length(choices)) return(div(class="clinical-note", paste(label, "tables not detected.")))
      selected <- choose_preferred_file(unname(choices), preferred)
      selectInput(input_id, label, choices = choices, selected = selected)
    })
  }

  consensus_root <- reactive(ai_stage_root(ai_project_root(), "05_Consensus"))
  ai07_root <- reactive(ai_stage_root(ai_project_root(), "07_AI_NLME_Refit"))
  ai08_root <- reactive(ai_stage_root(ai_project_root(), "08_AI_Model_Qualification"))
  ai09_root <- reactive(ai_stage_root(ai_project_root(), "09_Final_Comparison"))

  build_selector("consensus_table_selector", "consensus_table_file", consensus_root, "Consensus table", c("consensus", "final"))
  build_selector("ai07_table_selector", "ai07_table_file", ai07_root, "AI07 result table", c("candidate", "cumulative", "summary"))
  build_selector("ai08_table_selector", "ai08_table_file", ai08_root, "AI08 qualification table", c("ai08_fit_metrics", "ai08_gof_metrics", "ai08_bootstrap_500_summary"))
  build_selector("ai09_table_selector", "ai09_table_file", ai09_root, "AI09 comparison table", c("ai09_final_decision", "ai09_fit_criteria_comparison", "ai09_qualification_comparison"))

  output$consensus_preview <- renderDT({
    req(input$consensus_table_file)
    x <- safe_read_csv(input$consensus_table_file, n_max = 250)
    validate(need(!is.null(x), "Could not read selected consensus CSV."))
    datatable(x, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE), class="compact stripe hover")
  })

  output$ai07_table_preview <- renderDT({
    req(input$ai07_table_file)
    x <- safe_read_csv(input$ai07_table_file, n_max = 250)
    validate(need(!is.null(x), "Could not read selected AI07 CSV."))
    datatable(x, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE), class="compact stripe hover")
  })

  output$ai07_manifest <- renderDT({
    datatable(stage_manifest(ai07_root()), rownames=FALSE, options=list(pageLength=10, scrollX=TRUE), class="compact stripe hover")
  })

  output$ai08_table_preview <- renderDT({
    req(input$ai08_table_file)
    x <- safe_read_csv(input$ai08_table_file, n_max = 250)
    validate(need(!is.null(x), "Could not read selected AI08 CSV."))
    datatable(x, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE), class="compact stripe hover")
  })

  output$ai09_table_preview <- renderDT({
    req(input$ai09_table_file)
    x <- safe_read_csv(input$ai09_table_file, n_max = 250)
    validate(need(!is.null(x), "Could not read selected AI09 CSV."))
    datatable(x, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE), class="compact stripe hover")
  })

  output$ai08_figure_selector <- renderUI({
    choices <- stage_figure_choices(ai08_root())
    if (!length(choices)) return(div(class="clinical-note", "AI08 PNG figures not detected."))
    selectInput("ai08_figure_file", "AI08 figure", choices = choices)
  })

  output$ai09_figure_selector <- renderUI({
    choices <- stage_figure_choices(ai09_root())
    if (!length(choices)) return(div(class="clinical-note", "AI09 PNG figures not detected."))
    selectInput("ai09_figure_file", "AI09 figure", choices = choices)
  })

  output$ai08_figure <- renderImage({
    req(input$ai08_figure_file)
    validate(need(file.exists(input$ai08_figure_file), "Selected figure does not exist."))
    list(src = input$ai08_figure_file, contentType = "image/png", alt = basename(input$ai08_figure_file))
  }, deleteFile = FALSE)

  output$ai09_figure <- renderImage({
    req(input$ai09_figure_file)
    validate(need(file.exists(input$ai09_figure_file), "Selected figure does not exist."))
    list(src = input$ai09_figure_file, contentType = "image/png", alt = basename(input$ai09_figure_file))
  }, deleteFile = FALSE)

  output$ai09_decision <- renderText(
    read_ai09_decision(ai_project_root())
  )

  output$classical_bootstrap_target <- renderText(
    paste0(
      input$classical_bootstrap_reps %||% 100,
      " reps"
    )
  )

  output$classical_npde_status <- renderText(
    classical_npde_status(
      paths$classical_root
    )
  )

  output$classical_npde_summary <- renderText({

    st <- classical_npde_status(
      paths$classical_root
    )

    if (identical(st, "PASS")) {

      "PASS — validated classical NPDE backend detected."

    } else if (identical(st, "REVIEW")) {

      "REVIEW — NPDE outputs were detected but require review."

    } else if (identical(st, "FAIL")) {

      "FAIL — classical NPDE backend reports failure."

    } else {

      paste(
        "NOT DETECTED — expected",
        "Model_Validation/Oral_2CMT/08_Classical_NPDE"
      )
    }
  })

  output$integration_paths <- renderText({
    paste(
      paste0("Repository root: ", paths$repo_root),
      paste0("Classical source: ", if (nzchar(paths$classical_root)) paths$classical_root else "NOT DETECTED"),
      paste0("AI application source: ", if (nzchar(paths$ai_app_root)) paths$ai_app_root else "NOT DETECTED"),
      paste0("Selected AI project: ", if (nzchar(ai_project_root())) ai_project_root() else "NOT DETECTED"),
      paste0("Frozen validation library: ", if (nzchar(paths$validation_library)) paths$validation_library else "NOT DETECTED"),
      sep = "\n"
    )
  })

}

shinyApp(ui, server)
