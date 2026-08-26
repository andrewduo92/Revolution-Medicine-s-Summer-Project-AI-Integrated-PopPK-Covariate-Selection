from pathlib import Path
import re
import sys

if len(sys.argv) != 2:
    raise SystemExit('Usage: python3 patch_app.py /path/to/Model_Validation_App_v0_5/app.R')

path = Path(sys.argv[1])
s = path.read_text()

# -----------------------------------------------------------------
# 1. Replace the simple Working project name field with file toolbar
# -----------------------------------------------------------------
if 'id="project-file-toolbar"' not in s:
    patterns = [
        re.compile(r'column\(4,\s*br\(\),\s*textInput\("project_name",\s*"Working project name",\s*value\s*=\s*"oral_ai_validation"\)\s*\)', re.S),
        re.compile(r'column\(4,\s*br\(\),\s*textInput\("project_name",\s*"Working project name"[^\)]*\)\s*\)', re.S),
    ]
    replacement = '''column(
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
    )'''
    for pat in patterns:
        m = pat.search(s)
        if m:
            s = s[:m.start()] + replacement + s[m.end():]
            break
    else:
        raise SystemExit('Could not find the Working project name UI block. No changes made.')

# -----------------------------------------------------------------
# 2. Make both the old in-page Save and toolbar Save call same logic
# -----------------------------------------------------------------
s = s.replace(
    'observeEvent(input$save_project, {',
    'observeEvent(list(input$save_project, input$project_save_toolbar), {',
    1,
)

# -----------------------------------------------------------------
# 3. Add New / Open project behavior before upload observer
# -----------------------------------------------------------------
if 'project_open_confirm' not in s:
    anchor = '  observeEvent(input$inspect_upload, {'
    pos = s.find(anchor)
    if pos < 0:
        raise SystemExit('Could not find inspect_upload observer for project toolbar insertion.')

    code = r'''  # --------------------------------------------------------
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


'''
    s = s[:pos] + code + s[pos:]

path.write_text(s)
print('Patched app.R project file toolbar.')
