from pathlib import Path
import sys

if len(sys.argv) != 2:
    raise SystemExit("Usage: python3 patch_app.py /path/to/app.R")

path = Path(sys.argv[1])
s = path.read_text()

# ------------------------------------------------------------
# 1. Source the Data Checkout module before UI construction.
# ------------------------------------------------------------
source_line = 'source(file.path(APP_ROOT, "R", "data_checkout.R"))'
if source_line not in s:
    anchors = [
        'source(file.path(APP_ROOT, "R", "custom_cohort_builder.R"))',
        'source(file.path(APP_ROOT, "R", "integration_results.R"))',
        'source(file.path(APP_ROOT, "R", "report_bundle.R"))',
        'source(file.path(APP_ROOT, "R", "stage_manager.R"))'
    ]
    for anchor in anchors:
        if anchor in s:
            s = s.replace(anchor, anchor + "\n" + source_line, 1)
            break
    else:
        raise RuntimeError("Could not find a source() anchor in app.R.")

# ------------------------------------------------------------
# 2. Build the Project / Cohort stage tabs around inspect_ui.
#    v0.5 did not yet contain a literal Data Checkout tab; it
#    only displayed Data Checkout as the next stage. This is why
#    the v1 installer could not find tabPanel(\"Data Checkout\").
# ------------------------------------------------------------
if 'data_checkout_ui("data_checkout")' not in s:
    inspect_marker = 'uiOutput("inspect_ui")'
    pos = s.find(inspect_marker)
    if pos < 0:
        raise RuntimeError(
            'Could not find uiOutput("inspect_ui") in app.R. '
            'No UI changes were written.'
        )

    replacement = '''tabsetPanel(
    id = "project_cohort_stage",
    selected = "01 Inspect Dataset",
    tabPanel(
      "01 Inspect Dataset",
      uiOutput("inspect_ui")
    ),
    data_checkout_ui("data_checkout"),
    tabPanel(
      "03 Model Setup",
      br(),
      div(
        class = "section-card",
        h4("03 Model Setup"),
        p(
          "Model Setup will use the checked-out analysis dataset produced by Data Checkout."
        ),
        p(
          class = "subtle",
          "This stage remains a placeholder until the Data Checkout workflow is approved."
        )
      )
    )
  )'''

    s = s[:pos] + replacement + s[pos + len(inspect_marker):]

# ------------------------------------------------------------
# 3. Turn the old disabled Inspect -> Checkout button into a
#    working navigation button when that placeholder is present.
# ------------------------------------------------------------
s = s.replace(
    'actionButton("continue_checkout", "Continue to Data Checkout (next build)", disabled="disabled")',
    'actionButton("continue_checkout", "Continue to Data Checkout", class="btn-primary")'
)
s = s.replace(
    'actionButton("continue_checkout", "Continue to Data Checkout (next build)", disabled = "disabled")',
    'actionButton("continue_checkout", "Continue to Data Checkout", class = "btn-primary")'
)

# ------------------------------------------------------------
# 4. Wire the module server to the currently inspected dataset.
#    Do NOT call load_data() here because load_data() resets the
#    saved-project state. Instead promote the checked-out dataset
#    directly while preserving the current project association.
# ------------------------------------------------------------
if "data_checkout_result <- data_checkout_server" not in s:
    anchors = [
        '  custom_cohort_result <- custom_cohort_server',
        '  observeEvent(input$inspect_upload, {'
    ]
    pos = -1
    for anchor in anchors:
        pos = s.find(anchor)
        if pos >= 0:
            break
    if pos < 0:
        raise RuntimeError(
            "Could not find a safe server insertion anchor in app.R."
        )

    server_code = '''  # --------------------------------------------------------
  # Data Checkout integration
  # --------------------------------------------------------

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
        sep = "\\n"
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


'''
    s = s[:pos] + server_code + s[pos:]

path.write_text(s)
print("Data Checkout v1.1 wired into app.R")
