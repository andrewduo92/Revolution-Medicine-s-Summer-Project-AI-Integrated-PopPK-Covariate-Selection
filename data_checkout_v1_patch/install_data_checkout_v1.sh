#!/usr/bin/env bash
set -e

ROOT="/home/aduong/AI-integrated-PopPK-model"
APP="$ROOT/Model_Validation_App_v0_5"
PATCH_DIR="$ROOT/data_checkout_v1_patch"
STAMP=$(date +%Y%m%d_%H%M%S)

cd "$APP"

cp app.R "app.R.pre_data_checkout_v1_${STAMP}"
if [ -f R/data_checkout.R ]; then
  cp R/data_checkout.R "R/data_checkout.R.pre_v1_${STAMP}"
fi

cp "$PATCH_DIR/R/data_checkout.R" R/data_checkout.R

python3 - <<'PY'
from pathlib import Path

path = Path("app.R")
s = path.read_text()

source_line = 'source(file.path(APP_ROOT, "R", "data_checkout.R"))'
if source_line not in s:
    anchors = [
        'source(file.path(APP_ROOT, "R", "custom_cohort_builder.R"))',
        'source(file.path(APP_ROOT, "R", "integration_results.R"))',
        'source(file.path(APP_ROOT, "R", "report_bundle.R"))'
    ]
    for anchor in anchors:
        if anchor in s:
            s = s.replace(anchor, anchor + "\n" + source_line, 1)
            break
    else:
        raise RuntimeError("Could not find an app.R source() anchor.")

if 'data_checkout_ui("data_checkout")' not in s:
    marker_pos = s.find('"Data Checkout"')
    if marker_pos < 0:
        raise RuntimeError('Could not find the existing "Data Checkout" tab in app.R.')

    tab_pos = s.rfind("tabPanel(", 0, marker_pos)
    if tab_pos < 0:
        raise RuntimeError("Could not find tabPanel() for Data Checkout.")
    if s[max(0, tab_pos - 7):tab_pos] == "shiny::":
        tab_pos -= 7

    line_start = s.rfind("\n", 0, tab_pos) + 1
    indent = s[line_start:tab_pos]
    open_paren = s.find("(", tab_pos)
    depth = 0
    quote = None
    escaped = False
    comment = False
    end_pos = None

    for i in range(open_paren, len(s)):
        ch = s[i]
        if comment:
            if ch == "\n":
                comment = False
            continue
        if quote is not None:
            if escaped:
                escaped = False
            elif ch == "\\":
                escaped = True
            elif ch == quote:
                quote = None
            continue
        if ch == "#":
            comment = True
            continue
        if ch in ('"', "'"):
            quote = ch
            continue
        if ch == "(":
            depth += 1
        elif ch == ")":
            depth -= 1
            if depth == 0:
                end_pos = i + 1
                break

    if end_pos is None:
        raise RuntimeError("Could not find the end of the Data Checkout tabPanel().")

    replacement = indent + 'data_checkout_ui("data_checkout")'
    s = s[:line_start] + replacement + s[end_pos:]

if "data_checkout_result <- data_checkout_server" not in s:
    anchors = [
        '  custom_cohort_result <- custom_cohort_server',
        '  observeEvent(input$inspect_upload'
    ]
    pos = -1
    for anchor in anchors:
        pos = s.find(anchor)
        if pos >= 0:
            break
    if pos < 0:
        raise RuntimeError("Could not find a safe server insertion anchor in app.R.")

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

      load_data(
        path = x$dataset_path,
        display_name = paste0(
          "Checked-out analysis dataset — ",
          basename(x$output_dir)
        ),
        source_type = "data_checkout",
        scenario_id = "checked_out"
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


'''
    s = s[:pos] + server_code + s[pos:]

path.write_text(s)
print("Data Checkout v1 wired into app.R")
PY

Rscript -e "parse(file='R/data_checkout.R'); parse(file='app.R'); cat('\nDATA CHECKOUT v1 PARSE: PASS\n')"
Rscript -e "source('R/data_checkout.R'); x <- data_checkout_backend_smoke(); print(x); cat('\nDATA CHECKOUT v1 BACKEND:', if (all(x\$PASS)) 'PASS' else 'FAIL', '\n'); if (!all(x\$PASS)) quit(status=1)"

echo
echo "INSTALL COMPLETE"
echo "Backup: $APP/app.R.pre_data_checkout_v1_${STAMP}"
