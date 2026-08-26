#!/usr/bin/env bash
set -e

REPO="/home/aduong/AI-integrated-PopPK-model"
APP="$REPO/Model_Validation_App_v0_5"
PATCH_DIR="$(cd "$(dirname "$0")" && pwd)"
STAMP="$(date +%Y%m%d_%H%M%S)"

cd "$APP"
cp app.R "app.R.pre_classical_poppk_v1_${STAMP}"
cp "$PATCH_DIR/R/classical_poppk.R" "$APP/R/classical_poppk.R"

python3 - <<'PY'
from pathlib import Path

path = Path("app.R")
s = path.read_text()

source_line = 'source(file.path(APP_ROOT, "R", "classical_poppk.R"))'
if source_line not in s:
    anchors = [
        'source(file.path(APP_ROOT, "R", "model_setup.R"))',
        'source(file.path(APP_ROOT, "R", "data_checkout.R"))',
        'source(file.path(APP_ROOT, "R", "integration_results.R"))'
    ]
    for a in anchors:
        if a in s:
            s = s.replace(a, a + "\n" + source_line, 1)
            break
    else:
        raise RuntimeError("Could not find source() anchor in app.R")

# Replace the top-level Classical PopPK tab with the module UI.
markers = ['"2 Classical PopPK"', '"Classical PopPK"']
marker_pos = -1
for marker in markers:
    marker_pos = s.find(marker)
    if marker_pos >= 0:
        break

if marker_pos < 0:
    raise RuntimeError("Could not find Classical PopPK tab label in app.R")

if 'classical_poppk_ui("classical_poppk")' not in s:
    tab_pos = s.rfind("tabPanel(", 0, marker_pos)
    if tab_pos < 0:
        raise RuntimeError("Could not find tabPanel containing Classical PopPK")
    if s[max(0, tab_pos-7):tab_pos] == "shiny::":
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
            if ch == "\n": comment = False
            continue
        if quote is not None:
            if escaped: escaped = False
            elif ch == "\\": escaped = True
            elif ch == quote: quote = None
            continue
        if ch == "#":
            comment = True
            continue
        if ch in ('"', "'"):
            quote = ch
            continue
        if ch == "(": depth += 1
        elif ch == ")":
            depth -= 1
            if depth == 0:
                end_pos = i + 1
                break
    if end_pos is None:
        raise RuntimeError("Could not determine end of Classical PopPK tabPanel")
    replacement = indent + 'tabPanel("2 Classical PopPK", classical_poppk_ui("classical_poppk"))'
    s = s[:line_start] + replacement + s[end_pos:]

# Wire server after load_data/state infrastructure is available.
if 'classical_poppk_server(' not in s:
    anchor = "  observeEvent(input$inspect_upload"
    pos = s.find(anchor)
    if pos < 0:
        raise RuntimeError("Could not find inspect_upload observer for server insertion")
    code = '''  # --------------------------------------------------------
  # Classical PopPK project-run integration
  # --------------------------------------------------------
  classical_poppk_result <- classical_poppk_server(
    "classical_poppk",
    app_root = APP_ROOT,
    data_reactive = reactive(state$data),
    project_name_reactive = reactive(input$project_name)
  )


'''
    s = s[:pos] + code + s[pos:]

path.write_text(s)
print("Patched app.R for Classical PopPK v1.")
PY

Rscript -e "parse(file='R/classical_poppk.R'); parse(file='app.R'); cat('\nCLASSICAL POPPK v1 PARSE: PASS\n')"
Rscript -e "source('R/classical_poppk.R'); x <- classical_poppk_backend_smoke(); print(x); cat('\nCLASSICAL POPPK v1 BACKEND:', if (all(x\$PASS)) 'PASS' else 'FAIL', '\n')"

echo "INSTALL COMPLETE"
