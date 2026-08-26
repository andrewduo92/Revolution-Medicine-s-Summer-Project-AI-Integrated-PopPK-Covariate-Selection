from pathlib import Path
import sys

if len(sys.argv) != 2:
    raise SystemExit("Usage: python3 patch_app.py /path/to/app.R")

path = Path(sys.argv[1])
s = path.read_text()

# 1. Source Model Setup module.
source_line = 'source(file.path(APP_ROOT, "R", "model_setup.R"))'
if source_line not in s:
    anchors = [
        'source(file.path(APP_ROOT, "R", "data_checkout.R"))',
        'source(file.path(APP_ROOT, "R", "custom_cohort_builder.R"))',
        'source(file.path(APP_ROOT, "R", "integration_results.R"))'
    ]
    for anchor in anchors:
        if anchor in s:
            s = s.replace(anchor, anchor + "\n" + source_line, 1)
            break
    else:
        raise RuntimeError("Could not find a source() anchor in app.R.")

# 2. Replace the current 03 Model Setup placeholder tab.
if 'model_setup_ui("model_setup")' not in s:
    marker = 'h4("03 Model Setup")'
    marker_pos = s.find(marker)
    if marker_pos < 0:
        marker = '"03 Model Setup"'
        # Prefer a lower tabPanel occurrence after the Project/Cohort stage area.
        candidates = []
        start = 0
        while True:
            p = s.find(marker, start)
            if p < 0:
                break
            candidates.append(p)
            start = p + 1
        marker_pos = candidates[-1] if candidates else -1
    if marker_pos < 0:
        raise RuntimeError('Could not find the existing "03 Model Setup" placeholder in app.R.')

    tab_pos = s.rfind('tabPanel(', 0, marker_pos)
    if tab_pos < 0:
        tab_pos = s.rfind('shiny::tabPanel(', 0, marker_pos)
    if tab_pos < 0:
        raise RuntimeError('Could not locate the tabPanel containing 03 Model Setup.')
    if s[max(0, tab_pos-7):tab_pos] == 'shiny::':
        tab_pos -= 7

    line_start = s.rfind('\n', 0, tab_pos) + 1
    indent = s[line_start:tab_pos]
    open_paren = s.find('(', tab_pos)
    depth = 0
    quote = None
    escaped = False
    comment = False
    end_pos = None
    for i in range(open_paren, len(s)):
        ch = s[i]
        if comment:
            if ch == '\n':
                comment = False
            continue
        if quote is not None:
            if escaped:
                escaped = False
            elif ch == '\\':
                escaped = True
            elif ch == quote:
                quote = None
            continue
        if ch == '#':
            comment = True
            continue
        if ch in ('"', "'"):
            quote = ch
            continue
        if ch == '(':
            depth += 1
        elif ch == ')':
            depth -= 1
            if depth == 0:
                end_pos = i + 1
                break
    if end_pos is None:
        raise RuntimeError('Could not find the end of the 03 Model Setup tabPanel.')

    s = s[:line_start] + indent + 'model_setup_ui("model_setup")' + s[end_pos:]

# 3. Wire module server to the current active analysis dataset.
if 'model_setup_result <- model_setup_server' not in s:
    anchors = [
        '  data_checkout_result <- data_checkout_server',
        '  custom_cohort_result <- custom_cohort_server',
        '  observeEvent(input$inspect_upload, {'
    ]
    pos = -1
    for anchor in anchors:
        pos = s.find(anchor)
        if pos >= 0:
            break
    if pos < 0:
        raise RuntimeError('Could not find a safe server insertion anchor in app.R.')

    server_code = '''  # --------------------------------------------------------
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


'''
    s = s[:pos] + server_code + s[pos:]

path.write_text(s)
print("Model Setup v1 wired into app.R")
