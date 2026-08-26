from pathlib import Path
import re
import sys

if len(sys.argv) != 2:
    raise SystemExit('Usage: python3 patch_app.py /path/to/Model_Validation_App_v0_5/app.R')

path = Path(sys.argv[1])
s = path.read_text()

if 'project_name = shiny::reactive(input$project_name)' in s:
    print('app.R already passes working project name into custom cohort module.')
    raise SystemExit(0)

patterns = [
    re.compile(
        r'custom_cohort_result\s*<-\s*custom_cohort_server\(\s*"custom_cohort"\s*,\s*app_root\s*=\s*APP_ROOT\s*\)',
        re.S,
    ),
    re.compile(
        r'custom_cohort_server\(\s*"custom_cohort"\s*,\s*app_root\s*=\s*APP_ROOT\s*\)',
        re.S,
    ),
]

replacement = '''custom_cohort_result <- custom_cohort_server(
    "custom_cohort",
    app_root = APP_ROOT,
    project_name = shiny::reactive(input$project_name)
  )'''

for i, pat in enumerate(patterns):
    m = pat.search(s)
    if not m:
        continue
    if i == 0:
        s = s[:m.start()] + replacement + s[m.end():]
    else:
        # Preserve surrounding assignment if the call alone was found.
        call_replacement = '''custom_cohort_server(
    "custom_cohort",
    app_root = APP_ROOT,
    project_name = shiny::reactive(input$project_name)
  )'''
        s = s[:m.start()] + call_replacement + s[m.end():]
    path.write_text(s)
    print('Patched app.R to pass Working project name into custom cohort module.')
    raise SystemExit(0)

raise SystemExit(
    'Could not find the custom_cohort_server() call in app.R. '
    'No changes were made to app.R.'
)
