#!/usr/bin/env bash
set -e

PROJECT_ROOT="${1:-/home/aduong/AI-integrated-PopPK-model}"
APP_ROOT="$PROJECT_ROOT/Model_Validation_App_v0_5"
PATCH_ROOT="$(cd "$(dirname "$0")" && pwd)"
STAMP="$(date +%Y%m%d_%H%M%S)"

if [ ! -f "$APP_ROOT/app.R" ]; then
  echo "ERROR: app.R not found under $APP_ROOT"
  exit 1
fi

if [ ! -f "$APP_ROOT/R/custom_cohort_builder.R" ]; then
  echo "ERROR: custom_cohort_builder.R not found under $APP_ROOT/R"
  exit 1
fi

echo "Backing up current files..."
cp "$APP_ROOT/app.R" "$APP_ROOT/app.R.pre_project_toolbar_$STAMP"
cp "$APP_ROOT/R/custom_cohort_builder.R" "$APP_ROOT/R/custom_cohort_builder.R.pre_v2_2_$STAMP"

echo "Installing Custom Cohort v2.2 module..."
cp "$PATCH_ROOT/R/custom_cohort_builder.R" "$APP_ROOT/R/custom_cohort_builder.R"

echo "Patching Project toolbar..."
python3 "$PATCH_ROOT/patch_app.py" "$APP_ROOT/app.R"

echo
echo "Running R parse checks..."
cd "$APP_ROOT"
Rscript -e "parse(file='R/custom_cohort_builder.R'); parse(file='app.R'); cat('\nCUSTOM COHORT v2.2 + PROJECT TOOLBAR PARSE: PASS\n')"

echo
echo "Running custom cohort backend smoke test..."
Rscript -e "source('R/custom_cohort_builder.R'); x <- custom_cohort_backend_smoke(); print(x); cat('\nCUSTOM COHORT v2.2 BACKEND:', if (all(x\$PASS)) 'PASS' else 'FAIL', '\n'); if (!all(x\$PASS)) quit(status=1)"

echo
echo "INSTALL COMPLETE"
echo "App root: $APP_ROOT"
echo "Project library: $APP_ROOT/projects"
