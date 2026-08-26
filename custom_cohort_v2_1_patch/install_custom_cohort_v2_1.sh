#!/usr/bin/env bash
set -euo pipefail

APP_ROOT="${1:-/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_5}"
PATCH_ROOT="$(cd "$(dirname "$0")" && pwd)"
STAMP="$(date +%Y%m%d_%H%M%S)"

if [ ! -d "$APP_ROOT" ]; then
  echo "ERROR: app root not found: $APP_ROOT" >&2
  exit 1
fi

if [ ! -f "$APP_ROOT/app.R" ]; then
  echo "ERROR: app.R not found under: $APP_ROOT" >&2
  exit 1
fi

mkdir -p "$APP_ROOT/R"

if [ -f "$APP_ROOT/R/custom_cohort_builder.R" ]; then
  cp "$APP_ROOT/R/custom_cohort_builder.R" \
     "$APP_ROOT/R/custom_cohort_builder.R.pre_v2_1_${STAMP}"
fi

cp "$APP_ROOT/app.R" "$APP_ROOT/app.R.pre_custom_cohort_v2_1_${STAMP}"
cp "$PATCH_ROOT/R/custom_cohort_builder.R" "$APP_ROOT/R/custom_cohort_builder.R"
python3 "$PATCH_ROOT/patch_app.py" "$APP_ROOT/app.R"

echo
echo "--- Parsing replacement module and app.R ---"
cd "$APP_ROOT"
Rscript -e "parse(file='R/custom_cohort_builder.R'); parse(file='app.R'); cat('\nCUSTOM COHORT v2.1 PARSE: PASS\n')"

echo
echo "--- Running backend smoke test ---"
Rscript -e "source('R/custom_cohort_builder.R'); x <- custom_cohort_backend_smoke(); print(x); cat('\nCUSTOM COHORT v2.1 BACKEND:', if (all(x\$PASS)) 'PASS' else 'FAIL', '\n'); if (!all(x\$PASS)) quit(status=1)"

echo
echo "INSTALL COMPLETE"
echo "App root: $APP_ROOT"
echo "Module:   $APP_ROOT/R/custom_cohort_builder.R"
echo "Launch with:"
echo "  Rscript run_app.R"
