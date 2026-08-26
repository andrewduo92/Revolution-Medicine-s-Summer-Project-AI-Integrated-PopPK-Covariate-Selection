#!/usr/bin/env bash
set -euo pipefail

PATCH_ROOT="$(cd "$(dirname "$0")" && pwd)"
APP_ROOT="${1:-/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_5}"
TARGET="$APP_ROOT/R/custom_cohort_builder.R"
APP_FILE="$APP_ROOT/app.R"
STAMP="$(date +%Y%m%d_%H%M%S)"

if [ ! -d "$APP_ROOT" ]; then
  echo "ERROR: app root not found: $APP_ROOT" >&2
  exit 1
fi

if [ ! -f "$APP_FILE" ]; then
  echo "ERROR: app.R not found: $APP_FILE" >&2
  exit 1
fi

if [ -f "$TARGET" ]; then
  cp "$TARGET" "$TARGET.pre_v2_$STAMP"
  echo "Backup created: $TARGET.pre_v2_$STAMP"
fi

cp "$PATCH_ROOT/R/custom_cohort_builder.R" "$TARGET"
echo "Installed: $TARGET"

if ! grep -q 'custom_cohort_builder.R' "$APP_FILE"; then
  echo "WARNING: app.R does not appear to source custom_cohort_builder.R" >&2
fi

if ! grep -q 'custom_cohort_server' "$APP_FILE"; then
  echo "WARNING: app.R does not appear to call custom_cohort_server" >&2
fi

cd "$APP_ROOT"

Rscript -e "parse(file='R/custom_cohort_builder.R'); parse(file='app.R'); cat('\\nCUSTOM COHORT V2 PARSE: PASS\\n')"

Rscript -e "source('R/custom_cohort_builder.R'); x <- custom_cohort_backend_smoke(); print(x); cat('\\nCUSTOM COHORT V2 BACKEND:', if (all(x\$PASS)) 'PASS' else 'FAIL', '\\n'); if (!all(x\$PASS)) quit(status=1)"

echo "Custom Cohort v2 installation and smoke test complete."
