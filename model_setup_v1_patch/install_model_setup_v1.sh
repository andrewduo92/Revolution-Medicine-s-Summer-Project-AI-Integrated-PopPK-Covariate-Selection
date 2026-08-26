#!/usr/bin/env bash
set -e

ROOT="${1:-/home/aduong/AI-integrated-PopPK-model}"
APP="$ROOT/Model_Validation_App_v0_5"
PATCH_DIR="$(cd "$(dirname "$0")" && pwd)"
STAMP=$(date +%Y%m%d_%H%M%S)

if [ ! -f "$APP/app.R" ]; then
  echo "ERROR: app.R not found under $APP"
  exit 1
fi

cd "$APP"

echo "Backing up current app..."
cp app.R "app.R.pre_model_setup_v1_${STAMP}"
if [ -f R/model_setup.R ]; then
  cp R/model_setup.R "R/model_setup.R.pre_v1_${STAMP}"
fi

echo "Installing Model Setup module..."
cp "$PATCH_DIR/R/model_setup.R" R/model_setup.R

echo "Patching app.R..."
python3 "$PATCH_DIR/patch_app.py" "$APP/app.R"

echo
echo "Running R parse checks..."
Rscript -e "parse(file='R/model_setup.R'); parse(file='app.R'); cat('\nMODEL SETUP v1 PARSE: PASS\n')"

echo
echo "Running Model Setup backend smoke test..."
Rscript -e "source('R/model_setup.R'); x <- model_setup_backend_smoke(); print(x); cat('\nMODEL SETUP v1 BACKEND:', if (all(x\$PASS)) 'PASS' else 'FAIL', '\n'); if (!all(x\$PASS)) quit(status=1)"

echo
echo "INSTALL COMPLETE"
echo "Backup: $APP/app.R.pre_model_setup_v1_${STAMP}"
