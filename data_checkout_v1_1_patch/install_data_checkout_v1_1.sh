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
cp app.R "app.R.pre_data_checkout_v1_1_${STAMP}"
if [ -f R/data_checkout.R ]; then
  cp R/data_checkout.R "R/data_checkout.R.pre_v1_1_${STAMP}"
fi

echo "Installing Data Checkout module..."
cp "$PATCH_DIR/R/data_checkout.R" R/data_checkout.R

echo "Patching app.R..."
python3 "$PATCH_DIR/patch_app.py" "$APP/app.R"

echo
echo "Running R parse checks..."
Rscript -e "parse(file='R/data_checkout.R'); parse(file='app.R'); cat('\nDATA CHECKOUT v1.1 PARSE: PASS\n')"

echo
echo "Running Data Checkout backend smoke test..."
Rscript -e "source('R/data_checkout.R'); x <- data_checkout_backend_smoke(); print(x); cat('\nDATA CHECKOUT v1.1 BACKEND:', if (all(x\$PASS)) 'PASS' else 'FAIL', '\n'); if (!all(x\$PASS)) quit(status=1)"

echo
echo "INSTALL COMPLETE"
echo "Backup: $APP/app.R.pre_data_checkout_v1_1_${STAMP}"
