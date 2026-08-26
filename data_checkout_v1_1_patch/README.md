# Data Checkout v1.1 patch

This patch fixes the v1 installer assumption that `app.R` already contained a literal `tabPanel("Data Checkout")`.

The current v0.5 app exposes Data Checkout as the next workflow stage but does not yet contain that tab. v1.1 therefore wraps the existing `inspect_ui` in a Project / Cohort stage tabset and inserts:

- `01 Inspect Dataset`
- `Data Checkout`
- `03 Model Setup` placeholder

It also wires `data_checkout_server()` to the active inspected dataset and preserves the current project association when a checkout is applied.

## Install

```bash
cd /home/aduong/AI-integrated-PopPK-model
unzip -o data_checkout_v1_1_patch.zip
bash data_checkout_v1_1_patch/install_data_checkout_v1_1.sh
```

Expected final checks:

```text
DATA CHECKOUT v1.1 PARSE: PASS
DATA CHECKOUT v1.1 BACKEND: PASS
INSTALL COMPLETE
```
