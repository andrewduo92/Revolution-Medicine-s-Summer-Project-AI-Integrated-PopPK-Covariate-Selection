# Data Checkout v1 Patch

Target app:
`/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_5`

## Purpose

Data Checkout converts the currently inspected longitudinal PopPK dataset into a documented analysis dataset without overwriting the source.

Expected structural columns include:
`STUDYID, SITEID, SUBJID, USUBJID, ARM, ID, DAY, NOMTIME, TIME, TAD, DOSESEQ, DV, AMT, EVID, CMT, MDV, ROUTE, DOSE_LEVEL, SOURCE`, plus covariates.

## Features

- Dataset summary and distribution viewer
- Continuous and categorical summaries
- Missingness summary
- PopPK-specific data quality checks
- Subject exclusion rules (e.g. SEX == 0, AGE > 90, ARM == 2)
- AND / OR subject rule logic
- Record exclusion rules (e.g. TIME > 24)
- Choice to exclude matching records or entire subjects
- Optional protection of dose records from record-only filters
- Remove non-core covariates from the analysis dataset
- Before / after counts and distribution comparison
- Exclusion audit trail
- Non-destructive save of checked-out dataset, rules, summary, and audit
- Automatically loads the checked-out CSV as the active dataset for the next Model Setup stage

## Saved output

With a working project name:
`Model_Validation_App_v0_5/projects/<project_name>/checkout/checkout_YYYYMMDD_HHMMSS/`

Without a project name:
`Model_Validation_App_v0_5/generated_checkouts/checkout_YYYYMMDD_HHMMSS/`

Files:
- `checked_out_dataset.csv`
- `checkout_rules.yml`
- `checkout_summary.csv`
- `exclusion_audit.csv`
- `excluded_covariates.csv`

## Install

Upload the ZIP to:
`/home/aduong/AI-integrated-PopPK-model/`

Then:

```bash
cd /home/aduong/AI-integrated-PopPK-model
unzip -o data_checkout_v1_patch.zip
bash data_checkout_v1_patch/install_data_checkout_v1.sh
```

Expected final output:

```text
DATA CHECKOUT v1 PARSE: PASS
DATA CHECKOUT v1 BACKEND: PASS
INSTALL COMPLETE
```
