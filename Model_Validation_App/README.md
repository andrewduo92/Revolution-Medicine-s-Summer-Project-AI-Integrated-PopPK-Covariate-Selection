# R Shiny PopPK Model Validation - Smoke Test Starter

This starter is intentionally limited to **Stage 00: Connectivity Smoke Test**.
It does not fit an nlmixr2 model yet.

The smoke test confirms that the application can:

1. accept a CSV PopPK dataset;
2. map ID, TIME, DV, AMT, and EVID fields;
3. create a persistent project directory;
4. save a YAML project configuration;
5. write standardized stage results;
6. show a small stage report and detailed tables in Shiny;
7. create a ChatGPT-ready ZIP review package.

## Install packages

Run once in R:

```r
install.packages(c("shiny", "yaml"))
```

## Run

Set the working directory to this folder, then:

```r
shiny::runApp()
```

or open `app.R` in RStudio/Posit and click **Run App**.

## Smoke-test sequence

1. Project name: `oral_reference_smoke_test`
2. Scenario: **Reference oral model**
3. Upload the reference oral CSV
4. Click **1. Inspect dataset**
5. Confirm mappings for ID, TIME, DV, and optionally AMT/EVID
6. Click **2. Save project**
7. Click **3. Run Stage 00 smoke test**
8. Confirm `STATUS: COMPLETE`
9. Review the Summary and Details tabs
10. Download the ChatGPT Review ZIP

The project will be written under:

```text
projects/<project_name>/
```

with `input/`, `config/`, `results/`, `logs/`, and `reports/` folders.

## Planned next validation stages

After Stage 00 passes, the application can add real stages in this order:

```text
01_Data_Setup
02_Base_Model
03_IIV_RUV
04_Parameter_Evaluation
05_GOF
06_ETA_Shrinkage
07_VPC
08_Bootstrap
09_SCM
10_Model_Qualification
```

The Reference Oral, High IIV, Nonlinear XOR, and Reduced N=50 scenarios are already represented in `config/scenarios.yml` so the same application can later run regression/stress tests across all four.

## Data-sharing note

The ChatGPT ZIP excludes the raw uploaded dataset by default. Keep that default for real clinical data unless your data-governance rules explicitly permit sharing the raw data externally.
