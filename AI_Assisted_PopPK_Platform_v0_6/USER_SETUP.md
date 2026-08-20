# AI-Assisted PopPK Platform v0.6

## Recommended Start

1. Open the application folder in Posit Workbench / JupyterLab.
2. Open `Launch_AI_Assisted_PopPK_Platform_v0_6.ipynb`.
3. Select **Run All**.
4. Allow first-time environment setup to complete.
5. Open the **AI-Assisted PopPK Platform** button displayed at the end.

The first run may take several minutes while R and Python dependencies are prepared.

## Manual Start

From the application directory, run in R:

    source("setup_environment.R")

After first-time setup, restart the R session and run:

    source("run_app.R")

## Notes

- Six frozen validation examples are bundled with the application.
- Runtime analyses are written under `projects/`.
- XGBoost, SHAP, and SGNN use an application-local Python environment.
- NONMEM output is an interoperability template only.
- NONMEM is not executed or validated by this application.
