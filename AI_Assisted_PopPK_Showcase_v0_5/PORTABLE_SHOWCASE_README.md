# AI-Assisted PopPK Platform — Portable Showcase

This folder is a portable showcase copy of the completed
Model Validation App v0.5 workflow.

It is designed for local use on macOS with R and VS Code.

## What is preserved

The bundle includes the completed `oral_ai_validation` project,
including:

- Classical PopPK workflow results
- Classical qualification outputs
- AI01 subject-level ETA/covariate dataset
- AI02 XGBoost results
- AI03 SHAP results
- AI04 SGNN V3 results
- AI05 consensus results
- AI06 scientist-selected covariates
- AI07 NLME candidate campaign
- Frozen AI07 M2 fit and model source
- AI08 M2 qualification
- AI09 final AI method comparison
- Comparison / Reporting read-only AI09 presentation

### Current frozen AI workflow result

The current showcase workflow froze:

- Model: M2
- Covariate relationship: LIVER_METS -> CL
- Form: BINARY_LEVEL
- Delta OBJF: 22.3463
- LRT p-value: 2.28e-06
- Delta AIC: 20.3463
- Delta BIC: 15.7952
- Development GOF: PASS
- AI08 disposition: QUALIFIED
- AI08 acceptable components: 6 / 6

M2 is the model selected for the completed workflow cycle.
This does not establish that unrun AI07 alternatives were inferior.

## First-time Mac setup

Open Terminal in this folder and run:

    Rscript setup_local_mac.R

This installs missing R packages, creates/configures a Python
environment, installs the Python scientific packages, rebases copied
Linux path metadata to the extracted Mac directory, and validates
the saved showcase outputs.

It does not rerun model fitting or machine-learning analyses.

## Launch

After setup:

    Rscript run_local.R

The Shiny application should open automatically in your web browser.

## VS Code

You can open this entire folder in VS Code and run the same commands
from the integrated Terminal.

An `.ipynb` notebook is not required to run the application.

## Important

The `.venv` from the Linux server is intentionally not distributed.
Python environments are operating-system specific and are recreated
locally on the Mac.

Saved Linux-generated RDS model objects are included for provenance
and display. New computational runs on macOS depend on successful
local installation of the nlmixr2/rxode2 toolchain.

The completed saved results can be reviewed without rerunning the
full workflow.
