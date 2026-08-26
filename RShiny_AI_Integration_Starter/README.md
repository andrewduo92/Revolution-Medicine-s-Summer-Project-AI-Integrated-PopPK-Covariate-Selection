# R Shiny AI-Integrated PopPK Arm 2 Starter

This package is a starter implementation for the AI/ML arm of the PopPK application.

## Design

R Shiny is the application/orchestration layer. Python owns XGBoost, held-out SHAP,
and the SGNN V2.4 application wrapper. R owns project configuration and the future
nlmixr2 model-adapter layer.

The workflow is:

```text
Subject-level ETA + covariate dataset
        -> XGBoost
        -> held-out SHAP stability
        -> frozen SGNN V2.4
        -> revised consensus
        -> AI-informed PopPK candidate handoff
```

## Important SGNN principle

The validated V2.4 statistical method is **not rewritten inside Shiny**. The bundled
`sgnn_v24_generic_runner.py` generalizes only the application-facing data contract and
then calls the version-controlled frozen V2.4 core.

The application wrapper supports:

- arbitrary ETA target names;
- arbitrary continuous covariates;
- arbitrary categorical covariates using K-1 indicator encoding;
- deterministic artificial null controls;
- binary x binary interaction candidate preparation;
- standard V2.4 evidence output for the consensus engine.

The validated V2.4 thresholds are retained in the runner manifest and are not tuned by
the UI.

See `vendor/README_SGNN_V24.md`.

## Directory layout

```text
RShiny_AI_Integration_Starter/
├── app.R
├── run_app.R
├── R/
│   ├── project_config.R
│   ├── pipeline_launcher.R
│   └── result_helpers.R
├── src/python/
│   ├── common.py
│   ├── xgboost_engine.py
│   ├── shap_engine.py
│   ├── sgnn_v24_generic_runner.py
│   ├── inspect_frozen_sgnn_core.py
│   ├── sgnn_v24_adapter.py
│   ├── consensus_engine.py
│   └── pipeline.py
├── src/R/
│   ├── candidate_spec.R
│   └── nlmixr_adapter_interface.R
├── config/example_project.yml
├── scripts/
├── tests/
└── vendor/
```

## R requirements

```r
install.packages(c("shiny", "yaml", "jsonlite", "processx"))
```

Install the pharmacometric environment separately for Arm 1 / Stage 06, including
`nlmixr2`, `rxode2`, and the diagnostic packages you use.

## Python environment

From the starter directory:

```bash
bash scripts/install_python_env.sh
export AI_PYTHON=$PWD/.venv/bin/python
```

## Start the Shiny app correctly

The earlier error:

```text
App dir must contain either app.R or server.R
```

occurs when `runApp(".")` is launched from the repository root rather than this app directory.

From the repository root, use either:

```bash
bash RShiny_AI_Integration_Starter/scripts/run_app.sh
```

or:

```bash
R -e 'shiny::runApp("RShiny_AI_Integration_Starter", host="0.0.0.0", port=3838)'
```

If you first `cd RShiny_AI_Integration_Starter`, then this also works:

```bash
R -e 'shiny::runApp(".", host="0.0.0.0", port=3838)'
```

## Configure the frozen SGNN V2.4 core

In Shiny, set **Frozen SGNN V2.4 core directory** to the repository location containing:

```text
sgnn_v22_frozen_core.py
sgnn_v231_core.py
sgnn_v232_core.py
sgnn_v24_core.py
```

For the current repository layout this is expected to be similar to:

```text
~/AI-integrated-PopPK-model/
  Cohort_Covariate_Oral_SGNN_Validation/
  SGNN_V2.4_Frozen_Validation/
```

The app pre-populates the expected sibling path when possible.

## SGNN generic preflight

Before a full SGNN run, the data-plumbing layer can be tested without fitting models:

```bash
$AI_PYTHON src/python/sgnn_v24_generic_runner.py \
  --config projects/<project>/config/project.yml \
  --output projects/<project>/results/04_SGNN/Tables \
  --prepare-only
```

It creates:

```text
sgnn_v24_prepared_input.csv
sgnn_v24_feature_map.csv
sgnn_v24_interaction_prefilter_audit.csv
sgnn_v24_preparation_manifest.json
```

## Inspect the frozen core callable API

The historical frozen core was developed outside the application package. If automatic
high-level callable discovery is ambiguous, inspect it without editing it:

```bash
$AI_PYTHON src/python/inspect_frozen_sgnn_core.py \
  --frozen-core-dir ../Cohort_Covariate_Oral_SGNN_Validation/SGNN_V2.4_Frozen_Validation
```

Then specify the exact high-level callable in project YAML if necessary:

```yaml
sgnn:
  entrypoints:
    sgnn_v24_core: exact_function_name
```

This mapping is deliberately thin so the frozen statistical method remains unchanged.

## Tests

Syntax and generic SGNN bridge smoke test:

```bash
$AI_PYTHON tests/smoke_test_sgnn_generic_runner.py
```

The smoke fixture validates the generic application contract and callable bridge. It does
not substitute for a regression test against the real frozen V2.4 implementation.

## Current milestone

Implemented:

- project configuration schema;
- generic subject-level AI data contract;
- XGBoost engine;
- held-out SHAP engine;
- generic SGNN V2.4 input/preflight runner;
- frozen-core callable bridge with API inspection;
- interaction-aware revised consensus;
- generic Stage-06 candidate specification;
- generic nlmixr2 adapter interface;
- Shiny background execution.

The next validation step is to point the runner at the real frozen V2.4 directory, inspect
its high-level callable signatures if needed, and run a regression test on the synthetic
oral example against the existing validated V2.4 outputs. After that, the same runner can
be tested with EBE targets from Arm 1.
