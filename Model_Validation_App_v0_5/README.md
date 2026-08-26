# AI-Assisted PopPK Platform v0.5

v0.5 is the first unified Shiny integration shell combining the v0.4.1 cohort/population inspection workflow with the validated classical PopPK and AI-assisted result trees.

## Scientific rule

```text
ML finds patterns -> Consensus prioritizes -> nlmixr2 formally tests -> Scientist decides
```

## What v0.5 does

### 1. Preserves the v0.4.1 cohort / population viewer

- Upload longitudinal PopPK CSV
- Load the six frozen validation scenarios
- Clinical-style dataset inspection and mapping
- Covariate role assignment
- Project/config capture
- Custom cohort specification capture

The frozen examples remain read-only and can still reuse:

```text
../Model_Validation_App_v0_2/examples/
```

### 2. Adds a unified Classical PopPK workspace

v0.5 detects the sibling classical result tree when available:

```text
../Model_Validation/Oral_2CMT/
```

The UI surfaces the established classical stages:

```text
00 Data Checkout
01 Base Model
03 Parameter Uncertainty
04 GOF
05 VPC
06 SCM
07A Final Model Qualification
07B Bootstrap
07C Subject-Level ETA Export
Classical NPDE
```

Classical NPDE is deliberately labeled `PLANNED` until the classical NPDE workflow is implemented and validated.

The project-level bootstrap target can be selected from:

```text
100
200
500
1000
```

This is a configuration choice for future runs. Completed runs must always retain and display the actual replicate count used.

### 3. Adds the validated AI integration workspace

v0.5 detects:

```text
../RShiny_AI_Integration_Starter/
```

and existing projects such as:

```text
../RShiny_AI_Integration_Starter/projects/oral_ai_validation/
```

The app reads the validated result stages in place:

```text
AI02 XGBoost
AI03 SHAP
AI04 SGNN V3.0.1
AI05 Consensus
AI06 Model Specification
AI07 NLME Refit
AI08 Model Qualification
AI09 Final Comparison
```

The UI includes table/figure browsers for Consensus, AI07, AI08 and AI09. Large VPC/bootstrap artifacts are not copied into the v0.5 app folder.

### 4. Adds a comparison / reporting workspace

The comparison page treats classical NPDE and bootstrap-size alignment as a **qualification parity plan**, not as permanent application limitations.

Historical AI09 outputs are not rewritten. For the validated historical run, the existing AI09 files still document the actual evidence available at that time.

## Important data boundary

Longitudinal PopPK event rows are for nlmixr2.

AI methods consume a subject-level dataset with one row per subject containing ETAs and baseline covariates.

```text
PopPK event data
    -> nlmixr2
    -> subject-level ETA export
    -> XGBoost / SHAP / SGNN
    -> Consensus
    -> AI model specification
    -> nlmixr2 refit
    -> qualification
    -> classical-vs-AI comparison
```

## v0.5 execution scope

This version focuses on **unified navigation, configuration, status detection, and validated-result viewing**.

It does not invent or replace scientific backend scripts. Existing validated backend outputs remain the source of truth. Controlled execution dispatch for each stage should be wired only to known validated entrypoints in subsequent revisions.

## Required R packages

```r
install.packages(c("shiny", "yaml", "DT"))
```

## Run

```r
shiny::runApp(
  "/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_5"
)
```

or from the app directory:

```bash
Rscript run_app.R
```

## Expected repository placement

Place the folder beside the existing applications/workflows:

```text
~/AI-integrated-PopPK-model/
├── Model_Validation_App_v0_5/
├── Model_Validation_App_v0_2/
├── Model_Validation/
└── RShiny_AI_Integration_Starter/
```

## Next development steps

1. Validate v0.5 visually in Posit.
2. Implement classical NPDE using the validated classical fit/simulation framework.
3. Decide the default bootstrap replicate target for new classical and AI projects while preserving run-specific metadata.
4. Add controlled execution dispatch for classical stages.
5. Add controlled execution dispatch for AI06-AI09 using the validated production scripts.
6. Add deterministic stage reports and review/export bundles across the unified workflow.
