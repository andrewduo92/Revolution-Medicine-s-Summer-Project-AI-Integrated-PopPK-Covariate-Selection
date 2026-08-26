# Custom Cohort v2 Patch for Model Validation App v0.5

This patch replaces only:

`Model_Validation_App_v0_5/R/custom_cohort_builder.R`

It is designed as a drop-in replacement for the Custom Cohort module that is already wired into `app.R`.

## What v2 adds

- Interactive continuous-covariate editor.
- Biological min/max ranges retained as hard generation bounds.
- Continuous distribution choices: normal, right-skewed, left-skewed, and bimodal.
- Center-shift slider in SD units.
- Spread multiplier slider.
- Live continuous distribution plot.
- Categorical covariate table and live probability plot.
- Explicit binary coding labels:
  - SEX: 0 = Female, 1 = Male.
  - PRIOR_IO: 0 = No, 1 = Yes.
  - PRIOR_DOCETAXEL: 0 = No, 1 = Yes.
  - SMOKING_HISTORY: 0 = No, 1 = Yes.
  - LIVER_METS: 0 = No, 1 = Yes.
- ECOG stays ordinal 0 / 1 / 2 and uses a -1 to +1 distribution-shift slider.
- General synthetic-truth relationship builder.
- Synthetic covariate effects can target KA, CL, Vc, Q, or Vp.
- Supported relationship forms: power, binary multiplier, exponential-linear.
- Default truth remains WT -> CL, CRCL -> CL, Smoking -> CL, Liver Mets -> CL.
- Existing stress profiles remain available.
- PopPK fitting data remain separate from subject/record truth.
- The same `custom_cohort_ui()`, `custom_cohort_server()`, and `custom_cohort_backend_smoke()` function names are preserved for compatibility with the existing v0.5 app wiring.

## Files

- `R/custom_cohort_builder.R` - complete clean replacement module.
- `sections/01_engine_and_defaults.R` - defaults and population generation.
- `sections/02_truth_and_simulation.R` - generic PK truth and rxode2 simulation.
- `sections/03_ui_and_server.R` - Shiny UI/server and smoke test.
- `install_custom_cohort_v2.sh` - backs up the current module, installs the replacement, parses the app, and runs the backend smoke test.

## Install

From `/home/aduong/AI-integrated-PopPK-model` after extracting the ZIP:

```bash
bash custom_cohort_v2_patch/install_custom_cohort_v2.sh
```

The installer creates a timestamped backup of the current `custom_cohort_builder.R` before replacement.

## Expected smoke-test result

For the 10-subject single-dose test:

- 10 subjects
- 80 total records
- 10 dose records
- 70 observation records
- 70 finite observation DV values
- no ETA leakage into the fitting dataset
- no `_TRUE` parameter leakage into the fitting dataset
- `PASS = TRUE`
