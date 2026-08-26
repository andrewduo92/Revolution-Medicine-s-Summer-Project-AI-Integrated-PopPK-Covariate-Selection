# Custom Cohort v2.1 patch

This patch updates `Model_Validation_App_v0_5` without creating a new app version.

## Changes

- ECOG 0/1/2 are edited as independent category weights instead of an ordinal-shift slider.
- ECOG weights are normalized when **Add / replace covariate** is clicked.
- Continuous and categorical tables support row selection; selecting a row loads that covariate into the editor.
- Continuous and categorical update buttons are labeled **Add / replace covariate**.
- Known synthetic truth **Add / replace relationship** is repaired and gives a confirmation notification.
- Selecting a truth row loads it into the editor.
- **New relationship** clears table selection for adding a new relationship.
- Generated cohort location is displayed in the UI.
- A **Save cohort bundle to working project** button is added.
- The module reads the existing top-level **Working project name** from `app.R`.

## Saving behavior

`Generate cohort + inspect` always writes a generated bundle under:

```text
Model_Validation_App_v0_5/generated_cohorts/custom_YYYYMMDD_HHMMSS/
```

The bundle contains:

```text
poppk_dataset.csv
subject_truth.csv
record_truth.csv
cohort_spec.yml
output_manifest.csv
```

`Save cohort bundle to working project` copies that bundle under:

```text
Model_Validation_App_v0_5/projects/<working_project_name>/cohorts/custom_YYYYMMDD_HHMMSS/
```

and writes project provenance into the copied `cohort_spec.yml`.

The app's existing **Save project** action remains responsible for saving the active inspected dataset, column mappings, covariate roles, and project configuration.
