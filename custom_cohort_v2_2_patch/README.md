# Custom Cohort v2.2 + Project File Toolbar

This patch updates Model_Validation_App_v0_5 in place.

## Project toolbar
Adds familiar project-file controls next to **Working project name**:

- New project
- Open saved project
- Save current project

Saved projects live under:

`Model_Validation_App_v0_5/projects/<project_name>/`

Open restores the saved dataset, project name, column mappings, and covariate-role selections from `config/project.yml`.

## Continuous covariates
The existing row-click editor is retained and now adds **Remove selected**.

Workflow:
1. click a row;
2. edit distribution/center/spread if desired;
3. click **Add / replace covariate** to update;
4. or click **Remove selected** to remove it.

A removed default covariate can be re-added by selecting its name and clicking **Add / replace covariate**.

## Categorical covariates
Uses the same row-click + Add/replace + Remove-selected interaction.

ECOG remains three independent category probabilities.

## Installation

```bash
cd /home/aduong/AI-integrated-PopPK-model
unzip -o custom_cohort_v2_2_patch.zip
bash custom_cohort_v2_2_patch/install_custom_cohort_v2_2.sh
```
