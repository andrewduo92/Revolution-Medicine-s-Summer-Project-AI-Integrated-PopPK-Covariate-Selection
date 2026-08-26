# Oral 2CMT IIV / RUV / FOCEI

This folder formalizes the classical random-effects and residual-error model-selection step for the oral two-compartment PopPK workflow.

The script reads existing FOCEi candidate fits and comparison tables from `../01_Base_Model_Development` and does not silently refit or overwrite validated analyses.

## Key outputs

- `Tables/candidate_model_summary.csv`
- `Tables/iiv_model_comparison.csv`
- `Tables/ruv_model_comparison.csv`
- `Tables/final_iiv_ruv_selection.csv`
- `Tables/parameter_estimates.csv`
- `Tables/omega_summary.csv`
- `Tables/sigma_summary.csv`
- `Tables/convergence_summary.csv`
- `Models/oral_2cmt_iiv_ruv_focei_model_spec.yml`
- `Fits/oral_2cmt_iiv_ruv_focei_selected_fit.rds`

## Selection rule

Selected by: `Lowest BIC among valid FOCEi candidates`.

## Final selection

Selected candidate: `FOCEi__proportional__CL_Vc`.
IIV structure: `CL_Vc`.
RUV structure: `proportional`.
Estimator: `focei`.

