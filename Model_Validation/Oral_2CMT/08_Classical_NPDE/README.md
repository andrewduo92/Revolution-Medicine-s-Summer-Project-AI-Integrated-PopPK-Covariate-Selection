# Oral 2CMT Classical NPDE

This folder contains the standalone Classical NPDE backend outputs for the validated oral two-compartment PopPK model.

## Primary input

- Qualified final model fit: `../07_Final_Model_Qualification/Results/Fits/oral_2cmt_qualified_final_fit.rds`
- Qualified event data: `../07_Final_Model_Qualification/Results/oral_2cmt_qualified_final_event_data_full_covariates.csv`

## Primary method

- Simulations: 200
- Seed: 20260817
- Decorrelation: cholesky
- Primary ties setting: FALSE
- Sensitivity ties setting: TRUE

## Key outputs

- `Results/Tables/oral_2cmt_classical_npde_summary.csv`
- `Results/Tables/oral_2cmt_classical_npde_diagnostic_flags.csv`
- `Results/Tables/oral_2cmt_classical_npde_interpretation.csv`
- `Results/Tables/oral_2cmt_classical_npde_observation_level_primary.csv`
- `Results/Figures/oral_2cmt_classical_npde_distribution.png`
- `Results/Figures/oral_2cmt_classical_npde_qq_plot.png`
- `Results/Figures/oral_2cmt_classical_npde_vs_time.png`
- `Results/Figures/oral_2cmt_classical_npde_vs_prediction.png`

## Git note

Commit the Rmd, README, Tables, Figures, and Logs. The `Results/Simulations/` folder can remain untracked if the simulation cache is large or reproducible.
