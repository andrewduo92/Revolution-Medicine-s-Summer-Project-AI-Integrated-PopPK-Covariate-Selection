# Oral 2CMT Parameter Uncertainty

This folder contains the parameter uncertainty workflow for the selected oral two-compartment base PopPK model.

The goal is to evaluate whether the selected base model parameters are estimated reliably enough to support downstream model development, including covariate modeling and SCM.

## Selected Base Model

The selected oral base model is:

```text
Oral two-compartment model
First-order absorption
Proportional residual error
IIV on CL and Vc
FOCEi estimation
```

## Main Inputs

```text
Model_Validation/Oral_2CMT/01_Base_Model_Development/Results/Fits/selected_focei_base_model_oral_2cmt.rds
Synthetic_Cohort/Upd_Scaled_Syn_Cohort_2_Cmpt_oral/updated_sim_data.csv
```

## Main Outputs

```text
Results/
├── Tables/
├── Figures/
└── Fits/
```

## Run

```bash
Rscript -e "rmarkdown::render('Oral_2CMT_Parameter_Uncertainty.Rmd')"
```

For testing, the bootstrap is set to a small number of replicates. Increase the number of bootstrap replicates later for a final analysis.
