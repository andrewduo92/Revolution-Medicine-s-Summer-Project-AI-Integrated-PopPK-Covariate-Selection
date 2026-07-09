# Oral 2CMT Final Model Qualification

This folder contains the final model qualification workflow for the validated oral two-compartment PopPK model.

## Final Model

The final selected model is the validated oral 2CMT base model:

- Oral two-compartment model
- First-order absorption
- Proportional residual error
- IIV on CL and Vc
- FOCEi estimation
- No covariates retained by SCM

## Qualification Components

The final model qualification summarizes:

1. Final model structure
2. Final parameter estimates
3. Parameter recovery versus simulation truth
4. GOF diagnostic status
5. VPC diagnostic status
6. SCM result
7. ETA and residual diagnostic checks
8. Final model qualification interpretation

## Folder Contents

```text
07_Final_Model_Qualification/
├── Oral_2CMT_Final_Model_Qualification.Rmd
├── README.md
└── Results/
    ├── Tables/
    ├── Figures/
    └── Fits/
```

## Final Interpretation

The final oral 2CMT model was qualified using parameter uncertainty, GOF diagnostics, VPC, SCM, and residual/covariate diagnostic review. No reliable covariate effect was retained, so the validated oral 2CMT base model remains the final model for this synthetic cohort.
