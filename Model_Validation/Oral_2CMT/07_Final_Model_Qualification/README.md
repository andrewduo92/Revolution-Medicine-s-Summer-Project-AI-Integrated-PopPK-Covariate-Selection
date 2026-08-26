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

A 500-replicate nonparametric bootstrap was performed for the final oral 2CMT model. 
All 500 replicates completed successfully, corresponding to a 100% success rate. 
Final model parameter estimates were contained within the bootstrap 95% confidence intervals, and bootstrap medians were close to the final estimates. 
Clearance was recovered with minimal bias relative to the simulation truth, while KA, Vc, Q, and Vp showed modest bias that remained acceptable in the context of stable estimation, acceptable GOF, acceptable VPC, and no retained SCM covariates. 
Overall, the bootstrap supports the numerical stability and parameter robustness of the final oral 2CMT model.
ETA diagnostics supported the final model structure. ETA values for CL and Vc were centered near zero, with mean ETA values of approximately 0.003 and 0.001, respectively, indicating no major systematic bias in the individual random effects. 
The ETA distributions were generally centered around zero without evidence of severe instability.
Residual-covariate diagnostics showed minimal association between CWRES and most evaluated covariates, including AGE, SEX_MALE, ECOG1, ALB, and HGB. 
Moderate negative correlations were observed between CWRES and WT, and between CWRES and CRCL. 
However, these trends did not translate into stable or statistically meaningful covariate effects during the corrected SCM analysis. 
Therefore, no covariate was retained in the final model.
Overall, the final oral 2CMT model was qualified using GOF diagnostics, VPC, SCM, ETA/residual diagnostic review, and a 500-replicate bootstrap. 
The bootstrap completed with a 100% success rate and showed parameter medians close to final model estimates. 
Together, these results support the validated oral 2CMT base model, without additional covariates, as the qualified final model for this synthetic cohort.