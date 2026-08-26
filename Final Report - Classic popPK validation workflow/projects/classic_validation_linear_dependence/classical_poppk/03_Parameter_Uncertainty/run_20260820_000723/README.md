# Stage 03 — Parameter Uncertainty

**Project:** classic_validation_linear_dependence
**Dataset:** poppk_dataset_clinical.csv
**Selected Stage 02 model:** FOCEi__proportional__CL_Vc

## Analysis

Parameter uncertainty was assessed using covariance-based precision from the selected FOCEI fit and a subject-level nonparametric bootstrap.

Bootstrap replicates attempted: 20
Bootstrap success rate: 100%
Parameters flagged for review: 0
Overall assessment: PASS

## Stability Rules

- Bootstrap success must be at least 80%.
- Absolute bootstrap-median bias from the selected fit must not exceed 25%.
- Bootstrap CV must not exceed 0.50.
- Relative 95% interval width must not exceed 2.

This production-app analysis does not compare parameter estimates with synthetic simulation truth.
