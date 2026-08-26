# Stage 04 — Model Diagnostics: GOF / VPC

**Project:** classic_validation_linear_dependence
**Dataset:** poppk_dataset_clinical.csv
**Selected Stage 02 model:** FOCEi__proportional__CL_Vc

## Goodness-of-Fit

GOF assessment: PASS

GOF evaluates prediction accuracy, residual behavior, and CWRES outliers.

## Visual Predictive Check

VPC replicates: 200
VPC assessment: PASS
VPC time grouping: exact

VPC simulations were generated directly from the selected Stage 02 nlmixr2 fit using nlmixr2est::vpcSim().

## Integrated Assessment

Overall Stage 04 assessment: PASS
