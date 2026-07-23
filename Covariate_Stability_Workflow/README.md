# Covariate Stability and Identifiability Workflow

This workflow evaluates covariate stability, joint-effect identifiability, and
potential model overparameterization for the Oral and IV PopPK models.

## Main assessments

- Candidate-fit convergence and numerical validity
- Objective-function comparability
- Covariance status and condition number
- Covariate-effect estimates and uncertainty
- Subject-level bootstrap ETA-covariate correlations
- Correlations among candidate covariates
- Correlations on the transformed model scale
- Variance inflation factors
- Fixed-effect parameter correlations
- Joint covariate model stability
- Drop-one covariate sensitivity analysis
- Bootstrap stability of covariate-effect estimates

Covariate correlation alone is not considered evidence of overparameterization.
Overparameterization is assessed using the combined evidence from parameter
uncertainty, numerical stability, parameter correlations, bootstrap results,
and drop-one model comparisons.

## Structure

- `R/`: shared helper functions
- `Config/`: route-specific settings
- `Oral/`: Oral model report and results
- `IV/`: IV model report and results

## Current status

The Oral S0 base, WT, and CRCL fits are being investigated before additional
sensitivity scenarios are run. S1-S4 should remain paused until the S0
candidate-fitting issue is understood.