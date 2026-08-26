# IV Bolus 2CMT Final Model Qualification Synopsis
## Purpose
This document summarizes final model qualification for the IV bolus two-compartment population PK model. The goal is to confirm that the selected base model remains appropriate after GOF, VPC, SCM, and final bootstrap evaluation.
## Final Model
- **Model:** IV bolus 2CMT model with central-compartment dose input, proportional residual error, and IIV on CL and Vc
- **SCM result:** No covariates retained; selected IV bolus base model remains the final model.
- **Structural parameters:** CL, Vc, Q, Vp
- **Residual error:** Proportional residual error
- **Interindividual variability:** IIV on CL and Vc
- **Absorption/depot terms:** Not included; this is an IV bolus model.
## Qualification Summary
- **Bootstrap replicates attempted:** 500
- **Bootstrap replicates successful:** 500
- **Bootstrap replicates failed:** 0
- **Bootstrap success rate:** 100%
- **GOF result:** Final GOF metrics support acceptable predictive performance
- **VPC result:** 0 diagnostic item(s) flagged for review
- **Final conclusion:** The IV bolus 2CMT base model is retained as the qualified final model for this synthetic cohort
## Bootstrap Parameter Uncertainty
The final bootstrap showed stable estimation for the structural and residual-error parameters. All summarized final estimates were contained within the empirical 95% bootstrap confidence intervals, and percent bias versus the final estimate was small.
| Parameter | Successful Bootstrap Fits | Final Estimate | Bootstrap Median | Bootstrap 95% CI | Percent Bias vs Final | Final Inside 95% CI |
|---|---:|---:|---:|---:|---:|---|
| CL | 500 | 5.214 | 5.219 | 4.968 to 5.458 | +0.11% | Yes |
| Q | 500 | 2.998 | 2.999 | 2.836 to 3.154 | +0.04% | Yes |
| Vc | 500 | 21.831 | 21.904 | 20.670 to 23.054 | +0.34% | Yes |
| Vp | 500 | 30.502 | 30.673 | 28.468 to 33.437 | +0.56% | Yes |
| prop.sd | 500 | 0.1645 | 0.1638 | 0.1540 to 0.1728 | -0.45% | Yes |
## Interpretation
The IV bolus 2CMT final model is well supported by the available qualification outputs. The bootstrap completed with a 100% success rate, fixed-effect and residual-error parameter medians were close to the final model estimates, and all summarized final estimates were inside the bootstrap 95% intervals. This supports model stability and acceptable parameter precision for the synthetic IV bolus cohort.
The SCM result did not retain any covariates, so the final model remains the selected base model: IV bolus two-compartment disposition with central-compartment dose input, proportional residual error, and IIV on CL and Vc.
## Note on Omega Bootstrap Summary
The uploaded bootstrap uncertainty table contains rows for **omega_eta_cl_var, omega_eta_vc_var**, but these rows have `n_success = 0` and missing confidence intervals. This appears to be an extraction/reporting issue for omega variance terms rather than a bootstrap failure, because the overall bootstrap summary reports 500 successful fits and 0 failed fits. The final report can still support the structural and residual-error parameter conclusions, but the omega variance uncertainty rows should be checked before claiming that IIV variance uncertainty was fully summarized.
## Recommended Repository Placement
Place this file at:
```text
Model_Validation/IV_Bolus_2CMT/07_Final_Model_Qualification/IV_Bolus_2CMT_Final_Model_Qualification_Synopsis.md
```
## Recommended Next Step
Commit the final qualification Rmd files, final qualification tables, final qualification figures, and this synopsis. Avoid committing the full bootstrap fit cache unless intentionally archiving every replicate model object.
