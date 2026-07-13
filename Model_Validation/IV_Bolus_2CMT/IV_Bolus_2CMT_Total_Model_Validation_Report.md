# IV Bolus 2CMT Total Model Validation Report

**Project:** AI-integrated PopPK model  
**Model:** IV bolus two-compartment PopPK model  
**Final status:** Qualified final model  
**Final model decision:** IV bolus 2CMT base model retained without additional covariates

---

## Executive Summary

A full validation workflow was completed for the IV bolus two-compartment population pharmacokinetic model. The workflow included data checkout, base model development, model selection, parameter uncertainty assessment, goodness-of-fit diagnostics, visual predictive check, stepwise covariate modeling, and final model qualification.

The final selected model is an IV bolus two-compartment disposition model with direct dose input into the central compartment, proportional residual error, and interindividual variability on CL and Vc. The IV bolus model does **not** include a depot compartment, absorption process, or KA parameter.

Stepwise covariate modeling did not identify any reliable covariate for inclusion. The final 500-replicate bootstrap completed with a 100% success rate, supporting the numerical stability and robustness of the final model.

**Final conclusion:** The validated IV bolus 2CMT base model without additional covariates is retained as the qualified final model for this synthetic cohort.

---

## Folder Structure Reviewed

```text
IV_Bolus_2CMT/
├── 00_Data_Checkout
├── 01_Base_Model_Development
├── 02_Model_Selection_Summary
├── 03_Parameter_Uncertainty
├── 04_GOF
├── 05_VPC
├── 06_SCM
├── 07_Final_Model_Qualification
└── README.md
```

---

## 00 Data Checkout

The data checkout step confirmed that the IV bolus synthetic cohort was suitable for PopPK model development and validation.

The IV bolus dataset represents a two-compartment model with direct input into the central compartment. Unlike the oral 2CMT model, no depot compartment or absorption rate constant is used.

Representative covariates included:

```text
AGE
SEX
WT
CRCL
ECOG
ALB
HGB
PRIOR_IO
PRIOR_DOCETAXEL
SMOKING_HISTORY
LIVER_METS
TARGET_LESION_SUM
```

The validated modeling dataset used the standard `nlmixr2` event structure:

```text
ID
TIME
DV
AMT
EVID
CMT
MDV
```

For the IV bolus model, the dose and observations are associated with the central compartment:

```text
Dose input: central compartment
Observation compartment: central compartment
Depot compartment: not applicable
KA parameter: not applicable
```

The downstream GOF and VPC outputs confirmed that the model evaluation dataset contained 700 PK observations across 7 nominal post-dose sampling times, with 100 observations per time point.

**Data checkout conclusion:** The IV bolus dataset was formatted appropriately for `nlmixr2` model development and downstream validation.

---

## 01 Base Model Development

Base model development evaluated IV bolus two-compartment model candidates using FOCEi estimation. Candidate models varied by residual error structure and IIV structure.

The final selected base model was:

```text
Structural model: IV bolus 2CMT
Dose input: Central compartment
Absorption: None
Residual error: Proportional
IIV: CL and Vc
Estimation: FOCEi
```

### Candidate Model Comparison

| Candidate | Residual Error | IIV Structure | Fit Success | Valid Fit | OBJF | AIC | BIC |
|---|---|---|---:|---:|---:|---:|---:|
| FOCEi proportional CL/Vc | Proportional | CL, Vc | TRUE | TRUE | -1489.238 | -188.725 | -156.867 |
| FOCEi combined CL/Vc | Combined | CL, Vc | TRUE | TRUE | -1489.230 | -186.716 | -150.307 |
| FOCEi proportional CL/Vc/Q/Vp | Proportional | CL, Vc, Q, Vp | TRUE | TRUE | -1488.606 | -184.092 | -143.132 |
| FOCEi combined CL/Vc/Q/Vp | Combined | CL, Vc, Q, Vp | TRUE | TRUE | -1489.076 | -182.562 | -137.051 |
| FOCEi additive CL/Vc | Additive | CL, Vc | TRUE | TRUE | -739.199 | 561.315 | 593.172 |
| FOCEi additive CL/Vc/Q/Vp | Additive | CL, Vc, Q, Vp | TRUE | TRUE | -742.257 | 562.257 | 603.216 |

The selected model was chosen by the lowest BIC among valid FOCEi candidates.

### Final Base Model Parameter Estimates

| Parameter | Estimate | Interpretation |
|---|---:|---|
| CL | 5.214 | Clearance |
| Vc | 21.831 | Central volume |
| Q | 2.998 | Intercompartmental clearance |
| Vp | 30.502 | Peripheral volume |
| prop.sd | 0.165 | Proportional residual error |

The selected parameter estimates were finite and plausible for the simulated IV bolus 2CMT model.

### SAEM Sensitivity Check

A SAEM sensitivity fit was performed using the selected FOCEi model structure.

| Parameter | FOCEi Selected Model | SAEM Sensitivity Fit |
|---|---:|---:|
| CL | 5.214 | 5.169 |
| Vc | 21.831 | 21.410 |
| Q | 2.998 | 3.036 |
| Vp | 30.502 | 29.824 |
| prop.sd | 0.165 | 0.164 |

The SAEM sensitivity fit produced parameter estimates broadly consistent with the selected FOCEi model.

**Base model conclusion:** IV bolus 2CMT with proportional residual error and IIV on CL and Vc was selected as the validated base model.

---

## 02 Model Selection Summary

The model selection summary confirmed that the selected FOCEi proportional residual error model with IIV on CL and Vc was the most parsimonious valid model.

Key model selection findings:

```text
Selected model: FOCEi proportional CL/Vc IIV
Selection rule: lowest BIC among valid FOCEi candidates
Selected BIC: -156.867
Selected AIC: -188.725
Selected OBJF: -1489.238
Selected fit object: 01_Base_Model_Development/Results/Fits/selected_focei_base_model_iv_bolus_2cmt.rds
```

The combined residual error model produced essentially the same objective function as the proportional model, but the additive component was negligible and the BIC was worse. Models with additive-only residual error performed substantially worse. Adding IIV on Q and Vp also worsened BIC.

**Model selection conclusion:** The proportional residual error model with IIV on CL and Vc was retained as the selected IV bolus base model.

---

## 03 Parameter Uncertainty

A parameter uncertainty step was performed before GOF, VPC, and SCM. The 03 parameter uncertainty outputs are preserved under:

```text
03_Parameter_Uncertainty/Results/Tables/
03_Parameter_Uncertainty/Results/Figures/
```

The final 500-replicate bootstrap in `07_Final_Model_Qualification` provides the primary final parameter uncertainty assessment and supersedes the pilot uncertainty check for the final model conclusion.

**Parameter uncertainty conclusion:** The preliminary uncertainty workflow supported moving forward to GOF, VPC, SCM, and final model qualification. Final bootstrap uncertainty is summarized in the final qualification section below.

---

## 04 Goodness-of-Fit Diagnostics

GOF diagnostics were used to assess model fit, residual behavior, and prediction performance.

### GOF Metrics

| Metric | Result |
|---|---:|
| Observations | 700 |
| DV vs IPRED correlation | 0.9809 |
| DV vs PRED correlation | 0.9306 |
| IPRED RMSE | 0.2953 |
| PRED RMSE | 0.5454 |
| IPRED MAE | 0.1766 |
| PRED MAE | 0.3260 |
| Mean CWRES | -0.0314 |
| CWRES SD | 0.9816 |
| \|CWRES\| > 2 | 3.71% |
| \|CWRES\| > 3 | 0.57% |

The model showed strong population and individual prediction performance. CWRES were centered near zero, had a standard deviation close to 1, and had a low proportion of extreme residuals.

**GOF status:** Acceptable for VPC  
**GOF diagnostic flags:** 0

### Final GOF Figures

These figures were regenerated as part of final model qualification.

#### DV vs PRED

![Final Model DV vs PRED](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_dv_vs_pred.png)

#### DV vs IPRED

![Final Model DV vs IPRED](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_dv_vs_ipred.png)

#### CWRES vs Time

![Final Model CWRES vs Time](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_cwres_vs_time.png)

#### CWRES vs PRED

![Final Model CWRES vs PRED](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_cwres_vs_pred.png)

**GOF conclusion:** The model demonstrated acceptable goodness-of-fit and residual behavior.

---

## 05 Visual Predictive Check

The VPC evaluated whether simulated concentration-time profiles from the fitted model reproduced the observed IV bolus concentration-time data distribution.

### VPC Coverage Summary

| Time | Observed Coverage Inside Simulated 90% PI |
|---:|---:|
| 0.5 h | 89% |
| 1.0 h | 93% |
| 2.0 h | 87% |
| 4.0 h | 89% |
| 8.0 h | 88% |
| 12.0 h | 90% |
| 24.0 h | 89% |

### VPC Overall Metrics

| Metric | Result |
|---|---:|
| Timepoints evaluated | 7 |
| Median observed coverage | 89% |
| Minimum observed coverage | 87% |
| Maximum observed coverage | 93% |
| 5th percentile outside simulated interval | 0 timepoints |
| Median outside simulated interval | 0 timepoints |
| 95th percentile outside simulated interval | 0 timepoints |

**VPC status:** Acceptable for SCM  
**VPC diagnostic flags:** 0

### VPC Figures

#### VPC Percentile Plot

![IV Bolus 2CMT VPC Percentile Plot](05_VPC/Results/Figures/iv_bolus_2cmt_vpc_percentile_plot.png)

#### VPC Percentile Plot, Log Scale

![IV Bolus 2CMT VPC Percentile Plot Log Scale](05_VPC/Results/Figures/iv_bolus_2cmt_vpc_percentile_plot_log_scale.png)

#### Observed vs Simulated Distribution by Time

![IV Bolus 2CMT Observed vs Simulated Distribution](05_VPC/Results/Figures/iv_bolus_2cmt_vpc_observed_vs_simulated_distribution_by_time.png)

#### VPC Coverage by Time

![IV Bolus 2CMT VPC Coverage by Time](05_VPC/Results/Figures/iv_bolus_2cmt_vpc_coverage_by_time.png)

**VPC conclusion:** The VPC was acceptable and supported the predictive adequacy of the IV bolus 2CMT base model.

---

## 06 Stepwise Covariate Modeling

A controlled SCM-style covariate screen was performed to evaluate whether patient-level covariates explained variability in the validated IV bolus 2CMT model.

Because the selected base model included IIV only on CL and Vc, SCM testing was restricted to covariate effects on those two parameters.

### Candidate Covariates

```text
AGE
SEX_MALE
WT
CRCL
ECOG1
ALB
HGB
```

Each covariate was tested on:

```text
CL
Vc
```

This resulted in 14 candidate parameter-covariate relationships.

### SCM Decision Rules

A covariate was eligible for forward inclusion only if it satisfied all of the following:

```text
1. Successful model fit
2. Valid model fit
3. Plausible covariate theta estimate
4. Plausible relative covariate effect size
5. Corrected delta OBJF > 3.84
6. Forward inclusion p < 0.05
7. AIC sanity check passed
```

The corrected objective function difference was calculated as:

```text
delta OBJF = reference OBJF - candidate OBJF
```

### SCM Result

| Metric | Result |
|---|---:|
| Candidate terms planned | 14 |
| Forward candidate fits completed successfully | 14 |
| Valid forward candidate fits | 1 |
| Forward inclusion candidates meeting all criteria | 0 |
| Terms selected after forward inclusion | 0 |
| Terms retained after backward elimination | 0 |

### Valid Candidate Result

Only one candidate passed the model-validity filters.

| Candidate | Parameter | Covariate | Theta | Corrected delta OBJF | p-value | Forward eligible |
|---|---|---|---:|---:|---:|---:|
| ECOG1_on_cl | CL | ECOG1 | -0.0841 | 2.8415 | 0.0919 | FALSE |

Although this candidate was valid and passed the AIC sanity check, it did not meet the forward inclusion criteria. The objective function improvement was below 3.84 and the p-value was above 0.05.

The remaining candidate models were rejected because their covariate-effect estimates or relative effects were implausible, indicating numerical instability or overfitting rather than reliable covariate effects.

### SCM Figures

#### Corrected Delta OBJF by Candidate

![IV Bolus 2CMT SCM Delta OBJF](06_SCM/Results/Figures/iv_bolus_2cmt_scm_delta_objf.png)

#### SCM Theta Estimates

![IV Bolus 2CMT SCM Theta Estimates](06_SCM/Results/Figures/iv_bolus_2cmt_scm_theta_estimates.png)

**SCM conclusion:** No reliable covariate was retained. The IV bolus 2CMT base model remained the final selected model.

---

## 07 Final Model Qualification

Final model qualification integrated the full model validation package:

```text
Base model development
Model selection
Parameter uncertainty
GOF diagnostics
VPC
SCM
ETA and residual diagnostics
Final 500-replicate bootstrap
```

### Final Model Overview

| Component | Final Model |
|---|---|
| Structural model | IV bolus two-compartment model |
| Dose input | Central compartment |
| Absorption | None |
| KA | Not included |
| Residual error | Proportional |
| IIV | CL and Vc |
| Estimation | FOCEi |
| Covariates | None retained |
| Final status | Qualified final model |

---

## Final Bootstrap Qualification

A 500-replicate nonparametric bootstrap was performed for the final IV bolus 2CMT model.

### Bootstrap Summary

| Metric | Result |
|---|---:|
| Attempted bootstrap replicates | 500 |
| Successful bootstrap replicates | 500 |
| Failed bootstrap replicates | 0 |
| Success rate | 100% |

The 100% bootstrap success rate supports numerical stability and robustness of the final model.

### Final Bootstrap Parameter Uncertainty

| Parameter | Final Estimate | Bootstrap Median | 95% Bootstrap CI | Bias vs Final | Final Inside 95% CI |
|---|---:|---:|---:|---:|---|
| CL | 5.214 | 5.219 | 4.968 to 5.458 | +0.11% | Yes |
| Q | 2.998 | 2.999 | 2.836 to 3.154 | +0.04% | Yes |
| Vc | 21.831 | 21.904 | 20.670 to 23.054 | +0.34% | Yes |
| Vp | 30.502 | 30.673 | 28.468 to 33.437 | +0.56% | Yes |
| prop.sd | 0.1645 | 0.1638 | 0.1540 to 0.1728 | -0.45% | Yes |

The fixed-effect and residual-error parameter medians were close to the final model estimates. All summarized final estimates were inside the empirical bootstrap 95% intervals.

### Note on Omega Bootstrap Summary

The final bootstrap uncertainty table contained rows for `omega_eta_cl_var` and `omega_eta_vc_var`, but those rows had `n_success = 0` and missing confidence intervals. This appears to be an extraction/reporting issue for omega variance terms rather than a bootstrap failure, because the overall bootstrap summary reported 500 successful fits and 0 failed fits.

Therefore, the final report supports the structural and residual-error parameter conclusions. The omega variance uncertainty extraction should be checked before making a formal claim that IIV variance uncertainty was fully summarized.

### Bootstrap Distribution Figures

#### CL

![Bootstrap Distribution CL](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_bootstrap_distribution_CL.png)

#### Q

![Bootstrap Distribution Q](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_bootstrap_distribution_Q.png)

#### Vc

![Bootstrap Distribution Vc](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_bootstrap_distribution_Vc.png)

#### Vp

![Bootstrap Distribution Vp](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_bootstrap_distribution_Vp.png)

#### Proportional Residual Error

![Bootstrap Distribution prop.sd](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_bootstrap_distribution_prop.sd.png)

**Bootstrap conclusion:** The final model was numerically stable and fixed-effect/residual-error parameter estimates were robust under resampling.

---

## ETA Diagnostics

ETA diagnostics were reviewed for CL and Vc as part of final model qualification.

The selected model includes IIV on:

```text
CL
Vc
```

ETA diagnostic figures were generated in the final model qualification folder.

### ETA Figures

#### ETA CL Distribution

![ETA CL Distribution](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_eta_cl_distribution.png)

#### ETA Vc Distribution

![ETA Vc Distribution](07_Final_Model_Qualification/Results/Figures/iv_bolus_2cmt_final_eta_vc_distribution.png)

**ETA conclusion:** ETA diagnostics were included in final model qualification. The model retained IIV on CL and Vc only, consistent with base model selection and SCM testing.

---

## Residual-Covariate Diagnostics

Residual-covariate diagnostics were reviewed to assess whether remaining unexplained residual patterns were associated with baseline covariates.

The SCM evaluation did not identify a stable, statistically meaningful, and plausible covariate effect. Several candidate models with apparent large objective-function changes were rejected because they produced implausible covariate coefficients or relative effects. The only valid covariate candidate, ECOG1 on CL, did not meet the statistical inclusion threshold.

**Residual-covariate conclusion:** Residual and covariate diagnostics did not identify a covariate effect strong enough to override the corrected SCM result. No covariate was retained.

---

## Overall Final Model Qualification Interpretation

The final IV bolus 2CMT model was qualified using base model evaluation, model selection, parameter uncertainty, GOF diagnostics, VPC, SCM, ETA/residual diagnostic review, and a 500-replicate bootstrap.

The model showed:

```text
Stable base model estimation
Lowest BIC among valid FOCEi candidates
Acceptable GOF diagnostics
Acceptable VPC performance
No reliable covariate retained by controlled SCM
500/500 successful bootstrap replicates
Bootstrap medians close to final model estimates
Final fixed-effect and residual-error estimates inside bootstrap 95% intervals
```

The final model is:

```text
IV bolus two-compartment model
Central-compartment dose input
No depot compartment
No KA parameter
CL, Vc, Q, Vp structural parameters
Proportional residual error
IIV on CL and Vc
No retained covariates
```

**Final conclusion:** The IV bolus two-compartment base model with central-compartment dose input, proportional residual error, and IIV on CL and Vc is retained as the qualified final model for the synthetic IV bolus cohort.

---

## Recommended GitHub Files to Preserve

Recommended files to preserve in the repository include:

```text
IV_Bolus_2CMT/README.md
IV_Bolus_2CMT/00_Data_Checkout/
IV_Bolus_2CMT/01_Base_Model_Development/
IV_Bolus_2CMT/02_Model_Selection_Summary/
IV_Bolus_2CMT/03_Parameter_Uncertainty/
IV_Bolus_2CMT/04_GOF/
IV_Bolus_2CMT/05_VPC/
IV_Bolus_2CMT/06_SCM/
IV_Bolus_2CMT/07_Final_Model_Qualification/
IV_Bolus_2CMT/IV_Bolus_2CMT_Total_Model_Validation_Report.md
```

Large simulation caches and individual bootstrap/SCM fit objects can remain untracked unless intentionally archived.

Suggested folders to keep untracked unless intentionally archived:

```text
IV_Bolus_2CMT/05_VPC/Results/Simulations/
IV_Bolus_2CMT/06_SCM/Results/Fits/
IV_Bolus_2CMT/07_Final_Model_Qualification/Results/Bootstrap/Fits/
```
