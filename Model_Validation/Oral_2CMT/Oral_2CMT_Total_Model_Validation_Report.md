# Oral 2CMT Total Model Validation Report

**Project:** AI-integrated PopPK model  
**Model:** Oral two-compartment PopPK model  
**Final status:** Qualified final model  
**Final model decision:** Oral 2CMT base model retained without additional covariates

---

## Executive Summary

A full validation workflow was completed for the oral two-compartment PopPK model. The workflow included data checkout, base model development, parameter uncertainty assessment, goodness-of-fit diagnostics, visual predictive check, stepwise covariate modeling, and final model qualification.

The final selected model is an oral two-compartment model with first-order absorption, proportional residual error, and interindividual variability on CL and Vc. Stepwise covariate modeling did not identify any reliable covariate for inclusion. The final 500-replicate bootstrap completed with a 100% success rate, supporting the numerical stability and robustness of the final model.

**Final conclusion:** The validated oral 2CMT base model without additional covariates is retained as the qualified final model for this synthetic cohort.

---

## Folder Structure Reviewed

```text
Oral_2CMT/
├── 00_Data_Checkout
├── 01_Base_Model_Development
├── 03_Parameter_Uncertainty
├── 04_GOF
├── 05_VPC
├── 06_SCM
├── 07_Final_Model_Qualification
├── Bootstrap
├── README.md
└── Results
```

---

## 00 Data Checkout

The data checkout step confirmed that the oral synthetic cohort was suitable for PopPK model development and validation.

The oral dataset represented a two-compartment model with first-order absorption and dose input into a depot compartment. The analysis dataset included dosing records and post-dose PK observations. Key covariates included demographic, clinical, laboratory, and tumor-burden variables.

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

**Data checkout conclusion:** The oral dataset was formatted appropriately for `nlmixr2` model development and downstream validation.

---

## 01 Base Model Development

Base model development evaluated oral two-compartment model candidates using FOCEi estimation. The final selected base model was:

```text
Structural model: Oral 2CMT
Absorption: First-order absorption
Residual error: Proportional
IIV: CL and Vc
Estimation: FOCEi
```

### Final Base Model Parameter Estimates

| Parameter | Estimate | Interpretation |
|---|---:|---|
| KA | 0.841 | First-order absorption rate constant |
| CL | 5.217 | Clearance |
| Vc | 18.851 | Central volume |
| Q | 3.243 | Intercompartmental clearance |
| Vp | 29.388 | Peripheral volume |
| prop.sd | 0.161 | Proportional residual error |
| omega CL variance | 0.053 | IIV variance on CL |
| omega Vc variance | 0.257 initially; final bootstrap uncertainty table reported updated final uncertainty summary | IIV variance on Vc |

The selected base model provided stable estimation and biologically reasonable parameter estimates for the synthetic oral cohort.

**Base model conclusion:** Oral 2CMT with proportional residual error and IIV on CL and Vc was selected as the validated base model.

---

## 03 Parameter Uncertainty

A pilot bootstrap was performed during parameter uncertainty evaluation.

### Pilot Bootstrap Summary

| Metric | Result |
|---|---:|
| Attempted bootstrap replicates | 20 |
| Successful bootstrap replicates | 20 |
| Failed bootstrap replicates | 0 |
| Success rate | 100% |

### Pilot Bootstrap Median Estimates

| Parameter | Final Estimate | Bootstrap Median | Bias vs Final |
|---|---:|---:|---:|
| CL | 5.217 | 5.154 | -1.20% |
| KA | 0.841 | 0.854 | +1.55% |
| Q | 3.243 | 3.238 | -0.15% |
| Vc | 18.851 | 19.379 | +2.80% |
| Vp | 29.388 | 29.684 | +1.01% |
| prop.sd | 0.161 | 0.162 | +0.52% |

**Parameter uncertainty conclusion:** The pilot bootstrap supported parameter stability and justified moving forward to GOF, VPC, and SCM.

---

## 04 Goodness-of-Fit Diagnostics

GOF diagnostics were used to assess model fit, residual behavior, and prediction performance.

### GOF Metrics

| Metric | Result |
|---|---:|
| DV vs IPRED correlation | 0.9726 |
| DV vs PRED correlation | 0.9083 |
| IPRED RMSE | 0.2363 |
| PRED RMSE | 0.4207 |
| IPRED MAE | 0.1477 |
| PRED MAE | 0.2757 |
| Mean CWRES | -0.0287 |
| CWRES SD | 0.9807 |
| \|CWRES\| > 2 | 4.57% |
| \|CWRES\| > 3 | 0.43% |

**GOF conclusion:** The model demonstrated acceptable goodness-of-fit and residual behavior.

### Final GOF Figures

These figures were regenerated as part of final model qualification.

#### DV vs PRED

![Final Model DV vs PRED](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_dv_vs_pred.png)

#### DV vs IPRED

![Final Model DV vs IPRED](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_dv_vs_ipred.png)

#### CWRES vs Time

![Final Model CWRES vs Time](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_cwres_vs_time.png)

#### CWRES vs PRED

![Final Model CWRES vs PRED](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_cwres_vs_pred.png)

---

## 05 Visual Predictive Check

The VPC evaluated whether simulated concentration-time profiles from the fitted model reproduced the observed data distribution.

### VPC Coverage Summary

| Time | Observed Coverage Inside Simulated 90% PI |
|---:|---:|
| 0.5 h | 90% |
| 1.0 h | 92% |
| 2.0 h | 86% |
| 4.0 h | 85% |
| 8.0 h | 89% |
| 12.0 h | 90% |
| 24.0 h | 88% |

### VPC Overall Metrics

| Metric | Result |
|---|---:|
| Timepoints evaluated | 7 |
| Median observed coverage | 89% |
| Minimum observed coverage | 85% |
| Maximum observed coverage | 92% |
| 5th percentile outside simulated interval | 0 timepoints |
| Median outside simulated interval | 0 timepoints |
| 95th percentile outside simulated interval | 0 timepoints |

**VPC conclusion:** The VPC was acceptable and supported the predictive adequacy of the oral 2CMT base model.

---

## 06 Stepwise Covariate Modeling

A controlled SCM-style covariate screen was performed to evaluate whether patient-level covariates explained variability in the validated oral 2CMT model.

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
2. Finite objective function
3. Plausible covariate coefficient
4. Forward inclusion p < 0.05
5. Corrected delta OBJF > 3.84
6. AIC sanity check passed
```

### SCM Result

| Metric | Result |
|---|---:|
| Candidate terms tested | 14 |
| Successful fits | 14 |
| Forward inclusion candidates | 0 |
| Final retained covariates | 0 |

Several Vc covariate models produced extreme covariate coefficients and were rejected as invalid. Valid candidate models produced only negligible objective function improvement and did not meet the forward inclusion threshold.

**SCM conclusion:** No reliable covariate was retained. The oral 2CMT base model remained the final selected model.

---

## 07 Final Model Qualification

Final model qualification integrated the full model validation package:

```text
Base model development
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
| Structural model | Oral two-compartment model |
| Absorption | First-order absorption |
| Residual error | Proportional |
| IIV | CL and Vc |
| Estimation | FOCEi |
| Covariates | None retained |
| Final status | Qualified final model |

---

## Final Bootstrap Qualification

A 500-replicate nonparametric bootstrap was performed for the final oral 2CMT model.

### Bootstrap Summary

| Metric | Result |
|---|---:|
| Attempted bootstrap replicates | 500 |
| Successful bootstrap replicates | 500 |
| Failed bootstrap replicates | 0 |
| Success rate | 100% |

The 100% bootstrap success rate supports numerical stability and robustness of the final model.

### Final Bootstrap Parameter Uncertainty

| Parameter | Final Estimate | Bootstrap Median | 95% Bootstrap CI | Bias vs Final |
|---|---:|---:|---:|---:|
| CL | 5.217 | 5.222 | 4.971 to 5.488 | +0.08% |
| KA | 0.841 | 0.827 | 0.512 to 0.990 | -1.70% |
| Q | 3.243 | 3.271 | 2.882 to 3.757 | +0.87% |
| Vc | 18.851 | 18.583 | 11.280 to 21.487 | -1.42% |
| Vp | 29.388 | 29.927 | 27.623 to 34.044 | +1.84% |
| omega CL variance | 0.053 | 0.052 | 0.039 to 0.068 | -2.09% |
| omega Vc variance | 0.066 | 0.069 | 0.046 to 0.102 | +4.12% |
| prop.sd | 0.161 | 0.161 | 0.152 to 0.169 | -0.33% |

### Bootstrap Distribution Figures

#### CL

![Bootstrap Distribution CL](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_bootstrap_distribution_CL.png)

#### KA

![Bootstrap Distribution KA](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_bootstrap_distribution_KA.png)

#### Q

![Bootstrap Distribution Q](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_bootstrap_distribution_Q.png)

#### Vc

![Bootstrap Distribution Vc](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_bootstrap_distribution_Vc.png)

#### Vp

![Bootstrap Distribution Vp](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_bootstrap_distribution_Vp.png)

#### Proportional Residual Error

![Bootstrap Distribution prop.sd](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_bootstrap_distribution_prop.sd.png)

#### Omega CL Variance

![Bootstrap Distribution omega CL](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_bootstrap_distribution_omega_eta_cl_var.png)

#### Omega Vc Variance

![Bootstrap Distribution omega Vc](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_bootstrap_distribution_omega_eta_vc_var.png)

**Bootstrap conclusion:** The final model was numerically stable and parameter estimates were robust under resampling.

---

## ETA Diagnostics

ETA diagnostics were reviewed for CL and Vc.

### ETA Summary

| Metric | Result |
|---|---:|
| Number of subjects | 100 |
| ETA CL mean | 0.0033 |
| ETA CL SD | 0.2215 |
| ETA Vc mean | 0.0015 |
| ETA Vc SD | 0.2339 |

ETA values for CL and Vc were centered near zero, supporting the adequacy of the individual random-effects structure.

### ETA Figures

#### ETA CL Distribution

![ETA CL Distribution](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_eta_cl_distribution.png)

#### ETA Vc Distribution

![ETA Vc Distribution](07_Final_Model_Qualification/Results/Figures/oral_2cmt_final_eta_vc_distribution.png)

**ETA conclusion:** ETA distributions were centered near zero without evidence of severe instability.

---

## Residual-Covariate Diagnostics

Residual-covariate correlations were reviewed to assess whether remaining unexplained residual patterns were associated with baseline covariates.

### CWRES-Covariate Correlations

| Covariate | Correlation with CWRES |
|---|---:|
| AGE | 0.139 |
| SEX_MALE | -0.139 |
| WT | -0.379 |
| CRCL | -0.329 |
| ECOG1 | 0.063 |
| ALB | 0.012 |
| HGB | -0.112 |

Most covariates showed weak correlation with CWRES. WT and CRCL showed moderate negative correlations, but neither produced a stable, statistically meaningful, and plausible covariate model during corrected SCM.

**Residual-covariate conclusion:** Residual diagnostics did not identify a covariate effect strong enough to override the corrected SCM result. No covariate was retained.

---

## Overall Final Model Qualification Interpretation

The final oral 2CMT model was qualified using base model evaluation, parameter uncertainty, GOF diagnostics, VPC, SCM, ETA/residual diagnostic review, and a 500-replicate bootstrap.

The model showed:

```text
Stable base model estimation
Acceptable GOF diagnostics
Acceptable VPC performance
No reliable covariate retained by corrected SCM
ETA distributions centered near zero
No severe residual-covariate instability
500/500 successful bootstrap replicates
Bootstrap medians close to final model estimates
```

Although modest residual-covariate correlations were observed for WT and CRCL, these did not translate into stable or statistically meaningful covariate effects during SCM. Therefore, no covariate was added to the final model.

**Final conclusion:** The oral two-compartment base model with first-order absorption, proportional residual error, and IIV on CL and Vc is retained as the qualified final model for the synthetic oral cohort.

---

## Recommended GitHub Files to Preserve

Recommended files to preserve in the repository include:

```text
Oral_2CMT/README.md
Oral_2CMT/00_Data_Checkout/
Oral_2CMT/01_Base_Model_Development/
Oral_2CMT/03_Parameter_Uncertainty/
Oral_2CMT/04_GOF/
Oral_2CMT/05_VPC/
Oral_2CMT/06_SCM/
Oral_2CMT/07_Final_Model_Qualification/
Oral_2CMT/Oral_2CMT_Total_Model_Validation_Report.md
```

Large simulation or individual bootstrap fit files can remain untracked unless intentionally archived.
