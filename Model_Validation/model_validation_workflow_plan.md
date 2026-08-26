# Model Validation Workflow Plan

## Purpose

This folder organizes population pharmacokinetic (PopPK) model development, validation, and covariate qualification workflows for two synthetic cohort structures:

1. Oral two-compartment model with first-order absorption
2. IV bolus/direct central-dose two-compartment model

The goal is to follow a more standard PopPK model-development sequence before performing stepwise covariate modeling (SCM) or AI-assisted covariate selection.


```text
Synthetic cohort
↓
Data checkout
↓
Base model development
↓
Model diagnostics
↓
Parameter uncertainty
↓
SCM / covariate model qualification
↓
Final model qualification
↓
AI-assisted covariate comparison
```

This structure keeps structural model development, statistical model evaluation, covariate modeling, and final model qualification as separate steps.

---

## Folder Structure

Recommended organization:

```text
Model_Validation/
├── README.md
├── Oral_2CMT/
│   ├── 00_Data_Checkout/
│   ├── 01_Base_Model_Development/
│   ├── 02_Model_Diagnostics/
│   ├── 03_Parameter_Uncertainty/
│   ├── 04_Covariate_Modeling_SCM/
│   └── 05_Model_Qualification/
└── IV_Bolus_2CMT/
    ├── 00_Data_Checkout/
    ├── 01_Base_Model_Development/
    ├── 02_Model_Diagnostics/
    ├── 03_Parameter_Uncertainty/
    ├── 04_Covariate_Modeling_SCM/
    └── 05_Model_Qualification/
```

The two structural models should be developed and qualified in parallel using the same general workflow.

---

# 1. Data Checkout

## Objective

Confirm that the generated synthetic cohort is ready for model development.

The cohort-generation Markdown already performs extensive simulation and exploratory summaries. Therefore, this step should be a lightweight verification step rather than a second full cohort-generation workflow.

## Oral 2CMT Source Data

```text
Synthetic_Cohort/Upd_Scaled_Syn_Cohort_2_Cmpt_oral/
```

Primary file:

```text
updated_sim_data.csv
```

## IV Bolus 2CMT Source Data

```text
Synthetic_Cohort/Updated_Scaled_Syn_Cohort_2_Cmpt_IV_Bolus/
```

Primary file:

```text
updated_sim_data.csv
```

## Checks

Each data checkout should confirm:

- Number of subjects
- Number of observations
- Number of dose records
- Number of observation records
- Sampling times
- Dose amount
- Missing values
- Concentration range
- PK parameter ranges
- Baseline covariate distributions
- Presence of required modeling columns

## Suggested Output Files

```text
data_checkout_summary.csv
covariate_distribution_summary.csv
pk_parameter_summary.csv
concentration_time_profile_check.png
```

---

# 2. Base Model Development

## Objective

Develop and qualify the structural and statistical base model before covariate testing.

SCM should not be performed until the base model has been checked for:

- Structural plausibility
- Parameter plausibility
- Residual error behavior
- Estimation stability
- Runtime and convergence behavior
- Diagnostic acceptability

---

## 2.1 Oral Two-Compartment Base Model

Folder:

```text
Model_Validation/Oral_2CMT/01_Base_Model_Development/
```

Suggested R Markdown:

```text
Base_Model_Development_Oral_2CMT.Rmd
```

### Base Structural Model

The oral model should include:

```text
Depot compartment
Central compartment
Peripheral compartment
First-order absorption
First-order elimination
Intercompartmental distribution
```

Model structure:

```text
d/dt(depot) = -KA * depot

d/dt(centr) = KA * depot
              - (CL / Vc) * centr
              - (Q / Vc) * centr
              + (Q / Vp) * peri

d/dt(peri)  = (Q / Vc) * centr
              - (Q / Vp) * peri

cp = centr / Vc
```

### Base Parameters

Expected approximate values from the synthetic cohort:

| Parameter | Approximate Value | Description |
|---|---:|---|
| KA | 1.0 1/h | Absorption rate constant |
| CL | 5.25 L/h | Clearance |
| Vc | 21 L | Central volume |
| Q | 3 L/h | Intercompartmental clearance |
| Vp | 31 L | Peripheral volume |
| Proportional error | 0.15 | Residual error |

### Candidate Residual Error Models

Evaluate:

```text
Oral 2CMT + proportional residual error
Oral 2CMT + additive residual error
Oral 2CMT + combined additive + proportional residual error
```

### Candidate IIV Structures

Evaluate:

```text
IIV on CL and Vc
IIV on CL, Vc, Q, and Vp
Optional: IIV on KA if justified
```

Because KA is fixed at 1.0 in the synthetic truth, IIV on KA should not be introduced automatically.

### Estimation Methods

Evaluate:

```text
FOCEi
SAEM
```

FOCEi should be used as the primary method for objective-function based model comparisons. SAEM can be used as a sensitivity or stability check.

### Suggested Output Files

```text
base_model_comparison_oral_2cmt.csv
base_model_parameter_estimates_oral_2cmt.csv
base_model_runtime_log_oral_2cmt.csv
selected_base_model_oral_2cmt.rds
```

---

## 2.2 IV Bolus Two-Compartment Base Model

Folder:

```text
Model_Validation/IV_Bolus_2CMT/01_Base_Model_Development/
```

Suggested R Markdown:

```text
Base_Model_Development_IV_Bolus_2CMT.Rmd
```

### Base Structural Model

The IV bolus model should include:

```text
Central compartment
Peripheral compartment
Direct dose into central compartment
First-order elimination
Intercompartmental distribution
```

Model structure:

```text
d/dt(centr) = - (CL / Vc) * centr
              - (Q / Vc) * centr
              + (Q / Vp) * peri

d/dt(peri)  = (Q / Vc) * centr
              - (Q / Vp) * peri

cp = centr / Vc
```

### Base Parameters

Expected approximate values from the synthetic cohort:

| Parameter | Approximate Value | Description |
|---|---:|---|
| CL | 5.25 L/h | Clearance |
| Vc | 21 L | Central volume |
| Q | 3 L/h | Intercompartmental clearance |
| Vp | 31 L | Peripheral volume |
| Proportional error | 0.15 | Residual error |

### Candidate Residual Error Models

Evaluate:

```text
IV bolus 2CMT + proportional residual error
IV bolus 2CMT + additive residual error
IV bolus 2CMT + combined additive + proportional residual error
```

### Candidate IIV Structures

Evaluate:

```text
IIV on CL and Vc
IIV on CL, Vc, Q, and Vp
```

### Estimation Methods

Evaluate:

```text
FOCEi
SAEM
```

FOCEi should be used as the primary method for objective-function based model comparisons. SAEM can be used as a sensitivity or stability check.

### Suggested Output Files

```text
base_model_comparison_iv_bolus_2cmt.csv
base_model_parameter_estimates_iv_bolus_2cmt.csv
base_model_runtime_log_iv_bolus_2cmt.csv
selected_base_model_iv_bolus_2cmt.rds
```

---

# 3. Model Diagnostics

## Objective

Evaluate whether the selected base model adequately describes the observed data before covariate modeling.

Folder examples:

```text
Model_Validation/Oral_2CMT/02_Model_Diagnostics/
Model_Validation/IV_Bolus_2CMT/02_Model_Diagnostics/
```

## Diagnostic Plots

Generate:

```text
DV vs PRED
DV vs IPRED
Residuals vs TIME
Residuals vs PRED
Observed vs predicted concentration-time profiles
ETA distributions
ETA vs covariates
Residual distribution
```

If available and feasible:

```text
CWRES plots
IWRES plots
NPDE plots
VPC
Prediction-corrected VPC
Shrinkage summaries
```

## Suggested Output Files

```text
gof_dv_vs_pred.png
gof_dv_vs_ipred.png
residuals_vs_time.png
residuals_vs_pred.png
eta_distribution_plots.png
eta_covariate_plots.png
diagnostic_summary.csv
```

---

# 4. Parameter Uncertainty

## Objective

Quantify uncertainty in estimated population parameters, random-effect variances, and residual error terms.

Folder examples:

```text
Model_Validation/Oral_2CMT/03_Parameter_Uncertainty/
Model_Validation/IV_Bolus_2CMT/03_Parameter_Uncertainty/
```

## Initial Approach

Start with:

```text
Standard errors
Relative standard errors
Confidence intervals
Covariance diagnostics
Parameter correlation matrix
```

## Optional Approaches

If feasible:

```text
Bootstrap
Sampling importance resampling-style workflow
Case-deletion sensitivity
```

## Suggested Output Files

```text
parameter_uncertainty_summary.csv
parameter_rse_table.csv
parameter_confidence_intervals.csv
bootstrap_summary.csv
```

---

# 5. Covariate Modeling / SCM

## Objective

Evaluate covariate effects only after the base model has been developed and diagnosed.

Folder examples:

```text
Model_Validation/Oral_2CMT/04_Covariate_Modeling_SCM/
Model_Validation/IV_Bolus_2CMT/04_Covariate_Modeling_SCM/
```

## SCM Inputs

SCM should use:

```text
Selected base structural/statistical model
Pre-specified candidate covariate list
Validated fit-success criteria
Post-fit plausibility checks
```

## Candidate Covariates

Current pre-specified synthetic truth relationships:

| Parameter | Candidate Covariates |
|---|---|
| CL | WT, CRCL, ALB, AGE, SEX, ECOG |
| Vc | WT, SEX |
| Vp | WT |
| Q | None |
| HGB on CL | Exploratory only |

## SCM Rules

Use:

```text
Forward inclusion threshold: p < 0.05, ΔOBJF <= -3.84
Backward elimination threshold: p < 0.01, ΔOBJF >= +6.63
```

## Post-Fit Validity Rules

Do not allow a covariate model into forward or backward selection if it has:

```text
Nonfinite OBJF, AIC, or BIC
Implausible theta estimates
Extreme PK parameter estimates
Residual error collapse
Solver warnings or numerical failure
```

Suggested validity filter:

```text
abs(theta) <= 3
Residual proportional error between 0.03 and 0.5
Typical PK parameters within plausible simulated ranges
```

## Suggested Output Files

```text
scm_single_covariate_screening_validated.csv
scm_forward_inclusion_history.csv
scm_backward_elimination_history.csv
final_scm_model.rds
final_scm_summary.csv
```

---

# 6. Final Model Qualification

## Objective

Qualify the final selected model after covariate modeling.

Folder examples:

```text
Model_Validation/Oral_2CMT/05_Model_Qualification/
Model_Validation/IV_Bolus_2CMT/05_Model_Qualification/
```

## Qualification Outputs

Generate:

```text
Final GOF plots
Final residual diagnostics
Final ETA diagnostics
VPC or pcVPC
NPDE if feasible
Simulation-based checks
Base vs final model comparison
Parameter uncertainty summary
```

## Suggested Output Files

```text
final_gof_dv_vs_pred.png
final_gof_dv_vs_ipred.png
final_vpc.png
final_npde_summary.csv
base_vs_final_model_comparison.csv
model_qualification_summary.csv
```

---

# 7. AI-Assisted Covariate Comparison

## Objective

Compare classical PopPK covariate modeling against AI-assisted covariate discovery.

This step should occur only after the classical base model and SCM workflow are stable.

## Methods to Compare

```text
Classical SCM
XGBoost covariate ranking
SHAP global importance
SHAP interaction/rule suggestions
Stochastic Gate Neural Network feature selection
Known synthetic truth
```

## Suggested Output Files

```text
scm_vs_ai_covariate_comparison.csv
truth_recovery_summary.csv
method_agreement_table.csv
method_agreement_heatmap.png
```

---

# Immediate Next Steps

## Step 1: Create folder structure

```bash
cd ~/AI-integrated-PopPK-model

mkdir -p "Model_Validation/Oral_2CMT/00_Data_Checkout"
mkdir -p "Model_Validation/Oral_2CMT/01_Base_Model_Development"
mkdir -p "Model_Validation/Oral_2CMT/02_Model_Diagnostics"
mkdir -p "Model_Validation/Oral_2CMT/03_Parameter_Uncertainty"
mkdir -p "Model_Validation/Oral_2CMT/04_Covariate_Modeling_SCM"
mkdir -p "Model_Validation/Oral_2CMT/05_Model_Qualification"

mkdir -p "Model_Validation/IV_Bolus_2CMT/00_Data_Checkout"
mkdir -p "Model_Validation/IV_Bolus_2CMT/01_Base_Model_Development"
mkdir -p "Model_Validation/IV_Bolus_2CMT/02_Model_Diagnostics"
mkdir -p "Model_Validation/IV_Bolus_2CMT/03_Parameter_Uncertainty"
mkdir -p "Model_Validation/IV_Bolus_2CMT/04_Covariate_Modeling_SCM"
mkdir -p "Model_Validation/IV_Bolus_2CMT/05_Model_Qualification"
```

## Step 2: Start with oral base model development

Create:

```text
Model_Validation/Oral_2CMT/01_Base_Model_Development/Base_Model_Development_Oral_2CMT.Rmd
```

This should compare:

```text
FOCEi proportional error
FOCEi additive error
FOCEi combined error
SAEM proportional error
SAEM combined error
Candidate IIV structures
```

## Step 3: Repeat for IV bolus base model development

Create:

```text
Model_Validation/IV_Bolus_2CMT/01_Base_Model_Development/Base_Model_Development_IV_Bolus_2CMT.Rmd
```

This should compare:

```text
FOCEi proportional error
FOCEi additive error
FOCEi combined error
SAEM proportional error
SAEM combined error
Candidate IIV structures
```

## Step 4: Do not run SCM again yet

SCM should be revisited only after the base model development, diagnostics, and parameter uncertainty workflows have been completed.

---

# References

This workflow is informed by standard PopPK model-development practice, including:

- PAGE best-practice materials for PopPK model building
- General PopPK model-development guidance emphasizing data, structural model, statistical model, covariate model, and software as separate components
- Model evaluation and qualification frameworks for pharmacometric model development
