# AI08 — AI-Informed Model Qualification

## Overview

AI08 performs formal model qualification of the AI-informed oral 2-compartment PopPK model produced by AI07.

The qualified AI08 model contains:

- **CRCL → CL**
- **WT → CL**
- **WT → Vc**

AI08 does **not** perform additional covariate selection. Its purpose is to determine whether the AI-informed model is statistically, diagnostically, and simulation-wise credible enough to proceed to AI09 final comparison.

> **ML finds patterns → Consensus prioritizes → nlmixr2 formally tests → Scientist decides**

Final AI08 decision:

```text
AI08_MODEL_QUALIFICATION = PASS
READY_FOR_AI09 = TRUE
```

---

## Stage Status

| Component | Status |
|---|---|
| Parameter / fit diagnostics | PASS |
| GOF diagnostics | PASS |
| ETA diagnostics | PASS |
| Shrinkage diagnostics | PASS |
| IIV diagnostics | PASS |
| Residual-covariate diagnostics | PASS |
| VPC smoke test | PASS |
| VPC qualification | PASS |
| NPDE smoke test | PASS |
| NPDE qualification | PASS with sensitivity note |
| Bootstrap smoke test | PASS |
| Final 500-replicate bootstrap | PASS |
| **Overall AI08 qualification** | **PASS** |
| **Ready for AI09** | **TRUE** |

---

# 1. Input Model

AI08 qualifies the AI07 cumulative fit:

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Fits/AI_CUMULATIVE.rds
```

Model snapshot:

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Models/AI_CUMULATIVE_model.txt
```

The fitted object contains 700 observations from 100 subjects and includes PRED, IPRED, CWRES, ETAs, fitted parameters, omega, subject covariates, and simulation metadata.

---

# 2. AI-Informed Covariate Model

The final AI-informed covariate structure is:

```text
CRCL → CL
WT   → CL
WT   → Vc
```

Approximate continuous covariate structure:

```text
CL =
exp(tcl + eta_cl)
× (CRCL / 95.5575363246)^theta_crcl_cl
× (WT   / 70.3280328182)^theta_wt_cl

Vc =
exp(tvc + eta_vc)
× (WT / 70.3280328182)^theta_wt_vc
```

Observed centering references:

```text
CRCL reference ≈ 95.5575363246
WT reference   ≈ 70.3280328182
```

These references were derived from the observed analysis dataset.

---

# 3. Final Parameter Estimates

| Parameter | Estimate |
|---|---:|
| tka | -0.1292 |
| tcl | 1.6842 |
| tvc | 2.9840 |
| tq | 1.1505 |
| tvp | 3.3863 |
| prop.sd | 0.1609 |
| theta_crcl_cl | 0.5185 |
| theta_wt_cl | 0.6549 |
| theta_wt_vc | 1.0597 |

AI covariate coefficients:

```text
CRCL → CL   theta = 0.5185
WT   → CL   theta = 0.6549
WT   → Vc   theta = 1.0597
```

IIV variances:

```text
omega_eta_cl = 0.02760
omega_eta_vc = 0.03910
```

Corresponding omega SDs:

```text
ETA_CL SD ≈ 0.166
ETA_Vc SD ≈ 0.198
```

---

# 4. Fit Statistics

The cumulative AI-informed model produced approximately:

```text
OBJF = -1648.20
AIC  = -339.69
BIC  = -289.63
```

Relative to the qualified reference model:

```text
ΔOFV = -99.67
ΔAIC = -93.67
ΔBIC = -80.02
```

These improvements were established in AI07. AI08 required independent qualification beyond objective criteria.

---

# 5. Goodness-of-Fit

Numerical GOF results:

```text
DV–PRED correlation   = 0.9359
DV–IPRED correlation  = 0.9719

PRED RMSE              = 0.3540
IPRED RMSE             = 0.2385

PRED MAE               = 0.2337
IPRED MAE              = 0.1485

CWRES mean             = -0.0184
CWRES SD               = 0.9936

|CWRES| > 2            = 4.57%
|CWRES| > 3            = 0.43%
```

GOF figures include:

- DV vs PRED
- DV vs IPRED
- CWRES vs TIME
- CWRES vs PRED
- CWRES distribution
- CWRES QQ plot

**GOF status: PASS**

---

# 6. ETA, IIV, and Shrinkage

Subject-level ETA summaries:

```text
ETA_CL mean = 0.00125
ETA_CL SD   = 0.1561

ETA_Vc mean = 0.00100
ETA_Vc SD   = 0.1721
```

Shrinkage:

```text
ETA_CL shrinkage ≈ 6.0%
ETA_Vc shrinkage ≈ 13.0%
```

**ETA / shrinkage status: PASS**

---

# 7. Residual-Covariate Diagnostics

After incorporation of the AI-selected covariates:

```text
WT vs CWRES correlation    =  0.00118
CRCL vs CWRES correlation  = -0.0266
```

Both are essentially zero.

This is a key scientific result because WT and CRCL were notable residual signals in the classical qualified model.

The AI-informed covariate structure therefore appears to explain meaningful between-subject structure rather than merely improving OFV.

**Residual-covariate status: PASS**

---

# 8. Visual Predictive Check

## Design

```text
Simulation replicates: 200
Subjects per replicate: 100
Observations per replicate: 700
Total simulated observations: 140,000
Dose: 100
Sampling times: 0.5, 1, 2, 4, 8, 12, 24
```

The VPC simulator preserved subject WT and CRCL, fitted AI covariate functions, IIV, proportional residual error, oral 2CMT structure, and original dosing/sampling design.

A 10-replicate smoke test passed before the final VPC.

## Final VPC Results

| Time | Observed data inside simulated 90% PI |
|---:|---:|
| 0.5 | 90% |
| 1 | 92% |
| 2 | 88% |
| 4 | 87% |
| 8 | 86% |
| 12 | 87% |
| 24 | 87% |

Overall:

```text
Median 90% PI coverage = 87%
Minimum coverage       = 86%
Maximum coverage       = 92%
```

Percentile checks:

```text
Observed 5th percentile outside simulated interval:   0
Observed median outside simulated interval:           0
Observed 95th percentile outside simulated interval:  1
```

**VPC qualification: PASS**

---

# 9. NPDE Qualification

## Native nlmixr2est Investigation

Installed modeling stack:

```text
nlmixr2    5.0.0
nlmixr2est 6.0.1
rxode2     5.1.2
```

`nlmixr2est 6.0.1` contains `addNpde()`, but the native NPDE smoke run failed during the internal simulation handoff because the internal `rxSolve()` path did not receive all parameters required to solve the stored AI cumulative model.

Diagnostic inspection showed that `AI_CUMULATIVE.rds` itself remained intact and contained:

- fitted fixed effects
- omega
- simulation metadata
- the 800-row event dataset
- model UI
- subject covariates

No package upgrade and no AI07 refit were performed.

## Final NPDE Engine

Final NPDE qualification used:

```text
CRAN package: npde
Version:      3.5
```

The validated 200-replicate VPC simulations were reused. No new PK simulations were required.

## Primary NPDE Analysis

Primary settings:

```text
Simulations:          200
Observations:         700
ties:                 FALSE
decorrelation method: Cholesky
```

Results:

```text
NPDE mean      = 0.0552
NPDE SD        = 1.05
NPDE variance  = 1.104
NPDE median    = 0.0512

Mean test p-value       = 0.495
Variance test p-value   = 0.176
Normality p-value       = 0.154
Global test p-value     = 0.154
```

Trend diagnostics:

```text
NPDE vs TIME Spearman correlation       = -0.0044
NPDE vs prediction Spearman correlation = -0.0140
```

No meaningful systematic NPDE trend was detected.

## Ties Sensitivity Analysis

Secondary analysis:

```text
ties = TRUE
```

Results:

```text
NPDE mean      = 0.0410
NPDE variance  = 1.078

Mean p-value       = 0.889
Variance p-value   = 0.447
Normality p-value  = 0.044
Global p-value     = 0.044
```

This was retained as a documented sensitivity note rather than treated as a qualification failure because the prespecified smoothed primary analysis passed, mean and variance remained close to expected values, no meaningful NPDE trend was present, and VPC/GOF/bootstrap diagnostics were supportive.

**NPDE qualification: PASS WITH SENSITIVITY NOTE**

---

# 10. Bootstrap Qualification

## Design

AI08 used a subject-level nonparametric bootstrap.

Each replicate:

1. sampled 100 subjects with replacement;
2. copied each selected subject's complete event history;
3. assigned a new bootstrap subject ID;
4. preserved WT and CRCL;
5. preserved one dose and seven observations per subject;
6. refit the full AI cumulative model using FOCEI.

Bootstrap dataset QC confirmed:

```text
Rows per replicate:       800
Bootstrap subjects:       100
Dose records:             100
Observation records:      700
WT values per subject:    exactly 1
CRCL values per subject:  exactly 1
Dose records per subject: exactly 1
Observations per subject: exactly 7
```

## 20-Replicate Smoke Bootstrap

```text
Replicates attempted: 20
Successful fits:      20
Success rate:         100%
```

Pilot AI theta results:

```text
theta_crcl_cl:
  final  = 0.519
  median = 0.486
  bias   = -6.24%

theta_wt_cl:
  final  = 0.655
  median = 0.680
  bias   = +3.89%

theta_wt_vc:
  final  = 1.060
  median = 1.09
  bias   = +2.52%
```

## Final 500-Replicate Bootstrap

```text
Bootstrap replicates attempted: 500
Successful bootstrap fits:      491
Failed/review fits:              9
Success rate:                    98.2%
```

Stability gate:

```text
Required for PASS: >=95%
Observed:          98.2%
Status:            PASS
```

Parameter qualification:

```text
Parameters with final estimate outside empirical 95% CI: 0
Parameters with absolute bootstrap median bias >20%:     0
Total parameter flags:                                    0
```

AI covariate bootstrap centers:

| Parameter | Final Estimate | Bootstrap Mean | Bootstrap Median |
|---|---:|---:|---:|
| theta_crcl_cl | 0.519 | 0.516 | 0.522 |
| theta_wt_cl | 0.655 | 0.647 | 0.657 |
| theta_wt_vc | 1.060 | 1.07 | 1.07 |

**Bootstrap qualification: PASS**

---

# 11. Overall Qualification Decision

```text
Parameter / fit diagnostics       PASS
GOF                               PASS
ETA diagnostics                   PASS
Shrinkage                         PASS
IIV diagnostics                   PASS
Residual-covariate diagnostics    PASS
VPC                               PASS
NPDE                              PASS WITH SENSITIVITY NOTE
Bootstrap                         PASS
```

Final decision:

```text
AI08_MODEL_QUALIFICATION = PASS
READY_FOR_AI09 = TRUE
```

---

# 12. Scientific Interpretation

AI07 established that the AI-informed covariate relationships improved formal NLME model fit.

AI08 provides evidence that those improvements are not limited to OFV/AIC/BIC.

The AI-informed model also:

- maintains strong population and individual prediction;
- retains well-centered CWRES behavior;
- has acceptable ETA shrinkage;
- substantially removes prior residual WT and CRCL signal;
- reproduces the observed concentration distribution in VPC;
- passes the primary NPDE analysis;
- shows no meaningful NPDE trend over time or prediction;
- maintains stable parameter estimates under subject-level bootstrap resampling; and
- achieves a 98.2% successful-fit rate across 500 bootstrap replicates.

The cumulative evidence supports progression to AI09.

---

# 13. AI08 Output Structure

Primary results are stored under:

```text
projects/oral_ai_validation/results/08_AI_Model_Qualification/
```

Expected structure:

```text
08_AI_Model_Qualification/
├── README.md
├── Tables/
├── Figures/
├── VPC/
├── NPDE/
└── Bootstrap/
```

Important final result tables include:

```text
Tables/
├── ai08_fit_metrics.csv
├── ai08_parameter_estimates.csv
├── ai08_gof_metrics.csv
├── ai08_eta_summary.csv
├── ai08_shrinkage_summary.csv
├── ai08_iiv_summary.csv
├── ai08_residual_covariate_summary.csv
├── ai08_ai_selected_residual_covariates.csv
├── ai08_vpc_summary.csv
├── ai08_vpc_coverage_by_time.csv
├── ai08_vpc_final_interpretation.csv
├── ai08_npde_summary_200rep.csv
├── ai08_npde_by_time_200rep.csv
├── ai08_npde_trend_summary_200rep.csv
├── ai08_npde_ties_sensitivity_200rep.csv
├── ai08_bootstrap_500_summary.csv
├── ai08_bootstrap_500_parameter_uncertainty.csv
├── ai08_bootstrap_500_ai_theta_summary.csv
└── ai08_bootstrap_500_interpretation.csv
```

Qualification figures include GOF, CWRES, ETA, VPC, NPDE, and bootstrap-distribution plots.

---

# 14. Large / Intermediate Files

The following are useful for reproducibility but generally should not be committed to normal Git history unless intentionally archiving them:

```text
VPC/ai08_vpc_simulated_data_200rep.rds
NPDE/*.rds
Bootstrap/ReplicateResults/
Bootstrap/ReviewFits/
Bootstrap/SmokeFits/
Bootstrap/Fits/
```

The 500 checkpoint CSV files are useful for restartability and audit but are not required for the source-code checkpoint once aggregate bootstrap tables have been retained.

---

# 15. Production Scripts

Primary AI08 scripts:

```text
scripts/ai08_vpc_qualification.R
scripts/ai08_npde_qualification.R
scripts/ai08_bootstrap_smoke.R
scripts/ai08_bootstrap_qualification.R
```

Temporary pre-fix scripts and debugging copies should not be treated as production workflow files.

---

# 16. Reproducibility Notes

## VPC

```text
200 simulation replicates
seed = 20260706
```

## NPDE

```text
engine = CRAN npde 3.5
simulations = 200
primary ties = FALSE
sensitivity ties = TRUE
```

## Bootstrap

```text
500 subject-level replicates
FOCEI estimation
success threshold = 95%
```

The production bootstrap uses per-replicate checkpoint CSV files so interrupted runs can resume without repeating completed replicates.

---

# 17. Handoff to AI09

AI09 should compare:

```text
Classical Qualified Model
          vs
AI-Informed Qualified Model
```

Recommended comparison domains:

1. OFV / AIC / BIC
2. fixed-effect estimates
3. covariate effects
4. IIV
5. shrinkage
6. GOF
7. residual-covariate structure
8. VPC
9. NPDE where available
10. bootstrap uncertainty
11. model complexity
12. mechanistic plausibility
13. clinical/scientific interpretation

Central AI09 question:

> **Does the qualified AI-informed model provide a meaningful scientific and predictive advantage over the qualified classical model, and is the added complexity justified?**

---

# Final Status

```text
AI02 XGBoost                     PASS
AI03 SHAP                        PASS
AI04 SGNN V3                     PASS
AI05 Consensus                   PASS
AI06 Model Specification         PASS
AI07 NLME Refit                  PASS
AI08 Model Qualification         PASS

READY_FOR_AI09                   TRUE
```

---

## Qualification Statement

The AI-informed cumulative oral 2CMT PopPK model successfully completed AI08 model qualification.

The model demonstrated acceptable parameter behavior, goodness-of-fit, residual diagnostics, VPC performance, primary NPDE behavior, and bootstrap stability. The AI-selected CRCL and WT covariate relationships substantially reduced the corresponding residual-covariate structure, while all three AI covariate coefficients remained stable under 500-replicate subject-level bootstrap evaluation.

The model is therefore considered **qualified for progression to AI09 final model comparison**.
