# AI09 — Final Qualified-Model Comparison

## Overview

AI09 is the final comparative stage of the AI-integrated PopPK workflow.

Its purpose is to compare two independently qualified oral 2-compartment PopPK models:

1. the **classical qualified oral 2CMT model**, and
2. the **qualified AI-informed oral 2CMT model**.

AI09 performs a **read-only comparison** of final qualification outputs. It does not perform additional model fitting, covariate selection, or parameter estimation.

The central question is:

> **Does the independently qualified AI-informed model provide enough scientific and predictive benefit over the independently qualified classical model to justify its added covariate complexity?**

Final AI09 decision:

```text
AI09_FINAL_DECISION = AI-INFORMED PREFERRED
```

---

# 1. Models Compared

## Classical Qualified Model

The classical model is the qualified oral 2-compartment PopPK model with:

- first-order absorption;
- proportional residual error;
- no retained covariates after the classical covariate workflow.

Classical qualification status:

```text
PASS
```

## AI-Informed Qualified Model

The AI-informed model retains three covariate effects:

```text
CRCL → CL
WT   → CL
WT   → Vc
```

Approximate covariate structure:

```text
CL =
exp(tcl + eta_cl)
× (CRCL / 95.5575363246)^theta_crcl_cl
× (WT   / 70.3280328182)^theta_wt_cl

Vc =
exp(tvc + eta_vc)
× (WT / 70.3280328182)^theta_wt_vc
```

AI-informed qualification status:

```text
PASS
```

---

# 2. Final AI09 Decision

The final AI09 comparison concludes:

```text
AI-INFORMED PREFERRED
```

The AI-informed model is preferred because it:

- substantially improves penalized likelihood criteria;
- improves population-level prediction;
- reduces unexplained ETA variability;
- nearly eliminates the previously observed WT–CWRES residual relationship;
- substantially reduces the previously observed CRCL–CWRES residual relationship;
- passes independent GOF, VPC, NPDE, and bootstrap qualification;
- retains stable AI covariate coefficients under bootstrap resampling; and
- remains preferred even after model complexity is penalized through BIC.

The decision is therefore not based on OFV alone.

---

# 3. Fit Criteria Comparison

| Metric | Classical | AI-Informed | AI − Classical | Preferred |
|---|---:|---:|---:|---|
| OBJF | -1548.53 | -1648.20 | -99.67 | AI-informed |
| AIC | -246.01 | -339.69 | -93.67 | AI-informed |
| BIC | -209.61 | -289.63 | -80.02 | AI-informed |

Interpretation:

```text
ΔOFV ≈ -99.7
ΔAIC ≈ -93.7
ΔBIC ≈ -80.0
```

Lower AIC and BIC are preferred.

The substantially lower BIC is especially important because the AI-informed model contains three additional covariate-effect parameters. The improvement therefore remains favorable even after penalizing the added model complexity.

**Fit-criteria result: AI-INFORMED PREFERRED**

---

# 4. Population Prediction Comparison

| Metric | Classical | AI-Informed | Improvement |
|---|---:|---:|---:|
| PRED RMSE | 0.421 | 0.354 | 15.9% |
| PRED MAE | 0.276 | 0.234 | 15.2% |

The AI-informed model therefore improves population-level prediction error by approximately:

```text
PRED RMSE: 15.9%
PRED MAE:  15.2%
```

This is an important distinction because individual prediction was already strong in the classical model. The principal benefit of the AI-informed covariate model is improved explanation of systematic between-subject differences at the population level.

**Population prediction result: AI-INFORMED PREFERRED**

---

# 5. Individual Prediction Context

Both models retain strong individual prediction performance.

Classical:

```text
DV–IPRED correlation ≈ 0.973
IPRED RMSE            ≈ 0.236
IPRED MAE             ≈ 0.148
```

AI-informed:

```text
DV–IPRED correlation ≈ 0.972
IPRED RMSE            ≈ 0.239
IPRED MAE             ≈ 0.148
```

These values are essentially similar.

This supports the interpretation that the main benefit of the AI-informed model is not improved individual fit after ETA estimation, but improved **population-level explanation of between-subject variability**.

---

# 6. ETA Variability Comparison

Empirical ETA variability decreased in the AI-informed model.

| ETA | Classical SD | AI-Informed SD | Reduction | Percent Reduction |
|---|---:|---:|---:|---:|
| ETA_CL | 0.221 | 0.156 | 0.065 | 29.5% |
| ETA_Vc | 0.234 | 0.172 | 0.062 | 26.4% |

Interpretation:

```text
ETA_CL empirical SD reduction ≈ 29.5%
ETA_Vc empirical SD reduction ≈ 26.4%
```

The AI-informed covariates explain a meaningful portion of variability that remained unexplained in the classical model.

AI model omega estimates:

```text
omega_eta_cl variance = 0.0276
omega_eta_vc variance = 0.0391
```

Corresponding model omega SDs:

```text
ETA_CL omega SD ≈ 0.166
ETA_Vc omega SD ≈ 0.198
```

**ETA variability result: AI-INFORMED PREFERRED**

---

# 7. Residual-Covariate Structure

The residual-covariate comparison is one of the most important scientific findings in AI09.

## WT

Classical:

```text
WT vs CWRES correlation = -0.379
```

AI-informed:

```text
WT vs CWRES correlation = 0.00118
```

The residual WT signal is essentially eliminated.

## CRCL

Classical:

```text
CRCL vs CWRES correlation = -0.329
```

AI-informed:

```text
CRCL vs CWRES correlation = -0.0266
```

The residual CRCL signal is substantially reduced.

This provides direct evidence that the AI-informed covariates are explaining structured residual variability rather than merely improving objective-function criteria through added flexibility.

**Residual-covariate result: AI-INFORMED PREFERRED**

---

# 8. Qualification Comparison

| Domain | Classical | AI-Informed |
|---|---|---|
| Overall qualification | PASS | PASS |
| GOF | PASS | PASS |
| Residual-covariate review | PASS | PASS |
| VPC | PASS | PASS |
| NPDE | Not implemented | PASS with sensitivity note |
| Bootstrap | PASS | PASS |

Both models are independently qualified.

This is important: AI09 compares two acceptable models rather than comparing a qualified model against a failed model.

The decision therefore concerns **relative scientific usefulness**, not whether one model is valid and the other invalid.

---

# 9. Visual Predictive Check Context

Both models passed their respective VPC qualification workflows.

The AI-informed model used:

```text
200 VPC simulation replicates
100 subjects per replicate
700 observations per replicate
140,000 simulated observations
```

AI VPC result:

```text
Median observed coverage inside simulated 90% PI = 87%
VPC qualification = PASS
```

The classical model also passed VPC qualification.

AI09 therefore does not use VPC as evidence that the AI model is categorically superior. Instead, VPC demonstrates that the additional AI covariate structure did not compromise simulation-based predictive adequacy.

---

# 10. NPDE Context

NPDE was implemented for the AI-informed model but not for the classical qualification workflow.

Primary AI NPDE results:

```text
NPDE mean      = 0.0552
NPDE SD        = 1.05
NPDE variance  = 1.104

Mean p-value       = 0.495
Variance p-value   = 0.176
Normality p-value  = 0.154
Global p-value     = 0.154
```

Trend diagnostics:

```text
NPDE vs TIME correlation       = -0.0044
NPDE vs prediction correlation = -0.0140
```

Sensitivity analysis with `ties = TRUE` produced:

```text
Normality p-value = 0.044
Global p-value    = 0.044
```

The final AI08 interpretation was:

```text
NPDE = PASS WITH SENSITIVITY NOTE
```

Because the classical model did not have NPDE implemented, NPDE is treated as **additional supporting evidence for AI qualification**, not as a direct head-to-head superiority metric.

---

# 11. Bootstrap Comparison

## Classical

Authoritative classical final qualification source:

```text
Attempted replicates:  100
Successful replicates: 100
Success rate:          100%
```

## AI-Informed

Final AI bootstrap:

```text
Attempted replicates:  500
Successful replicates: 491
Failed/review:          9
Success rate:           98.2%
```

Both exceed the 95% stability threshold used in AI08.

The replicate counts are different, so the raw number of successful fits should not be compared directly.

The appropriate comparison is:

```text
Classical bootstrap stability: PASS
AI bootstrap stability:        PASS
```

The AI model also had:

```text
Parameters outside empirical 95% CI: 0
Parameters with >20% median bias:    0
Total parameter flags:               0
```

AI covariate bootstrap centers:

| Parameter | Final | Bootstrap Mean | Bootstrap Median |
|---|---:|---:|---:|
| theta_crcl_cl | 0.519 | 0.516 | 0.522 |
| theta_wt_cl | 0.655 | 0.647 | 0.657 |
| theta_wt_vc | 1.060 | 1.07 | 1.07 |

The three AI covariate effects are therefore stable under subject-level resampling.

---

# 12. Model Complexity

The classical model retains:

```text
0 covariate effects
```

The AI-informed model retains:

```text
3 covariate effects
CRCL → CL
WT   → CL
WT   → Vc
```

This is a genuine increase in model complexity.

However, the AI model still produces substantially lower:

```text
AIC
BIC
```

The lower BIC is particularly relevant because it penalizes additional parameters.

The added complexity is therefore supported by the observed improvement in penalized model fit.

---

# 13. Scientific Interpretation

The final AI09 result supports the following interpretation:

> The AI-informed covariate workflow identified clinically and pharmacologically interpretable relationships that explain systematic between-subject variability remaining in the classical qualified model.

The most important evidence is the convergence of multiple independent findings:

```text
Better penalized fit
        +
Better population prediction
        +
Lower empirical ETA variability
        +
Removal of WT residual signal
        +
Substantial reduction of CRCL residual signal
        +
Successful VPC
        +
Successful primary NPDE
        +
Stable 500-replicate bootstrap
        ↓
AI-INFORMED MODEL PREFERRED
```

The reduction in WT and CRCL residual structure is particularly important because those covariates were identified upstream through the AI workflow and subsequently supported through formal NLME refitting.

The result therefore connects the AI discovery stages to a formal population-PK modeling outcome.

---

# 14. End-to-End AI Workflow

The completed AI-integrated workflow is:

```text
AI01 Subject-Level AI Dataset
        ↓
AI02 XGBoost
        ↓
AI03 SHAP
        ↓
AI04 SGNN V3
        ↓
AI05 Consensus
        ↓
AI06 Model Specification
        ↓
AI07 NLME Refit
        ↓
AI08 Model Qualification
        ↓
AI09 Final Comparison
```

Scientific principle:

> **ML finds patterns → Consensus prioritizes → nlmixr2 formally tests → Scientist decides**

Final stage status:

```text
AI02 XGBoost                     PASS
AI03 SHAP                        PASS
AI04 SGNN V3                     PASS
AI05 Consensus                   PASS
AI06 Model Specification         PASS
AI07 NLME Refit                  PASS
AI08 Model Qualification         PASS
AI09 Final Comparison            PASS
```

---

# 15. Final Model Selection

```text
FINAL MODEL:
AI-INFORMED ORAL 2CMT

FINAL COVARIATE STRUCTURE:
CRCL → CL
WT   → CL
WT   → Vc

FINAL DECISION:
AI-INFORMED PREFERRED
```

---

# 16. Important Limitations

AI09 retains several limitations explicitly.

## Different Bootstrap Sizes

The classical qualification source contains:

```text
100 bootstrap replicates
```

The AI qualification contains:

```text
500 bootstrap replicates
```

Therefore raw bootstrap replicate counts are not directly symmetric.

Both workflows nevertheless passed their respective bootstrap stability assessments.

## NPDE Availability

Classical NPDE was not implemented.

Therefore:

```text
AI NPDE PASS
```

is treated as supporting evidence for the AI model, but not as a direct classical-vs-AI comparison.

## Qualified Models, Not Absolute Truth

Both models passed qualification.

The AI09 preference means the AI-informed model provides the stronger overall evidence package for this synthetic validation cohort. It does not imply that the classical model is invalid.

## Validation Context

This work is based on a synthetic oral 2CMT validation cohort and should be interpreted as validation of the workflow and modeling methodology rather than as a clinical decision for a real development program.

---

# 17. AI09 Output Structure

AI09 outputs are stored under:

```text
projects/oral_ai_validation/results/09_Final_Comparison/
```

Expected structure:

```text
09_Final_Comparison/
├── README.md
├── Tables/
├── Figures/
└── Logs/
```

Primary tables generated by:

```text
scripts/ai09_final_comparison.R
```

include:

```text
Tables/
├── ai09_model_structure_comparison.csv
├── ai09_fit_criteria_comparison.csv
├── ai09_gof_comparison.csv
├── ai09_population_prediction_improvement.csv
├── ai09_eta_variability_comparison.csv
├── ai09_ai_iiv_supporting_values.csv
├── ai09_residual_covariate_comparison.csv
├── ai09_bootstrap_comparison.csv
├── ai09_parameter_bootstrap_comparison.csv
├── ai09_ai_theta_bootstrap_evidence.csv
├── ai09_qualification_comparison.csv
├── ai09_decision_evidence.csv
└── ai09_final_decision.csv
```

Primary figures include:

```text
Figures/
├── ai09_aic_bic_comparison.png
├── ai09_population_prediction_comparison.png
├── ai09_eta_variability_comparison.png
└── ai09_residual_covariate_comparison.png
```

---

# 18. Production Script

The primary AI09 analysis script is:

```text
scripts/ai09_final_comparison.R
```

A schema audit was performed before the final comparison using:

```text
scripts/ai09_source_schema_audit.R
```

AI09 is a read-only analysis stage.

It consumes final outputs from the classical and AI qualification workflows and does not refit either model.

---

# 19. Reproducibility / Source-of-Truth Rule

AI09 uses the final qualification CSV outputs as the source of truth.

Classical source directory:

```text
../Model_Validation/Oral_2CMT/07_Final_Model_Qualification/Results/Tables/
```

AI source directory:

```text
projects/oral_ai_validation/results/08_AI_Model_Qualification/Tables/
```

This avoids manually re-entering model metrics into the comparison workflow.

The final comparison script therefore derives the AI09 tables directly from the qualified outputs.

---

# 20. Final Qualification Statement

The classical and AI-informed oral 2CMT models both successfully completed their respective model qualification workflows.

The AI-informed model demonstrated:

- substantially lower OBJF, AIC, and BIC;
- approximately 16% lower population PRED RMSE;
- approximately 15% lower population PRED MAE;
- approximately 30% lower empirical ETA_CL variability;
- approximately 26% lower empirical ETA_Vc variability;
- near-complete removal of the WT–CWRES residual relationship;
- substantial removal of the CRCL–CWRES residual relationship;
- successful VPC qualification;
- successful primary NPDE qualification with a documented sensitivity note;
- 98.2% successful fits across 500 bootstrap replicates; and
- stable bootstrap behavior for all three AI covariate coefficients.

The additional AI covariate complexity remains supported after penalization by BIC.

Therefore:

```text
AI09 FINAL DECISION = AI-INFORMED PREFERRED
```

The AI-informed oral 2CMT model is selected as the preferred final model for this synthetic validation workflow.
