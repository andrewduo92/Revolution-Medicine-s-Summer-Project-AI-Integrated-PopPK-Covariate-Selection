# AI07 — AI-Informed NLME Refit

## AI-Integrated PopPK Shiny Application

**Project:** Summer Project  
**Stage:** AI07 — NLME Refit  
**NLME engine:** nlmixr2 / nlmixr2est  
**Validated environment:** nlmixr2 5.0.0, nlmixr2est 6.0.1, rxode2 5.1.2  
**Status:** **AI07 validated and ready to hand off to AI08 Model Qualification**

---

## 1. Purpose

AI07 formally tests AI-prioritized covariate relationships inside the qualified population PK model using `nlmixr2`/FOCEI.

The governing workflow is:

```text
ML finds patterns
    ↓
Consensus prioritizes
    ↓
nlmixr2 formally tests
    ↓
Scientist decides
```

AI07 does **not** perform final model selection. It performs formal NLME refitting and provisional screening. Model qualification is deferred to AI08.

---

## 2. Inputs from the AI workflow

AI07 consumes the frozen AI06 model specification generated from the full AI workflow:

```text
AI02 XGBoost
AI03 SHAP
AI04 SGNN V3.0.1
AI05 Consensus
AI06 Model Specification
AI07 NLME Refit
```

The full consensus produced three automatic NLME candidates:

```text
ETA_CL → CL → CRCL
ETA_CL → CL → WT
ETA_VC → Vc → WT
```

All three had:

```text
Consensus score = 5.0
Supporting channels = 4/4
XGBoost permutation support
XGBoost gain support
Stable SHAP support
Robust SGNN support
Scientific status = FULL_ANALYSIS
```

Six additional Moderate candidates remain scientific-review-only and are not automatically tested in AI07.

---

## 3. Model specification

Continuous covariates are currently represented using centered power models.

For CRCL on CL:

```text
CL = CL_reference × exp(theta_crcl_cl × log(CRCL / 95.5575363246))
```

Equivalent power form:

```text
CL = CL_reference × (CRCL / 95.5575363246)^theta_crcl_cl
```

For WT on CL:

```text
CL = CL_reference × exp(theta_wt_cl × log(WT / 70.3280328182))
```

For WT on Vc:

```text
Vc = Vc_reference × exp(theta_wt_vc × log(WT / 70.3280328182))
```

The AI thetas are scientifically initialized at exactly zero so each candidate model is nested in the qualified reference model:

```text
theta = 0
→ exp(theta × effect) = 1
→ candidate reduces to reference model
```

---

## 4. Qualified reference model

Qualified reference fit:

```text
Model_Validation/Oral_2CMT/07_Final_Model_Qualification/Results/Fits/
oral_2cmt_qualified_final_fit.rds
```

Reference metrics:

```text
OBJF = -1548.52818230481
AIC  =  -246.014235818264
BIC  =  -209.605593137916
```

The reference event dataset contains:

```text
800 rows
100 subjects
100 dose records
700 observation records
```

---

## 5. AI07 numerical blocker discovered during development

The initial AI07 implementation correctly created the candidate models, but real FOCEI estimation became numerically pathological.

A compatibility workaround had temporarily changed newly introduced zero-start thetas from:

```text
0
```

to:

```text
0.001
```

before estimation because `nlmixr2est 6.0.1` does not provide newer native zero-theta handling.

With the older FOCEI scaling behavior, the small initial value caused an extreme scaling coefficient:

```text
initial theta = 0.001
scaleC ≈ 1 / 0.001
scaleC ≈ 1000
```

The optimizer then explored nonsensical parameter values such as:

```text
1000
4000
7000+
```

which produced invalid objective-function values and downstream ODE/table failures.

This was a numerical/software integration problem, not a failure of the AI-derived covariate evidence.

---

## 6. Validated scaling solution

The compatibility strategy was changed so that newly introduced AI thetas remain at their scientifically correct initial value:

```text
theta = 0
```

For older `nlmixr2est` versions without native zero-theta support, AI07 now assigns explicit unit FOCEI scaling to each zero-start AI theta:

```text
scaleC = 1
```

Existing reference parameters retain their resolved normal scaling.

For the CRCL → CL validation candidate, the effective theta scaling was verified as:

```text
tka             1.00000000
tcl             1.00000000
tvc             1.00000000
tq              1.00000000
tvp             1.00000000
prop.sd          0.08058216
theta_crcl_cl    1.00000000
```

The exact FOCEI control handoff was tested without fitting and confirmed:

```text
theta_crcl_cl initial value        = 0
theta_crcl_cl requested scaleC     = 1
theta_crcl_cl internal FOCEI scaleC = 1
```

This removed the pathological `0.001 → scaleC 1000` behavior.

---

## 7. Fixed-effect diagnostic extraction fix

A second issue was identified after successful fitting.

`stats::coef(fit)` returns an nlmixr2 object structured as:

```text
$fixed
$random
```

AI07 originally treated this result as a single named numeric vector, causing the fitted AI theta estimate to be reported as `NA` even though its covariance/SE was available.

The diagnostic extraction was corrected to use:

```r
nlmixr2est::fixef(fit)
```

This correctly returns the named population fixed-effect vector and allows AI07 to report:

```text
theta estimate
standard error
RSE
P10 effect
P90 effect
```

---

## 8. Single-candidate validation results

All three full-analysis automatic candidates successfully completed FOCEI estimation and passed the current provisional AI07 screen.

| Candidate | Theta estimate | SE | RSE | ΔOFV vs reference | ΔBIC vs reference | Provisional result |
|---|---:|---:|---:|---:|---:|---|
| CRCL → CL | 0.5491 | 0.0679 | 12.37% | -34.40 | -27.84 | PASS |
| WT → CL | 0.6678 | 0.1496 | 22.40% | -20.65 | -14.10 | PASS |
| WT → Vc | 1.0418 | 0.1429 | 13.72% | -38.50 | -31.95 | PASS |

All three fits reported:

```text
FIT_COMPLETED = TRUE
FIT_SUCCESS = TRUE
SOFTWARE_CONVERGENCE_GATE = TRUE
PROVISIONAL_PASS = TRUE
```

The current provisional screen requires:

```text
ΔOFV <= -3.84
BIC must not increase
software/convergence gate must pass
```

---

## 9. Single-effect covariate interpretation

### CRCL → CL

```text
theta_crcl_cl = 0.5490924
RSE = 12.37%
P10 effect ≈ 0.830 × reference CL
P90 effect ≈ 1.101 × reference CL
```

The fitted exponent is close to the historical simulation/reference relationship of approximately `0.50`.

### WT → CL

```text
theta_wt_cl = 0.6678237
RSE = 22.40%
P10 effect ≈ 0.888 × reference CL
P90 effect ≈ 1.128 × reference CL
```

### WT → Vc

```text
theta_wt_vc = 1.0418155
RSE = 13.72%
P10 effect ≈ 0.831 × reference Vc
P90 effect ≈ 1.206 × reference Vc
```

---

## 10. Cumulative AI-informed model

Because all three single effects passed the provisional screen, AI07 fit a cumulative model containing:

```text
CRCL → CL
WT   → CL
WT   → Vc
```

Cumulative model metrics:

```text
OBJF = -1648.20207532831
ΔOFV =   -99.67389302350

AIC  =  -339.688128841764
ΔAIC =   -93.673893023501

BIC  =  -289.626245156287
ΔBIC =   -80.020652018370
```

Software status:

```text
FIT_SUCCESS = TRUE
SOFTWARE_CONVERGENCE_GATE = TRUE
READY_FOR_AI08_QUALIFICATION = TRUE
```

Cumulative theta estimates:

| Effect | Theta estimate | SE | RSE |
|---|---:|---:|---:|
| CRCL → CL | 0.5185 | 0.0593 | 11.43% |
| WT → CL | 0.6549 | 0.1212 | 18.51% |
| WT → Vc | 1.0597 | 0.1387 | 13.09% |

The estimates remained stable when the effects were combined:

```text
                    Single      Cumulative
CRCL → CL            0.5491       0.5185
WT → CL              0.6678       0.6549
WT → Vc              1.0418       1.0597
```

---

## 11. Important interpretation rule

AI07 does **not** declare this cumulative model final.

The current result means only:

```text
AI-derived covariate effects
    ↓
formally supported in nlmixr2
    ↓
combined model fits successfully
    ↓
model is ready for AI08 qualification
```

Final acceptance still requires model qualification and scientific review.

---

## 12. Main AI07 script

Primary implementation:

```text
src/R/ai07_nlme_refit.R
```

Validated backup recommended after completion:

```text
src/R/ai07_nlme_refit_AI07_VALIDATED_2026-08-16.R
```

Important development backups may include:

```text
src/R/ai07_nlme_refit_pre_focei_namespace_fix.R
src/R/ai07_nlme_refit_pre_dryrun_status_fix.R
src/R/ai07_nlme_refit_pre_theta_order_fix.R
src/R/ai07_nlme_refit_pre_smoke_interlock.R
src/R/ai07_nlme_refit_pre_zero_theta_compat_fix.R
src/R/ai07_nlme_refit_pre_ini_expression_fix.R
src/R/ai07_nlme_refit_pre_ini_string_final_fix.R
src/R/ai07_nlme_refit_pre_unit_scalec_fix.R
src/R/ai07_nlme_refit_pre_full_numeric_scalec_fix.R
src/R/ai07_nlme_refit_pre_fixef_theta_diagnostics.R
```

Check the repo before deleting or consolidating backups.

---

## 13. AI07 outputs

### Reference metrics

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Tables/
ai07_reference_model_metrics.csv
```

### Candidate preflight

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Tables/
ai07_candidate_preflight.csv
```

### Single-candidate summary

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Tables/
ai07_single_candidate_refit_summary.csv
```

### Single-candidate theta diagnostics

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Tables/
ai07_single_candidate_theta_diagnostics.csv
```

### Provisional candidates

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Tables/
ai07_provisional_candidates.csv
```

### Cumulative model summary

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Tables/
ai07_cumulative_model_summary.csv
```

### Cumulative theta diagnostics

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Tables/
ai07_cumulative_theta_diagnostics.csv
```

### Candidate/cumulative model snapshots

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Models/
```

### Fitted model objects

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Fits/
```

The cumulative fitted object is:

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Fits/
AI_CUMULATIVE.rds
```

### Scaling and estimation audit logs

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Logs/
```

---

## 14. Running AI07

From the Shiny application root:

```bash
cd ~/AI-integrated-PopPK-model/RShiny_AI_Integration_Starter
```

Run AI07 with:

```bash
Rscript \
  src/R/ai07_nlme_refit.R \
  --config projects/oral_ai_validation/config/project.yml
```

For development/safety, keep:

```yaml
ai07:
  dry_run: true
```

Real fitting should only be enabled deliberately after confirming that the upstream AI evidence has `SCIENTIFIC_STATUS = FULL_ANALYSIS`.

---

## 15. Safety interlocks

AI07 includes several protections:

- real fitting is blocked for smoke-stage AI evidence;
- candidate model construction begins from the qualified reference fit;
- existing structural, IIV, RUV, and classical effects are retained;
- new AI theta parameters are explicitly validated after model construction;
- zero-start AI thetas use explicit unit scaling in older nlmixr2est environments;
- fitting failures are recorded rather than treated as scientific rejection;
- final model selection is never performed in AI07.

---

## 16. Current stage status

```text
AI02 XGBoost FULL          PASS
AI03 SHAP FULL             PASS
AI04 SGNN V3.0.1 FULL     PASS
AI05 Consensus FULL        PASS
AI06 Specification FULL    PASS
AI07 Preflight             PASS
AI07 Model generation      PASS
AI07 FOCEI scaling         PASS / FIXED
AI07 Single refits         PASS
AI07 Cumulative refit      PASS
AI07 Reporting             PASS
AI07                       COMPLETE

AI08 Model Qualification   NEXT
AI09 Final Comparison      NOT STARTED
```

---

## 17. Next stage — AI08 Model Qualification

AI08 should qualify the cumulative AI-informed model rather than reselect covariates.

Primary input:

```text
projects/oral_ai_validation/results/07_AI_NLME_Refit/Fits/
AI_CUMULATIVE.rds
```

AI08 should evaluate the AI-informed model with the same general scientific standards used for classical final-model qualification, including as appropriate:

```text
parameter diagnostics
RSE / uncertainty
ETA shrinkage
GOF
VPC
NPDE
bootstrap
numerical/convergence diagnostics
comparison with the qualified reference model
```

AI08 should not accept the model solely because OFV/AIC/BIC improved substantially.

---

## 18. Final AI07 conclusion

AI07 successfully demonstrated the intended AI-integrated PopPK workflow:

```text
XGBoost / SHAP / SGNN
        ↓
Consensus
        ↓
AI06 model specification
        ↓
AI07 formal nlmixr2 challenge
        ↓
3/3 automatic candidates provisionally supported
        ↓
Cumulative AI-informed model successfully fitted
        ↓
READY FOR AI08 QUALIFICATION
```

The principal numerical blocker was traced to FOCEI scaling of newly introduced zero-start covariate thetas in the older nlmixr2est environment. The validated compatibility implementation preserves the scientifically correct zero initial value while assigning explicit unit scaling to the AI theta.

**AI07 is complete. The next development milestone is AI08 Model Qualification.**
