# IV Bolus 2CMT Model Selection Summary

**Project:** AI-integrated PopPK model  
**Model:** IV bolus two-compartment PopPK model  
**Workflow step:** 02 Model Selection Summary  
**Selected base model:** FOCEi IV bolus 2CMT with proportional residual error and IIV on CL and Vc

---

## Purpose

This report summarizes base model selection for the IV bolus two-compartment PopPK model. The goal of this step was to compare candidate residual error and interindividual variability structures, identify a stable and parsimonious base model, and justify the selected model before proceeding to parameter uncertainty, GOF diagnostics, VPC, SCM, and final model qualification.

---

## Model Context

The IV bolus model describes two-compartment disposition after direct input into the central compartment. Unlike the oral 2CMT model, the IV bolus model does not include a depot compartment or an absorption rate constant.

Expected model structure:

```text
Dose input: Central compartment
Compartments: Central and peripheral
Structural parameters: CL, Vc, Q, Vp
Absorption parameter: None
Residual error candidates: additive, proportional, combined
IIV candidates: CL/Vc and CL/Vc/Q/Vp
Estimator: FOCEi, with SAEM sensitivity check
```

---

## Candidate Models Tested

Six FOCEi candidate models were evaluated. Candidate models varied by residual error structure and IIV structure.

| Candidate | Residual Error | IIV Structure | Fit Success | Valid Fit | OBJF | AIC | BIC |
|---|---|---|---:|---:|---:|---:|---:|
| FOCEi proportional CL/Vc | Proportional | CL, Vc | TRUE | TRUE | -1489.238 | -188.725 | -156.867 |
| FOCEi combined CL/Vc | Combined | CL, Vc | TRUE | TRUE | -1489.230 | -186.716 | -150.307 |
| FOCEi proportional CL/Vc/Q/Vp | Proportional | CL, Vc, Q, Vp | TRUE | TRUE | -1488.606 | -184.092 | -143.132 |
| FOCEi combined CL/Vc/Q/Vp | Combined | CL, Vc, Q, Vp | TRUE | TRUE | -1489.076 | -182.562 | -137.051 |
| FOCEi additive CL/Vc | Additive | CL, Vc | TRUE | TRUE | -739.199 | 561.315 | 593.172 |
| FOCEi additive CL/Vc/Q/Vp | Additive | CL, Vc, Q, Vp | TRUE | TRUE | -742.257 | 562.257 | 603.216 |

All candidate models completed estimation and passed the automated validity checks. The proportional and combined residual error models performed substantially better than additive residual error models.

---

## Model Selection Rule

The selected model was chosen using the following rule:

```text
Lowest BIC among valid FOCEi candidates
```

BIC was used because it balances model fit and model complexity. This was particularly important when comparing models with additional residual error or IIV parameters.

---

## Selected Base Model

The selected base model was:

```text
Candidate ID: FOCEi__proportional__CL_Vc
Description: IV bolus 2CMT proportional error CL/Vc IIV
Estimator: FOCEi
Residual error: Proportional
IIV structure: CL and Vc
Selection rule: Lowest BIC among valid FOCEi candidates
```

### Selected Model Fit Statistics

| Metric | Value |
|---|---:|
| OBJF | -1489.238 |
| AIC | -188.725 |
| BIC | -156.867 |
| Runtime | 0.163 min |

---

## Selected Parameter Estimates

| Parameter | Estimate |
|---|---:|
| CL | 5.214 |
| Vc | 21.831 |
| Q | 2.998 |
| Vp | 30.502 |
| Proportional residual error SD | 0.165 |

The selected parameter estimates were plausible for the simulated IV bolus 2CMT model. Clearance, central volume, intercompartmental clearance, peripheral volume, and proportional residual error were all finite and within reasonable ranges.

---

## Residual Error Model Decision

The proportional residual error model was preferred over the combined and additive residual error models.

The combined error model with CL/Vc IIV produced similar OBJF to the proportional model:

```text
Proportional CL/Vc OBJF: -1489.238
Combined CL/Vc OBJF:     -1489.230
```

However, the combined error model added an additive error component that was very small:

```text
Additive SD in combined model: 0.00178
```

Because the combined model did not meaningfully improve model fit and had a worse BIC, the proportional residual error model was retained as the more parsimonious option.

The additive-only residual error models performed much worse by AIC and BIC and were not selected.

---

## IIV Structure Decision

Two IIV structures were evaluated:

```text
1. IIV on CL and Vc
2. IIV on CL, Vc, Q, and Vp
```

Adding IIV on Q and Vp did not improve BIC. The proportional model with CL/Vc/Q/Vp IIV had worse BIC than the proportional model with CL/Vc IIV:

```text
Proportional CL/Vc BIC:       -156.867
Proportional CL/Vc/Q/Vp BIC:  -143.132
```

Therefore, IIV was retained only on CL and Vc. This matched the principle of keeping the base model stable and parsimonious before downstream validation.

---

## SAEM Sensitivity Check

A SAEM sensitivity fit was performed using the selected FOCEi model structure.

| Parameter | FOCEi Selected Model | SAEM Sensitivity Fit |
|---|---:|---:|
| CL | 5.214 | 5.169 |
| Vc | 21.831 | 21.410 |
| Q | 2.998 | 3.036 |
| Vp | 30.502 | 29.824 |
| Proportional residual error SD | 0.165 | 0.164 |

The SAEM sensitivity fit produced parameter estimates that were broadly consistent with the selected FOCEi model. This supports the stability of the selected base model structure.

---

## Parameter Plausibility Check

The selected FOCEi base model passed the automated plausibility check.

| Parameter | Estimate | Status |
|---|---:|---|
| CL | 5.214 | Plausible |
| Vc | 21.831 | Plausible |
| Q | 2.998 | Plausible |
| Vp | 30.502 | Plausible |
| Proportional residual error SD | 0.165 | Plausible |

**Plausibility result:** valid

---

## Diagnostic Figures from Selected Base Model

The following diagnostic figures were generated during base model development.

### DV vs PRED

![Selected IV Bolus 2CMT DV vs PRED](../01_Base_Model_Development/Results/Figures/selected_iv_bolus_2cmt_dv_vs_pred.png)

### DV vs IPRED

![Selected IV Bolus 2CMT DV vs IPRED](../01_Base_Model_Development/Results/Figures/selected_iv_bolus_2cmt_dv_vs_ipred.png)

### CWRES vs Time

![Selected IV Bolus 2CMT CWRES vs Time](../01_Base_Model_Development/Results/Figures/selected_iv_bolus_2cmt_cwres_vs_time.png)

---

## Selected Fit Object

The selected FOCEi base model fit object is saved at:

```text
../01_Base_Model_Development/Results/Fits/selected_focei_base_model_iv_bolus_2cmt.rds
```

This fit object should be used as the reference model for downstream validation steps.

---

## Model Selection Conclusion

The IV bolus 2CMT base model selection process identified the FOCEi proportional residual error model with IIV on CL and Vc as the best valid candidate. This model had the lowest BIC among valid FOCEi candidates, stable parameter estimates, plausible parameter values, and consistency with the SAEM sensitivity fit.

The final selected IV bolus base model is therefore:

```text
IV bolus two-compartment model
Dose into central compartment
Proportional residual error
IIV on CL and Vc
FOCEi estimation
No absorption compartment
No KA parameter
```

---

## Recommended Next Step

Proceed to:

```text
03_Parameter_Uncertainty
```

The next step should evaluate parameter stability using a pilot bootstrap before moving to GOF diagnostics and VPC.

