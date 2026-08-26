# IV Bolus 2CMT SCM Synopsis

## Purpose

This document summarizes the stepwise covariate modeling (SCM) assessment for the IV bolus two-compartment population PK model. The goal was to determine whether any predefined covariates provided a statistically meaningful, numerically stable, and clinically/plausibly interpretable improvement over the selected base model.

## Base model used for SCM

The SCM was performed using the selected IV bolus 2CMT base model from base model development:

- Structural model: IV bolus two-compartment model
- Dose input: central compartment
- Absorption: none; no depot compartment and no KA
- Fixed-effect parameters: CL, Vc, Q, Vp
- Residual error model: proportional residual error
- IIV structure: IIV on CL and Vc
- Estimation method: FOCEi

Because the selected base model includes IIV on CL and Vc, covariate testing was focused on covariate effects on CL and Vc.

## SCM method

The SCM workflow used a controlled forward-selection approach. Candidate covariate effects were evaluated one at a time against the selected IV bolus base model. Candidate models were required to satisfy both statistical and model-stability criteria before being eligible for inclusion.

The forward inclusion criteria were:

- Successful model fit
- Valid model fit
- Plausible covariate theta estimate
- Plausible relative covariate effect size
- Corrected objective function improvement greater than 3.84
- p-value less than 0.05
- AIC sanity check passed

The corrected objective function difference was calculated as:

```text
delta OBJF = reference OBJF - candidate OBJF
```

A positive value means the candidate model improved the objective function compared with the reference model.

## Overall SCM results

| Diagnostic item | Result |
|---|---:|
| Candidate parameter-covariate terms planned | 14 |
| Forward candidate fits completed successfully | 14 |
| Valid forward candidate fits | 1 |
| Forward inclusion candidates meeting all criteria | 0 |
| Terms selected after forward inclusion | 0 |
| Terms retained after backward elimination | 0 |

## Final SCM conclusion

**No covariates retained; selected IV bolus base model remains the final model.**

Recommended next step: **Proceed to final model qualification.**

## Valid candidate result

Only one candidate passed the model-validity filters. This was `ECOG1_on_cl`, representing an ECOG effect on clearance.

| Candidate | Parameter | Covariate | Theta | Corrected delta OBJF | p-value | AIC sanity | Forward eligible |
| --- | --- | --- | --- | --- | --- | --- | --- |
| ECOG1_on_cl | CL | ECOG1 | -0.0841 | 2.8415 | 0.0919 | True | False |

Although this candidate was valid and passed the AIC sanity check, it did not meet the forward inclusion criteria. The corrected objective function improvement was 2.84, which is below the forward inclusion threshold of 3.84, and the p-value was 0.092, which is above the p < 0.05 threshold. Therefore, the covariate was not selected.

## Invalid or failed candidates

The remaining candidate models were not retained because their covariate-effect estimates or relative effects were implausible. Most invalid candidates produced extreme theta estimates and infinite or near-infinite relative effect values, indicating numerical instability or overfitting rather than reliable covariate effects.

| Candidate | Parameter | Covariate | Theta | Relative effect low | Relative effect high | Reason |
| --- | --- | --- | --- | --- | --- | --- |
| AGE_on_cl | CL | AGE | -3.094e+03 | 0 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| AGE_on_vc | Vc | AGE | 3.550e+04 | 0 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| ALB_on_cl | CL | ALB | 1.146e+04 | 0 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| ALB_on_vc | Vc | ALB | 1.595e+04 | 0 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| CRCL_on_cl | CL | CRCL | 6.220e+03 | 0 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| CRCL_on_vc | Vc | CRCL | 4.302e+04 | 0 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| ECOG1_on_vc | Vc | ECOG1 | 3.517e+04 | 1 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| HGB_on_cl | CL | HGB | 7.506e+03 | 0 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| HGB_on_vc | Vc | HGB | 1.577e+05 | 0 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| SEX_MALE_on_cl | CL | SEX_MALE | 183.826 | 1 | 6.832e+79 | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| SEX_MALE_on_vc | Vc | SEX_MALE | 1.008e+05 | 1 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| WT_on_cl | CL | WT | 1.468e+04 | 0 | inf | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |
| WT_on_vc | Vc | WT | 2.851e+03 | 0 | 7.561e+264 | theta_outside_plausibility_limit; relative_effect_outside_plausibility_limit |

## Interpretation

The SCM results do not support adding covariates to the IV bolus 2CMT model. Even though several invalid candidate models showed very large apparent objective function improvements, those improvements were associated with implausible parameter-covariate effects and were therefore rejected by the predefined validity rules.

The only valid candidate, ECOG1 on CL, showed a small estimated effect and did not meet the forward inclusion threshold. This supports retaining the parsimonious selected base model.

## Final model decision

The selected IV bolus 2CMT base model remains the final model for this validation stage:

```text
IV bolus 2CMT model
Central compartment dose input
CL, Vc, Q, Vp
Proportional residual error
IIV on CL and Vc
No retained covariates
```

## Recommended next step

Proceed to final model qualification. This should include final bootstrap/parameter uncertainty review, ETA diagnostics, residual-covariate checks, and a final integrated validation summary.
