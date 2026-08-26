# SCM Synopsis: Oral 2CMT Model

A controlled stepwise covariate modeling, or SCM-style, analysis was performed to evaluate whether patient-level covariates explained variability in the validated oral two-compartment PopPK model. The purpose of this step was to determine whether any covariate should be retained in the final model after base model development, parameter uncertainty assessment, GOF diagnostics, and VPC evaluation.

The validated base model was an oral two-compartment model with first-order absorption, proportional residual error, and interindividual variability on clearance and central volume of distribution. Because IIV was only included on CL and Vc in the selected base model, SCM testing was restricted to covariate effects on these two parameters.

## SCM Procedure

The SCM workflow was performed using a controlled forward-selection approach. Candidate covariates were normalized or encoded prior to testing to improve numerical stability. Continuous covariates were centered or log-transformed relative to the cohort median, while binary covariates were retained as 0/1 indicators.

The following covariates were evaluated:

```text
AGE
SEX_MALE
WT
CRCL
ECOG1
ALB
HGB
```

Each covariate was tested individually on:

```text
CL
Vc
```

This resulted in 14 candidate parameter-covariate relationships.

For each candidate model, the workflow performed the following steps:

```text
1. Fit the validated oral 2CMT base model.
2. Add one candidate covariate effect to either CL or Vc.
3. Refit the candidate model using FOCEi.
4. Compare the candidate model against the reference model using objective function change.
5. Apply a forward inclusion threshold of p < 0.05, corresponding to delta OBJF > 3.84.
6. Apply additional fit-quality filters, including plausible covariate effect size, finite objective function, reasonable residual error, and AIC sanity checks.
7. Retain a covariate only if it passed all statistical and plausibility criteria.
```

AIC sanity filtering was included because earlier exploratory SCM attempts produced candidate models with unstable objective-function behavior and extreme covariate coefficients. The final corrected SCM workflow required both statistical improvement and acceptable model behavior before a covariate could be considered for inclusion.

## SCM Results

The controlled SCM run tested 14 candidate covariate relationships. All candidate models completed estimation, but no candidate passed the corrected forward inclusion criteria. Several covariate models on Vc produced extreme covariate coefficient estimates and were rejected as invalid. Other valid candidate models produced only negligible objective-function improvement and did not meet the forward inclusion threshold.

The final SCM result was:

```text
Candidate terms tested: 14
Successful fits: 14
Forward inclusion candidates: 0
Final retained covariates: 0
```

Therefore, no covariate was retained in the oral 2CMT model.

## Final Interpretation

The SCM analysis did not identify any reliable covariate effect on CL or Vc. Although several candidate models were estimable, none demonstrated a statistically meaningful and numerically stable improvement over the validated base model. As a result, the final selected model remains the validated oral two-compartment base model without additional covariates.

This result supports carrying forward the oral 2CMT base model as the final model for this synthetic cohort.
