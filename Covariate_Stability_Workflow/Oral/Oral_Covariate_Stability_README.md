# Oral Covariate Stability and Identifiability Analysis

## Purpose

This analysis evaluates whether candidate covariate effects on oral clearance are:

- supported by the validated Oral PopPK dataset;
- stable across subject-level resampling;
- estimated with acceptable numerical and statistical uncertainty; and
- jointly identifiable when correlated or physiologically related covariates are included together.

Covariate correlation alone is not treated as evidence of overparameterization. A model is considered potentially overparameterized only when joint effects cannot be estimated reliably, as shown by convergence failure, covariance problems, large uncertainty, strong parameter correlations, unstable estimates, or adverse drop-one behavior.

## Executive summary

The data and path audit confirmed that the workflow used the intended validated Oral cohort and validated Oral base fit. The analysis included 100 subjects, 800 total records, 100 dose records, and 700 observation records, with no missing observation values or required model covariates.

At the dataset level, WT, CRCL, and AGE were only weakly correlated. The transformed covariate design matrices had VIF values close to 1 and low condition numbers. Therefore, this dataset does not show design-level collinearity that would make WT, CRCL, and AGE intrinsically indistinguishable.

However, the WT, CRCL, AGE, ALB, and all joint continuous-covariate models failed the fit-validity gate. These models had convergence code 1 and objective-function values thousands of units worse than the validated base model. Their covariate estimates, uncertainty, residual ETA correlations, theta correlations, and drop-one results are not interpretable.

The SEX model was the only candidate model that produced an evaluable fit. It estimated approximately 6.9% higher clearance in males than females, but the objective-function improvement was only 1.95, below the prespecified 3.84 threshold. The 95% confidence interval included zero and the effect had substantial uncertainty. SEX is therefore not supported as a stable clearance covariate in this run.

The current analysis cannot determine whether a valid WT + CRCL + AGE model is overparameterized because the individual and joint continuous-covariate models did not converge. The immediate priority is to correct the continuous-covariate fitting problem before interpreting selection or identifiability.

## 1. Data and path audit

The workflow successfully located:

- the repository root;
- the new Oral covariate stability workflow;
- the new Results directory;
- the validated Oral base fit;
- the validated Oral cohort;
- the optional validated base-model summary; and
- the Oral route configuration.

Dataset checks showed:

| Measure | Result |
|---|---:|
| Subjects | 100 |
| Total records | 800 |
| Dose records | 100 |
| Observation records | 700 |
| Missing observation DV values | 0 |
| Missing required covariates | 0 |

This confirms that the stability workflow used the intended validated Oral analysis inputs rather than the earlier independently generated sensitivity cohort.

## 2. Covariate correlation and bootstrap stability

### WT, CRCL, and AGE

The principal raw-scale Spearman correlations were:

| Covariate pair | Spearman correlation | Bootstrap 95% interval |
|---|---:|---:|
| WT–CRCL | 0.007 | -0.194 to 0.211 |
| WT–AGE | -0.141 | -0.358 to 0.074 |
| CRCL–AGE | 0.016 | -0.191 to 0.225 |

The corresponding model-scale results were nearly identical because the selected transformations were monotonic.

None of the three bootstrap intervals excluded zero. The cohort therefore contains little evidence of a stable association among WT, CRCL, and AGE.

### Interpretation

This is not evidence of overparameterization. Instead, the current covariate distribution contains very little overlapping information among WT, CRCL, and AGE.

This result is also important biologically. The intended use case assumed that CRCL would be partly driven by AGE and WT. That dependency is not visible in the analyzed cohort. Consequently, the current dataset is not a strong test of whether physiologically dependent WT, AGE, and CRCL effects can be separated by the PopPK model.

Before using this workflow as a formal overparameterization stress test, the derivation of CRCL in the validated cohort should be verified. If the intended simulation design requires CRCL to depend on AGE and WT, that dependency should be explicitly represented in the cohort-generation process.

## 3. VIF and design condition numbers

The transformed covariate design matrices showed minimal collinearity:

| Design | Maximum VIF | Design condition number |
|---|---:|---:|
| WT + CRCL | 1.005 | 1.075 |
| WT + AGE | 1.040 | 1.219 |
| CRCL + AGE | 1.004 | 1.066 |
| WT + CRCL + AGE | 1.047 | 1.250 |
| All candidate covariates | 1.056 | 1.295 |

These values do not indicate a design-level collinearity problem. They should still be treated as diagnostic measures rather than automatic inclusion or exclusion criteria.

The design diagnostics answer only whether the covariate columns overlap strongly. They do not establish whether the nonlinear mixed-effects model can estimate the corresponding covariate effects.

## 4. Base-model ETA_CL signals

The validated base model showed the following subject-level ETA_CL relationships:

| Covariate | Spearman correlation | Bootstrap 95% interval | Interpretation |
|---|---:|---:|---|
| WT | 0.298 | 0.098 to 0.492 | Stable positive residual relationship |
| CRCL | 0.455 | 0.276 to 0.611 | Stable positive residual relationship |
| AGE | -0.193 | -0.390 to 0.014 | Suggestive negative relationship; interval includes zero |
| ALB | 0.059 | -0.143 to 0.251 | No stable relationship |
| SEX_MALE | 0.157 | -0.049 to 0.349 | Weak relationship; interval includes zero |

WT and CRCL produced visible and bootstrap-stable relationships with base-model ETA_CL. This is consistent with omitted covariate signal and supports investigating both effects.

These ETA results do not prove that WT or CRCL will improve the model. They show that the validated base model contains residual between-subject structure associated with these covariates.

## 5. Fit-validity gate

### Validated base model

The validated base model passed the fit-validity gate:

- OBJF: -1548.53
- convergence code: 0
- covariance matrix available, finite, and positive definite
- workflow classification: evaluable

### Continuous-covariate models

The following models failed convergence and were classified as not evaluable:

| Model | OBJF | Change versus base | Convergence code |
|---|---:|---:|---:|
| WT | 5974.16 | -7522.69 | 1 |
| CRCL | 8773.51 | -10322.04 | 1 |
| AGE | 10284.49 | -11833.02 | 1 |
| ALB | 2313.05 | -3861.58 | 1 |
| WT + CRCL | 12432.30 | -13980.83 | 1 |
| WT + AGE | 13532.21 | -15080.74 | 1 |
| CRCL + AGE | 15020.61 | -16569.14 | 1 |
| WT + CRCL + AGE | 16537.22 | -18085.75 | 1 |

The large objective-function increases are incompatible with trustworthy nested-model comparisons. Adding a covariate with an estimated effect near zero should allow the candidate model to approximate the base model. The inability to do so indicates a shared continuous-covariate fitting, model-construction, initialization, or optimization problem.

These results must not be interpreted as evidence that WT, CRCL, AGE, or ALB lack an effect.

## 6. Covariate-effect uncertainty

The failed continuous-covariate models returned nearly identical estimates of approximately -0.000177 for every continuous theta. Their effect ratios were essentially 1.00, and none of their confidence intervals excluded zero.

Because these fits did not converge, those estimates are optimizer artifacts rather than meaningful null-effect estimates. The repeated estimate across different covariates and models further supports a common fitting problem.

### SEX effect

The final evaluable SEX fit produced:

| Metric | Result |
|---|---:|
| theta_sex | 0.0667 |
| Standard error | 0.0463 |
| RSE | 69.5% |
| 95% confidence interval | -0.0242 to 0.1575 |
| Estimated male/female CL ratio | 1.069 |
| OBJF improvement versus base | 1.95 |

The estimated effect corresponds to approximately 6.9% higher clearance in males. However:

- the 95% confidence interval includes zero;
- the RSE is high;
- the objective-function improvement is below 3.84; and
- the bootstrap ETA_CL–SEX interval includes zero.

SEX should therefore be classified as uncertain and not supported for inclusion based on the present analysis.

## 7. ETA_CL correlation after covariate inclusion

For the valid SEX model, the residual ETA_CL–SEX Spearman correlation was reduced from 0.157 in the base model to approximately 0.015. Its bootstrap interval after inclusion was -0.184 to 0.217.

This shows that the fitted SEX term absorbed the weak residual SEX relationship. However, removal of an ETA relationship is not sufficient by itself to support inclusion. The small objective-function improvement and imprecise theta estimate remain the primary limitations.

ETA_CL results from the failed WT, CRCL, AGE, ALB, and joint models must not be interpreted. Even where a residual correlation appears lower, the underlying fit was invalid.

## 8. Theta parameter correlations

The reported correlations among theta parameters in the joint models were numerically close to zero.

These values must not be interpreted as evidence that the effects are independently identifiable because every joint model failed convergence. A parameter-correlation matrix is meaningful only after the model reaches a valid optimum with reliable uncertainty estimation.

Therefore, the current theta-correlation results neither support nor refute overparameterization.

## 9. Joint-model and drop-one identifiability

All joint WT/CRCL/AGE models were classified as not evaluable. The full WT + CRCL + AGE model and each reduced model failed convergence.

The drop-one comparisons produced large negative objective-function changes:

| Dropped effect | Reported drop-one change |
|---|---:|
| WT | -1516.61 |
| CRCL | -3005.01 |
| AGE | -4104.92 |

These values are consequences of comparing invalid fits and are not likelihood-ratio evidence. They must not be used to rank the effects or conclude that the full model is overparameterized.

A valid overparameterization assessment requires:

1. valid individual covariate fits;
2. a valid full joint fit;
3. valid reduced joint fits;
4. reliable covariance and uncertainty;
5. interpretable theta correlations;
6. stable coefficient estimates; and
7. meaningful drop-one likelihood comparisons.

Those requirements were not met in the current run.

## Overall interpretation

### What can be concluded

- The workflow used the intended validated Oral cohort and validated base fit.
- The cohort contains no important WT–CRCL–AGE design-level collinearity.
- WT and CRCL show stable residual relationships with base-model ETA_CL.
- SEX can be fitted successfully but is not supported as a stable CL covariate.
- The continuous-covariate candidate-fitting problem is reproducible across individual and joint models.

### What cannot be concluded

- WT, CRCL, AGE, and ALB cannot be classified as true negatives.
- Delta-OFV values from the failed continuous-covariate models cannot be interpreted.
- The repeated near-zero theta estimates cannot be interpreted as absence of effect.
- Theta correlations from failed joint models cannot establish identifiability.
- Drop-one results from failed models cannot establish redundancy.
- The current workflow cannot determine whether WT + CRCL + AGE is overparameterized.

## Recommended next steps

### 1. Keep downstream selection paused

Do not proceed to final covariate selection, full model bootstrap, or a broader scenario ladder until the continuous-covariate fits are valid.

### 2. Test base-model reproducibility inside the candidate builder

The candidate model with every new theta fixed to zero should reproduce the validated base-model objective function closely. This should be tested before estimating any covariate effect.

If the zero-effect candidate does not reproduce the base fit, compare:

- structural model equations;
- residual-error parameterization;
- random-effect parameterization;
- data columns and units;
- event records;
- fixed-effect starting values;
- omega starting values;
- estimation controls; and
- the method used to reconstruct the candidate model.

### 3. Diagnose WT first

Use WT as the first continuous-covariate diagnostic because:

- WT has a clear base ETA_CL signal;
- its transformed covariate is well behaved;
- it has little correlation with CRCL or AGE; and
- the single-covariate model is simpler than a joint model.

The WT model should pass the complete fit-validity gate before CRCL, AGE, or joint models are interpreted.

### 4. Do not rely on cached failed fits

Failed or nonconverged fits should not be silently reloaded as valid cached results. The workflow should either:

- avoid saving failed fits;
- delete failed cached objects before retrying; or
- explicitly force a refit after code or initialization changes.

### 5. Verify the intended CRCL dependency

If the scientific objective is to stress-test joint WT, AGE, and CRCL identifiability, verify that the validated cohort actually encodes the intended dependency of CRCL on AGE and WT.

The current correlation results indicate that it does not contain a meaningful dependency among those variables.

### 6. Repeat the identifiability assessment only after valid fitting

Once the individual and joint models are valid, reassess:

- covariate-effect estimates and uncertainty;
- residual ETA_CL correlations;
- theta parameter correlations;
- fit and covariance condition numbers;
- coefficient shifts in drop-one models;
- changes in CL IIV;
- likelihood-based drop-one comparisons; and
- subject-level model bootstrap stability.

## Current decision

**Status: fitting problem unresolved; overparameterization not evaluable.**

The present outputs should be retained as a diagnostic record, but they should not be used for final covariate-selection conclusions. The next milestone is a valid continuous WT candidate fit that reproduces or improves upon the validated base model.
