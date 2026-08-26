---
output:
  pdf_document: default
  html_document: default
---
# Oral Covariate Stability and Identifiability Analysis

## Purpose

This analysis evaluates whether candidate covariate effects on oral clearance are:

- supported by the validated Oral PopPK dataset;
- stable across subject-level resampling;
- estimated with acceptable numerical and statistical uncertainty; and
- jointly identifiable when correlated or physiologically related covariates are included together.

Covariate correlation alone is treated as a warning signal, not proof of overparameterization. A model is considered potentially overparameterized only when joint effects cannot be estimated reliably, as shown by convergence failure, covariance problems, large uncertainty, strong parameter correlations, unstable estimates, or adverse drop-one behavior.

## Executive summary

The validated Oral cohort and base fit were used. The data do not show severe design-level collinearity: WT, CRCL, and AGE are only weakly correlated on both raw and transformed scales, and the bootstrap intervals for the main pairwise correlations all cross zero. The transformed covariate design matrices also have VIFs close to 1 and low condition numbers, so the dataset does not show design-level overlap that would make WT, CRCL, and AGE intrinsically indistinguishable.

The main continuous-covariate models now support a bottom-up joint interpretation. WT, CRCL, and AGE all contribute in the final joint WT + CRCL + AGE model, and the drop-one comparisons are evaluable. In that joint model, dropping WT worsens the fit by about 21 OBJF units, dropping CRCL worsens it by about 41.5 OBJF units, and dropping AGE worsens it by about 5.2 OBJF units. This means CRCL is the strongest of the three, WT is also meaningful, and AGE is weaker but still contributes.

The bootstrap layer is stable enough to summarize. Out of 200 bootstrap replicates, 194 were evaluable. The bootstrap medians and 95% intervals were: theta_wt 0.564 (0.350 to 0.769), theta_crcl 0.527 (0.392 to 0.629), and theta_age -0.223 (-0.394 to -0.039). WT and CRCL are clearly positive, and AGE is consistently negative.

SEX was evaluable but weak and uncertain. Its objective-function improvement was below the usual 3.84 threshold and its confidence interval included zero, so SEX is not supported as a stable CL covariate in this run.

## 1. Data and path audit

The workflow used the intended validated Oral analysis inputs rather than the earlier independently generated sensitivity cohort. The checks confirmed:

| Measure | Result |
|---|---:|
| Subjects | 100 |
| Total records | 800 |
| Dose records | 100 |
| Observation records | 700 |
| Missing observation DV values | 0 |
| Missing required covariates | 0 |

## 2. Covariate correlation and bootstrap stability

### WT, CRCL, AGE, ALB, and SEX

The principal subject-level correlations are small overall. The strongest continuous pairwise relationship is WT vs AGE at about -0.141 on both the raw and model scales. WT–CRCL is essentially zero, and CRCL–AGE is also near zero. The bootstrap intervals for these correlations cross zero, so the data do not show severe covariate collinearity.

Selected raw-scale results:

| Covariate pair | Correlation | Bootstrap 95% interval |
|---|---:|---:|
| WT–CRCL | 0.007 | -0.194 to 0.211 |
| WT–AGE | -0.141 | -0.358 to 0.074 |
| CRCL–AGE | 0.016 | -0.191 to 0.225 |
| WT–ALB | -0.072 | -0.275 to 0.131 |
| CRCL–ALB | -0.111 | -0.296 to 0.075 |
| ALB–SEX_MALE | -0.056 | -0.262 to 0.133 |

This is not evidence of overparameterization. Instead, the current covariate distribution contains little overlapping information among WT, CRCL, and AGE.

## 3. VIF and design condition numbers

The transformed covariate design matrices show minimal collinearity:

| Design | Maximum VIF | Design condition number |
|---|---:|---:|
| WT + CRCL | 1.005 | 1.075 |
| WT + AGE | 1.040 | 1.219 |
| CRCL + AGE | 1.004 | 1.066 |
| WT + CRCL + AGE | 1.047 | 1.250 |
| All candidate covariates | 1.056 | 1.295 |

These values do not indicate a design-level collinearity problem. They should still be treated as diagnostic measures rather than automatic inclusion or exclusion criteria.

## 4. Base-model ETA_CL signals

The validated base model shows residual ETA_CL relationships that are consistent with omitted covariate signal:

| Covariate | Spearman correlation | Bootstrap 95% interval |
|---|---:|---:|
| WT | 0.298 | 0.098 to 0.492 |
| CRCL | 0.455 | 0.276 to 0.611 |
| AGE | -0.193 | -0.390 to 0.014 |
| ALB | 0.059 | -0.143 to 0.251 |
| SEX_MALE | 0.157 | -0.049 to 0.349 |

WT and CRCL show the clearest residual relationships with base-model ETA_CL, which supports testing them as covariates on CL.

## 5. Fit-validity gate and objective-function change

The validated base model reproduces well in the rebuilt workflow. The final bottom-up models now give valid nested comparisons for the joint WT + CRCL + AGE analysis.

### Final joint model
The final WT + CRCL + AGE model is evaluable and has a stable covariance estimate.

### Drop-one comparisons from the final joint model

| Dropped effect | Drop-one change in OBJF | Interpretation |
|---|---:|---|
| WT | 21.097 | WT contributes meaningfully |
| CRCL | 41.478 | CRCL contributes strongly |
| AGE | 5.166 | AGE contributes, but more weakly |

The joint model is therefore not supported by correlation alone; it is supported by the nested likelihood comparisons and the bootstrap layer.

## 6. Covariate-effect uncertainty

The final bootstrap layer is the cleanest source of covariate-effect stability in this bundle. Out of 200 bootstrap replicates, 194 were evaluable.

### Bootstrap theta summaries

| Parameter | N success | Median estimate | Lower 95% | Upper 95% |
|---|---:|---:|---:|---:|
| theta_wt | 194 | 0.564 | 0.350 | 0.769 |
| theta_crcl | 194 | 0.527 | 0.392 | 0.629 |
| theta_age | 194 | -0.223 | -0.394 | -0.039 |

Interpretation:
- WT is supported and positive.
- CRCL is supported and is the strongest of the three.
- AGE is weaker, but still stable and consistently negative.

### SEX effect

SEX remains weak and uncertain. It is evaluable, but the objective-function improvement is below the usual forward-selection threshold and the confidence interval includes zero. SEX is therefore not supported as a stable CL covariate in this run.

## 7. Theta parameter correlations and joint identifiability

The joint-model theta correlations are essentially zero for every pair, and the design diagnostics remain benign. That does not suggest severe collinearity. Instead, the joint model appears to be numerically stable enough to support interpretation of the WT + CRCL + AGE effects.

The key evidence against an overparameterization claim is:

- weak subject-level covariate correlations;
- VIFs near 1 and low condition numbers;
- evaluable joint model fits;
- meaningful drop-one effects for WT, CRCL, and AGE; and
- stable bootstrap theta distributions.

## 8. Bottom-line interpretation

The data do not show severe design-level collinearity, and correlation alone does not support an overparameterization claim. The final joint WT + CRCL + AGE model is now supported by nested fit comparisons and by bootstrap stability.

> The covariate-correlation matrices showed only weak overlap among WT, CRCL, AGE, ALB, and SEX; VIFs and design-condition numbers were near 1; the final WT + CRCL + AGE model passed the fit-validity gate; drop-one comparisons showed meaningful contributions from WT, CRCL, and AGE; and the bootstrap results were stable across 194 of 200 replicates.
