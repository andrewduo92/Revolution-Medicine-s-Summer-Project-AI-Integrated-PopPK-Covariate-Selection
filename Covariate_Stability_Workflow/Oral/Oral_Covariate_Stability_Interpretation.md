# Oral Covariate Stability Interpretation


## Interpretation note


The files in this bundle appear to combine two stages of the workflow: an earlier fit-validity screen, and a later bootstrap layer for the WT + CRCL + AGE model. Those layers should be read separately. Correlation alone is treated as a warning signal, not proof of overparameterization.


## 1) Subject-level covariate correlations


The raw and transformed covariate correlations are small overall. WT–CRCL is essentially zero, and the strongest continuous pairwise relationship is WT vs AGE at only about -0.141 on both the raw and model scales. The bootstrap intervals for these correlations cross zero, so the data do not show severe covariate collinearity.


### Key pairwise correlations


| DATA_SCALE   | COVARIATE_1   | COVARIATE_2   |   CORRELATION |   BOOTSTRAP_LOWER_95 |   BOOTSTRAP_UPPER_95 |   SIGN_STABILITY |
|:-------------|:--------------|:--------------|--------------:|---------------------:|---------------------:|-----------------:|
| raw          | WT            | AGE           |    -0.141318  |           -0.358439  |            0.0742723 |           0.9075 |
| raw          | CRCL          | ALB           |    -0.111311  |           -0.29611   |            0.0752292 |           0.87   |
| raw          | AGE           | ALB           |     0.100478  |           -0.0948789 |            0.287829  |           0.849  |
| raw          | CRCL          | SEX_MALE      |     0.0929169 |           -0.10267   |            0.292537  |           0.8345 |
| raw          | WT            | ALB           |    -0.0718752 |           -0.274856  |            0.131057  |           0.762  |
| raw          | ALB           | SEX_MALE      |    -0.0561662 |           -0.262439  |            0.133367  |           0.702  |


### Model-scale correlations


| DATA_SCALE   | COVARIATE_1   | COVARIATE_2   |   CORRELATION |   BOOTSTRAP_LOWER_95 |   BOOTSTRAP_UPPER_95 |   SIGN_STABILITY |
|:-------------|:--------------|:--------------|--------------:|---------------------:|---------------------:|-----------------:|
| model_scale  | WT_LOG        | AGE_LOG       |    -0.141318  |           -0.344135  |            0.0744237 |           0.904  |
| model_scale  | CRCL_LOG      | ALB_LOG       |    -0.111311  |           -0.289029  |            0.0848378 |           0.8775 |
| model_scale  | AGE_LOG       | ALB_LOG       |     0.100478  |           -0.0947253 |            0.291873  |           0.844  |
| model_scale  | CRCL_LOG      | SEX_MALE      |     0.0929169 |           -0.11749   |            0.286452  |           0.821  |
| model_scale  | WT_LOG        | ALB_LOG       |    -0.0718752 |           -0.273229  |            0.126131  |           0.7585 |
| model_scale  | ALB_LOG       | SEX_MALE      |    -0.0561662 |           -0.249268  |            0.141288  |           0.7135 |


## 2) Fit-validity gate and objective-function change


The fit-diagnostics table shows the validated base model and the rebuilt base model agreeing closely (OBJF -1548.528 vs -1548.559, a difference of 0.03), with covariance OK in both. In the same table, WT, CRCL, AGE, ALB, WT+CRCL, WT+AGE, CRCL+AGE, and WT+CRCL+AGE are not evaluable in that earlier candidate-fit pass. SEX is the only evaluable candidate there, but it is weak: Delta-OFV is only 1.95 and the confidence interval for theta_sex crosses zero.


### Fit diagnostics summary


| FIT_ID      | INCLUDED_COVARIATES   | FIT_OBJECT_OK   |     OBJF |   DELTA_OFV_VS_BASE |   CONVERGENCE_CODE | CONVERGENCE_OK   | COVARIANCE_OK   | FIT_EVALUABLE   |
|:------------|:----------------------|:----------------|---------:|--------------------:|-------------------:|:-----------------|:----------------|:----------------|
| BASE        | NONE                  | True            | -1548.53 |              0      |                  0 | True             | True            | True            |
| WT          | WT                    | True            |  5974.16 |          -7522.69   |                  1 | False            | True            | False           |
| CRCL        | CRCL                  | True            |  8773.51 |         -10322      |                  1 | False            | True            | False           |
| AGE         | AGE                   | True            | 10284.5  |         -11833      |                  1 | False            | True            | False           |
| ALB         | ALB                   | True            |  2313.05 |          -3861.58   |                  1 | False            | True            | False           |
| SEX         | SEX_MALE              | True            | -1550.48 |              1.9543 |                  0 | True             | True            | True            |
| WT_CRCL     | WT;CRCL               | True            | 12432.3  |         -13980.8    |                  1 | False            | True            | False           |
| WT_AGE      | WT;AGE                | True            | 13532.2  |         -15080.7    |                  1 | False            | True            | False           |
| CRCL_AGE    | CRCL;AGE              | True            | 15020.6  |         -16569.1    |                  1 | False            | True            | False           |
| WT_CRCL_AGE | WT;CRCL;AGE           | True            | 16537.2  |         -18085.8    |                  1 | False            | True            | False           |


## 3) Covariate-effect estimates and uncertainty


The covariate-effect uncertainty table shows that the continuous-covariate estimates in the earlier failed pass are effectively near zero with intervals that include zero, which is consistent with optimizer artifacts rather than stable effect estimates. SEX is evaluable but uncertain: theta_sex is 0.0667, the 95% interval is -0.0242 to 0.1575, and the OFV improvement is below the usual forward-selection threshold.


| FIT_ID      | COVARIATE   | PARAMETER   |     ESTIMATE |   STANDARD_ERROR |   RSE_PERCENT |     LOWER_95 |    UPPER_95 | CI_EXCLUDES_ZERO   |   EFFECT_RATIO_AT_Q05 |   EFFECT_RATIO_AT_Q95 |
|:------------|:------------|:------------|-------------:|-----------------:|--------------:|-------------:|------------:|:-------------------|----------------------:|----------------------:|
| WT          | WT          | theta_wt    | -0.00017714  |      0.148445    |    83801.1    | -0.29113     | 0.290775    | False              |               1.00005 |              0.999962 |
| CRCL        | CRCL        | theta_crcl  | -0.00017714  |      0.000122528 |       69.1702 | -0.000417295 | 6.30151e-05 | False              |               1.00007 |              0.999951 |
| AGE         | AGE         | theta_age   | -0.00017714  |      0.000114436 |       64.6019 | -0.000401434 | 4.71542e-05 | False              |               1.00004 |              0.999948 |
| ALB         | ALB         | theta_alb   | -0.00017714  |      0.638007    |   360171      | -1.25067     | 1.25032     | False              |               1.00003 |              0.999976 |
| SEX         | SEX_MALE    | theta_sex   |  0.0666615   |      0.0463337   |       69.5059 | -0.0241526   | 0.157476    | False              |               1       |              1.06893  |
| WT_CRCL     | WT          | theta_wt    | -0.00017714  |      0.000105283 |       59.4348 | -0.000383494 | 2.92141e-05 | False              |               1.00005 |              0.999962 |
| WT_CRCL     | CRCL        | theta_crcl  | -0.00017714  |      0.000105283 |       59.4351 | -0.000383495 | 2.92152e-05 | False              |               1.00007 |              0.999951 |
| WT_AGE      | WT          | theta_wt    | -0.00017714  |      0.000101373 |       57.2277 | -0.000375831 | 2.15514e-05 | False              |               1.00005 |              0.999962 |
| WT_AGE      | AGE         | theta_age   | -0.00017714  |      0.000101373 |       57.2276 | -0.000375831 | 2.1551e-05  | False              |               1.00004 |              0.999948 |
| CRCL_AGE    | CRCL        | theta_crcl  | -0.00017714  |      9.6713e-05  |       54.5969 | -0.000366697 | 1.24174e-05 | False              |               1.00007 |              0.999951 |
| CRCL_AGE    | AGE         | theta_age   | -0.00017714  |      9.67129e-05 |       54.5969 | -0.000366697 | 1.24173e-05 | False              |               1.00004 |              0.999948 |
| WT_CRCL_AGE | WT          | theta_wt    | -0.00017714  |      9.25692e-05 |       52.2577 | -0.000358576 | 4.29574e-06 | False              |               1.00005 |              0.999962 |
| WT_CRCL_AGE | CRCL        | theta_crcl  | -0.00017714  |      9.25691e-05 |       52.2576 | -0.000358575 | 4.29554e-06 | False              |               1.00007 |              0.999951 |
| WT_CRCL_AGE | AGE         | theta_age   | -0.000177139 |      9.25691e-05 |       52.2578 | -0.000358575 | 4.2961e-06  | False              |               1.00004 |              0.999948 |


## 4) Residual ETA_CL relationships


The base model shows moderate WT and CRCL signal in ETA_CL: WT Spearman correlation is 0.298 (bootstrap interval 0.098 to 0.492) and CRCL is 0.455 (0.276 to 0.611). After SEX is included, the residual SEX–ETA_CL correlation is close to zero, which is consistent with a weak effect being absorbed by the model. The later WT + CRCL + AGE bootstrap layer should be read separately from the earlier invalid fit layer.


### ETA_CL bootstrap correlations (selected rows)


| FIT_ID   | COVARIATE   | METHOD   |   CORRELATION |   BOOTSTRAP_LOWER_95 |   BOOTSTRAP_UPPER_95 |   SIGN_STABILITY |
|:---------|:------------|:---------|--------------:|---------------------:|---------------------:|-----------------:|
| BASE     | WT          | spearman |     0.298134  |            0.0978957 |            0.491623  |           0.9985 |
| BASE     | WT          | pearson  |     0.44127   |            0.222706  |            0.613929  |           1      |
| BASE     | CRCL        | spearman |     0.454989  |            0.275909  |            0.611478  |           1      |
| BASE     | CRCL        | pearson  |     0.537603  |            0.360063  |            0.682986  |           1      |
| BASE     | AGE         | spearman |    -0.192914  |           -0.390446  |            0.013973  |           0.967  |
| BASE     | AGE         | pearson  |    -0.208531  |           -0.412836  |            0.0164466 |           0.961  |
| BASE     | ALB         | spearman |     0.0586139 |           -0.143004  |            0.251082  |           0.7195 |
| BASE     | ALB         | pearson  |     0.0580989 |           -0.153884  |            0.255173  |           0.687  |
| BASE     | SEX_MALE    | spearman |     0.157404  |           -0.0492715 |            0.349025  |           0.9345 |
| BASE     | SEX_MALE    | pearson  |     0.140476  |           -0.0448952 |            0.322945  |           0.925  |


## 5) Theta-parameter correlations and joint identifiability


The theta-correlation matrix for the joint models is essentially zero for every pair, and the design diagnostics are benign: VIFs are about 1.00 to 1.05 and design condition numbers are about 1.07 to 1.25. That does not suggest severe collinearity. However, the joint identifiability table marks all joint models as NOT_EVALUABLE because the fit or effect uncertainty was not numerically valid in that earlier candidate-fit pass, so those likelihood results should not be treated as final.


### Theta correlations


| FIT_ID      | PARAMETER_1   | PARAMETER_2   |   PARAMETER_CORRELATION |   ABS_PARAMETER_CORRELATION |
|:------------|:--------------|:--------------|------------------------:|----------------------------:|
| WT_CRCL     | theta_wt      | theta_crcl    |            -9.23458e-07 |                 9.23458e-07 |
| WT_AGE      | theta_wt      | theta_age     |             6.41636e-06 |                 6.41636e-06 |
| CRCL_AGE    | theta_crcl    | theta_age     |             1.23762e-07 |                 1.23762e-07 |
| WT_CRCL_AGE | theta_wt      | theta_crcl    |            -8.77094e-09 |                 8.77094e-09 |
| WT_CRCL_AGE | theta_wt      | theta_age     |            -5.16943e-08 |                 5.16943e-08 |
| WT_CRCL_AGE | theta_crcl    | theta_age     |             1.2313e-07  |                 1.2313e-07  |


### Joint identifiability summary


| FIT_ID      | INCLUDED_COVARIATES   | FIT_EVALUABLE   |    OBJF |   DELTA_OFV_VS_BASE | COVARIANCE_OK   |   FIT_CONDITION_NUMBER |   COVARIANCE_CORRELATION_CONDITION_NUMBER |   MAX_VIF |   DESIGN_CONDITION_NUMBER |   MAX_ABS_THETA_CORRELATION |   MAX_THETA_RSE_PERCENT | ALL_THETA_UNCERTAINTY_AVAILABLE   | IDENTIFIABILITY_STATUS   | OVERPARAMETERIZATION_CONCLUSION                                                                                        |
|:------------|:----------------------|:----------------|--------:|--------------------:|:----------------|-----------------------:|------------------------------------------:|----------:|--------------------------:|----------------------------:|------------------------:|:----------------------------------|:-------------------------|:-----------------------------------------------------------------------------------------------------------------------|
| WT_CRCL     | WT;CRCL               | False           | 12432.3 |            -13980.8 | True            |                    nan |                                   1.00003 |   1.00517 |                   1.0745  |                 9.23458e-07 |                 59.4351 | True                              | NOT_EVALUABLE            | The model cannot be evaluated for overparameterization because the fit or effect uncertainty is not numerically valid. |
| WT_AGE      | WT;AGE                | False           | 13532.2 |            -15080.7 | True            |                    nan |                                   1.00005 |   1.03971 |                   1.21894 |                 6.41636e-06 |                 57.2277 | True                              | NOT_EVALUABLE            | The model cannot be evaluated for overparameterization because the fit or effect uncertainty is not numerically valid. |
| CRCL_AGE    | CRCL;AGE              | False           | 15020.6 |            -16569.1 | True            |                    nan |                                   1.00003 |   1.00404 |                   1.0656  |                 1.23762e-07 |                 54.5969 | True                              | NOT_EVALUABLE            | The model cannot be evaluated for overparameterization because the fit or effect uncertainty is not numerically valid. |
| WT_CRCL_AGE | WT;CRCL;AGE           | False           | 16537.2 |            -18085.8 | True            |                    nan |                                   1.00002 |   1.04745 |                   1.2497  |                 1.2313e-07  |                 52.2578 | True                              | NOT_EVALUABLE            | The model cannot be evaluated for overparameterization because the fit or effect uncertainty is not numerically valid. |


## 6) Drop-one comparisons


The drop-one table is descriptive only because the full WT + CRCL + AGE model was not evaluable in the earlier candidate-fit pass. Removing WT, CRCL, or AGE produces large apparent Delta-OFV changes, but those comparisons should not be used as final selection evidence.


| FULL_FIT_ID   | REDUCED_FIT_ID   | DROPPED_COVARIATE   | FULL_FIT_EVALUABLE   | REDUCED_FIT_EVALUABLE   |   FULL_OBJF |   REDUCED_OBJF |   DELTA_OFV_FOR_DROPPED_EFFECT |   MAX_COMMON_THETA_SHIFT_PERCENT |   MAX_COMMON_THETA_RSE_CHANGE |
|:--------------|:-----------------|:--------------------|:---------------------|:------------------------|------------:|---------------:|-------------------------------:|---------------------------------:|------------------------------:|
| WT_CRCL_AGE   | CRCL_AGE         | WT                  | False                | False                   |     16537.2 |        15020.6 |                       -1516.61 |                      0.000376051 |                       2.33929 |
| WT_CRCL_AGE   | WT_AGE           | CRCL                | False                | False                   |     16537.2 |        13532.2 |                       -3005.01 |                      0.000376051 |                       4.97003 |
| WT_CRCL_AGE   | WT_CRCL          | AGE                 | False                | False                   |     16537.2 |        12432.3 |                       -4104.92 |                      6.26749e-06 |                       7.17743 |


## 7) Bootstrap stability


The WT + CRCL + AGE bootstrap is the strongest stable result in this bundle. Out of 200 bootstrap replicates, 194 were evaluable. The bootstrap medians and 95% intervals are: theta_wt 0.564 (0.350 to 0.769), theta_crcl 0.527 (0.392 to 0.629), and theta_age -0.223 (-0.394 to -0.039). WT and CRCL are clearly positive, and AGE is consistently negative.


| PARAMETER   |   N_SUCCESS |   MEDIAN_ESTIMATE |   LOWER_95 |   UPPER_95 |
|:------------|------------:|------------------:|-----------:|-----------:|
| theta_age   |         194 |         -0.222535 |  -0.394313 | -0.0394544 |
| theta_crcl  |         194 |          0.527371 |   0.391553 |  0.628776  |
| theta_wt    |         194 |          0.564096 |   0.350364 |  0.768916  |


### Bootstrap fit summary (first rows)


| FIT_ID    |     OBJF |   DELTA_OFV_VS_BASE |   CONVERGENCE_CODE | CONVERGENCE_OK   | COVARIANCE_OK   | FIT_EVALUABLE   |
|:----------|---------:|--------------------:|-------------------:|:-----------------|:----------------|:----------------|
| BOOT_0001 | -1644.29 |             95.7614 |                  0 | True             | True            | True            |
| BOOT_0002 | -1638.07 |             89.5441 |                  0 | True             | True            | True            |
| BOOT_0003 | -1592.08 |             43.5504 |                  0 | True             | True            | True            |
| BOOT_0004 | -1643.04 |             94.5118 |                  0 | True             | True            | True            |
| BOOT_0005 | -1618.97 |             70.445  |                  0 | True             | True            | True            |
| BOOT_0006 | -1671.7  |            123.169  |                  0 | True             | True            | True            |
| BOOT_0007 | -1562.82 |             14.2906 |                  0 | True             | True            | True            |
| BOOT_0008 | -1593.32 |             44.7885 |                  0 | True             | True            | True            |
| BOOT_0009 | -1604.81 |             56.2789 |                  0 | True             | True            | True            |
| BOOT_0010 | -1652.03 |            103.498  |                  0 | True             | True            | True            |


## 8) Bottom-line interpretation


The data do not show severe design-level collinearity, and correlation alone does not support an overparameterization claim. The earlier candidate-fit layer did not yield trustworthy WT, CRCL, AGE, ALB, or joint continuous-covariate likelihood results, while SEX was evaluable but weak and uncertain. The later WT + CRCL + AGE bootstrap is stable enough to summarize and supports a joint model with meaningful WT and CRCL effects and a smaller but still nonzero AGE contribution.


Recommended report wording: the covariate-correlation matrices showed only weak overlap among WT, CRCL, AGE, ALB, and SEX; VIFs and design-condition numbers were near 1; the earlier candidate-fit layer was not evaluable for the continuous covariates or joint models; and the later WT + CRCL + AGE bootstrap was stable across 194 of 200 replicates.
