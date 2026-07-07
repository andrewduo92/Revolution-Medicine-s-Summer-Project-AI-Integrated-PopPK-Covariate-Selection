# Oral 2CMT GOF Diagnostics

This folder contains the goodness-of-fit diagnostic workflow for the selected oral two-compartment base PopPK model.

The purpose of this step is to evaluate whether the selected base model adequately describes the observed concentration-time data before moving forward to VPC and covariate model development.

## Selected Base Model

The selected oral base model is:

```text
Oral two-compartment model
First-order absorption
Proportional residual error
IIV on CL and Vc
FOCEi estimation
```

## Main Workflow

The GOF diagnostic workflow is contained in:

```text
Oral_2CMT_GOF_Diagnostics.Rmd
```

To run the workflow:

```bash
Rscript -e "rmarkdown::render('Oral_2CMT_GOF_Diagnostics.Rmd')"
```

## Main Outputs

Running the workflow creates:

```text
Results/
├── Tables/
└── Figures/
```

Main GOF tables include:

```text
Results/Tables/oral_2cmt_gof_prediction_metrics.csv
Results/Tables/oral_2cmt_gof_residual_summary.csv
Results/Tables/oral_2cmt_gof_outlier_summary.csv
Results/Tables/oral_2cmt_gof_final_interpretation.csv
```

Main GOF figures include:

```text
Results/Figures/oral_2cmt_gof_dv_vs_pred.png
Results/Figures/oral_2cmt_gof_dv_vs_ipred.png
Results/Figures/oral_2cmt_gof_cwres_vs_time.png
Results/Figures/oral_2cmt_gof_cwres_vs_pred.png
Results/Figures/oral_2cmt_gof_cwres_distribution.png
Results/Figures/oral_2cmt_gof_cwres_qq_plot.png
Results/Figures/oral_2cmt_gof_observed_ipred_profiles_subset.png
```

## Results Summary

The GOF diagnostics support the selected oral two-compartment base model.

The final GOF interpretation was:

```text
Overall GOF status: Acceptable for VPC
Diagnostic items flagged for review: 0
```

The model showed strong agreement between observed concentrations and individual predictions:

| Metric | Value |
|---|---:|
| DV vs IPRED correlation | 0.9726 |
| DV vs PRED correlation | 0.9083 |
| IPRED RMSE | 0.2363 |
| PRED RMSE | 0.4207 |
| IPRED MAE | 0.1477 |
| PRED MAE | 0.2757 |

As expected, individual predictions performed better than population predictions because IPRED includes subject-specific ETA information.

## Residual Diagnostics

Conditional weighted residuals were centered near zero and had an approximately unit standard deviation:

| Residual Diagnostic | Value | Interpretation |
|---|---:|---|
| Mean CWRES | -0.0287 | Acceptable; centered near zero |
| SD CWRES | 0.9807 | Acceptable; close to one |
| Median CWRES | -0.0678 | Acceptable |
| 2.5th percentile CWRES | -1.8332 | Reasonable |
| 97.5th percentile CWRES | 2.0639 | Reasonable |

These results suggest that the residual behavior is generally consistent with an acceptable base model fit.

## Outlier Summary

The GOF workflow evaluated large residual outliers using CWRES thresholds.

```text
Number of observations: 700
abs(CWRES) > 2: 32 observations, 4.57%
abs(CWRES) > 3: 3 observations, 0.43%
```

The proportion of large residuals was acceptable. Only a small number of observations had absolute CWRES greater than 3.

## Interpretation

The selected oral two-compartment base model demonstrated acceptable GOF performance.

Key findings:

- Observed concentrations were strongly correlated with individual predictions.
- Individual prediction error was lower than population prediction error.
- CWRES values were centered near zero.
- CWRES variability was close to one.
- The proportion of large CWRES outliers was low.
- No GOF diagnostic items were flagged for review.

## Current Conclusion

The oral two-compartment base model is acceptable for the next stage of model validation.

Based on the GOF diagnostics, the model can proceed to:

```text
05_VPC/
```

After VPC is completed, the model can then be used as the base model for SCM and covariate model development.

## Notes

This GOF analysis evaluates the selected base model only. Additional GOF diagnostics should be repeated later for the final covariate model after SCM is complete.
