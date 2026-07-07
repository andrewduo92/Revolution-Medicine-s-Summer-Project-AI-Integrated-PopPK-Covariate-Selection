# Oral 2CMT VPC

This folder contains the visual predictive check workflow for the selected oral two-compartment base PopPK model.

The purpose of this step is to evaluate whether simulations from the selected model can reproduce the observed concentration-time distribution before moving forward to SCM and covariate model development.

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

The VPC workflow is contained in:

```text
Oral_2CMT_VPC.Rmd
```

To run the workflow:

```bash
Rscript -e "rmarkdown::render('Oral_2CMT_VPC.Rmd')"
```

## Main Outputs

Running the workflow creates:

```text
Results/
├── Tables/
├── Figures/
└── Simulations/
```

Main VPC tables include:

```text
Results/Tables/oral_2cmt_vpc_final_interpretation.csv
Results/Tables/oral_2cmt_vpc_coverage_overall.csv
Results/Tables/oral_2cmt_vpc_coverage_by_time.csv
Results/Tables/oral_2cmt_vpc_percentile_check.csv
Results/Tables/oral_2cmt_vpc_summary.csv
```

Main VPC figures include:

```text
Results/Figures/oral_2cmt_vpc_percentile_plot.png
Results/Figures/oral_2cmt_vpc_percentile_plot_log_scale.png
Results/Figures/oral_2cmt_vpc_observed_vs_simulated_distribution_by_time.png
Results/Figures/oral_2cmt_vpc_coverage_by_time.png
```

## Results Summary

The VPC diagnostics support the selected oral two-compartment base model.

The final VPC interpretation was:

```text
Overall VPC status: Acceptable for SCM
Diagnostic items flagged for review: 0
```

The observed data were well covered by the model-simulated prediction intervals.

| VPC Metric | Result |
|---|---:|
| Number of timepoints evaluated | 7 |
| Median observed coverage inside simulated 90% prediction interval | 89% |
| Minimum observed coverage by time | 85% |
| Maximum observed coverage by time | 92% |
| Timepoints where observed 5th percentile was outside simulated interval | 0 |
| Timepoints where observed median was outside simulated interval | 0 |
| Timepoints where observed 95th percentile was outside simulated interval | 0 |

## Coverage by Time

Observed concentrations were generally close to the expected 90% coverage target at each sampling time.

| Time | Observations | Inside 90% Prediction Interval | Percent Inside |
|---:|---:|---:|---:|
| 0.5 | 100 | 90 | 90% |
| 1.0 | 100 | 92 | 92% |
| 2.0 | 100 | 86 | 86% |
| 4.0 | 100 | 85 | 85% |
| 8.0 | 100 | 89 | 89% |
| 12.0 | 100 | 90 | 90% |
| 24.0 | 100 | 88 | 88% |

The lowest observed coverage occurred at 4 hours, where 85% of observations fell within the simulated 5th to 95th percentile interval. This is still acceptable for this base-model VPC.

## Percentile Check

The observed 5th, 50th, and 95th percentiles were all contained within their corresponding simulated percentile intervals at every evaluated timepoint.

```text
Observed 5th percentile inside simulated interval: 7/7 timepoints
Observed median inside simulated interval: 7/7 timepoints
Observed 95th percentile inside simulated interval: 7/7 timepoints
```

This indicates that the model adequately reproduced the central tendency and variability of the observed concentration-time data.

## Interpretation

The selected oral two-compartment base model demonstrated acceptable predictive performance in the VPC.

Key findings:

- Median observed coverage was 89%, close to the expected 90% target.
- Coverage by time ranged from 85% to 92%.
- Observed 5th, 50th, and 95th percentiles were contained within simulated intervals at all timepoints.
- No VPC diagnostic items were flagged for review.
- The VPC status was acceptable for SCM.

## Current Conclusion

The oral two-compartment base model is acceptable for downstream covariate model development.

Based on the completed validation sequence:

```text
Data checkout: complete
Base model development: complete
Pilot parameter uncertainty: acceptable
GOF diagnostics: acceptable
VPC: acceptable
```

The model can proceed to:

```text
SCM / covariate model development
```

## Notes

This VPC evaluates the selected base model only. After SCM and final covariate model selection, VPC should be repeated for the final covariate model.
