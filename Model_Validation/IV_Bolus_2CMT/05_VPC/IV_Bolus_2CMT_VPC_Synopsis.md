# IV Bolus 2CMT VPC Synopsis and Results

## Purpose

This document summarizes the visual predictive check (VPC) for the selected IV bolus two-compartment population PK model. The goal of this step was to evaluate whether the selected model can reproduce the central tendency and variability of the observed concentration-time data before proceeding to formal covariate evaluation.

## Model Context

The VPC was performed using the selected IV bolus 2CMT base model from model development:

- **Structural model:** two-compartment IV bolus model
- **Dose input:** direct input into the central compartment
- **Absorption:** not applicable; no depot compartment and no KA parameter
- **Fixed-effect parameters:** CL, Vc, Q, Vp
- **Residual error model:** proportional error
- **IIV structure:** IIV on CL and Vc
- **Estimation method for selected base model:** FOCEi
- **Selected fit object:** `../01_Base_Model_Development/Results/Fits/selected_focei_base_model_iv_bolus_2cmt.rds`

## VPC Approach

The VPC compared observed concentrations with simulated concentration-time profiles generated from the selected IV bolus 2CMT model. Observed percentiles were compared against simulated prediction intervals at each nominal sampling time.

The primary diagnostic criteria were:

- Percent of observed concentrations falling inside the simulated 90% prediction interval
- Whether the observed 5th percentile fell outside the simulated percentile interval
- Whether the observed median fell outside the simulated percentile interval
- Whether the observed 95th percentile fell outside the simulated percentile interval

## Overall VPC Results

| Metric | Result |
|---|---:|
| Time points evaluated | 7 |
| Median observed coverage inside simulated 90% PI | 89% |
| Minimum observed coverage inside simulated 90% PI | 87% |
| Maximum observed coverage inside simulated 90% PI | 93% |
| Time points with observed 5th percentile outside simulated interval | 0 |
| Time points with observed median outside simulated interval | 0 |
| Time points with observed 95th percentile outside simulated interval | 0 |

## Coverage by Time

|   Time (h) |   Observed records |   Inside simulated 90% PI | Observed coverage   |
|-----------:|-------------------:|--------------------------:|:--------------------|
|        0.5 |                100 |                        89 | 89%                 |
|        1   |                100 |                        93 | 93%                 |
|        2   |                100 |                        87 | 87%                 |
|        4   |                100 |                        89 | 89%                 |
|        8   |                100 |                        88 | 88%                 |
|       12   |                100 |                        90 | 90%                 |
|       24   |                100 |                        89 | 89%                 |

## Final VPC Interpretation

| Diagnostic item                                                   | Value                                   | Status             |
|:------------------------------------------------------------------|:----------------------------------------|:-------------------|
| Median observed coverage inside simulated 90% prediction interval | 89%                                     | Acceptable         |
| Observed 5th percentile outside simulated percentile interval     | 0                                       | Acceptable         |
| Observed median outside simulated percentile interval             | 0                                       | Acceptable         |
| Observed 95th percentile outside simulated percentile interval    | 0                                       | Acceptable         |
| Overall VPC status                                                | 0 diagnostic item(s) flagged for review | Acceptable for SCM |

## Synopsis

The IV bolus 2CMT VPC supports the adequacy of the selected base model. Median observed coverage inside the simulated 90% prediction interval was **89%**, with coverage ranging from **87% to 93%** across the seven nominal sampling time points.

No observed 5th percentile, median, or 95th percentile time point fell outside the corresponding simulated percentile interval. This indicates that the model adequately reproduces both the central tendency and variability of the observed IV bolus concentration-time data.

The overall VPC status was:

```text
Acceptable for SCM
```

## Conclusion

The VPC results are acceptable. The selected IV bolus 2CMT base model is suitable to advance to formal covariate testing / SCM.

## Recommended Next Step

Proceed to:

```text
06_SCM
```

for controlled covariate testing using the validated IV bolus 2CMT base model.

## Key Output Files

### Tables

- `Results/Tables/iv_bolus_2cmt_vpc_coverage_by_time.csv`
- `Results/Tables/iv_bolus_2cmt_vpc_coverage_overall.csv`
- `Results/Tables/iv_bolus_2cmt_vpc_final_interpretation.csv`

### Figures

- `Results/Figures/iv_bolus_2cmt_vpc_percentile_plot.png`
- `Results/Figures/iv_bolus_2cmt_vpc_percentile_plot_log_scale.png`
- `Results/Figures/iv_bolus_2cmt_vpc_observed_vs_simulated_distribution_by_time.png`
- `Results/Figures/iv_bolus_2cmt_vpc_coverage_by_time.png`
