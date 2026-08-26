# Oral 2CMT Parameter Uncertainty

This folder contains the parameter uncertainty workflow for the selected oral two-compartment base PopPK model.

The goal is to evaluate whether the selected base model parameters are estimated reliably enough to support downstream model development, including covariate modeling and SCM.

## Selected Base Model

The selected oral base model is:

```text
Oral two-compartment model
First-order absorption
Proportional residual error
IIV on CL and Vc
FOCEi estimation
```

## Main Inputs

```text
Model_Validation/Oral_2CMT/01_Base_Model_Development/Results/Fits/selected_focei_base_model_oral_2cmt.rds
Synthetic_Cohort/Upd_Scaled_Syn_Cohort_2_Cmpt_oral/updated_sim_data.csv
```

## Main Outputs

```text
Results/
├── Tables/
├── Figures/
└── Fits/
```

## Run

```bash
Rscript -e "rmarkdown::render('Oral_2CMT_Parameter_Uncertainty.Rmd')"
```

For testing, the bootstrap is set to a small number of replicates. Increase the number of bootstrap replicates later for a final analysis.

## Results Summary

A pilot bootstrap analysis was completed for the selected oral two-compartment base model.

The bootstrap run was successful:

```text
20 bootstrap replicates attempted
20 bootstrap replicates successful
0 bootstrap replicates failed
100% bootstrap success rate

Bootstrap success rate: 100%
Number of parameters flagged for review: 0
Base model suitable for next step: Yes

### Bootstrap Parameter Stability

| Parameter        | Final Estimate | Bootstrap Median | Percent Bias from Final | Stability |
| ---------------- | -------------: | ---------------: | ----------------------: | --------- |
| CL               |          5.217 |            5.154 |                  -1.20% | Stable    |
| KA               |          0.841 |            0.854 |                   1.55% | Stable    |
| Q                |          3.243 |            3.238 |                  -0.15% | Stable    |
| Vc               |         18.851 |           19.379 |                   2.80% | Stable    |
| Vp               |         29.388 |           29.684 |                   1.01% | Stable    |
| omega_eta.cl_var |          0.053 |            0.050 |                  -5.39% | Stable    |
| omega_eta.vc_var |          0.257 |            0.246 |                  -4.38% | Stable    |
| prop.sd          |          0.161 |            0.162 |                   0.52% | Stable    |

### Comparison of Synthetic Truth 

| Parameter | Final Estimate | Bootstrap Median | Simulation Median | Final vs Truth |
| --------- | -------------: | ---------------: | ----------------: | -------------: |
| KA        |          0.841 |            0.854 |             1.000 |        -15.89% |
| CL        |          5.217 |            5.154 |             5.259 |         -0.79% |
| Vc        |         18.851 |           19.379 |            20.899 |         -9.80% |
| Q         |          3.243 |            3.238 |             2.947 |         10.05% |
| Vp        |         29.388 |           29.684 |            31.169 |         -5.71% |

Overall, the model recovered the synthetic data-generating values reasonably well. CL and Vp were close to the simulation truth. 
Vc and Q showed moderate differences from the synthetic median values. 
KA was the most biased parameter, with the final estimate approximately 16% lower than the simulation median.

### Interpretation

The oral two-compartment base model demonstrated acceptable parameter stability in the pilot bootstrap analysis. 
All 20 bootstrap replicates completed successfully, no parameters were flagged for instability, and bootstrap medians were close to the final FOCEi estimates.

The selected base model is therefore considered suitable for the next stage of model validation, including GOF diagnostics and VPC. 
A larger bootstrap analysis with 100–500 replicates should be considered later for the final selected model after covariate modeling is complete.
