# AI-integrated-PopPK-model
## Objective 1: 
- To develop a robust two-compartment PopPK model enhanced by AI-based methods to improve prediction accuracy and covariate identification.
## Objective 2:
- Quantify inter-individual variability (IIV) and residual unexplained variability (RUV).
- Identify nonlinear and high-order covariate–parameter relationships using AI.
- Compare model performance between traditional PopPK and AI-augmented PopPK approaches.
= Assess predictive performance using internal and external validation metrics.
# Synthetic Cohort for AI-Integrated PopPK Modeling

## Overview

This repository contains code and outputs for creating a synthetic oncology pharmacokinetic cohort to support development of an AI-integrated population pharmacokinetic workflow.

The synthetic cohort was designed to mimic key features of a daraxonrasib-like oncology population, including baseline demographics, disease characteristics, RAS mutation status, laboratory covariates, tumor burden markers, and simulated concentration-time profiles.

The dataset is intended for exploratory modeling, visualization, and machine learning development before access to real clinical PK data. It provides a controlled environment for testing data-cleaning workflows, two-compartment PK simulation, covariate summarization, PK parameter extraction, and future AI/ML modeling.

---

## Why Create a Synthetic Cohort?

A synthetic cohort is useful when real clinical PK data are not yet available, restricted, incomplete, or not appropriate for early workflow development.

In this project, the synthetic cohort allows us to:

1. Build and debug a reproducible R/R Markdown pipeline.
2. Simulate concentration-time profiles using a mechanistic two-compartment PK model.
3. Generate baseline covariates relevant to oncology PopPK modeling.
4. Create subject-level PK summaries such as Cmax, Tmax, AUClast, CL, Vc, Q, and Vp.
5. Prepare structured data for future AI/ML workflows, including XGBoost and feature-importance analysis.
6. Practice visualization and reporting before applying the workflow to real clinical data.

The synthetic cohort is not intended to represent actual patient-level data. Instead, it is a fit-for-purpose artificial dataset that reflects clinically plausible ranges and distributions based on publicly available aggregate-level Revolution Medicines materials.

---

## Project Context

This work supports an AI-integrated PopPK modeling workflow using a two-compartment structural model.

The broader modeling goal is to combine mechanistic pharmacokinetic modeling with AI/ML methods that may help with:

* Covariate selection
* Nonlinear relationship discovery
* Parameter prediction
* Feature importance ranking
* Model comparison between traditional PopPK and AI-assisted PopPK approaches

The workflow was developed in R using:

* `rxode2`
* `nlmixr2`
* `tidyverse`
* `ggplot2`
* `knitr`
* `torch` for future AI/ML development

---

## Modeling Framework

The PK simulation uses a two-compartment model with first-order elimination.

The model includes:

| Component | Description                                          |
| --------- | ---------------------------------------------------- |
| `centr`   | Amount in central compartment                        |
| `peri`    | Amount in peripheral compartment                     |
| `CL`      | Clearance                                            |
| `Vc`      | Central volume                                       |
| `Q`       | Inter-compartmental clearance                        |
| `Vp`      | Peripheral volume                                    |
| `cp`      | Model-predicted concentration                        |
| `DV`      | Observed/simulated concentration with residual noise |

The model structure is:

```r
cp = centr / Vc

d/dt(centr) = -CL * cp - Q * cp + Q * peri / Vp
d/dt(peri)  =  Q * cp - Q * peri / Vp
```

Each subject receives a single dose and is sampled at:

```r
0.5, 1, 2, 4, 8, 12, and 24 hours
```

For 100 subjects, this produces:

```r
100 subjects x 7 timepoints = 700 concentration-time observations
```

---

## Source Documents Used to Define Covariate Ranges

The synthetic cohort was informed by three publicly available Revolution Medicines documents:

1. **Daraxonrasib/RMC-6236 PDAC ASCO-GI poster**

   * Used to guide PDAC baseline ranges and proportions.
   * Informed age range, sex distribution, ECOG performance status, prior therapy count, liver metastasis rate, stage IV diagnosis rate, and KRAS/RAS mutation categories.

2. **Daraxonrasib/RMC-6236 NSCLC AACR ctDNA poster**

   * Used to guide NSCLC baseline characteristics.
   * Informed NSCLC age range, sex distribution, ECOG performance status, prior therapy history, prior immunotherapy/platinum exposure, docetaxel exposure, smoking history, brain metastases, and stage IV diagnosis rate.

3. **RASolve 301 Phase 3 NSCLC trial-in-progress poster**

   * Used to align the synthetic cohort with a clinically relevant trial population.
   * Informed inclusion-style covariates such as age, ECOG PS 0–1, adequate organ function, advanced/metastatic disease, prior therapy, and eligible RAS mutations at KRAS/NRAS/HRAS codons 12, 13, or 61.

These documents were used only to guide plausible aggregate-level synthetic distributions. No patient-level clinical trial data were used.

---

## Covariates Included

The synthetic cohort includes both continuous and categorical baseline covariates.

### Continuous Covariates

| Covariate           | Description                          | Rationale                                                           |
| ------------------- | ------------------------------------ | ------------------------------------------------------------------- |
| `AGE`               | Age in years                         | Baseline demographic variable reported in public clinical materials |
| `WT`                | Body weight                          | Standard PopPK body-size covariate affecting CL and Vc              |
| `CRCL`              | Creatinine clearance                 | Renal function marker commonly evaluated in PopPK models            |
| `PRIOR_TX`          | Number of prior anticancer therapies | Reflects treatment history and disease burden                       |
| `ALB`               | Albumin                              | Hepatic/nutritional marker that may relate to exposure              |
| `ALT`               | Alanine aminotransferase             | Liver function marker                                               |
| `AST`               | Aspartate aminotransferase           | Liver function marker                                               |
| `BILI`              | Bilirubin                            | Hepatic function marker                                             |
| `HGB`               | Hemoglobin                           | Baseline hematology marker                                          |
| `ANC`               | Absolute neutrophil count            | Baseline hematology marker                                          |
| `PLT`               | Platelet count                       | Baseline hematology marker                                          |
| `BASELINE_CT_DNA`   | Baseline circulating tumor DNA proxy | Tumor burden / pharmacodynamic marker                               |
| `TARGET_LESION_SUM` | Baseline target lesion sum           | RECIST-style tumor burden proxy                                     |

### Categorical and Binary Covariates

| Covariate         | Description                              | Values                                                                           |
| ----------------- | ---------------------------------------- | -------------------------------------------------------------------------------- |
| `CANCER_TYPE`     | Disease type                             | PDAC, NSCLC                                                                      |
| `SEX`             | Sex                                      | Male, Female                                                                     |
| `ECOG`            | ECOG performance status                  | 0, 1                                                                             |
| `PRIOR_IO`        | Prior immunotherapy                      | 0, 1                                                                             |
| `PRIOR_PLATINUM`  | Prior platinum chemotherapy              | 0, 1                                                                             |
| `PRIOR_DOCETAXEL` | Prior docetaxel                          | 0, 1                                                                             |
| `SMOKING_HISTORY` | Current or prior smoking history         | 0, 1, NA for non-NSCLC                                                           |
| `LIVER_METS`      | Liver metastases at baseline             | 0, 1                                                                             |
| `BRAIN_METS`      | Brain metastases at baseline             | 0, 1                                                                             |
| `STAGE_IV_DX`     | Stage IV/metastatic disease at diagnosis | 0, 1                                                                             |
| `RAS_MUT`         | RAS mutation group                       | KRAS_G12D, KRAS_G12V, KRAS_G12C, KRAS_G12A, KRAS_G12S, KRAS_G12_OTHER, RAS_OTHER |

---

## Rationale for Covariate Ranges

Covariate ranges were selected to be clinically plausible and consistent with publicly available daraxonrasib/RMC-6236 materials.

For the PDAC population, the synthetic cohort uses:

* Median age around the mid-60s
* Majority ECOG PS 1 population
* Frequent liver metastases
* Metastatic disease at diagnosis in approximately half of subjects
* Common KRAS mutation categories such as KRAS G12D and KRAS G12V

For the NSCLC population, the synthetic cohort uses:

* Slightly older age distribution
* Lower male proportion compared with the PDAC group
* High prior immunotherapy exposure
* High prior platinum chemotherapy exposure
* Smoking history
* Brain metastasis status
* RAS mutation categories relevant to NSCLC

Laboratory covariates such as albumin, bilirubin, ALT, AST, hemoglobin, ANC, and platelets were included because oncology clinical trials generally require adequate organ function, and these markers are commonly assessed in PopPK covariate screening.

---

## PK Parameter Simulation

The model uses covariate effects on clearance and volume to create realistic inter-individual variability.

Clearance is influenced by:

* Body weight
* Creatinine clearance
* Albumin
* Bilirubin
* Sex
* ECOG status

Central volume is influenced by:

* Body weight
* Sex

Inter-individual variability is added using log-normal random effects on:

* `CL`
* `Vc`
* `Q`
* `Vp`

Residual variability is added to the predicted concentration to generate `DV`, the observed/simulated concentration.

---

## Key Derived PK Variables

| Variable  | Description                                                                 |
| --------- | --------------------------------------------------------------------------- |
| `Cmax`    | Maximum observed concentration                                              |
| `Tmax`    | Time of maximum observed concentration                                      |
| `AUClast` | Area under the concentration-time curve through the last observed timepoint |
| `CL`      | Individual clearance                                                        |
| `Vc`      | Individual central volume                                                   |
| `Q`       | Individual inter-compartmental clearance                                    |
| `Vp`      | Individual peripheral volume                                                |

Because the simulated sampling schedule ends at 24 hours, `AUClast` represents AUC through the last observed timepoint rather than total AUC to infinity.

---

## Outputs

The workflow generates several analysis-ready outputs.

| File                                     | Description                                              |
| ---------------------------------------- | -------------------------------------------------------- |
| `sim_data_updated_covariates.csv`        | Full concentration-time dataset with baseline covariates |
| `categorical_covariate_distribution.csv` | Summary table for categorical and binary covariates      |
| `pk_subject_summary.csv`                 | Subject-level PK summaries                               |
| `pk_average_summary.csv`                 | Average PK summary statistics                            |

---

## Intended Use

This synthetic cohort is intended to support:

* R/R Markdown workflow development
* Exploratory PopPK simulation
* Covariate visualization
* PK summary generation
* AI/ML model preparation
* Feature engineering for XGBoost or neural-network models
* Comparison of traditional PopPK and AI-assisted approaches

---

## Repository Structure

Example repository organization:

```text
Synthetic_Cohort/
├── README.md
├── scripts/
│   └── synthetic_cohort_simulation.Rmd
├── data/
│   ├── sim_data_updated_covariates.csv
│   ├── categorical_covariate_distribution.csv
│   ├── pk_subject_summary.csv
│   └── pk_average_summary.csv
├── figures/
│   ├── numerical_covariate_distributions.png
│   ├── concentration_time_profiles.png
│   └── dv_distribution.png
└── outputs/
    └── synthetic_cohort_report.html
```

---

## Important Limitations

This dataset is synthetic and should not be interpreted as real clinical trial data.

The covariate distributions were selected to be plausible and informed by public aggregate-level RevMed materials, but they do not reproduce actual patient-level data. Any model performance results generated using this dataset should be considered methodological, exploratory, or educational rather than clinically conclusive.

The PK model is simplified and intended for workflow development. Future work may incorporate more complex absorption, dose history, formulation effects, time-varying covariates, food effects, and exposure-response endpoints.

---

## Summary

The synthetic cohort provides a reproducible foundation for developing an AI-integrated PopPK workflow. It combines a mechanistic two-compartment PK model with clinically relevant oncology covariates informed by publicly available daraxonrasib/RMC-6236 materials.

This allows early testing of PopPK, visualization, summary, and ML workflows before real clinical data are available.
