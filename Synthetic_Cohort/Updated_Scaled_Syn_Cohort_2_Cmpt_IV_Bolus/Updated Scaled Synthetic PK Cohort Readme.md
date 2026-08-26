# Updated Scaled Synthetic PK Cohort

## Overview

This folder contains the newest version of the synthetic pharmacokinetic cohort workflow:

```text
updated_scaled_synthetic_pk_cohort_100.rmd
```

The script generates a simplified synthetic oncology PK dataset for 100 subjects using a two-compartment model. This version removes disease-specific cancer categories and mutation-specific variables, then creates both standard PK summary outputs and machine-learning-ready datasets.

## Purpose

The goal of this updated synthetic cohort is to provide a clean, simplified dataset for PopPK and AI/ML workflow development.

This dataset can be used to:

* Simulate concentration-time profiles
* Summarize subject-level PK parameters
* Generate covariate distribution tables
* Prepare data for XGBoost or neural-network modeling
* Test scaling, normalization, and one-hot encoding workflows

This is synthetic data and should not be interpreted as real clinical trial data.

## Key Updates in This Version

This version removes the following variables from the earlier cohort:

* Cancer type separation
* PDAC and NSCLC labels
* RAS mutation categories
* Brain metastasis
* Stage IV cancer indicator
* Prior treatment count
* Prior platinum therapy
* Bilirubin
* Baseline ctDNA
* ANC
* Platelets

The cohort is now treated as a general oncology population rather than being separated by cancer type.

## Cohort Design

The dataset includes:

```text
100 subjects
7 PK sampling timepoints per subject
700 total concentration-time observations
```

Sampling times:

```text
0.5, 1, 2, 4, 8, 12, and 24 hours
```

Age is simulated between:

```text
45 and 85 years
```

## Covariates Included

The updated cohort includes the following baseline covariates:

| Variable            | Description                           |
| ------------------- | ------------------------------------- |
| `AGE`               | Age in years, restricted to 45–85     |
| `SEX`               | Male or Female                        |
| `WT`                | Body weight                           |
| `CRCL`              | Creatinine clearance                  |
| `ECOG`              | ECOG performance status, coded 0 or 1 |
| `PRIOR_IO`          | Prior immunotherapy, coded 0 or 1     |
| `PRIOR_DOCETAXEL`   | Prior docetaxel, coded 0 or 1         |
| `SMOKING_HISTORY`   | Smoking history, coded 0 or 1         |
| `LIVER_METS`        | Liver metastases, coded 0 or 1        |
| `ALB`               | Albumin                               |
| `ALT`               | Alanine aminotransferase              |
| `AST`               | Aspartate aminotransferase            |
| `HGB`               | Hemoglobin                            |
| `TARGET_LESION_SUM` | Baseline tumor burden proxy           |

## PK Model

The simulation uses a two-compartment model with first-order elimination.

The model includes:

| Parameter | Description                      |
| --------- | -------------------------------- |
| `CL`      | Clearance                        |
| `Vc`      | Central volume                   |
| `Q`       | Inter-compartmental clearance    |
| `Vp`      | Peripheral volume                |
| `cp`      | Predicted concentration          |
| `DV`      | Simulated observed concentration |

The model structure is:

```r
cp = centr / Vc

d/dt(centr) = -CL * cp - Q * cp + Q * peri / Vp
d/dt(peri)  =  Q * cp - Q * peri / Vp
```
## Simulated Population PK Parameters and Covariate Effects

To create a controlled benchmarking dataset for population pharmacokinetic (PopPK) model development, individual PK parameters were generated using predefined covariate–parameter relationships before concentration-time profiles were simulated. These relationships represent the **known synthetic ground truth** against which classical stepwise covariate modeling (SCM) and AI-assisted covariate selection methods are evaluated.

### Typical Population Parameters

The simulation uses the following typical population PK values:

| Parameter | Typical Value | Description                          |
| --------- | ------------: | ------------------------------------ |
| `CL`      |         5 L/h | Clearance                            |
| `Vc`      |          20 L | Central volume of distribution       |
| `Q`       |         3 L/h | Inter-compartmental clearance        |
| `Vp`      |          30 L | Peripheral volume of distribution    |
| `Ka`      |         1 h⁻¹ | First-order absorption rate constant |

These values were selected to generate realistic two-compartment oral PK profiles suitable for workflow development. They are not intended to represent clinical estimates for daraxonrasib or any other specific therapeutic agent.

### Simulated Covariate Relationships

Known covariate effects were incorporated into the simulated PK parameters to introduce biologically plausible inter-individual variability.

#### Clearance (CL)

Clearance was simulated as a function of:

* Body weight (WT)
* Creatinine clearance (CRCL)
* Albumin (ALB)
* Age (AGE)
* Sex
* ECOG performance status

The simulated equation was:

```text
CL = 5
     × (WT / 70)^0.75
     × (CRCL / 90)^0.50
     × (ALB / 3.8)^0.20
     × (AGE / 65)^(-0.10)
     × Sex Effect
     × ECOG Effect
```

where:

* Male subjects receive a 5% increase in clearance.
* Subjects with ECOG performance status = 1 receive a 5% decrease in clearance.

#### Central Volume (Vc)

Central volume was simulated as:

```text
Vc = 20
     × (WT / 70)^1.0
     × Sex Effect
```

where male subjects receive an 8% increase in central volume.

#### Inter-compartmental Clearance (Q)

Inter-compartmental clearance was simulated as a constant:

```text
Q = 3 L/h
```

No covariate effects were applied to Q.

#### Peripheral Volume (Vp)

Peripheral volume was simulated as:

```text
Vp = 30
     × (WT / 70)^0.5
```

Body weight was the only simulated covariate influencing Vp.

### Purpose of the Simulated Relationships

These covariate effects were intentionally specified before model fitting so that the true parameter–covariate relationships are known. This provides a controlled framework for evaluating:

* Classical stepwise covariate modeling (SCM)
* XGBoost-based covariate ranking
* SHAP-based model interpretation
* Stochastic Gate Neural Network (SGNN) feature selection
* AI-assisted PopPK covariate selection

Because the underlying simulation model is known, each modeling approach can be assessed according to its ability to recover the true covariate–parameter relationships while maintaining predictive performance and model interpretability.


## Derived PK Summaries

The script creates subject-level PK summaries including:

| Variable  | Description                                        |
| --------- | -------------------------------------------------- |
| `Cmax`    | Maximum observed concentration                     |
| `Tmax`    | Time of maximum observed concentration             |
| `AUClast` | AUC through the last observed timepoint            |
| `CL`      | Individual simulated clearance                     |
| `Vc`      | Individual simulated central volume                |
| `Q`       | Individual simulated inter-compartmental clearance |
| `Vp`      | Individual simulated peripheral volume             |

`AUClast` is calculated through the final observed sampling time of 24 hours. It is not AUC to infinity.

## Machine-Learning-Ready Datasets

This version adds two ML-ready outputs.

### Raw ML Dataset

```text
updated_pk_ml_dataset_raw.csv
```

This file keeps one row per subject and includes raw covariates plus PK summary outcomes.

### Scaled and Encoded ML Dataset

```text
updated_pk_ml_dataset_scaled_encoded.csv
```

This file is prepared for machine-learning workflows. It includes:

* One row per subject
* Scaled numeric covariates
* One-hot encoded sex columns
* Binary covariates kept as 0/1
* PK outcomes retained for model training

Numeric predictors are scaled using z-score scaling:

```text
scaled value = (value - mean) / standard deviation
```

This helps place variables such as age, weight, creatinine clearance, liver enzymes, hemoglobin, and tumor burden on comparable scales.

`SEX` is one-hot encoded into 0/1 columns:

```text
SEX_Male
SEX_Female
```

For example:

| SEX    | SEX_Male | SEX_Female |
| ------ | -------: | ---------: |
| Male   |        1 |          0 |
| Female |        0 |          1 |

## Output Files

Running the R Markdown script generates the following CSV outputs:

| File                                             | Description                                              |
| ------------------------------------------------ | -------------------------------------------------------- |
| `updated_sim_data.csv`                           | Full simulated concentration-time dataset                |
| `updated_pk_subject_summary.csv`                 | Subject-level PK summary table                           |
| `updated_pk_average_summary.csv`                 | Average PK summary statistics                            |
| `updated_categorical_covariate_distribution.csv` | Distribution table for categorical and binary covariates |
| `updated_pk_ml_dataset_raw.csv`                  | Raw subject-level ML dataset                             |
| `updated_pk_ml_dataset_scaled_encoded.csv`       | Scaled and one-hot encoded ML dataset                    |

## Recommended Use

For PopPK visualization and summary tables, use:

```text
updated_sim_data.csv
updated_pk_subject_summary.csv
updated_pk_average_summary.csv
```

For XGBoost or neural-network modeling, use:

```text
updated_pk_ml_dataset_scaled_encoded.csv
```

Recommended ML targets include:

```text
CL
Vc
Q
Vp
Cmax
AUClast
```

`Tmax` is included but may be less informative because the sampling times are fixed and limited.

## Notes

This dataset is synthetic and intended for workflow development only. It does not contain real patient-level data. The simplified cohort is designed to support reproducible testing of PopPK simulation, covariate preprocessing, and AI/ML modeling workflows.
