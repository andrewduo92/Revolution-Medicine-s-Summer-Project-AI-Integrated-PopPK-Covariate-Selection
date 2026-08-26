# Model Validation App v0.4

R Shiny prototype for the nlmixr2-first PopPK Model Validation arm.

## What changed in v0.4

### Built-in scenario descriptions are now construction-focused
Each frozen scenario separates:

- Description
- Exact cohort modification
- What remained unchanged from Reference
- Expected output / validation behavior

The scenario cards use the frozen validation definitions rather than generic labels.

Examples include:

- High IIV: CL IIV changes from log-SD 0.20 (~20.2% CV) to 0.944456 (120% CV).
- Linear dependence: `DEPENDENT_GROUP = SMOKING_HISTORY + LIVER_METS`, producing levels 0/1/2.
- Low-frequency categorical: exactly 5/100 Smoking positives and 5/100 Liver Mets positives, with disjoint positive sets.
- Nonlinear XOR: balanced 25/25/25/25 Smoking x Liver cells, 50 XOR-positive subjects, and a 1.30x CL effect when exactly one binary covariate is positive.
- Reduced N50: deterministic N=100 to N=50 stratified subset using seed 20260850 and Smoking/Liver/Sex strata.

### Inspect Dataset now supports clinical-style repeated dosing
Optional column mappings now include:

- STUDYID
- USUBJID
- ID
- TIME
- DAY
- DATETIME
- DV
- AMT
- EVID
- CMT
- MDV
- OCC

The inspection summary now reports:

- studies
- globally unique subjects
- total records
- dose records
- PK observation records
- subjects with repeated dosing
- median doses per dosed subject
- median positive dose interval
- model-time range
- observation sampling times
- dose times and dose amounts
- missing key values
- duplicate study/subject/time/event/compartment rows

A study-level summary tab is also included.

## Dataset library

v0.4 first looks for a local `examples/` library. If none exists, it reuses the validated assets already stored in the sibling application:

```text
Model_Validation_App_v0_2/examples/
```

Therefore the six frozen longitudinal validation datasets do not need to be copied or regenerated just to run v0.4.

## Required R packages

```r
install.packages(c("shiny", "yaml", "DT"))
```

## Run

```r
shiny::runApp(
  "/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_4"
)
```

## Current scientific workflow status

Only Stage 01 is being designed and reviewed in this version:

```text
01 Inspect Dataset        ACTIVE
02 Data Checkout          NEXT
03 Model Setup
04 Base Model
05 IIV / RUV
06 Parameters
07 GOF
08 ETA / Shrinkage
09 VPC
10 Bootstrap
11 SCM
12 Qualification
```

Stage 00 remains available only under **Developer smoke test** for infrastructure checks.

No nlmixr2 fitting is run in v0.4 yet.

## Clinical-like validation datasets

The existing six frozen methodological scenarios remain simple single-dose stress tests. They should not be replaced.

A later validation tier may add clinical-like examples such as:

- repeated once-daily dosing
- sparse steady-state sampling
- multiple dose levels
- dose interruptions/reductions
- pooled multi-study data

These will exercise the same generic inspection/data-checkout pipeline.

## v0.4.1 clinical column-role ingestion

The inspection layer now reads every uploaded CSV header and supports automatic mapping for STUDYID, SITEID, SUBJID, USUBJID, ARMCD, ARM, ID, DAY, NOMTIME, TIME, TAD, DOSESEQ, DATETIME, DV, AMT, EVID, CMT, MDV, OCC, ROUTE, DOSE_LEVEL, and SOURCE. Remaining columns are suggested as continuous or categorical covariates and can be reassigned to Exclude/metadata or left Unassigned. Saved project YAML preserves these mappings and column-role lists.

Built-in scenarios prefer `poppk_dataset_clinical.csv` when present and fall back to the original `poppk_dataset.csv` otherwise.
