# Oral 2CMT Data Checkout

This folder contains the data checkout workflow for the oral two-compartment synthetic PK cohort.

The purpose of this step is to confirm that the generated oral cohort is ready for base PopPK model development.

This workflow does not regenerate the cohort and does not perform model fitting. It verifies the saved simulation outputs, checks required columns, summarizes observations and covariates, and creates quick diagnostic plots of the observed concentration-time data.

## Source Data

The oral synthetic cohort is located at:

```text
Synthetic_Cohort/Upd_Scaled_Syn_Cohort_2_Cmpt_oral/
```

Primary analysis file:

```text
updated_sim_data.csv
```

## Next Step

After this data checkout is complete, proceed to:

```text
Model_Validation/Oral_2CMT/01_Base_Model_Development/
```
