# Classical PopPK v1 patch

This patch integrates the first two dynamic Classical PopPK stages into Model_Validation_App_v0_5 while preserving the validated standalone Oral_2CMT backbone.

## Stage 01 Base Model

- reads the active inspected/checked-out cohort
- reads the latest saved Model Setup for the working project
- uses the validated Oral 2CMT nlmixr2 model generator
- fits the selected FOCEI IIV x RUV candidate grid
- selects the lowest-BIC valid candidate
- saves the project-specific fit grid and provisional selected fit

## Stage 02 IIV / RUV / FOCEI

- does not refit
- summarizes Stage 01 candidates
- selects the lowest-BIC valid FOCEI candidate
- writes IIV and RUV comparison tables
- copies the selected fit downstream

Project outputs are stored under:

projects/<project>/classical_poppk/

The historical Model_Validation/Oral_2CMT backbone remains read-only provenance.
