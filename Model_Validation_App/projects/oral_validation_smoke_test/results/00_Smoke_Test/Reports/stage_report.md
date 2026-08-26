# Stage 00 - Connectivity Smoke Test

**Project:** oral_validation_smoke_test
**Scenario:** reference_oral
**Run time:** 2026-08-12 15:10:16 PDT

## Purpose
Confirm that the R Shiny application can read the uploaded dataset, preserve project configuration, write standardized stage outputs, and create a review bundle.

## Connectivity checks
- Dataset rows: 700
- Dataset columns: 26
- Unique subjects: 100
- ID mapping: `ID`
- TIME mapping: `time`
- DV mapping: `DV`
- AMT mapping: `not mapped`
- EVID mapping: `not mapped`

## Stage assessment
**COMPLETE** - This stage only tests application connectivity. It does not fit or validate a PopPK model.

## Next step
After this smoke test passes, replace Stage 00 with the first real validation stage while retaining the same output contract.
