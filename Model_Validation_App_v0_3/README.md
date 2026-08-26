# Model Validation App v0.3 — UI Review Build

Purpose: visually review the updated R Shiny Model Validation workflow before connecting nlmixr2 fitting.

## What changed

- Six frozen validation scenarios are presented as shared PopPK/AI validation scenarios.
- Built-in Model Validation examples load the longitudinal `poppk_dataset.csv` files.
- v0.3 automatically reuses the `examples/` library in sibling `Model_Validation_App_v0_2` if present.
- Compact scrollable dataset preview uses only part of the page.
- Column mapping supports ID, TIME, DV, AMT, EVID, CMT, and MDV.
- Dataset inspection summary sits directly underneath the preview.
- Missing DV is assessed only on observation records when EVID is mapped; dose-record DV is expected to be missing.
- Stage 00 is retained under Developer smoke test and removed from the scientific workflow bar.
- Custom Cohort UI is retained but generation is intentionally not connected yet.

## Run

```r
if (!requireNamespace("DT", quietly = TRUE)) install.packages("DT")
if (!requireNamespace("yaml", quietly = TRUE)) install.packages("yaml")
if (!requireNamespace("shiny", quietly = TRUE)) install.packages("shiny")

shiny::runApp(
  "/home/aduong/AI-integrated-PopPK-model/Model_Validation_App_v0_3"
)
```

If `Model_Validation_App_v0_2/examples/poppk_validation_scenarios/` exists beside v0.3, no dataset copying is required.
