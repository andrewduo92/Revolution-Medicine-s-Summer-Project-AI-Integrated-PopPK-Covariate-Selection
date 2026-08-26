# Model Validation App v0.2

This revision preserves the Stage 00 smoke test and adds:

- Upload Dataset tab
- Built-In Validation Examples tab with the six frozen scenario definitions
- Cohort Builder tab (configuration only; generator not yet wired)
- compact scrollable DT dataset preview
- side-by-side column mapping
- dataset inspection summary beneath the preview
- dataset-source metadata in project.yml

Install required packages if needed:

```r
install.packages(c("shiny", "yaml", "DT"))
```

Run with:

```r
shiny::runApp("/home/aduong/AI-integrated-PopPK-model/Model_Validation_App")
```

Built-in example CSVs are expected later at:

```text
examples/validation_cohorts/<scenario_id>/dataset.csv
```
