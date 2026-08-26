# Oral 2CMT Final Bootstrap

This R Markdown file performs a larger final bootstrap parameter uncertainty assessment for the qualified oral 2CMT PopPK model.

Recommended starting run:

```bash
cd ~/AI-integrated-PopPK-model/Model_Validation/Oral_2CMT/07_Final_Model_Qualification
Rscript -e "rmarkdown::render('Oral_2CMT_Final_Bootstrap.Rmd', params=list(n_boot=100, seed=20260701))"
```

For a larger final run, use 250 or 500 replicates:

```bash
Rscript -e "rmarkdown::render('Oral_2CMT_Final_Bootstrap.Rmd', params=list(n_boot=250, seed=20260701))"
```

Main outputs are written to `Results/Tables/` and `Results/Figures/`.

Large per-replicate fit objects are saved to `Results/Bootstrap/Fits/`. Do not commit those fit objects unless you intentionally want to archive them.
