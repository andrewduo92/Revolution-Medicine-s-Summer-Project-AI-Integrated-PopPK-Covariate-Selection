# Model Setup v1 Patch

Adds a functional **03 Model Setup** stage to `Model_Validation_App_v0_5`.

## Main features

- Automatically reads the active inspected or checked-out PopPK dataset.
- Model input summary and readiness checks.
- Concentration-vs-time exploration with population, individual, log/linear, and grouping views.
- Subject explorer with subject covariates, PK profile, and longitudinal record table.
- Population covariate distributions.
- Locked validated structure: oral 2-compartment, first-order absorption, linear elimination.
- Editable initial KA, CL, Vc, Q, Vp values with validated defaults.
- IIV and RUV candidate planning for the Classical PopPK stage.
- NONMEM-style Model Setup Summary.
- NONMEM interoperability preview with Copy button.
- Downloads a base-model `.ctl` and matching numeric `nonmem_data.csv`.
- Saves `model_setup.yml`, summaries, readiness checks, and NONMEM interoperability files to the working project.

## Important NONMEM note

The application still uses **nlmixr2 / FOCEI as the validated execution engine**. The NONMEM export is a control-stream/data interoperability template for use in a separate NONMEM installation. Review it before production use.

## Install

Upload the zip to:

`/home/aduong/AI-integrated-PopPK-model/`

Then run:

```bash
cd /home/aduong/AI-integrated-PopPK-model
unzip -o model_setup_v1_patch.zip
bash model_setup_v1_patch/install_model_setup_v1.sh
```

Expected checks:

- `MODEL SETUP v1 PARSE: PASS`
- `MODEL SETUP v1 BACKEND: PASS`
- `INSTALL COMPLETE`
