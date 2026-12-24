## Model Validation

Shows how well the two COSMO-SAC-Phi solubility engines reproduce **measured scCO2 solubilities**, and how wide the **90% ranges** used across the app are for every predictive method.

**Engines and validation sets**

- **openCOSMO-RS-Phi** — the bundled global validation (`ocrsphi_validation()`). *Vapour-pressure route, external*: compounds whose parameters were fitted to vapour pressure only, so the solubility points are an independent test (4-parameter or Zini model). *Raw-solubility route*: compounds fitted to measured solubility — *held-out points* were withheld from the fit, *training points* were used in it (expect optimistic accuracy).
- **Point categories** (openCOSMO-RS-Phi): *Valid*, *High error* and *Fusion unknown* (no experimental fusion data — the app does not use the engine for such solutes).
- **CSP-2021** — every pure-CO2 solid-solubility measurement in the bundled source data (`solubility_source_data()`) for CSP compounds with experimental fusion data, predicted with `csp_solubility()`. CSP parameters are fitted to vapour pressure, so this is an independent test.

**Display**

- **Parity plot** of predicted vs measured log10 mole fraction, coloured by compound class (from the experimental property database), with the 1:1 line and a factor-of-10 band.
- **Accuracy by compound class** — points, compounds, bias (mean predicted − measured, log10), RMSE, median absolute error and the share of points within a factor of 2 and 10.
- **Filter by compound** to inspect individual solutes.

**Prediction uncertainty of all methods** — the statistics behind the 90% ranges shown in Solute Characterization and the Co-Solvent modules (`pred_uncertainty_table()`): for every property × method the number of validation points, bias, RMSE and the 5% / 95% quantile offsets of the signed residuals (measured − predicted; absolute K for temperatures, MPa^0.5 for Hansen parameters, % for pressures, volumes and enthalpies, log10 for solubility; compound-weighted). **Cross-validated coverage** is the share of compounds whose value falls inside a range rebuilt without them — values well below 90% mean the range is optimistic for new compounds.

**Limitations** — these are empirical error ranges on the validation compounds, not guaranteed prediction intervals: compounds unlike the validation set (outside the applicability domain) can have much larger errors, and solubility residuals are for pure CO2 only.

**Export** — CSV (setup, metrics, every filtered point) and a PDF report with the parity plot.
