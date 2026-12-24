## Fit Solubility Data

Fit the standard **density-based solubility correlations** to your own scCO2 solubility measurements, compare them, predict new conditions and calibrate a predictive engine.

**Data**

- **Paste / Upload** — columns *T*, *P* (bar, or the pressure unit chosen in Settings), solubility and, optionally, the co-solvent mole fraction *x*cs (0–1). Tab-, semicolon-, comma- or space-separated; a header row is detected automatically. Choose the temperature unit (°C or K; °F when chosen in Settings) and the solubility unit: **mole fraction**, **g solute / kg CO2** or **g / L** (the last two need the solute molar mass and are converted to mole fraction with the Span–Wagner CO2 density).
- **From Source Data** — load a compound from the bundled experimental database (one source or all sources). The **Fit correlations** button in the *Solubility Source Data* tab does the same for the compound shown there.

**Correlations** (all fitted on ln *y*, *y* = solute mole fraction, ρ = CO2 density in g/L)

- Chrastil (1982), del Valle–Aguilera (1988), Adachi–Lu (1983), Méndez-Santiago–Teja (1999), Bartle et al. (1991), Kumar–Johnston (1988).
- With co-solvent data the Méndez-Santiago–Teja model gains a *D x*cs term, and **Chrastil + co-solvent** (González et al. 2001) becomes available when every point has *x*cs > 0.

**Results**

- **Model Ranking** — AARD (%), R² of ln *y*, AIC and ΔAIC (lower AIC = better balance of accuracy and number of parameters; the best model is highlighted). Notes list terms that the data cannot resolve (e.g. *A/T* with a single isotherm), which are fixed at zero.
- **Coefficients** — fitted values with standard errors for the selected model, its equation, fitted range and reference.
- **Plots** — measured points and correlated isotherms; parity plot of all models (log–log).
- **Predict Solubility** — *y* (mol/mol) and g/kg CO2 at a new *T*, *P* (and *x*cs). A red badge warns when the point lies outside the fitted *T*, *P*, ρ or *x*cs range (extrapolation).

**Calibrate a Predictive Engine**

Anchors CSP, openCOSMO-RS-Phi or the Makarov ML model to one or more of your measured rows (pure CO2 only). One anchor applies a constant log-shift; three or more fit a ln-linear correction. The AARD **before** and **after** calibration is evaluated on the *other* rows, so it shows how much the anchor improves predictions at new conditions.

**Export** — CSV (ranking, all coefficients, fitted data, prediction, calibration) and a PDF report.
