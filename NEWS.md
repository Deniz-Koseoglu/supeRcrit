# supeRcrit (development version)

## Results that change (corrections)

* `bicmod()` (BIC module), checked against the full text of Sovová (2005), J. Supercrit. Fluids 33:35, Eqs. 55-59, and the tabulated curves of Martínez & Martínez (2008):
  * Simplified model: Eq. 56 is now fitted only to the points after the CER (n to m), as in the paper; it was fitted to all points. At least 3 points after the CER are needed (4 when cu is estimated). With fewer, `bicmod()` now stops with an explanatory error.
  * Complete model: r and the mass-transfer parameter are fitted with the whole piecewise Eq. 58 (CER/FER/DC). Before, only the falling-rate (DC) expression was fitted, as in the code `bicmod()` was ported from. Eqs. 58-59 are evaluated in overflow-free forms.
  * The complete model's mass-transfer parameter is ks·a0 (Sovová 1994), not ks·as. It is now reported as `ksa0`, with `ksas_equiv` = ksa0·(1 − r) for comparison with the simplified model. `predict_bic()` still accepts results saved with the old name.
  * Characteristic-times model: t' is tied to G and θf in the FER fit (Sovová 2012, Eq. 16), instead of being fixed at the observed t[n]. The fit uses several starting points.
  * `aggreg = "mean"` averages only candidate fits within max(2 × AARD_min, AARD_min + 1 %); degenerate robust fits could dominate the mean before (e.g. simplified AARD 1688 % on the Dimic example).
  * The fitting formulas no longer need supeRcrit attached, and a user-supplied `pars["ys"]` no longer fails in the complete model.
  * Example (sfex$rizza1): complete-model r 0.431 → 0.484, AARD 1.05 → 0.58 %; characteristic-times G 0.518 → 0.559. Units in `show_pars("bic")` corrected (kf, ks in m/s; kf·a0, ks·as in 1/s; Nm in kg). The default fit is about 40 % slower.
* `kin_global_fit()`: fitting a single global parameter (e.g. one shared K_D with S0 fixed) no longer fails; seeded fits with several parameters are unchanged.
* `calcom()` (SWE): the CO2 recovery-pressure check is applied only when a CO2 co-solvent is used; SWE below 60 bar without a co-solvent failed before.
* `swex$jamaludin1`: C0 78.3 → 85 µg/g, the C0 that Jamaludin et al. (2021) normalised by (the 30-min maximum at 140 °C; 84.5-86.2 µg/g from all nine runs of their Fig. 5b). The stored curve itself matches their Table 1.
* `swex` example data corrected against the sources: `$abidin` is agarwood oil from *Aquilaria malaccensis* wood in batch reactors (Abidin et al. 2024), not cherry seed oil, with C0 16.35 → 16.88 % v/w and t = 0 yields 0; Duba runs at 10 MPa (`ext_pars["P"]` = 100); `$jamaludin2` columns renamed `Yield_<T>C` like the other sets; citations and process descriptions completed. The `ktsmod()` example uses 100 bar.
* `com_gsa()`: an odd `levels` value no longer stops a Sobol run (only Morris needs even levels).
* App, Two-Site Desorption: a flow-measurement pressure or temperature typed in non-default display units (psi, MPa, °F, K) was read as bar / °C.
* App, SWE Temperature Window: the duba1/duba2 curve examples now fit with f = 0.24 and kd = 0 fixed, as in the source; the free fit was degenerate.

## New functions

* SWE severity: `swe_severity()`, `swe_severity_profile()`, `swe_temperature_profile()` and `swe_isoseverity()` compute the Overend–Chornet severity factor log R0 for isothermal holds, linear or first-order ramps and logged temperature profiles, the combined severity CS = log R0 − pH, the equivalent isothermal time and iso-severity lines. Validated against published log R0 values (e.g. Alonso-Riaño et al. 2023: 3.83, 3.43).
* Solubility in hot water: `swe_water_solubility()` and `swe_fit_water_solubility()` (Miller et al. 1998 form for crystalline solids, C = 15; Srinivas et al. 2010 form for phenolics, C = 11 with a documented spread of about 3-fold), with `solute_state = "liquid"` for liquid solutes (C = 0; the solid form over-predicts them up to 100-fold) and units of mole fraction, g/kg water or g/L. Measured data for fitting C are bundled in `extdata/examples/swe_water_solubility_measured.csv` (Srinivas et al. 2010; Karásek et al. 2006).
* Partition-regime kinetic models in the kinetics library (`kin_fit()`, `kin_compare()`, `kin_global_fit()`, `kin_uncertainty()`, `kin_predict()`, `kin_pt_model()`):
  * `"sovova_plug"` and `"sovova_mix"`: broken/intact-cell partition model after Sovová (2005) (partition coefficient K, optional solubility limit `y_sat`, solvent hold-up `gamma`), plug flow or ideal mixing, with first-order intact-cell release. The documentation states the bases of K and the relation to `bicmod()`, which covers only the solubility-limited case.
  * `"kubatova"`: the K_D elution model of Kubátová et al. (2002), by default in its published stepwise form with the data points as fraction boundaries; with S0 fixed at the measured content (`fixed = c(S0 = ...)`) it reproduces published K_D values (Kim & Lim 2020: 62.6 vs 62.2). The continuous form is an option.
* `kin_regime()`: two-flow-rate regime test (do curves at different flows superimpose on S/F or on time?), with a dead-volume correction. Bundled partition-controlled example: `extdata/examples/kin_regime_jamaludin2021_scopoletin.csv` (regenerated from the published fit parameters of Jamaludin et al. 2021).
* Bed hydraulics: `sfe_bed_hydraulics()` for CO2, CO2 + ethanol or water: velocity, Reynolds number, residence time, Ergun pressure drop, outlet density with the hydrostatic head, and the bed-lift (upflow) or compaction (downflow) check, with solid density and open/closed pores for the buoyant bed weight. Validated against Prado et al. (2011, 2012). `h2o_viscosity()`: IAPWS 2008 viscosity of water (matches the release's verification table).
* Global sensitivity: `com_gsa()` (Morris μ*/σ screening with an even number of levels; Sobol first-order and total indices with bootstrap intervals) on the specific cost, monthly profit or NPV. Verified against the analytic Ishigami and g-function indices.
* SWE energy: `swe_energy()` (water heating with IAPWS-95 enthalpies and feed–effluent heat recovery, extract cooling, reverse osmosis, single/multiple-effect, TVR or MVR evaporation, spray or freeze drying, heat-pump COP from a Carnot fraction, CO2e) and `swe_energy_to_cut()` (→ `calcom()` utility inputs). Checked against the SWE plant of Todd & Baroutian (2017).

## Changes

* `sfe_scaleup()`: new arguments `sphericity`, `direction` and `solid_density` (in `lab`/`target`); the summary gains `dP_bar`, `dPdL_bar_m`, `drho_pct`, `lift_ratio`, `flow_lift_kg_h` and `porosity_total`, with hydraulic warnings. Existing columns are unchanged. New example: the Prado et al. (2012) grape-seed scale-up (the S/F criterion gives the published 7.70 kg/h).
* `?bicmod` states that all its modes are plug-flow, solubility-type models and points to the partition models of `kin_fit()`.

## App

* SWE Temperature Window:
  * KPIs show log R0 / CS of the optimum; the T–t plot shows iso-severity lines.
  * New Severity tab (ramps or a reactor log) with a Load Example (Alonso-Riaño et al. 2023 laboratory profile).
  * New "Solubility vs Temperature" tab with plot, table, Fit C, CSV/PDF export, solute state and g/kg units; the examples load measured points (anthracene, gallic and protocatechuic acid, catechin).
  * The curve examples show the published parameters next to the fit.
* Model Library:
  * Partition models in Compare, Global Fit and P/T, with "S0 known" and fraction-boundary inputs; the `kim120` example validates the K_D model; subcritical-water examples fill per-curve water mass flows and masses.
  * New Regime Test tab (verdict and scale-up advice, plots, statistics, CSV), with two examples: Barrera Vázquez et al. (2015, mixed) and Jamaludin et al. (2021, partition).
* Scale-up: sphericity, flow direction and solid density inputs; pressure drop, gradient, density drop and drag/bed-weight ratio in the summary; new Prado et al. (2012) example.
* Auxiliary Tools → Bed Hydraulics calculator: table, warnings, pressure drop vs flow plot with the lift limit, CSV/PDF export; examples Prado et al. (2011) clove pilot run (default) and the del Valle et al. (2019) industrial upflow bed.
* Residence time is shown in Two-Site, BIC and both Cost Analysis energy panels. The Two-Site example now loads every Duba (2015) input: 100 bar, 100 °C, 2 g, 2 mL/min, C0 77, F = 0.24 fixed, the 100 °C curve and the 100 mL bed.
* Bed Hydraulics: new "Particle pores" option (open / closed); the del Valle example uses closed pores (its particle density is an effective, solvent-filled value). The particle-density inputs are labelled "Particle (envelope) density" here and in Scale-up.
* Model Library: fraction boundaries accept decimal commas ("2,5 5 7,5"); the Regime Test examples fill "S0 known" with the published content (24 mg/g; 533.4 µg/g).
* Broken-and-Intact Cells: ks·a0 and ks·as,eq in the complete-model table, corrected units, small values in scientific notation (they printed as 0 in the PDF).
* Cost Analysis:
  * New "Global sensitivity (Morris / Sobol)" panel in Sensitivity & Risk (plot, table, CSV, PDF report).
  * With process type SWE, the Energy & CO2 tab shows the SWE heating + water-removal model ("Use as utility power inputs").
  * New "Load SWE example": the Todd & Baroutian (2017) grape-marc plant; Calculate gives their NZ$89.60/kg.
  * Switching to SWE above 220 bar sets the SWE default pressure instead of failing at Calculate.
  * The Y-axis range sliders stay within a new result's range.

# supeRcrit 0.95.0

## Results that change (corrections)

* `calcom()`, Turton mode (`use_coefs = TRUE`): the capital term is now `0.304 × CAPEX / 12` per month, as in Turton et al. (1998), where FCI is the fixed capital investment. Previously 0.304 was applied to the monthly maintenance + other + depreciation costs. In this mode the separate `depr`, `maint` and `other` inputs are no longer added (they are part of the 0.304 coefficient).
* `calcom()`: the payback period now uses cash profit (net profit plus the depreciation already contained in COM). It was previously overstated because the capital was counted twice.
* `doe_tm()`: 4-level Taguchi designs with 4 factors used a bundled table whose 4th column was not orthogonal; a valid L16 array is now used. Taguchi designs for 2 levels with 4-5 factors (L8) and 3 levels with 5 factors (L27) are now available instead of failing.
* `doe_frfd()`: the confounding pattern of 2^(5-2) designs now includes the generalized interaction of the two generators (e.g. BC = DE), and generators that alias main effects with each other are refused.
* `doe_analyze()`: `canon_thres` is now applied (it was ignored); unreplicated designs are now trimmed by the p-value cutoff / stepwise AIC (trimming was silently skipped when no lack-of-fit test was possible); the Pareto chart's ME/SME lines are reproducible.
* `bicmod()`: the reported AARD / RMSE / R² of the characteristic-times and complete models are now the ordinary whole-curve statistics (they were ad-hoc combinations of the periods' errors).
* `ktsmod()`: the two sites are always labelled fast (k1) and slow (k2) when F is fitted.
* `predict_doe()`: models fitted on uncoded factors are now predicted correctly.
* GC-EOS column solvers: the GCA-EOS association term is now included (it was silently dropped, so FFA/water/alcohol columns ran without hydrogen bonding); external reflux in the three-phase and energy-balance columns is now solvent-free, as in the Naphtali-Sandholm solver; the reflux continuation uses the given solvent flow.
* Process Simulation app: the squalene example was a C35 molecule; it is now squalene (Vázquez et al. 2007 groups and d_c, high-MW parameter set).
* `bicmod()`, complete model: kf is now fitted by minimising the constant-rate error on a fixed grid (a root search on the always-positive AARD returned the start value); when the data cannot determine kf a warning says so. Results no longer depend on the start value.
* `bicmod()`, simplified model: the C2 search range follows the data's q range (it was tied to the ksas start value and could exclude the optimum, e.g. Dimić et al. 2021 run 16: AARD 26 % → 1.8 %).
* `ktsmod()`: only bound-respecting optimisers are used (two ignored the [0, 1] limits and could return F > 1 or k < 0), results are reproducible, and the best fit is chosen by the fitted objective.
* `doe_desir()`: nlopt runs on designs with whole-number factor columns returned NA (bounds rejected); fixed.
* `data(swex)`: `jamaludin1` C0 corrected to 78.3 µg/g (Jamaludin et al. 2021, Section 3.3); it stored the raw-sample content 23.4.

## New functions

* Scale-up and transport: `sfe_scaleup()`, `co2_viscosity()`, `etoh_viscosity()`, `sfe_fluid_props()`, `diffusivity_sc()`, `mt_correlation()`.
* Economics: `com_cashflow()`, `com_sensitivity()`, `com_montecarlo()`, `capex_estimate()`, `cepci_values()`, `vessel_schedule()`.
* Energy: `co2_props()`, `sfe_energy()`, `sfe_emission_factors()`, `sfe_energy_to_cut()`.
* Kinetics: `kin_models()`, `kin_fit()`, `kin_predict()`, `kin_compare()`, `kin_global_fit()`, `kin_uncertainty()`, `kin_pt_model()`.
* Subcritical water: `water_props()`, `water_props_plot()`, `tws_deg_eq()`, `swe_fit_deg()`, `swe_arrhenius()`, `swe_window()`, `biorefinery_com()`.
* Solubility correlations: `solub_corr_fit()`, `solub_corr_compare()`, `solub_corr_predict()`, `solub_calibrate()`, `solub_corr_models()`.
* GC-EOS: `gceos_separator_train()`, `gceos_separator_scan()`.
* Uncertainty: `pred_interval()`, `pred_uncertainty_table()`, `pred_residuals()` — empirical 90 % ranges for the property and solubility predictions.
* Desirability with cost: `doe_cost_objective()`; `doe_desir(cost = )`. Categorical factors: `doe_analyze(cat_facs = )`, `doe_cat_condition()`, `doe_set_categorical()`; mixture analysis helpers `doe_mixture_trace()`, `doe_mixture_optimum()`.
* Design of Experiments: `doe_surface()`, `doe_overlay()`, `doe_mixture()`, `doe_mixture_fit()`, `doe_mixture_plot()`, `doe_doptimal()`, `doe_augment()`, `doe_evaluate()`, `doe_taguchi_sn()`, `doe_htc_order()`; `doe_analyze()` gains `ss_type`, `boxcox` and `block`; `doe_desir()` gains `importance` and `seed`; `predict_doe()` gains `interval`.

## App

* New modules: Run Database; Kinetic Modeling → Model Library, Scale-up, SWE Temperature Window.
* New tabs: DoE Analysis → Response Surface; Desirability → Overlay / Sweet spot; DoE Design → mixture and D-optimal designs, augmentation, design evaluation; Cost Analysis → Investment, Sensitivity & Risk, Energy & CO2, CAPEX estimate, plant schedule, second stage on residue, currency labels; SFE Auxiliary Tools → Fit Solubility Data (with engine calibration); Kinetic Auxiliary Tool → subcritical-water properties; Phase Behaviour → Separator Train.
* Hand-offs between modules: kinetic fit or scale-up → Cost Analysis (time axis rescaled at constant solvent-to-feed ratio); Solute Characterization → Process Simulation / LLE; Run Database → Two-Site / BIC.
* Project files (`.scproj`): save and open the whole workspace (Project menu).
* Modules start on demand: only the opening module starts immediately and the others start in the background or when opened. Measured server work before the first screen: about 10-11 s, down from about 21 s.
* Inputs are remembered between sessions when the app runs locally (switch in Settings).
* `run_app("<module>")` now opens on the chosen module.
* Display units for pressure (bar, MPa, psi, atm) and temperature (°C, K, °F) in Settings; all calculations stay in bar / °C, values are converted at the screen. Saved settings, projects and remembered inputs record the units they were saved in.
* Project report (PDF): one document with every module that has results (Project menu).
* DoE: mixture (Scheffé) and Taguchi S/N analysis in DoE Analysis; categorical factors in DoE Design / Analysis / Desirability; a cost-of-manufacturing objective in Desirability ("Send settings to DoE Desirability" in Cost Analysis).
* 90 % uncertainty ranges next to predicted properties (Solute Characterization) and solubilities (Co-Solvent Selection / Comparison); SFE Auxiliary Tools gains "Solid solubility in solvents" and "Model validation".
* Accessibility: keyboard focus ring, skip-to-content link, page language follows the interface language, accessible names for icon-only buttons, announced notifications, reduced motion.
* Tests against published results (Montgomery Example 11.2, Dimić et al. 2021, Rizza 2014, Jamaludin et al. 2021, Pereira et al. 2007).
* Developer console output is silent unless `options(supercrit.debug = TRUE)`.
