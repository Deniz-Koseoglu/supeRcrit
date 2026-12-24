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
