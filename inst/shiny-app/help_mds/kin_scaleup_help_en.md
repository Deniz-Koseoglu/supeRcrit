## SFE Scale-up

This tool maps a laboratory supercritical CO₂ extraction (vessel geometry, charge, particle size, CO₂ flow, time and, optionally, the measured extraction curve) onto one or more industrial extractors. It reports the required CO₂ flow, superficial velocity, residence time, solvent-to-feed ratio (S/F), expected extraction time, geometric and hydrodynamic changes and pump feasibility under three classical scale-up criteria.

### Scale-up quantities

With *M* the charge (kg), *Q* the CO₂ mass flow (kg/h), *A* the vessel cross-section, *L* the bed length, *ε* the bed porosity and *ρ* the solvent density at extraction conditions:

$$S/F = \frac{Q\,t}{M}, \qquad u = \frac{Q}{\rho A}, \qquad \tau = \frac{\varepsilon A L \rho}{Q}, \qquad Re = \frac{\rho u d_p}{\mu}$$

In the residence time *ε* is the solvent-filled void fraction: the **total porosity** 1 − *ρ*b/*ρ*s (bed plus open particle pores, the definition of Prado et al. 2011, 2012) when the solid density is entered, otherwise the bed porosity.

### Criteria

- **Constant S/F** — $Q_{ind} = (S/F)_{lab}\,M_{ind}/t_{ind}$ (industrial time = laboratory time unless a target time is given). Validated by Prado et al. (2012) and del Valle (2015) for beds controlled by solubility or external mass transfer: plotted against S/F, laboratory and industrial curves coincide.
- **Constant residence time** — $Q_{ind} = Q_{lab}\,(\varepsilon V_b)_{ind}/(\varepsilon V_b)_{lab}$, i.e. constant mass flow per unit bed volume (recommended by de Melo et al., 2014, when the bed density changes between scales).
- **Constant superficial velocity** — $Q_{ind} = Q_{lab}\,A_{ind}/A_{lab}$. Preserves the external mass-transfer coefficient but stretches the extraction time in proportion to the bed length.

All three criteria are always shown side by side in the summary table; the chosen one is highlighted and drives the KPI badges, the warnings and the scaled curve.

### Inputs

- **Laboratory run:** inner diameter plus vessel volume or height, loaded mass, bed density (empty = full vessel), particle size, CO₂ flow, extraction time, pressure, temperature and ethanol co-solvent (% w/w). For the bed, give the **inter-particle** bed porosity (used by the Ergun equation), or the **particle (envelope) density** (dry particle mass per particle volume including the internal pores; the porosity is then 1 − bed density / particle density), and optionally the **solid (true) density** from helium pycnometry, as reported in SFE scale-up studies. Do not enter the true density as the particle density: with it 1 − bed density / density is the **total** porosity of bed plus particles (del Valle et al. 2011), which is larger than the inter-particle porosity and gives too low an Ergun pressure drop. With only the solid density, the total porosity is used for the residence time and, as an upper limit, in the Ergun equation (the pressure drop is then a lower bound). Without any of them 0.4 is assumed; this sets the absolute residence time and, strongly, the pressure drop and density drop, which are then only indicative (the bed-lift check is skipped).
- **Laboratory curve (optional):** cumulative yield in **% of the raw material as loaded** versus time (min). Paste it, upload a CSV/Excel file, or take the curve last sent from the Two-Site or Broken-and-Intact Cells module (optionally copying its loaded mass, flow, pressure and temperature).
- **Industrial extractor:** volume (+ optional H/D; otherwise the laboratory H/D is kept) or diameter and height, number of parallel vessels, load per vessel and bed density (optional), maximum pump capacity (total for all vessels) and the target time for the S/F criterion.
- **Mass transfer:** a representative solute formula (diffusivity by Wilke-Chang) or a measured D12, the Sherwood correlation, and optionally the solubility for the natural-convection (mixed) correlation.

### Outputs

- **Summary:** KPI badges, the all-criteria table and warnings (H/D change, velocity change, particle size, pump capacity).
- **Scaled curve:** laboratory curve and the industrial curve under two limits — *S/F-controlled* (same yield at the same S/F) and *diffusion-controlled* (same yield at the same time) — plus the curve at maximum pump flow when the pump is insufficient. **Send to Cost Analysis** passes the industrial curve (at the plant flow and load) to the Cost Analysis module.
- **Fluid & mass transfer:** solvent density and viscosity, D12, and *k*f, *Re*, *Sc*, *Sh* for every correlation in the laboratory and the plant.

### Bed hydraulics

For every row of the summary the packed bed of one vessel is also checked hydraulically (inputs in **Bed hydraulics**: particle sphericity *φ* and flow direction). The Ergun (1952) equation with the inlet properties gives the pressure gradient and the pressure drop over the bed length:

$$\frac{\Delta P}{L} = 150\,\frac{\mu u (1-\varepsilon)^2}{\varepsilon^3 (\phi d_p)^2} + 1.75\,\frac{\rho u^2 (1-\varepsilon)}{\varepsilon^3 \phi d_p}$$

Here *ε* is the inter-particle porosity. The table adds the pressure drop, the pressure gradient, the solvent density drop across the bed and the ratio of the frictional gradient to the buoyant bed weight *W*. The density drop is evaluated at the outlet pressure, which includes the hydrostatic head *ρgL*: lower at the top outlet in upflow, higher at the bottom outlet in downflow (the pressure drop itself is frictional only). With the solid density the open particle pores are filled with solvent and $W = \rho_b(1-\rho/\rho_s)\,g$; otherwise $W = (1-\varepsilon)(\rho_p-\rho)\,g$ with the particle (envelope) density or its estimate bed density / (1 − *ε*), which neglects the solvent in the pores (a lower bound for *W*). With the assumed porosity of 0.4 the ratio is not computed. In **upflow** the bed lifts (fluidises) when the ratio reaches 1, and the bed-lift flow per vessel is shown; in **downflow** the drag adds to the bed weight (the compaction warning from a ratio of 1 is a heuristic threshold). Industrial extractors are often run in upflow with a top frit or basket (del Valle et al. 2011; Lack & Seidlitz 1993). Ergun's constants were fitted to rigid particles: moist, compressible or agglomerating plant beds can show higher gradients (Lack & Seidlitz 1993), so treat the pressure drop as an estimate that may be low and the bed-lift flow as an upper limit. Warnings appear for bed lift, compaction, a pressure drop above 2% of the pressure or a density drop above 1%: tall industrial beds at low pressure extract markedly more slowly than the isobaric laboratory bed (del Valle et al. 2019: about 1.8 times longer for a 3.6 m citrus-peel bed at 10 MPa). The **solvent residence time** of each row is in the summary table. A stand-alone calculator with the pressure-drop-versus-flow curve is in **Kinetic Modeling → Auxiliary Tools → Bed Hydraulics**.

### Examples

**Load Example** loads the Dimic et al. (2021) cherry-seed run; the arrow next to it offers both examples.

- **Dimic et al. (2021)**: 130 g of cherry seed in a 0.129 L vessel (37 mm inner diameter), 0.4 kg/h CO₂, 350 bar / 70 °C, with the measured extraction curve, scaled to 2 × 100 L. The bed porosity 0.5 is the dataset's value; no particle or solid density is available, so the particle density is only estimated (bed density / (1 − *ε*)). At this scale the hydraulics show no warnings.
- **Prado et al. (2012), grape seed** (Table 1, validation): a 290 mL laboratory vessel (280 g at a bed density of 966 kg/m³, H/D 2.31, 0.128 × 10⁻³ kg/s = 0.4608 kg/h CO₂ for 300 min) scaled to a 5.15 L pilot vessel (4.677 kg at 908 kg/m³, H/D 5.94) at 35 MPa and 313 K, particle size 0.779 mm, solid density 1408 kg/m³ (helium pycnometry). The laboratory diameter 0.0543 m is derived from the volume and H/D. **Check:** with the constant S/F criterion the pilot CO₂ flow is 7.70 kg/h, as published (2.14 × 10⁻³ kg/s), and the laboratory residence time is 11 min, as in the paper. The H/D and velocity warnings reflect the paper's own change of geometry. The paper's extraction curves are figure-only, so no curve is loaded.

### Assumptions

Equal particle size, pre-treatment, moisture, temperature, pressure and flow direction at both scales. The real industrial curve normally lies between the S/F- and diffusion-controlled limits. The *k*f correlations can differ by an order of magnitude: compare their ratios rather than absolute values.

### References

Prado, J.M., Dalmolin, I., Carareto, N.D.D., Basso, R.C., Meirelles, A.J.A., Oliveira, J.V., Batista, E.A.C., Meireles, M.A.A. (2012), *J. Food Eng.* **109**, 249-257.
Prado, J.M., Prado, G.H.C., Meireles, M.A.A. (2011), *J. Supercrit. Fluids* **56**, 231-237.
del Valle, J.M. (2015), *J. Supercrit. Fluids* **96**, 180-199.
del Valle, J.M., de la Fuente, J.C., Uquiche, E., Zetzl, C., Brunner, G. (2011), in Aguilera, J.M. et al. (eds.), *Food Engineering Interfaces*, Springer, New York, pp. 393-470.
Lack, E., Seidlitz, H. (1993), in King, M.B., Bott, T.R. (eds.), *Extraction of Natural Products Using Near-Critical Solvents*, Blackie, Glasgow, pp. 101-139.
Dimić, I., Pezo, L., Rakić, D., Teslić, N., Zeković, Z., Pavlić, B. (2021), *Foods* **10** (7), 1513, DOI 10.3390/foods10071513.
de Melo, M.M.R., Silvestre, A.J.D., Silva, C.M. (2014), *J. Supercrit. Fluids* **92**, 115-176.
Wakao, N., Kaguei, S. (1982), *Heat and Mass Transfer in Packed Beds*, Gordon and Breach.
Ergun, S. (1952), *Chem. Eng. Prog.* **48**, 89-94.
del Valle, J.M., Calderón, D., Núñez, G.A. (2019), *J. Supercrit. Fluids* **144**, 108-121.
