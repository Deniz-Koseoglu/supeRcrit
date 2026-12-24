## SFE Scale-up

This tool maps a laboratory supercritical CO₂ extraction (vessel geometry, charge, particle size, CO₂ flow, time and, optionally, the measured extraction curve) onto one or more industrial extractors. It reports the required CO₂ flow, superficial velocity, residence time, solvent-to-feed ratio (S/F), expected extraction time, geometric and hydrodynamic changes and pump feasibility under three classical scale-up criteria.

### Scale-up quantities

With *M* the charge (kg), *Q* the CO₂ mass flow (kg/h), *A* the vessel cross-section, *L* the bed length, *ε* the bed porosity and *ρ* the solvent density at extraction conditions:

$$S/F = \frac{Q\,t}{M}, \qquad u = \frac{Q}{\rho A}, \qquad \tau = \frac{\varepsilon A L \rho}{Q}, \qquad Re = \frac{\rho u d_p}{\mu}$$

### Criteria

- **Constant S/F** — $Q_{ind} = (S/F)_{lab}\,M_{ind}/t_{ind}$ (industrial time = laboratory time unless a target time is given). Validated by Prado et al. (2012) and del Valle (2015) for beds controlled by solubility or external mass transfer: plotted against S/F, laboratory and industrial curves coincide.
- **Constant residence time** — $Q_{ind} = Q_{lab}\,(\varepsilon V_b)_{ind}/(\varepsilon V_b)_{lab}$, i.e. constant mass flow per unit bed volume (recommended by de Melo et al., 2014, when the bed density changes between scales).
- **Constant superficial velocity** — $Q_{ind} = Q_{lab}\,A_{ind}/A_{lab}$. Preserves the external mass-transfer coefficient but stretches the extraction time in proportion to the bed length.

All three criteria are always shown side by side in the summary table; the chosen one is highlighted and drives the KPI badges, the warnings and the scaled curve.

### Inputs

- **Laboratory run:** inner diameter plus vessel volume or height, loaded mass, bed density (empty = full vessel), particle size, bed porosity or particle density (otherwise 0.4 is assumed), CO₂ flow, extraction time, pressure, temperature and ethanol co-solvent (% w/w).
- **Laboratory curve (optional):** cumulative yield in **% of the raw material as loaded** versus time (min). Paste it, upload a CSV/Excel file, or take the curve last sent from the Two-Site or Broken-and-Intact Cells module (optionally copying its loaded mass, flow, pressure and temperature).
- **Industrial extractor:** volume (+ optional H/D; otherwise the laboratory H/D is kept) or diameter and height, number of parallel vessels, load per vessel and bed density (optional), maximum pump capacity (total for all vessels) and the target time for the S/F criterion.
- **Mass transfer:** a representative solute formula (diffusivity by Wilke-Chang) or a measured D12, the Sherwood correlation, and optionally the solubility for the natural-convection (mixed) correlation.

### Outputs

- **Summary:** KPI badges, the all-criteria table and warnings (H/D change, velocity change, particle size, pump capacity).
- **Scaled curve:** laboratory curve and the industrial curve under two limits — *S/F-controlled* (same yield at the same S/F) and *diffusion-controlled* (same yield at the same time) — plus the curve at maximum pump flow when the pump is insufficient. **Send to Cost Analysis** passes the industrial curve (at the plant flow and load) to the Cost Analysis module.
- **Fluid & mass transfer:** solvent density and viscosity, D12, and *k*f, *Re*, *Sc*, *Sh* for every correlation in the laboratory and the plant.

### Assumptions

Equal particle size, pre-treatment, moisture, temperature, pressure and flow direction at both scales. The real industrial curve normally lies between the S/F- and diffusion-controlled limits. The *k*f correlations can differ by an order of magnitude: compare their ratios rather than absolute values.

### References

Prado, J.M., Dalmolin, I., Carareto, N.D.D., Basso, R.C., Meirelles, A.J.A., Oliveira, J.V., Batista, E.A.C., Meireles, M.A.A. (2012), *J. Food Eng.* **109**, 249-257.
del Valle, J.M. (2015), *J. Supercrit. Fluids* **96**, 180-199.
de Melo, M.M.R., Silvestre, A.J.D., Silva, C.M. (2014), *J. Supercrit. Fluids* **92**, 115-176.
Wakao, N., Kaguei, S. (1982), *Heat and Mass Transfer in Packed Beds*, Gordon and Breach.
