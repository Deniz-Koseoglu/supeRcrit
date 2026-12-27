## Two-Site Kinetic Desorption (TWS) Model

The TWS model is an empirical two-site first-order desorption model widely used to describe subcritical water extraction (SWE) kinetics. Originally developed for PAH extraction from soil (**Hawthorne et al., 2000**), it has been adopted for plant extract studies by **Kim and Lim (2020)**, **Abidin et al. (2024)**, and many other authors.

### Model Equation

The fractional yield (ratio of extract at time *t* to the maximum extractable amount) is:

$$e(t) = 1 - F \cdot e^{-k_1 t} - (1 - F) \cdot e^{-k_2 t}$$

The model describes two parallel desorption mechanisms. The **fast site** releases fraction *F* of the total extractable material with rate constant *k*₁, while the **slow site** releases fraction (1 − *F*) with rate constant *k*₂. Typically *k*₁ ≫ *k*₂.

### Parameters

**Fitted by the model:** *k*₁ is the fast desorption rate constant (min⁻¹) describing rapid release of easily accessible compounds. *k*₂ is the slow desorption rate constant (min⁻¹) describing the gradual release of matrix-bound compounds. *F* is the fraction of easily desorbed solute (0–1), optionally fitted or set as a fixed value.

**User-specified:** *c*₀ is the maximum possible yield in your response units. *m*ᵢₙ is the mass of raw material loaded (g). *P* is the extraction pressure (bar). *T* is the extraction temperature (°C). Flow rate and units define solvent delivery.

### Optimization Methods

**Global** (recommended) searches broadly for the best fit using multiple random starting points. **Robust** is slower but handles noisy data or outliers better.

### Output

The model produces fitted values of *k*₁, *k*₂, and optionally *F*, along with R², AARD, and RMSE statistics, observed vs. predicted comparison tables, and kinetic curve plots in both time and solvent-to-feed ratio (*q*) domains.

### Residence time of water in the bed

The optional **Bed volume** (mL; the cell volume if it is full) and **Bed porosity** (Process Parameters; 0.4 is assumed if empty) give the residence time of the water in the bed, shown under the model parameters:

$$\tau = \frac{\varepsilon \, V_{bed} \, \rho_w}{Q}$$

with *Q* the mean water mass flow of the fit and *ρ*w the water density at the extraction pressure and temperature (IAPWS-95, or the Solvent Density if entered). Solutes released in the bed stay at the extraction temperature for about *τ* before they leave the vessel, so in flow-through SWE *τ* should be short compared with their degradation half-life. The bed data are informational and do not change the fit.

### Example data

**Load Example** loads the total polyphenol curves of Pinot Nero grape skins at 80, 100 and 120 °C (`swex$duba1`; **Duba, 2015**; **Duba et al., 2015**). The runs were made at 10 MPa and 2 mL/min with 2 g of skins. The module defaults hold the other parameters of the source: *c*₀ = 77 mg GAE/g (entered in ‰, which equals mg/g), *F* = 0.24 fixed, *m*ᵢₙ = 2 g and *T* = 100 °C; Load Example sets all of them (with *F* fixed) and selects the `Yield_100C` column to match the temperature. Loading the example sets the **Pressure** to 100 bar and the **Bed volume** to 100 mL, because the 100 mL extractor was filled completely (glass beads, then the substrate, then more glass beads). The source gives no porosity, so the bed porosity is left empty (0.4 assumed) and the residence time is *τ* = 0.4 × 100 mL / 2 mL/min = 20 min at every temperature. If the flow was measured at 25 °C (Flow Meas. Temperature under Flow Parameters), the hot water expands and *τ* = 19.2 min at 100 °C. The 2 g of skins form a thin layer in the middle of the vessel, so 20 min is the residence time of the water in the whole heated vessel, an upper bound: solutes released in the substrate layer leave after about half of it.

### References

**Abidin, Z.Z., Samadi, M., Awang Biak, D.R., Yunus, R.** (2024), 'Mathematical Modelling Of Extraction Of Oil From *Aquilaria Malacenssis* Wood Employing Subcritical Conditions', *Journal of Applied Science and Engineering* **27** (12), pp. 3725-3738. [DOI](https://doi.org/10.6180/jase.202412_27(12).0012)

**Anekpankul, T., Goto, M., Sasaki, M., Pavasant, P., Shotipruk, A.** (2007), 'Extraction of anti-cancer damnacanthal from roots of *Morinda citrifolia* by subcritical water', *Separation and Purification Technology* **55**, pp. 343-349. [DOI](http://dx.doi.org/10.1016/j.seppur.2007.01.004)

**Duba, K.S.** (2015), *Supercritical Technologies for the Valorization of Wine Industry By-Products*, PhD thesis, University of Trento, Trento, Italy (Chapter 6).

**Duba, K.S., Casazza, A.A., Ben Mohamed, H., Perego, P., Fiori, L.** (2015), 'Extraction of polyphenols from grape skins and defatted grape seeds using subcritical water: Experiments and modeling', *Food and Bioproducts Processing* **94**, pp. 29-38. [DOI](https://doi.org/10.1016/j.fbp.2015.01.001)

**Hawthorne, S.B., Grabanski, C.B., Martin, E., Miller, D.J.** (2000), 'Comparisons of Soxhlet extraction, pressurized liquid extraction, supercritical fluid extraction and subcritical water extraction for environmental solids: recovery, selectivity and effects on sample matrix', *Journal of Chromatography A* **892**, pp. 421-433. [DOI](https://doi.org/10.1016/S0021-9673(00)00091-1)

**Jamaludin, R., Kim, D.-S., Salleh, L.M., Lim, S.-B.** (2021), 'Kinetic Study of Subcritical Water Extraction of Scopoletin, Alizarin, and Rutin from *Morinda citrifolia*', *Foods* **10** (10), article 2260. [DOI](https://doi.org/10.3390/foods10102260)

**Kim, D.-S., Lim, S.-B.** (2020), 'Kinetic study of subcritical water extraction of flavonoids from citrus unshiu peel', *Separation and Purification Technology* **250**, article 117259. [DOI](https://doi.org/10.1016/j.seppur.2020.117259)

**Pereira, D.T.V., Tarone, A.G., Cazarin, C.B.B., Barbero, G.F., Martinez, J.** (2019), 'Pressurized liquid extraction of bioactive compounds from grape marc', *Journal of Food Engineering* **240**, pp. 105-113. [DOI](https://doi.org/10.1016/j.jfoodeng.2018.07.019)
