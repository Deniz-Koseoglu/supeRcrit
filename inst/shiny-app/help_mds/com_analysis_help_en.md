## Cost of Manufacturing (COM) Analysis

This module calculates the **Cost of Manufacturing (COM)** for supercritical fluid extraction (SFE), counter-current supercritical extraction (CC-SFE), or subcritical water extraction (SWE) processes, following the methodology of **Turton et al. (1998)**.

### Process Types

**SFE** — Batch supercritical CO₂ extraction from solid raw material. Material is loaded into a vessel, CO₂ flows through the packed bed, and discrete extraction cycles are counted.

**CC-SFE** — Counter-current supercritical CO₂ extraction from liquid feed. Both the feed and CO₂ flow continuously in opposite directions. There are no discrete cycles; monthly throughput is calculated from continuous operating hours.

**SWE** — Subcritical water extraction from solid raw material. Similar to SFE but uses pressurized water as the main solvent.

### COM Formula

When the Turton et al. coefficients are enabled:

$$COM = 0.304 \times FCI + 2.73 \times COL + 1.23 \times (CRM + CUT)$$

This is an annual formula in which FCI is the fixed capital investment (CAPEX). Its 0.304 coefficient already covers depreciation, maintenance and other capital-related charges, so the monthly calculation uses 0.304 × CAPEX / 12 and does not add the separate depreciation, maintenance or other fixed-cost inputs.

Otherwise, COM is the weighted sum of all cost components with user-defined coefficients.

### Cost of Raw Materials (CRM)

For batch modes, monthly extraction cycles are:

$$N_{ex} = \frac{W_{sh} \times W_{hr}}{(T_{ex} + T_{aux})/60} \times W_{days}$$

For CC-SFE, monthly feed throughput is: *M*<sub>feed</sub> = *F*<sub>feed</sub> × *T*<sub>monthly</sub> / 1000 (kg)

### Cost of Utilities (CUT)

Main power plus auxiliary power for drying, comminution, and evaporation.

### Cost of Labor (COL)

$$COL = W_{sh} \times W_{pers} \times W_{pay}$$

### Economic Indicators

$$SC = COM / Y_{month} \qquad GPr = (Y_{month} \times SP_{kg}) - COM$$

$$NPr = GPr \times (1 - taxrate) \qquad PBK = CAPEX / ((NPr + DEP) \times 12)$$

where *DEP* is the monthly depreciation contained in COM, added back so that the payback is based on cash profit.

### Currency

The **Currency** selector (Calculation Mode) changes only the labels of inputs, tables, plots and exports (USD, EUR, TRY, RUB, GBP, CNY or any 3-letter code). Every amount is taken to be in that currency; nothing is converted.

Pressures and temperatures are shown and entered in the units chosen in **Settings** (bar, MPa, psi or atm; °C, K or °F), in the inputs, tables and exports alike. The calculations always use bar and °C internally, so the results do not depend on the chosen units.

### Investment

The **Investment** tab builds an annual after-tax cash flow from the last calculation (*com_cashflow*): year 0 = −CAPEX − working capital; then revenue − cash costs (depreciation excluded) − corporate tax, with ramp-up, price/cost escalation, working capital and salvage value. It reports the **NPV**, **IRR**, simple and **discounted payback** and the **profitability index**, the cumulative discounted cash flow and, for an extraction curve, the NPV at every extraction time (the time with the highest NPV is selected by default).

$$NPV = \sum_{t=0}^{N} \frac{CF_t}{(1+r)^t}$$

The **Second stage on residue** panel runs a two-stage biorefinery (*biorefinery_com*): stage 2 (e.g. subcritical water) processes the stage-1 residue free of charge, as a separate line with its own capital, labour and utilities.

### Sensitivity & Risk

**Tornado** (*com_sensitivity*): each chosen input is varied by ±% one at a time; the bars show the change of NPV, specific cost or monthly profit. **Monte Carlo** (*com_montecarlo*): up to 6 inputs are drawn from uniform, triangular or normal distributions (±% of the base value or absolute limits); the histogram, the cumulative distribution, P(NPV > 0) and percentiles are shown. Price, yield, wage, CAPEX and main-power inputs use a fast vectorised path (1000 draws in about one second).

**Global sensitivity** (*com_gsa*): all selected inputs vary at the same time (uniformly by ±% of their base values, or with the Monte Carlo distributions), so interactions are captured. **Morris screening** runs *r* random one-at-a-time trajectories on a *p*-level grid (*r* × (*k* + 1) model evaluations for *k* inputs) and reports μ* (mean absolute elementary effect over the input range: overall influence), μ (direction) and σ (non-linear effects or interactions). **Sobol indices** (Saltelli 2010 first-order and Jansen 1999 total-effect estimators, *N* × (*k* + 2) evaluations) give the share of the output variance due to each input alone (S1) and including all its interactions (ST), with bootstrap 95% intervals:

$$S_i = \frac{V[E(Y|X_i)]}{V(Y)} \qquad S_{Ti} = \frac{E[V(Y|X_{\sim i})]}{V(Y)}$$

ST − S1 measures interactions; the S1 sum to 1 for an additive model. NPV, specific cost and monthly profit come from the same runs; the metric selector changes the plot and the table.

The Morris grid must have an even number of levels *p* (4–8 is typical): only then does the step Δ = *p*/[2(*p* − 1)] fall on the grid, so that every level is sampled equally often (Morris 1991; Campolongo et al. 2007); an odd entry is rounded up. The trajectories are drawn at random (the optimised trajectory selection of Campolongo et al. 2007 is not used), so more trajectories give a better coverage. The Sobol samples are pseudo-random (independent rows, as the bootstrap intervals require); quasi-random Sobol' sequences converge faster (Puy et al. 2022), so use a larger *N* for narrow intervals. The first-order estimator centres f(B) on the sample mean: the indices then do not depend on the level of the output (e.g. the specific cost), at the price of a bias of at most 1/(2*N*) in index units. With a small *N* the S1 can sum to more than 1 or exceed ST within their sampling noise.

### CAPEX estimate and plant schedule

**Estimate CAPEX** (*capex_estimate*) scales a reference industrial SFE plant (2 × 400 L, 300 bar, US$ 1.65 million in 2006) with the six-tenths rule, a pressure factor, the CEPCI index and a Lang factor — an order-of-magnitude (−30% / +50%) estimate in US dollars. **Plant schedule** (*vessel_schedule*) gives batches per month and annual capacity for several extractors; for a staggered plant the effective cycle overhead time τ − t (τ = max(t, (t + changeover)/N)) makes the cost model count the same batches.

### Energy & CO₂

The **Energy & CO₂** tab (*sfe_energy*) computes the energy balance of one batch with CO₂ recycle from Span–Wagner properties (pump or compressor, heaters, separators, condenser, optional drying and co-solvent evaporation) and reports kWh and kg CO₂e per kg of extract with selectable grid emission factors and heating fuels. **Use as utility power inputs** (*sfe_energy_to_cut*) writes the result into the main, drying and evaporation power inputs.

For **SWE** processes the tab shows the subcritical-water model (*swe_energy*): high-pressure pump, water heater and extract cooler with feed–effluent heat recovery (IAPWS-95 water enthalpies), then removal of the water of the aqueous extract by optional reverse osmosis, single-effect, multiple-effect (optionally with thermal vapour recompression, TVR) or MVR evaporation, and spray or freeze drying. The specific energies are editable, literature-based defaults (RO 4–8 kWh/m³ permeate; steam economy 0.75–0.95 kg/kg per effect, i.e. 2.4–2.8 kg/kg for a triple effect and 4–8 kg/kg for a triple effect with TVR (Hackett 2018); MVR 10–15 kWh/t; spray drying about 4.9 MJ/kg water in industrial dryers and about 4–11 MJ/kg in pilot dryers (Bordón et al. 2021); freeze drying 2.5–6 kWh/kg water, an order-of-magnitude range from a patent).

$$Q_{heat} = m\,[h(T_{ex},P) - h_{in}]\,(1-\varepsilon_{HX}) \qquad m_{steam} = \frac{m_{evaporated}}{g_{TVR} \times e \times N_{effects}}$$

**Use as utility power inputs** (*swe_energy_to_cut*) sets the main power (heating loop per on-stream hour) and the evaporation power (the whole water removal per kg of water used, with a capacity of 1 kg/h). Both panels also show the solvent residence time τ = ε·V·ρ/Q (bed porosity ε, extractor volume V, solvent density ρ at the extraction conditions, mass flow Q).

**Heat recovery.** The default exchanger effectiveness of 70% is a design option (dairy regenerators reach 90–95%). The published SWE techno-economic study (Todd & Baroutian 2017) and pilot SWE plants have no heat recovery: enter 0 to compare with them. The heating of the vessel and the bed, the hot water left in the spent bed and heat losses are neglected; they are a few percent of the heater duty without heat recovery but a large share of the small remaining duty at a high effectiveness (for the example below the sensible heat of the bed alone is about 6% of it at 70% and 34% at 95%), so high-recovery results are optimistic.

**Evaporator steam.** The heating-steam temperature (50–250 °C; vacuum evaporators run below 100 °C) sets the latent heat, which is taken as the boiler heat per kg of steam (the condensate returns to the boiler; with fresh feed water at 20 °C the boiler heat would be about 19% higher at 120 °C). With TVR enter the motive-steam temperature; the TVR gain *g*<sub>TVR</sub> (1 without TVR; default 2, range 1–4) multiplies the steam economy: 2 after Hackett (2018), (*N* + 1)/*N* if TVR is worth one extra effect, about 3 for dairy falling-film evaporators (Tetra Pak, Table 7.6.2).

**Heat pump.** The COP of each heating duty is a share (default 50%) of the Carnot COP *T*<sub>sink</sub>/(*T*<sub>sink</sub> − *T*<sub>source</sub>), with the sink at the extraction, heating-steam or spray-dryer air temperature and the source at 20 °C (adjustable, e.g. a waste-heat stream): 1.97 at 120 °C and 1.63 at 150 °C. Industrial high-temperature heat pumps reach 40–60% of Carnot and supply at most about 160 °C (Arpagaus et al. 2018); hotter duties are heated electrically. A fixed COP, if entered, is used for every duty, with a warning when it reaches the Carnot limit (a COP of 3 does so above about 167 °C with a 20 °C source).

### SWE example (Todd & Baroutian 2017)

**Load SWE example** (Input Data) loads the subcritical water extraction plant of **Todd & Baroutian (2017)**: grape marc at 125 °C and 100 bar, 30-min batches of 505.05 kg dry marc with 30 min turnaround (7920 cycles per year), 20 kg water per kg feed (20,202 kg/h, not recycled), 2.5% yield and 100 t of extract per year. Prices of raw material, water and electricity, labour (12 operators plus administration) and the fixed capital (NZ$5.389 million) come from their Tables 4 and 6, in New Zealand dollars of 2016, with the Turton coefficients (their Eq. 3). The main power of 1240.3 kW is an electricity-equivalent of their cost of utilities (NZ$2.947 million per year for all utilities of the plant), not a measured rating; the extractor volume (1500 L), the bed size and the inlet water temperature (20 °C) are assumptions.

*Calculate* (single value, SWE) gives a cost of manufacture of NZ$89.60 per kg of extract, as in the paper (NZ$89.6/kg: abstract, Tables 6 and 7; its Sec. 3.2.2 quotes NZ$75.40/kg, which contradicts its own tables). Only the unit cost is the paper's: with their 20-year life, 25% discount rate and 28% tax (depreciation over 20 years) on the **Investment** tab, the NPV is about −NZ$1.6 million, not their NZ$6.8 million (Sec. 4), because the cash cost here is Turton's (0.204 FCI + 2.73 COL + 1.23 (CRM + CUT), i.e. with the labour and capital overheads; about NZ$8.4 million per year), while their cash flow uses their operating cost (about NZ$5.5 million per year, Sec. 3.2.1). The SWE energy panel is filled with the same plant (no heat recovery; no evaporation or drying, because the paper separates the product by decantation; natural gas with an 80% boiler; pumps of 80%) and computed at once: the water heater needs about 348 MJ per kg of extract against 355.0 MJ/kg of heating/cooling energy in their Table 5 (−2%). Only the heat duty is comparable: their extraction electricity (152.6 kW) cannot be reproduced from the stated pressure, flow and efficiency (the pump needs about 76 kW here), and removing the 800 kg of water per kg of extract, which the paper does not model, would dominate the energy of a real plant.

### Send settings to DoE Desirability

**Export ▸ Send settings to DoE Desirability** passes the current cost inputs (exactly what *Calculate* would use, including the extraction time and yield) to the **DoE Desirability** module and opens it. There, the **Cost objective** panel maps the DoE factors (pressure, temperature, extraction time, flows) to these inputs and adds the specific cost per kg of extract, recomputed at every candidate setting with the predicted yield, to the overall desirability.

### References

**Turton, R., Bailie, R.C., Whiting, W.B., Shaeiwitz, J.A.** (1998), *Analysis, Synthesis and Design of Chemical Process, PTR*, Prentice Hall, Upper Saddle River, NJ, USA.

**Saltelli, A. et al.** (2010), Variance based sensitivity analysis of model output, *Comput. Phys. Commun.* 181, 259–270. **Jansen, M.J.W.** (1999), *Comput. Phys. Commun.* 117, 35–43. **Morris, M.D.** (1991), *Technometrics* 33, 161–174. **Campolongo, F., Cariboni, J., Saltelli, A.** (2007), *Environ. Model. Softw.* 22, 1509–1518. **Puy, A., Lo Piano, S., Saltelli, A., Levin, S.A.** (2022), sensobol: an R package to compute variance-based sensitivity indices, *J. Stat. Softw.* 102(5), 1–37.

**Wagner, W., Pruß, A.** (2002), IAPWS-95, *J. Phys. Chem. Ref. Data* 31, 387–535. **Baker, C.G.J., McKenzie, K.A.** (2005), Energy consumption of industrial spray dryers, *Drying Technol.* 23, 365–386. **Hackett, B.W.** (2018), The essentials of continuous evaporation, *Chem. Eng. Prog.* 114(5). **Jiao, B., Cassano, A., Drioli, E.** (2004), *J. Food Eng.* 63, 303–324. Tetra Pak, *Dairy Processing Handbook*, ch. 7.1 and 7.6. Alfa Laval, *Membrane RO/NF system* (leaflet). **Delaveau, J.** (2020), US Patent 10,627,162 B2. **Todd, R., Baroutian, S.** (2017), A techno-economic comparison of subcritical water, supercritical CO₂ and organic solvent extraction of bioactives from grape marc, *J. Clean. Prod.* 158, 349–358. **Arpagaus, C., Bless, F., Uhlmann, M., Schiffmann, J., Bertsch, S.S.** (2018), High temperature heat pumps: market overview, state of the art, research status, refrigerants, and application potentials, *Energy* 152, 985–1010. **Bordón, M.G. et al.** (2021), Scale-up and optimization of the spray drying conditions for the development of functional microparticles based on chia oil, *Food Bioprod. Process.* 130, 48–67.
