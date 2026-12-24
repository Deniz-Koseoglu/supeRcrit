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

### CAPEX estimate and plant schedule

**Estimate CAPEX** (*capex_estimate*) scales a reference industrial SFE plant (2 × 400 L, 300 bar, US$ 1.65 million in 2006) with the six-tenths rule, a pressure factor, the CEPCI index and a Lang factor — an order-of-magnitude (−30% / +50%) estimate in US dollars. **Plant schedule** (*vessel_schedule*) gives batches per month and annual capacity for several extractors; for a staggered plant the effective cycle overhead time τ − t (τ = max(t, (t + changeover)/N)) makes the cost model count the same batches.

### Energy & CO₂

The **Energy & CO₂** tab (*sfe_energy*) computes the energy balance of one batch with CO₂ recycle from Span–Wagner properties (pump or compressor, heaters, separators, condenser, optional drying and co-solvent evaporation) and reports kWh and kg CO₂e per kg of extract with selectable grid emission factors and heating fuels. **Use as utility power inputs** (*sfe_energy_to_cut*) writes the result into the main, drying and evaporation power inputs.

### Send settings to DoE Desirability

**Export ▸ Send settings to DoE Desirability** passes the current cost inputs (exactly what *Calculate* would use, including the extraction time and yield) to the **DoE Desirability** module and opens it. There, the **Cost objective** panel maps the DoE factors (pressure, temperature, extraction time, flows) to these inputs and adds the specific cost per kg of extract, recomputed at every candidate setting with the predicted yield, to the overall desirability.

### References

**Turton, R., Bailie, R.C., Whiting, W.B., Shaeiwitz, J.A.** (1998), *Analysis, Synthesis and Design of Chemical Process, PTR*, Prentice Hall, Upper Saddle River, NJ, USA.
