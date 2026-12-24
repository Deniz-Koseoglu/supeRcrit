## Solid Solubility in Solvents

Predicts how much of a **solid solute dissolves in liquid organic solvents** (and water) with the COSMO-SAC-Phi (CSP) equation of state, to choose a **crystallisation / recrystallisation solvent**, an **antisolvent** or a liquid extraction solvent.

**Model**

- Solid-liquid equilibrium: *x*2·γ2 = exp[(ΔHfus/R)(1/Tm − 1/T) − heat-capacity term]; γ2 is computed self-consistently from the CSP EoS at the dense-liquid root (`csp_sle_solvent()`, Paiva et al. 2026).
- **Ideal x2** is the same equation with γ2 = 1; the **activity coefficient at saturation** = ideal x2 / x2 (above 1 = the solvent dissolves the solute worse than ideal).
- **γ∞** is the infinite-dilution activity coefficient (`csp_gamma()`); the ratio of two γ∞ values is the liquid-liquid distribution coefficient between those two solvents.

**Inputs**

- **Solute** — any compound of the CSP database with CSP parameters. Its experimental melting point and ΔHfus are filled in automatically; edit them to override. When the database has no fusion data, tick **Estimate missing fusion data from structure** (ML melting point + Chickos–Acree ΔHfus) — the result is then only a rough guide.
- **Solvents** — multi-select from the CSP database (default: common crystallisation / extraction solvents).
- **Temperatures** — one or more values in °C (or the temperature unit chosen in Settings), comma-separated. At or above the melting point the solute is molten (*x*2 = 1; flagged).

**Results**

- Badges: highest solubility (dissolution solvent), lowest solubility (antisolvent candidate) and, with ≥ 2 temperatures, the solvent whose solubility rises most between the lowest and highest temperature (cooling crystallisation).
- Bar chart (one temperature) or solubility–temperature lines (several temperatures), log scale.
- Tables of *x*2, log10 *x*2, g solute / 100 g solvent (when both structures are known), ideal *x*2, activity coefficient and γ∞.

**Limitations** — CSP predictions of liquid-phase activity coefficients are typically within a factor of 2–3 for non-associating systems and less reliable for strongly hydrogen-bonding or ionisable solutes (e.g. in water). Polymorphism and solvate formation are not modelled. Use the ranking rather than the absolute values.

**Export** — CSV (setup, solubility table, γ∞ table) and a PDF report.
