## Miscibility Comparison

This module compares the miscibility of **multiple solutes** with a given co-solvent or custom blend, using the same **Hansen Solubility Parameter (HSP)** methodology as the Miscibility Optimization module. While Optimization evaluates multiple co-solvents for a single solute, Comparison evaluates a single co-solvent across multiple solutes simultaneously.

### Workflow

Select one or more saved solute characterizations from the Solute Characterization module, choose a co-solvent (pure or custom blend), and specify the pressure(s), temperature, and volume fraction(s) to evaluate. The module calculates HSP distances and Miscibility Enhancement (ME%) for each solute at every pressure–volume fraction combination, producing comparison heatmaps and bar charts.

### HSP Distance and Miscibility Enhancement

The HSP distance *Rₐ* between the solvent mixture (subscript 1) and solute (subscript 2) is:

$$R_a = \sqrt{4 \times (\delta_{d1} - \delta_{d2})^2 + (\delta_{p1} - \delta_{p2})^2 + (\delta_{HB1} - \delta_{HB2})^2}$$

The Miscibility Enhancement is:

$$ME\ (\%) = \left(1 - \frac{R_{a,\ scCO_2 + cosolvent}}{R_{a,\ pure\ scCO_2}}\right) \times 100$$

A positive ME% indicates improved miscibility compared to pure CO₂.

### Uncertainty Bands

In Solubility mode each solubility curve can be drawn with a translucent **90% band** (toggle *Show 90% range* above the plots), and the data table and CSV export carry **Lower 90%** / **Upper 90%** columns. The band is the engine's empirical error range from its validation residuals (measured vs predicted pure-CO2 solubilities, log10 scale, compound-weighted 5% / 95% quantiles; for openCOSMO-RS-Phi it depends on how each solute was parameterised). It is typically one to two orders of magnitude wide: compare solutes and co-solvent fractions by the **shape and ranking** of the curves rather than by absolute values. With a co-solvent the true uncertainty is larger. See *Auxiliary Tools → Model Validation*.

### References

**Bell, Ian H., Wronski, Jorrit, Quoilin, Sylvain, Lemort, Vincent** (2014), 'Pure and Pseudo-pure Fluid Thermophysical Property Evaluation and the Open-Source Thermophysical Property Library CoolProp', *Industrial & Engineering Chemistry Research* **53** (6), pp. 2498-2508. [DOI](https://doi.org/10.1021/ie4033999)

**Hansen, Charles M.** (2007), *Hansen Solubility Parameters: A User's Handbook (2nd edition)*, CRC Press, London, United Kingdom.

**Tirado, Diego F., Tenorio, Maria Jose, Cabanas, Albertina, Calvo, Lourdes** (2018), 'Prediction of the best cosolvents to solubilise fatty acids in supercritical CO2 using the Hansen solubility theory', *Chemical Engineering Science* **190**, pp. 14-20. [DOI](https://www.doi.org/10.1016/j.ces.2018.06.017)

**Tirado, Diego F., Rousset, Amandine, Calvo, Lourdes** (2019), 'The Selective Supercritical Extraction of High-value Fatty Acids from Tetraselmis suecica using the Hansen Solubility Theory', *Chemical Engineering Transactions* **75**, pp. 133-138. [DOI](https://www.doi.org/10.3303/CET1975023)

**Tirado, Diego F., Calvo, Lourdes** (2019), 'The Hansen theory to choose the best cosolvent for supercritical CO2 extraction of beta-carotene from *Dunaliella salina*', *The Journal of Supercritical Fluids* **145**, pp. 211-218. [DOI](https://www.doi.org/10.1016/j.supflu.2018.12.013)
