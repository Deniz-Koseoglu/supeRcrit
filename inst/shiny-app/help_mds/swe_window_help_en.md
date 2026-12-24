## SWE Temperature Window

This module finds the subcritical water extraction (SWE) temperature and time that give the highest yield of a heat-sensitive target compound while keeping its degradation and the formation of by-products (e.g. HMF) within limits. It works in three steps: (1) fit extraction curves measured at several temperatures, (2) describe the rate constants with the Arrhenius equation, (3) search the temperature-time grid.

### Kinetic model: two-site desorption with degradation

A fraction *f* of the total content *c*₀ is held in a fast site (rate *k*₁) and the rest in a slow site (rate *k*₂). The target compound degrades with first-order rate *k*d.

**Parallel scheme** (dynamic, flow-through SWE; extracted compound is swept out and stays intact):

$$Y(t) = c_0\left[f\frac{k_1}{k_1+k_d}\left(1-e^{-(k_1+k_d)t}\right) + (1-f)\frac{k_2}{k_2+k_d}\left(1-e^{-(k_2+k_d)t}\right)\right]$$

**Consecutive scheme** (static/batch SWE; the extract stays in the hot liquor and degrades there):

$$Y(t) = c_0\sum_i f_i\frac{k_i}{k_i-k_d}\left(e^{-k_d t}-e^{-k_i t}\right)$$

The parallel curve rises to a plateau below *c*₀; the consecutive curve passes through a maximum and then falls. With *k*d = 0 both reduce to the two-site model of the Two-Site Desorption module.

**Identifiability.** In the parallel scheme a curve only shows two amplitudes and two apparent rates (*k*ᵢ + *k*d), so *c*₀ and *k*d cannot both be fitted: enter the total content *c*₀ (from an exhaustive extraction or a total-content analysis) to fit *k*d, or fix *k*d. *c*₀ must exceed the yield plateau for a meaningful *k*d. In the consecutive scheme the decay after the maximum identifies *k*d.

### Data

Wide table: first column time (min), then one cumulative-yield column per temperature. The temperature list renames/adds/removes columns; uploaded files take temperatures from the column names (e.g. *Yield_120C*). Yields and *c*₀ must be in the same unit (mg/g, %, ...). The examples are published SWE curves (package data *swex*).

### Arrhenius

$$\ln k = \ln A - \frac{E_a}{RT}$$

is fitted by linear least squares to *k*₁, *k*₂ and (when fitted) *k*d over the temperatures (at least two; R² is reported from three). A is in 1/min, Ea in kJ/mol.

### Operating window

Rate constants come from the Arrhenius fits or from manual A/Ea values. The model is evaluated on a temperature × time grid. A point is **feasible** when the degraded amount is at most the chosen percentage of *c*₀ and the by-product level *P* is at most its limit:

- zero order: *P* = *k*b·*t* (with a loss rate *k*l: *P* = (*k*b/*k*l)(1 − e^(−*k*l·*t*)));
- first order from a precursor *S*₀: *P* = *S*₀(1 − e^(−*k*b·*t*)) (with loss: *S*₀·*k*b/(*k*l − *k*b)·(e^(−*k*b·*t*) − e^(−*k*l·*t*))).

The optimum is the feasible point with the highest yield (ties: shorter time, then lower temperature). Grey areas are infeasible; the red line is the by-product limit and the orange dashed line the degradation limit.

### Water properties

Density (IAPWS-based), relative permittivity (Uematsu & Franck 1980), ionic product pKw (Bandura & Lvov 2006, IAPWS R11), Hansen parameters corrected for density and temperature, and the organic solvent with the closest room-temperature permittivity, at saturation pressure or a given pressure. Hot water becomes less polar as temperature rises (ε ≈ 27 at 250 °C, similar to ethanol).

### References

Hawthorne, S.B. et al. (2002), two-site desorption model (see the Two-Site Desorption help). Uematsu, M., Franck, E.U. (1980), *J. Phys. Chem. Ref. Data* 9, 1291–1306. Bandura, A.V., Lvov, S.N. (2006), *J. Phys. Chem. Ref. Data* 35, 15–30. Hansen, C.M. (2007), *Hansen Solubility Parameters: A User's Handbook*, 2nd ed., CRC Press.
