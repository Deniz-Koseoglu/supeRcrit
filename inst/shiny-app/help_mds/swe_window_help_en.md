## SWE Temperature Window

This module finds the subcritical water extraction (SWE) temperature and time that give the highest yield of a heat-sensitive target compound while keeping its degradation and the formation of by-products (e.g. HMF) within limits. It works in three steps: (1) fit extraction curves measured at several temperatures, (2) describe the rate constants with the Arrhenius equation, (3) search the temperature-time grid. It also gives the severity factor (log *R*₀) of the optimum or of a logged temperature profile, and the solubility of the target compound in subcritical water as a function of temperature.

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

Loading an example also sets the fit options of its source model. Duba (2015) fitted the plain two-site model (his Eq. 6.2, no degradation term) with the fast fraction F = 0.24 fixed for all conditions (Eq. 6.5, Table 6.2), so *duba1* and *duba2* load with *f* fixed at 0.24 and *k*d fixed at 0; for the other examples *f* and *k*d are fitted. After the fit, the published parameters are shown under the fitted ones for comparison. For *duba1* the published 80 and 120 °C sets do not describe the digitised curves well (AARD about 16% and 12%, against the reported 1.2%) and the fit returns roughly their *k*₁ values swapped, so this example is not a validation of Duba's table; for *duba2* the fitted *k*₂ agrees closely and *k*₁ within about 20%.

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

### Severity factor

The severity factor combines treatment temperature and time into one number (Overend & Chornet 1987):

$$R_0 = \int_0^t \exp\left(\frac{T(t) - T_{ref}}{\omega}\right)dt$$

with *t* in min, *T* in °C, *T*ref = 100 °C and ω = 14.75; it is reported as log *R*₀ (base 10). For an isothermal hold *R*₀ = *t*·exp[(*T* − 100)/14.75], e.g. 160 °C for 30 min gives log *R*₀ = 3.24. ω corresponds to an activation energy *E*a ≈ *R*·*T*ref²/ω (about 78 kJ/mol, derived from this linearisation; the sources give only ω and call 14.75 a typical activation energy of glycosidic bond cleavage); it was calibrated on lignocellulose hydrolysis, so another value can be entered for other reactions. When the liquor pH (measured at room temperature after the treatment) is entered, the **combined severity** CS = log *R*₀ − pH is reported as well (Chum et al. 1990).

- **Window optimum.** log *R*₀ (and CS) of the optimum are shown with the window results. With *Include heat-up and cool-down ramps* the ramps are added to the hold: linear ramps are integrated exactly; a first-order lag follows *T* = *T*₂ − (*T*₂ − *T*₁)·e^(−*s*/τ) and ends within 1 °C of its target. Both ramp shapes are modelling choices, not taken from a source (published profiles are usually treated as piecewise linear); a measured log is best entered as a logged profile. The **equivalent isothermal time** is the hold time at the set-point that alone gives the same *R*₀.
- **Iso-severity lines.** Dotted cyan lines on the operating-window plot join temperature-time combinations of equal log *R*₀ (including the ramps when enabled): *t* = [10^(log *R*₀) − *R*₀,ramps]/exp[(*T* − 100)/ω]. Enter levels (comma-separated) or leave the field empty for automatic levels.
- **Logged profile.** Paste or upload a reactor log (first column time, second temperature in the displayed unit). *R*₀ is integrated exactly between the points for a linear temperature change, and the Severity tab shows the profile, the cumulative log *R*₀ and the equivalent time at the highest temperature. A logged profile takes precedence over the window optimum.
- **Example log.** *Load Example* fills the table with the laboratory-scale run of Alonso-Riaño et al. (2023) (subcritical water treatment of brewer's spent grain): 100 → 174 °C in 9.04 min, 45 min at 174 °C, 174 → 100 °C in 61.87 min, as linear segments built from the durations stated with their Eq. (5) (their Fig. 3 was not digitised). It gives log *R*₀ = 3.95 (*R*₀ = 8912 min, equivalent to 59.0 min at 174 °C); the hold alone gives 3.83, the value reported for the laboratory scale (22 min at 171 °C at pilot scale: 3.43). The paper's three-stage value of 7.47 cannot be reproduced: even 177 °C (174 + 3) for the whole 115.91 min gives only 4.33. No liquor pH is reported, so the combined severity is not shown; CS appears only when a pH is entered.

Severity compares treatments; it is not a kinetic model. Equal log *R*₀ means an equal extent of reaction only for reactions whose activation energy matches ω.

### Solubility in subcritical water

The solubility of organic compounds in water rises steeply with temperature. From the solubility *x*₀ (mole fraction) at an ambient temperature *T*₀ (in K, like *T*):

- **Miller** et al. (1998), sparingly soluble **crystalline solids** (PAHs, carbazole; 298–498 K) — not for liquid solutes such as terpenes or BTEX, for which C = 15 over-predicts 25–100-fold at 200 °C (see *Solute state* below):

$$\ln x(T) = \frac{T_0}{T}\ln x_0 + C\left(\frac{T}{T_0}-1\right)^3,\qquad C = 15$$

- **Srinivas** et al. (2010), phenolics (gallic acid, protocatechuic acid, catechin; 298–416 K):

$$\ln x(T) = \frac{T_0}{T}\ln x_0 + C\left(1-\frac{T_0}{T}\right),\qquad C = 11$$

The forms and constants are those compiled by Yabalak et al. (2023). **Accuracy.** Against the anthracene data of Karásek et al. (2006), C = 15 is within 1.7-fold (fitted C = 14.4). C = 11 is one constant for three compounds: fitted to the Srinivas et al. (2010) data one compound at a time (read per kg water, *x*₀ fixed at 298.75 K), gallic acid gives C = 11.1 ± 0.3 (C = 11 within 1.3-fold), protocatechuic acid 6.5 ± 0.4 (C = 11 over-predicts up to 3.1-fold) and catechin 12.9 ± 1.1 (C = 11 under-predicts up to about 2.4-fold); a joint fit gives about 10.2. For other phenolics expect up to about 3-fold error, and fit C when measured data exist.

**Solute state.** The cubic term was fitted to crystalline solids, whose solubility rises steeply partly through their melting (fusion) contribution. Solutes that are liquid at *T*₀ (alkylbenzenes, alkanes, terpene hydrocarbons such as limonene and *p*-cymene, carvone, 1,8-cineole, eugenol ...) rise much less: with C = 15 measured liquid solubilities are over-predicted about 3–5-fold at 100 °C, 7–9-fold at 150 °C and 25–100-fold at 200 °C (Mathis et al. 2004; Miller & Hawthorne 2000a, 2000b), and the minimum water-to-feed ratio is under-estimated by the same factor. Select **Liquid** as the solute state: C is then set to 0, i.e. ln *x*(*T*) = (*T*₀/*T*) ln *x*₀ (the simpler estimate listed by Yabalak et al. 2023 for Miller et al. 1998), which over-predicts the same data by a factor of about 1.2–3.6 (4.9 for tetraethyltin). Better, fit C to measured points: the alkylbenzenes of Mathis et al. give C ≈ −4. A note is shown when a liquid solute is used with C > 0. Two other class forms of the review are not included: the liquid-organics model of Mathis et al. (its eq. 11), which as printed does not return *x*₀ at *T*₀, and the organic-acid form of Kayan et al. (eq. 12), which as printed does not reproduce its benzoic acid data; the original papers could not be checked.

Results are given as mole fraction, g per kg water (*w* = 1000·(*M*/*M*w)·*x*/(1 − *x*)) and g/L (per litre of water at *T*, density from IAPWS-95). An ambient solubility in g/L or mg/L is converted the same way (molar mass needed); one in **g/kg water** needs no density. Literature g/L values for hot water often refer to the volume of water at ambient temperature rather than to the solution at *T*: Srinivas et al. (2010) report up to 2870 g/L for gallic acid at 142.7 °C, more than any solution can hold. Read per kg water this gives *x* = 0.233, the value tabulated by Yabalak et al. (2023); read per litre of water at *T* it gives about 6% more. Enter such data as g/kg water. With the solute content of the feed (mg/g), the **minimum water-to-feed ratio** S/F = content/solubility (kg water per kg feed) is the least water that could dissolve all of the solute at saturation: a lower bound for a solubility-limited extraction.

**Fitting C.** Enter solubilities measured in hot water (temperature, and solubility in the unit of the ambient value) and press *Fit C*; tick the box to fit the ambient solubility as well. Both correlations are linear in ln *x*₀ and *C*, so the fit is a linear least-squares regression on ln *x*. With the ambient solubility held fixed, a point at *T*₀ carries no information on C.

**Examples.** *Load Example* sets the ambient value, the correlation, a temperature range bracketing the data and, except for chrysene, measured points for *Fit C*; the source is shown under the table and with the results. The points are those deposited for the papers in the NIST TRC ThermoML archive (the papers' own tables were not seen). They are bundled with the package, together with further crystalline aromatics (Karásek et al. 2006, 2009) and the liquid alkylbenzenes of Mathis et al. (2004), in *extdata/examples/swe_water_solubility_measured.csv*.

- **Anthracene**: *x*₀ = 8.1·10⁻⁹ at 25 °C (Miller et al. 1998, as tabulated by Yabalak et al. 2023) and 10 mole fractions measured at 40–210 °C and 3.9–7.7 MPa (Karásek, Planeta & Roth 2006). *Fit C* gives 14.4 ± 1.0 (published 15).
- **Gallic acid, protocatechuic acid, (+)-catechin**: solubilities at 25.6–142.7 °C (*T*₀ = 298.75 K) of Srinivas et al. (2010), deposited as g/L of water and loaded as g/kg water. *Fit C* gives 11.1, 6.5 and 12.9.
- **Chrysene**: ambient value only (Miller et al. 1998, via Yabalak et al. 2023). No measured table is available here; the review gives only the end points of a 298–498 K range, without the temperature of the upper value.

**Applicability.** The correlations describe neutral solutes in pure water. Ionisable acids and bases (pH-dependent), glycosides and sugars lie outside their basis, and values above 498 K (Miller), 416 K (Srinivas) or, for liquid solutes, 473 K are extrapolations; such cases are flagged. Solubility rises with temperature, but so does degradation: read the solubility together with the operating window and the severity.

### References

Hawthorne, S.B. et al. (2002), two-site desorption model (see the Two-Site Desorption help). Uematsu, M., Franck, E.U. (1980), *J. Phys. Chem. Ref. Data* 9, 1291–1306. Bandura, A.V., Lvov, S.N. (2006), *J. Phys. Chem. Ref. Data* 35, 15–30. Hansen, C.M. (2007), *Hansen Solubility Parameters: A User's Handbook*, 2nd ed., CRC Press.

Overend, R.P., Chornet, E. (1987), *Phil. Trans. R. Soc. Lond. A* 321, 523–536. Chum, H.L., Johnson, D.K., Black, S.K., Overend, R.P. (1990), *Appl. Biochem. Biotechnol.* 24–25, 1–14. Pedersen, M., Meyer, A.S. (2010), *New Biotechnol.* 27, 739–750. Ruiz, H.A. et al. (2021), *Bioresour. Technol.* 342, 125961. Miller, D.J., Hawthorne, S.B., Gizir, A.M., Clifford, A.A. (1998), *J. Chem. Eng. Data* 43, 1043–1047. Miller, D.J., Hawthorne, S.B. (2000a), *J. Chem. Eng. Data* 45, 78–81. Miller, D.J., Hawthorne, S.B. (2000b), *J. Chem. Eng. Data* 45, 315–318. Mathis, J., Gizir, A.M., Yang, Y. (2004), *J. Chem. Eng. Data* 49, 1269–1272. Karásek, P., Planeta, J., Roth, M. (2006), *J. Chem. Eng. Data* 51, 616–622; (2009), *J. Chem. Eng. Data* 54, 1457–1461. Srinivas, K., King, J.W., Howard, L.R., Monrad, J.K. (2010), *J. Chem. Eng. Data* 55, 3101–3108. Yabalak, E., Akay, S., Kayan, B., Gizir, A.M., Yang, Y. (2023), *Molecules* 28, 1000.

Alonso-Riaño, P., Ramos, C., Trigueros, E., Beltrán, S., Sanz, M.T. (2023), *Ind. Crops Prod.* 191, 115927. Duba, K.S. (2015), *Supercritical Technologies for the Valorization of Wine Industry By-Products*, PhD thesis, University of Trento.
