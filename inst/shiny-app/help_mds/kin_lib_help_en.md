## Extraction Kinetics Model Library

This module fits several overall-extraction-curve (OEC) models to the same data, ranks them, quantifies the uncertainty of their parameters, fits several curves at once with shared parameters, predicts the curve at a new pressure and temperature, and tests whether runs at different flow rates are controlled by partition/solubility (scale up on S/F) or by kinetics (scale up on time).

### Data

Paste or type the curve into the table, upload a CSV/Excel file, or load a bundled example (`sfex`). Choose the **abscissa** column (time in min, or the specific solvent amount *q* in kg/kg) and the **yield** column (any consistent unit). Untick *Cumulative Data* if each row holds the yield of one interval only. The **kim120** example is a subcritical-water curve (hesperidin, 120 °C) that validates the K_D model against its published value (see *Partition models*).

### Models

| Model | Equation |
|---|---|
| Logistic (Martinez et al., 2003) | *e* = *m*₀ (1 − e^(−*bx*)) / (1 + e^(*b*(*t*ₘ − *x*))) |
| Hyperbolic (Esquivel et al., 1999) | *e* = *e*_lim *x* / (*b* + *x*) |
| Single exponential (Zekovic et al., 2003) | *e* = *e*_lim (1 − e^(−*kx*)) |
| Parallel kinetic model (Patricelli et al., 1979) | *e* = *e*_w (1 − e^(−*k*_w *x*)) + *e*_d (1 − e^(−*k*_d *x*)) |
| Three-line spline (Rodrigues et al., 2002) | CER, FER and diffusion-controlled straight lines with breakpoints *x*₁, *x*₂ |
| Hot-ball diffusion (Bartle et al., 1990) | Crank's sphere solution with effective diffusivity *D*ₑ (m²/s); needs the particle diameter |
| Shrinking core (Roy, Goto & Hirose, 1996) | Bed model with shell diffusion *D*ₑ and film coefficient *k*_f; needs bed geometry, flow, solubility, *x*₀ and porosity. Slow: 20–50 s per fit |
| Partition BIC, plug flow (after Sovová, 2005) | Broken cells (fraction *G* of *x*_u) in local equilibrium with the solvent, *y* = min(*y*_s, *K x*_b) (continuous limit of Sovová's isotherm), swept out by a sharp front at *q* = 1/*K* + *γ*; intact cells release their solute first-order (*k*_i) from the start. Parameters *x*_u, *G*, *K* (kg feed/kg solvent), *k*_i |
| Partition BIC, ideal mixing (after Sovová, 2005) | The same in a well-mixed extractor; without intact cells and solubility limit *e* = *x*_u (1 − e^(−*Kq*/(1 + *γK*))) (Sovová et al., 2016) |
| Partition coefficient K_D (Kubátová et al., 2002) | Thermodynamic elution, published stepwise form (default): per collected fraction *S*_b/*S*₀ = *S*_a/*S*₀ + (1 − *S*_a/*S*₀) / (1 + *K*_D/(*q*_b − *q*_a)); continuous limit *e* = *S*₀ (1 − e^(−*q*/*K*_D)) |

Fitting is multi-start least squares (seeded random starts, bounded local searches, Levenberg–Marquardt polish), so results are reproducible. *Fix the asymptotic yield* holds *m*₀, *e*_lim, *y*_inf, *x*_u or *S*₀ at a known extractable content.

**Partition models.** They accept either abscissa. With a time abscissa they need the solvent flow and the loaded mass (Model Constants → Partition models): *q* = flow × time / mass. *γ* is the mass of solvent held in the bed per unit feed mass (0 neglects it; the fitted *K* is then the apparent *K*/(1 + *γK*)).

- *Sovová-type models.* They use the continuous limit *x*_t = *y*_s/*K* of the discontinuous equilibrium of Sovová (2005, Eq. 6) and Sovová et al. (2016, Eq. 4), so only the extraction-curve Types A (solubility-limited start) and D (pure partition) are represented; Types B and C (washout of dissolved solute) are not. The intact cells release their solute first-order from the start, a simplification of Sovová's flux *k*_s*a*_s*ρ*_s(*x*₂ − *x*₁): *G*, *k*_i (and, for solubility-limited data, *K*) are effective parameters, not Sovová's grinding efficiency *r* and *k*_s*a*_s. *K* refers to the broken-cell solute per kg feed; on the insoluble-solid basis of Sovová (2005) it is about *GK* (derived `K_2005`).
- *Seed oils and essential oils.* Seed oils are solubility limited (Type A): give the solubility limit *y*_s (yield units per unit of *q*), e.g. from the initial slope; loading the dimic example sets it to about 1.12 % per kg/kg. Without *y*_s the model is pure partition (Type D, e.g. essential oils); fitted to a seed oil, *K* is only apparent. In plug flow with a saturated start *G* and *K* are only jointly identifiable.
- *Fluid-film resistance* is neglected (Θ_e = 0). This holds for Θ_e = ε/(*k*_f *a*₀ *t*_r) < 0.2 with free solute in plug flow, but only below 0.02 for partition-controlled solute (Sovová, 2005); otherwise *K* and *y*_s are apparent, flow-dependent values (*K*/(1 + Θ_e) for ideal mixing) and must not be used to scale up at another superficial velocity.
- *K_D model (Kubátová et al., 2002).* The default **stepwise** form is the published one: each collected fraction equilibrates with the sample, and the fraction boundaries are the data points (or *Fraction boundaries*); beyond the last boundary the collection continues with fractions of the size of the last one. The continuous form gives a *K*_D larger by about half a fraction (Δ*q*/2). Published *K*_D values are fitted with *S*₀ fixed at the measured content: enter **S0 known**; with *S*₀ free, *S*₀ absorbs the slowly extracted part and *K*_D is not comparable (a note is shown). The messages state the *S*₀ and the fraction boundaries taken from these inputs; loading a data file, *Clear* or a Regime Test example empties both (some examples fill them). *K*_D is on a mass basis: for subcritical water enter the **mass** flow, mL/min × water density at *T* and *P* (the subcritical-water examples do this); a volume flow gives *K*_D in mL/g, 4–11 % higher. Validation: the **kim120** example (hesperidin, 120 °C, 1.5 mL/min, 1.0 g, *S*₀ = 50 027 µg/g) gives *K*_D ≈ 62.6, against 62.2 ± 2.6 published (Kim & Lim, 2020, Table 1).
- *K*_D (matrix/fluid) equals 1/*K* (fluid/matrix) when *G* = 1 and *γ* = 0 (continuous form).

### Ranking

With *n* points, *K* = *k* + 1 parameters and *SSE*: AIC = *n* ln(*SSE*/*n*) + 2*K*; AICc = AIC + 2*K*(*K*+1)/(*n*−*K*−1); BIC = *n* ln(*SSE*/*n*) + *K* ln *n*. **AICc** is recommended for typical short curves. Akaike weights *w*ᵢ = exp(−Δᵢ/2) / Σ exp(−Δⱼ/2) give the relative support of each model.

### Uncertainty

**Hessian**: asymptotic standard errors from the least-squares Jacobian, back-transformed (asymmetric intervals for log-scaled parameters). **Bootstrap**: residual resampling and refitting with percentile intervals (runs in chunks with a progress bar). Identifiability warnings appear when |*r*| > 0.95 between two parameters, when an interval spans a factor of 10 or more, or when an estimate sits on a search bound: fix a parameter (e.g. the asymptotic yield) or collect more data.

### Global fit

Add two or more curves (e.g. different P, T or particle sizes), choose the model and the **shared** parameters (e.g. *D*ₑ or *k*); the rest are fitted per curve. The extra-sum-of-squares **F-test** compares the shared model with separate fits: *p* > 0.05 means sharing is supported. For the K_D model with *S0 known*, *S*₀ is fixed for every curve, so sharing *K*_D tests the literature criterion of a single *K*_D at all flows. The subcritical-water examples also fill each curve's mass flow and loaded mass (Regime Test table) and, for kim and jamaludin2, the known *S*₀; jamaludin1/2 set the 2.5-min fraction boundaries. The abidin example comes from a batch (static) reactor, to which the flow-through partition models do not apply.

### Regime test (two flow rates)

Run the same material at two or more solvent flow rates (ideally differing by a factor of 2 or more), store the curves in the Global Fit tab (or load an example) and enter each run's flow rate and loaded mass. Examples: **vasquez** (measured; anthraquinones, 1 g, 3/5/7 mL/min, Barrera Vázquez et al., 2015: mixed) and **jamaludin2021** (scopoletin, 2 g, 140 °C, 1/2/3 mL/min; *regenerated from the published fit parameters* of Jamaludin et al., 2021, not measured points: partition); flows are entered as mass flows. The curves are plotted against the solvent-to-feed ratio *S/F* = flow × time / mass and against time; on each abscissa one common curve (all parameters shared) is fitted and compared with separate fits of each run by the extra-sum-of-squares **F-test**.

- **Partition / solubility controlled**: the curves superimpose on *S/F* only, so the yield follows the solvent amount (thermodynamic elution; Kubátová et al., 2002). Scale up at **constant S/F** (Scale-up module).
- **Kinetically controlled**: the curves superimpose on time only (internal diffusion or desorption). Scale up at **constant residence (extraction) time** with the same particle size; a higher flow mostly wastes solvent.
- **Mixed**: neither superimposes (e.g. a solubility-limited first period followed by slow diffusion); fit a Sovová partition model to the runs.
- **Inconclusive**: both superimpose equally well, or the flows are too similar.

Points at the origin are excluded from the F-tests. The F-tests and the ratio thresholds are conventions of this module, and the errors of cumulative yields are autocorrelated (the p-values are anti-conservative); the literature criterion is a *K*_D that stays the same at every flow (Global Fit, K_D model, *K*_D shared, *S0 known*). Some authors attribute an *S/F* superposition to external mass transfer rather than to partition (Jamaludin et al., 2021). **Dead volume**: a void volume between the cell and the collector delays each curve by dead volume / flow in time but by a constant in *S/F*, which biases the verdict towards partition; enter it to shift the curves (Kubátová et al., 2002). The Regime Test examples fill *S0 known* with the published content (24 mg/g, Barrera Vázquez et al., 2015; 533.4 µg/g, Jamaludin et al., 2021). *Fraction boundaries* accept spaces, semicolons or ", " as separators and decimal commas ("2,5 5 7,5").

The ratio SSE(time)/SSE(*S/F*) of the two common fits decides when both or neither superposition is accepted (*Preference ratio*, *Decisive ratio*); the overlap RMS is a model-free check. The initial slopes *de*/*d*(*S/F*) follow Sovová's two-residence-time check: equal slopes (*n* ≈ 0 in *de*/*dq* ∝ *q*′^(−*n*)) mean the first extract leaves the bed saturated and the slope is the apparent solubility; *n* ≈ 1 means a time-controlled first period. When the slopes decrease with the flow, the intercept of 1/slope against *q*′ gives the solubility extrapolated to zero flow (ideal mixing, flow-independent mass-transfer time; Sovová et al., 2016). If *q*′ was varied through the flow, a film coefficient rising with the flow biases it low and plug flow biases it high (up to 2×); vary the charge rather than the flow (Sovová, 2005). Equal slopes obtained by changing the flow do not prove saturation either. The flows and masses of this tab are also used by the Global Fit and P/T tabs for the partition models.

### Predict at new P/T

The run table holds the fitted parameters of each run with its P and T (fill it with *Fit Each Curve*, or paste values). Each parameter is described by a response surface in P and T (quadratic, interaction or linear; optionally on a log scale), and the curve is predicted at the new conditions (Mouahid et al., 2024). R², adjusted R² and the leave-one-out Q² judge each surface; predictions outside the range or convex hull of the runs are flagged as extrapolations. For the K_D model the predicted stepwise curve uses the fraction boundaries (sampling points) of the stored curves, continued at the last fraction size beyond them; the flow and mass are those under Model Constants. Without stored curves and without *Fraction boundaries* (e.g. a run table pasted from the literature) the continuous form is used and a note says so: published (stepwise) *K*_D values then predict too fast an extraction, so enter the fraction boundaries.

### References

- Barrera Vázquez, M.F. et al. (2015), *J. Supercrit. Fluids* 101, 170–175.
- Bartle, K.D. et al. (1990), *J. Supercrit. Fluids* 3, 143–149.
- Coelho, J.P. et al. (2012), *Molecules* 17, 10550–10573.
- Dimić et al. (2021), *Foods* 10, 1513.
- Esquivel, M.M., Bernardo-Gil, M.G., King, M.B. (1999), *J. Supercrit. Fluids* 16, 43–58.
- Haghighi Asl, A., Khajenoori, M. (2013), Subcritical water extraction, in *Mass Transfer – Advances in Sustainable Energy and Environment Oriented Numerical Modeling*, InTech, doi:10.5772/54993.
- Jamaludin, R., Kim, D.-S., Salleh, L.M., Lim, S.-B. (2021), *Foods* 10, 2260.
- Kim, D.-S. (2020), PhD thesis, Jeju National University.
- Kim, D.-S., Lim, S.-B. (2020), *Sep. Purif. Technol.* 250, 117259.
- Kubátová, A., Jansen, B., Vaudoisot, J.-F., Hawthorne, S.B. (2002), *J. Chromatogr. A* 975, 175–188.
- Martinez, J. et al. (2003), *Ind. Eng. Chem. Res.* 42, 1057–1063.
- Mouahid, A. et al. (2024), *Processes* 12, 1865.
- Rizza (2014), MSc thesis, Università degli Studi di Padova.
- Rodrigues, V.M. et al. (2002), *J. Supercrit. Fluids* 22, 21–36.
- Roy, B.C., Goto, M., Hirose, T. (1996), *Ind. Eng. Chem. Res.* 35, 607–612.
- Sovová, H. (2005), *J. Supercrit. Fluids* 33, 35–52.
- Sovová, H. (2012), *J. Supercrit. Fluids* 66, 73–79.
- Sovová, H. (2012), *Am. J. Anal. Chem.* 3, 958–965.
- Sovová, H., Nobre, B.P., Palavra, A. (2016), *Materials* 9, 423.
- Zekovic, Z. et al. (2003), *Sep. Sci. Technol.* 38, 541–552.
