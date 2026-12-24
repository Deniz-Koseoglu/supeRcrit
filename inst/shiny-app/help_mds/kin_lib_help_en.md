## Extraction Kinetics Model Library

This module fits several overall-extraction-curve (OEC) models to the same data, ranks them, quantifies the uncertainty of their parameters, fits several curves at once with shared parameters, and predicts the curve at a new pressure and temperature.

### Data

Paste or type the curve into the table, upload a CSV/Excel file, or load a bundled example (`sfex`). Choose the **abscissa** column (time in min, or the specific solvent amount *q* in kg/kg) and the **yield** column (any consistent unit). Untick *Cumulative Data* if each row holds the yield of one interval only.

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

Fitting is multi-start least squares (seeded random starts, bounded local searches, Levenberg–Marquardt polish), so results are reproducible. *Fix the asymptotic yield* holds *m*₀, *e*_lim or *y*_inf at a known extractable content.

### Ranking

With *n* points, *K* = *k* + 1 parameters and *SSE*: AIC = *n* ln(*SSE*/*n*) + 2*K*; AICc = AIC + 2*K*(*K*+1)/(*n*−*K*−1); BIC = *n* ln(*SSE*/*n*) + *K* ln *n*. **AICc** is recommended for typical short curves. Akaike weights *w*ᵢ = exp(−Δᵢ/2) / Σ exp(−Δⱼ/2) give the relative support of each model.

### Uncertainty

**Hessian**: asymptotic standard errors from the least-squares Jacobian, back-transformed (asymmetric intervals for log-scaled parameters). **Bootstrap**: residual resampling and refitting with percentile intervals (runs in chunks with a progress bar). Identifiability warnings appear when |*r*| > 0.95 between two parameters, when an interval spans a factor of 10 or more, or when an estimate sits on a search bound: fix a parameter (e.g. the asymptotic yield) or collect more data.

### Global fit

Add two or more curves (e.g. different P, T or particle sizes), choose the model and the **shared** parameters (e.g. *D*ₑ or *k*); the rest are fitted per curve. The extra-sum-of-squares **F-test** compares the shared model with separate fits: *p* > 0.05 means sharing is supported.

### Predict at new P/T

The run table holds the fitted parameters of each run with its P and T (fill it with *Fit Each Curve*, or paste values). Each parameter is described by a response surface in P and T (quadratic, interaction or linear; optionally on a log scale), and the curve is predicted at the new conditions (Mouahid et al., 2024). R², adjusted R² and the leave-one-out Q² judge each surface; predictions outside the range or convex hull of the runs are flagged as extrapolations.

### References

- Bartle, K.D. et al. (1990), *J. Supercrit. Fluids* 3, 143–149.
- Esquivel, M.M., Bernardo-Gil, M.G., King, M.B. (1999), *J. Supercrit. Fluids* 16, 43–58.
- Martinez, J. et al. (2003), *Ind. Eng. Chem. Res.* 42, 1057–1063.
- Mouahid, A. et al. (2024), *Processes* 12, 1865.
- Rodrigues, V.M. et al. (2002), *J. Supercrit. Fluids* 22, 21–36.
- Roy, B.C., Goto, M., Hirose, T. (1996), *Ind. Eng. Chem. Res.* 35, 607–612.
- Sovová, H. (2005), *J. Supercrit. Fluids* 33, 35–52.
- Zekovic, Z. et al. (2003), *Sep. Sci. Technol.* 38, 541–552.
