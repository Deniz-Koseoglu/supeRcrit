## Design of Experiments (DOE) — Design Generation

This module generates experimental designs for systematic investigation of process parameters. The generated design matrix specifies the experimental conditions for each run, which can then be executed in the laboratory and analyzed in the DOE Analysis module.

### Available Design Types

**Box-Behnken Design (BBD)** is a response surface design that requires 3–4 factors. It uses three levels per factor and does not include corner points, making it efficient when extreme factor combinations should be avoided.

**Central Composite Design (CCD)** is a response surface design supporting 2–4 factors. Two variants are available: Circumscribed (CCC) extends star points beyond the factor range (±1.414, creating 5 levels), while Face-Centered (CCF) places star points at the factor faces (±1.0, creating 3 levels).

**Full Factorial Design (FFD)** explores all possible combinations of factor levels. Supports 2–5 factors at 2 levels or 2–3 factors at 3 levels. Three-level designs include 3 center points by default.

**Fractional Factorial Design (FrFD)** is a subset of the full factorial that requires fewer runs while maintaining the ability to estimate main effects. Supports 3–5 factors with configurable fractionation and aliasing.

**Taguchi Method (TM)** uses orthogonal arrays for robust parameter design with 3–5 factors at 2–4 levels. Focuses on minimizing variation rather than optimizing the mean response.

### Center Points

Additional center points can be added to any design to help detect curvature (non-linear effects) and estimate pure experimental error. These are runs performed at the midpoint of all factor ranges.

### Mixture Designs (simplex)

For blends whose component proportions always sum to 1 (e.g. co-solvent or solvent mixtures). **Simplex-lattice** {q, m} designs use all blends whose proportions are multiples of 1/m (degree 2 supports a quadratic Scheffé model); **simplex-centroid** designs blend every subset of components in equal proportions. Optional **axial check points** (halfway between the overall centroid and each pure component) and the **overall centroid** test the model. Lower bounds are handled with **L-pseudocomponents** (the coded columns hold pseudocomponent proportions, the uncoded columns the real proportions); upper bounds that cut the simplex switch to an **extreme-vertices** design (McLean & Anderson, 1966). Mixture experiments are analysed with Scheffé models (no intercept) in the **Mixture (Scheffé)** mode of the DOE Analysis module (or with `doe_mixture_fit()`, `doe_mixture_plot()`, `doe_mixture_trace()` and `doe_mixture_optimum()` in R).

### D-optimal Designs

Selects the requested number of runs from a candidate grid so that the chosen model (linear, interaction or quadratic) is estimated as precisely as possible (maximum |X'X|, modified Fedorov exchange with 10 random starts). A **linear constraint** a·X + b·Y ≤ c (or ≥ c) in real units removes infeasible or unsafe regions, e.g. high-pressure/high-temperature corners. At least as many runs as model parameters are needed; about 5 more are recommended. The D-efficiency is reported with the design.

### Hard-to-Change Factors

Ticking **Order runs for hard-to-change factors** groups runs that share the level of the selected factor(s) (e.g. extraction temperature) into consecutive **whole plots**; whole plots and the runs inside them are randomised, and an optional maximum whole-plot size forces more frequent resets. This restricted randomisation makes the experiment a **split-plot** design: effects of hard-to-change factors have larger whole-plot error. No REML split-plot analysis is provided, so treat their p-values with caution.

### Augment Design

Sequential experimentation on the current or a saved design: a **fold-over** (all factors, or one factor) of a two-level (fractional) factorial de-aliases main effects or one factor and its interactions (the fold-over of a 2^(3-1) design gives the full 2^3); **axial (star) points** (rotatable, face-centred or spherical alpha) plus centre points turn a two-level factorial into a central composite design; **extra centre points** add pure error. The added runs form a new **Block**, which the DOE Analysis module includes as a fixed effect.

### Evaluate Design

Before running experiments, the **Evaluate Design** tab shows, for a chosen model, the **variance inflation factors** (1 = orthogonal, above 10 = strong multicollinearity), the **leverage** of each run, the **D-, A- and G-efficiencies**, the **condition number**, any **aliased (inestimable) terms**, and a **Fraction of Design Space (FDS)** plot of the scaled prediction variance (flatter and lower is better). These results are included in the PDF and CSV exports.

### Categorical Factors

For **full factorial** and **D-optimal** designs a factor can be marked **Categorical** (e.g. co-solvent type, raw-material origin, extractor) and given level names separated by commas instead of a numeric range. Full factorial designs need as many names as design levels (2 or 3); D-optimal designs support two-level categorical factors. The coded column keeps the coded levels (−1/+1 or −1/0/+1) and the uncoded column holds the level names. In a two-level design with centre points the centre runs are split between the two levels, so the centre of the numeric factors is replicated at both levels. The DOE Analysis module detects the text levels and fits the factor with effect contrasts (see its help).

### References

**NIST/SEMATECH** (2012), *e-Handbook of Statistical Methods*. [DOI](https://doi.org/10.18434/M32189)

**Weese, M.L., Ramsey, P.J., Montgomery, D.C.** (2025), 'Response Surface Methodology: Past, Present, and Future Perspectives', *Applied System Innovation* **8** (4), article 99. [DOI](https://doi.org/10.3390/asi8040099)

**McLean, R.A., Anderson, V.L.** (1966), 'Extreme vertices design of mixture experiments', *Technometrics* **8** (3), pp. 447-454.

**Cornell, J.A.** (2002), *Experiments with Mixtures*, 3rd ed., Wiley, New York.

**Cook, R.D., Nachtsheim, C.J.** (1980), 'A comparison of algorithms for constructing exact D-optimal designs', *Technometrics* **22** (3), pp. 315-324.

**Zahran, A., Anderson-Cook, C.M., Myers, R.H.** (2003), 'Fraction of design space to assess prediction capability of response surface designs', *Journal of Quality Technology* **35** (4), pp. 377-386.

**Jones, B., Nachtsheim, C.J.** (2009), 'Split-plot designs: what, why, and how', *Journal of Quality Technology* **41** (4), pp. 340-361.
