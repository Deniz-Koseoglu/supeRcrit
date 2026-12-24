## DOE Analysis

This module builds, trims, and analyzes polynomial regression models from experimental design data. It supports first-order (screening), interaction, and second-order (response surface) models, with automatic or manual model simplification and canonical analysis for response optimization.

### Workflow

**1. Data Loading:** Import results from a saved DOE design or upload a CSV file with coded factors (capital letters A, B, C...), uncoded factors, a response column, and optionally a time/run order column.

**2. Model Building:** Fit a polynomial model of the selected order (linear, linear + interactions, or quadratic) to the response data. The initial model includes all possible terms for the chosen order.

**3. Model Trimming:** Remove insignificant terms using stepwise backward elimination (AIC-based), p-value cutoff, both methods sequentially, or keep the full model. The trimmed model retains only statistically significant effects.

**4. Model Diagnostics:** Examine ANOVA tables, R² and adjusted R², lack-of-fit tests, residual plots, and influence diagnostics to assess model adequacy.

**5. Optimization:** The fitted response surface is analyzed via canonical analysis to identify the stationary point (optimum) and characterize the surface shape (maximum, minimum, or saddle point). Direct numerical optimization is also performed to find factor settings that minimize or maximize the response.

### Sums of Squares, Box-Cox and Blocks

**ANOVA Sums of Squares:** Type I (sequential, default) sums of squares depend on the order of the terms unless the design is orthogonal. **Type II** tests each term after all terms that do not contain it (e.g. A after B and B², but not after A·B or A²), so it does not depend on term order (Langsrud, 2003). Both types agree for orthogonal, balanced designs. Coefficient t-tests and model trimming are not affected.

**Box-Cox Transformation:** with **Auto**, the power λ of the response transformation (y^λ − 1)/λ (ln y for λ = 0) is estimated by maximum profile likelihood for the initial model (Box & Cox, 1964). If λ = 1 lies inside the 95% confidence interval, the response is not transformed; otherwise the nearest convenient value (−1, −0.5, 0, 0.5, 2, …) inside the interval is used. The chosen and optimal λ are shown in the model summaries. Optimum responses, predictions and response surfaces are back-transformed to the original units; the desirability module optimises the back-transformed model. The response must be positive.

**Block Column:** runs carried out in separate blocks (days, raw-material batches, runs added by design augmentation) may differ systematically. The block column (Auto = a column named *Block*) is included as a fixed effect and removed from the response before the model terms are fitted; the residual degrees of freedom are reduced accordingly and predictions refer to the average block.

### Categorical Factors

Qualitative factors such as co-solvent type or raw-material origin are fitted with **sum-to-zero (effect) contrasts**: a factor with k levels uses k − 1 contrast columns, each coefficient **D[level]** is the deviation of that level from the average over all levels, and the first level's effect is minus their sum. The model contains their main effects and their interactions with the numeric (linear) factors, but no squared terms; all contrasts of a categorical term are kept or removed together during trimming. Factors whose level column holds text (e.g. *Ethanol*, *Water*) are selected automatically in **Categorical Factors**; numerically coded factors can be added there. The model summaries list the adjusted level means and the stationary point **for each level**; the traditional optimum is the best over all levels. On the **Response Surface** tab choose a level for every categorical factor. Designs without categorical factors are analysed exactly as before.

### Mixture Analysis (Scheffé)

Choose **Mixture (Scheffé)** in *Analysis Mode* (selected automatically when a saved mixture design, or data whose proportion columns sum to 1, is loaded), the **component columns** and the response. The **Scheffé model** is linear (pure-component effects), quadratic (plus binary blending terms for synergy or antagonism) or special cubic (plus ternary blending terms); **Auto** fits every model the design can estimate and keeps the one with the highest **predicted R²** (adjusted R² when PRESS is unavailable). There is no intercept, so R² uses the corrected total sum of squares; the ANOVA splits the model into linear, quadratic and cubic blending and separates lack of fit from pure error when blends are replicated (Cornell, 2002). Results: fit statistics, coefficients, ANOVA, a **ternary contour plot** (with 4 or more components, pick the three plotted components and hold the others at fixed proportions), a **trace (Cox) plot** that changes one component at a time from the centroid while the others keep their relative proportions (steep traces = influential components), and the **optimum blend** that maximises or minimises the predicted response within the component bounds (default: the range tested), with its 95% confidence interval. Everything is included in the PDF/CSV export.

### Taguchi S/N Analysis

Choose **Taguchi S/N** in *Analysis Mode* (selected automatically for saved Taguchi arrays), the factor columns and one column per **replicate response**. The signal-to-noise ratio of every run is computed for **larger-the-better** (−10 log10 mean(1/y²), e.g. yield), **smaller-the-better** (−10 log10 mean(y²), e.g. residual solvent) or **nominal-the-best** (10 log10 ȳ²/s², at least two replicates); a larger S/N is always better (Taguchi, 1987; Phadke, 1989). The **response table** gives the mean S/N of each level, the **delta** (range of the level means) and the **rank** of every factor; the main-effects plots show the S/N ratios and the mean responses. The **best level** of each factor maximises the mean S/N, and the S/N (and mean response) at this combination is predicted with the additive model η = η̄ + Σ(η̄best − η̄). The S/N ANOVA gives the percentage contribution of every factor. Confirm the predicted optimum with a verification run.

### Saving analyses

**Save** stores the current analysis in the session (and, optionally, as a file): response-surface / factorial, **mixture** and **Taguchi** results alike, and they are kept in project files. The Desirability module uses the response-surface / factorial analyses.

### References

**Kiratu, J., Raynie, D.E.** (2015), 'Aiding the Development of Extraction Procedures with Response Surface Methodology', *LCGC North America* **33** (7), pp. 104-111.

**NIST/SEMATECH** (2013), *Engineering Statistics Handbook*. [Link](https://www.itl.nist.gov/div898/handbook/index.htm)

**Sharif, K.M., Rahman, M.M., Azmir, J., Mohamed, A., Jahurul, M.H.A., Sahena, F., Zaidul, I.S.M.** (2014), 'Experimental design of supercritical fluid extraction – A review', *Journal of Food Engineering* **124**, pp. 105-116. [DOI](https://doi.org/10.1016/j.jfoodeng.2013.10.003)

**Yolmeh, M., Jafari, S.M.** (2017), 'Applications of Response Surface Methodology in the Food Industry Processes', *Food and Bioprocess Technology* **10**, pp. 413-433. [DOI](https://www.doi.org/10.1007/s11947-016-1855-2)

**Box, G.E.P., Cox, D.R.** (1964), 'An analysis of transformations', *Journal of the Royal Statistical Society B* **26** (2), pp. 211-252.

**Langsrud, O.** (2003), 'ANOVA for unbalanced data: Use Type II instead of Type III sums of squares', *Statistics and Computing* **13**, pp. 163-167.

**Cornell, J.A.** (2002), *Experiments with Mixtures: Designs, Models, and the Analysis of Mixture Data*, 3rd ed., Wiley, New York.

**Cox, D.R.** (1971), 'A note on polynomial response functions for mixtures', *Biometrika* **58** (1), pp. 155-159.

**Phadke, M.S.** (1989), *Quality Engineering Using Robust Design*, Prentice Hall, Englewood Cliffs.

**Taguchi, G.** (1987), *System of Experimental Design*, UNIPUB/Kraus, New York.
