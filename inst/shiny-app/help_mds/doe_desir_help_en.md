## DOE Desirability Optimization

This module performs multi-response optimization using the **Derringer-Suich desirability function** approach (**Derringer & Suich, 1980**). It finds factor settings that simultaneously satisfy objectives for multiple response variables from previously analyzed DOE models.

### Workflow

**1. Select Analyses:** Choose one or more saved DOE Analysis results. Each analysis provides a fitted model for one response variable.

**2. Configure Desirability Settings:** For each response, set the objective (maximize, minimize, or target a specific value), the acceptable range (low and high limits), the shape weights and the importance (1–5). These define the individual desirability functions.

**3. Set Factor Ranges:** Define the search space for each factor. Use the default design ranges or specify custom ranges.

**4. Run Optimization:** The optimizer searches for factor settings that maximize the **overall desirability** *D*, defined as the weighted geometric mean of individual desirabilities:

$$D = \left(\prod_{i=1}^{n} d_i^{w_i}\right)^{1/\sum w_i}$$

where *d*ᵢ is the individual desirability (0–1) and *w*ᵢ is the importance of the *i*-th response.

**5. Results:** Optimal factor settings, predicted responses, individual and overall desirability values, contour plots, and optionally k-medoids clustering of solutions.

### Importance

Each response has an **Importance** from 1 (least) to 5 (most important). It is the exponent *w*ᵢ in the weighted geometric mean above, so a more important response pulls the compromise towards its own goal. Equal importances (the default) give the ordinary geometric mean, D = (d₁ × d₂ × … × dₙ)^(1/n). Importance is different from the lower/upper **weights**, which change the shape (curvature) of each individual desirability function.

### Cost objective

The **Cost objective** panel adds the **specific cost of manufacturing** (cost per kg of extract, as computed in **Cost Analysis**) as one more desirability term, so that the optimum balances yield and quality against cost.

1. In **Cost Analysis**, set up the process and choose **Export ▸ Send settings to DoE Desirability**. The current inputs (exactly what *Calculate* would use) are sent here and the module opens; the panel shows where they came from.
2. **Map each DoE factor** to the cost input it changes: pressure, temperature, extraction time, main solvent flow, co-solvent flow, changeover time or loading (guessed from the factor names). The factor must be in the same units as the Cost Analysis input. Inputs that are not mapped keep their Cost Analysis values.
3. Choose the **yield response** (its model predicts the yield at every setting; use the same unit as in Cost Analysis) or keep the fixed yield from Cost Analysis.
4. The cost is **minimised**: full desirability at or below the **lower limit**, none at or above the **upper limit**. Both limits default to the lowest and highest cost found in a quick scan of the design region (**Scan cost range** repeats it). Set its **Importance** like any response.

The results then list the predicted specific cost of every solution, the overall desirability includes the cost term, and the **Overlay / Sweet spot** tab shows a contour of the specific cost. The cost is recomputed with a fast vectorised copy of the Cost Analysis equations (checked against the full calculation when the run starts). Factors left out of every model are not optimised and are held at the centre of their range.

### Categorical factors

When the analyses contain **categorical factors** (e.g. co-solvent type or raw-material origin), every **combination of their levels** is optimised separately: each model is fixed at the combination (its categorical effects are folded into the numeric terms) and the numeric factors are optimised as usual. A factor shared by several responses always takes the same level in all of them. The **Optimization Results** tab lists the best solution of every level combination (ranked by overall desirability) and shows the levels as extra columns of the solution tables; the categorical factors need no range. On the **Overlay / Sweet spot** tab, choose the level of each categorical factor (default: the level of the best solution); the other numeric factors are held at the optimum of that combination.

Saved **mixture** and **Taguchi** analyses are not listed here: desirability optimisation uses response-surface / factorial analyses.

### References

**Cardoso, R.P., da Motta Reis, J.S., Silva, D.E.W., de Barros, J.G.M., Sampaio, N.A.S.** (2023), 'How to perform a simultaneous optimization with several response variables', *Management and Administrative Professional Review* **14** (1), pp. 564-578. [DOI](http://dx.doi.org/10.7769/gesec.v14i1.1536)

**Cojocaru, C., Khayet, M., Zakrzewska-Trznadel, G., Jaworska, A.** (2009), 'Modeling and multi-response optimization of pervaporation of organic aqueous solutions using desirability function approach', *Journal of Hazardous Materials* **167**, pp. 52-63. [DOI](http://dx.doi.org/10.1016/j.jhazmat.2008.12.078)

**Derringer, G., Suich, R.** (1980), 'Simultaneous Optimization of Several Response Variables', *Journal of Quality Technology* **12** (4), pp. 214-219. [DOI](https://doi.org/10.1080/00224065.1980.11980968)
