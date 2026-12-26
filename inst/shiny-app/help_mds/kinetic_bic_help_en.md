## Broken-and-Intact Cells (BIC) Kinetic Model

The BIC model (**Sovova, 2005**; **2012**; **2017**) describes supercritical fluid extraction kinetics by distinguishing two regions within raw material particles: **broken cells** where solute is easily accessible on the surface, and **intact cells** where solute must diffuse through the microporous matrix. The model was previously utilized by **Rizza (2014)** and many other authors.

### Extraction Regions

The Overall Extraction Curve (OEC) is divided into three sequential periods:

**1. Constant Extraction Rate (CER):** Solute is washed from broken cells by convective film diffusion. The rate is limited only by solubility — not by mass transfer. Typically 50–90% of lipophilic constituents are extracted here. The slope of a clearly linear CER region estimates apparent solubility *yₛ* and extraction rate, while the total yield fraction represents the extract portion in broken cells.

**2. Falling Extraction Rate (FER):** Film diffusion from broken cells progressively decreases while intraparticle diffusion from intact cells increases. Characterized by an exponential decrease in extraction rate.

**3. Diffusion-Controlled (DC):** Rate is exclusively limited by intraparticle diffusion from intact cells. The total extract yield is estimated from the asymptote.

### Model Types

**Simplified** (**Sovova, 2005**, Eqs. 55–57): a straight CER line of slope *yₛ*, then *e* = *xᵤ*[1 − *C*₁ exp(−*C*₂*q*)]. The curve is fitted only to the points after the CER (points *n* to *m*), as in the paper; *r* and *kₛaₛ* follow from *C*₁, *C*₂ and the crossing point *qₘ* (Eq. 57). At least 3 points after the CER are needed (4 when *cᵤ* is estimated). The Simplified model is always fitted first, so this applies to every model type.

**Complete** (3 regions: CER + FER + DC): the approximate analytical solution of the **Sovova (1994)** model, written as **Sovova (2005)**, Eqs. 58–59. After *kf* is fitted to the CER points, *r* and *kₛa₀* are fitted to the points after the CER with the whole three-period curve (each point with the CER, FER or DC expression that applies to it), so the fitted, plotted and scored curves are the same. With the published parameters, these equations reproduce the Sovova (1994) model curves of **Martinez & Martinez (2008)** for vetiver roots (their Tables 1 and 3). The 2-region variant (CER + DC) joins the CER and DC expressions at *qₛ* (Rizza, 2014). This is not the numerical "complete model" of Sovova (2005) with *n* mixers and extraction Types A–D, which is not implemented.

**Characteristic Times** (**Sovova, 2012**, Eq. 16): a straight CER line up to *t*′, then *e*′ = *cᵤ*[1 − (1 − *G*) exp(−(*t* − *t*′)/*tᵢ*)]. The end of the CER is tied to *G* and *θf*, *t*′ = *Gcᵤ*/(*yₛ*[1 − exp(−1/*θf*)]*q*′), both in the fit and in the plotted curve.

**Model assumptions.** All BIC model types assume plug flow of the solvent and a solubility-limited (free) solute: there is no solute–matrix interaction (no partition equilibrium). For a solute–matrix partition coefficient or an ideally mixed bed, use the partition BIC models (*Partition BIC, plug flow* and *Partition BIC, ideal mixing*) in the **Model Library**.

**Optimization aggregation** (Simplified and Complete models). Each fit is run with several robust estimators (MM, tau, CM, mtl), and each estimate is refined by bounded least squares. *AARD* keeps the candidate with the lowest AARD. *Mean* averages only the candidates that fit: those whose AARD is at most twice the lowest AARD, or the lowest AARD plus 1 percentage point if that is larger. Degenerate robust estimates are therefore not averaged in.

### Parameters

**Fitted by the model:** *r* is the grinding efficiency (fraction of broken cells, 0–1). *kₛaₛ* (Simplified model) is the product of the solid-phase mass transfer coefficient *kₛ* (m/s) and the specific area between intact and broken cells *aₛ* (1/m), in s⁻¹. The Complete model reports *kₛa₀* (s⁻¹), the solid-phase coefficient related to the whole particle surface *a₀* (Sovova, 1994), and *kₛaₛ,eq* = *kₛa₀*(1 − *r*), its equivalent *kₛaₛ* for comparison with the Simplified model (Sovova, 2005, p. 47). *kf* is the fluid-phase film mass transfer coefficient (m/s) and *kfa₀* is its product with *a₀* (s⁻¹). *θₑ* is the dimensionless external mass transfer parameter. *qₘ* is the relative solvent consumed at the CER endpoint (kg/kg). *tᵢ* is the characteristic time of the FER period (min).

**User-specified:** *cᵤ* is the maximum extractable fraction (0–1). *P* and *T* are extraction pressure and temperature. Material mass, moisture content, vessel dimensions (D, L), real density, and particle diameter define the extraction bed geometry. Flow rate and co-solvent fraction define solvent delivery. The *kₛaₛ* starting values are in s⁻¹; for the Complete model they are converted to *kₛa₀* = *kₛaₛ*/(1 − *r*).

**Calculated automatically:** Bed porosity *ε*, specific surface area *a₀* (1/m), CO₂-to-solid ratio *γ* (kg/kg), dry mass *N* (g), insoluble mass *Nₘ* (kg in the model output), solute-to-solid ratio *xᵤ* (kg/kg), and apparent solubility *yₛ* (g/g).

### Solvent residence time

The Model Summary also shows the residence time of the solvent in the bed, from the vessel dimensions, the bed porosity (from the apparent and real density) and the mean CO₂ flow of the fit:

$$\tau = \frac{\varepsilon \, V_{bed}}{Q_v}, \qquad V_{bed} = \frac{\pi D^2}{4} L$$

where *Q*v is the volumetric solvent flow at extraction conditions (CO₂ mass flow divided by the CO₂ density, plus the co-solvent volume when a co-solvent is used). It is informational: comparing *τ* between runs or scales shows whether the constant-residence-time scale-up criterion applies (see Scale-up).

### References

**Martinez, J., Martinez, J.M.** (2008), 'Fitting the Sovova's supercritical fluid extraction model by means of a global optimization tool', *Computers & Chemical Engineering* **32**, pp. 1735-1745. [DOI](https://doi.org/10.1016/j.compchemeng.2007.08.016)

**Rizza, C.S.** (2014), *Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae*, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.

**Sovova, H.** (1994), 'Rate of the vegetable oil extraction with supercritical CO2 - I. Modelling of extraction curves', *Chemical Engineering Science* **49** (3), pp. 409-414. [DOI](https://doi.org/10.1016/0009-2509(94)87012-8)

**Sovova, H.** (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', *The Journal of Supercritical Fluids* **33** (1), pp. 35-52. [DOI](https://doi.org/10.1016/j.supflu.2004.03.005)

**Sovova, H.** (2012), 'Steps of supercritical fluid extraction of natural products and their characteristic times', *The Journal of Supercritical Fluids* **66**, pp. 73-79. [DOI](https://doi.org/10.1016/j.supflu.2011.11.004)

**Sovova, H.** (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', *The Journal of Supercritical Fluids* **129**, pp. 3-8. [DOI](https://doi.org/10.1016/j.supflu.2017.02.014)
