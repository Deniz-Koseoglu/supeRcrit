## Bed Hydraulics

Checks how the solvent flows through a packed bed of ground raw material: superficial velocity, Reynolds number, **solvent residence time**, **pressure drop** (Ergun equation), the solvent **density drop** across the bed and whether the bed **lifts** (upflow) or is **compacted** (downflow). Works for supercritical CO₂, CO₂ + ethanol and liquid (subcritical) water.

### Inputs

- **Fluid**, inlet **pressure** and **temperature**: CO₂ density from Span-Wagner, viscosity from Fenghour et al. (1998); CO₂ + ethanol by mixing rules; water density from IAPWS-95 and viscosity from IAPWS 2008 (liquid only).
- **Mass flow** of CO₂ (or water) through one bed; with a co-solvent the ethanol is added on top.
- **Bed geometry**: inner diameter + bed length, bed volume + L/D, or charge mass + inner diameter + bed density.
- **Bed porosity** *ε*b: the **inter-particle** porosity used by the Ergun equation. Leave it empty to compute it from the bed density and the particle density.
- **Particle density** *ρ*p: the **envelope** density (dry particle mass per particle volume including the internal pores). Not the helium-pycnometer true density.
- **Solid density** *ρ*s (optional): the **true** (skeletal) density, e.g. from helium pycnometry, as reported in SFE scale-up studies (Prado et al. 2011, 2012).
- **Particle pores**: *Open* (default; milled plant material): the pores fill with solvent, and the buoyant bed weight follows from the solid density. *Closed*: the particle density entered is used as it is (an effective, solvent-filled density, or sealed pores); the del Valle et al. (2019) example uses it. The choice is listed in the results table and its exports.
- **Particle size** *d*p (volume-equivalent or sieve diameter), **sphericity** *φ* (1 for spheres) and the **flow direction**. Sphericities of milled plant material are not tabulated in the SFE literature, so values below 1 are an estimate; 1 gives the lowest pressure drop. For a Sauter (surface-volume) mean diameter use *φ* = 1, because that diameter already contains the particle shape.

### Densities and porosities

The bulk (bed) density *ρ*b, the envelope density *ρ*p and the solid density *ρ*s give the inter-particle porosity, the particle porosity and the total porosity of bed plus particles (del Valle et al. 2011, Eqs. 17.23–17.24):

$$\varepsilon_b = 1 - \frac{\rho_b}{\rho_p}, \qquad \varepsilon_p = 1 - \frac{\rho_p}{\rho_s}, \qquad \varepsilon = 1 - \frac{\rho_b}{\rho_s}, \qquad \varepsilon_p = \frac{\varepsilon - \varepsilon_b}{1 - \varepsilon_b}$$

SFE papers usually report the true density and the **total** porosity (Prado et al. 2011, 2012). The Ergun equation needs the smaller **inter-particle** porosity (about 0.36 for randomly packed spheres). If only the bed and solid densities are entered, the total porosity is used in its place: it is an upper limit, so the pressure drop and the drag / bed weight ratio are then lower bounds and the bed-lift flow an upper bound (a note says so). A warning appears when the porosity, the bed density and the particle density are all entered and disagree.

### Equations

With the total solvent mass flow *Q*, inlet density *ρ* and viscosity *μ*, cross-section *A* and bed length *L*:

$$u = \frac{Q}{\rho A}, \qquad \tau = \frac{\varepsilon_h A L \rho}{Q}, \qquad Re = \frac{\rho u d_p}{\mu}, \qquad Re_m = \frac{\rho u \phi d_p}{\mu (1-\varepsilon_b)}$$

The residence time uses the solvent-filled void fraction *ε*h: the total porosity when the solid density is entered (the solvent also fills the open pores of the particles; the definition of Prado et al. 2011, 2012), otherwise *ε*b.

$$\frac{\Delta P}{L} = 150\,\frac{\mu u (1-\varepsilon_b)^2}{\varepsilon_b^3 (\phi d_p)^2} + 1.75\,\frac{\rho u^2 (1-\varepsilon_b)}{\varepsilon_b^3 \phi d_p} \qquad \text{(Ergun, 1952)}$$

*ΔP* is the frictional pressure drop. The hydrostatic head *ρgL* is not drag, but it changes the local pressure, so the **outlet pressure** is *P*in − *ΔP* − *ρgL* in upflow (outlet at the top) and *P*in − *ΔP* + *ρgL* in downflow (outlet at the bottom). The outlet density and the density drop are evaluated at this outlet pressure with the same equation of state.

The bed is on the verge of lifting when the frictional gradient equals the buoyant weight *W* of the bed per unit volume (Kunii & Levenspiel, 1991; Lack & Seidlitz, 1993, state the same rule for beds of wet tea). The open pores of plant particles fill with solvent, so only the skeleton is buoyed:

$$W = (1-\varepsilon)(\rho_s - \rho)\, g = \rho_b \left(1 - \frac{\rho}{\rho_s}\right) g \qquad \text{(solid density entered)}$$

Without the solid density, *W* = (1 − *ε*b)(*ρ*p − *ρ*) *g* is used. It ignores the solvent held in the pores, so *W* is too low and the drag / bed weight ratio is an upper bound (a note says so). If the particle density is then not above the solvent density, the bed weight cannot be determined: enter the solid density.

The **drag / bed weight** ratio is the frictional gradient divided by *W*. In **upflow** the bed lifts (fluidises), or is pressed against a top frit, when the ratio reaches 1; the table gives the flow at which this happens. In **downflow** the drag adds to the weight: the bottom of the bed carries (1 + ratio) times its buoyant weight. The compaction warning from a ratio of 1 is a heuristic threshold, not a validated criterion; Lack & Seidlitz (1993) report agglomeration and compaction in deep beds of wet tea and limit their height to 1–2 m. The bed floats unless restrained only if the solid density is not above the solvent density.

### Results

- **Table**: fluid properties, bed data (with the solid density and the total porosity when entered), velocities, Reynolds numbers, residence time, pressure gradient and drop (also as % of the inlet pressure and its viscous share), outlet pressure and density (hydrostatic head included), density drop, hydrostatic head (*ρgL*), drag / bed weight ratio and, in upflow, the bed-lift flow.
- **Warnings**: bed lift or near-lift (from 80% of the lift gradient), compaction, pressure drop above 2% of the inlet pressure, density drop above 1%, water flashing or liquid CO₂ boiling at the outlet, Ergun Reynolds number above 1000, inconsistent porosity and densities. **Notes** explain the porosity and bed-weight basis.
- **Plot**: pressure drop versus flow (to about twice the operating flow or 1.25 × the lift flow), the lift limit (dashed) and the operating point (orange). Export the table and curve as CSV and the plot as PDF.

### Examples

**Load Example** loads the validated default; the arrow next to it offers both examples.

- **Prado et al. (2011), clove pilot run PS1** (Table 1, all inputs published): 3.434 kg of ground clove in the 5.15 L vessel at a bed density of 670 kg/m³ (bed L/D 5.94), solid density 1389 kg/m³ (helium pycnometry), particle size 0.884 mm, 15 MPa and 313 K, 1.45 × 10⁻³ kg/s (5.22 kg/h) CO₂. **Check:** the paper gives a solvent residence time of 24 min; this tool gives 23.8 min (total porosity 0.518). The inter-particle porosity and the flow direction are not reported, so the total porosity is used (the pressure drop is a lower bound) and downflow is assumed; the pressure drop is negligible and the bed is far from lifting either way.
- **del Valle et al. (2019), industrial citrus-peel bed** (consistency check, not a validation): 3.6 m bed at 10 MPa and 50 °C, 0.5 mm particles, porosity 0.30, in upflow at the published CO₂ flux of 4.54 kg/(s·m²), which the paper states is at incipient fluidisation. The diameter 1.128 m is a 1 m² cross-section (a per-area normalisation, giving 16 344 kg/h); pressure drop, density drop and the ratio do not depend on it. The particle density is **not given in the paper**: 1625 kg/m³ is back-calculated so that this flux is the minimum-fluidisation flux (ratio 1.00). The pressure drop of about 0.31 bar is this tool's Ergun value, not a published one. With the hydrostatic head the outlet density is about 1.4% below the inlet density.

### Notes

The pressure drop uses the inlet properties; it becomes less accurate as the density drop grows. Ergun's constants (150 and 1.75) were fitted to rigid particles. Beds of moist, compressible or agglomerating plant material can show higher gradients: Lack & Seidlitz (1993) found gradients in industrial beds of wet tea higher than those calculated from standard correlations, and constants fitted to non-spherical media vary widely (Olatunde & Fasina, 2019). For such beds treat the pressure drop as an estimate that may be low and the bed-lift flow as an upper limit: stay below the near-lift threshold or measure the gradient. Industrial extractors are often operated in upflow (to fluidise fine particles and avoid compaction), usually with a top frit or basket (del Valle et al. 2011; Lack & Seidlitz 1993); in laboratory work downflow extracted pepper faster (Sovová et al. 1995). At low pressure (about 9–12 MPa) CO₂ density is very pressure-sensitive: del Valle et al. (2019) computed that a 3.6 m citrus-peel bed at 10 MPa, 0.5 mm particles and porosity 0.30 extracts about 1.8 times more slowly than an isobaric bed. For creeping flow (*Re*m < 1) the Carman-Kozeny constant 180 would give about 20% more pressure drop than Ergun's 150. Wall effects, bed compression, swelling and channelling are not modelled.

### References

**Ergun, S.** (1952), 'Fluid flow through packed columns', *Chemical Engineering Progress* **48** (2), pp. 89-94.

**Kunii, D., Levenspiel, O.** (1991), *Fluidization Engineering*, 2nd ed., Butterworth-Heinemann, chapter 3.

**del Valle, J.M., de la Fuente, J.C., Uquiche, E., Zetzl, C., Brunner, G.** (2011), 'Mass transfer and equilibrium parameters on high-pressure CO₂ extraction of plant essential oils', in Aguilera, J.M. et al. (eds.), *Food Engineering Interfaces*, Springer, New York, pp. 393-470 (Eqs. 17.23-17.24, pp. 434-436; upflow in industry, p. 427). [DOI](https://doi.org/10.1007/978-1-4419-7475-4_17)

**Prado, J.M., Prado, G.H.C., Meireles, M.A.A.** (2011), 'Scale-up study of supercritical fluid extraction process for clove and sugarcane residue', *The Journal of Supercritical Fluids* **56** (3), pp. 231-237 (Table 1, p. 233). [DOI](https://doi.org/10.1016/j.supflu.2010.10.036)

**Prado, J.M., Dalmolin, I., Carareto, N.D.D., Basso, R.C., Meirelles, A.J.A., Oliveira, J.V., Batista, E.A.C., Meireles, M.A.A.** (2012), 'Supercritical fluid extraction of grape seed: Process scale-up, extract chemical composition and economic evaluation', *Journal of Food Engineering* **109** (2), pp. 249-257. [DOI](https://doi.org/10.1016/j.jfoodeng.2011.10.007)

**Lack, E., Seidlitz, H.** (1993), 'Commercial scale decaffeination of coffee and tea using supercritical CO₂', in King, M.B., Bott, T.R. (eds.), *Extraction of Natural Products Using Near-Critical Solvents*, Blackie Academic & Professional, Glasgow, pp. 101-139 (pp. 121, 132-134).

**Olatunde, G., Fasina, O.** (2019), 'Modified Ergun equation for airflow through packed bed of loblolly pine grinds', *KONA Powder and Particle Journal* **36**, pp. 232-240. [DOI](https://doi.org/10.14356/kona.2019003)

**Sovová, H., Jež, J., Bártlová, M., Šťastová, J.** (1995), 'Supercritical carbon dioxide extraction of black pepper', *The Journal of Supercritical Fluids* **8** (4), pp. 295-301. [DOI](https://doi.org/10.1016/0896-8446(95)90004-7)

**del Valle, J.M., Calderón, D., Núñez, G.A.** (2019), 'Pressure drop may negatively impact supercritical CO₂ extraction of citrus peel essential oils in an industrial-size extraction vessel', *The Journal of Supercritical Fluids* **144**, pp. 108-121. [DOI](https://doi.org/10.1016/j.supflu.2018.09.005)

**Huber, M.L. et al.** (2009), 'New international formulation for the viscosity of H₂O', *Journal of Physical and Chemical Reference Data* **38**, pp. 101-125. [DOI](https://doi.org/10.1063/1.3088050)
