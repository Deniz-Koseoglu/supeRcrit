#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Packed-bed hydraulics for SFE / SWE extraction vessels
#
#   h2o_viscosity()       IAPWS 2008 viscosity of liquid / compressed water
#   sfe_bed_hydraulics()  superficial velocity, Reynolds number, solvent residence
#                         time, Ergun pressure drop, density drop across the bed and
#                         bed-lift (fluidisation) check; vectorised over the flow
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Internal: IAPWS 2008 (R12-08) coefficients H_ij of the finite-density term mu_1,
# stored as H[i + 1, j + 1] (i = 0..5, j = 0..6); coefficients not listed are zero.
.h2o_visc_H <- local({
  H <- matrix(0, nrow = 6, ncol = 7)
  ij <- rbind(c(0, 0,  5.20094e-1), c(1, 0,  8.50895e-2), c(2, 0, -1.08374),    c(3, 0, -2.89555e-1),
              c(0, 1,  2.22531e-1), c(1, 1,  9.99115e-1), c(2, 1,  1.88797),    c(3, 1,  1.26613),
              c(5, 1,  1.20573e-1), c(0, 2, -2.81378e-1), c(1, 2, -9.06851e-1), c(2, 2, -7.72479e-1),
              c(3, 2, -4.89837e-1), c(4, 2, -2.57040e-1), c(0, 3,  1.61913e-1), c(1, 3,  2.57399e-1),
              c(0, 4, -3.25372e-2), c(3, 4,  6.98452e-2), c(4, 5,  8.72102e-3), c(3, 6, -4.35673e-3),
              c(5, 6, -5.93264e-4))
  H[cbind(ij[, 1] + 1, ij[, 2] + 1)] <- ij[, 3]
  H
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Water viscosity: IAPWS 2008
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Viscosity of water (IAPWS 2008 formulation)
#'
#' @description Computes the dynamic viscosity of ordinary water from temperature and either pressure
#' (the liquid density is then obtained from \code{\link{h2o_dens}}, IAPWS-95) or an explicitly supplied
#' density. Intended for liquid (subcritical, pressurised hot) water as used in subcritical water
#' extraction (SWE). Vectorised over all inputs.
#'
#' @param temp Temperature (degrees Celsius). Numeric vector.
#' @param pres Pressure (bar). Numeric vector; ignored where \code{rho} is supplied. Only liquid states
#' are supported on this route (\code{\link{h2o_dens}} covers the compressed / saturated liquid up to
#' 220.64 bar and below 373.946 degC); other states return \code{NA}.
#' @param rho Optional water density (kg/m3). When given, it is used directly and \code{pres} is not needed
#' (any fluid state within the validity range of the correlation, see \strong{Details}).
#' @param units Output units: \code{"uPa.s"} (micro-pascal seconds, default) or \code{"Pa.s"}.
#'
#' @details
#' The IAPWS 2008 formulation (IAPWS R12-08; Huber et al. 2009) writes the viscosity as the product
#' \deqn{\mu = \mu^* \, \bar\mu_0(\bar T)\, \bar\mu_1(\bar T, \bar\rho)\, \bar\mu_2(\bar T, \bar\rho)}
#' with \eqn{\bar T = T/T^*}, \eqn{\bar\rho = \rho/\rho^*}, \eqn{T^* = 647.096} K, \eqn{\rho^* = 322.0} kg/m3 and
#' \eqn{\mu^* = 10^{-6}} Pa s. The dilute-gas term is
#' \deqn{\bar\mu_0 = \frac{100 \sqrt{\bar T}}{\sum_{i=0}^{3} H_i / \bar T^{i}}}
#' with \eqn{H_0..H_3} = 1.67752, 2.20462, 0.6366564, -0.241605, and the finite-density term is
#' \deqn{\bar\mu_1 = \exp\left[\bar\rho \sum_{i=0}^{5} \left(\frac{1}{\bar T} - 1\right)^{i}
#' \sum_{j=0}^{6} H_{ij} (\bar\rho - 1)^{j}\right]}
#' with the 21 non-zero coefficients \eqn{H_{ij}} of Table 2 of the release. \strong{The critical enhancement}
#' \eqn{\bar\mu_2} \strong{is set to 1}, as the release recommends for industrial use: it exceeds 2% of the
#' viscosity only for 645.91 K < T < 650.77 K and 245.8 < \eqn{\rho} < 405.3 kg/m3, far outside SWE
#' conditions. The implementation reproduces the release's computer-program verification values
#' (Table 4, e.g. 889.735100 micro-Pa s at 298.15 K / 998 kg/m3 and 307.883622 micro-Pa s at
#' 373.15 K / 1000 kg/m3; see the package tests). The formulation is valid for all stable fluid states
#' from the melting curve to 1173.15 K at pressures up to 300 MPa. Its estimated uncertainty in the liquid
#' (IAPWS R12-08, Fig. 1) is 1% from 273 to 573 K (0-300 degC) up to 100 MPa and 2% from 573 K (300 degC) up to
#' the saturation line and the critical region, i.e. in the upper SWE range; at 20 degC and 1 atm it is 0.17%.
#'
#' @return A numeric vector of viscosities in the requested \code{units}.
#' @export
#'
#' @examples
#' h2o_viscosity(c(25, 100, 200), pres = c(1.01325, 10, 50))   # micro-Pa s
#' h2o_viscosity(25, rho = 998)                                 # verification point: 889.7351
#' h2o_viscosity(150, 40, units = "Pa.s")
#'
#' @references
#' Huber, M.L., Perkins, R.A., Laesecke, A., Friend, D.G., Sengers, J.V., Assael, M.J., Metaxa, I.N., Vogel, E.,
#' Mares, R., Miyagawa, K. (2009), 'New international formulation for the viscosity of H2O',
#' \emph{J. Phys. Chem. Ref. Data} \strong{38} (2), pp. 101-125, DOI: \url{https://doi.org/10.1063/1.3088050}.
#'
#' IAPWS R12-08 (2008), \emph{Release on the IAPWS Formulation 2008 for the Viscosity of Ordinary Water Substance},
#' International Association for the Properties of Water and Steam, \url{https://www.iapws.org}.
#'
#' @seealso \code{\link{h2o_dens}}, \code{\link{water_props}}, \code{\link{co2_viscosity}}, \code{\link{sfe_bed_hydraulics}}
h2o_viscosity <- function(temp, pres = NULL, rho = NULL, units = c("uPa.s", "Pa.s")) {
  units <- match.arg(units)
  if (!is.numeric(temp)) stop("'temp' must be numeric (degrees Celsius).")
  if (is.null(rho)) {
    if (is.null(pres) || !is.numeric(pres)) stop("Provide either 'pres' (bar) or 'rho' (kg/m3).")
    n <- max(length(temp), length(pres))
    tt <- rep_len(temp, n); pp <- rep_len(pres, n)
    rho <- vapply(seq_len(n), function(i) .bed_h2o_rho(tt[i], pp[i]), numeric(1))
  } else if (!is.numeric(rho)) stop("'rho' must be numeric (kg/m3).")
  n <- max(length(temp), length(rho))
  Tb <- (rep_len(temp, n) + 273.15) / 647.096
  rb <- rep_len(rho, n) / 322.0
  if (any(Tb <= 0, na.rm = TRUE)) stop("Temperature must be above absolute zero.")

  mu0 <- 100 * sqrt(Tb) / (1.67752 + 2.20462 / Tb + 0.6366564 / Tb^2 - 0.241605 / Tb^3)
  H <- .h2o_visc_H
  s <- numeric(n)
  for (i in 0:5) {
    inner <- numeric(n)
    for (j in 0:6) if (H[i + 1, j + 1] != 0) inner <- inner + H[i + 1, j + 1] * (rb - 1)^j
    s <- s + (1 / Tb - 1)^i * inner
  }
  mu <- mu0 * exp(rb * s)   # micro-Pa s (mu_2 = 1)
  if (units == "Pa.s") mu <- mu * 1e-6
  mu
}

# Internal: liquid water density (kg/m3) at T (degC) and P (bar); NA if the state is not liquid
# (steam, supercritical, or outside the h2o_dens() range). Pressures at/below 1 bar but above the
# saturation pressure are evaluated at 1.001 bar (see .swe_rho()).
.bed_h2o_rho <- function(T_C, P_bar) {
  if (!is.finite(T_C) || !is.finite(P_bar) || T_C <= 0 || T_C >= 373.946 || P_bar > 220.64) return(NA_real_)
  psat <- 10 * h2o_prop("psat", T_C + 273.15)
  if (P_bar <= 0.9999 * psat) return(NA_real_)
  .swe_rho(T_C, P_bar)
}

# Internal: saturation pressure of water (bar) at T (degC); NA outside 0-373.946 degC.
.bed_h2o_psat <- function(T_C) {
  if (!is.finite(T_C) || T_C <= 0 || T_C >= 373.946) return(NA_real_)
  10 * h2o_prop("psat", T_C + 273.15)
}

# Internal: resolve the bed geometry. D, L in m; V in L (bed volume); HD = bed length / diameter;
# mass in kg; bed_density in kg/m3. Returns D, L, A (m2), Vb (m3), HD, mass, bed_density (NA if unknown).
.bed_geom <- function(D = NULL, L = NULL, V = NULL, HD = NULL, mass = NULL, bed_density = NULL) {
  num <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA_real_ else as.numeric(x[1])
  D <- num(D); L <- num(L); V <- num(V) / 1000; HD <- num(HD); M <- num(mass); rb <- num(bed_density)
  for (v in c(D, L, V, HD, M, rb)) if (!is.na(v) && v <= 0) stop("Bed geometry values must be positive.")
  V_charge <- if (!is.na(M) && !is.na(rb)) M / rb else NA_real_
  if (is.na(V)) V <- V_charge
  else if (!is.na(V_charge) && abs(V_charge / V - 1) > 0.02)
    stop("The bed volume 'V' and the charge ('mass' / 'bed_density') are inconsistent (> 2% apart).")
  if (!is.na(D) && !is.na(L)) {
    if (!is.na(V) && abs(pi * D^2 / 4 * L / V - 1) > 0.02)
      stop("'D' and 'L' are inconsistent with the bed volume (from 'V' or 'mass' / 'bed_density'; > 2% apart).")
  } else if (!is.na(V)) {
    if (!is.na(D)) L <- V / (pi * D^2 / 4)
    else if (!is.na(L)) D <- sqrt(4 * V / (pi * L))
    else if (!is.na(HD)) { D <- (4 * V / (pi * HD))^(1/3); L <- HD * D }
    else stop("With the bed volume (or charge mass + bed density) also give 'D', 'L' or 'HD'.")
  } else {
    stop("Give the bed geometry: 'D' and 'L' (m), or the bed volume 'V' (L) with 'D', 'L' or 'HD', ",
         "or the charge 'mass' (kg) with 'bed_density' (kg/m3) and 'D', 'L' or 'HD'.")
  }
  A <- pi * D^2 / 4
  Vb <- A * L
  if (is.na(rb) && !is.na(M)) rb <- M / Vb
  if (is.na(M) && !is.na(rb)) M <- rb * Vb
  list(D = D, L = L, A = A, Vb = Vb, HD = L / D, mass = M, bed_density = rb)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Packed-bed hydraulics
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Packed-bed hydraulics of an extraction vessel: pressure drop, bed lift and residence time
#'
#' @description For a packed bed of ground raw material extracted with supercritical CO2 (optionally with
#' ethanol co-solvent) or with pressurised liquid water, computes the superficial and interstitial velocity,
#' the particle Reynolds number, the \strong{solvent residence time} in the bed, the \strong{Ergun pressure drop}
#' and pressure gradient, the solvent density drop across the bed, and a \strong{bed-lift (fluidisation) check}
#' for upflow (or the extra compressive load from drag in downflow). Vectorised over \code{flow}, so a
#' pressure-drop-versus-flow curve with the lift limit is obtained from a single call.
#'
#' @param flow Mass flow rate of the primary solvent, CO2 or water (kg/h). Numeric vector (>= 0). With an
#' ethanol co-solvent, the ethanol is added on top: the total solvent flow is \code{flow / (1 - etoh_frac)}
#' (the same CO2 basis as \code{\link{sfe_scaleup}}).
#' @param temp Bed temperature (degrees Celsius).
#' @param pres Inlet pressure (bar).
#' @param fluid \code{"co2"} (default; CO2 or CO2 + ethanol) or \code{"water"} (liquid water).
#' @param etoh_frac Ethanol mass fraction in the total solvent (0-0.5; CO2 only). Default \code{0}.
#' @param D,L Inner vessel diameter and \strong{bed} length (m).
#' @param V Bed volume (L), used with \code{D}, \code{L} or \code{HD} when \code{D} and \code{L} are not both given.
#' @param HD Bed length-to-diameter ratio, used with \code{V} (or with \code{mass} and \code{bed_density}).
#' @param mass Charge of raw material in the bed (kg, as loaded). With \code{bed_density} it defines the bed volume.
#' @param bed_density Bulk density of the packed bed \eqn{\rho_b} (kg/m3, as loaded).
#' @param porosity \strong{Inter-particle} bed porosity \eqn{\varepsilon_b} (0-1): the void fraction between the
#' particles, as used by the Ergun equation. If \code{NULL}, computed as \eqn{1 - \rho_b/\rho_p} from the bed density
#' (\code{bed_density}, or \code{mass} and the bed volume) and the particle envelope density \code{particle_density};
#' failing that, the total porosity \eqn{1 - \rho_b/\rho_s} from \code{solid_density} is used in its place (an upper
#' limit, see \strong{Details}). One of these routes is required.
#' @param particle_density Particle \strong{envelope} density \eqn{\rho_p} (kg/m3): the dry particle mass divided by
#' the particle volume including its internal pores. It is not the helium-pycnometer true (solid) density, which
#' belongs in \code{solid_density}: with the true density, \eqn{1 - \rho_b/\rho} is the total porosity of bed plus
#' particles, which is larger than the inter-particle porosity and makes the Ergun pressure drop too low. If
#' \code{NULL}, estimated as \eqn{\rho_b/(1-\varepsilon_b)} when the bed density is known.
#' @param dp Particle diameter (m): the volume-equivalent or sieve diameter (e.g. the ASAE geometric-mean diameter
#' used by Prado et al. 2011, 2012). If it is a surface-volume (Sauter) mean diameter, which already contains the
#' shape correction, use \code{sphericity = 1} so that the shape is not counted twice.
#' @param sphericity Particle sphericity \eqn{\phi} (0-1]; 1 for spheres. The Ergun equation uses the effective
#' diameter \eqn{\phi d_p}. Sphericities of milled plant material are not tabulated in the SFE literature, so values
#' below 1 are an estimate. The default \code{1} gives the lowest pressure drop: for non-spherical particles the
#' drag is higher and the bed lifts at a lower flow. Default \code{1}.
#' @param direction Flow direction: \code{"down"} (default; downflow, usual in laboratory extractors) or
#' \code{"up"} (upflow, frequent in industrial extractors; see \strong{Details}).
#' @param eos CO2 equation of state, see \code{\link{co2dens}} and \code{\link{sfe_fluid_props}}.
#' @param dp_warn Warn when the pressure drop exceeds this fraction of the inlet pressure. Default \code{0.02}.
#' @param drho_warn Warn when the solvent density falls by more than this fraction across the bed.
#' Default \code{0.01}.
#' @param lift_warn Upflow: warn when the drag carries more than this fraction of the buoyant bed weight.
#' Default \code{0.8}.
#' @param quiet If \code{FALSE} (default) the warnings are also emitted with \code{\link{warning}}; they are
#' always returned in \code{$warnings}.
#' @param solid_density Optional solid (true, skeletal) density \eqn{\rho_s} of the particles (kg/m3), e.g. by
#' helium pycnometry, as reported in SFE scale-up studies (Prado et al. 2011, 2012; 1339 kg/m3 for black pepper,
#' Sovova et al. 1995). With the bed density it gives the total porosity \eqn{\varepsilon = 1 - \rho_b/\rho_s} (bed
#' plus particle pores), which sets the solvent residence time and, with open pores, the buoyant bed weight.
#' Default \code{NULL}.
#' @param pores Internal pores of the particles: \code{"open"} (default; they fill with solvent, as in milled plant
#' material) or \code{"closed"} (sealed and empty). Decides the buoyant bed weight and the residence time; see
#' \strong{Details}.
#'
#' @details
#' \strong{Densities and porosities.} Three densities describe a bed of porous particles: the bulk (bed) density
#' \eqn{\rho_b}, the particle envelope density \eqn{\rho_p} (internal pores included) and the solid (true) density
#' \eqn{\rho_s} (pores excluded). They give the inter-particle porosity \eqn{\varepsilon_b = 1 - \rho_b/\rho_p}, the
#' particle porosity \eqn{\varepsilon_p = 1 - \rho_p/\rho_s} and the total porosity of bed plus particles
#' \eqn{\varepsilon = 1 - \rho_b/\rho_s}, with \eqn{\varepsilon_p = (\varepsilon - \varepsilon_b)/(1 - \varepsilon_b)}
#' (del Valle et al. 2011, Eqs. 17.23-17.24, pp. 434-436). SFE scale-up studies report the helium-pycnometer
#' \eqn{\rho_s} and the total porosity (Prado et al. 2011, 2012). The Ergun equation needs \eqn{\varepsilon_b}, which is
#' smaller (about 0.36 for randomly packed spheres; Carman 1937, quoted by del Valle et al. 2011, p. 436). When only
#' the bed and solid densities are known, the total porosity is used in place of \eqn{\varepsilon_b}: it is an upper
#' limit, so the pressure drop and \code{lift_ratio} are then lower bounds and \code{flow_lift_kg_h} an upper bound
#' (\code{bed$porosity_source} is \code{"solid_density"} and a note says so). If the porosity, the bed density and
#' the particle density are all given and disagree by more than 0.02, a warning is given (the porosity is used).
#'
#' With the total solvent mass flow \eqn{Q} (kg/s), the fluid density \eqn{\rho} and viscosity \eqn{\mu} at the
#' bed inlet, the cross-section \eqn{A = \pi D^2/4} and the bed length \eqn{L}:
#' \itemize{
#' \item superficial velocity \eqn{u = Q/(\rho A)}; interstitial velocity \eqn{u/\varepsilon_b};
#' \item particle Reynolds number \eqn{Re = \rho u d_p/\mu} (as in \code{\link{mt_correlation}}) and the
#' Ergun (modified) Reynolds number \eqn{Re_m = \rho u \phi d_p / [\mu (1-\varepsilon_b)]};
#' \item solvent residence time in the bed \eqn{\tau = \varepsilon_h A L \rho / Q} (solvent hold-up divided by
#' the mass flow; the same definition as \code{tau_min} of \code{\link{sfe_scaleup}}), where \eqn{\varepsilon_h} is
#' the solvent-filled void fraction: the total porosity \eqn{\varepsilon} when the solid density is known and the
#' pores are open (the definition of Prado et al. 2011, 2012), otherwise \eqn{\varepsilon_b};
#' \item frictional pressure gradient from the Ergun (1952) equation with the effective particle diameter
#' \eqn{\phi d_p}:
#' \deqn{\frac{\Delta P}{L} = 150 \frac{\mu u (1-\varepsilon_b)^2}{\varepsilon_b^3 (\phi d_p)^2}
#' + 1.75 \frac{\rho u^2 (1-\varepsilon_b)}{\varepsilon_b^3 \phi d_p}}
#' (viscous and inertial terms; \code{visc_frac} is the viscous share), and \eqn{\Delta P = L \cdot \Delta P/L};
#' \item outlet state: the hydrostatic head \eqn{\rho g L} (\code{dP_static_bar}) is not drag, so it is excluded
#' from \eqn{\Delta P} and from the lift check, but it changes the local absolute pressure. The outlet pressure is
#' therefore \eqn{P_{out} = P_{in} - \Delta P - \rho g L} in upflow (outlet at the top) and
#' \eqn{P_{in} - \Delta P + \rho g L} in downflow (outlet at the bottom). \eqn{\rho_{out}} is evaluated at
#' \eqn{P_{out}} with the package equation of state (\code{\link{sfe_fluid_props}} for CO2 / CO2 + ethanol;
#' IAPWS-95 \code{\link{h2o_dens}} for water), and \code{drho_pct} \eqn{= 100 (\rho_{in} - \rho_{out})/\rho_{in}}.
#' \code{flashing} flags water below its saturation pressure at the outlet, liquid CO2 (below 30.98 degC, without
#' ethanol) below its vapour pressure, or a non-positive outlet pressure;
#' \item bed lift: the bed is on the verge of fluidisation when the frictional pressure gradient equals the
#' buoyant weight \eqn{W} of the bed per unit volume (force balance at minimum fluidisation; Kunii & Levenspiel
#' 1991; Fogler 1999, Eq. R12.3-2; Lack & Seidlitz 1993, p. 134, state the same rule for beds of wet tea: pressure
#' drop times cross-section must not exceed the weight of the bed section). With \strong{open} pores the pores fill
#' with solvent and only the skeleton is buoyed:
#' \deqn{W = (1-\varepsilon_b)(1-\varepsilon_p)(\rho_s - \rho)\, g = (1-\varepsilon)(\rho_s - \rho)\, g
#' = \rho_b (1 - \rho/\rho_s)\, g ,}
#' which is used when \code{solid_density} is given. With \strong{closed} (empty) pores
#' \eqn{W = (1-\varepsilon_b)(\rho_p - \rho) g}. With open pores and no solid density the closed-pore form is used:
#' it neglects the solvent held in the pores, so \eqn{W} is a lower bound and \code{lift_ratio} an upper bound
#' (\code{bed$weight_basis} is \code{"envelope"}); if then \eqn{\rho_p \le \rho}, \eqn{W} cannot be determined and
#' \code{lift_ratio} is \code{NA} (a note asks for the solid density). \code{lift_ratio} \eqn{= (\Delta P/L) / W}.
#' In \strong{upflow} a ratio of 1 or more means the bed lifts / fluidises (or, if a top frit or basket lid restrains
#' it, is pressed against it); a warning is given from \code{lift_warn}. \code{flow_lift_kg_h} is the flow at which
#' the ratio reaches 1 (the positive root of the Ergun quadratic at the lift gradient, i.e. the minimum-fluidisation
#' flow with the packed-bed porosity) and \code{dP_lift_bar} the corresponding pressure drop. In
#' \strong{downflow} the drag adds to the bed weight: the bottom of the bed carries \eqn{(1 + } \code{lift_ratio}\eqn{)}
#' times its buoyant weight. The compaction warning from a ratio of 1 is a heuristic threshold, not a validated
#' criterion; Lack & Seidlitz (1993, pp. 132-133) report agglomeration and compaction in deep beds of wet tea and
#' limit their height to 1-2 m. The bed floats unless restrained only if the skeleton is not denser than the fluid
#' (\eqn{\rho_s \le \rho} with open pores, \eqn{\rho_p \le \rho} with closed pores); \code{lift_ratio} is then
#' \code{Inf}.
#' }
#'
#' \strong{Flow direction.} Both directions are used (Brunner 1994, p. 180). Industrial extractors are often
#' operated in upflow, to fluidise fine particles and avoid compaction of the bed (del Valle et al. 2011, p. 427;
#' the continuous coffee-decaffeination process feeds CO2 from the bottom to the top, Lack & Seidlitz 1993, p. 121),
#' usually with the bed held by a top frit or basket. In laboratory work downflow extracted pepper faster than
#' upflow (Beutler et al., cited by Brunner 1994, p. 209, and by Sovova et al. 1995, p. 295).
#'
#' \strong{Assumptions and limits.} Fluid properties are those at the inlet; the pressure drop is not
#' integrated along the bed, which is adequate while the density drop stays small (a warning is given from
#' \code{drho_warn}). Wall effects, bed compression, swelling and channelling are not modelled. Ergun's constants
#' (150 and 1.75) were fitted to rigid particles. Beds of moist, compressible or agglomerating plant material can
#' show higher gradients: Lack & Seidlitz (1993, p. 134, Fig. 5.17) report pressure gradients in industrial beds of
#' wet tea that are 'higher than those calculated from standard correlations', and constants fitted to non-spherical
#' media range over 160-267 and 1.6-4.0 (compiled by Olatunde & Fasina 2019), each tied to its own definition of the
#' particle diameter. For such beds treat \eqn{\Delta P} as an estimate that may be low and \code{flow_lift_kg_h} as
#' an upper limit: operate below the near-lift threshold (\code{lift_warn}) or measure the gradient. For
#' \eqn{Re_m < 1} (creeping flow, common in laboratory SFE) the equation reduces to the Blake-Kozeny form with the
#' constant 150, whereas the Carman-Kozeny constant 180 (Carman 1937) gives about 20% higher \eqn{\Delta P}; above
#' \eqn{Re_m \approx 1000} measured gradients depart from the Ergun form (Jones & Krier 1983) and a warning is given.
#' The solvent density matters because solute solubility in scCO2 falls more steeply than density: in a tall
#' industrial bed at low pressure (3.6 m, 10 MPa, 0.5 mm particles, porosity 0.30, 4.54 kg/(s m2)),
#' del Valle et al. (2019) computed an extraction about 1.8 times longer than isobaric operation.
#'
#' @return An object of class \code{"sfe_bed_hydraulics"} (a \code{list}) with:
#' \describe{
#'   \item{results}{\code{data.frame}, one row per \code{flow}: \code{flow_kg_h}, \code{flow_total_kg_h} (incl.
#'   ethanol), \code{u_mm_s}, \code{u_int_mm_s}, \code{Re}, \code{Re_m}, \code{tau_min} (residence time),
#'   \code{dPdL_bar_m}, \code{dP_bar} (frictional), \code{dP_pct} (of the inlet pressure), \code{visc_frac},
#'   \code{P_out_bar} (incl. the hydrostatic head), \code{rho_in}, \code{rho_out} (kg/m3), \code{drho_pct},
#'   \code{dP_static_bar} (\eqn{\rho g L}), \code{lift_ratio}, \code{dP_lift_bar}, \code{flow_lift_kg_h} and the
#'   logical flags \code{lift} (upflow, ratio >= 1), \code{near_lift}, \code{compaction} (downflow, ratio >= 1),
#'   \code{high_dp}, \code{high_drho}, \code{flashing} (water or liquid CO2 boiling at the outlet, or a non-positive
#'   outlet pressure) and \code{Re_high}.}
#'   \item{bed}{\code{list}: \code{D}, \code{L}, \code{A}, \code{V_L} (bed volume), \code{HD}, \code{mass},
#'   \code{bed_density}, \code{porosity} (inter-particle, used by Ergun), \code{porosity_source} (\code{"given"},
#'   \code{"particle_density"} or \code{"solid_density"}), \code{porosity_total} and \code{porosity_particle}
#'   (\code{NA} without the solid density), \code{particle_density} (envelope), \code{particle_density_estimated},
#'   \code{solid_density}, \code{pores}, \code{weight_basis} (\code{"solid"}, \code{"envelope"},
#'   \code{"envelope_closed"} or \code{NA}), \code{bed_weight_Pa_m} (\eqn{W}), \code{dp}, \code{sphericity},
#'   \code{direction}.}
#'   \item{fluid}{\code{list}: \code{fluid}, \code{temp}, \code{pres}, \code{etoh_frac}, \code{rho}, \code{mu} (Pa s), \code{eos}.}
#'   \item{warnings, notes}{\code{character} vectors. With several flows, each warning names the lowest flow at
#'   which it occurs (all conditions grow with the flow).}
#'   \item{call}{The call.}
#' }
#' @export
#'
#' @examples
#' # Validated case: clove pilot run PS1 of Prado et al. (2011), Table 1: 5.15 L vessel filled with 3.434 kg at a
#' # bed density of 670 kg/m3 (H/D 5.94), solid density 1389 kg/m3 (helium pycnometry), dp 0.884 mm,
#' # 15 MPa / 313 K, 1.45e-3 kg/s CO2. Published solvent residence time: 24 min. The inter-particle porosity is not
#' # reported, so the total porosity (0.518) is used and the pressure drop is a lower bound.
#' pr <- sfe_bed_hydraulics(flow = 1.45e-3 * 3600, temp = 40, pres = 150, mass = 3.434, bed_density = 670,
#'                          HD = 5.94, solid_density = 1389, dp = 8.84e-4)
#' pr
#' pr$results$tau_min   # 23.8 min (paper: 24 min)
#'
#' # Industrial upflow bed of del Valle et al. (2019): 3.6 m, 10 MPa / 50 degC, dp 0.5 mm, porosity 0.30, at the
#' # published incipient-fluidisation CO2 flux of 4.54 kg/(s m2), per 1 m2 of cross-section (D = sqrt(4/pi)).
#' # The particle density is not given in the paper: 1625 kg/m3 is back-calculated so that this flux is the
#' # minimum-fluidisation flux (lift_ratio = 1); it is an effective, solvent-filled density, hence pores = "closed".
#' # The pressure drop (about 0.31 bar) is this function's Ergun value.
#' dv <- sfe_bed_hydraulics(flow = 4.54 * 3600, temp = 50, pres = 100, D = sqrt(4 / pi), L = 3.6, porosity = 0.30,
#'                          particle_density = 1625, pores = "closed", dp = 5e-4, direction = "up", quiet = TRUE)
#' dv$results[, c("dP_bar", "drho_pct", "lift_ratio", "flow_lift_kg_h")]
#'
#' # Upflow: pressure drop versus flow and the bed-lift limit (generic 0.4 m x 0.8 m bed)
#' curve <- sfe_bed_hydraulics(flow = seq(100, 3000, by = 100), temp = 40, pres = 300, D = 0.4, L = 0.8,
#'                             porosity = 0.5, particle_density = 1100, dp = 5e-4, sphericity = 0.8,
#'                             direction = "up", quiet = TRUE)
#' head(curve$results[, c("flow_kg_h", "dP_bar", "lift_ratio")])
#' # Subcritical water at 150 degC / 40 bar (generic 1 L bed)
#' sfe_bed_hydraulics(flow = 6, temp = 150, pres = 40, fluid = "water", V = 1, HD = 4,
#'                    porosity = 0.4, dp = 5e-4)$results[, c("u_mm_s", "tau_min", "dP_bar")]
#'
#' @references
#' Ergun, S. (1952), 'Fluid flow through packed columns', \emph{Chem. Eng. Prog.} \strong{48} (2), pp. 89-94.
#'
#' Kunii, D., Levenspiel, O. (1991), \emph{Fluidization Engineering}, 2nd ed., Butterworth-Heinemann, Boston, chapter 3.
#'
#' Fogler, H.S. (1999), \emph{Elements of Chemical Reaction Engineering}, 3rd ed., Prentice Hall, Upper Saddle River,
#' CD-ROM Professional Reference Shelf R12.3 'Fluidized-bed reactors', Eqs. R12.3-2 to R12.3-5 (after Kunii & Levenspiel).
#'
#' Carman, P.C. (1937), 'Fluid flow through granular beds', \emph{Trans. Inst. Chem. Eng.} \strong{15}, pp. 150-166.
#'
#' Jones, D.P., Krier, H. (1983), 'Gas flow resistance measurements through packed beds at high Reynolds numbers',
#' \emph{J. Fluids Eng.} \strong{105} (2), pp. 168-172, DOI: \url{https://doi.org/10.1115/1.3240959}.
#'
#' Olatunde, G., Fasina, O. (2019), 'Modified Ergun equation for airflow through packed bed of loblolly pine grinds',
#' \emph{KONA Powder Part. J.} \strong{36}, pp. 232-240, DOI: \url{https://doi.org/10.14356/kona.2019003}.
#'
#' del Valle, J.M., de la Fuente, J.C., Uquiche, E., Zetzl, C., Brunner, G. (2011), 'Mass transfer and equilibrium
#' parameters on high-pressure CO2 extraction of plant essential oils', in Aguilera, J.M. et al. (eds.),
#' \emph{Food Engineering Interfaces}, Springer, New York, pp. 393-470, DOI:
#' \url{https://doi.org/10.1007/978-1-4419-7475-4_17}.
#'
#' Prado, J.M., Prado, G.H.C., Meireles, M.A.A. (2011), 'Scale-up study of supercritical fluid extraction process
#' for clove and sugarcane residue', \emph{J. Supercrit. Fluids} \strong{56} (3), pp. 231-237,
#' DOI: \url{https://doi.org/10.1016/j.supflu.2010.10.036}.
#'
#' Prado, J.M., Dalmolin, I., Carareto, N.D.D., Basso, R.C., Meirelles, A.J.A., Oliveira, J.V., Batista, E.A.C.,
#' Meireles, M.A.A. (2012), 'Supercritical fluid extraction of grape seed: Process scale-up, extract chemical
#' composition and economic evaluation', \emph{J. Food Eng.} \strong{109} (2), pp. 249-257,
#' DOI: \url{https://doi.org/10.1016/j.jfoodeng.2011.10.007}.
#'
#' Lack, E., Seidlitz, H. (1993), 'Commercial scale decaffeination of coffee and tea using supercritical CO2', in
#' King, M.B., Bott, T.R. (eds.), \emph{Extraction of Natural Products Using Near-Critical Solvents}, Blackie
#' Academic & Professional, Glasgow, pp. 101-139.
#'
#' Brunner, G. (1994), \emph{Gas Extraction: An Introduction to Fundamentals of Supercritical Fluids and the
#' Application to Separation Processes}, Steinkopff, Darmstadt (Topics in Physical Chemistry 4).
#'
#' Sovova, H., Jez, J., Bartlova, M., Stastova, J. (1995), 'Supercritical carbon dioxide extraction of black pepper',
#' \emph{J. Supercrit. Fluids} \strong{8} (4), pp. 295-301, DOI: \url{https://doi.org/10.1016/0896-8446(95)90004-7}.
#'
#' del Valle, J.M., Calderon, D., Nunez, G.A. (2019), 'Pressure drop may negatively impact supercritical CO2
#' extraction of citrus peel essential oils in an industrial-size extraction vessel', \emph{J. Supercrit. Fluids}
#' \strong{144}, pp. 108-121, DOI: \url{https://doi.org/10.1016/j.supflu.2018.09.005}.
#'
#' @seealso \code{\link{sfe_scaleup}}, \code{\link{sfe_fluid_props}}, \code{\link{h2o_viscosity}}, \code{\link{mt_correlation}}
sfe_bed_hydraulics <- function(flow, temp, pres, fluid = c("co2", "water"), etoh_frac = 0,
                               D = NULL, L = NULL, V = NULL, HD = NULL, mass = NULL, bed_density = NULL,
                               porosity = NULL, particle_density = NULL, dp, sphericity = 1,
                               direction = c("down", "up"), eos = c("spanwagner", "bender"),
                               dp_warn = 0.02, drho_warn = 0.01, lift_warn = 0.8, quiet = FALSE,
                               solid_density = NULL, pores = c("open", "closed")) {
  fluid <- match.arg(fluid)
  direction <- match.arg(direction)
  eos <- match.arg(eos)
  pores <- match.arg(pores)
  cl <- match.call()
  one <- function(x, nm) {
    if (!is.numeric(x) || length(x) != 1 || !is.finite(x)) stop("'", nm, "' must be a single number.")
    x
  }
  num1 <- function(x) if (is.null(x) || !length(x) || is.na(x[1])) NA_real_ else as.numeric(x[1])
  one(temp, "temp"); one(pres, "pres"); one(etoh_frac, "etoh_frac"); one(sphericity, "sphericity")
  if (missing(dp)) stop("'dp' (particle diameter, m) is required.")
  one(dp, "dp")
  if (!is.numeric(flow) || !length(flow) || any(!is.finite(flow)) || any(flow < 0))
    stop("'flow' must be a numeric vector of non-negative mass flows (kg/h).")
  if (pres <= 0) stop("'pres' must be positive (bar).")
  if (dp <= 0) stop("'dp' must be positive (m).")
  if (sphericity <= 0 || sphericity > 1) stop("'sphericity' must lie in (0, 1].")
  if (etoh_frac < 0 || etoh_frac > 0.5) stop("'etoh_frac' (ethanol mass fraction) must lie between 0 and 0.5.")
  if (fluid == "water" && etoh_frac > 0) stop("'etoh_frac' applies to CO2 only; use fluid = \"co2\" for CO2 + ethanol.")
  notes <- character(0)
  warns0 <- character(0)                   # input-consistency warnings (added before the hydraulic ones)

  ## --- Geometry, porosities, densities ---------------------------------------------------
  g <- .bed_geom(D = D, L = L, V = V, HD = HD, mass = mass, bed_density = bed_density)
  rb <- g$bed_density
  rp_in <- num1(particle_density)
  rs <- num1(solid_density)
  if (!is.na(rp_in) && rp_in <= 0) stop("'particle_density' must be positive (kg/m3).")
  if (!is.na(rs) && rs <= 0) stop("'solid_density' must be positive (kg/m3).")
  if (!is.na(rp_in) && !is.na(rs) && rp_in > rs * (1 + 1e-9))
    stop("The particle (envelope) density cannot exceed the solid (true) density: check 'particle_density' and 'solid_density'.")
  eps_tot <- if (!is.na(rb) && !is.na(rs)) 1 - rb / rs else NA_real_
  if (!is.na(eps_tot) && (eps_tot <= 0 || eps_tot >= 1))
    stop("The total porosity 1 - bed_density/solid_density is outside (0, 1); check the bed and solid densities.")
  eps <- num1(porosity)
  eps_src <- "given"
  if (is.na(eps)) {
    if (!is.na(rb) && !is.na(rp_in)) {
      eps <- 1 - rb / rp_in; eps_src <- "particle_density"
    } else if (!is.na(eps_tot)) {
      eps <- eps_tot; eps_src <- "solid_density"
    } else {
      stop("Give the bed 'porosity', or the bed density ('bed_density' or 'mass') and the 'particle_density' ",
           "(or the 'solid_density').")
    }
  }
  if (eps <= 0 || eps >= 1) stop("Bed porosity is outside (0, 1); check the bed and particle densities.")
  if (eps_src == "given" && !is.na(rb) && !is.na(rp_in) && abs(eps - (1 - rb / rp_in)) > 0.02)
    warns0 <- c(warns0, sprintf(paste0("The given porosity (%.3f) and 1 - bed_density/particle_density (%.3f) disagree: ",
                                       "the porosity is used for the pressure drop and the particle density for the bed weight."),
                                eps, 1 - rb / rp_in))
  if (eps_src == "solid_density")
    notes <- c(notes, paste0("Inter-particle porosity not given: the total porosity 1 - bed_density/solid_density (bed + ",
                             "particle pores) is used in the Ergun equation. It is an upper limit of the inter-particle ",
                             "porosity, so dP and lift_ratio are lower bounds and flow_lift_kg_h is an upper bound."))
  rp_est <- FALSE
  rp <- rp_in
  if (is.na(rp) && !is.na(rb)) {
    rp <- rb / (1 - eps); rp_est <- TRUE
    if (eps_src != "solid_density")
      notes <- c(notes, sprintf("Particle (envelope) density estimated as bed density / (1 - porosity) = %.0f kg/m3.", rp))
  }
  eps_p <- if (!is.na(rs) && !is.na(rp)) 1 - rp / rs else NA_real_
  if (!is.na(eps_p) && eps_p < -1e-6) {
    warns0 <- c(warns0, sprintf(paste0("The inter-particle porosity (%.3f) exceeds the total porosity 1 - bed_density/",
                                       "solid_density (%.3f): check the densities and the porosity."), eps, eps_tot))
    eps_p <- NA_real_
  } else if (!is.na(eps_p)) eps_p <- max(eps_p, 0)
  if (is.na(eps_tot) && !is.na(eps_p)) eps_tot <- eps + (1 - eps) * eps_p
  if (is.na(rp) && is.na(rb)) notes <- c(notes, "Bed-lift check not available: give the particle density or the bed density.")

  ## --- Fluid properties at the inlet -----------------------------------------------------
  w <- if (fluid == "co2") etoh_frac else 0
  if (fluid == "co2") {
    fp <- sfe_fluid_props(temp, pres, etoh_frac = w, eos = eos)
    rho <- fp$rho; mu <- fp$mu
  } else {
    psat <- .bed_h2o_psat(temp)
    if (is.na(psat)) stop("Water: 'temp' must lie between 0 and 373.946 degC (liquid region).")
    if (pres > 220.64) stop("Water: 'pres' must not exceed 220.64 bar (liquid-water density routine).")
    if (pres <= 0.9999 * psat)
      stop(sprintf("Water at %.4g degC boils below %.4g bar: the inlet pressure %.4g bar gives steam, not liquid.",
                   temp, psat, pres))
    rho <- .bed_h2o_rho(temp, pres)
    if (!is.finite(rho)) stop("Water density could not be computed at these conditions (too close to the critical point?).")
    mu <- h2o_viscosity(temp, rho = rho, units = "Pa.s")
  }
  if (!is.finite(rho) || !is.finite(mu) || rho <= 0 || mu <= 0) stop("Fluid properties could not be computed at these conditions.")

  ## --- Buoyant bed weight (Pa/m) -----------------------------------------------------------
  grav <- 9.80665
  Wb <- NA_real_; floats <- FALSE; w_basis <- NA_character_
  if (pores == "open" && !is.na(rs) && (!is.na(rb) || !is.na(rp))) {
    # open pores filled with solvent: only the skeleton is buoyed, W = rho_b (1 - rho/rho_s) g
    ms <- if (!is.na(rb)) rb else (1 - eps) * rp          # solids mass per bed volume
    Wb <- ms * (1 - rho / rs) * grav
    floats <- rs <= rho
    w_basis <- "solid"
  } else if (!is.na(rp)) {
    Wb <- (1 - eps) * (rp - rho) * grav
    if (pores == "closed") {
      floats <- rp <= rho; w_basis <- "envelope_closed"
    } else if (rp > rho) {
      w_basis <- "envelope"
      notes <- c(notes, paste0("Bed weight from the particle (envelope) density with empty pores: open pores fill with ",
                               "solvent, so the real buoyant weight is higher and lift_ratio is an upper bound (give ",
                               "'solid_density' for the exact value)."))
    } else {
      Wb <- NA_real_
      notes <- c(notes, sprintf(paste0("Bed-lift check not available: the particle (envelope) density (%.0f kg/m3) is not ",
        "above the solvent density (%.0f kg/m3). With open pores the pores fill with solvent and the bed still sinks if ",
        "the solid (true) density exceeds the solvent density: give 'solid_density' (or pores = \"closed\" for sealed ",
        "pores)."), rp, rho))
    }
  }

  ## --- Hydraulics (vectorised over the flow) --------------------------------------------
  A <- g$A; Lb <- g$L
  dpe <- sphericity * dp
  Qt <- flow / (1 - w)                     # total solvent, kg/h
  u <- Qt / 3600 / (rho * A)               # m/s
  k1 <- 150 * mu * (1 - eps)^2 / (eps^3 * dpe^2)
  k2 <- 1.75 * rho * (1 - eps) / (eps^3 * dpe)
  grad <- k1 * u + k2 * u^2                # Pa/m
  dP <- grad * Lb / 1e5                    # bar (frictional)
  eps_h <- if (pores == "open" && !is.na(eps_tot)) eps_tot else eps     # solvent-filled void fraction
  tau <- ifelse(Qt > 0, eps_h * A * Lb * rho / (Qt / 3600) / 60, Inf)
  Re <- rho * u * dp / mu
  Re_m <- rho * u * dpe / (mu * (1 - eps))
  head_bar <- rho * grav * Lb / 1e5        # hydrostatic head, bar
  P_out <- pres - dP - (if (direction == "up") head_bar else -head_bar)
  rho_out <- if (fluid == "co2") {
    ok <- P_out > 0
    r <- rep(NA_real_, length(P_out))
    if (any(ok)) r[ok] <- suppressWarnings(sfe_fluid_props(temp, P_out[ok], etoh_frac = w, eos = eos)$rho)
    r
  } else vapply(P_out, function(p) .bed_h2o_rho(temp, min(p, 220.64)), numeric(1))
  # (the liquid-water density routine ends at 220.64 bar, which a downflow head can exceed slightly near that inlet
  # limit; the outlet density is then taken at 220.64 bar, so rho_out is NA only for steam or P_out <= 0)
  drho <- 100 * (rho - rho_out) / rho
  # liquid CO2 (below Tc, no co-solvent): boiling in the bed when the outlet falls below the vapour pressure
  psat_co2 <- if (fluid == "co2" && w == 0 && temp < 30.978 && temp > -56.558)
    .co2_psat(temp + 273.15) / 1e5 else NA_real_
  co2_boil <- if (is.na(psat_co2) || pres < psat_co2) rep(FALSE, length(P_out)) else P_out > 0 & P_out < psat_co2
  lift_ratio <- if (is.na(Wb)) rep(NA_real_, length(u)) else if (floats) rep(Inf, length(u)) else grad / Wb
  u_lift <- if (is.na(Wb) || floats) NA_real_ else (-k1 + sqrt(k1^2 + 4 * k2 * Wb)) / (2 * k2)
  flow_lift <- u_lift * rho * A * 3600 * (1 - w)
  dP_lift <- if (is.na(Wb) || floats) NA_real_ else Wb * Lb / 1e5
  pos <- flow > 0

  res <- data.frame(
    flow_kg_h = flow, flow_total_kg_h = Qt, u_mm_s = u * 1000, u_int_mm_s = u / eps * 1000,
    Re = Re, Re_m = Re_m, tau_min = tau, dPdL_bar_m = grad / 1e5, dP_bar = dP, dP_pct = 100 * dP / pres,
    visc_frac = ifelse(grad > 0, k1 * u / grad, 1), P_out_bar = P_out, rho_in = rho, rho_out = rho_out,
    drho_pct = drho, dP_static_bar = head_bar, lift_ratio = lift_ratio,
    dP_lift_bar = dP_lift, flow_lift_kg_h = flow_lift, stringsAsFactors = FALSE)
  res$lift <- pos & direction == "up" & !is.na(lift_ratio) & lift_ratio >= 1
  res$near_lift <- pos & direction == "up" & !is.na(lift_ratio) & lift_ratio >= lift_warn & lift_ratio < 1
  res$compaction <- pos & direction == "down" & !is.na(lift_ratio) & lift_ratio >= 1
  res$high_dp <- pos & dP >= dp_warn * pres
  res$high_drho <- pos & !is.na(drho) & drho >= 100 * drho_warn
  res$flashing <- pos & (if (fluid == "water") is.na(rho_out) else (P_out <= 0 | co2_boil))
  res$Re_high <- pos & Re_m > 1000

  ## --- Warnings (each names the lowest flow at which it occurs when several flows are given) ---------------
  multi <- length(flow) > 1
  warns <- warns0
  add <- function(flag, msg_fun) {
    i <- which(flag)
    if (!length(i)) return(invisible())
    i <- i[which.min(flow[i])]
    warns <<- c(warns, paste0(if (multi) sprintf("From %.4g kg/h: ", flow[i]) else "", msg_fun(i)))
  }
  ergun_caveat <- paste0("Ergun estimate; compressible or agglomerating plant beds can lift at a lower flow, ",
                         "Lack & Seidlitz 1993")
  if (floats && any(pos)) {
    warns <- c(warns, if (w_basis == "solid")
      sprintf(paste0("The particles (solid density %.0f kg/m3) are not denser than the solvent (%.0f kg/m3): ",
                     "buoyancy lifts the bed, which must be restrained by a top frit or basket lid%s."),
              rs, rho, if (direction == "down") " (in downflow only the drag holds it down)" else "")
      else sprintf(paste0("The particles (%.0f kg/m3, closed pores%s) are not denser than the solvent (%.0f kg/m3): ",
                          "buoyancy lifts the bed, which must be restrained by a top frit or basket lid%s."),
                   rp, if (rp_est) ", estimated from the bed density and porosity" else "", rho,
                   if (direction == "down") " (in downflow only the drag holds it down)" else ""))
  } else {
    add(res$lift, function(i) sprintf(paste0("Upflow: the frictional pressure gradient (%.3g bar/m) exceeds the buoyant ",
      "bed weight (%.3g bar/m; ratio %.2f): the bed will lift / fluidise, or be pressed against a top frit. Keep the ",
      "flow below %.4g kg/h (%s) or use downflow."), grad[i] / 1e5, Wb / 1e5, lift_ratio[i], flow_lift, ergun_caveat))
    add(res$near_lift, function(i) sprintf(paste0("Upflow: the drag carries %.0f%% of the buoyant bed weight; the bed ",
      "lifts at %.4g kg/h (%s)."), 100 * lift_ratio[i], flow_lift, ergun_caveat))
    add(res$compaction, function(i) sprintf(paste0("Downflow: the drag (%.3g bar/m) exceeds the buoyant bed weight ",
      "(%.3g bar/m): the bottom of the bed carries %.2f times its own weight, so compressible (plant) beds may compact ",
      "and the pressure drop rise (heuristic threshold, not a validated criterion)."), grad[i] / 1e5, Wb / 1e5,
      1 + lift_ratio[i]))
  }
  add(res$flashing, function(i) {
    if (fluid == "water" && P_out[i] > 0)
      sprintf(paste0("The outlet pressure (%.4g bar) is below the saturation pressure of water at %.4g degC (%.4g bar): ",
                     "the water would flash to steam; raise the back-pressure."), P_out[i], temp, .bed_h2o_psat(temp))
    else if (fluid == "co2" && P_out[i] > 0)
      sprintf(paste0("The outlet pressure (%.4g bar) is below the vapour pressure of liquid CO2 at %.4g degC (%.4g bar): ",
                     "the CO2 would boil in the bed; raise the back-pressure."), P_out[i], temp, psat_co2)
    else sprintf(paste0("The outlet pressure would fall to %.4g bar (frictional pressure drop %.4g bar, hydrostatic ",
                        "head %+.3g bar): this flow is not feasible."), P_out[i], dP[i],
                 if (direction == "up") -rep_len(head_bar, length(P_out))[i] else rep_len(head_bar, length(P_out))[i])
  })
  add(res$high_dp & !res$flashing, function(i) sprintf(paste0("The pressure drop (%.3g bar) is %.1f%% of the inlet ",
    "pressure."), dP[i], 100 * dP[i] / pres))
  add(res$high_drho, function(i) sprintf(paste0("The solvent density falls by %.2f%% across the bed (%.1f -> %.1f kg/m3, ",
    "hydrostatic head included); solubility falls more steeply than density, so tall beds at low pressure extract ",
    "more slowly (del Valle et al. 2019). The inlet-property estimate becomes less accurate."), drho[i], rho, rho_out[i]))
  add(res$Re_high, function(i) sprintf(paste0("The Ergun Reynolds number (%.0f) exceeds 1000: Ergun's constants are ",
    "uncertain in this range (Jones & Krier 1983)."), Re_m[i]))

  notes <- c(notes,
    sprintf("Ergun (1952) pressure drop with inlet properties (rho %.1f kg/m3, mu %.4g Pa s), effective diameter phi*dp = %.4g mm.",
            rho, mu, dpe * 1000),
    sprintf(paste0("Hydrostatic head rho*g*L = %.3g bar: not part of the frictional pressure drop, but it %s the outlet ",
                   "pressure (outlet at the %s), which is used for rho_out and drho_pct."),
            head_bar, if (direction == "up") "lowers" else "raises", if (direction == "up") "top" else "bottom"))
  if (pores == "open" && !is.na(eps_tot) && eps_h > eps)
    notes <- c(notes, sprintf(paste0("Residence time from the total porosity %.3f (solvent in the open particle pores ",
                                     "included); inter-particle porosity %.3f."), eps_tot, eps))
  if (any(pos) && all(Re_m[pos] < 1))
    notes <- c(notes, paste0("Creeping flow (Re_m < 1): Ergun reduces to Blake-Kozeny (constant 150); the Carman-Kozeny ",
                             "constant 180 would give about 20% higher pressure drop."))
  if (direction == "down" && !floats && !is.na(Wb))
    notes <- c(notes, "Downflow: the drag adds to the bed weight; lift_ratio is the extra load relative to the buoyant bed weight.")

  if (!quiet) for (wm in warns) warning(wm, call. = FALSE)
  structure(list(results = res,
                 bed = list(D = g$D, L = Lb, A = A, V_L = g$Vb * 1000, HD = g$HD, mass = g$mass, bed_density = rb,
                            porosity = eps, porosity_source = eps_src, porosity_total = eps_tot,
                            porosity_particle = eps_p, particle_density = rp, particle_density_estimated = rp_est,
                            solid_density = rs, pores = pores, weight_basis = w_basis, bed_weight_Pa_m = Wb,
                            dp = dp, sphericity = sphericity, direction = direction),
                 fluid = list(fluid = fluid, temp = temp, pres = pres, etoh_frac = w, rho = rho, mu = mu, eos = eos),
                 warnings = warns, notes = notes, call = cl),
            class = c("sfe_bed_hydraulics", "list"))
}

#' @title Print a packed-bed hydraulics result
#'
#' @description Compact console display of an \code{\link{sfe_bed_hydraulics}} result: bed and fluid,
#' the key columns of the results table, warnings and notes.
#'
#' @param x An object of class \code{"sfe_bed_hydraulics"}.
#' @param digits Significant digits. Default 4.
#' @param ... Ignored.
#'
#' @return \code{x}, invisibly.
#' @export
print.sfe_bed_hydraulics <- function(x, digits = 4, ...) {
  b <- x$bed; f <- x$fluid
  cat(sprintf("Packed-bed hydraulics (%s, %sflow): %s at %g bar / %g degC; rho %.1f kg/m3, mu %.4g Pa s\n",
              if (f$fluid == "co2") (if (f$etoh_frac > 0) sprintf("CO2 + %.1f wt%% ethanol", 100 * f$etoh_frac) else "CO2") else "water",
              b$direction, "inlet", f$pres, f$temp, f$rho, f$mu))
  cat(sprintf("Bed: D %.4g m, L %.4g m (L/D %.3g, %.4g L), porosity %.3f%s, dp %.4g mm, sphericity %.2f%s%s\n\n",
              b$D, b$L, b$HD, b$V_L, b$porosity,
              if (identical(b$porosity_source, "solid_density")) " (total, from the solid density)" else "",
              b$dp * 1000, b$sphericity,
              if (is.na(b$particle_density) || identical(b$porosity_source, "solid_density")) "" else
                sprintf(", particle density %.0f kg/m3", b$particle_density),
              if (is.null(b$solid_density) || is.na(b$solid_density)) "" else
                sprintf(", solid density %.0f kg/m3 (total porosity %.3f)", b$solid_density, b$porosity_total)))
  cols <- c("flow_kg_h", "u_mm_s", "Re", "tau_min", "dPdL_bar_m", "dP_bar", "drho_pct", "lift_ratio")
  s <- x$results[, cols]
  s[] <- lapply(s, signif, digits = digits)
  print(s, row.names = FALSE)
  if (is.finite(x$results$flow_lift_kg_h[1]))
    cat(sprintf("\nBed lift (incipient fluidisation) at %.4g kg/h (pressure drop %.4g bar).\n",
                x$results$flow_lift_kg_h[1], x$results$dP_lift_bar[1]))
  if (length(x$warnings)) cat("\nWarnings:\n", paste0("  - ", x$warnings, collapse = "\n"), "\n", sep = "")
  if (length(x$notes)) cat("\nNotes:\n", paste0("  - ", x$notes, collapse = "\n"), "\n", sep = "")
  invisible(x)
}
