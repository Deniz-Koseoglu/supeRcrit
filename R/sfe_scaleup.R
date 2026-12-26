#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# SFE scale-up calculator: lab extractor -> industrial extractor(s)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Internal: resolve vessel + bed geometry from a named list/vector.
# Accepts V (L), D (m), H (m), HD (H/D ratio), mass (kg), bed_density (kg/m3).
# Returns D, H (vessel), V (m3, vessel), A (m2), L (bed length, m), Vb (bed volume, m3),
# mass (kg), bed_density (kg/m3).
.sfe_geom <- function(x, label, hd_default = NULL, bed_density_default = NULL) {
  g <- function(nm) if (!is.null(x[[nm]]) && !is.na(x[[nm]])) as.numeric(x[[nm]]) else NA_real_
  V <- g("V") / 1000; D <- g("D"); H <- g("H"); HD <- g("HD")
  if (is.na(V)) {
    if (is.na(D) || is.na(H)) stop("'", label, "' needs the vessel volume 'V' (L) or both 'D' and 'H' (m).")
    V <- pi * D^2 / 4 * H
  } else if (is.na(D) && is.na(H)) {
    if (is.na(HD)) HD <- hd_default
    if (is.null(HD) || is.na(HD))
      stop("'", label, "': with only 'V' given, supply 'D', 'H' or 'HD' (height/diameter ratio).")
    D <- (4 * V / (pi * HD))^(1/3)
    H <- HD * D
  } else if (is.na(D)) {
    D <- sqrt(4 * V / (pi * H))
  } else if (is.na(H)) {
    H <- V / (pi * D^2 / 4)
  } else if (abs(pi * D^2 / 4 * H - V) / V > 0.02) {
    stop("'", label, "': 'V', 'D' and 'H' are inconsistent (V differs from pi*D^2/4*H by > 2%).")
  }
  if (any(c(V, D, H) <= 0)) stop("'", label, "': geometry values must be positive.")
  A <- pi * D^2 / 4
  mass <- g("mass"); rb <- g("bed_density")
  if (is.na(rb) && is.na(mass)) rb <- if (is.null(bed_density_default)) NA_real_ else bed_density_default
  if (is.na(mass) && is.na(rb)) stop("'", label, "' needs the loaded 'mass' (kg) or the 'bed_density' (kg/m3).")
  if (is.na(rb)) rb <- mass / V           # full vessel
  if (is.na(mass)) mass <- rb * V         # full vessel at the given bed density
  L <- mass / (rb * A)
  if (L > H * 1.001) stop("'", label, "': the bed (", signif(mass, 4), " kg at ", signif(rb, 4),
                          " kg/m3) does not fit in the vessel (bed length ", signif(L, 3), " m > H = ",
                          signif(H, 3), " m).")
  list(D = D, H = H, V = V, A = A, L = min(L, H), Vb = A * min(L, H), mass = mass, bed_density = rb)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# SFE scale-up
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Scale up a supercritical CO2 extraction from laboratory to industrial vessels
#'
#' @description Maps a laboratory-scale SFE run (vessel geometry, charge, particle size, CO2 flow,
#' extraction time and, optionally, the measured kinetic curve) onto a target industrial extractor
#' under three classical scale-up criteria, and reports the required CO2 flow, superficial velocity,
#' residence time, solvent-to-feed ratio, expected extraction time, geometric and hydrodynamic
#' changes (H/D, Reynolds number, external mass-transfer coefficient) and pump feasibility.
#'
#' @param lab Named \code{list} (or named numeric vector) describing the laboratory run:
#' \describe{
#'   \item{V}{Vessel volume (L); or give \code{D} and \code{H}.}
#'   \item{D, H}{Inner diameter and height (m).}
#'   \item{mass}{Loaded (wet) mass of raw material (kg).}
#'   \item{bed_density}{Bulk (bed) density (kg/m3). If \code{mass} is given without it, the vessel is
#'   assumed full: \code{bed_density = mass / V}. If both are given, the bed may be shorter than the vessel.}
#'   \item{dp}{Mean particle diameter (m).}
#'   \item{flow}{CO2 mass flow rate (kg/h).}
#'   \item{time}{Extraction time (min) at which the lab yield was reached.}
#'   \item{porosity}{\strong{Inter-particle} bed porosity (optional), as used by the Ergun equation of
#'   \code{\link{sfe_bed_hydraulics}}. Otherwise computed as \code{1 - bed_density/particle_density} when
#'   \code{particle_density} is given; else, when \code{solid_density} is given, the total porosity
#'   \code{1 - bed_density/solid_density} is used in its place (an upper limit, so the Ergun pressure drop is a lower
#'   bound); else assumed 0.4 (this sets \code{tau_min} and, strongly, the Ergun \code{dP_bar}, \code{dPdL_bar_m} and
#'   \code{drho_pct}, which scale as \eqn{(1-\varepsilon)^2/\varepsilon^3} in the viscous regime; \code{lift_ratio}
#'   is then \code{NA}).}
#'   \item{particle_density}{Particle \strong{envelope} density (kg/m3, optional): dry particle mass per particle
#'   volume including the internal pores. With it \code{1 - bed_density/particle_density} is the inter-particle
#'   porosity. Do not enter the helium-pycnometer true density here: with it the same expression gives the total
#'   porosity of bed plus particles (del Valle et al. 2011, Eq. 17.23), which under-estimates the Ergun pressure drop.}
#'   \item{solid_density}{Solid (true, skeletal) density (kg/m3, optional), e.g. by helium pycnometry as in Prado
#'   et al. (2011, 2012). Gives the total porosity \code{1 - bed_density/solid_density} (bed plus open particle pores),
#'   which is used for the solvent residence time \code{tau_min}, the \code{"residence"} criterion and the buoyant
#'   bed weight of the lift check. The target inherits it. If it is known for one scale only (e.g. given in
#'   \code{target} but not in \code{lab}), \code{tau_min} and the \code{"residence"} criterion use the bed porosity
#'   at both scales, so that the two scales are compared on the same basis.}
#' }
#' @param target Named \code{list} describing one industrial vessel: \code{V} (L) or \code{D} and
#' \code{H} (m) or \code{V} with \code{HD}; optional \code{mass}, \code{bed_density}, \code{dp},
#' \code{porosity}, \code{particle_density}, \code{solid_density} (defaults: lab values; the target porosity
#' follows the laboratory route, e.g. it is recomputed from the target bed density when the lab porosity came from a
#' density; with only \code{V} the lab H/D is kept, i.e. geometric similarity), and \code{n_vessels} (number of
#' identical vessels extracted simultaneously in parallel, sharing the CO2 pump; default 1).
#' @param criterion Criterion used for the returned industrial curve and the headline result:
#' \code{"sf"} (constant solvent-to-feed ratio and extraction time), \code{"residence"} (constant solvent
#' residence time in the bed, i.e. constant CO2 mass flow per bed volume) or \code{"velocity"}
#' (constant superficial velocity). All three are always reported in \code{$summary}.
#' @param temp,pres Extraction temperature (degC) and pressure (bar), identical at both scales.
#' @param etoh_frac Ethanol co-solvent mass fraction in the total solvent (0-0.5). Affects fluid
#' density/viscosity and the reported co-solvent flow; S/F ratios are on a CO2 basis.
#' @param curve Optional lab kinetic curve: \code{data.frame} whose first two columns (or columns named
#' \code{time} and \code{yield}) are extraction time (min) and cumulative yield (any unit, e.g. %).
#' @param pump_max Optional maximum CO2 pump capacity (kg/h, total for all parallel vessels).
#' @param target_time Industrial extraction time (min) for the \code{"sf"} criterion. Defaults to the lab time.
#' @param D12 Solute diffusion coefficient (m2/s) used for the external mass-transfer comparison
#' (\code{\link{mt_correlation}}). The ratio \code{kf/kf_lab} is insensitive to it. Default \code{1e-8}.
#' @param mt_method Sherwood correlation for the \code{kf} comparison (default \code{"wakao_kaguei"}).
#' @param hd_tol Warn when the industrial bed H/D differs from the lab one by more than this factor (default 2).
#' @param u_tol Warn when the superficial velocity changes by more than this factor (default 2).
#' @param eos CO2 equation of state (see \code{\link{co2dens}}).
#' @param sphericity Particle sphericity (0-1] used for the Ergun pressure drop (both scales; see
#' \code{\link{sfe_bed_hydraulics}}). Default \code{1}.
#' @param direction Flow direction through the beds, \code{"down"} (default) or \code{"up"}; decides whether
#' the drag/bed-weight ratio is reported as a bed-lift (upflow) or compaction (downflow) warning, and on which side
#' the outlet (and so the sign of the hydrostatic head in \code{drho_pct}) lies. Industrial extractors are often run
#' in upflow, usually with a top frit or basket (del Valle et al. 2011, p. 427; Lack & Seidlitz 1993, p. 121); see
#' \code{\link{sfe_bed_hydraulics}}.
#'
#' @details
#' With \eqn{M} the charge (kg), \eqn{Q} the CO2 mass flow (kg/h), \eqn{A} the vessel cross-section,
#' \eqn{L} the bed length, \eqn{\varepsilon} the solvent-filled void fraction of the bed and \eqn{\rho} the solvent
#' density at extraction conditions, the scale-up quantities are: S/F \eqn{= Q t / M}; superficial velocity
#' \eqn{u = Q / (\rho A)}; solvent residence time in the bed \eqn{\tau = \varepsilon A L \rho / Q};
#' \eqn{Re = \rho u d_p / \mu}. \eqn{\varepsilon} is the total porosity \code{1 - bed_density/solid_density}
#' (\code{porosity_total}; the definition of Prado et al. 2011, 2012) when the solid density is known for both scales,
#' otherwise the bed porosity at both scales. The criteria fix the industrial flow as follows:
#' \itemize{
#' \item \code{"sf"}: \eqn{Q_{ind} = (S/F)_{lab} M_{ind} / t_{ind}} with \eqn{t_{ind}} = \code{target_time}
#' (default lab time). This is the criterion validated by Prado et al. (2012) and Martinez & Rosa
#' (and earlier del Valle et al.) for beds controlled by solubility/external transfer: plotted against
#' S/F, lab and industrial curves coincide.
#' \item \code{"residence"}: \eqn{Q_{ind} = Q_{lab} (\varepsilon V_b)_{ind} / (\varepsilon V_b)_{lab}}
#' - constant solvent residence time, i.e. constant mass flow per unit bed volume (de Melo et al., 2014,
#' recommend keeping \eqn{Q/M} or the residence time when the bed density changes between scales).
#' \item \code{"velocity"}: \eqn{Q_{ind} = Q_{lab} A_{ind} / A_{lab}} - constant superficial velocity,
#' preserving the external mass-transfer coefficient (\eqn{k_f} depends on \eqn{Re}) but stretching the
#' extraction time in proportion to bed length.
#' }
#' \code{time_min} in the summary is the time needed to reach the lab S/F (and hence, under
#' solubility-/S/F-controlled kinetics, the lab yield) with the industrial flow:
#' \eqn{t = (S/F)_{lab} M / Q}. For purely diffusion-controlled (late, falling-rate) extraction the
#' yield instead depends on time alone and the lab time applies; the returned curve gives both limits.
#' Equal particle size, pre-treatment, moisture, T, P and flow direction are assumed.
#'
#' When \code{pump_max} is exceeded, the summary also reports \code{time_at_pump_min}, the time to reach
#' the lab S/F if the pump runs at its maximum.
#'
#' Bed hydraulics are evaluated for every row with \code{\link{sfe_bed_hydraulics}} (per vessel): the Ergun
#' pressure drop \code{dP_bar} (frictional) and gradient \code{dPdL_bar_m} with the inter-particle porosity, the
#' solvent density drop across the bed \code{drho_pct} (evaluated at the outlet pressure, which includes the
#' hydrostatic head: lower at the top outlet in upflow, higher at the bottom outlet in downflow), the ratio of
#' frictional pressure gradient to the buoyant bed weight \code{lift_ratio} and the flow at which an upflow bed would
#' lift, \code{flow_lift_kg_h}. The buoyant bed weight is \eqn{\rho_b (1-\rho/\rho_s) g} when the solid density is
#' given (open pores filled with solvent), else \eqn{(1-\varepsilon)(\rho_p-\rho)g} with the particle (envelope)
#' density \code{particle_density} or its estimate \eqn{\rho_b/(1-\varepsilon)} when the porosity is given (a lower
#' bound for open pores); with the assumed porosity of 0.4 the ratio is \code{NA}. With the assumed porosity of 0.4,
#' \code{dP_bar}, \code{dPdL_bar_m} and \code{drho_pct} are computed with \eqn{\varepsilon = 0.4} and are only
#' indicative. Ergun's constants were fitted to rigid particles: compressible or agglomerating plant beds can show
#' higher gradients (Lack & Seidlitz 1993, p. 134), so treat \code{dP_bar} as an estimate that may be low and
#' \code{flow_lift_kg_h} as an upper limit. Hydraulic warnings (bed lift in upflow, compaction in downflow, large
#' pressure or density drop) are added for the laboratory row and the chosen criterion. Tall industrial beds at low
#' pressure can extract markedly slower than the isobaric laboratory bed because of the pressure (density) drop
#' (del Valle et al. 2019).
#'
#' @return An object of class \code{"sfe_scaleup"} (a \code{list}) with:
#' \describe{
#'   \item{summary}{\code{data.frame}, one row for the lab and one per criterion: \code{scale},
#'   \code{criterion}, \code{chosen}, \code{n_vessels}, \code{V_L}, \code{D_m}, \code{H_m}, \code{L_bed_m},
#'   \code{HD} (bed length/diameter), \code{mass_kg} (per vessel), \code{bed_density}, \code{porosity},
#'   \code{flow_kg_h} (CO2 per vessel), \code{flow_total_kg_h}, \code{etoh_kg_h} (co-solvent, total),
#'   \code{u_mm_s} (superficial velocity), \code{tau_min} (residence time), \code{sf_rate_h} (S/F
#'   per hour), \code{time_min}, \code{sf_end}, \code{sf_at_lab_time}, \code{Re}, \code{kf_m_s},
#'   \code{HD_ratio}, \code{u_ratio}, \code{Re_ratio}, \code{kf_ratio}, \code{flow_ratio}, \code{pump_ok},
#'   \code{time_at_pump_min}, the bed hydraulics \code{dP_bar} (Ergun pressure drop per vessel),
#'   \code{dPdL_bar_m}, \code{drho_pct}, \code{lift_ratio} and \code{flow_lift_kg_h} (per vessel), and
#'   \code{porosity_total} (total porosity from the solid density, \code{NA} without it). \code{porosity} is the
#'   porosity used by the Ergun equation.}
#'   \item{curve}{\code{NULL} or a \code{data.frame} for the chosen criterion: \code{time_lab_min},
#'   \code{yield}, \code{sf}, \code{time_ind_min} (S/F-controlled mapping: same yield at same S/F),
#'   \code{time_ind_diff_min} (diffusion-controlled limit: same yield at same time) and, if the pump is
#'   insufficient, \code{time_ind_pump_min}.}
#'   \item{warnings}{\code{character} vector of scale-up warnings for the chosen criterion (also emitted
#'   via \code{warning()}); the other criteria can be judged from \code{u_ratio} and \code{pump_ok} in
#'   \code{$summary}.}
#'   \item{notes}{\code{character} vector of assumptions used.}
#'   \item{fluid}{\code{data.frame} of solvent properties (\code{\link{sfe_fluid_props}}).}
#'   \item{criterion, call}{The chosen criterion and the call.}
#' }
#' @export
#'
#' @examples
#' lab <- list(V = 0.1, D = 0.03, mass = 0.05, dp = 5e-4, flow = 0.6, time = 180)
#' oec <- data.frame(time = c(0, 15, 30, 60, 90, 120, 180),
#'                   yield = c(0, 1.6, 3.0, 5.0, 6.1, 6.7, 7.2))
#' res <- sfe_scaleup(lab, target = list(V = 100, HD = 4, n_vessels = 2),
#'                    criterion = "sf", temp = 40, pres = 300, curve = oec, pump_max = 1000)
#' res
#' res$curve
#'
#' # Validation: grape-seed scale-up of Prado et al. (2012), Table 1, from a 290 mL laboratory vessel (280 g at
#' # 966 kg/m3, H/D 2.31, 0.128e-3 kg/s CO2, 300 min) to a 5.15 L pilot vessel (4.677 kg at 908 kg/m3, H/D 5.94),
#' # 35 MPa / 313 K, dp 0.779 mm, solid density 1408 kg/m3 (helium pycnometry). The constant-S/F criterion gives
#' # 7.70 kg/h CO2, the published pilot flow (2.14e-3 kg/s); the laboratory residence time is 11 min as in the paper.
#' pr <- suppressWarnings(sfe_scaleup(
#'   lab = list(V = 0.290, HD = 2.31, mass = 0.280, bed_density = 966, dp = 7.79e-4, flow = 0.128e-3 * 3600,
#'              time = 300, solid_density = 1408),
#'   target = list(V = 5.15, HD = 5.94, mass = 4.677, bed_density = 908), criterion = "sf", temp = 40, pres = 350))
#' pr$summary[, c("scale", "criterion", "flow_kg_h", "u_mm_s", "tau_min", "porosity_total", "dP_bar")]
#'
#' @references
#' Prado, J.M., Dalmolin, I., Carareto, N.D.D., Basso, R.C., Meirelles, A.J.A., Oliveira, J.V., Batista, E.A.C.,
#' Meireles, M.A.A. (2012), 'Supercritical fluid extraction of grape seed: Process scale-up, extract chemical
#' composition and economic evaluation', \emph{J. Food Eng.} \strong{109} (2), pp. 249-257,
#' DOI: \url{https://doi.org/10.1016/j.jfoodeng.2011.10.007}.
#'
#' Prado, J.M., Prado, G.H.C., Meireles, M.A.A. (2011), 'Scale-up study of supercritical fluid extraction process
#' for clove and sugarcane residue', \emph{J. Supercrit. Fluids} \strong{56} (3), pp. 231-237,
#' DOI: \url{https://doi.org/10.1016/j.supflu.2010.10.036}.
#'
#' de Melo, M.M.R., Silvestre, A.J.D., Silva, C.M. (2014), 'Supercritical fluid extraction of vegetable matrices:
#' Applications, trends and future perspectives of a convincing green technology', \emph{J. Supercrit. Fluids}
#' \strong{92}, pp. 115-176, DOI: \url{https://doi.org/10.1016/j.supflu.2014.04.007}.
#'
#' del Valle, J.M. (2015), 'Extraction of natural compounds using supercritical CO2: Going from the laboratory
#' to the industrial application', \emph{J. Supercrit. Fluids} \strong{96}, pp. 180-199,
#' DOI: \url{https://doi.org/10.1016/j.supflu.2014.10.001}.
#'
#' del Valle, J.M., Calderon, D., Nunez, G.A. (2019), 'Pressure drop may negatively impact supercritical CO2
#' extraction of citrus peel essential oils in an industrial-size extraction vessel', \emph{J. Supercrit. Fluids}
#' \strong{144}, pp. 108-121, DOI: \url{https://doi.org/10.1016/j.supflu.2018.09.005}.
#'
#' del Valle, J.M., de la Fuente, J.C., Uquiche, E., Zetzl, C., Brunner, G. (2011), 'Mass transfer and equilibrium
#' parameters on high-pressure CO2 extraction of plant essential oils', in Aguilera, J.M. et al. (eds.),
#' \emph{Food Engineering Interfaces}, Springer, New York, pp. 393-470, DOI:
#' \url{https://doi.org/10.1007/978-1-4419-7475-4_17}.
#'
#' Lack, E., Seidlitz, H. (1993), 'Commercial scale decaffeination of coffee and tea using supercritical CO2', in
#' King, M.B., Bott, T.R. (eds.), \emph{Extraction of Natural Products Using Near-Critical Solvents}, Blackie
#' Academic & Professional, Glasgow, pp. 101-139.
#'
#' @seealso \code{\link{mt_correlation}}, \code{\link{sfe_fluid_props}}, \code{\link{sfe_bed_hydraulics}}, \code{\link{bicmod}}
sfe_scaleup <- function(lab, target, criterion = c("sf", "residence", "velocity"),
                        temp = 40, pres = 300, etoh_frac = 0, curve = NULL, pump_max = NULL,
                        target_time = NULL, D12 = 1e-8, mt_method = "wakao_kaguei",
                        hd_tol = 2, u_tol = 2, eos = c("spanwagner", "bender"),
                        sphericity = 1, direction = c("down", "up")) {
  criterion <- match.arg(criterion)
  eos <- match.arg(eos)
  direction <- match.arg(direction)
  if (!is.numeric(sphericity) || length(sphericity) != 1 || !is.finite(sphericity) || sphericity <= 0 || sphericity > 1)
    stop("'sphericity' must be a single number in (0, 1].")
  cl <- match.call()
  if (is.numeric(lab)) lab <- as.list(lab)
  if (is.numeric(target)) target <- as.list(target)
  if (!is.list(lab) || is.null(names(lab))) stop("'lab' must be a named list or named numeric vector.")
  if (!is.list(target) || is.null(names(target))) stop("'target' must be a named list or named numeric vector.")
  for (nm in c("dp", "flow", "time")) {
    if (is.null(lab[[nm]]) || !is.numeric(lab[[nm]]) || is.na(lab[[nm]]) || lab[[nm]] <= 0)
      stop("'lab$", nm, "' must be a single positive number (dp in m, flow in kg/h, time in min).")
  }
  if (!is.null(pump_max) && (!is.numeric(pump_max) || pump_max <= 0)) stop("'pump_max' must be a positive number (kg/h).")
  notes <- character(0)
  warns <- character(0)

  ## --- Geometry --------------------------------------------------------------
  gl <- .sfe_geom(lab, "lab")
  gt <- .sfe_geom(target, "target", hd_default = gl$H / gl$D, bed_density_default = gl$bed_density)
  hd_given <- any(c("D", "H", "HD") %in% names(target))
  if (!hd_given) notes <- c(notes, sprintf("Target H/D not given: lab vessel H/D (%.2f) kept (geometric similarity).", gl$H / gl$D))
  nv <- if (is.null(target$n_vessels)) 1 else as.numeric(target$n_vessels)
  if (nv < 1 || nv != round(nv)) stop("'target$n_vessels' must be a positive integer.")

  # Porosity used by the Ergun equation (inter-particle): given > 1 - rb/particle (envelope) density >
  # 1 - rb/solid density (total porosity, an upper limit) > assumed 0.4. The target follows the lab route.
  dens <- function(x, nm) if (!is.null(x[[nm]]) && !is.na(x[[nm]])) as.numeric(x[[nm]]) else NA_real_
  for (nm in c("particle_density", "solid_density")) {
    v <- dens(lab, nm)
    if (is.finite(v) && v <= 0) stop("'lab$", nm, "' must be positive (kg/m3).")
    if (is.null(target[[nm]]) && !is.null(lab[[nm]])) target[[nm]] <- lab[[nm]]
  }
  poro <- function(x, rb) {
    if (is.finite(dens(x, "porosity"))) return(list(eps = dens(x, "porosity"), src = "given"))
    if (is.finite(dens(x, "particle_density"))) return(list(eps = 1 - rb / dens(x, "particle_density"), src = "particle_density"))
    if (is.finite(dens(x, "solid_density"))) return(list(eps = 1 - rb / dens(x, "solid_density"), src = "solid_density"))
    list(eps = NA_real_, src = NA_character_)
  }
  pl <- poro(lab, gl$bed_density)
  eps_l <- pl$eps
  eps_assumed <- is.na(eps_l)
  if (eps_assumed) {
    eps_l <- 0.4
    notes <- c(notes, paste0("Bed porosity not given: 0.4 assumed. It sets the absolute solvent residence time (tau ",
      "proportional to eps) and the Ergun pressure drop dP_bar / dPdL_bar_m and density drop drho_pct, which change ",
      "strongly with eps (viscous term proportional to (1-eps)^2/eps^3, inertial term to (1-eps)/eps^3; e.g. about 3x ",
      "higher at eps = 0.30 and about 2.7x lower at eps = 0.50). With mt_method = 'wilson_geankoplis' it also sets the ",
      "absolute kf (proportional to 1/eps). Ratios between scales and the S/F / residence / velocity flows are unaffected ",
      "while both scales use the same porosity. The bed-lift check is skipped. Give 'porosity', 'particle_density' or ",
      "'solid_density' for reliable hydraulics."))
  }
  pt <- poro(target, gt$bed_density)
  eps_t <- if (is.finite(pt$eps) && !(identical(pt$src, "solid_density") && !identical(pl$src, "solid_density"))) pt$eps else eps_l
  if (any(c(eps_l, eps_t) <= 0 | c(eps_l, eps_t) >= 1)) stop("Computed bed porosity is outside (0, 1); check bed and particle densities.")
  # Total porosity (bed + open particle pores) from the solid density: solvent hold-up for tau and 'residence'
  ptot <- function(x, rb) { rs <- dens(x, "solid_density"); if (is.finite(rs)) 1 - rb / rs else NA_real_ }
  epsT_l <- ptot(lab, gl$bed_density); epsT_t <- ptot(target, gt$bed_density)
  if (any(is.finite(c(epsT_l, epsT_t)) & (c(epsT_l, epsT_t) <= 0 | c(epsT_l, epsT_t) >= 1)))
    stop("The total porosity 1 - bed_density/solid_density is outside (0, 1); check the bed and solid densities.")
  # The hold-up must use the same basis at both scales (as the Ergun eps_t above): total porosity only when the
  # solid density is known for both (the target inherits the lab value), else the bed porosity at both.
  both_tot <- is.finite(epsT_l) && is.finite(epsT_t)
  epsH_l <- if (both_tot) epsT_l else eps_l
  epsH_t <- if (both_tot) epsT_t else eps_t
  if (xor(is.finite(epsT_l), is.finite(epsT_t)))
    notes <- c(notes, paste0("Solid density given for one scale only: residence times and the 'residence' criterion ",
      "use the bed porosity at both scales."))
  if (identical(pl$src, "solid_density"))
    notes <- c(notes, paste0("Inter-particle porosity not given: the total porosity 1 - bed_density/solid_density (bed + ",
      "particle pores; Prado et al. 2011, 2012) is used for the residence time and, as an upper limit of the ",
      "inter-particle porosity, in the Ergun equation, so dP_bar and lift_ratio are lower bounds (del Valle et al. 2011, ",
      "Eqs. 17.23-17.24)."))
  else if (both_tot)
    notes <- c(notes, "Residence time from the total porosity 1 - bed_density/solid_density (solvent in the open particle pores included).")
  dp_l <- as.numeric(lab$dp)
  dp_t <- if (is.null(target$dp)) dp_l else as.numeric(target$dp)

  ## --- Fluid --------------------------------------------------------------------
  fl <- sfe_fluid_props(temp, pres, etoh_frac = etoh_frac, eos = eos)
  rho <- fl$rho; mu <- fl$mu

  ## --- Lab quantities -----------------------------------------------------------
  Q_l <- as.numeric(lab$flow); t_l <- as.numeric(lab$time)
  sf_end <- Q_l * t_l / 60 / gl$mass

  ## --- Industrial flows per criterion (per vessel, kg/h CO2) ---------------------
  t_sf <- if (is.null(target_time)) t_l else as.numeric(target_time)
  Q_t <- c(sf = sf_end * gt$mass / (t_sf / 60),
           residence = Q_l * (epsH_t * gt$Vb) / (epsH_l * gl$Vb),
           velocity = Q_l * gt$A / gl$A)

  # Bed hydraulics per vessel (Ergun pressure drop, density drop, bed lift); collected in row order and
  # appended to the summary after the existing columns. Errors are kept (reported as notes, NA columns).
  # The particle density for the lift ratio is the given one or, when the porosity is known (given, or from the
  # particle density), bed density / (1 - porosity); with the assumed 0.4 porosity the lift check is skipped.
  hyd <- list()
  pdens <- function(x) dens(x, "particle_density")
  sdens <- function(x) dens(x, "solid_density")
  lift_l <- !is.na(pdens(lab)) || !is.na(sdens(lab)) || !eps_assumed
  lift_t <- !is.na(pdens(target)) || !is.na(sdens(target)) || (!is.null(target$porosity) && !is.na(target$porosity)) ||
    !eps_assumed
  row_fun <- function(scale, crit, g, eps, epsH, dp, Q, n, rp = NA_real_, rs = NA_real_, lift = TRUE) {
    Qs <- Q / (1 - etoh_frac)                      # total solvent mass flow, kg/h
    u <- Qs / 3600 / (rho * g$A)                   # m/s
    tau <- epsH * g$Vb * rho / (Qs / 3600) / 60    # min (solvent hold-up / flow)
    tm <- sf_end * g$mass / Q * 60                 # min to reach lab S/F
    hyd[[length(hyd) + 1]] <<- tryCatch(
      sfe_bed_hydraulics(flow = Q, temp = temp, pres = pres, etoh_frac = etoh_frac, D = g$D, L = g$L,
                         porosity = eps, bed_density = if (lift) g$bed_density else NULL,
                         particle_density = if (is.finite(rp)) rp else NULL, dp = dp, sphericity = sphericity,
                         direction = direction, eos = eos, quiet = TRUE,
                         solid_density = if (is.finite(rs)) rs else NULL),
      error = function(e) e)
    mt <- mt_correlation(temp, pres, dp = dp, D12 = D12, u = u, porosity = eps, method = mt_method,
                         rho = rho, mu = mu, eos = eos)
    data.frame(scale = scale, criterion = crit, n_vessels = n, V_L = g$V * 1000, D_m = g$D, H_m = g$H,
               L_bed_m = g$L, HD = g$L / g$D, mass_kg = g$mass, bed_density = g$bed_density,
               porosity = eps, flow_kg_h = Q, flow_total_kg_h = Q * n,
               etoh_kg_h = Q * n * etoh_frac / (1 - etoh_frac), u_mm_s = u * 1000, tau_min = tau,
               sf_rate_h = Q / g$mass, time_min = tm, sf_end = Q * tm / 60 / g$mass,
               sf_at_lab_time = Q * t_l / 60 / g$mass, Re = mt$Re, kf_m_s = mt$kf,
               stringsAsFactors = FALSE)
  }
  rows <- list(row_fun("lab", "-", gl, eps_l, epsH_l, dp_l, Q_l, 1, pdens(lab), sdens(lab), lift_l))
  for (cr in names(Q_t))
    rows[[length(rows) + 1]] <- row_fun("industrial", cr, gt, eps_t, epsH_t, dp_t, Q_t[[cr]], nv, pdens(target),
                                        sdens(target), lift_t)
  sm <- do.call(rbind, rows)
  sm$chosen <- sm$criterion == criterion
  sm$HD_ratio <- sm$HD / sm$HD[1]
  sm$u_ratio <- sm$u_mm_s / sm$u_mm_s[1]
  sm$Re_ratio <- sm$Re / sm$Re[1]
  sm$kf_ratio <- sm$kf_m_s / sm$kf_m_s[1]
  sm$flow_ratio <- sm$flow_total_kg_h / sm$flow_total_kg_h[1]
  sm$pump_ok <- if (is.null(pump_max)) NA else sm$flow_total_kg_h <= pump_max
  sm$pump_ok[1] <- NA
  sm$time_at_pump_min <- NA_real_
  if (!is.null(pump_max)) {
    bad <- which(!sm$pump_ok %in% TRUE & sm$scale == "industrial")
    sm$time_at_pump_min[bad] <- sf_end * gt$mass * nv / pump_max * 60
  }
  hv <- function(h, col) if (inherits(h, "error")) NA_real_ else h$results[[col]][1]
  for (col in c("dP_bar", "dPdL_bar_m", "drho_pct", "lift_ratio", "flow_lift_kg_h"))
    sm[[col]] <- vapply(hyd, hv, numeric(1), col = col)
  sm$porosity_total <- c(epsT_l, rep(epsT_t, nrow(sm) - 1))
  sm <- sm[, c("scale", "criterion", "chosen", setdiff(names(sm), c("scale", "criterion", "chosen")))]
  rownames(sm) <- NULL

  ## --- Warnings -------------------------------------------------------------------
  ch <- sm[sm$chosen, ]
  hdr <- ch$HD_ratio
  if (hdr > hd_tol || hdr < 1 / hd_tol)
    warns <- c(warns, sprintf(paste0("Bed H/D changes %.1f-fold (lab %.2f -> industrial %.2f): flow distribution, ",
                                     "axial dispersion and solvent/solute contact differ; curves may not superpose."),
                              hdr, sm$HD[1], ch$HD))
  for (i in which(sm$chosen)) {               # other criteria: see $summary
    ur <- sm$u_ratio[i]
    if (ur > u_tol || ur < 1 / u_tol)
      warns <- c(warns, sprintf(paste0("[%s] Superficial velocity changes %.2f-fold (Re %.3g -> %.3g; kf x%.2f by %s): ",
                                       "external mass transfer / CER slope may change."),
                                sm$criterion[i], ur, sm$Re[1], sm$Re[i], sm$kf_ratio[i], mt_method))
    if (isFALSE(sm$pump_ok[i]))
      warns <- c(warns, sprintf(paste0("[%s] Required CO2 flow %.4g kg/h exceeds pump capacity %.4g kg/h; at full pump ",
                                       "capacity the lab S/F (%.3g) is reached after %.4g min."),
                                sm$criterion[i], sm$flow_total_kg_h[i], pump_max, sf_end, sm$time_at_pump_min[i]))
  }
  # Bed hydraulics: laboratory row and the chosen criterion (others: see dP_bar / lift_ratio in $summary)
  for (i in unique(c(1L, which(sm$chosen)))) {
    h <- hyd[[i]]
    tag <- if (i == 1L) "lab" else sm$criterion[i]
    if (inherits(h, "error")) {
      notes <- c(notes, sprintf("[%s] Bed hydraulics could not be computed: %s", tag, conditionMessage(h)))
    } else if (length(h$warnings))
      warns <- c(warns, sprintf("[%s] %s%s", tag, if (eps_assumed) "(porosity assumed 0.4) " else "", h$warnings))
  }
  notes <- c(notes, sprintf(paste0("Bed hydraulics: Ergun pressure drop per vessel at inlet conditions (%sflow, sphericity %.2g); ",
                                   "drho_pct at the outlet pressure incl. the hydrostatic head; ",
                                   "lift_ratio = frictional pressure gradient / buoyant bed weight%s%s."),
                            direction, sphericity,
                            if (!lift_l || !lift_t) " (not computed: give the particle density, the solid density or the bed porosity)"
                            else if (!is.na(sdens(lab))) ", bed weight from the solid density (open pores)"
                            else if (is.na(pdens(lab))) ", particle density estimated as bed density / (1 - porosity)" else "",
                            if (eps_assumed) "; dP_bar and drho_pct are indicative only (porosity assumed 0.4)" else ""))
  if (abs(dp_t / dp_l - 1) > 0.05)
    warns <- c(warns, sprintf(paste0("Particle size differs (lab %.3g m, industrial %.3g m): internal-diffusion time scales ",
                                     "with dp^2 (x%.2f); none of the criteria compensates for this."),
                              dp_l, dp_t, (dp_t / dp_l)^2))
  if (abs(gt$bed_density / gl$bed_density - 1) > 0.1)
    notes <- c(notes, sprintf(paste0("Bed density differs (lab %.0f, industrial %.0f kg/m3): the 'sf' and 'residence' ",
                                     "criteria no longer coincide."), gl$bed_density, gt$bed_density))
  if (gl$L < gl$H * 0.999 || gt$L < gt$H * 0.999)
    notes <- c(notes, "Partially filled vessel(s): bed length (not vessel height) used for H/D, velocity and residence time.")
  notes <- c(notes, "S/F ratios are kg CO2 per kg loaded raw material; time_min assumes yield is a unique function of S/F.")

  ## --- Curve ---------------------------------------------------------------------
  cv <- NULL
  if (!is.null(curve)) {
    curve <- as.data.frame(curve)
    if (ncol(curve) < 2) stop("'curve' must have at least two columns (time in min, yield).")
    tcol <- if ("time" %in% names(curve)) "time" else names(curve)[1]
    ycol <- if ("yield" %in% names(curve)) "yield" else setdiff(names(curve), tcol)[1]
    tt <- as.numeric(curve[[tcol]]); yy <- as.numeric(curve[[ycol]])
    if (any(is.na(tt)) || any(tt < 0)) stop("Curve times must be non-negative numbers (min).")
    ord <- order(tt)
    tt <- tt[ord]; yy <- yy[ord]
    sf <- Q_l * tt / 60 / gl$mass
    Qc <- Q_t[[criterion]]
    cv <- data.frame(time_lab_min = tt, yield = yy, sf = sf,
                     time_ind_min = sf * gt$mass / Qc * 60,
                     time_ind_diff_min = tt)
    if (!is.null(pump_max) && Qc * nv > pump_max)
      cv$time_ind_pump_min <- sf * gt$mass * nv / pump_max * 60
    if (max(tt) < t_l * 0.999 || max(tt) > t_l * 1.001)
      notes <- c(notes, sprintf("Lab curve ends at %.4g min whereas lab$time is %.4g min; S/F of the curve uses lab$flow.",
                                max(tt), t_l))
  }

  for (w in warns) warning(w, call. = FALSE)
  structure(list(summary = sm, curve = cv, warnings = warns, notes = notes, fluid = fl,
                 criterion = criterion, call = cl),
            class = c("sfe_scaleup", "list"))
}

#' @title Print an SFE scale-up result
#'
#' @description Compact console display of an \code{\link{sfe_scaleup}} result: the key columns of the
#' summary table, warnings and notes.
#'
#' @param x An object of class \code{"sfe_scaleup"}.
#' @param digits Significant digits. Default 4.
#' @param ... Ignored.
#'
#' @return \code{x}, invisibly.
#' @export
print.sfe_scaleup <- function(x, digits = 4, ...) {
  fl <- x$fluid
  cat(sprintf("SFE scale-up (criterion: %s) at %g degC / %g bar; solvent density %.1f kg/m3, viscosity %.2f uPa s%s\n\n",
              x$criterion, fl$temp, fl$pres, fl$rho, fl$mu * 1e6,
              if (fl$etoh_frac > 0) sprintf(", %.1f wt%% ethanol", fl$etoh_frac * 100) else ""))
  cols <- c("scale", "criterion", "chosen", "n_vessels", "V_L", "HD", "mass_kg", "flow_kg_h", "flow_total_kg_h",
            "u_mm_s", "tau_min", "time_min", "sf_end", "Re_ratio", "kf_ratio", "pump_ok", "dP_bar")
  s <- x$summary[, intersect(cols, names(x$summary))]
  num <- vapply(s, is.numeric, logical(1))
  s[num] <- lapply(s[num], signif, digits = digits)
  print(s, row.names = FALSE)
  if (!is.null(x$curve)) cat(sprintf("\nIndustrial curve: %d points in $curve (yield vs time_ind_min).\n", nrow(x$curve)))
  if (length(x$warnings)) {
    cat("\nWarnings:\n")
    cat(paste0("  - ", x$warnings, collapse = "\n"), "\n")
  }
  if (length(x$notes)) {
    cat("\nNotes:\n")
    cat(paste0("  - ", x$notes, collapse = "\n"), "\n")
  }
  invisible(x)
}
