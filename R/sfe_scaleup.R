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
#'   \item{porosity}{Bed porosity (optional). Otherwise computed as \code{1 - bed_density/particle_density}
#'   when \code{particle_density} (kg/m3) is given, else assumed 0.4.}
#' }
#' @param target Named \code{list} describing one industrial vessel: \code{V} (L) or \code{D} and
#' \code{H} (m) or \code{V} with \code{HD}; optional \code{mass}, \code{bed_density}, \code{dp},
#' \code{porosity}, \code{particle_density} (defaults: lab values; with only \code{V} the lab H/D is
#' kept, i.e. geometric similarity), and \code{n_vessels} (number of identical vessels extracted
#' simultaneously in parallel, sharing the CO2 pump; default 1).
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
#'
#' @details
#' With \eqn{M} the charge (kg), \eqn{Q} the CO2 mass flow (kg/h), \eqn{A} the vessel cross-section,
#' \eqn{L} the bed length, \eqn{\varepsilon} the bed porosity and \eqn{\rho} the solvent density at
#' extraction conditions, the scale-up quantities are: S/F \eqn{= Q t / M}; superficial velocity
#' \eqn{u = Q / (\rho A)}; solvent residence time in the bed \eqn{\tau = \varepsilon A L \rho / Q};
#' \eqn{Re = \rho u d_p / \mu}. The criteria fix the industrial flow as follows:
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
#' @return An object of class \code{"sfe_scaleup"} (a \code{list}) with:
#' \describe{
#'   \item{summary}{\code{data.frame}, one row for the lab and one per criterion: \code{scale},
#'   \code{criterion}, \code{chosen}, \code{n_vessels}, \code{V_L}, \code{D_m}, \code{H_m}, \code{L_bed_m},
#'   \code{HD} (bed length/diameter), \code{mass_kg} (per vessel), \code{bed_density}, \code{porosity},
#'   \code{flow_kg_h} (CO2 per vessel), \code{flow_total_kg_h}, \code{etoh_kg_h} (co-solvent, total),
#'   \code{u_mm_s} (superficial velocity), \code{tau_min} (residence time), \code{sf_rate_h} (S/F
#'   per hour), \code{time_min}, \code{sf_end}, \code{sf_at_lab_time}, \code{Re}, \code{kf_m_s},
#'   \code{HD_ratio}, \code{u_ratio}, \code{Re_ratio}, \code{kf_ratio}, \code{flow_ratio}, \code{pump_ok},
#'   \code{time_at_pump_min}.}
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
#' @seealso \code{\link{mt_correlation}}, \code{\link{sfe_fluid_props}}, \code{\link{bicmod}}
sfe_scaleup <- function(lab, target, criterion = c("sf", "residence", "velocity"),
                        temp = 40, pres = 300, etoh_frac = 0, curve = NULL, pump_max = NULL,
                        target_time = NULL, D12 = 1e-8, mt_method = "wakao_kaguei",
                        hd_tol = 2, u_tol = 2, eos = c("spanwagner", "bender")) {
  criterion <- match.arg(criterion)
  eos <- match.arg(eos)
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

  poro <- function(x, rb, default) {
    if (!is.null(x$porosity) && !is.na(x$porosity)) return(as.numeric(x$porosity))
    if (!is.null(x$particle_density) && !is.na(x$particle_density)) return(1 - rb / as.numeric(x$particle_density))
    default
  }
  eps_l <- poro(lab, gl$bed_density, NA_real_)
  if (is.na(eps_l)) {
    eps_l <- 0.4
    notes <- c(notes, "Bed porosity not given: 0.4 assumed (only affects absolute residence time and interstitial velocity).")
  }
  if (is.null(target$particle_density) && !is.null(lab$particle_density)) target$particle_density <- lab$particle_density
  eps_t <- poro(target, gt$bed_density, eps_l)
  if (any(c(eps_l, eps_t) <= 0 | c(eps_l, eps_t) >= 1)) stop("Computed bed porosity is outside (0, 1); check bed and particle densities.")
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
           residence = Q_l * (eps_t * gt$Vb) / (eps_l * gl$Vb),
           velocity = Q_l * gt$A / gl$A)

  row_fun <- function(scale, crit, g, eps, dp, Q, n) {
    Qs <- Q / (1 - etoh_frac)                      # total solvent mass flow, kg/h
    u <- Qs / 3600 / (rho * g$A)                   # m/s
    tau <- eps * g$Vb * rho / (Qs / 3600) / 60     # min
    tm <- sf_end * g$mass / Q * 60                 # min to reach lab S/F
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
  rows <- list(row_fun("lab", "-", gl, eps_l, dp_l, Q_l, 1))
  for (cr in names(Q_t)) rows[[length(rows) + 1]] <- row_fun("industrial", cr, gt, eps_t, dp_t, Q_t[[cr]], nv)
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
            "u_mm_s", "tau_min", "time_min", "sf_end", "Re_ratio", "kf_ratio", "pump_ok")
  s <- x$summary[, cols]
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
