#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Transport properties of CO2 / CO2 + ethanol and fluid-solid mass-transfer
# correlations for supercritical-fluid extraction (SFE) packed beds.
#
#   co2_viscosity()   Fenghour, Wakeham & Vesovic (1998) CO2 viscosity
#   etoh_viscosity()  liquid ethanol viscosity (DIPPR-101 form)
#   sfe_fluid_props() density + viscosity of CO2 or CO2 + ethanol
#   diffusivity_sc()  solute binary diffusion coefficient in scCO2
#   mt_correlation()  external (film) mass-transfer coefficient kf from Sh(Re, Sc, Gr)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Internal: vectorised CO2 density (kg/m3) from temperature (degC) and pressure (bar).
# Span-Wagner is used above the critical temperature when requested; Bender otherwise
# (silently, because swdens() does not cover the subcritical region).
.sfe_co2_rho <- function(temp, pres, eos = c("spanwagner", "bender")) {
  eos <- match.arg(eos)
  n <- max(length(temp), length(pres))
  temp <- rep_len(temp, n)
  pres <- rep_len(pres, n)
  vapply(seq_len(n), function(i) {
    if (is.na(temp[i]) || is.na(pres[i])) return(NA_real_)
    e <- if (eos == "spanwagner" && temp[i] + 273.15 > 304.1282) "spanwagner" else "bender"
    suppressWarnings(co2dens(pres[i], temp[i], units = "g/L", eos = e)[["rho"]])
  }, numeric(1))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# CO2 viscosity: Fenghour, Wakeham & Vesovic (1998)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Viscosity of carbon dioxide (Fenghour, Wakeham & Vesovic, 1998)
#'
#' @description Computes the dynamic viscosity of CO2 from temperature and either pressure
#' (density is then obtained from the package equation of state, see \code{\link{co2dens}}) or an
#' explicitly supplied density. Vectorised over all inputs.
#'
#' @param temp Temperature (degrees Celsius). Numeric vector.
#' @param pres Pressure (bar). Numeric vector; ignored where \code{rho} is supplied.
#' @param rho Optional CO2 density (kg/m3). When given, it is used directly and \code{pres} is not needed.
#' @param eos Equation of state used to obtain density from \code{pres}: \code{"spanwagner"}
#' (default; automatically replaced by \code{"bender"} at or below the critical temperature, ~31 degC)
#' or \code{"bender"}.
#' @param units Output units: \code{"uPa.s"} (micro-pascal seconds, default; = 1e-3 cP) or \code{"Pa.s"}.
#'
#' @details
#' The correlation of Fenghour et al. (1998) writes the viscosity as
#' \deqn{\eta(\rho, T) = \eta_0(T) + \Delta\eta(\rho, T) + \Delta\eta_c(\rho, T)}
#' with the zero-density term
#' \deqn{\eta_0(T) = \frac{1.00697\, T^{1/2}}{\Im_\eta^*(T^*)}, \quad
#' \ln \Im_\eta^*(T^*) = \sum_{i=0}^{4} a_i (\ln T^*)^i, \quad T^* = T / 251.196\ \mathrm{K}}
#' (\eqn{a_0 = 0.235156}, \eqn{a_1 = -0.491266}, \eqn{a_2 = 5.211155 \times 10^{-2}},
#' \eqn{a_3 = 5.347906 \times 10^{-2}}, \eqn{a_4 = -1.537102 \times 10^{-2}}) and the excess term
#' \deqn{\Delta\eta = d_{11}\rho + d_{21}\rho^2 + \frac{d_{64}\rho^6}{T^{*3}} + d_{81}\rho^8 + \frac{d_{82}\rho^8}{T^*}}
#' (\eqn{d_{11} = 0.4071119 \times 10^{-2}}, \eqn{d_{21} = 0.7198037 \times 10^{-4}},
#' \eqn{d_{64} = 0.2411697 \times 10^{-16}}, \eqn{d_{81} = 0.2971072 \times 10^{-22}},
#' \eqn{d_{82} = -0.1627888 \times 10^{-22}}), with \eqn{T} in K, \eqn{\rho} in kg/m3 and
#' \eqn{\eta} in micro-Pa s.
#'
#' \strong{The critical enhancement} \eqn{\Delta\eta_c} \strong{is omitted.} It is significant (more
#' than about 1%) only in a narrow temperature-density region around the critical point
#' (304.13 K, 467.6 kg/m3), i.e. outside normal SFE operating windows (35-70 degC, 100-500 bar);
#' expect a few-% under-prediction very close to the critical point.
#' The implementation reproduces the authors' verification values (15.02, 35.09, 269.37, 132.55
#' and 48.74 micro-Pa s; see the package tests); the correlation is quoted as accurate to about 0.3%
#' in the dilute gas and up to 5% at the highest pressures (to 300 MPa, 200-1500 K). In practice the
#' uncertainty of the computed viscosity is dominated by that of the density when \code{pres} is used.
#'
#' @return A numeric vector of viscosities in the requested \code{units}.
#' @export
#'
#' @examples
#' co2_viscosity(40, c(100, 200, 300))          # micro-Pa s
#' co2_viscosity(26.85, rho = 1029.27)           # verification point: 132.55
#' co2_viscosity(45, 300, units = "Pa.s")
#'
#' @references
#' Fenghour, A., Wakeham, W.A., Vesovic, V. (1998), 'The viscosity of carbon dioxide',
#' \emph{J. Phys. Chem. Ref. Data} \strong{27} (1), pp. 31-44, DOI: \url{https://doi.org/10.1063/1.556013}.
#'
#' Vesovic, V., Wakeham, W.A., Olchowy, G.A., Sengers, J.V., Watson, J.T.R., Millat, J. (1990),
#' 'The transport properties of carbon dioxide', \emph{J. Phys. Chem. Ref. Data} \strong{19} (3), pp. 763-808,
#' DOI: \url{https://doi.org/10.1063/1.555875}.
#'
#' @seealso \code{\link{co2dens}}, \code{\link{sfe_fluid_props}}, \code{\link{diffusivity_sc}}
co2_viscosity <- function(temp, pres = NULL, rho = NULL, eos = c("spanwagner", "bender"),
                          units = c("uPa.s", "Pa.s")) {
  eos <- match.arg(eos)
  units <- match.arg(units)
  if (!is.numeric(temp)) stop("'temp' must be numeric (degrees Celsius).")
  if (is.null(rho)) {
    if (is.null(pres) || !is.numeric(pres)) stop("Provide either 'pres' (bar) or 'rho' (kg/m3).")
    rho <- .sfe_co2_rho(temp, pres, eos = eos)
  } else if (!is.numeric(rho)) stop("'rho' must be numeric (kg/m3).")
  n <- max(length(temp), length(rho))
  Tk <- rep_len(temp, n) + 273.15
  rho <- rep_len(rho, n)
  if (any(Tk <= 0, na.rm = TRUE)) stop("Temperature must be above absolute zero.")

  a <- c(0.235156, -0.491266, 5.211155e-2, 5.347906e-2, -1.537102e-2)
  Ts <- Tk / 251.196
  lT <- log(Ts)
  lnS <- a[1] + a[2] * lT + a[3] * lT^2 + a[4] * lT^3 + a[5] * lT^4
  eta0 <- 1.00697 * sqrt(Tk) / exp(lnS)

  d11 <- 0.4071119e-2; d21 <- 0.7198037e-4; d64 <- 0.2411697e-16
  d81 <- 0.2971072e-22; d82 <- -0.1627888e-22
  deta <- d11 * rho + d21 * rho^2 + d64 * rho^6 / Ts^3 + d81 * rho^8 + d82 * rho^8 / Ts

  eta <- eta0 + deta # micro-Pa s
  if (units == "Pa.s") eta <- eta * 1e-6
  eta
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Liquid ethanol viscosity
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Viscosity of liquid ethanol
#'
#' @description Saturated-liquid viscosity of ethanol from the DIPPR-101 form
#' \eqn{\ln \eta = A + B/T + C \ln T} (\eqn{\eta} in Pa s, \eqn{T} in K) with
#' \eqn{A = 7.875}, \eqn{B = 781.98}, \eqn{C = -3.0418} (Perry's Handbook, Table 2-313).
#' The pressure effect (about +2-3% per 100 bar for liquid ethanol) is neglected. Used for
#' co-solvent mixing rules in \code{\link{sfe_fluid_props}}.
#'
#' @param temp Temperature (degrees Celsius); numeric vector, valid about -100 to 240 degC.
#'
#' @return Numeric vector of viscosities (Pa s). Reference values: 1.074 mPa s at 25 degC and
#' 0.826 mPa s at 40 degC (experimental); the correlation gives 1.075 and 0.818 mPa s.
#' @export
#'
#' @examples
#' etoh_viscosity(c(25, 40, 60)) * 1000 # mPa s
#'
#' @references
#' Poling, B.E., Thomson, G.H., Friend, D.G., Rowley, R.L., Wilding, W.V. (2008), 'Physical and Chemical Data',
#' In: Perry, R.H., Green, D.W. (eds.), \emph{Perry's Chemical Engineers' Handbook}, 8th ed., McGraw-Hill, Table 2-313.
#'
#' @seealso \code{\link{sfe_fluid_props}}, \code{\link{etoh_dens}}
etoh_viscosity <- function(temp) {
  if (!is.numeric(temp)) stop("'temp' must be numeric (degrees Celsius).")
  Tk <- temp + 273.15
  exp(7.875 + 781.98 / Tk - 3.0418 * log(Tk))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Fluid properties: CO2 or CO2 + ethanol
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Density and viscosity of supercritical CO2 and CO2 + ethanol mixtures
#'
#' @description Returns the density, viscosity and kinematic viscosity of pure CO2 or of a
#' CO2 + ethanol co-solvent mixture at extraction conditions. Vectorised over \code{temp},
#' \code{pres} and \code{etoh_frac}.
#'
#' @param temp Temperature (degrees Celsius).
#' @param pres Pressure (bar).
#' @param etoh_frac Ethanol \strong{mass} fraction in the total solvent (0-0.5). Defaults to \code{0}.
#' @param eos CO2 equation of state, \code{"spanwagner"} (default) or \code{"bender"}; see \code{\link{co2dens}}.
#'
#' @details
#' CO2 density comes from \code{\link{co2dens}} and CO2 viscosity from \code{\link{co2_viscosity}}.
#' With ethanol present, the mixture density is obtained from the linear blend (ideal volume
#' additivity) rule \eqn{1/\rho_m = (1-w)/\rho_{CO2} + w/\rho_{EtOH}} (as in \code{\link{etoh_dens}})
#' and the mixture viscosity from the Kendall-Monroe cube-root rule
#' \eqn{\eta_m^{1/3} = x_{CO2}\,\eta_{CO2}^{1/3} + x_{EtOH}\,\eta_{EtOH}^{1/3}} on mole fractions, with the
#' liquid ethanol viscosity from \code{\link{etoh_viscosity}}. Both rules are approximations: real
#' CO2 + ethanol mixtures show negative excess volumes near the mixture critical line, and measured
#' viscosities of CO2 + 5-10 mol% ethanol at 313 K / 150-300 bar are typically 10-30% above pure
#' CO2, which is the magnitude the cube-root rule gives. Expect +/- 20% on the mixture viscosity.
#'
#' @return A \code{data.frame} with columns \code{temp}, \code{pres}, \code{etoh_frac},
#' \code{x_etoh} (mole fraction), \code{rho_co2} and \code{rho} (kg/m3), \code{mu_co2} and \code{mu} (Pa s),
#' and \code{nu} (kinematic viscosity, m2/s).
#' @export
#'
#' @examples
#' sfe_fluid_props(40, c(150, 300))
#' sfe_fluid_props(50, 250, etoh_frac = 0.05)
#'
#' @references
#' Kendall, J., Monroe, K.P. (1917), 'The viscosity of liquids. II. The viscosity-composition curve for ideal
#' liquid mixtures', \emph{J. Am. Chem. Soc.} \strong{39} (9), pp. 1787-1802, DOI: \url{https://doi.org/10.1021/ja02254a001}.
#'
#' @seealso \code{\link{co2_viscosity}}, \code{\link{etoh_viscosity}}, \code{\link{etoh_dens}}
sfe_fluid_props <- function(temp, pres, etoh_frac = 0, eos = c("spanwagner", "bender")) {
  eos <- match.arg(eos)
  if (!is.numeric(temp) || !is.numeric(pres) || !is.numeric(etoh_frac))
    stop("'temp', 'pres' and 'etoh_frac' must be numeric.")
  if (any(etoh_frac < 0 | etoh_frac > 0.5, na.rm = TRUE))
    stop("'etoh_frac' (ethanol mass fraction) must lie between 0 and 0.5.")
  n <- max(length(temp), length(pres), length(etoh_frac))
  temp <- rep_len(temp, n); pres <- rep_len(pres, n); w <- rep_len(etoh_frac, n)

  rho_co2 <- .sfe_co2_rho(temp, pres, eos = eos)
  mu_co2 <- co2_viscosity(temp, rho = rho_co2, units = "Pa.s")
  rho_e <- vapply(temp, function(t) etoh_dens(t)[["etoh"]], numeric(1))
  mu_e <- etoh_viscosity(temp)

  M_co2 <- 44.0098; M_e <- 46.068
  x_e <- (w / M_e) / (w / M_e + (1 - w) / M_co2)
  rho <- ifelse(w > 0, 1 / ((1 - w) / rho_co2 + w / rho_e), rho_co2)
  mu <- ifelse(w > 0, ((1 - x_e) * mu_co2^(1/3) + x_e * mu_e^(1/3))^3, mu_co2)

  data.frame(temp = temp, pres = pres, etoh_frac = w, x_etoh = x_e,
             rho_co2 = rho_co2, rho = rho, mu_co2 = mu_co2, mu = mu, nu = mu / rho)
}

# Internal: Le Bas molar volume at the normal boiling point (cm3/mol) from a molecular formula.
# Increments (cm3/mol): C 14.8, H 3.7, O 7.4 (generic), N 15.6, S 25.6, F 8.7, Cl 24.6, Br 27.0, I 37.0;
# ring corrections: 3-ring -6.0, 4-ring -8.5, 5-ring -11.5, 6-ring -15.0 (Le Bas 1915; Poling et al. 2001).
.sfe_lebas <- function(formula, rings3 = 0, rings4 = 0, rings5 = 0, rings6 = 0) {
  inc <- c(C = 14.8, H = 3.7, O = 7.4, N = 15.6, S = 25.6, F = 8.7, Cl = 24.6, Br = 27.0, I = 37.0)
  f <- gsub("\\s", "", formula)
  toks <- regmatches(f, gregexpr("[A-Z][a-z]?[0-9]*", f))[[1]]
  if (!length(toks) || paste(toks, collapse = "") != f)
    stop("Could not parse molecular formula '", formula, "' (use e.g. 'C10H8').")
  el <- sub("[0-9]+$", "", toks)
  nn <- suppressWarnings(as.numeric(sub("^[A-Z][a-z]?", "", toks)))
  nn[is.na(nn)] <- 1
  if (!all(el %in% names(inc)))
    stop("Le Bas increments are only available for: ", paste(names(inc), collapse = ", "), ".")
  sum(inc[el] * nn) - 6.0 * rings3 - 8.5 * rings4 - 11.5 * rings5 - 15.0 * rings6
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Binary diffusion coefficient in scCO2
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Binary (infinite-dilution) diffusion coefficient of a solute in supercritical CO2
#'
#' @description Estimates the binary diffusion coefficient \eqn{D_{12}} of a solute at infinite
#' dilution in supercritical CO2 (optionally with ethanol co-solvent) from hydrodynamic
#' (Stokes-Einstein-type) correlations that need only the solute molar volume at its normal
#' boiling point and the solvent viscosity. Vectorised over \code{temp} and \code{pres}.
#'
#' @param temp Temperature (degrees Celsius).
#' @param pres Pressure (bar).
#' @param vb Solute molar volume at its normal boiling point (cm3/mol). One of \code{vb}, \code{vc}
#' or \code{formula} is required.
#' @param vc Solute critical volume (cm3/mol); converted with the Tyn-Calus relation
#' \eqn{V_b = 0.285\, V_c^{1.048}} when \code{vb} is not supplied.
#' @param formula Molecular formula (e.g. \code{"C10H8"}); \eqn{V_b} is then estimated by the Le Bas
#' additive method (generic O increment 7.4 cm3/mol). Supply the ring counts via \code{rings}.
#' @param rings Named numeric vector of ring counts for the Le Bas correction, e.g.
#' \code{c(r6 = 2)} for naphthalene; names among \code{r3}, \code{r4}, \code{r5}, \code{r6}.
#' @param method \code{"wilke_chang"} (default) or \code{"scheibel"}.
#' @param etoh_frac Ethanol mass fraction in the solvent (0-0.5). The mixture viscosity from
#' \code{\link{sfe_fluid_props}} is used and, for Wilke-Chang, the mole-fraction-averaged
#' association-weighted molar mass \eqn{\phi M = \sum x_j \phi_j M_j} (\eqn{\phi_{CO2} = 1},
#' \eqn{\phi_{EtOH} = 1.5}).
#' @param mu Optional solvent viscosity (Pa s), overriding the computed value.
#' @param eos CO2 equation of state, see \code{\link{co2dens}}.
#'
#' @details
#' \strong{Wilke-Chang (1955)}:
#' \deqn{D_{12} = 7.4 \times 10^{-8}\, \frac{(\phi M_2)^{1/2}\, T}{\eta_2\, V_b^{0.6}}}
#' with \eqn{D_{12}} in cm2/s, \eqn{T} in K, \eqn{\eta_2} in cP, \eqn{V_b} in cm3/mol and \eqn{\phi = 1}
#' for CO2. In scCO2 it typically reproduces measured values within about 15-30% for
#' non-polar to moderately polar solutes at densities of 500-1000 kg/m3 (often slightly
#' under-predicting for small solutes and over-predicting for large ones such as triglycerides).
#'
#' \strong{Scheibel (1954)}:
#' \deqn{D_{12} = \frac{K\, T}{\eta_2\, V_b^{1/3}}, \quad K = 8.2 \times 10^{-8}\left[1 + \left(\frac{3 V_{b,2}}{V_b}\right)^{2/3}\right]}
#' (\eqn{K = 17.5 \times 10^{-8}} when \eqn{V_b < 2.5\, V_{b,2}}), with \eqn{V_{b,2} = 34.0} cm3/mol for CO2
#' (tabulated molar volume at the normal boiling point; for ethanol 62.6 cm3/mol, mole-fraction
#' averaged). Scheibel removes the association factor; accuracy is similar to Wilke-Chang.
#'
#' Both are hydrodynamic correlations and become unreliable (errors > 30%) at reduced densities
#' below about 1 (\eqn{\rho < 470} kg/m3), i.e. close to the critical point or in gas-like CO2, and near a
#' binary mixture critical point. Typical scCO2 diffusivities are \eqn{10^{-9}}-\eqn{3 \times 10^{-8}} m2/s.
#'
#' Free-volume / rough-hard-sphere correlations such as Catchpole & King (1994) or the
#' viscosity-based correlation of Funazukuri et al. are not implemented here because their
#' published constants could not be verified against the original papers; supply a measured or
#' externally computed \eqn{D_{12}} to \code{\link{mt_correlation}} if available.
#'
#' @return A \code{data.frame} with \code{temp}, \code{pres}, \code{rho} (kg/m3), \code{mu} (Pa s),
#' \code{vb} (cm3/mol) and \code{D12} (m2/s).
#' @export
#'
#' @examples
#' # Naphthalene (Le Bas: two fused six-membered rings)
#' diffusivity_sc(40, c(100, 200, 300), formula = "C10H8", rings = c(r6 = 2))
#' diffusivity_sc(40, 200, vb = 148, method = "scheibel")
#' # Oleic acid-like solute with 5% ethanol co-solvent
#' diffusivity_sc(50, 300, formula = "C18H34O2", etoh_frac = 0.05)
#'
#' @references
#' Wilke, C.R., Chang, P. (1955), 'Correlation of diffusion coefficients in dilute solutions',
#' \emph{AIChE J.} \strong{1} (2), pp. 264-270, DOI: \url{https://doi.org/10.1002/aic.690010222}.
#'
#' Scheibel, E.G. (1954), 'Liquid diffusivities', \emph{Ind. Eng. Chem.} \strong{46} (9), pp. 2007-2008,
#' DOI: \url{https://doi.org/10.1021/ie50537a062}.
#'
#' Tyn, M.T., Calus, W.F. (1975), 'Estimating liquid molal volume', \emph{Processing} \strong{21} (4), pp. 16-17.
#'
#' Poling, B.E., Prausnitz, J.M., O'Connell, J.P. (2001), \emph{The Properties of Gases and Liquids},
#' 5th ed., McGraw-Hill, chapter 11 (liquid diffusion; Le Bas volumes).
#'
#' @seealso \code{\link{mt_correlation}}, \code{\link{sfe_fluid_props}}
diffusivity_sc <- function(temp, pres, vb = NULL, vc = NULL, formula = NULL, rings = NULL,
                           method = c("wilke_chang", "scheibel"), etoh_frac = 0, mu = NULL,
                           eos = c("spanwagner", "bender")) {
  method <- match.arg(method)
  eos <- match.arg(eos)
  if (is.null(vb)) {
    if (!is.null(vc)) {
      vb <- 0.285 * vc^1.048
    } else if (!is.null(formula)) {
      r <- c(r3 = 0, r4 = 0, r5 = 0, r6 = 0)
      if (!is.null(rings)) {
        if (is.null(names(rings)) || !all(names(rings) %in% names(r)))
          stop("'rings' must be named with any of: r3, r4, r5, r6.")
        r[names(rings)] <- rings
      }
      vb <- .sfe_lebas(formula, r[["r3"]], r[["r4"]], r[["r5"]], r[["r6"]])
    } else stop("Provide the solute molar volume 'vb' (cm3/mol), the critical volume 'vc', or a 'formula'.")
  }
  if (!is.numeric(vb) || any(vb <= 0)) stop("'vb' must be a positive molar volume (cm3/mol).")

  fp <- sfe_fluid_props(temp, pres, etoh_frac = etoh_frac, eos = eos)
  mu_pas <- if (is.null(mu)) fp$mu else rep_len(mu, nrow(fp))
  mu_cp <- mu_pas * 1000
  Tk <- fp$temp + 273.15
  x_e <- fp$x_etoh
  vb <- rep_len(vb, nrow(fp))

  if (method == "wilke_chang") {
    phiM <- (1 - x_e) * 1.0 * 44.0098 + x_e * 1.5 * 46.068
    D_cm2 <- 7.4e-8 * sqrt(phiM) * Tk / (mu_cp * vb^0.6)
  } else {
    vb2 <- (1 - x_e) * 34.0 + x_e * 62.6
    K <- ifelse(vb < 2.5 * vb2, 17.5e-8, 8.2e-8 * (1 + (3 * vb2 / vb)^(2/3)))
    D_cm2 <- K * Tk / (mu_cp * vb^(1/3))
  }
  data.frame(temp = fp$temp, pres = fp$pres, rho = fp$rho, mu = mu_pas, vb = vb,
             D12 = D_cm2 * 1e-4)
}

# Internal: Sherwood-number correlation registry, Sh = a + b * Re^c * Sc^d (/ porosity where flagged).
# Kept as data so the constants are easy to audit.
.sfe_sh_registry <- function() {
  list(
    tan_liou = list(a = 0, b = 0.38, c = 0.83, d = 1/3, eps = FALSE,
                    label = "Tan, Liang & Liou (1988)", range = c(NA, NA)),
    wakao_kaguei = list(a = 2, b = 1.1, c = 0.6, d = 1/3, eps = FALSE,
                        label = "Wakao & Funazkri (1978); Wakao & Kaguei (1982)", range = c(3, 10000)),
    puiggene = list(a = 0, b = 0.206, c = 0.8, d = 1/3, eps = FALSE,
                    label = "Puiggene, Larrayoz & Recasens (1997)", range = c(NA, NA)),
    king = list(a = 0, b = 0.2548, c = 0.5, d = 1/3, eps = FALSE,
                label = "King, Cygnarowicz-Provost & Favati (1997)", range = c(NA, NA)),
    wilson_geankoplis = list(a = 0, b = 1.09, c = 1/3, d = 1/3, eps = TRUE,
                             label = "Wilson & Geankoplis (1966)", range = c(0.0016, 55))
  )
}

# Internal: evaluate one registry correlation
.sfe_sh_eval <- function(meth, Re, Sc, eps) {
  reg <- .sfe_sh_registry()
  if (meth == "wilson_geankoplis") {
    return(ifelse(Re <= 55, 1.09 / eps * Re^(1/3) * Sc^(1/3), 0.25 / eps * Re^0.69 * Sc^(1/3)))
  }
  p <- reg[[meth]]
  p$a + p$b * Re^p$c * Sc^p$d
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# External mass-transfer coefficient correlations
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title External (fluid-film) mass-transfer coefficient in an SFE packed bed
#'
#' @description Computes the Reynolds, Schmidt, (Grashof) and Sherwood numbers and the
#' fluid-phase mass-transfer coefficient \eqn{k_f = Sh\, D_{12} / d_p} for a packed bed of
#' particles extracted with supercritical CO2 (optionally + ethanol), using correlations commonly
#' employed in SFE modelling (e.g. as \code{kf} input/initial estimate for \code{\link{bicmod}}).
#'
#' @param temp Temperature (degrees Celsius).
#' @param pres Pressure (bar).
#' @param dp Particle diameter (m).
#' @param D12 Solute diffusion coefficient in the solvent (m2/s), e.g. from \code{\link{diffusivity_sc}}.
#' @param u Superficial solvent velocity (m/s). Alternatively give \code{flow} and \code{D}.
#' @param flow Solvent mass flow rate (kg/h), used with \code{D} when \code{u} is \code{NULL}.
#' @param D Inner bed (vessel) diameter (m).
#' @param porosity Bed (inter-particle) porosity, 0-1; used by Wilson-Geankoplis and to report the
#' interstitial velocity. Defaults to \code{0.4}. Compute it as \eqn{1 - \rho_{bed}/\rho_{particle}}
#' (as \code{\link{bicmod}} does).
#' @param method \code{"all"} (default) or any of \code{"tan_liou"}, \code{"wakao_kaguei"},
#' \code{"puiggene"}, \code{"king"}, \code{"wilson_geankoplis"}, \code{"mixed"}.
#' @param etoh_frac Ethanol mass fraction in the solvent; affects density and viscosity
#' (\code{\link{sfe_fluid_props}}).
#' @param rho,mu Optional solvent density (kg/m3) and viscosity (Pa s) overriding computed values.
#' @param drho Density difference (kg/m3) between solute-saturated and pure solvent, for the
#' Grashof number (natural convection; only used by \code{"mixed"}).
#' @param solubility Alternative to \code{drho}: solute solubility as a mass fraction in the
#' solvent (kg/kg); \eqn{\Delta\rho} is then estimated assuming ideal volume additivity with a solute
#' density \code{rho_solute}.
#' @param rho_solute Solute (liquid) density (kg/m3) for the \code{solubility} route. Default 920 (vegetable oil).
#' @param mixed_base Forced-convection correlation combined with natural convection in
#' \code{"mixed"} (default \code{"wakao_kaguei"}).
#' @param eos CO2 equation of state, see \code{\link{co2dens}}.
#'
#' @details
#' Dimensionless groups (superficial velocity \eqn{u}, particle diameter \eqn{d_p}):
#' \eqn{Re = \rho u d_p / \mu}, \eqn{Sc = \mu / (\rho D_{12})}, \eqn{Sh = k_f d_p / D_{12}},
#' \eqn{Gr = g\, d_p^3\, \rho\, \Delta\rho / \mu^2}.
#'
#' \itemize{
#' \item \code{"tan_liou"}: \eqn{Sh = 0.38\, Re^{0.83} Sc^{1/3}} - Tan, Liang & Liou (1988), measured for
#' SFE of beta-naphthol from packed beds at low Re (commonly cited as Tan & Liou, 1989).
#' \item \code{"wakao_kaguei"}: \eqn{Sh = 2 + 1.1\, Re^{0.6} Sc^{1/3}} - Wakao & Funazkri (1978), Wakao &
#' Kaguei (1982); general packed-bed correlation for \eqn{3 < Re < 10^4}, corrected for axial dispersion.
#' \item \code{"puiggene"}: \eqn{Sh = 0.206\, Re^{0.8} Sc^{1/3}} - Puiggene, Larrayoz & Recasens (1997),
#' liquid-to-supercritical-fluid transfer in packed beds.
#' \item \code{"king"}: \eqn{Sh = 0.2548\, Re^{0.5} Sc^{1/3}} - King, Cygnarowicz-Provost & Favati (1997),
#' evening-primrose oil SFE.
#' \item \code{"wilson_geankoplis"}: \eqn{Sh = (1.09/\varepsilon)\, Re^{1/3} Sc^{1/3}} for
#' \eqn{0.0016 < Re < 55} and \eqn{Sh = (0.25/\varepsilon)\, Re^{0.69} Sc^{1/3}} for \eqn{55 < Re < 1500}
#' - Wilson & Geankoplis (1966); low-Re liquid-phase packed-bed correlation often used for SFE.
#' \item \code{"mixed"}: natural + forced convection. King & Catchpole (1993) showed that, because
#' scCO2 has a very low kinematic viscosity and dissolved solutes change its density appreciably,
#' natural convection contributes significantly to \eqn{k_f} at the low Re of industrial beds
#' (\eqn{Gr/Re^2 \gtrsim 1}). Their own fitted constants are not reproduced here (they could not be
#' verified); instead the forced-convection Sherwood number of \code{mixed_base} is combined with the
#' Churchill (1983) free-convection relation for spheres
#' \eqn{Sh_N = 2 + 0.589\, Ra^{1/4} / [1 + (0.469/Sc)^{9/16}]^{4/9}} (\eqn{Ra = Gr\,Sc}) by the
#' Churchill-Usagi rule \eqn{Sh = (Sh_F^3 + Sh_N^3)^{1/3}} (assisting flow). Treat it as an
#' order-of-magnitude estimate; requires \code{drho} or \code{solubility}.
#' }
#'
#' The correlations disagree by up to an order of magnitude at Re < 1, which is typical of the
#' literature (no consensus exists); fitted \eqn{k_f} values from extraction curves (e.g.
#' \code{\link{bicmod}}) frequently fall below all of them because SFE particles are not
#' coated with free solute. Use the spread as an uncertainty band and compare relative changes on
#' scale-up rather than absolute values.
#'
#' @return A \code{data.frame} with one row per method: \code{method}, \code{reference}, \code{u}
#' (m/s), \code{u_int} (interstitial velocity, m/s), \code{Re}, \code{Sc}, \code{Gr}, \code{Sh},
#' \code{kf} (m/s), \code{Re_ok} (\code{TRUE}/\code{FALSE} if Re lies within the stated validity range;
#' \code{NA} where no range is defined), and the fluid \code{rho}, \code{mu}, \code{D12}.
#' @export
#'
#' @examples
#' D12 <- diffusivity_sc(40, 300, formula = "C57H104O6")$D12   # triolein-like solute
#' mt_correlation(40, 300, dp = 5e-4, D12 = D12, flow = 2, D = 0.03, porosity = 0.4)
#' mt_correlation(40, 300, dp = 5e-4, D12 = D12, u = 2e-3, method = "mixed", solubility = 0.008)
#'
#' @references
#' Tan, C.S., Liang, S.K., Liou, D.C. (1988), 'Fluid-solid mass transfer in a supercritical fluid extractor',
#' \emph{Chem. Eng. J.} \strong{38} (1), pp. 17-22, DOI: \url{https://doi.org/10.1016/0300-9467(88)80049-2}.
#'
#' Wakao, N., Funazkri, T. (1978), 'Effect of fluid dispersion coefficients on particle-to-fluid mass transfer
#' coefficients in packed beds: correlation of Sherwood numbers', \emph{Chem. Eng. Sci.} \strong{33} (10),
#' pp. 1375-1384, DOI: \url{https://doi.org/10.1016/0009-2509(78)85120-3}.
#'
#' Wakao, N., Kaguei, S. (1982), \emph{Heat and Mass Transfer in Packed Beds}, Gordon and Breach, New York.
#'
#' Puiggene, J., Larrayoz, M.A., Recasens, F. (1997), 'Free liquid-to-supercritical fluid mass transfer in packed
#' beds', \emph{Chem. Eng. Sci.} \strong{52} (2), pp. 195-212, DOI: \url{https://doi.org/10.1016/S0009-2509(96)00383-2}.
#'
#' King, J.W., Cygnarowicz-Provost, M., Favati, F. (1997), 'Supercritical fluid extraction of evening primrose oil:
#' kinetic and mass transfer effects', \emph{Ital. J. Food Sci.} \strong{9}, pp. 193-204.
#'
#' King, M.B., Catchpole, O.J. (1993), 'Physico-chemical data required for the design of near-critical fluid
#' extraction process', In: King, M.B., Bott, T.R. (eds.), \emph{Extraction of Natural Products Using
#' Near-Critical Solvents}, Blackie, Glasgow, pp. 184-231.
#'
#' Wilson, E.J., Geankoplis, C.J. (1966), 'Liquid mass transfer at very low Reynolds numbers in packed beds',
#' \emph{Ind. Eng. Chem. Fundam.} \strong{5} (1), pp. 9-14, DOI: \url{https://doi.org/10.1021/i160017a002}.
#'
#' Churchill, S.W. (1983), 'Free convection around immersed bodies', In: Schlunder, E.U. (ed.),
#' \emph{Heat Exchanger Design Handbook}, Hemisphere, section 2.5.7.
#'
#' Jokic, S., Nagy, B., Velic, D., Bucic-Kojic, A., Bilic, M. (2013), 'Supercritical fluid extraction of soybean oil
#' from the surface of spiked quartz sand - modelling study', \emph{Croat. J. Food Sci. Technol.} \strong{5} (2),
#' pp. 70-77 (compilation of the Sherwood correlations above).
#'
#' @seealso \code{\link{diffusivity_sc}}, \code{\link{sfe_fluid_props}}, \code{\link{sfe_scaleup}}, \code{\link{bicmod}}
mt_correlation <- function(temp, pres, dp, D12, u = NULL, flow = NULL, D = NULL, porosity = 0.4,
                           method = "all", etoh_frac = 0, rho = NULL, mu = NULL,
                           drho = NULL, solubility = NULL, rho_solute = 920,
                           mixed_base = "wakao_kaguei", eos = c("spanwagner", "bender")) {
  eos <- match.arg(eos)
  meths <- c("tan_liou", "wakao_kaguei", "puiggene", "king", "wilson_geankoplis", "mixed")
  if (identical(method, "all")) method <- meths
  if (!all(method %in% meths))
    stop("'method' must be 'all' or any of: ", paste(meths, collapse = ", "), ".")
  if (!mixed_base %in% setdiff(meths, "mixed")) stop("'mixed_base' must be a forced-convection method.")
  for (nm in c("temp", "pres", "dp", "D12", "porosity")) {
    v <- get(nm)
    if (!is.numeric(v) || length(v) != 1 || is.na(v)) stop("'", nm, "' must be a single numeric value.")
  }
  if (dp <= 0 || D12 <= 0) stop("'dp' and 'D12' must be positive.")
  if (porosity <= 0 || porosity >= 1) stop("'porosity' must lie strictly between 0 and 1.")

  fp <- sfe_fluid_props(temp, pres, etoh_frac = etoh_frac, eos = eos)
  if (is.null(rho)) rho <- fp$rho
  if (is.null(mu)) mu <- fp$mu

  if (is.null(u)) {
    if (is.null(flow) || is.null(D)) stop("Provide the superficial velocity 'u' (m/s), or 'flow' (kg/h) and 'D' (m).")
    u <- flow / 3600 / (rho * pi * D^2 / 4)
  }
  if (!is.numeric(u) || length(u) != 1 || u <= 0) stop("Superficial velocity must be a single positive value.")

  Re <- rho * u * dp / mu
  Sc <- mu / (rho * D12)

  if (is.null(drho) && !is.null(solubility)) {
    if (solubility < 0 || solubility >= 1) stop("'solubility' must be a mass fraction in [0, 1).")
    rho_sat <- 1 / ((1 - solubility) / rho + solubility / rho_solute)
    drho <- rho_sat - rho
  }
  Gr <- if (is.null(drho)) NA_real_ else 9.80665 * dp^3 * rho * abs(drho) / mu^2

  reg <- .sfe_sh_registry()
  out <- lapply(method, function(m) {
    if (m == "mixed") {
      ShF <- .sfe_sh_eval(mixed_base, Re, Sc, porosity)
      if (is.na(Gr)) {
        Sh <- NA_real_
      } else {
        Ra <- Gr * Sc
        ShN <- 2 + 0.589 * Ra^0.25 / (1 + (0.469 / Sc)^(9/16))^(4/9)
        Sh <- (ShF^3 + ShN^3)^(1/3)
      }
      ref <- paste0("Natural + forced (Churchill 1983 / Churchill-Usagi), base: ", reg[[mixed_base]]$label)
      rok <- NA
    } else {
      Sh <- .sfe_sh_eval(m, Re, Sc, porosity)
      ref <- reg[[m]]$label
      rng <- reg[[m]]$range
      rok <- if (m == "wilson_geankoplis") Re >= 0.0016 && Re <= 1500 else
        if (all(is.na(rng))) NA else Re >= rng[1] && Re <= rng[2]
    }
    data.frame(method = m, reference = ref, u = u, u_int = u / porosity, Re = Re, Sc = Sc, Gr = Gr,
               Sh = Sh, kf = Sh * D12 / dp, Re_ok = rok, rho = rho, mu = mu, D12 = D12,
               stringsAsFactors = FALSE)
  })
  if ("mixed" %in% method && is.na(Gr))
    warning("Method 'mixed' needs 'drho' or 'solubility' for the Grashof number; returned NA.", call. = FALSE)
  res <- do.call(rbind, out)
  rownames(res) <- NULL
  res
}
