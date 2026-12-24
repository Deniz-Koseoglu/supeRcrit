#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Subcritical water (SWE) solvent properties: density, permittivity,
#ionic product and Hansen solubility parameters vs temperature/pressure
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Room-temperature relative permittivity of common solvents, used to express
#hot water as an "equivalent organic solvent". Values are for the liquid at
#~25 degC (20 degC where marked) from the CRC Handbook of Chemistry and Physics,
#"Permittivity (Dielectric Constant) of Liquids" (Lide, ed.) and Smallwood (1996),
#Handbook of Organic Solvent Properties. Rounded to 0.1; literature scatter is ~1-2%.
.swe_solvent_eps <- data.frame(
  solvent = c("water", "glycerol", "DMSO", "ethylene glycol", "acetonitrile", "methanol",
              "ethanol", "acetone", "1-propanol", "2-propanol", "1-butanol", "dichloromethane",
              "tetrahydrofuran", "acetic acid", "ethyl acetate", "chloroform", "diethyl ether",
              "toluene", "n-hexane"),
  eps = c(78.4, 42.5, 46.7, 37.7, 35.9, 32.7, 24.5, 20.7, 20.5, 19.9, 17.5, 8.9,
          7.5, 6.2, 6.0, 4.8, 4.3, 2.4, 1.9),
  T_ref_C = c(25, 25, 20, 25, 25, 25, 25, 25, 25, 25, 25, 25, 22, 20, 25, 20, 20, 23, 20),
  stringsAsFactors = FALSE
)

#Pressure (bar) used for a "saturated liquid" state: the larger of 1 atm and 1.0005 x psat
#(the small margin keeps h2o_dens() on the liquid side of its saturation check).
.swe_psat_bar <- function(T_C) {
  vapply(T_C, function(x) {
    if(!is.finite(x) || x <= 0 || x >= 373.946) return(NA_real_)
    10 * h2o_prop("psat", x + 273.15)
  }, numeric(1))
}

#Liquid water density (kg/m3) via h2o_dens(); NA instead of an error for invalid states.
#h2o_dens() rejects P <= 1 bar exactly, so pressures at/below 1 bar (but above psat) are
#evaluated at 1.001 bar - a density change of ~5e-8 relative, i.e. none.
.swe_rho <- function(T_C, P_bar) {
  if(!is.finite(T_C) || !is.finite(P_bar)) return(NA_real_)
  P_eval <- max(P_bar, 1.001)
  out <- tryCatch(h2o_dens(temp = T_C, pres = P_eval), error = function(e) NA_real_)
  if(!is.numeric(out) || length(out) != 1) NA_real_ else out
}

#Uematsu & Franck (1980) relative static permittivity. T in K, rho in kg/m3.
.swe_eps_uf <- function(T_K, rho) {
  A <- c(7.62571, 244.003, -140.569, 27.7841, -96.2805, 41.7909, -10.2099, -45.2059, 84.6395, -35.8644)
  Ts <- T_K / 298.15
  rs <- rho / 1000
  1 + (A[1]/Ts)*rs + (A[2]/Ts + A[3] + A[4]*Ts)*rs^2 + (A[5]/Ts + A[6]*Ts + A[7]*Ts^2)*rs^3 +
    (A[8]/Ts^2 + A[9]/Ts + A[10])*rs^4
}

#Bandura & Lvov (2006) ionic product pKw. T in K, rho in g/cm3.
#model "R11-07": original Bandura-Lvov parameters (IAPWS R11-07, 2007/2019);
#model "R11-24": parameters re-fitted in the 2024 IAPWS revision (R11-24).
.swe_pkw <- function(T_K, rho_gcc, model = "R11-07") {
  p <- switch(model,
              "R11-07" = c(a0 = -0.864671, a1 = 8659.19, a2 = -22786.2, b0 = 0.642044, b1 = -56.8534, b2 = -0.375754),
              "R11-24" = c(a0 = -0.702132, a1 = 8681.05, a2 = -24145.1, b0 = 0.813876, b1 = -51.4471, b2 = -0.469920),
              stop("Argument 'pkw_model' must be one of 'R11-07' or 'R11-24'!"))
  n <- 6
  Mw <- 18.015268
  Q <- rho_gcc * exp(p[["a0"]] + p[["a1"]]/T_K + p[["a2"]]*rho_gcc^(2/3)/T_K^2)
  pkwG <- 0.61415 + 48251.33/T_K - 67707.93/T_K^2 + 10102100/T_K^3
  -2*n*(log10(1 + Q) - Q/(Q + 1)*rho_gcc*(p[["b0"]] + p[["b1"]]/T_K + p[["b2"]]*rho_gcc)) + pkwG + 2*log10(Mw/1000)
}

#' @title Properties of subcritical (pressurised hot) water
#'
#' @description Tabulates the solvent properties of liquid water that govern subcritical water extraction (SWE):
#' density, relative static permittivity (dielectric constant), ionic product (\eqn{pK_w}), Hansen solubility
#' parameters and the "equivalent" organic solvent of similar polarity, at any combination of temperature and pressure
#' in the compressed/saturated liquid region.
#'
#' @param T_C A \code{numeric} vector of temperatures in degrees Celsius (above 0 and below the critical temperature 373.946 degC).
#' @param P_bar Pressure in bar: a \code{numeric} vector (recycled against \code{T_C}), or \code{"sat"} (default) for the saturated
#' liquid, i.e. the larger of 1 atm and 1.0005 times the saturation pressure at each temperature. \code{NA} elements of a numeric
#' vector are also treated as \code{"sat"}.
#' @param pkw_model Parameter set of the Bandura-Lvov ionic-product equation: \code{"R11-24"} (default; the parameters re-fitted
#' in the 2024 IAPWS revision) or \code{"R11-07"} (Bandura & Lvov 2006, IAPWS R11-07); same functional form, differences below
#' ~0.1 pK units in the liquid.
#' @param ref_hsp A named \code{numeric} vector of the Hansen solubility parameters of water at 25 degC and 1 atm (MPa^0.5),
#' with names \code{dD}, \code{dP} and \code{dH}. Defaults to the Hansen (2007) values 15.5, 16.0 and 42.3.
#' @param solvents An optional \code{data.frame} with columns \code{solvent} and \code{eps} (room-temperature permittivity) used
#' for the equivalent-solvent lookup. Defaults to a built-in table of 19 common solvents (see \strong{Details}).
#'
#' @details
#' \strong{Density} \eqn{\rho} (kg/m3) is obtained from \code{\link{h2o_dens}} (IAPWS-95). That routine covers only the
#' \strong{liquid} region below the critical point and fails close to it; such points (and points below the saturation pressure,
#' i.e. steam) are returned as \code{NA} with an explanatory \code{flag} rather than an error. Pressures at or below 1 bar are
#' evaluated at 1.001 bar (the lower limit of \code{h2o_dens}), which changes the density by a negligible ~5e-8.
#'
#' \strong{Relative permittivity} is from Uematsu & Franck (1980), with \eqn{T_s = T/298.15} K and \eqn{\rho_s = \rho/1000}:
#' \deqn{\epsilon = 1 + (A_1/T_s)\rho_s + (A_2/T_s + A_3 + A_4 T_s)\rho_s^2 + (A_5/T_s + A_6 T_s + A_7 T_s^2)\rho_s^3 + (A_8/T_s^2 + A_9/T_s + A_{10})\rho_s^4}
#' with \eqn{A_1..A_{10}} = 7.62571, 244.003, -140.569, 27.7841, -96.2805, 41.7909, -10.2099, -45.2059, 84.6395, -35.8644.
#' In the liquid between 25 and 250 degC it agrees with the IAPWS R8-97 formulation (Fernandez et al. 1997) to within ~0.1-0.5%.
#'
#' \strong{Ionic product} is the Bandura & Lvov (2006) equation adopted by IAPWS (R11-07), with \eqn{T} in K and \eqn{\rho} in g/cm3:
#' \deqn{pK_w = -2n[\log_{10}(1+Q) - Q/(Q+1)\rho(\beta_0 + \beta_1/T + \beta_2\rho)] + pK_w^G + 2\log_{10}(M_w/1000)}
#' \deqn{Q = \rho\exp(\alpha_0 + \alpha_1/T + \alpha_2\rho^{2/3}/T^2)}
#' \deqn{pK_w^G = 0.61415 + 48251.33/T - 67707.93/T^2 + 10102100/T^3}
#' with \eqn{n = 6}, \eqn{M_w} = 18.015268 g/mol and (R11-07) \eqn{\alpha_0..\alpha_2} = -0.864671, 8659.19, -22786.2;
#' \eqn{\beta_0..\beta_2} = 0.642044, -56.8534, -0.375754 (R11-24: -0.702132, 8681.05, -24145.1; 0.813876, -51.4471, -0.469920).
#' Both parameter sets reproduce their IAPWS program-verification values to all printed digits.
#'
#' \strong{Hansen solubility parameters} follow the Hansen-Beerbower temperature corrections
#' \eqn{d\delta_D/dT = -1.25\alpha\delta_D}, \eqn{d\delta_P/dT = -0.5\alpha\delta_P},
#' \eqn{d\delta_H/dT = -(1.22\times10^{-3} + 0.5\alpha)\delta_H}, where \eqn{\alpha = -(1/\rho)(\partial\rho/\partial T)_P} is the volumetric
#' thermal expansion coefficient. Because \eqn{\int\alpha\,dT = \ln(\rho_0/\rho)} exactly, the corrections are integrated in closed form
#' from the reference state (25 degC, 1 atm, density \eqn{\rho_0}):
#' \deqn{\delta_D = \delta_{D,0}(\rho/\rho_0)^{1.25},\quad \delta_P = \delta_{P,0}(\rho/\rho_0)^{0.5},\quad \delta_H = \delta_{H,0}(\rho/\rho_0)^{0.5}\exp[-1.22\times10^{-3}(T - 298.15)]}
#' which also applies the same molar-volume scaling to pressure. The column \code{alpha_K} reports \eqn{\alpha} from central finite
#' differences (+/-1 K) of \code{h2o_dens} for information. Note that the Hansen-Beerbower rules were derived for ordinary organic liquids;
#' for water (whose hydrogen-bond network weakens much faster than they predict) they are an approximation and \eqn{\delta_H} stays high.
#'
#' The \strong{equivalent organic solvent} is the solvent in \code{solvents} whose room-temperature permittivity is closest
#' to that of the hot water. This is a polarity analogy only (e.g. water at ~200-250 degC has a permittivity similar to ethanol or
#' acetone at room temperature) and says nothing about hydrogen bonding. Built-in values (CRC Handbook of Chemistry and Physics;
#' Smallwood 1996; ~25 degC): water 78.4, glycerol 42.5, DMSO 46.7, ethylene glycol 37.7, acetonitrile 35.9, methanol 32.7, ethanol 24.5,
#' acetone 20.7, 1-propanol 20.5, 2-propanol 19.9, 1-butanol 17.5, dichloromethane 8.9, tetrahydrofuran 7.5, acetic acid 6.2,
#' ethyl acetate 6.0, chloroform 4.8, diethyl ether 4.3, toluene 2.4, n-hexane 1.9.
#'
#' @return A \code{data.frame} with one row per state point and columns \code{T_C}, \code{P_bar} (the pressure actually used),
#' \code{rho_kgm3}, \code{eps_r}, \code{pKw}, \code{alpha_K} (1/K), \code{dD}, \code{dP}, \code{dH}, \code{dT} (total HSP, MPa^0.5),
#' \code{equiv_solvent}, \code{equiv_solvent_eps}, \code{valid} (\code{logical}) and \code{flag} (\code{"ok"} or the reason a point is \code{NA}).
#' @export
#'
#' @references
#' Uematsu, M., Franck, E.U. (1980), 'Static dielectric constant of water and steam', \emph{J. Phys. Chem. Ref. Data} \strong{9}, pp. 1291-1306, DOI: \url{https://doi.org/10.1063/1.555632}.
#'
#' Fernandez, D.P., Goodwin, A.R.H., Lemmon, E.W., Levelt Sengers, J.M.H., Williams, R.C. (1997), 'A formulation for the static permittivity of water and steam...', \emph{J. Phys. Chem. Ref. Data} \strong{26}, pp. 1125-1166 (IAPWS R8-97), DOI: \url{https://doi.org/10.1063/1.555997}.
#'
#' Bandura, A.V., Lvov, S.N. (2006), 'The ionization constant of water over wide ranges of temperature and density', \emph{J. Phys. Chem. Ref. Data} \strong{35}, pp. 15-30, DOI: \url{https://doi.org/10.1063/1.1928231}.
#'
#' IAPWS R11-07(2019), \emph{Release on the Ionization Constant of H2O}; IAPWS R11-24 (2024), \emph{Revised Release on the Ionization Constant of H2O}.
#'
#' Hansen, C.M. (2007), \emph{Hansen Solubility Parameters: A User's Handbook}, 2nd ed., CRC Press, Boca Raton.
#'
#' @examples
#' water_props(c(25, 100, 150, 200, 250, 300))
#' water_props(200, P_bar = 100)
#'
#' @seealso \code{\link{water_props_plot}}, \code{\link{h2o_dens}}
water_props <- function(T_C, P_bar = "sat", pkw_model = c("R11-24", "R11-07"),
                        ref_hsp = c(dD = 15.5, dP = 16.0, dH = 42.3), solvents = NULL) {
  pkw_model <- match.arg(pkw_model)
  if(!is.numeric(T_C) || length(T_C) == 0) stop("Argument 'T_C' must be a non-empty numeric vector (degC)!")
  if(!all(c("dD", "dP", "dH") %in% names(ref_hsp))) stop("Argument 'ref_hsp' must be a named numeric vector with elements 'dD', 'dP' and 'dH'!")
  if(is.null(solvents)) solvents <- .swe_solvent_eps
  if(!is.data.frame(solvents) || !all(c("solvent", "eps") %in% names(solvents))) stop("Argument 'solvents' must be a data.frame with columns 'solvent' and 'eps'!")

  #Recycle T and P to a common length
  sat_all <- is.character(P_bar)
  if(sat_all && !identical(tolower(P_bar), "sat")) stop("Argument 'P_bar' must be numeric (bar) or \"sat\"!")
  if(sat_all) P_bar <- NA_real_
  nn <- max(length(T_C), length(P_bar))
  T_C <- rep_len(T_C, nn)
  P_in <- rep_len(as.numeric(P_bar), nn)
  is_sat <- is.na(P_in)
  P_use <- ifelse(is_sat, pmax(1.01325, 1.0005*.swe_psat_bar(T_C)), P_in)

  rho <- alpha <- rep(NA_real_, nn)
  flag <- rep("ok", nn)
  for(i in seq_len(nn)) {
    Ti <- T_C[i]; Pi <- P_use[i]
    if(!is.finite(Ti) || Ti <= 0 || Ti >= 373.946) { flag[i] <- "T outside liquid range (0-373.946 degC)"; next }
    if(!is.finite(Pi)) { flag[i] <- "pressure undefined"; next }
    if(Pi > 220.64) { flag[i] <- "P above the critical pressure (h2o_dens covers <220.64 bar)"; next }
    psat_i <- .swe_psat_bar(Ti)
    if(is.finite(psat_i) && Pi <= 0.9999*psat_i) { flag[i] <- "P below saturation pressure (steam, not liquid)"; next }
    rho[i] <- .swe_rho(Ti, Pi)
    if(!is.finite(rho[i])) { flag[i] <- "density failed (too close to the critical point)"; next }
    #Thermal expansion coefficient by finite differences (central; one-sided if a neighbour is not liquid)
    rp <- .swe_rho(Ti + 1, Pi)
    rm <- .swe_rho(Ti - 1, Pi)
    alpha[i] <- if(is.finite(rp) && is.finite(rm)) -(rp - rm)/(2*rho[i]) else
      if(is.finite(rm)) -(rho[i] - rm)/rho[i] else if(is.finite(rp)) -(rp - rho[i])/rho[i] else NA_real_
  }

  T_K <- T_C + 273.15
  eps <- .swe_eps_uf(T_K, rho)
  pkw <- .swe_pkw(T_K, rho/1000, model = pkw_model)

  #Hansen-Beerbower corrections integrated in closed form from 25 degC / 1 atm
  rho0 <- .swe_rho(25, 1.01325)
  rr <- rho/rho0
  dD <- ref_hsp[["dD"]]*rr^1.25
  dP <- ref_hsp[["dP"]]*rr^0.5
  dH <- ref_hsp[["dH"]]*rr^0.5*exp(-1.22e-3*(T_K - 298.15))
  dT <- sqrt(dD^2 + dP^2 + dH^2)

  #Equivalent organic solvent by closest room-temperature permittivity
  eq_idx <- vapply(eps, function(e) if(is.finite(e)) which.min(abs(solvents[["eps"]] - e)) else NA_integer_, integer(1))
  out <- data.frame(T_C = T_C, P_bar = P_use, rho_kgm3 = rho, eps_r = eps, pKw = pkw, alpha_K = alpha,
                    dD = dD, dP = dP, dH = dH, dT = dT,
                    equiv_solvent = solvents[["solvent"]][eq_idx], equiv_solvent_eps = solvents[["eps"]][eq_idx],
                    valid = flag == "ok", flag = flag, stringsAsFactors = FALSE)
  attr(out, "pkw_model") <- pkw_model
  out
}

#' @title Plot permittivity and ionic product of subcritical water vs temperature
#'
#' @description Plots the relative permittivity (dielectric constant) and \eqn{pK_w} of liquid water against temperature
#' at a fixed pressure (or along the saturation curve), marking the room-temperature permittivity of common organic
#' solvents so that hot water can be read as an "equivalent solvent". See \code{\link{water_props}} for the correlations.
#'
#' @param P_bar Pressure in bar (a single value) or \code{"sat"} (default) for the saturated liquid.
#' @param T_range A \code{numeric} vector of length 2: the temperature range (degC). Defaults to \code{c(25, 350)}.
#' Temperatures at which water is not liquid at \code{P_bar} are dropped.
#' @param n Number of temperature points. Defaults to 80.
#' @param pkw_model Passed to \code{\link{water_props}}.
#' @param solvents An optional solvent permittivity table (see \code{\link{water_props}}). The solvents whose permittivity
#' falls within the plotted range are marked.
#'
#' @return A \code{ggplot} object with two facets (permittivity and \eqn{pK_w}); the underlying data are in \code{$data}.
#' @export
#'
#' @examples
#' water_props_plot()
#' water_props_plot(P_bar = 100, T_range = c(50, 300))
#'
#' @seealso \code{\link{water_props}}
#' @import ggplot2
water_props_plot <- function(P_bar = "sat", T_range = c(25, 350), n = 80, pkw_model = c("R11-24", "R11-07"), solvents = NULL) {
  pkw_model <- match.arg(pkw_model)
  if(length(P_bar) != 1) stop("Argument 'P_bar' must be a single pressure (bar) or \"sat\"!")
  if(!is.numeric(T_range) || length(T_range) != 2) stop("Argument 'T_range' must be a numeric vector of length 2!")
  if(is.null(solvents)) solvents <- .swe_solvent_eps
  tt <- seq(max(min(T_range), 0.1), min(max(T_range), 373.9), length.out = n)
  wp <- water_props(tt, P_bar = P_bar, pkw_model = pkw_model, solvents = solvents)
  wp <- wp[wp[["valid"]], , drop = FALSE]
  if(nrow(wp) < 2) stop("Water is not liquid over the requested temperature range at this pressure!")

  long <- rbind(data.frame(T_C = wp[["T_C"]], value = wp[["eps_r"]], property = "Relative permittivity (dielectric constant)"),
                data.frame(T_C = wp[["T_C"]], value = wp[["pKw"]], property = "Ionic product, pKw"))
  long[["property"]] <- factor(long[["property"]], levels = c("Relative permittivity (dielectric constant)", "Ionic product, pKw"))

  #Solvent markers on the permittivity facet: intersect each solvent's eps with the curve
  er <- range(wp[["eps_r"]])
  sv <- solvents[solvents[["eps"]] >= er[1] & solvents[["eps"]] <= er[2] & solvents[["solvent"]] != "water", , drop = FALSE]
  if(nrow(sv) > 0) {
    ord <- order(wp[["eps_r"]])
    sv[["T_C"]] <- stats::approx(wp[["eps_r"]][ord], wp[["T_C"]][ord], xout = sv[["eps"]], ties = mean)$y
    sv[["property"]] <- factor("Relative permittivity (dielectric constant)", levels = levels(long[["property"]]))
    sv[["lab"]] <- paste0(sv[["solvent"]], " (", sv[["eps"]], ")")
  }

  ptitle <- if(identical(P_bar, "sat")) "Saturated liquid water" else paste0("Liquid water at ", P_bar, " bar")
  p <- ggplot(long, aes(x = .data[["T_C"]], y = .data[["value"]])) +
    geom_line(linewidth = 0.9, colour = "#1f5f8b") +
    facet_wrap(~ property, ncol = 1, scales = "free_y") +
    labs(x = "Temperature (\u00b0C)", y = NULL, title = ptitle,
         subtitle = paste0("Permittivity: Uematsu & Franck (1980); pKw: Bandura & Lvov (2006), IAPWS ", pkw_model,
                           "\nDensity: IAPWS-95. Red points: organic solvents with the same room-temperature permittivity")) +
    theme_bw() + theme(strip.background = element_rect(fill = "grey92"))
  if(nrow(sv) > 0) {
    p <- p + geom_point(data = sv, aes(x = .data[["T_C"]], y = .data[["eps"]]), colour = "#c0392b", size = 2) +
      ggrepel::geom_text_repel(data = sv, aes(x = .data[["T_C"]], y = .data[["eps"]], label = .data[["lab"]]),
                               size = 3, colour = "#c0392b", nudge_x = 15, nudge_y = 6, direction = "y",
                               min.segment.length = 0, segment.colour = "grey60", seed = 1)
  }
  p
}
