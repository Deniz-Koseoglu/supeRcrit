#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Solubility of organic solutes in subcritical (hot liquid) water vs temperature
#from the ambient solubility (Miller and Srinivas correlations for crystalline
#solids; solutes that are liquid at the reference temperature are treated
#separately), the solubility-limited minimum water-to-feed ratio, and fitting of
#the correlation constant to measured points
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.swl_Mw <- 18.015268 #g/mol, IAPWS molar mass of water

#Correlation forms: ln x(T) = (T0/T) ln x(T0) + C g(T, T0), T in K
.swl_model <- function(model) switch(model,
  miller = list(C = 15, g = function(T_K, T0_K) (T_K/T0_K - 1)^3, T_max_K = 498.15), #"298 K to 498 K" = 25-225 degC
  srinivas = list(C = 11, g = function(T_K, T0_K) 1 - T0_K/T_K, T_max_K = 415.85),
  stop("Argument 'model' must be one of 'miller' or 'srinivas'!", call. = FALSE))

#Upper temperature (K) of the measured liquid-solute data against which the C = 0 estimate was checked
#(Miller & Hawthorne 2000a, 2000b; Mathis et al. 2004: 298-473 K)
.swl_T_max_liquid_K <- 473.15

#Pressure actually used (bar): "sat" / NA -> the larger of 1 atm and 1.0005 x psat (liquid side of saturation)
.swl_pressure <- function(T_C, P_bar) {
  if(is.character(P_bar)) {
    if(!identical(tolower(P_bar), "sat")) stop("Argument 'P_bar' must be numeric (bar) or \"sat\"!", call. = FALSE)
    P_bar <- NA_real_
  }
  if(!is.numeric(P_bar) || !(length(P_bar) %in% c(1, length(T_C)))) stop("Argument 'P_bar' must be \"sat\", a single pressure or one pressure per temperature (bar)!", call. = FALSE)
  P <- rep_len(as.numeric(P_bar), length(T_C))
  sat <- is.na(P)
  P[sat] <- pmax(1.01325, 1.0005*.swe_psat_bar(T_C[sat]))
  P
}

#Liquid water density (kg/m3) at T_C / P (bar); NA where water is not liquid or outside h2o_dens()'s range
.swl_rho <- function(T_C, P) {
  vapply(seq_along(T_C), function(i) {
    Ti <- T_C[i]; Pi <- P[i]
    if(!is.finite(Ti) || Ti <= 0 || Ti >= 373.946 || !is.finite(Pi) || Pi > 220.64) return(NA_real_)
    ps <- .swe_psat_bar(Ti)
    if(is.finite(ps) && Pi <= 0.9999*ps) return(NA_real_)
    .swe_rho(Ti, Pi)
  }, numeric(1))
}

#Mole fraction <-> mass ratio w (g solute per kg water)
.swl_w_from_x <- function(x, M) 1000*(M/.swl_Mw)*x/(1 - x)
.swl_x_from_w <- function(w, M) { n <- w/M; n/(n + 1000/.swl_Mw) }

#Applicability notes (named: code = English text). C is the constant actually used.
.swl_notes <- function(model, solute_class, x0, T0_C, T_K, solute_state = "solid", C = NA_real_) {
  out <- character(0)
  liquid <- identical(solute_state, "liquid")
  if(!liquid && model == "miller" && solute_class == "phenolic")
    out[["phenolic_miller"]] <- "The Miller correlation was derived for crystalline non-polar solids (PAHs, carbazole); for phenolics consider the Srinivas form, fitted to gallic acid, protocatechuic acid and catechin."
  if(!liquid && model == "srinivas" && solute_class == "neutral")
    out[["neutral_srinivas"]] <- "The Srinivas form was fitted to three phenolics (gallic acid, protocatechuic acid, catechin); for non-polar crystalline solids use the Miller correlation (for solutes that are liquid at T0 choose the liquid solute state)."
  if(solute_class == "base" || (solute_class == "acid" && model == "miller"))
    out[["ionisable"]] <- "Ionisable solute: its solubility depends on pH and ionisation (pKa and pKw change with temperature), which the correlation ignores; it was derived for neutral solutes in pure water."
  if(solute_class == "acid" && model == "srinivas")
    out[["acid_srinivas"]] <- "The Srinivas basis includes two phenolic acids (gallic and protocatechuic acid) but ionisation is not modelled; other acids may deviate."
  #Only for the published C = 11: a C fitted to measured data does not carry the between-compound spread
  if(!liquid && model == "srinivas" && solute_class %in% c("phenolic", "acid") &&
     is.finite(C) && abs(C - .swl_model("srinivas")$C) < 1e-9)
    out[["srinivas_spread"]] <- "C = 11 is a compromise over three phenolics: fitted to the data of Srinivas et al. (2010) one compound at a time, gallic acid gives C = 11.1, protocatechuic acid 6.5 and catechin 12.9, so the prediction may be off by up to about 3-fold. Fit C to measured data where available."
  if(solute_class %in% c("glycoside", "sugar"))
    out[["sugar"]] <- "Sugars and glycosides are outside the basis of the correlation (very water-soluble, strongly hydrogen-bonding solutes): fit the constant C to measured solubilities instead."
  if(liquid && is.finite(C) && C > 0)
    out[["liquid_C"]] <- "Solute liquid at T0 but C > 0: the published constants (Miller 15, Srinivas 11) were fitted to crystalline solids and over-predict liquid solutes by more than an order of magnitude at 200 \u00b0C (Miller & Hawthorne 2000; Mathis et al. 2004); the liquids checked give C < 0 in the Miller form (alkylbenzenes: about -4). Use C = 0 or fit C to measured points."
  if(liquid && is.finite(C) && C == 0)
    out[["liquid_solute"]] <- "Solute liquid at T0: the published constants were fitted to crystalline solids and over-predict liquid solutes (C = 15 by about 3-5 times at 100 \u00b0C and 25-100 times at 200 \u00b0C; Miller & Hawthorne 2000; Mathis et al. 2004). C = 0 is used, ln x = (T0/T) ln x0, which over-predicts measured alkylbenzene and flavour-compound data by up to a factor of about 3.6 (4.9 for tetraethyltin) up to 200 \u00b0C; fit C to measured points where available (alkylbenzenes: C of about -4)."
  if(is.finite(x0) && x0 > 0.01)
    out[["x0_high"]] <- "The ambient solubility is high (x0 > 0.01); the correlations were developed for sparingly soluble solutes."
  if(abs(T0_C - 25) > 15)
    out[["T0"]] <- "The reference temperature T0 is far from 25 \u00b0C; the correlations were built from ambient-temperature solubilities."
  if(liquid) {
    if(any(T_K > .swl_T_max_liquid_K + 1e-9, na.rm = TRUE))
      out[["extrapolated_liquid"]] <- "Some temperatures lie above 473 K, the upper limit of the liquid-solute data against which the estimate was checked (Miller & Hawthorne 2000; Mathis et al. 2004): the values there are extrapolations."
  } else if(any(T_K > .swl_model(model)$T_max_K + 1e-9, na.rm = TRUE))
    out[["extrapolated"]] <- "Some temperatures lie above the range on which the correlation is based (Miller: 298-498 K; Srinivas: 298-416 K): the values there are extrapolations."
  out
}

#' @title Solubility of an organic solute in subcritical water vs temperature
#'
#' @description Estimates how the solubility of an organic solute in liquid (subcritical) water rises with temperature from
#' its solubility at ambient temperature, using the correlation of Miller et al. (1998) for crystalline solids or the form
#' fitted by Srinivas et al. (2010) to phenolics, with a separate (more conservative) treatment of solutes that are liquid at
#' the reference temperature, and converts the result to mole fraction, g per kg water and g/L together with the
#' solubility-limited minimum water-to-feed ratio of an extraction.
#'
#' @param T_C A \code{numeric} vector of temperatures, degC.
#' @param x0 Solubility at \code{T0_C} as a mole fraction (0-1). Give exactly one of \code{x0}, \code{S0_gL} and
#' \code{S0_gkg}.
#' @param S0_gL Solubility at \code{T0_C} in g/L, per litre of water at \code{T0_C} (requires \code{M}; see \strong{Units}).
#' @param M Molar mass of the solute, g/mol. Needed for \code{S0_gL}/\code{S0_gkg} and for the g/kg, g/L and
#' \eqn{S/F_{min}} outputs (these are \code{NA} without it).
#' @param T0_C Temperature of the ambient solubility, degC. Defaults to 25.
#' @param model \code{"miller"} (default; Miller et al. 1998) or \code{"srinivas"} (Srinivas et al. 2010); see \strong{Details}.
#' @param C The correlation constant. \code{NULL} (default) uses the published value for a solid solute (15 for Miller, 11 for
#' Srinivas) and 0 for a liquid one (\code{solute_state = "liquid"}); a value fitted to measured data with
#' \code{\link{swe_fit_water_solubility}} can be supplied.
#' @param loading Optional extractable content of the solute in the feed, g per kg feed (= mg/g), for the minimum
#' water-to-feed ratio.
#' @param P_bar Pressure, bar: \code{"sat"} (default; the saturated liquid, at least 1 atm), a single value or one value per
#' temperature. It is used only for the water density (the correlations ignore pressure).
#' @param solute_class Type of solute, used for the applicability notes: \code{"neutral"} (default), \code{"phenolic"},
#' \code{"acid"} (ionisable acid), \code{"base"} (ionisable base), \code{"glycoside"} or \code{"sugar"}.
#' @param warn \code{logical}. If \code{TRUE} (default), applicability notes are also issued as a warning.
#' @param solute_state \code{"solid"} (default; the solute is crystalline at \code{T0_C}) or \code{"liquid"} (it is liquid at
#' \code{T0_C}, e.g. alkylbenzenes, terpene hydrocarbons, carvone, 1,8-cineole, eugenol). For a liquid solute \code{C = NULL}
#' gives \code{C = 0}; see \strong{Liquid solutes}.
#' @param S0_gkg Solubility at \code{T0_C} in g per kg water (requires \code{M}; see \strong{Units}).
#'
#' @details
#' \strong{Correlations} (\eqn{T} and \eqn{T_0} in K, \eqn{x} the mole-fraction solubility):
#' \itemize{
#'   \item Miller et al. (1998), sparingly soluble crystalline solids (anthracene, pyrene, chrysene, perylene, carbazole;
#'   298-498 K):
#'   \deqn{\ln x(T) = \frac{T_0}{T}\ln x(T_0) + C\left(\frac{T}{T_0} - 1\right)^3,\quad C = 15}
#'   Without the cubic term (\eqn{C = 0}) it reduces to the simpler estimate \eqn{\ln x(T) = (T_0/T)\ln x(T_0)}, which the
#'   review of Yabalak et al. (2023, Table 1) lists for Miller et al. (1998).
#'   \item Srinivas et al. (2010), gallic acid, protocatechuic acid and catechin (298.75-415.85 K):
#'   \deqn{\ln x(T) = \frac{T_0}{T}\ln x(T_0) + C\left(1 - \frac{T_0}{T}\right),\quad C = 11}
#' }
#' Both need only the ambient solubility. They describe neutral solutes in pure water whose solubility is limited by a
#' separate solute phase; pressure (in the compressed-liquid range) is neglected. The forms and constants were taken from
#' the review of Yabalak et al. (2023, eqs. 1 and 13; the MathML of the open-access article prints the Miller constant as the
#' integer 15).
#'
#' \strong{Accuracy of the published constants.} Against measured data, \eqn{C = 15} reproduces the anthracene solubilities
#' of Karasek et al. (2006; 313-483 K, mole fractions, NIST ThermoML record of doi:10.1021/je050427r) within a factor of 1.7
#' from the ambient value \eqn{x_0} = 8.1e-9 (fitted \eqn{C} = 14.4 +/- 1.0). \eqn{C = 11} is one constant for three
#' compounds: against the data of Srinivas et al. (2010) (NIST ThermoML record of doi:10.1021/je901097n, read per kg water,
#' \eqn{x_0} fixed at 298.75 K, 298.75-415.85 K) it is within 1.3-fold for gallic acid (fitted \eqn{C} = 11.1 +/- 0.3), but
#' over-predicts protocatechuic acid 1.5- to 3.1-fold (fitted \eqn{C} = 6.5 +/- 0.4; \eqn{x} = 0.38 against 0.12-0.13 at
#' 415.85 K) and under-predicts catechin up to about 2.4-fold at 335-355 K (fitted \eqn{C} = 12.9 +/- 1.1); a joint fit to
#' the three compounds gives about 10.2. For other phenolics expect up to about 3-fold uncertainty, and fit \eqn{C} with
#' \code{\link{swe_fit_water_solubility}} when measured data exist.
#'
#' \strong{Liquid solutes.} The cubic term was fitted to crystalline solids, whose solubility rises steeply with temperature
#' partly through the fusion (solid-fugacity) contribution. Solutes that are liquid at \eqn{T_0} (BTEX, alkanes, terpene
#' hydrocarbons such as limonene and p-cymene, carvone, 1,8-cineole, eugenol, ...) have no such term and their solubility
#' rises much less. With \eqn{C = 15} the Miller form over-predicts measured liquid solubilities by about 3-5 times at
#' 373 K, 7-9 times at 423 K and 25-100 times at 473 K (ethylbenzene, m-xylene and benzene at 50 bar, Mathis et al. 2004;
#' benzene 4.0e-4 to 4.1e-3 and tetraethyltin 3e-9 to 8.8e-7, Miller & Hawthorne 2000a; carvone 9.7e-5 to 2.5e-3,
#' Miller & Hawthorne 2000b; all from 298 to 473 K); the Srinivas form with \eqn{C = 11} is worse (about 100 times for
#' ethylbenzene at 473 K). The C = 15 form must therefore not be used for liquid solutes. With
#' \code{solute_state = "liquid"} and no \code{C}, \eqn{C = 0} is used (both forms then reduce to
#' \eqn{\ln x(T) = (T_0/T)\ln x(T_0)}); it over-predicts the same data by a factor of about 1.2-3.6 (4.9 for
#' tetraethyltin). Better, fit \eqn{C} to measured points: the alkylbenzenes of Mathis et al. (2004) give \eqn{C} of about
#' -4 in the Miller form. A note is issued when a liquid solute is used with \eqn{C > 0}.
#'
#' Other forms in the review are not included. The liquid-organics model of Mathis et al. (2004), as printed in the review
#' (Yabalak et al. 2023, eq. 11), \eqn{\ln x(T) = (T_0/T)\ln x(T_0) + 2((T - T_0)/T_0 - 1)^3}, does not return \eqn{x(T_0)}
#' at \eqn{T = T_0} (it gives \eqn{x(T_0)e^{-2}}), and the original paper was not available to check it. The organic-acid form
#' of Kayan et al. (eq. 12), \eqn{\ln x(T) = (1.85\,T_0/T - 1)\ln x(T_0)}, does not reproduce, as printed, the benzoic acid
#' data quoted with it (0.36 instead of 1.36e-2 at 473 K), presumably a transcription error. The remaining forms are
#' dielectric-constant corrected equations fitted to single drugs.
#'
#' \strong{Units.} With \eqn{M_w} = 18.015268 g/mol, the mass ratio is \eqn{w = 1000 (M/M_w)\,x/(1 - x)} g per kg water (exact)
#' and the concentration is \eqn{w\rho_w/1000} g/L, i.e. per litre of water at \eqn{T} (equal to per litre of solution in
#' dilute solution). \eqn{\rho_w} is the IAPWS-95 liquid density from \code{\link{h2o_dens}} at \code{P_bar}. An ambient
#' solubility given in g/L is converted in the same way at \code{T0_C}; one given in g per kg water (\code{S0_gkg}) needs no
#' density. Literature values in g/L for hot water often refer to the volume of water at ambient temperature (about g per kg
#' water) rather than to the solution at \eqn{T}: Srinivas et al. (2010) report up to 2870 g/L (gallic acid, 415.85 K), more
#' than any solution can hold. Read per kg water this gives \eqn{x} = 0.233, the mole fraction tabulated by Yabalak et al.
#' (2023, Table 3); read per litre of water at \eqn{T} it gives about 6% more. Give such data as \code{S0_gkg} (and
#' \code{S_gkg} in \code{\link{swe_fit_water_solubility}}).
#'
#' \strong{Minimum water-to-feed ratio.} If all of the solute is to be dissolved at saturation,
#' \eqn{S/F_{min} = loading/w} (kg water per kg feed), a lower bound for the solvent consumption of a solubility-limited
#' extraction.
#'
#' \strong{Applicability.} Notes are returned (attribute \code{"applicability"}) and, with \code{warn = TRUE}, issued as a
#' warning when the solute class lies outside the basis of the chosen correlation (ionisable acids and bases, glycosides and
#' sugars; phenolics with the Miller form), for the Srinivas form with its published \eqn{C = 11} and phenolics or acids
#' (spread of \eqn{C} between compounds), for liquid solutes (accuracy of \eqn{C = 0}, or \eqn{C > 0}), when the ambient solubility is high
#' (\eqn{x_0 > 0.01}), when \code{T0_C} is far from 25 degC or when temperatures exceed the range of the original data
#' (Miller 498 K, Srinivas 415.85 K, liquid solutes 473 K). Rows are flagged individually in the \code{flag} column; a
#' predicted \eqn{x \ge 1} (no longer a sparingly soluble solute) is set to \code{NA}.
#'
#' @return A \code{data.frame} with columns \code{T_C}, \code{T_K}, \code{P_bar} (pressure used), \code{rho_kgm3},
#' \code{x} (mole fraction), \code{enhancement} (\eqn{x/x_0}), \code{g_per_kg} (g solute per kg water), \code{g_per_L},
#' \code{SF_min} (kg water per kg feed; \code{NA} without \code{loading}) and \code{flag}, with attributes \code{settings}
#' (model, \code{C}, \code{x0}, \code{T0_C}, \code{M}, \code{loading}, \code{solute_class}, \code{solute_state}) and
#' \code{applicability} (named \code{character} vector of notes, possibly empty).
#' @export
#'
#' @references
#' Miller, D.J., Hawthorne, S.B., Gizir, A.M., Clifford, A.A. (1998), 'Solubility of polycyclic aromatic hydrocarbons in subcritical water from 298 K to 498 K', \emph{J. Chem. Eng. Data} \strong{43}(6), pp. 1043-1047, DOI: \url{https://doi.org/10.1021/je980094g}.
#'
#' Miller, D.J., Hawthorne, S.B. (2000a), 'Solubility of liquid organics of environmental interest in subcritical (hot/liquid) water from 298 K to 473 K', \emph{J. Chem. Eng. Data} \strong{45}(1), pp. 78-81, DOI: \url{https://doi.org/10.1021/je990190x}.
#'
#' Miller, D.J., Hawthorne, S.B. (2000b), 'Solubility of liquid organic flavor and fragrance compounds in subcritical (hot/liquid) water from 298 K to 473 K', \emph{J. Chem. Eng. Data} \strong{45}(2), pp. 315-318, DOI: \url{https://doi.org/10.1021/je990278a}.
#'
#' Mathis, J., Gizir, A.M., Yang, Y. (2004), 'Solubility of alkylbenzenes and a model for predicting the solubility of liquid organics in high-temperature water', \emph{J. Chem. Eng. Data} \strong{49}(5), pp. 1269-1272, DOI: \url{https://doi.org/10.1021/je034235c}.
#'
#' Karasek, P., Planeta, J., Roth, M. (2006), 'Solubility of solid polycyclic aromatic hydrocarbons in pressurized hot water at temperatures from 313 K to the melting point', \emph{J. Chem. Eng. Data} \strong{51}(2), pp. 616-622, DOI: \url{https://doi.org/10.1021/je050427r}.
#'
#' Srinivas, K., King, J.W., Howard, L.R., Monrad, J.K. (2010), 'Solubility of gallic acid, catechin, and protocatechuic acid in subcritical water from (298.75 to 415.85) K', \emph{J. Chem. Eng. Data} \strong{55}(9), pp. 3101-3108, DOI: \url{https://doi.org/10.1021/je901097n}.
#'
#' Yabalak, E., Akay, S., Kayan, B., Gizir, A.M., Yang, Y. (2023), 'Solubility and decomposition of organic compounds in subcritical water', \emph{Molecules} \strong{28}(3), 1000, DOI: \url{https://doi.org/10.3390/molecules28031000}.
#'
#' @examples
#' #Chrysene (crystalline; x0 = 6.3e-10 at 25 degC, Miller et al. 1998 as tabulated by Yabalak et al. 2023, Table 1;
#' #M = 228.29 g/mol), 5 g/kg in the feed
#' swe_water_solubility(c(25, 100, 150, 200, 225), x0 = 6.3e-10, M = 228.29, loading = 5)
#' #Gallic acid, Srinivas form, from x0 = 1.24e-3 at 298.75 K (Yabalak et al. 2023, Table 3). At 142.7 degC the
#' #correlation gives x = 0.18 against the measured 0.233; the "high solubility" flag only concerns the
#' #dilute-solution g/L conversion
#' swe_water_solubility(c(25.6, 82.1, 142.7), x0 = 1.24e-3, T0_C = 25.6, M = 170.12, model = "srinivas",
#'                      solute_class = "phenolic", warn = FALSE)
#' #Liquid solute: ethylbenzene, x0 = 2.8e-5 at 298 K (Mathis et al. 2004, measured 9.2e-5 / 2.4e-4 / 8.1e-4 at
#' #373 / 423 / 473 K). C = 0 is used; the crystalline-solid C = 15 would give 35 times the value at 473 K
#' swe_water_solubility(c(99.85, 149.85, 199.85), x0 = 2.8e-5, T0_C = 24.85, M = 106.17, solute_state = "liquid",
#'                      warn = FALSE)
#'
#' @seealso \code{\link{swe_fit_water_solubility}}, \code{\link{water_props}}, \code{\link{swe_window}}
swe_water_solubility <- function(T_C, x0 = NULL, S0_gL = NULL, M = NULL, T0_C = 25, model = c("miller", "srinivas"),
                                 C = NULL, loading = NULL, P_bar = "sat",
                                 solute_class = c("neutral", "phenolic", "acid", "base", "glycoside", "sugar"), warn = TRUE,
                                 solute_state = c("solid", "liquid"), S0_gkg = NULL) {
  model <- match.arg(model)
  solute_class <- match.arg(solute_class)
  solute_state <- match.arg(solute_state)
  if(!is.numeric(T_C) || !length(T_C) || any(!is.finite(T_C))) stop("Argument 'T_C' must be a non-empty vector of finite temperatures (degC)!", call. = FALSE)
  .sev_num1(T0_C, "T0_C")
  if(T0_C <= 0 || T0_C >= 373.946) stop("Argument 'T0_C' must lie in the liquid range of water (0-373.946 degC)!", call. = FALSE)
  if(!is.null(M)) .sev_num1(M, "M", 0, strict = TRUE)
  if((!is.null(x0)) + (!is.null(S0_gL)) + (!is.null(S0_gkg)) != 1)
    stop("Give the ambient solubility either as a mole fraction ('x0'), in g/L ('S0_gL') or in g per kg water ('S0_gkg')!", call. = FALSE)
  if(!is.null(S0_gL)) {
    .sev_num1(S0_gL, "S0_gL", 0, strict = TRUE)
    if(is.null(M)) stop("Converting 'S0_gL' to a mole fraction needs the molar mass 'M'!", call. = FALSE)
    rho0 <- .swl_rho(T0_C, .swl_pressure(T0_C, "sat"))
    x0 <- .swl_x_from_w(1000*S0_gL/rho0, M)
  }
  if(!is.null(S0_gkg)) {
    .sev_num1(S0_gkg, "S0_gkg", 0, strict = TRUE)
    if(is.null(M)) stop("Converting 'S0_gkg' to a mole fraction needs the molar mass 'M'!", call. = FALSE)
    x0 <- .swl_x_from_w(S0_gkg, M)
  }
  .sev_num1(x0, "x0", 0, strict = TRUE)
  if(x0 >= 1) stop("Argument 'x0' must be a mole fraction below 1!", call. = FALSE)
  mdl <- .swl_model(model)
  C <- if(is.null(C)) (if(solute_state == "liquid") 0 else mdl$C) else .sev_num1(C, "C")
  if(!is.null(loading)) .sev_num1(loading, "loading", 0)
  T_max_K <- if(solute_state == "liquid") .swl_T_max_liquid_K else mdl$T_max_K

  T_K <- T_C + 273.15; T0_K <- T0_C + 273.15
  lnx <- (T0_K/T_K)*log(x0) + C*mdl$g(T_K, T0_K)
  x <- exp(lnx)
  bad_x <- !is.finite(x) | x >= 1
  x[bad_x] <- NA_real_
  P <- .swl_pressure(T_C, P_bar)
  rho <- .swl_rho(T_C, P)
  w <- if(is.null(M)) rep(NA_real_, length(x)) else .swl_w_from_x(x, M)
  gL <- w*rho/1000
  sf <- if(is.null(loading)) rep(NA_real_, length(x)) else loading/w

  flag <- vapply(seq_along(T_C), function(i) {
    f <- character(0)
    if(T_K[i] < T0_K - 1e-9) f <- c(f, "below the reference temperature T0")
    if(T_K[i] > T_max_K + 1e-9) f <- c(f, "extrapolated beyond the correlation's temperature basis")
    if(bad_x[i]) f <- c(f, "predicted mole fraction >= 1: correlation not valid (solute probably miscible)")
    else if(x[i] > 0.1) f <- c(f, "high solubility (x > 0.1): g/L uses the dilute-solution approximation")
    if(!is.finite(rho[i])) f <- c(f, "water is not liquid at this temperature and pressure (no density)")
    if(length(f)) paste(f, collapse = "; ") else "ok"
  }, character(1))

  notes <- .swl_notes(model, solute_class, x0, T0_C, T_K, solute_state, C)
  if(isTRUE(warn) && length(notes)) warning(paste(notes, collapse = " "), call. = FALSE)
  out <- data.frame(T_C = T_C, T_K = T_K, P_bar = P, rho_kgm3 = rho, x = x, enhancement = x/x0, g_per_kg = w,
                    g_per_L = gL, SF_min = sf, flag = flag, stringsAsFactors = FALSE)
  attr(out, "settings") <- list(model = model, C = C, x0 = x0, T0_C = T0_C, M = M, loading = loading,
                                solute_class = solute_class, solute_state = solute_state)
  attr(out, "applicability") <- notes
  out
}

#' @title Fit the subcritical-water solubility correlation to measured points
#'
#' @description Fits the constant \eqn{C} of the Miller et al. (1998) or Srinivas et al. (2010) correlation (see
#' \code{\link{swe_water_solubility}}), and optionally the ambient solubility \eqn{x_0}, to solubilities measured at
#' several temperatures. Because both correlations are linear in \eqn{\ln x_0} and \eqn{C}, the fit is an exact linear
#' least-squares regression on \eqn{\ln x}.
#'
#' @param T_C A \code{numeric} vector of temperatures of the measurements, degC.
#' @param x Measured solubilities as mole fractions. Give exactly one of \code{x}, \code{S_gL} and \code{S_gkg}.
#' @param S_gL Measured solubilities in g/L (per litre of water at each temperature; requires \code{M}).
#' @param M Molar mass of the solute, g/mol (needed with \code{S_gL}, \code{S_gkg}, \code{S0_gL} or \code{S0_gkg}).
#' @param x0,S0_gL The ambient solubility at \code{T0_C} (mole fraction or g/L) when it is known and held fixed.
#' @param T0_C Reference temperature, degC. Defaults to 25.
#' @param model \code{"miller"} (default) or \code{"srinivas"}.
#' @param fit_x0 \code{logical}: fit \eqn{\ln x_0} together with \eqn{C}. Defaults to \code{TRUE} when no ambient solubility
#' (\code{x0}, \code{S0_gL} or \code{S0_gkg}) is given.
#' @param P_bar Pressure for the water densities used to convert g/L (\code{"sat"}, one value, or one per point).
#' @param S_gkg Measured solubilities in g per kg water (requires \code{M}); literature "g/L" values for hot water that
#' refer to the volume of water at ambient temperature belong here (see \strong{Units} in \code{\link{swe_water_solubility}}).
#' @param S0_gkg The ambient solubility at \code{T0_C} in g per kg water, when it is known and held fixed.
#'
#' @details With \eqn{y_i = \ln x_i}, \eqn{a_i = T_0/T_i} and \eqn{g_i = (T_i/T_0 - 1)^3} (Miller) or \eqn{1 - T_0/T_i}
#' (Srinivas): with \eqn{x_0} fixed, \eqn{C = \sum g_i(y_i - a_i\ln x_0)/\sum g_i^2}; otherwise \eqn{y = a\ln x_0 + Cg} is
#' solved by least squares without intercept. Points at \eqn{T_0} carry no information on \eqn{C} when \eqn{x_0} is fixed.
#' The fit applies to liquid solutes as well (\eqn{C} then usually comes out negative; see \strong{Liquid solutes} in
#' \code{\link{swe_water_solubility}}).
#'
#' The examples use measured data: protocatechuic and gallic acid from Srinivas et al. (2010) and anthracene from Karasek et
#' al. (2006), both from the open NIST ThermoML records of the papers (the Srinivas values are the deposited mass
#' concentrations, read per kg water), with the ambient anthracene solubility of Miller et al. (1998) as tabulated by Yabalak
#' et al. (2023, Table 1). These data, further crystalline aromatics of Karasek et al. (2006, 2009) and the liquid
#' alkylbenzenes of Mathis et al. (2004) are bundled, with their sources, in
#' \code{system.file("extdata", "examples", "swe_water_solubility_measured.csv", package = "supeRcrit")} (column
#' \code{value} in the unit of column \code{unit}: mole fraction \code{"x"} or \code{"g/kg water"}).
#'
#' @return A \code{list} with \code{C}, \code{x0}, \code{lnx0}, \code{se} (standard errors of \code{C} and \code{lnx0};
#' \code{NA} when not estimable), \code{n}, \code{rmse_ln} (root-mean-square error of \eqn{\ln x}), \code{max_fold} (largest
#' ratio between fitted and measured solubility, either way), \code{fitted} (a \code{data.frame} with \code{T_C}, \code{x_obs},
#' \code{x_fit}, \code{ratio}), \code{model}, \code{T0_C} and \code{fit_x0}.
#' @export
#'
#' @references
#' Miller, D.J., Hawthorne, S.B., Gizir, A.M., Clifford, A.A. (1998), 'Solubility of polycyclic aromatic hydrocarbons in subcritical water from 298 K to 498 K', \emph{J. Chem. Eng. Data} \strong{43}(6), pp. 1043-1047, DOI: \url{https://doi.org/10.1021/je980094g}.
#'
#' Srinivas, K., King, J.W., Howard, L.R., Monrad, J.K. (2010), 'Solubility of gallic acid, catechin, and protocatechuic acid in subcritical water from (298.75 to 415.85) K', \emph{J. Chem. Eng. Data} \strong{55}(9), pp. 3101-3108, DOI: \url{https://doi.org/10.1021/je901097n}.
#'
#' Karasek, P., Planeta, J., Roth, M. (2006), 'Solubility of solid polycyclic aromatic hydrocarbons in pressurized hot water at temperatures from 313 K to the melting point', \emph{J. Chem. Eng. Data} \strong{51}(2), pp. 616-622, DOI: \url{https://doi.org/10.1021/je050427r}.
#'
#' Yabalak, E., Akay, S., Kayan, B., Gizir, A.M., Yang, Y. (2023), 'Solubility and decomposition of organic compounds in subcritical water', \emph{Molecules} \strong{28}(3), 1000, DOI: \url{https://doi.org/10.3390/molecules28031000}.
#'
#' @examples
#' #Protocatechuic acid, Srinivas et al. (2010): 29.4 g/kg water at 25.6 degC, then (g/kg water):
#' TT <- c(41.5, 61.8, 82.1, 102.2, 122.5, 142.7)
#' S <- c(44.3, 95.3, 175, 305, 773, 1180)
#' fit <- swe_fit_water_solubility(TT, S_gkg = S, M = 154.12, S0_gkg = 29.4, T0_C = 25.6, model = "srinivas")
#' c(C = fit$C, se = fit$se[["C"]], max_fold = fit$max_fold) #C = 6.5: the published C = 11 over-predicts up to 3-fold
#' #Gallic acid on the same temperatures (13 g/kg water at 25.6 degC): C = 11.1, close to the published 11
#' swe_fit_water_solubility(TT, S_gkg = c(25, 83.7, 211, 532, 1000, 2870), M = 170.12, S0_gkg = 13, T0_C = 25.6,
#'                          model = "srinivas")$C
#' #Anthracene (crystalline), Karasek et al. (2006), mole fractions at 3.9-7.7 MPa; x0 = 8.1e-9 at 25 degC
#' TA <- c(40.05, 60.05, 80.05, 100.05, 120.05, 140.05, 160.05, 180.05, 200.05, 210.05)
#' xA <- c(1.19e-8, 4.22e-8, 1.37e-7, 4.57e-7, 1.54e-6, 5.37e-6, 1.59e-5, 4.84e-5, 1.30e-4, 2.20e-4)
#' fA <- swe_fit_water_solubility(TA, x = xA, x0 = 8.1e-9)
#' c(C = fA$C, max_fold = fA$max_fold) #C = 14.4 (published 15)
#' swe_water_solubility(c(120, 180), x0 = 8.1e-9, C = fA$C, warn = FALSE)
#'
#' @seealso \code{\link{swe_water_solubility}}
swe_fit_water_solubility <- function(T_C, x = NULL, S_gL = NULL, M = NULL, x0 = NULL, S0_gL = NULL, T0_C = 25,
                                     model = c("miller", "srinivas"), fit_x0 = NULL, P_bar = "sat", S_gkg = NULL,
                                     S0_gkg = NULL) {
  model <- match.arg(model)
  if((!is.null(x)) + (!is.null(S_gL)) + (!is.null(S_gkg)) != 1)
    stop("Give the measured solubilities either as mole fractions ('x'), in g/L ('S_gL') or in g per kg water ('S_gkg')!", call. = FALSE)
  y_in <- if(!is.null(x)) x else if(!is.null(S_gL)) S_gL else S_gkg
  if(!is.numeric(T_C) || !is.numeric(y_in) || length(T_C) != length(y_in)) stop("Arguments 'T_C' and the solubilities must be numeric vectors of equal length!", call. = FALSE)
  .sev_num1(T0_C, "T0_C")
  if(!is.null(M)) .sev_num1(M, "M", 0, strict = TRUE)
  if((!is.null(S_gL) || !is.null(S0_gL) || !is.null(S_gkg) || !is.null(S0_gkg)) && is.null(M))
    stop("Solubilities in g/L or g/kg need the molar mass 'M'!", call. = FALSE)
  if((!is.null(x0)) + (!is.null(S0_gL)) + (!is.null(S0_gkg)) > 1)
    stop("Give the ambient solubility either as 'x0', as 'S0_gL' or as 'S0_gkg', not several!", call. = FALSE)
  has_x0 <- !is.null(x0) || !is.null(S0_gL) || !is.null(S0_gkg)
  if(is.null(fit_x0)) fit_x0 <- !has_x0
  if(!fit_x0 && !has_x0) stop("With 'fit_x0 = FALSE' the ambient solubility ('x0', 'S0_gL' or 'S0_gkg') must be given!", call. = FALSE)
  if(!is.null(S0_gL)) {
    .sev_num1(S0_gL, "S0_gL", 0, strict = TRUE)
    x0 <- .swl_x_from_w(1000*S0_gL/.swl_rho(T0_C, .swl_pressure(T0_C, "sat")), M)
  }
  if(!is.null(S0_gkg)) {
    .sev_num1(S0_gkg, "S0_gkg", 0, strict = TRUE)
    x0 <- .swl_x_from_w(S0_gkg, M)
  }
  if(!is.null(x0)) { .sev_num1(x0, "x0", 0, strict = TRUE); if(x0 >= 1) stop("Argument 'x0' must be a mole fraction below 1!", call. = FALSE) }

  P <- .swl_pressure(T_C, P_bar)
  xo <- if(!is.null(x)) x else if(!is.null(S_gkg)) .swl_x_from_w(S_gkg, M) else {
    rho <- .swl_rho(T_C, P)
    .swl_x_from_w(1000*S_gL/rho, M)
  }
  ok <- is.finite(T_C) & is.finite(xo) & xo > 0 & xo < 1
  if(any(!ok)) warning(paste0(sum(!ok), " point(s) with a missing/invalid temperature or solubility (or no liquid-water density) dropped."), call. = FALSE)
  T_C <- T_C[ok]; xo <- xo[ok]
  mdl <- .swl_model(model)
  T_K <- T_C + 273.15; T0_K <- T0_C + 273.15
  y <- log(xo); a <- T0_K/T_K; g <- mdl$g(T_K, T0_K)

  se <- c(C = NA_real_, lnx0 = NA_real_)
  if(fit_x0) {
    if(length(y) < 2 || length(unique(T_K)) < 2) stop("Fitting both C and x0 needs at least two distinct temperatures!", call. = FALSE)
    X <- cbind(a = a, g = g)
    if(qr(X)$rank < 2) stop("C and x0 cannot both be estimated from these temperatures!", call. = FALSE)
    fit <- stats::lm.fit(X, y)
    lnx0 <- fit$coefficients[["a"]]; C <- fit$coefficients[["g"]]
    df <- length(y) - 2
    if(df > 0) {
      s2 <- sum(fit$residuals^2)/df
      v <- s2*diag(chol2inv(qr.R(fit$qr)))
      se[c("lnx0", "C")] <- sqrt(v[match(c("a", "g"), colnames(X)[fit$qr$pivot])])
    }
  } else {
    lnx0 <- log(x0)
    if(sum(g^2) < 1e-14) stop("At least one measurement at a temperature other than T0 is needed to fit C!", call. = FALSE)
    C <- sum(g*(y - a*lnx0))/sum(g^2)
    df <- length(y) - 1
    if(df > 0) se[["C"]] <- sqrt(sum((y - a*lnx0 - C*g)^2)/df/sum(g^2))
  }
  y_fit <- a*lnx0 + C*g
  ratio <- exp(y_fit - y)
  list(C = C, x0 = exp(lnx0), lnx0 = lnx0, se = se, n = length(y), rmse_ln = sqrt(mean((y_fit - y)^2)),
       max_fold = max(pmax(ratio, 1/ratio)),
       fitted = data.frame(T_C = T_C, x_obs = xo, x_fit = exp(y_fit), ratio = ratio),
       model = model, T0_C = T0_C, fit_x0 = fit_x0)
}
