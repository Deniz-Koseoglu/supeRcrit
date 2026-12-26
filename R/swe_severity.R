#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Severity of hydrothermal (subcritical water) treatments: the Overend-Chornet
#reaction ordinate R0 (isothermal, with heat-up/cool-down ramps, or integrated
#over a logged temperature profile), the combined severity (log R0 - pH),
#simple heat-up/cool-down profiles and iso-severity lines on the T-t plane
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Argument checks
.sev_num1 <- function(x, nm, min = -Inf, strict = FALSE) {
  if(!is.numeric(x) || length(x) != 1 || !is.finite(x) || (if(strict) x <= min else x < min))
    stop(paste0("Argument '", nm, "' must be a single finite number", if(is.finite(min)) paste0(if(strict) " > " else " >= ", min) else "", "!"), call. = FALSE)
  x
}

#Integrand of the reaction ordinate: exp((T - Tref)/omega)
.sev_rate <- function(T_C, T_ref, omega) exp((T_C - T_ref)/omega)

#Exact integral of exp((T - Tref)/omega) over a segment of duration dt in which T changes LINEARLY from T1 to T2:
#dt * e1 * (exp(u) - 1)/u with u = (T2 - T1)/omega (-> dt * e1 as u -> 0)
.sev_seg_linear <- function(dt, T1, T2, T_ref, omega) {
  u <- (T2 - T1)/omega
  fu <- ifelse(abs(u) < 1e-12, 1, expm1(u)/ifelse(u == 0, 1, u))
  dt*.sev_rate(T1, T_ref, omega)*fu
}

#Time constant of a first-order (lumped) approach from T_from to T_to that comes within `tol` of T_to after `dt`
.sev_tau <- function(dt, T_from, T_to, tol) {
  d <- abs(T_to - T_from)
  if(dt <= 0 || d <= tol) return(NA_real_)
  dt/log(d/tol)
}

#Temperature during a ramp of duration dt from T_from towards T_to (s = time since the ramp started).
#linear: straight line; first_order: T_to - (T_to - T_from) exp(-s/tau), reaching within `tol` of T_to at s = dt.
.sev_ramp_T <- function(s, dt, T_from, T_to, ramp, tol) {
  if(dt <= 0) return(rep(T_to, length(s)))
  tau <- if(ramp == "first_order") .sev_tau(dt, T_from, T_to, tol) else NA_real_
  if(is.na(tau)) T_from + (T_to - T_from)*s/dt else T_to - (T_to - T_from)*exp(-s/tau)
}

#Reaction ordinate of one ramp (min)
.sev_ramp_R0 <- function(dt, T_from, T_to, ramp, tol, T_ref, omega) {
  if(dt <= 0) return(0)
  tau <- if(ramp == "first_order") .sev_tau(dt, T_from, T_to, tol) else NA_real_
  if(is.na(tau)) return(.sev_seg_linear(dt, T_from, T_to, T_ref, omega))
  stats::integrate(function(s) .sev_rate(T_to - (T_to - T_from)*exp(-s/tau), T_ref, omega), 0, dt,
                   rel.tol = 1e-10, subdivisions = 500L)$value
}

#Heat-up and cool-down contributions for set-point temperatures T_set (vectorised over T_set)
.sev_ramps <- function(T_set, T_ref, omega, t_heat, t_cool, T_start, T_end, ramp, tol) {
  heat <- vapply(T_set, function(Ts) if(is.finite(Ts)) .sev_ramp_R0(t_heat, T_start, Ts, ramp, tol, T_ref, omega) else NA_real_, numeric(1))
  cool <- vapply(T_set, function(Ts) if(is.finite(Ts)) .sev_ramp_R0(t_cool, Ts, T_end, ramp, tol, T_ref, omega) else NA_real_, numeric(1))
  list(heat = heat, cool = cool)
}

#Common checks of the severity and ramp settings
.sev_chk_settings <- function(T_ref, omega, t_heat, t_cool, T_start, T_end, tol) {
  .sev_num1(T_ref, "T_ref"); .sev_num1(omega, "omega", 0, strict = TRUE)
  .sev_num1(t_heat, "t_heat", 0); .sev_num1(t_cool, "t_cool", 0)
  .sev_num1(T_start, "T_start"); .sev_num1(T_end, "T_end"); .sev_num1(tol, "tol", 0, strict = TRUE)
  invisible(TRUE)
}

#' @title Severity factor (log R0) and combined severity of a hydrothermal treatment
#'
#' @description Computes the Overend-Chornet severity factor (reaction ordinate) \eqn{R_0} and \eqn{\log_{10} R_0} of
#' subcritical water (liquid hot water) treatments held at temperature \code{T_C} for time \code{t}, optionally including
#' linear or first-order heat-up and cool-down ramps, and the combined severity \eqn{CS = \log R_0 - pH} when the pH is given.
#' The result also gives the "equivalent isothermal time" at the set-point, i.e. the hold time that alone would produce the
#' same severity as hold + ramps.
#'
#' @param T_C A \code{numeric} vector of set-point (hold) temperatures, degC.
#' @param t A \code{numeric} vector of hold times at \code{T_C}, min (recycled against \code{T_C}).
#' @param pH Optional pH for the combined severity (a single value or one per row): conventionally the pH of the liquor
#' (hydrolysate) measured at room temperature after the treatment. \code{NULL} (default) omits \code{CS}.
#' @param T_ref Reference temperature, degC. Defaults to 100.
#' @param omega Empirical temperature parameter \eqn{\omega} (degC or K). Defaults to 14.75 (see \strong{Details}).
#' @param t_heat,t_cool Durations of the heat-up (from \code{T_start} to \code{T_C}) and cool-down (from \code{T_C} to
#' \code{T_end}) ramps, min. Both default to 0 (isothermal treatment).
#' @param T_start,T_end Temperature at the start of heat-up and at the end of cool-down, degC. \code{T_start} defaults to 25;
#' \code{T_end} defaults to \code{T_start}.
#' @param ramp Shape of the ramps: \code{"linear"} (default) or \code{"first_order"} (lumped first-order lag; see \strong{Details}).
#' @param tol For \code{ramp = "first_order"}: the ramp ends when the temperature is within \code{tol} degC of its target.
#' Defaults to 1.
#'
#' @details
#' \strong{Severity factor.} Overend and Chornet (1987) combined time and temperature into the reaction ordinate
#' \deqn{R_0 = \int_0^t \exp\left(\frac{T(t) - T_{ref}}{\omega}\right)dt}
#' with \eqn{t} in min, \eqn{T} in degC, \eqn{T_{ref}} = 100 degC and \eqn{\omega} = 14.75; it is normally reported as
#' \eqn{\log_{10} R_0}. For an isothermal hold the integral is \eqn{R_0 = t\exp[(T - 100)/14.75]}. \eqn{\omega} is an
#' empirical constant tied to an assumed activation energy (the sources call 14.75 "a typical activation energy for
#' glycosidic bond cleavage ... assuming conversion is first order", Alonso-Riano et al. 2023): linearising the Arrhenius
#' term about \eqn{T_{ref}} gives \eqn{\omega \approx R T_{ref}^2/E_a} (\eqn{T_{ref}} in K), so 14.75 corresponds to
#' \eqn{E_a} of about 78 kJ/mol (derived here from that linearisation; the sources give only \eqn{\omega}). It was
#' calibrated for lignocellulose hydrolysis; for other reactions (e.g. degradation of phenolics) a different \eqn{\omega}
#' may describe the data better, hence it is an argument.
#'
#' \strong{Ramps.} \eqn{R_0} is additive over time, so the ramps are added to the hold:
#' \eqn{R_0 = R_{0,heat} + t\exp[(T - T_{ref})/\omega] + R_{0,cool}}. A \emph{linear} ramp from \eqn{T_1} to \eqn{T_2} over
#' \eqn{\Delta t} is integrated exactly, \eqn{R_0 = \Delta t\, e^{(T_1 - T_{ref})/\omega}(e^{u} - 1)/u} with
#' \eqn{u = (T_2 - T_1)/\omega}. A \emph{first-order} ramp follows \eqn{T(s) = T_2 - (T_2 - T_1)e^{-s/\tau}} (a lumped vessel
#' approaching its target), with \eqn{\tau = \Delta t/\ln(|T_2 - T_1|/tol)} so that it ends within \code{tol} of \eqn{T_2},
#' and is integrated numerically. The equivalent isothermal time at the set-point is
#' \eqn{t_{eq} = R_0/\exp[(T - T_{ref})/\omega]}. Both ramp shapes are modelling choices, not taken from a source: published
#' profiles are usually treated as piecewise linear (e.g. Alonso-Riano et al. 2023 fit a straight line to each stage), and
#' a measured log is best integrated directly with \code{\link{swe_severity_profile}}.
#'
#' \strong{Combined severity.} Chum et al. (1990) added the acidity of the medium: \eqn{CS = \log_{10} R_0 - pH}, where the pH
#' is that measured after the treatment (Kellock et al. 2019; Pedersen & Meyer 2010 discuss its limits).
#'
#' \strong{Worked values.} The isothermal form reproduces the values reported by Alonso-Riano et al. (2023, Sec. 3.2, eq. 4):
#' 174 degC/45 min, 3.83 (laboratory scale) and 171 degC/22 min, 3.43 (pilot scale), and the worked values quoted from Lee
#' et al. (2010) (150 degC/60 min: 3.25; 160 degC/30 min: 3.24; 170 degC/60 min: 3.84; two stages 150 degC/60 min +
#' 170 degC/60 min: 3.94, i.e. the logarithm of the summed \eqn{R_0}). The non-isothermal integral follows Bassani et al.
#' (2021, eq. 15), and \eqn{CS = \log R_0 - pH} with the pH measured after pretreatment follows Kellock et al. (2019, eq. 2).
#'
#' @return A \code{data.frame} with columns \code{T_C}, \code{t}, \code{R0_heat}, \code{R0_hold}, \code{R0_cool}, \code{R0}
#' (min), \code{logR0}, \code{t_equiv} (min) and, when \code{pH} is given, \code{pH} and \code{CS}. \code{logR0} is
#' \code{-Inf} for a zero total time.
#' @export
#'
#' @references
#' Overend, R.P., Chornet, E. (1987), 'Fractionation of lignocellulosics by steam-aqueous pretreatments', \emph{Phil. Trans. R. Soc. Lond. A} \strong{321}(1561), pp. 523-536, DOI: \url{https://doi.org/10.1098/rsta.1987.0029}.
#'
#' Chum, H.L., Johnson, D.K., Black, S.K., Overend, R.P. (1990), 'Pretreatment-catalyst effects and the combined severity parameter', \emph{Appl. Biochem. Biotechnol.} \strong{24-25}, pp. 1-14, DOI: \url{https://doi.org/10.1007/BF02920229}.
#'
#' Pedersen, M., Meyer, A.S. (2010), 'Lignocellulose pretreatment severity - relating pH to biomatrix opening', \emph{New Biotechnol.} \strong{27}(6), pp. 739-750, DOI: \url{https://doi.org/10.1016/j.nbt.2010.05.003}.
#'
#' Ruiz, H.A., Galbe, M., Garrote, G., Ramirez-Gutierrez, D.M., Ximenes, E., Sun, S.-N., Lachos-Perez, D., Rodriguez-Jasso, R.M., Sun, R.-C., Yang, B., Ladisch, M.R. (2021), 'Severity factor kinetic model as a strategic parameter of hydrothermal processing (steam explosion and liquid hot water) for biomass fractionation under biorefinery concept', \emph{Bioresour. Technol.} \strong{342}, 125961, DOI: \url{https://doi.org/10.1016/j.biortech.2021.125961}.
#'
#' Lee, J.M., Jameel, H., Venditti, R.A. (2010), 'One and two stage autohydrolysis pretreatments for enzyme hydrolysis of coastal Bermuda grass to produce fermentable sugars', \emph{BioResources} \strong{5}(3), pp. 1496-1508, DOI: \url{https://doi.org/10.15376/biores.5.3.1496-1508}.
#'
#' Bassani, A., Fiorentini, C., Duserm Garrido, G., Carullo, D., Spigno, G. (2021), 'Kinetic model of wheat straw autohydrolysis considering heating and cooling phases', \emph{Chem. Eng. Trans.} \strong{87}, pp. 199-204, DOI: \url{https://doi.org/10.3303/CET2187034}.
#'
#' Kellock, M., Maaheimo, H., Marjamaa, K., Rahikainen, J., Zhang, H., Holopainen-Mantila, U., Ralph, J., Tamminen, T., Felby, C., Kruus, K. (2019), 'Effect of hydrothermal pretreatment severity on lignin inhibition in enzymatic hydrolysis', \emph{Bioresour. Technol.} \strong{280}, pp. 303-312, DOI: \url{https://doi.org/10.1016/j.biortech.2019.02.051}.
#'
#' Alonso-Riano, P., Ramos, C., Trigueros, E., Beltran, S., Sanz, M.T. (2023), 'Study of subcritical water scale-up from laboratory to pilot system for brewer's spent grain valorization', \emph{Ind. Crops Prod.} \strong{191}, 115927, DOI: \url{https://doi.org/10.1016/j.indcrop.2022.115927}.
#'
#' @examples
#' #Subcritical water treatment of brewer's spent grain, Alonso-Riano et al. (2023), Sec. 3.2, eq. 4 (isothermal stage):
#' #174 degC / 45 min (laboratory) and 171 degC / 22 min (pilot) -> reported log R0 3.83 and 3.43
#' swe_severity(T_C = c(174, 171), t = c(45, 22))$logR0
#' #The laboratory run with its stated heat-up from 100 degC (9.04 min) and cool-down to 100 degC (61.87 min), linear:
#' #log R0 = 3.95 (shares of R0: heat-up 0.03, hold 0.76, cool-down 0.21)
#' swe_severity(174, 45, t_heat = 9.04, t_cool = 61.87, T_start = 100, T_end = 100)
#' #Worked values quoted from Lee et al. (2010): 3.25, 3.24, 3.84
#' swe_severity(T_C = c(150, 160, 170), t = c(60, 30, 60))
#' #Combined severity with an assumed liquor pH of 4.2 (illustration only)
#' swe_severity(160, 30, pH = 4.2, t_heat = 20, t_cool = 10)
#'
#' @seealso \code{\link{swe_severity_profile}}, \code{\link{swe_temperature_profile}}, \code{\link{swe_isoseverity}},
#' \code{\link{swe_window}}
swe_severity <- function(T_C, t, pH = NULL, T_ref = 100, omega = 14.75, t_heat = 0, t_cool = 0, T_start = 25,
                         T_end = T_start, ramp = c("linear", "first_order"), tol = 1) {
  ramp <- match.arg(ramp)
  if(!is.numeric(T_C) || !length(T_C) || any(!is.finite(T_C))) stop("Argument 'T_C' must be a non-empty vector of finite temperatures (degC)!", call. = FALSE)
  if(!is.numeric(t) || !length(t) || any(!is.finite(t)) || any(t < 0)) stop("Argument 't' must be a non-empty vector of non-negative times (min)!", call. = FALSE)
  .sev_chk_settings(T_ref, omega, t_heat, t_cool, T_start, T_end, tol)
  nn <- max(length(T_C), length(t))
  T_C <- rep_len(T_C, nn); t <- rep_len(t, nn)
  if(!is.null(pH)) {
    if(!is.numeric(pH) || !(length(pH) %in% c(1, nn))) stop("Argument 'pH' must be numeric, of length 1 or one value per temperature!", call. = FALSE)
    pH <- rep_len(pH, nn)
  }
  rr <- .sev_ramps(T_C, T_ref, omega, t_heat, t_cool, T_start, T_end, ramp, tol)
  e <- .sev_rate(T_C, T_ref, omega)
  hold <- t*e
  R0 <- rr$heat + hold + rr$cool
  out <- data.frame(T_C = T_C, t = t, R0_heat = rr$heat, R0_hold = hold, R0_cool = rr$cool, R0 = R0,
                    logR0 = log10(R0), t_equiv = R0/e)
  if(!is.null(pH)) { out[["pH"]] <- pH; out[["CS"]] <- out[["logR0"]] - pH }
  out
}

#' @title Severity factor integrated over a measured (logged) temperature profile
#'
#' @description Integrates the Overend-Chornet reaction ordinate \eqn{R_0 = \int \exp[(T(t) - T_{ref})/\omega]dt} over a
#' temperature-time record (e.g. a reactor log covering heat-up, hold and cool-down) and returns \eqn{\log_{10} R_0}, the
#' combined severity when the pH is given, the cumulative severity along the profile and the equivalent isothermal time at a
#' chosen hold temperature.
#'
#' @param t A \code{numeric} vector of times (non-decreasing), or a \code{data.frame}/\code{matrix} whose first two columns are
#' time and temperature.
#' @param T_C A \code{numeric} vector of temperatures (degC), same length as \code{t}; ignored when \code{t} is a data frame.
#' @param pH Optional pH (after the treatment) for the combined severity \eqn{CS = \log_{10} R_0 - pH}.
#' @param T_ref,omega Reference temperature (degC, default 100) and \eqn{\omega} (default 14.75); see \code{\link{swe_severity}}.
#' @param method Integration between the logged points: \code{"linear"} (default; exact integral for a temperature that varies
#' linearly between consecutive points) or \code{"trapezoid"} (trapezoidal rule on the integrand).
#' @param time_unit Unit of \code{t}: \code{"min"} (default), \code{"s"} or \code{"h"}. Results are always in min.
#' @param T_hold Temperature (degC) at which the equivalent isothermal time is expressed. Defaults to the highest temperature
#' of the profile (the set-point).
#'
#' @details Rows with a missing time or temperature are dropped (with a warning). Times must not decrease; equal consecutive
#' times are allowed (a step change in temperature, contributing nothing). With \code{method = "linear"} each segment
#' contributes \eqn{\Delta t\, e^{(T_1 - T_{ref})/\omega}(e^{u} - 1)/u}, \eqn{u = (T_2 - T_1)/\omega}, which is exact for
#' piecewise-linear profiles (the trapezoidal rule slightly overestimates such segments because the integrand is convex). See
#' \code{\link{swe_severity}} for the definitions and references.
#'
#' \strong{Example.} Alonso-Riano et al. (2023, Sec. 3.2, eqs. 4-5) treated brewer's spent grain in a laboratory batch
#' reactor: 9.04 min from 100 degC to the working temperature, 45 min at 174 degC (mean) and 61.87 min back to 100 degC.
#' As linear segments (built from these stated durations; the measured curve, their Fig. 3, was not digitised) the profile
#' gives \eqn{\log R_0} = 3.95 (\eqn{R_0} = 8912 min, equivalent to 59.0 min at 174 degC), against 3.83 for the hold
#' alone, as reported. The paper's own three-stage value of 7.47 cannot be reproduced: even 177 degC (174 + 3) held for the
#' whole 115.91 min gives only 4.33.
#'
#' @return A \code{list} with \code{R0} (min), \code{logR0}, \code{CS} (\code{NA} without \code{pH}), \code{pH},
#' \code{t_equiv} (equivalent isothermal time at \code{T_hold}, min), \code{T_hold}, \code{duration} (min), \code{profile}
#' (a \code{data.frame} with \code{t} (min), \code{T_C}, cumulative \code{R0_cum} and \code{logR0_cum}) and \code{settings}.
#' @export
#'
#' @references
#' Overend, R.P., Chornet, E. (1987), 'Fractionation of lignocellulosics by steam-aqueous pretreatments', \emph{Phil. Trans. R. Soc. Lond. A} \strong{321}(1561), pp. 523-536, DOI: \url{https://doi.org/10.1098/rsta.1987.0029}.
#'
#' Bassani, A., Fiorentini, C., Duserm Garrido, G., Carullo, D., Spigno, G. (2021), 'Kinetic model of wheat straw autohydrolysis considering heating and cooling phases', \emph{Chem. Eng. Trans.} \strong{87}, pp. 199-204, DOI: \url{https://doi.org/10.3303/CET2187034}.
#'
#' Alonso-Riano, P., Ramos, C., Trigueros, E., Beltran, S., Sanz, M.T. (2023), 'Study of subcritical water scale-up from laboratory to pilot system for brewer's spent grain valorization', \emph{Ind. Crops Prod.} \strong{191}, 115927, DOI: \url{https://doi.org/10.1016/j.indcrop.2022.115927}.
#'
#' @examples
#' #Laboratory-scale run of Alonso-Riano et al. (2023), Sec. 3.2: 100 -> 174 degC in 9.04 min, 45 min hold,
#' #174 -> 100 degC in 61.87 min (linear segments built from the stated durations)
#' prof <- data.frame(time = c(0, 9.04, 54.04, 115.91), T = c(100, 174, 174, 100))
#' sev <- swe_severity_profile(prof)
#' c(logR0 = sev$logR0, R0 = sev$R0, t_equiv = sev$t_equiv)   #3.95, 8912 min, 59.0 min at 174 degC
#' #The hold alone (as reported in the paper): 3.83
#' swe_severity(174, 45)$logR0
#'
#' @seealso \code{\link{swe_severity}}, \code{\link{swe_temperature_profile}}
swe_severity_profile <- function(t, T_C = NULL, pH = NULL, T_ref = 100, omega = 14.75, method = c("linear", "trapezoid"),
                                 time_unit = c("min", "s", "h"), T_hold = NULL) {
  method <- match.arg(method)
  time_unit <- match.arg(time_unit)
  if(is.data.frame(t) || is.matrix(t)) {
    if(ncol(t) < 2) stop("A profile data frame needs a time and a temperature column!", call. = FALSE)
    T_C <- suppressWarnings(as.numeric(as.data.frame(t)[[2]])); t <- suppressWarnings(as.numeric(as.data.frame(t)[[1]]))
  }
  if(!is.numeric(t) || !is.numeric(T_C) || length(t) != length(T_C)) stop("Arguments 't' and 'T_C' must be numeric vectors of equal length!", call. = FALSE)
  .sev_num1(T_ref, "T_ref"); .sev_num1(omega, "omega", 0, strict = TRUE)
  ok <- is.finite(t) & is.finite(T_C)
  if(any(!ok)) warning(paste0(sum(!ok), " row(s) with a missing time or temperature dropped."), call. = FALSE)
  t <- t[ok]; T_C <- T_C[ok]
  if(length(t) < 2) stop("At least two (time, temperature) points are needed!", call. = FALSE)
  if(any(diff(t) < 0)) stop("Times must be in non-decreasing order!", call. = FALSE)
  t <- t*switch(time_unit, min = 1, s = 1/60, h = 60)
  if(!is.null(pH) && (!is.numeric(pH) || length(pH) != 1)) stop("Argument 'pH' must be a single number!", call. = FALSE)
  if(is.null(T_hold)) T_hold <- max(T_C) else .sev_num1(T_hold, "T_hold")

  dt <- diff(t); T1 <- T_C[-length(T_C)]; T2 <- T_C[-1]
  seg <- if(method == "linear") .sev_seg_linear(dt, T1, T2, T_ref, omega) else
    dt*(.sev_rate(T1, T_ref, omega) + .sev_rate(T2, T_ref, omega))/2
  R0_cum <- c(0, cumsum(seg))
  R0 <- R0_cum[length(R0_cum)]
  logR0 <- log10(R0)
  list(R0 = R0, logR0 = logR0, CS = if(is.null(pH) || !is.finite(pH)) NA_real_ else logR0 - pH, pH = if(is.null(pH)) NA_real_ else pH,
       t_equiv = R0/.sev_rate(T_hold, T_ref, omega), T_hold = T_hold, duration = t[length(t)] - t[1],
       profile = data.frame(t = t, T_C = T_C, R0_cum = R0_cum, logR0_cum = log10(R0_cum)),
       settings = list(T_ref = T_ref, omega = omega, method = method, time_unit = time_unit))
}

#' @title Simple heat-up / hold / cool-down temperature profile of a batch treatment
#'
#' @description Builds a temperature-time profile for a batch subcritical water treatment when no logged profile is
#' available: a heat-up ramp from \code{T_start} to the set-point \code{T_set}, a hold of \code{t_hold} minutes and a
#' cool-down ramp to \code{T_end}, each ramp either linear or a lumped first-order approach. The profile can be passed to
#' \code{\link{swe_severity_profile}} (which then reproduces \code{\link{swe_severity}} with the same ramps) or plotted.
#'
#' @param T_set Set-point (hold) temperature, degC.
#' @param t_hold Hold time at \code{T_set}, min (counted from the end of heat-up).
#' @param T_start,T_end Temperature at the start of heat-up and at the end of cool-down, degC (\code{T_end} defaults to \code{T_start}).
#' @param t_heat,t_cool Heat-up and cool-down durations, min (default 0).
#' @param ramp \code{"linear"} (default) or \code{"first_order"}; see \code{\link{swe_severity}}.
#' @param tol For first-order ramps: distance (degC) from the target at which the ramp ends. Defaults to 1.
#' @param n Number of points per ramp. Defaults to 50.
#'
#' @details A first-order ramp \eqn{T(s) = T_2 - (T_2 - T_1)e^{-s/\tau}} with \eqn{\tau = \Delta t/\ln(|T_2 - T_1|/tol)} ends
#' \code{tol} short of its target, so the profile contains a step of \code{tol} degC at the start of the hold (two rows at the
#' same time); it contributes nothing to the severity.
#'
#' @return A \code{data.frame} with columns \code{t} (min), \code{T_C} and \code{phase} (\code{"heat-up"}, \code{"hold"},
#' \code{"cool-down"}).
#' @export
#'
#' @examples
#' prof <- swe_temperature_profile(T_set = 160, t_hold = 30, t_heat = 20, t_cool = 10)
#' swe_severity_profile(prof)$logR0
#' swe_severity(160, 30, t_heat = 20, t_cool = 10)$logR0
#'
#' @seealso \code{\link{swe_severity}}, \code{\link{swe_severity_profile}}
swe_temperature_profile <- function(T_set, t_hold, T_start = 25, T_end = T_start, t_heat = 0, t_cool = 0,
                                    ramp = c("linear", "first_order"), tol = 1, n = 50) {
  ramp <- match.arg(ramp)
  .sev_num1(T_set, "T_set"); .sev_num1(t_hold, "t_hold", 0)
  .sev_chk_settings(100, 1, t_heat, t_cool, T_start, T_end, tol)
  n <- max(2L, as.integer(.sev_num1(n, "n", 2)))
  parts <- list()
  if(t_heat > 0) {
    s <- seq(0, t_heat, length.out = n)
    parts$heat <- data.frame(t = s, T_C = .sev_ramp_T(s, t_heat, T_start, T_set, ramp, tol), phase = "heat-up")
  }
  parts$hold <- data.frame(t = t_heat + c(0, t_hold), T_C = T_set, phase = "hold")
  if(t_cool > 0) {
    s <- seq(0, t_cool, length.out = n)
    parts$cool <- data.frame(t = t_heat + t_hold + s, T_C = .sev_ramp_T(s, t_cool, T_set, T_end, ramp, tol), phase = "cool-down")
  }
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}

#' @title Iso-severity lines: hold time needed to reach a given log R0 at each temperature
#'
#' @description For each target severity \eqn{\log_{10} R_0} and temperature, returns the hold time that gives that severity,
#' \eqn{t = [10^{\log R_0} - R_{0,ramps}(T)]/\exp[(T - T_{ref})/\omega]}, optionally accounting for heat-up and cool-down
#' ramps (see \code{\link{swe_severity}}). Plotted on a temperature-time plane, the results are the iso-severity lines along
#' which treatments of equal severity lie.
#'
#' @param logR0 A \code{numeric} vector of target severities (\eqn{\log_{10} R_0}, \eqn{R_0} in min). For a target combined
#' severity \eqn{CS} at a known pH use \code{logR0 = CS + pH}.
#' @param T_C A \code{numeric} vector of temperatures, degC.
#' @param T_ref,omega,t_heat,t_cool,T_start,T_end,ramp,tol As in \code{\link{swe_severity}}.
#'
#' @return A \code{data.frame} with one row per combination of \code{logR0} and \code{T_C} (temperatures vary fastest) and
#' columns \code{logR0}, \code{T_C} and \code{t} (hold time, min; \code{NA} where the ramps alone already exceed the target).
#' @export
#'
#' @examples
#' iso <- swe_isoseverity(c(3, 3.5, 4), T_C = seq(120, 200, by = 20))
#' iso[iso$logR0 == 3.5, ]
#'
#' @seealso \code{\link{swe_severity}}, \code{\link{swe_window}}
swe_isoseverity <- function(logR0, T_C, T_ref = 100, omega = 14.75, t_heat = 0, t_cool = 0, T_start = 25,
                            T_end = T_start, ramp = c("linear", "first_order"), tol = 1) {
  ramp <- match.arg(ramp)
  if(!is.numeric(logR0) || !length(logR0) || any(!is.finite(logR0))) stop("Argument 'logR0' must be a non-empty vector of finite numbers!", call. = FALSE)
  if(!is.numeric(T_C) || !length(T_C) || any(!is.finite(T_C))) stop("Argument 'T_C' must be a non-empty vector of finite temperatures (degC)!", call. = FALSE)
  .sev_chk_settings(T_ref, omega, t_heat, t_cool, T_start, T_end, tol)
  rr <- .sev_ramps(T_C, T_ref, omega, t_heat, t_cool, T_start, T_end, ramp, tol)
  e <- .sev_rate(T_C, T_ref, omega)
  out <- do.call(rbind, lapply(logR0, function(L) {
    tt <- (10^L - rr$heat - rr$cool)/e
    data.frame(logR0 = L, T_C = T_C, t = ifelse(tt >= 0, tt, NA_real_))
  }))
  rownames(out) <- NULL
  out
}
