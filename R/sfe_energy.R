#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Energy & carbon footprint of an SFE cycle with CO2 recycle.
#
# Thermodynamics: CO2 states (density, enthalpy, entropy) come from the Span &
# Wagner (1996) reference Helmholtz EoS (same coefficients and enthalpy datum as
# swdens()). swdens() itself only covers T > Tc and returns no entropy, so the
# liquid branch (condenser outlet / pump suction) and the isentropic pump and
# compressor calculations need the extended solver below (.co2_sw_*), which picks
# the liquid or vapour density branch below Tc with the Span-Wagner saturation
# ancillaries. In the supercritical region it reproduces swdens() exactly.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# ---- Span-Wagner (1996) coefficients (Tables 27 and 31) ----------------------
.co2_sw <- local({
  list(
    Tc = 304.1282, rhoc = 467.6, Pc = 7.3773e6, Ttrip = 216.592,
    R = 8.31451 / 0.0440098,                         # J/(kg K)
    np = c(0.38856823203161, 2.9385475942740, -5.5867188534934, -0.76753199592477,
           0.31729005580416, 0.54803315897767, 0.12279411220335),
    dp = c(1,1,1,1,2,2,3), tp = c(0,0.75,1,2,0.75,2,0.75),
    ne = c(2.1658961543220, 1.5841735109724, -0.23132705405503, 0.058116916431436,
           -0.55369137205382, 0.48946615909422, -0.024275739843501, 0.062494790501678,
           -0.12175860225246, -0.37055685270086, -0.016775879700426, -0.11960736637987,
           -0.045619362388896, 0.035612789270346, -0.0074427727132052, -0.0017395704902432,
           -0.021810121289527, 0.024332166559236, -0.037440133423463, 0.14338715756878,
           -0.13491969083286, -0.023151225053480, 0.012363125492901, 0.0021058321972940,
           -0.00033958519026368, 0.0055993651771592, -0.00030335118055646),
    de = c(1,2,4,5,5,5,6,6,6, 1,1,4,4,4,7,8, 2,3,3, 5,5,6,7,8,10, 4, 8),
    te = c(1.5,1.5,2.5,0,1.5,2,0,1,2, 3,6,3,6,8,6,0, 7,12,16, 22,24,16,24,8,2, 28, 14),
    ce = c(rep(1,9), rep(2,7), rep(3,3), rep(4,6), 5, 6),
    ng = c(-213.65488688320, 26641.569149272, -24027.212204557, -283.41603423999, 212.47284400179),
    dg = c(2,2,2,3,3), tg = c(1,0,1,3,3),
    alp = c(25,25,25,15,20), bet = c(325,300,300,275,275),
    gam = c(1.16,1.19,1.19,1.25,1.22), eps = c(1,1,1,1,1),
    na_n = c(-0.66642276540751, 0.72608632349897, 0.055068668612842),
    na_a = c(3.5,3.5,3.0), na_b = c(0.875,0.925,0.875), na_beta = c(0.3,0.3,0.3),
    na_A = c(0.7,0.7,0.7), na_B = c(0.3,0.3,1.0), na_C = c(10,10,12.5), na_D = c(275,275,275),
    # ideal gas: a1, a2 (+ the enthalpy offset used by swdens so h matches it), a3, a4..a8, theta4..8
    a1 = 8.37304456, a2 = -3.70454304 + 8.82013935801453, a3 = 2.5,
    n0 = c(1.99427042, 0.62105248, 0.41195293, 1.04028922, 0.08327678),
    th0 = c(3.15163, 6.1119, 6.77708, 11.32384, 27.08792),
    # saturation ancillaries (Span-Wagner eqs. 3.13-3.15)
    ps_a = c(-7.0602087, 1.9391218, -1.6463597, -3.2995634), ps_t = c(1, 1.5, 2, 4),
    rl_a = c(1.9245108, -0.62385555, -0.32731127, 0.39245142), rl_t = c(0.34, 0.5, 10/6, 11/6),
    rv_a = c(-1.7074879, -0.82274670, -4.6008549, -10.111178, -29.742252),
    rv_t = c(0.34, 0.5, 1, 7/3, 14/3),
    T0 = 298.15, P0 = 101325
  )
})

# Non-analytic term pieces shared by the derivatives
.co2_sw_na <- function(d, t, i, k) {
  dm1 <- d - 1; d2 <- dm1 * dm1
  psi   <- exp(-k$na_C[i] * d2 - k$na_D[i] * (t - 1)^2)
  theta <- (1 - t) + k$na_A[i] * d2^(1 / (2 * k$na_beta[i]))
  Delta <- theta^2 + k$na_B[i] * d2^k$na_a[i]
  list(dm1 = dm1, d2 = d2, psi = psi, theta = theta, Delta = Delta)
}

.co2_phir <- function(d, t, k = .co2_sw) {
  s <- sum(k$np * d^k$dp * t^k$tp) + sum(k$ne * d^k$de * t^k$te * exp(-d^k$ce)) +
    sum(k$ng * d^k$dg * t^k$tg * exp(-k$alp * (d - k$eps)^2 - k$bet * (t - k$gam)^2))
  for (i in 1:3) {
    g <- .co2_sw_na(d, t, i, k)
    s <- s + k$na_n[i] * g$Delta^k$na_b[i] * d * g$psi
  }
  s
}

.co2_phir_d <- function(d, t, k = .co2_sw) {
  s <- sum(k$np * k$dp * d^(k$dp - 1) * t^k$tp)
  ed <- d^k$ce
  s <- s + sum(k$ne * exp(-ed) * d^(k$de - 1) * t^k$te * (k$de - k$ce * ed))
  gau <- exp(-k$alp * (d - k$eps)^2 - k$bet * (t - k$gam)^2)
  s <- s + sum(k$ng * gau * d^(k$dg - 1) * t^k$tg * (k$dg - 2 * k$alp * d * (d - k$eps)))
  for (i in 1:3) {
    g <- .co2_sw_na(d, t, i, k)
    dpsi <- -2 * k$na_C[i] * g$dm1 * g$psi
    dDelta <- if (abs(g$dm1) < 1e-12) 0 else
      g$dm1 * (k$na_A[i] * g$theta * (2 / k$na_beta[i]) * g$d2^(1 / (2 * k$na_beta[i]) - 1) +
                 2 * k$na_B[i] * k$na_a[i] * g$d2^(k$na_a[i] - 1))
    Db <- g$Delta^k$na_b[i]
    Dbm1 <- if (g$Delta == 0) 0 else g$Delta^(k$na_b[i] - 1)
    s <- s + k$na_n[i] * (Db * (g$psi + d * dpsi) + k$na_b[i] * Dbm1 * dDelta * d * g$psi)
  }
  s
}

.co2_phir_t <- function(d, t, k = .co2_sw) {
  s <- sum(k$np * d^k$dp * k$tp * t^(k$tp - 1)) +
    sum(k$ne * d^k$de * k$te * t^(k$te - 1) * exp(-d^k$ce))
  gau <- exp(-k$alp * (d - k$eps)^2 - k$bet * (t - k$gam)^2)
  s <- s + sum(k$ng * d^k$dg * t^(k$tg - 1) * gau * (k$tg - 2 * k$bet * t * (t - k$gam)))
  for (i in 1:3) {
    g <- .co2_sw_na(d, t, i, k)
    Db <- g$Delta^k$na_b[i]
    Dbm1 <- if (g$Delta == 0) 0 else g$Delta^(k$na_b[i] - 1)
    s <- s + k$na_n[i] * d * g$psi * (-2 * k$na_b[i] * g$theta * Dbm1 - 2 * k$na_D[i] * (t - 1) * Db)
  }
  s
}

.co2_phi0 <- function(d, t, k = .co2_sw) log(d) + k$a1 + k$a2 * t + k$a3 * log(t) + sum(k$n0 * log(1 - exp(-k$th0 * t)))
.co2_phi0_t <- function(t, k = .co2_sw) k$a2 + k$a3 / t + sum(k$n0 * k$th0 / (exp(k$th0 * t) - 1))

# Saturation ancillaries (Pa, kg/m3) for Ttrip <= T < Tc
.co2_psat <- function(Tk, k = .co2_sw) {
  x <- 1 - Tk / k$Tc
  k$Pc * exp(k$Tc / Tk * sum(k$ps_a * x^k$ps_t))
}
.co2_rhosat <- function(Tk, k = .co2_sw) {
  x <- 1 - Tk / k$Tc
  c(liquid = k$rhoc * exp(sum(k$rl_a * x^k$rl_t)), vapor = k$rhoc * exp(sum(k$rv_a * x^k$rv_t)))
}

# Density (kg/m3) at P (Pa), T (K) on the stable single-phase branch
.co2_sw_rho <- function(Pa, Tk, k = .co2_sw) {
  tau <- k$Tc / Tk
  Pf <- function(rho) rho * k$R * Tk * (1 + (rho / k$rhoc) * .co2_phir_d(rho / k$rhoc, tau, k)) - Pa
  if (Tk >= k$Tc) {
    lo <- 1e-6; hi <- 1700; phase <- if (Pa >= k$Pc) "supercritical" else "gas"
  } else {
    ps <- .co2_psat(Tk, k); rs <- .co2_rhosat(Tk, k)
    if (Pa >= ps) {
      phase <- "liquid"; lo <- rs[["liquid"]] * 0.995; hi <- 1700
      j <- 0
      while (Pf(lo) >= 0 && j < 40) { lo <- lo + 0.5 * (min(hi, rs[["liquid"]] * 1.05) - lo); j <- j + 1 }
    } else {
      phase <- "vapor"; lo <- 1e-6; hi <- rs[["vapor"]] * 1.005
      j <- 0
      while (Pf(hi) <= 0 && j < 40) { hi <- hi * 0.99; j <- j + 1 }
    }
  }
  r <- stats::uniroot(Pf, c(lo, hi), tol = 1e-11, maxiter = 500)$root
  list(rho = r, phase = phase)
}

#' @title CO2 thermodynamic properties on the liquid, vapour and supercritical branches
#'
#' @description Density, specific enthalpy and specific entropy of pure CO2 from the
#' Span & Wagner (1996) reference equation of state. Unlike \code{\link{swdens}}
#' (supercritical temperatures only, no entropy) this solver also handles compressed
#' liquid and vapour below the critical temperature: the stable density branch is chosen by
#' comparing the pressure with the Span-Wagner saturation-pressure ancillary equation. In the
#' supercritical region the results are identical to \code{\link{swdens}}.
#'
#' @param pres Pressure (bar). Vectorised together with \code{temp}.
#' @param temp Temperature (degrees Celsius), above the triple point (-56.56 C).
#'
#' @return A \code{data.frame} with columns \code{pres} (bar), \code{temp} (C), \code{rho}
#' (kg/m3), \code{h} (kJ/kg; zero for the ideal gas at 298.15 K, the datum used by
#' \code{\link{bendens}} and \code{\link{swdens}}), \code{s} (kJ/(kg K); zero for the ideal gas
#' at 298.15 K and 1 atm) and \code{phase}. Only enthalpy and entropy \strong{differences} are
#' physically meaningful; the NIST WebBook uses another datum (IIR).
#' @export
#'
#' @references
#' Span, R. & Wagner, W. (1996), 'A New Equation of State for Carbon Dioxide Covering the Fluid
#' Region from the Triple-Point Temperature to 1100 K at Pressures up to 800 MPa',
#' \emph{J. Phys. Chem. Ref. Data} \strong{25} (6), pp. 1509-1596, DOI: \url{https://doi.org/10.1063/1.555991}.
#'
#' @examples
#' co2_props(c(50, 300), c(5, 40))
#'
#' @seealso \code{\link{swdens}}, \code{\link{sfe_energy}}
co2_props <- function(pres, temp) {
  if (!is.numeric(pres) || !is.numeric(temp)) stop("'pres' and 'temp' must be numeric!")
  n <- max(length(pres), length(temp))
  pres <- rep_len(pres, n); temp <- rep_len(temp, n)
  k <- .co2_sw
  out <- lapply(seq_len(n), function(i) {
    Tk <- temp[i] + 273.15; Pa <- pres[i] * 1e5
    if (!is.finite(Tk) || !is.finite(Pa)) stop("Non-finite pressure/temperature supplied!")
    if (Tk < k$Ttrip) stop("Temperature must be above the CO2 triple point (-56.56 C)!")
    if (Pa <= 0 || pres[i] > 8000) stop("Pressure must be in (0, 8000] bar!")
    st <- .co2_sw_rho(Pa, Tk, k)
    d <- st$rho / k$rhoc; tau <- k$Tc / Tk
    prt <- .co2_phir_t(d, tau, k); prd <- .co2_phir_d(d, tau, k)
    h <- k$R / 1000 * Tk * (1 + tau * (.co2_phi0_t(tau, k) + prt) + d * prd)
    s <- k$R / 1000 * (tau * (.co2_phi0_t(tau, k) + prt) - .co2_phi0(d, tau, k) - .co2_phir(d, tau, k))
    # datums: ideal gas at T0 (h = 0) and T0, P0 (s = 0)
    tau0 <- k$Tc / k$T0; d0 <- k$P0 / (k$R * k$T0) / k$rhoc
    h0 <- k$R / 1000 * k$T0 * (1 + tau0 * .co2_phi0_t(tau0, k))
    s0 <- k$R / 1000 * (tau0 * .co2_phi0_t(tau0, k) - .co2_phi0(d0, tau0, k))
    data.frame(pres = pres[i], temp = temp[i], rho = st$rho, h = h - h0, s = s - s0,
               phase = st$phase, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# Temperature (C) at pressure P (bar) giving a target value of h or s (kJ/kg[/K])
.co2_T_at <- function(pres, target, what = c("s", "h"), lower = -55, upper = 600) {
  what <- match.arg(what)
  f <- function(Tc) co2_props(pres, Tc)[[what]] - target
  flo <- f(lower); fhi <- f(upper)
  if (flo * fhi > 0) stop(sprintf("Could not bracket the CO2 outlet temperature at %g bar.", pres))
  stats::uniroot(f, c(lower, upper), f.lower = flo, f.upper = fhi, tol = 1e-7)$root
}

#' @title Indicative emission factors for electricity and heating fuels
#'
#' @description A small table of documented default greenhouse-gas emission factors
#' used by \code{\link{sfe_energy}}. All values are \strong{indicative}: grid factors change
#' every year and with the accounting method (location- vs market-based, generation vs
#' consumption), so substitute your supplier's or the current national value where available.
#'
#' @return A \code{data.frame} with columns \code{key}, \code{type} (\code{"grid"} or
#' \code{"fuel"}), \code{ef} (kg CO2e per kWh of electricity or per kWh of fuel, net calorific
#' value) and \code{source}.
#' @export
#'
#' @details Sources: EU-27 - European Environment Agency, \emph{Greenhouse gas emission intensity
#' of electricity generation} indicator (2022 value, ~251 g CO2e/kWh); Turkey - Ember electricity
#' data (2023, ~0.44-0.47 kg/kWh, rounded to 0.45); world - Ember \emph{Global Electricity Review
#' 2024} (2023, ~480 g/kWh); USA - US EPA eGRID2022 national average (823 lb/MWh = 0.373 kg/kWh);
#' UK - DESNZ 2024 GHG conversion factors (electricity generated, 0.207 kg CO2e/kWh). Fuels - IPCC
#' (2006) \emph{Guidelines for National GHG Inventories}, Vol. 2, Ch. 2, Table 2.2 default CO2
#' emission factors on a net-calorific-value basis: natural gas 56,100 kg/TJ (0.202 kg/kWh), LPG
#' 63,100 kg/TJ (0.227 kg/kWh), gas/diesel oil 74,100 kg/TJ (0.267 kg/kWh).
#'
#' @examples
#' sfe_emission_factors()
sfe_emission_factors <- function() {
  data.frame(
    key = c("EU", "TR", "World", "US", "UK", "natural_gas", "lpg", "fuel_oil"),
    type = c(rep("grid", 5), rep("fuel", 3)),
    ef = c(0.251, 0.45, 0.48, 0.373, 0.207, 0.202, 0.227, 0.267),
    source = c("EEA GHG intensity of electricity generation, EU-27, 2022",
               "Ember electricity data, Turkey, 2023 (approx.)",
               "Ember Global Electricity Review 2024 (2023 data)",
               "US EPA eGRID2022 national average",
               "UK DESNZ GHG conversion factors 2024 (generation)",
               "IPCC 2006 Vol.2 Table 2.2 (56,100 kg/TJ NCV)",
               "IPCC 2006 Vol.2 Table 2.2 (63,100 kg/TJ NCV)",
               "IPCC 2006 Vol.2 Table 2.2 gas/diesel oil (74,100 kg/TJ NCV)"),
    stringsAsFactors = FALSE)
}

.sfe_energy_eff_default <- function() {
  list(pump = 0.65, compressor = 0.75, motor = 0.92, electric_heater = 0.98, boiler = 0.90,
       heat_pump_cop = 3.0, chiller_cop = 3.0, cw_elec = 0.02, dryer = 0.5, evaporator = 0.8)
}

#' @title Energy and carbon footprint of an SFE batch with CO2 recycle
#'
#' @description Computes the energy duties of each unit operation of a supercritical-CO2
#' extraction cycle with CO2 recycle - liquid pump (or gas compressor), extraction heater,
#' separator heating/cooling after the expansion valve(s), condenser/chiller, optional biomass
#' drying and co-solvent evaporation - from CO2 enthalpy changes (Span-Wagner EoS, see
#' \code{\link{co2_props}}), and converts them into delivered electricity and fuel, kWh per kg of
#' extract and kg CO2-equivalent per kg of extract (energy plus CO2 make-up losses).
#'
#' @param ext_pres,ext_temp Extraction pressure (bar) and temperature (C).
#' @param sep_pres,sep_temp Separator pressure(s) (bar) and temperature(s) (C). Vectors give a
#' cascade of separators in flow order (pressures must be non-increasing); the last one is the
#' recycle state.
#' @param flow CO2 mass flow (kg/h). Used with \code{time} unless \code{co2_mass} is given.
#' @param time Extraction time (min).
#' @param co2_mass Total CO2 circulated per batch (kg). Overrides \code{flow * time}.
#' @param extract_kg Extract obtained per batch (kg); alternatively give \code{load_kg} and
#' \code{yield_pct}. Needed for per-kg results.
#' @param load_kg,yield_pct Raw-material load per batch (kg, as charged) and extract yield
#' (percent of the load).
#' @param recycle \code{"pump"} (default: the separator gas is condensed and sub-cooled, then
#' pumped as a liquid) or \code{"compressor"} (gas recycle with \code{comp_stages}
#' intercooled stages, no condensation).
#' @param cond_temp Condenser/sub-cooler outlet temperature (C) for the pump option. Default:
#' saturation temperature at the recycle pressure minus \code{subcool} (capped at 25 C below
#' the critical point when the recycle pressure is supercritical).
#' @param subcool Sub-cooling below the saturation temperature (K), default 5.
#' @param comp_stages Number of compressor stages (equal pressure ratios, intercooled back to the
#' separator temperature).
#' @param eff A named list overriding any of the default efficiencies: \code{pump} (overall
#' isentropic x hydraulic, 0.65), \code{compressor} (isentropic, 0.75), \code{motor} (0.92),
#' \code{electric_heater} (0.98), \code{boiler} (fuel to heat, 0.90), \code{heat_pump_cop}
#' (3), \code{chiller_cop} (3), \code{cw_elec} (cooling-water pumps/fans, kWh electricity per kWh
#' of heat rejected, 0.02), \code{dryer} (thermal efficiency, 0.5) and \code{evaporator} (0.8).
#' @param cw_temp Cooling to a target temperature at or above \code{cw_temp} (C) is done with
#' cooling water; colder targets use the chiller. Default 30.
#' @param heat_source Heating utility: \code{"electric"} (resistance), \code{"heat_pump"},
#' \code{"natural_gas"}, \code{"lpg"} or \code{"fuel_oil"} (boiler).
#' @param grid_ef Grid emission factor: a key of \code{\link{sfe_emission_factors}} (e.g.
#' \code{"EU"}, \code{"TR"}) or a number (kg CO2e/kWh).
#' @param fuel_ef Fuel emission factor (kg CO2e per kWh fuel); defaults to the table value for
#' \code{heat_source}.
#' @param loss_frac Fraction of the circulated CO2 lost (leaks, purge) per batch, default 0.01.
#' @param volex Extractor volume (L). If given, the vessel fill is added to the processed CO2 and
#' the residual at \code{vent_pres} / last separator temperature is vented per batch (the same
#' loss basis as \code{\link{calcom}}).
#' @param vent_pres Pressure (bar) from which the vessel is vented; defaults to the last
#' separator pressure.
#' @param co2_makeup Make-up CO2 per batch (kg); overrides the \code{loss_frac}/\code{volex} estimate.
#' @param makeup_ef kg CO2e per kg of make-up CO2. Default 1.15 = 1 (the vented CO2 itself,
#' conservative) + ~0.15 (purification, liquefaction and transport; indicative).
#' @param cosolvent_kg Co-solvent (ethanol) recovered by evaporation per batch (kg).
#' @param cosolvent_duty Evaporation heat per kg co-solvent (kJ/kg); default 970 for ethanol
#' (heating 25 to 78 C, 2.44 kJ/(kg K), plus vaporisation 838 kJ/kg). The vapour is condensed with
#' the chiller (latent part, 838 kJ/kg).
#' @param dry Optional biomass drying: a named numeric vector \code{c(feed_kg = , moist_in = ,
#' moist_out = )} (wet feed per batch, kg; moisture in percent, wet basis). Water removed =
#' \code{feed_kg * (1 - (1 - moist_in/100)/(1 - moist_out/100))}; heat = water x 2400 kJ/kg /
#' \code{eff$dryer}.
#' @param base_kw Constant electrical base load during extraction (controls, lighting), kW.
#'
#' @details
#' \strong{Cycle (pump option).} 1: separator outlet (\code{sep_pres}, \code{sep_temp}, last stage)
#' -> 2: condenser/sub-cooler at the same pressure to \code{cond_temp} (chiller, electricity =
#' |Q|/COP) -> 3: pump to \code{ext_pres}, \eqn{w = (h_{3s}-h_2)/\eta_{pump}} with \eqn{h_{3s}}
#' at \eqn{s_3 = s_2}; electricity \eqn{w/\eta_{motor}} -> 4: heater to \code{ext_temp} ->
#' extractor -> isenthalpic expansion valve(s) -> separator heater(s): \eqn{Q_k = h(P_k,T_k) -
#' h_{k-1}}. Because each valve is isenthalpic the duties close the cycle energy balance:
#' heat in + shaft work = heat rejected. \strong{Compressor option:} 1 -> \code{comp_stages}
#' isentropic stages (efficiency \code{eff$compressor}) with intercooling to the separator
#' temperature -> after-cooler/heater to \code{ext_temp}.
#'
#' Heating duties are met by \code{heat_source}; cooling duties by cooling water (target at or
#' above \code{cw_temp}) or the chiller. Thermal efficiency of the vessel (heat losses), the
#' energy for pressurising/venting beyond the vessel fill, and pumping of the co-solvent are
#' neglected; the pump efficiency should be lowered if the pump heads are chilled.
#'
#' \strong{Emissions} = electricity x \code{grid_ef} + fuel x \code{fuel_ef} + make-up CO2 x
#' \code{makeup_ef}.
#'
#' @return A list of class \code{"sfe_energy"}: \code{$states} (CO2 states around the cycle),
#' \code{$duties} (per unit operation: thermal duty kWh, signed + heating / - cooling;
#' electricity kWh; fuel kWh; kg CO2e), \code{$totals} (per batch), \code{$per_kg} (per kg
#' extract, if known), \code{$co2} (circulated, processed and make-up CO2, kg), \code{$plot}
#' (ggplot breakdown) and \code{$inputs}.
#' @export
#'
#' @references
#' Span, R. & Wagner, W. (1996), \emph{J. Phys. Chem. Ref. Data} \strong{25} (6), pp. 1509-1596.
#'
#' IPCC (2006), \emph{2006 IPCC Guidelines for National Greenhouse Gas Inventories}, Vol. 2, Ch. 2.
#'
#' @examples
#' en <- sfe_energy(ext_pres = 300, ext_temp = 40, sep_pres = 50, sep_temp = 40,
#'                  flow = 100, time = 120, extract_kg = 1.5, grid_ef = "TR")
#' en$duties
#' en$per_kg
#'
#' @seealso \code{\link{co2_props}}, \code{\link{sfe_energy_to_cut}}, \code{\link{sfe_emission_factors}}
#' @import ggplot2
sfe_energy <- function(ext_pres = 300, ext_temp = 40, sep_pres = 50, sep_temp = 40,
                       flow = NULL, time = NULL, co2_mass = NULL,
                       extract_kg = NULL, load_kg = NULL, yield_pct = NULL,
                       recycle = c("pump", "compressor"), cond_temp = NULL, subcool = 5,
                       comp_stages = 1, eff = list(), cw_temp = 30,
                       heat_source = c("electric", "heat_pump", "natural_gas", "lpg", "fuel_oil"),
                       grid_ef = "EU", fuel_ef = NULL,
                       loss_frac = 0.01, volex = NULL, vent_pres = NULL, co2_makeup = NULL,
                       makeup_ef = 1.15, cosolvent_kg = 0, cosolvent_duty = 970,
                       dry = NULL, base_kw = 0) {
  recycle <- match.arg(recycle)
  heat_source <- match.arg(heat_source)
  ef <- utils::modifyList(.sfe_energy_eff_default(), eff)
  if (any(!names(eff) %in% names(.sfe_energy_eff_default())))
    stop("Unknown efficiency name(s) in 'eff': ", paste(setdiff(names(eff), names(.sfe_energy_eff_default())), collapse = ", "))
  if (length(sep_pres) != length(sep_temp)) stop("'sep_pres' and 'sep_temp' must have the same length!")
  if (any(diff(c(ext_pres, sep_pres)) > 0)) stop("Separator pressures must not exceed the extraction pressure and must be non-increasing!")
  if (comp_stages < 1) stop("'comp_stages' must be >= 1!")

  # ---- CO2 mass per batch ----
  if (!is.null(co2_mass)) {
    m_circ <- co2_mass
  } else {
    if (is.null(flow) || is.null(time)) stop("Give either 'co2_mass' or both 'flow' (kg/h) and 'time' (min)!")
    m_circ <- flow * time / 60
  }
  if (!is.numeric(m_circ) || length(m_circ) != 1 || m_circ < 0) stop("CO2 mass per batch must be a single non-negative number!")
  if (is.null(extract_kg) && !is.null(load_kg) && !is.null(yield_pct)) extract_kg <- load_kg * yield_pct / 100

  # ---- emission factors ----
  eft <- sfe_emission_factors()
  if (is.character(grid_ef)) {
    if (!grid_ef %in% eft$key[eft$type == "grid"]) stop("Unknown 'grid_ef' key. Use one of: ", paste(eft$key[eft$type == "grid"], collapse = ", "), " or a number.")
    grid_ef <- eft$ef[eft$key == grid_ef]
  }
  if (is.null(fuel_ef)) fuel_ef <- if (heat_source %in% eft$key) eft$ef[eft$key == heat_source] else 0

  # ---- CO2 states ----
  nsep <- length(sep_pres)
  ext <- co2_props(ext_pres, ext_temp)
  seps <- co2_props(sep_pres, sep_temp)
  rec <- seps[nsep, ]
  m_fill <- if (!is.null(volex)) ext$rho * volex / 1000 else 0
  m <- m_circ + m_fill                                      # CO2 processed through the cycle
  vent_p <- if (is.null(vent_pres)) sep_pres[nsep] else vent_pres
  m_vent <- if (!is.null(volex)) co2_props(vent_p, sep_temp[nsep])$rho * volex / 1000 else 0
  m_makeup <- if (!is.null(co2_makeup)) co2_makeup else m_vent + loss_frac * m_circ

  kwh <- function(dh) m * dh / 3600                         # kJ/kg x kg -> kWh
  rows <- list()
  states <- list(cbind(state = "Extractor inlet", ext))
  add <- function(unit, group, thermal = NA_real_, elec = 0, fuel = 0)
    rows[[length(rows) + 1]] <<- data.frame(unit = unit, group = group, thermal_kWh = thermal,
                                             electric_kWh = elec, fuel_kWh = fuel, stringsAsFactors = FALSE)
  # meets a signed thermal duty Q (kWh): + heating with heat_source, - cooling (cw or chiller)
  utility <- function(Q, target_T) {
    if (Q >= 0) {
      switch(heat_source,
             electric = c(elec = Q / ef$electric_heater, fuel = 0),
             heat_pump = c(elec = Q / ef$heat_pump_cop, fuel = 0),
             c(elec = 0, fuel = Q / ef$boiler))
    } else if (target_T >= cw_temp) c(elec = -Q * ef$cw_elec, fuel = 0) else c(elec = -Q / ef$chiller_cop, fuel = 0)
  }
  add_thermal <- function(unit, group, Q, target_T) {
    u <- utility(Q, target_T); add(unit, group, Q, u[["elec"]], u[["fuel"]])
  }

  # separators after isenthalpic valves
  h_prev <- ext$h
  for (j in seq_len(nsep)) {
    Q <- kwh(seps$h[j] - h_prev)
    add_thermal(if (nsep > 1) paste0("Separator ", j) else "Separator", "Separator heat/cool", Q, sep_temp[j])
    h_prev <- seps$h[j]
    states[[length(states) + 1]] <- cbind(state = paste0("Separator ", j, " outlet"), seps[j, ])
  }

  if (recycle == "pump") {
    Tk <- (rec$temp + 273.15)
    if (is.null(cond_temp)) {
      Tsat <- if (rec$pres * 1e5 < .co2_sw$Pc) {
        stats::uniroot(function(T) .co2_psat(T) - rec$pres * 1e5, c(.co2_sw$Ttrip, .co2_sw$Tc - 1e-6), tol = 1e-8)$root - 273.15
      } else .co2_sw$Tc - 273.15 - 20
      cond_temp <- Tsat - subcool
    }
    if (cond_temp >= rec$temp) warning("Condenser outlet temperature is not below the separator temperature; check 'cond_temp'.", call. = FALSE)
    cnd <- co2_props(rec$pres, cond_temp)
    if (cnd$phase != "liquid" && rec$pres * 1e5 < .co2_sw$Pc)
      warning("Pump suction state is not liquid; lower 'cond_temp'.", call. = FALSE)
    add_thermal("Condenser / sub-cooler", "Condenser/chiller", kwh(cnd$h - rec$h), cond_temp)
    T2s <- .co2_T_at(ext_pres, cnd$s, "s")
    h2s <- co2_props(ext_pres, T2s)$h
    w <- (h2s - cnd$h) / ef$pump
    add("CO2 pump", "Pump/compressor", NA_real_, kwh(w) / ef$motor, 0)
    h_out <- cnd$h + w
    states[[length(states) + 1]] <- cbind(state = "Condenser outlet (pump suction)", cnd)
    po <- co2_props(ext_pres, .co2_T_at(ext_pres, h_out, "h"))
    states[[length(states) + 1]] <- cbind(state = "Pump outlet", po)
  } else {
    r <- (ext_pres / rec$pres)^(1 / comp_stages)
    p_in <- rec$pres; st_in <- rec; w_tot <- 0
    for (k in seq_len(comp_stages)) {
      p_out <- p_in * r
      T2s <- .co2_T_at(p_out, st_in$s, "s")
      w <- (co2_props(p_out, T2s)$h - st_in$h) / ef$compressor
      w_tot <- w_tot + w
      h_out <- st_in$h + w
      if (k < comp_stages) {
        nxt <- co2_props(p_out, rec$temp)
        add_thermal(paste0("Intercooler ", k), "Heater/cooler", kwh(nxt$h - h_out), rec$temp)
        st_in <- nxt; p_in <- p_out
      }
    }
    add("CO2 compressor", "Pump/compressor", NA_real_, kwh(w_tot) / ef$motor, 0)
    po <- co2_props(ext_pres, .co2_T_at(ext_pres, h_out, "h"))
    states[[length(states) + 1]] <- cbind(state = "Compressor outlet", po)
  }
  # extraction heater (or after-cooler) from the pump/compressor outlet to the extraction state
  Qh <- kwh(ext$h - h_out)
  add_thermal(if (Qh >= 0) "Extraction heater" else "After-cooler", "Heater/cooler", Qh, ext_temp)

  # co-solvent evaporation + vapour condensation
  if (!is.null(cosolvent_kg) && cosolvent_kg > 0) {
    Qe <- cosolvent_kg * cosolvent_duty / 3600 / ef$evaporator
    u <- utility(Qe, 100)
    add("Co-solvent evaporator", "Evaporation", Qe, u[["elec"]], u[["fuel"]])
    Qc <- -cosolvent_kg * 838 / 3600
    add("Co-solvent condenser", "Evaporation", Qc, -Qc / ef$chiller_cop, 0)
  }
  # biomass drying
  water_kg <- 0
  if (!is.null(dry)) {
    if (!all(c("feed_kg", "moist_in", "moist_out") %in% names(dry))) stop("'dry' must be c(feed_kg = , moist_in = , moist_out = )!")
    if (dry[["moist_out"]] >= dry[["moist_in"]]) stop("'moist_out' must be lower than 'moist_in'!")
    water_kg <- dry[["feed_kg"]] * (1 - (1 - dry[["moist_in"]] / 100) / (1 - dry[["moist_out"]] / 100))
    Qd <- water_kg * 2400 / 3600 / ef$dryer
    u <- utility(Qd, 100)
    add("Biomass dryer", "Drying", Qd, u[["elec"]], u[["fuel"]])
  }
  if (base_kw > 0) {
    if (is.null(time)) stop("'base_kw' needs 'time'!")
    add("Base load", "Base load", NA_real_, base_kw * time / 60, 0)
  }

  duties <- do.call(rbind, rows)
  duties$co2e_kg <- duties$electric_kWh * grid_ef + duties$fuel_kWh * fuel_ef
  duties <- rbind(duties, data.frame(unit = "CO2 make-up", group = "CO2 make-up", thermal_kWh = NA_real_,
                                     electric_kWh = 0, fuel_kWh = 0, co2e_kg = m_makeup * makeup_ef))
  duties$final_kWh <- duties$electric_kWh + duties$fuel_kWh
  rownames(duties) <- NULL

  totals <- c(electric_kWh = sum(duties$electric_kWh), fuel_kWh = sum(duties$fuel_kWh),
              final_kWh = sum(duties$final_kWh),
              heating_kWh = sum(pmax(duties$thermal_kWh, 0), na.rm = TRUE),
              cooling_kWh = -sum(pmin(duties$thermal_kWh, 0), na.rm = TRUE),
              co2e_energy_kg = sum(duties$co2e_kg[duties$unit != "CO2 make-up"]),
              co2e_makeup_kg = m_makeup * makeup_ef,
              co2e_kg = sum(duties$co2e_kg))
  per_kg <- if (!is.null(extract_kg) && extract_kg > 0)
    c(electric_kWh = totals[["electric_kWh"]], fuel_kWh = totals[["fuel_kWh"]], final_kWh = totals[["final_kWh"]],
      co2e_energy_kg = totals[["co2e_energy_kg"]], co2e_makeup_kg = totals[["co2e_makeup_kg"]],
      co2e_kg = totals[["co2e_kg"]]) / extract_kg else NULL

  states <- do.call(rbind, states); rownames(states) <- NULL

  pd <- rbind(data.frame(unit = duties$unit, metric = "Final energy (kWh/batch)",
                         carrier = ifelse(duties$fuel_kWh > 0, "Fuel", "Electricity"), value = duties$final_kWh),
              data.frame(unit = duties$unit, metric = "Emissions (kg CO2e/batch)",
                         carrier = ifelse(duties$unit == "CO2 make-up", "CO2 make-up",
                                          ifelse(duties$fuel_kWh > 0, "Fuel", "Electricity")), value = duties$co2e_kg))
  pd <- pd[pd$value > 0, ]
  pd$metric <- factor(pd$metric, levels = c("Final energy (kWh/batch)", "Emissions (kg CO2e/batch)"))
  pd$unit <- factor(pd$unit, levels = rev(unique(duties$unit)))
  plt <- ggplot(pd, aes(x = .data[["value"]], y = .data[["unit"]], fill = .data[["carrier"]])) +
    geom_col(width = 0.7) +
    facet_wrap(~ metric, scales = "free_x") +
    scale_fill_manual(values = c(Electricity = "#2C7FB8", Fuel = "#D95F0E", `CO2 make-up` = "#7A7A7A")) +
    labs(x = NULL, y = NULL, fill = NULL,
         title = "SFE energy & carbon breakdown per batch",
         subtitle = if (!is.null(per_kg)) sprintf("%.1f kWh and %.2f kg CO2e per kg extract",
                                                    per_kg[["final_kWh"]], per_kg[["co2e_kg"]]) else NULL) +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")

  res <- list(states = states, duties = duties, totals = totals, per_kg = per_kg,
              co2 = c(circulated = m_circ, fill = m_fill, processed = m, vented = m_vent, makeup = m_makeup),
              plot = plt,
              inputs = list(ext_pres = ext_pres, ext_temp = ext_temp, sep_pres = sep_pres, sep_temp = sep_temp,
                            time = time, flow = flow, recycle = recycle, heat_source = heat_source,
                            grid_ef = grid_ef, fuel_ef = fuel_ef, makeup_ef = makeup_ef, eff = ef,
                            extract_kg = extract_kg, load_kg = load_kg, cosolvent_kg = cosolvent_kg,
                            dry = dry, water_removed_kg = water_kg, cond_temp = if (recycle == "pump") cond_temp else NA))
  class(res) <- c("sfe_energy", "list")
  res
}

#' @export
print.sfe_energy <- function(x, ...) {
  cat("SFE energy balance per batch (", x$inputs$recycle, " recycle, heat: ", x$inputs$heat_source, ")\n", sep = "")
  d <- x$duties
  d[, c("thermal_kWh", "electric_kWh", "fuel_kWh", "co2e_kg", "final_kWh")] <-
    round(d[, c("thermal_kWh", "electric_kWh", "fuel_kWh", "co2e_kg", "final_kWh")], 3)
  print(d[, c("unit", "thermal_kWh", "electric_kWh", "fuel_kWh", "co2e_kg")], row.names = FALSE)
  cat(sprintf("\nTotal: %.2f kWh electricity, %.2f kWh fuel, %.2f kg CO2e\n",
              x$totals[["electric_kWh"]], x$totals[["fuel_kWh"]], x$totals[["co2e_kg"]]))
  if (!is.null(x$per_kg)) cat(sprintf("Per kg extract: %.2f kWh final energy, %.3f kg CO2e\n",
                                      x$per_kg[["final_kWh"]], x$per_kg[["co2e_kg"]]))
  invisible(x)
}

#' @title Convert an SFE energy balance into calcom() utility inputs
#'
#' @description Turns a \code{\link{sfe_energy}} result into the \code{cut} vector expected by
#' \code{\link{calcom}}, so that the Cost of Utilities comes from the energy model instead of
#' typed power ratings.
#'
#' @param en A \code{\link{sfe_energy}} result.
#' @param pr_kwh Electricity price (USD/kWh).
#' @param pr_fuel Fuel price (USD per kWh of fuel). Required when the energy model uses a fuel
#' heat source; fuel energy is then converted into an \strong{electricity-equivalent} kWh
#' (\code{fuel_kWh * pr_fuel / pr_kwh}) because \code{calcom} prices all utilities at
#' \code{pr_kwh}.
#' @param time Extraction time (min) of the energy balance; defaults to the one stored in \code{en}.
#' @param cut Optional existing \code{cut} vector whose other entries (e.g. milling
#' \code{pw_com}/\code{cap_com}, \code{pw_aux}) are kept; the entries computed here replace theirs.
#'
#' @details \code{calcom} computes the main power use as \code{pw_main x extraction time x
#' cycles}, drying as \code{pw_dry x raw material / cap_dry} and evaporation as \code{pw_evap x
#' co-solvent used / cap_evap}. Accordingly: \code{pw_main} = (electricity + fuel-equivalent of
#' the CO2 cycle, i.e. pump/compressor, heaters, separators, condenser, base load) / extraction
#' hours; \code{pw_dry} = drying energy per kg of material charged (\code{cap_dry = 1}; uses
#' \code{load_kg} of \code{en}, or the dried feed mass); \code{pw_evap} = evaporation energy per kg
#' of co-solvent (\code{cap_evap = 1}). Energy that scales per batch rather than per hour (vessel
#' fill) is spread over the extraction time, so re-run \code{sfe_energy} when changing the
#' extraction time substantially.
#'
#' @return A named \code{numeric} vector for the \code{cut} argument of \code{\link{calcom}}.
#' @export
#'
#' @examples
#' en <- sfe_energy(flow = 100, time = 120, extract_kg = 1.5)
#' sfe_energy_to_cut(en, pr_kwh = 0.13)
#'
#' @seealso \code{\link{sfe_energy}}, \code{\link{calcom}}
sfe_energy_to_cut <- function(en, pr_kwh, pr_fuel = NULL, time = NULL, cut = NULL) {
  if (!inherits(en, "sfe_energy")) stop("'en' must be the output of sfe_energy()!")
  if (!is.numeric(pr_kwh) || pr_kwh <= 0) stop("'pr_kwh' must be a positive number!")
  if (is.null(time)) time <- en$inputs$time
  if (is.null(time) || time <= 0) stop("The extraction time is unknown: give 'time' (min).")
  d <- en$duties
  if (any(d$fuel_kWh > 0) && is.null(pr_fuel)) stop("The energy model uses fuel heating: give 'pr_fuel' (USD per kWh fuel).")
  fuel_fac <- if (is.null(pr_fuel)) 0 else pr_fuel / pr_kwh
  eq <- d$electric_kWh + d$fuel_kWh * fuel_fac                 # electricity-equivalent kWh
  main <- !d$group %in% c("Drying", "Evaporation", "CO2 make-up")
  out <- c(pw_main = sum(eq[main]) / (time / 60), pr_kwh = pr_kwh)
  if (any(d$group == "Drying")) {
    basis <- if (!is.null(en$inputs$load_kg)) en$inputs$load_kg else en$inputs$dry[["feed_kg"]] - en$inputs$water_removed_kg
    out <- c(out, pw_dry = sum(eq[d$group == "Drying"]) / basis, cap_dry = 1)
  }
  if (any(d$group == "Evaporation")) out <- c(out, pw_evap = sum(eq[d$group == "Evaporation"]) / en$inputs$cosolvent_kg, cap_evap = 1)
  if (!is.null(cut)) {
    keep <- cut[setdiff(names(cut), names(out))]
    out <- c(out, keep)
  }
  out
}
