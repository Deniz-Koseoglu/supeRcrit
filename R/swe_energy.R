#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Energy & carbon footprint of a subcritical water extraction (SWE) batch:
# water heating with feed-effluent heat recovery, and removal of the water of
# the aqueous extract (reverse osmosis, single/multiple-effect or MVR
# evaporation, spray or freeze drying). Mirrors sfe_energy() / sfe_energy_to_cut().
#
# Water enthalpies come from the IAPWS-95 formulation (Wagner & Pruss 2002), the
# same equation of state as h2o_dens() (R/helpers_kts.R), which provides the
# density and the delta-derivative of the residual Helmholtz energy; the ideal-gas
# part and the tau-derivative of the residual part are added here.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# ---- IAPWS-95 constants (Wagner & Pruss 2002, Tables 6.1 and 6.2) ----------------
.h2o95 <- local({
  list(
    Tc = 647.096, rhoc = 322, R = 0.46151805,                    # K, kg/m3, kJ/(kg K)
    # ideal-gas part (Table 6.1)
    n0 = c(-8.3204464837497, 6.6832105275932, 3.00632, 0.012436, 0.97315, 1.27950, 0.96956, 0.24873),
    g0 = c(1.28728967, 3.53734222, 7.74073708, 9.24437796, 27.5075105),
    # residual part (Table 6.2; same coefficients as h2o_resid())
    c = c(rep(NA, 7), rep(1, 15), rep(2, 20), rep(3, 4), 4, rep(6, 4), rep(NA, 5)),
    d = c(1, 1, 1, 2, 2, 3, 4, 1, 1, 1, 2, 2, 3, 4, 4, 5, 7, 9, 10, 11, 13, 15, 1, 2, 2, 2, 3, 4,
          4, 4, 5, 6, 6, 7, 9, 9, 9, 9, 9, 10, 10, 12, 3, 4, 4, 5, 14, 3, 6, 6, 6, 3, 3, 3, NA, NA),
    t = c(-0.5, 0.875, 1, 0.5, 0.75, 0.375, 1, 4, 6, 12, 1, 5, 4, 2, 13, 9, 3, 4, 11, 4, 13, 1, 7, 1, 9, 10, 10, 3,
          7, 10, 10, 6, 10, 10, 1, 2, 3, 4, 8, 6, 9, 8, 16, 22, 23, 23, 10, 50, 44, 46, 50, 0, 1, 4, NA, NA),
    n = c(0.12533547935523E-1, 0.78957634722828E1, -0.87803203303561E1, 0.31802509345418, -0.26145533859358,
          -0.78199751687981E-2, 0.88089493102134E-2, -0.66856572307965, 0.20433810950965, -0.66212605039687E-4,
          -0.19232721156002, -0.25709043003438, 0.16074868486251, -0.40092828925807E-1, 0.39343422603254E-6,
          -0.75941377088144E-5, 0.56250979351888E-3, -0.15608652257135E-4, 0.11537996422951E-8, 0.36582165144204E-6,
          -0.13251180074668E-11, -0.62639586912454E-9, -0.10793600908932, 0.17611491008752E-1, 0.22132295167546,
          -0.40247669763528, 0.58083399985759, 0.49969146990806E-2, -0.31358700712549E-1, -0.74315929710341,
          0.47807329915480, 0.20527940895948E-1, -0.13636435110343, 0.14180634400617E-1, 0.83326504880713E-2,
          -0.29052336009585E-1, 0.38615085574206E-1, -0.20393486513704E-1, -0.16554050063734E-2, 0.19955571979541E-2,
          0.15870308324157E-3, -0.16388568342530E-4, 0.43613615723811E-1, 0.34994005463765E-1, -0.76788197844621E-1,
          0.22446277332006E-1, -0.62689710414685E-4, -0.55711118565645E-9, -0.19905718354408, 0.31777497330738,
          -0.11841182425981, -0.31306260323435E2, 0.31546140237781E2, -0.25213154341695E4, -0.14874640856724,
          0.31806110878444),
    alpha = c(20, 20, 20), beta = c(150, 150, 250), gamma = c(1.21, 1.21, 1.25), eps = c(1, 1, 1),
    a = c(3.5, 3.5), b = c(0.85, 0.95), B = c(0.2, 0.2), C = c(28, 32), D = c(700, 800), A = c(0.32, 0.32), bnn = c(0.3, 0.3)
  )
})

# d(phi0)/d(tau), ideal-gas part
.h2o_phi0_t <- function(tau, k = .h2o95) {
  k$n0[2] + k$n0[3] / tau + sum(k$n0[4:8] * k$g0 * (1 / (1 - exp(-k$g0 * tau)) - 1))
}

# d(phir)/d(tau), residual part (Wagner & Pruss 2002, Table 6.5)
.h2o_phir_t <- function(delta, tau, k = .h2o95) {
  i1 <- 1:7; i2 <- 8:51; i3 <- 52:54
  s <- sum(k$n[i1] * k$t[i1] * delta^k$d[i1] * tau^(k$t[i1] - 1)) +
    sum(k$n[i2] * k$t[i2] * delta^k$d[i2] * tau^(k$t[i2] - 1) * exp(-delta^k$c[i2]))
  gau <- exp(-k$alpha * (delta - k$eps)^2 - k$beta * (tau - k$gamma)^2)
  s <- s + sum(k$n[i3] * delta^k$d[i3] * tau^k$t[i3] * gau * (k$t[i3] / tau - 2 * k$beta * (tau - k$gamma)))
  for (j in 1:2) {                                                      # non-analytic terms 55, 56
    d2 <- (delta - 1)^2
    theta <- (1 - tau) + k$A[j] * d2^(1 / (2 * k$bnn[j]))
    Dl <- theta^2 + k$B[j] * d2^k$a[j]
    psi <- exp(-k$C[j] * d2 - k$D[j] * (tau - 1)^2)
    dDb <- if (Dl > 0) -2 * theta * k$b[j] * Dl^(k$b[j] - 1) else 0
    s <- s + k$n[54 + j] * delta * (dDb * psi + Dl^k$b[j] * (-2 * k$D[j] * (tau - 1) * psi))
  }
  s
}

# Specific enthalpy (kJ/kg; IAPWS-95 datum: u = s = 0 for the saturated liquid at the triple point)
# at temperature T_C (degC) and density rho (kg/m3)
.h2o_h_rho <- function(T_C, rho, k = .h2o95) {
  Tk <- T_C + 273.15
  delta <- rho / k$rhoc; tau <- k$Tc / Tk
  k$R * Tk * (1 + tau * (.h2o_phi0_t(tau, k) + .h2o_phir_t(delta, tau, k)) + delta * h2o_resid(delta, tau))
}

# Liquid water: density (kg/m3) and enthalpy (kJ/kg) at T_C (degC), P_bar (bar); pressures at or below
# 1 bar are evaluated at 1.001 bar (the lower limit of h2o_dens(); negligible effect on a liquid)
.h2o_liq <- function(T_C, P_bar) {
  rho <- tryCatch(h2o_dens(temp = T_C, pres = max(P_bar, 1.001)), error = function(e) NA_real_)
  if (!is.finite(rho)) stop(sprintf("Water is not a liquid (or is too close to the critical point) at %g degC and %g bar.", T_C, P_bar))
  c(rho = rho, h = .h2o_h_rho(T_C, rho))
}

# Saturation at T_C (degC): pressure (bar), liquid and vapour densities and enthalpies, latent heat (kJ/kg).
# Both densities are roots of the IAPWS-95 pressure p(rho, T) = psat (liquid and vapour branches), started from the
# Wagner-Pruss ancillary densities; h2o_dens() is not used for the liquid because it is limited to p > 1 bar, i.e.
# it would fail below 99.6 degC (vacuum evaporators heated with vapour at 60-90 degC).
.h2o_sat <- function(T_C) {
  if (!is.finite(T_C) || T_C <= 0.01 || T_C > 350) stop("Saturation properties are available between 0.01 and 350 degC.")
  Tk <- T_C + 273.15
  ps <- h2o_prop("psat", Tk)                                            # MPa (Wagner-Pruss ancillary equation)
  f <- function(r) h2o_aux(temp = Tk, rho = r) - ps
  rl0 <- h2o_prop("rho_lq", Tk)
  rl <- tryCatch(stats::uniroot(f, c(0.99 * rl0, 1.01 * rl0), tol = 1e-10 * rl0)$root,
                 error = function(e) h2o_dens(temp = T_C, pres = max(10 * ps * 1.0005, 1.001)))
  rv0 <- h2o_prop("rho_vap", Tk)
  rv <- tryCatch(stats::uniroot(f, c(0.9 * rv0, 1.1 * rv0), tol = 1e-12 * rv0)$root, error = function(e) rv0)
  hl <- .h2o_h_rho(T_C, rl); hv <- .h2o_h_rho(T_C, rv)
  c(psat_bar = 10 * ps, rho_liq = rl, rho_vap = rv, h_liq = hl, h_vap = hv, h_fg = hv - hl)
}

# Temperature (degC) of liquid water at P_bar with enthalpy h (kJ/kg)
.h2o_T_at_h <- function(P_bar, h, lower = 0.5, upper = NULL) {
  # stay on the liquid side: below the saturation temperature at P_bar
  if (is.null(upper)) upper <- tryCatch(stats::uniroot(function(t) 10 * h2o_prop("psat", t + 273.15) - P_bar, c(1, 373.9))$root - 0.05,
                                        error = function(e) 370)
  f <- function(t) .h2o_liq(t, P_bar)[["h"]] - h
  stats::uniroot(f, c(lower, upper), tol = 1e-6)$root
}

#' @title Energy and carbon footprint of a subcritical water extraction (SWE) batch
#'
#' @description Computes the energy duties of a subcritical (pressurised hot) water extraction batch
#' and of the removal of the water from its aqueous extract: high-pressure water pump, water heater with
#' feed-effluent heat recovery, extract cooler, optional reverse-osmosis pre-concentration,
#' single-effect, multiple-effect (optionally with thermal vapour recompression, TVR) or mechanical vapour
#' recompression (MVR) evaporation, and spray or freeze drying. Water enthalpies are from the IAPWS-95 formulation (as \code{\link{h2o_dens}}). Duties
#' are converted into delivered electricity and fuel, kWh per kg of extract and kg CO2-equivalent per kg
#' of extract. The SWE counterpart of \code{\link{sfe_energy}}; \code{\link{swe_energy_to_cut}} turns the
#' result into \code{\link{calcom}} utility inputs.
#'
#' @param ext_temp,ext_pres Extraction temperature (degC) and pressure (bar). Water must be liquid
#' (pressure above the saturation pressure at \code{ext_temp}).
#' @param inlet_temp Temperature of the fresh water fed to the pump (degC), default 20.
#' @param flow Water mass flow (kg/h); used with \code{time} unless \code{water_kg} is given.
#' @param time Extraction time (min).
#' @param water_kg Water passed through the extractor per batch (kg). Overrides \code{flow x time}
#' and \code{wf_ratio}.
#' @param wf_ratio Water-to-feed ratio (kg water per kg raw material), used with \code{load_kg} when
#' neither \code{water_kg} nor \code{flow}/\code{time} are given.
#' @param extract_kg Dry extract (dissolved solids) obtained per batch (kg); alternatively give
#' \code{load_kg} and \code{yield_pct}. Needed for water removal and per-kg results.
#' @param load_kg,yield_pct Raw-material load per batch (kg) and extract yield (percent of the load).
#' @param hx_eff Effectiveness of the feed-effluent heat exchanger (fraction, 0 = no heat recovery):
#' the recovered heat is \code{hx_eff} times the largest possible, i.e. the heat released by cooling
#' the effluent from \code{ext_temp} to the pump outlet temperature. Default 0.7, a design option:
#' regenerative sections of dairy pasteurisers reach 0.90-0.95 (Tetra Pak Dairy Processing Handbook,
#' ch. 7.1), and a dirty or particle-laden effluent and the high pressure call for lower values. No SWE
#' source uses a feed-effluent exchanger: the published SWE techno-economic study (Todd & Baroutian 2017,
#' Fig. 2a: heater, extractor, relief valve, cooler) and the pilot SWE plants heat fresh water without heat
#' recovery, so use \code{hx_eff = 0} to compare with them (the default cuts the heater duty by 70 percent).
#' @param cool_temp Temperature (degC) to which the effluent is cooled after the heat exchanger
#' (collection / depressurisation), default 40; \code{NA} for no cooler.
#' @param eff A named list overriding any of the default efficiencies shared with
#' \code{\link{sfe_energy}}: \code{pump} (0.65), \code{motor} (0.92), \code{electric_heater} (0.98),
#' \code{boiler} (0.90), \code{chiller_cop} (3) and \code{cw_elec} (cooling-water pumps/fans, kWh of
#' electricity per kWh of heat rejected, 0.02); and, for \code{heat_source = "heat_pump"},
#' \code{heat_pump_eta} (second-law efficiency of the heat pump, fraction of the Carnot COP, default 0.5) or
#' \code{heat_pump_cop} (a fixed COP for every heating duty, overriding the temperature-dependent COP; see
#' Details).
#' @param cw_temp Cooling to a target at or above \code{cw_temp} (degC) uses cooling water, colder
#' targets the chiller. Default 30.
#' @param heat_source Heating utility for the water heater, the evaporator steam and the spray dryer:
#' \code{"electric"}, \code{"heat_pump"} (electric heat pump; COP from the duty temperature, see Details),
#' \code{"natural_gas"}, \code{"lpg"} or \code{"fuel_oil"} (boiler).
#' @param grid_ef,fuel_ef Grid emission factor (a key of \code{\link{sfe_emission_factors}} or kg CO2e/kWh)
#' and fuel emission factor (kg CO2e per kWh fuel; defaults to the table value for \code{heat_source}).
#' @param ro Use reverse-osmosis pre-concentration (default \code{FALSE}).
#' @param ro_conc Solids content (mass percent) of the RO concentrate, default 20. Single-stage RO is
#' limited by osmotic pressure to about 25-30 percent soluble solids for fruit juices (Jiao et al. 2004);
#' vendors quote concentration up to 20-40 percent total solids (Alfa Laval).
#' @param ro_kwh_m3 Specific electricity of RO per m3 of permeate (water removed), default 6
#' (vendor range 4-8 kWh/m3 for concentration up to 20-40 percent total solids; Alfa Laval).
#' @param evap Evaporator: \code{"multi"} (multiple-effect, default), \code{"single"} (single-effect),
#' \code{"tvr"} (multiple-effect with thermal vapour recompression, i.e. a steam-jet thermocompressor),
#' \code{"mvr"} (mechanical vapour recompression) or \code{"none"}. \code{"single"} and \code{"multi"} have
#' no thermocompressor; a TVR plant entered as \code{"multi"} overstates the steam by a factor of about
#' 1.3-3 (see \code{tvr_gain}).
#' @param effects Number of effects of the multiple-effect evaporator, with or without TVR (default 3).
#' @param economy Steam economy of one effect (kg water evaporated per kg steam), default 0.85, below 1.5;
#' the evaporator steam economy is \eqn{SE = e N} (Hackett 2018, Eq. 5), i.e. \code{economy x effects}
#' (\code{x tvr_gain} with TVR). Typical single-effect values 0.75-0.95 (Hackett 2018, after Chen &
#' Hernandez 1997); Hackett (2018, Table 1) gives SE 2.4-2.8 for a triple-effect evaporator, so the default
#' (3 x 0.85 = 2.55) lies in that range. Without a thermocompressor Tetra Pak (ch. 7.6) quotes about 0.55
#' kg steam per kg water for two effects and 0.2 for five ("steam needed is approximately the water
#' evaporated divided by the number of effects").
#' @param steam_temp Saturation temperature (degC) of the heating steam, 50-250, default 120; its latent heat
#' (IAPWS-95) converts steam into heat. Vacuum evaporators are heated with vapour below 100 degC (Hackett
#' 2018: effects at 82/68/57 degC). With TVR give the temperature of the motive (high-pressure) steam.
#' The boiler heat per kg of steam is taken as the latent heat, i.e. saturated condensate is returned to the
#' boiler; with fresh feed water at 20 degC it would be \eqn{h_g - h(20\,^{\circ}C)}, about 19 percent more at
#' 120 degC.
#' @param mvr_kwh_t Specific electricity of MVR evaporation (kWh per tonne of water evaporated),
#' default 12 (Tetra Pak: 0.012 kWh/kg, i.e. 80-100 kg water per kWh = 10-12.5 kWh/t; GEA: about
#' 15 kWh/t for the fan). Higher for liquids with a large boiling-point elevation.
#' @param evap_conc Solids content (mass percent) of the evaporator concentrate, default 40 (feeds to
#' spray dryers are typically 30-50 percent; juices are evaporated to 45-65 percent soluble solids).
#' @param dryer Final drying: \code{"spray"} (default), \code{"freeze"} or \code{"none"} (the product is
#' the liquid concentrate).
#' @param product_moist Moisture of the dried product (mass percent, wet basis), default 5.
#' @param spray_mj_kg,spray_kwh_kg Spray dryer heat demand (MJ per kg water evaporated, default 4.7) and
#' electricity (kWh per kg water evaporated, default 0.05). Baker & McKenzie (2005) surveyed industrial
#' spray dryers: specific energy consumption about 3-20 MJ/kg water evaporated, mean 4.87 MJ/kg, with a
#' fuel-to-electricity ratio of about 27; the defaults split the mean accordingly (4.87 x 27/28 = 4.70
#' MJ/kg heat, 4.87/28 MJ = 0.048 kWh/kg electricity; the electricity share rests on that ratio only and is
#' indicative). The defaults suit efficient industrial dryers: pilot or small dryers need about 4-11 MJ/kg
#' (thermal efficiencies of 28-73 percent on a pilot Niro Production Minor, Bordon et al. 2021, Table 3,
#' i.e. about 3.3-8.7 MJ/kg above the wet-bulb temperature or 3.9-10.7 MJ/kg from 20 degC air, mean about 7).
#' @param freeze_kwh_kg Freeze dryer electricity per kg of water removed (freezing, vacuum, condenser
#' refrigeration, shelf heating), default 4; industrial freeze dryers use typically 2.5-6 kWh/kg
#' (2500-6000 kWh per tonne of water; Delaveau 2020). That range comes from the background section of a
#' patent and does not state its energy basis (electricity or primary energy): treat it as an
#' order-of-magnitude value. The latent heat of sublimation alone is about 0.79 kWh/kg.
#' @param volex,porosity Extractor volume (L) and bed porosity (void fraction, default 0.4) for the
#' informational water residence time \eqn{\tau = \varepsilon V \rho / Q} (requires \code{flow}).
#' Typical packed beds of milled plant material have \eqn{\varepsilon \approx} 0.3-0.5; it can be
#' estimated as \eqn{1 - \rho_{bulk}/\rho_{particle}}.
#' @param base_kw Constant electrical base load during extraction (kW; needs \code{time}).
#' @param tvr_gain Steam-economy gain of the thermocompressor for \code{evap = "tvr"}, 1-4, default 2:
#' \eqn{SE_{TVR} = g_{TVR}\, e N}. The default follows Hackett (2018, p. 27): "adding a thermocompressor to a
#' three-effect system can approximately double the economy" (SE 5.1 at N = 3, e = 0.85, inside Hackett's
#' Table 1 range of 4-8 for a triple effect with TVR). Lower bound: Hackett's rule of thumb that TVR is worth
#' one extra effect, \eqn{g_{TVR} = (N+1)/N} (1.33 at N = 3). Upper typical: dairy falling-film evaporators with
#' thermal recompression, Tetra Pak Table 7.6.2 (0.25/0.20/0.13/0.11/0.09/0.08 kg steam per kg water for 1-6
#' effects, i.e. SE 4.0/5.0/7.7/9.1/11.1/12.5, excluding heat treatment), which is
#' \eqn{g_{TVR} \approx} 3.0 at N = 3, e = 0.85. \code{tvr_gain = 1} reproduces \code{"multi"}.
#' @param steam_economy Optional overall steam economy of the thermal evaporator (kg water evaporated per kg
#' steam, in (0, 15]), e.g. from vendor data; when given it replaces \code{economy x effects} (and
#' \code{tvr_gain}) for \code{evap = "single"}, \code{"multi"} or \code{"tvr"}.
#' @param hp_source_temp Heat-source temperature of the heat pump (degC), default 20 (ambient air or cooling
#' water); raise it for a waste-heat source, e.g. the effluent leaving the heat exchanger (\code{$states}).
#' @param hp_max_temp Highest heat-supply temperature of the heat pump (degC), default 160: commercial
#' high-temperature heat pumps supply up to about 165 degC and only a few exceed 120 degC (Arpagaus et al.
#' 2018). Above it the water heater is completed, and the evaporator steam or the spray-dryer air is supplied,
#' by electric resistance heating (with a warning).
#' @param spray_air_temp Spray-dryer inlet-air temperature (degC), default 200; the heat-pump sink temperature
#' of the spray dryer (only used with \code{heat_source = "heat_pump"}).
#'
#' @details
#' \strong{Water heating.} Per kg of water: pump work \eqn{w = (P - P_{atm})/(\rho_{in}\eta_{pump})}
#' (electricity \eqn{w/\eta_{motor}}), all pump losses ending up in the water
#' (\eqn{h_1 = h(T_{in}, 1\,atm) + w}). The feed-effluent exchanger recovers
#' \eqn{Q_{rec} = \varepsilon_{HX}\, m\,[h(T_{ex}, P) - h_1]} (equal flows of the same fluid: the
#' effectiveness is the recovered heat over the largest possible), so the heater duty is
#' \deqn{Q_{heat} = m\,[h(T_{ex}, P) - h_1] (1 - \varepsilon_{HX})}
#' and the effluent leaves the exchanger with \eqn{h_2 = h(T_{ex}, P) - Q_{rec}/m}; the cooler takes it to
#' \code{cool_temp}: \eqn{Q_{cool} = m\,[h_2 - h(T_{cool}, P)]} (cooling water or chiller as in
#' \code{\link{sfe_energy}}). Enthalpies \eqn{h(T, P)} are from IAPWS-95 (Wagner & Pruss 2002); heating of
#' the vessel and the bed, the hot water retained in the spent bed and heat losses are neglected. Without heat
#' recovery these are a few percent of the heater duty, but with a high \code{hx_eff} they become a large
#' fraction of the small remaining duty: for the Todd & Baroutian (2017) batch (505 kg of dry marc heated by
#' 105 K) the sensible heat of the bed alone, about 505 kg x 1.4 kJ/(kg K) x 105 K = 74 MJ, is 1.7 percent of the
#' heater duty at \code{hx_eff = 0}, 6 percent at 0.7 and 34 percent at 0.95. Treat high-recovery results as
#' optimistic.
#'
#' \strong{Heat pump.} With \code{heat_source = "heat_pump"} each heating duty uses the COP
#' \deqn{COP = \eta_{II}\, \frac{T_{sink}}{T_{sink} - T_{source}}}
#' (temperatures in K; \eqn{\eta_{II}} = \code{eff$heat_pump_eta}, default 0.5; \eqn{T_{source}} =
#' \code{hp_source_temp}), with the sink at the delivery temperature: \code{ext_temp} for the water heater,
#' \code{steam_temp} for the evaporator steam and \code{spray_air_temp} for the spray dryer. Industrial
#' high-temperature heat pumps reach COPs of 1.6-5.8 at temperature lifts (heat sink out - heat source in) of
#' 130-25 K, i.e. 40-60 percent of the Carnot COP (Arpagaus et al. 2018). With a 20 degC source and
#' \eqn{\eta_{II}} = 0.5 the COP is 1.97 at 120 degC, 1.63 at 150 degC and 1.42 at 180 degC (Carnot 3.93, 3.25,
#' 2.83). Taking the sink at the outlet temperature is conservative for the water heater, whose water is heated
#' over a temperature glide. Duties above \code{hp_max_temp} use electric resistance heating; the water heater
#' is split at \code{hp_max_temp} (heat pump up to it, resistance heating above). A fixed
#' \code{eff$heat_pump_cop} (the former behaviour) is applied to every heating duty, with a warning when it
#' reaches the Carnot COP of a duty or a sink lies above \code{hp_max_temp}; a COP of 3 suits low-lift duties
#' (lifts up to about 60 K, e.g. SFE heating at 40-80 degC) but exceeds the Carnot limit above about 167 degC
#' with a 20 degC source.
#'
#' \strong{Water removal.} With dissolved solids \eqn{S} (\code{extract_kg}) in \eqn{W} kg of water,
#' the aqueous extract (\eqn{M_0 = W + S}) holds \eqn{c_0 = S/M_0} solids. Each step concentrates it
#' to a target solids fraction \eqn{c} (skipped when already reached), removing \eqn{M - S/c} kg of water,
#' complete solids retention assumed:
#' \itemize{
#'   \item reverse osmosis to \code{ro_conc}: electricity = permeate (m3, 1000 kg/m3) x \code{ro_kwh_m3};
#'   \item evaporation to \code{evap_conc}: single/multiple-effect steam = water evaporated / SE with
#'   SE = \code{economy} x \code{effects} (x \code{tvr_gain} with TVR, or \code{steam_economy} when given),
#'   heat = steam x \eqn{h_{fg}}(\code{steam_temp}), met by \code{heat_source}; MVR electricity = water
#'   evaporated x \code{mvr_kwh_t}/1000;
#'   \item drying to \code{product_moist}: spray heat = water x \code{spray_mj_kg} (met by
#'   \code{heat_source}) + electricity water x \code{spray_kwh_kg}; freeze electricity = water x
#'   \code{freeze_kwh_kg}.
#' }
#' The specific-energy defaults are indicative mid-range literature or vendor values (ranges given with each
#' argument); replace them with equipment data where available. The spray-dryer survey figure is fuel energy,
#' so a boiler efficiency is applied on top of it with a fuel \code{heat_source} (conservative by about 10
#' percent; use \code{eff = list(boiler = 1)} for a direct-fired dryer). Auxiliary electricity of thermal
#' evaporators (pumps, vacuum) and the condensation of the last-effect vapour are neglected.
#'
#' \strong{Spray dryer from its thermal efficiency.} Bordon et al. (2021, Eq. 4, citing Bhandari et al. 2008)
#' define the thermal efficiency with heat losses as
#' \eqn{\eta_T = E_C \Delta H_{vap} / [F_{air} c_{p,air} (T_{in} - T_{wb}) + F_{feed} c_{p,feed} (T_{feed} - T_{wb})]}
#' (\eqn{E_C} evaporation rate, \eqn{F} mass flows), i.e. the heat input is counted above the wet-bulb
#' temperature \eqn{T_{wb}} of the inlet air. The air heater, however, warms the air from the ambient
#' temperature \eqn{T_{amb}} (\code{spray_amb_temp}) to \eqn{T_{in}} (\code{spray_air_temp}). With
#' \code{spray_eff} = \eqn{\eta_T} the heat per kg of water evaporated is therefore
#' \deqn{q = \frac{\Delta H_{vap}(T_{wb})}{\eta_T}\,\frac{T_{in} - T_{amb}}{T_{in} - T_{wb}}}
#' (same air flow and humid heat in both terms; the feed term of Eq. 4 is neglected). \eqn{T_{wb}} is the
#' adiabatic-saturation temperature of the inlet air at 1 atm,
#' \eqn{(T_{in} - T_{wb})(1.005 + 1.88 Y) = [Y_s(T_{wb}) - Y]\, \Delta H_{vap}(T_{wb})}, \eqn{Y_s = 0.622\,
#' p_s/(P - p_s)}, with \eqn{Y} = \code{spray_air_hum}, the humid heat of Bordon et al. (Eq. A2) and IAPWS-95
#' saturation pressures and latent heats (their Eq. A1 latent heat agrees within 0.1 percent). For the pilot
#' Niro Production Minor of Bordon et al. (Table 3: \eqn{\eta_T} = 43.3, 27.6, 73.2 and 45.4 percent at
#' 130/75, 130/90, 160/75 and 160/90 degC inlet/outlet air) this gives 5.56, 8.74, 3.28 and 5.28 MJ/kg above the
#' wet bulb, or 6.73, 10.58, 3.92 and 6.31 MJ/kg from 20 degC air (\eqn{Y} = 0.008); the default
#' \code{spray_mj_kg} of 4.7 MJ/kg corresponds to \eqn{\eta_T \approx} 0.6 at 200 degC inlet air. The value used is
#' returned as \code{$inputs$spray_mj_kg} (with \code{$inputs$spray_wb_temp}); it is the heat delivered to the
#' drying air, so with a fuel \code{heat_source} the boiler efficiency applies to it.
#'
#' \strong{Emissions} = electricity x \code{grid_ef} + fuel x \code{fuel_ef}.
#'
#' \strong{Literature check (Todd & Baroutian 2017).} The SWE plant of Todd & Baroutian (2017; Sec. 2.1.1,
#' p. 351: 125 degC, 100 bar, 30 min extraction + 30 min turnaround, 7920 cycles per year, water-to-dry-feed
#' ratio 20, 2.5 percent yield, 100 t of extract per year, i.e. 505.05 kg of dry feed and 10101 kg of water per
#' batch, 20202 kg/h) has a heater duty without heat recovery of 346 MJ per kg of extract here (20 degC inlet
#' water, assumed; default pump efficiency), 2.5 percent below the 355.0 MJ/kg "heating/cooling energy use" of
#' their Table 5 (p. 355). Only the heat duty compares: their "electrical - extraction process" (152.6 kW,
#' about 12 kWh/kg) cannot be reproduced from the stated 100 bar, 20:1 ratio and 80 percent efficiency (the
#' pump here needs 46.5 kWh per batch, about 93 kW over the 30-min extraction), and they separate the
#' product by decantation without evaporation or drying (use \code{evap = "none"}, \code{dryer = "none"});
#' removing about 800 kg of water per kg of extract would dominate the energy of a real SWE plant.
#'
#' @return A list of class \code{"swe_energy"}: \code{$duties} (per unit operation: thermal duty kWh,
#' signed + heating / - cooling; electricity kWh; fuel kWh; kg CO2e; final kWh; the same columns as
#' \code{\link{sfe_energy}}; a "Vessel and bed heating" row when \code{vessel_kg} or \code{bed_kg} is given), \code{$totals} (per batch, including \code{heat_recovered_kWh},
#' \code{water_removed_kg} and \code{steam_kg}, the evaporator heating steam), \code{$per_kg} (per kg dry
#' extract, if known), \code{$mass} (water-removal mass balance: stream, mass and solids percent),
#' \code{$states} (water states around the heating loop), \code{$water} (water per batch and per kg extract,
#' residence time), \code{$heat_pump} (with \code{heat_source = "heat_pump"}: per heating duty the sink
#' temperature, the Carnot COP, the COP used and the share of the duty met by the heat pump; \code{NULL}
#' otherwise), \code{$plot} (ggplot breakdown) and \code{$inputs}.
#' @export
#'
#' @references
#' Wagner, W., Pruss, A. (2002), 'The IAPWS Formulation 1995 for the Thermodynamic Properties of Ordinary Water
#' Substance for General and Scientific Use', \emph{J. Phys. Chem. Ref. Data} \strong{31} (2), pp. 387-535,
#' DOI: \url{https://doi.org/10.1063/1.1461829}.
#'
#' Baker, C.G.J., McKenzie, K.A. (2005), 'Energy consumption of industrial spray dryers', \emph{Drying Technol.}
#' \strong{23} (1-2), pp. 365-386, DOI: \url{https://doi.org/10.1081/DRT-200047665}.
#'
#' Bordon, M.G., Alasino, N.P.X., Villanueva-Lazo, A., Carrera-Sanchez, C., Pedroche-Jimenez, J.,
#' Millan-Linares, M.C., Ribotta, P.D., Martinez, M.L. (2021), 'Scale-up and optimization of the spray drying
#' conditions for the development of functional microparticles based on chia oil', \emph{Food Bioprod.
#' Process.} \strong{130}, pp. 48-67, DOI: \url{https://doi.org/10.1016/j.fbp.2021.08.006} (Eq. 4 and Table 3:
#' thermal efficiency of a pilot spray dryer).
#'
#' Hackett, B.W. (2018), 'The essentials of continuous evaporation', \emph{Chem. Eng. Prog.} \strong{114} (5),
#' pp. 24-28 (AIChE); Eq. 5 and Table 1 (steam economy of single-, multiple-effect, TVR and MVR evaporators);
#' citing Chen, C.S., Hernandez, E. (1997), 'Design and performance evaluation of evaporation', in
#' \emph{Handbook of Food Engineering Practice}, CRC Press.
#'
#' Tetra Pak (2015-), \emph{Dairy Processing Handbook}, ch. 7.1 'Heat exchangers' and ch. 7.6 'Evaporators'
#' (Table 7.6.2), \url{https://dairyprocessinghandbook.tetrapak.com}.
#'
#' Arpagaus, C., Bless, F., Uhlmann, M., Schiffmann, J., Bertsch, S.S. (2018), 'High temperature heat pumps:
#' Market overview, state of the art, research status, refrigerants, and application potentials',
#' \emph{Energy} \strong{152}, pp. 985-1010, DOI: \url{https://doi.org/10.1016/j.energy.2018.03.166}.
#'
#' Todd, R., Baroutian, S. (2017), 'A techno-economic comparison of subcritical water, supercritical CO2 and
#' organic solvent extraction of bioactives from grape marc', \emph{J. Clean. Prod.} \strong{158},
#' pp. 349-358, DOI: \url{https://doi.org/10.1016/j.jclepro.2017.05.043}.
#'
#' Jiao, B., Cassano, A., Drioli, E. (2004), 'Recent advances on membrane processes for the concentration of
#' fruit juices: a review', \emph{J. Food Eng.} \strong{63} (3), pp. 303-324,
#' DOI: \url{https://doi.org/10.1016/j.jfoodeng.2003.08.003}.
#'
#' Alfa Laval, \emph{Alfa Laval Membrane RO/NF system} (product leaflet): energy consumption 4-8 kWh per m3 of
#' water removed for concentration up to 20-40 percent total solids.
#'
#' Delaveau, J. (2020), \emph{Freeze-drying method and device}, US Patent 10,627,162 B2 (background: 2500-6000
#' kWh per tonne of water for conventional freeze-drying devices).
#'
#' Glass, S.V., Zelinka, S.L. (2010), 'Moisture relations and physical properties of wood', ch. 4 in
#' \emph{Wood Handbook: Wood as an Engineering Material}, General Technical Report FPL-GTR-190, USDA Forest
#' Service, Forest Products Laboratory, Madison, WI (Eq. 4-16a: heat capacity of dry wood).
#'
#' Cleveland-Cliffs (2021), \emph{316/316L Stainless Steel}, product data bulletin (May 2021): specific heat
#' 0.12 BTU/(lb degF), 0.50 kJ/(kg K), at 0-100 degC.
#'
#' @examples
#' # SWE plant of Todd & Baroutian (2017, J. Clean. Prod. 158:349; Sec. 2.1.1): 125 degC, 100 bar,
#' # 30-min batches of 505.05 kg dry grape marc, water-to-feed ratio 20 (20202 kg/h), 2.5 % yield;
#' # no heat recovery and no water removal (product separated by decantation), as in the paper
#' en <- swe_energy(ext_temp = 125, ext_pres = 100, inlet_temp = 20, flow = 20202, time = 30,
#'                  load_kg = 505.05, yield_pct = 2.5, hx_eff = 0, evap = "none", dryer = "none")
#' en$duties
#' # heater duty per kg of extract: about 346 MJ/kg (Todd & Baroutian 2017, Table 5: 355.0 MJ/kg)
#' en$duties$thermal_kWh[en$duties$unit == "Water heater"] * 3.6 / en$inputs$extract_kg
#'
#' # The same plant with feed-effluent heat recovery and the water removed: three-effect evaporator
#' # with thermal vapour recompression to 40 % solids, then spray drying
#' en2 <- swe_energy(ext_temp = 125, ext_pres = 100, flow = 20202, time = 30, load_kg = 505.05,
#'                   yield_pct = 2.5, hx_eff = 0.7, evap = "tvr", tvr_gain = 2, grid_ef = "TR")
#' en2$per_kg
#' en2$mass
#'
#' @seealso \code{\link{swe_energy_to_cut}}, \code{\link{sfe_energy}}, \code{\link{water_props}},
#' \code{\link{sfe_emission_factors}}
#' @import ggplot2
swe_energy <- function(ext_temp = 150, ext_pres = 50, inlet_temp = 20,
                       flow = NULL, time = NULL, water_kg = NULL, wf_ratio = NULL,
                       extract_kg = NULL, load_kg = NULL, yield_pct = NULL,
                       hx_eff = 0.7, cool_temp = 40, eff = list(), cw_temp = 30,
                       heat_source = c("electric", "heat_pump", "natural_gas", "lpg", "fuel_oil"),
                       grid_ef = "EU", fuel_ef = NULL,
                       ro = FALSE, ro_conc = 20, ro_kwh_m3 = 6,
                       evap = c("multi", "single", "tvr", "mvr", "none"), effects = 3, economy = 0.85,
                       steam_temp = 120, mvr_kwh_t = 12, evap_conc = 40,
                       dryer = c("spray", "freeze", "none"), product_moist = 5,
                       spray_mj_kg = 4.7, spray_kwh_kg = 0.05, freeze_kwh_kg = 4,
                       volex = NULL, porosity = 0.4, base_kw = 0,
                       tvr_gain = 2, steam_economy = NULL,
                       hp_source_temp = 20, hp_max_temp = 160, spray_air_temp = 200) {
  heat_source <- match.arg(heat_source)
  evap <- match.arg(evap)
  dryer <- match.arg(dryer)
  efd <- c(.sfe_energy_eff_default()[c("pump", "motor", "electric_heater", "boiler", "heat_pump_cop", "chiller_cop", "cw_elec")],
           list(heat_pump_eta = 0.5))
  if (!is.list(eff)) stop("'eff' must be a named list!")
  if (any(!names(eff) %in% names(efd))) stop("Unknown efficiency name(s) in 'eff': ", paste(setdiff(names(eff), names(efd)), collapse = ", "))
  hp_user <- "heat_pump_cop" %in% names(eff)                            # fixed COP given: overrides the Carnot-based COP
  ef <- utils::modifyList(efd, eff)
  if (any(!vapply(ef, function(v) is.numeric(v) && length(v) == 1 && is.finite(v) && v > 0, logical(1))))
    stop("Efficiencies and COPs in 'eff' must be positive numbers!")
  if (ef$heat_pump_eta > 1) stop("'eff$heat_pump_eta' (second-law efficiency of the heat pump) must be at most 1!")
  num1 <- function(v, nm, lo = -Inf, hi = Inf, incl = TRUE) {
    ok <- is.numeric(v) && length(v) == 1 && is.finite(v) && (if (incl) v >= lo && v <= hi else v > lo && v < hi)
    if (!ok) stop(sprintf("'%s' must be a single number in %s%g, %g%s!", nm, if (incl) "[" else "(", lo, hi, if (incl) "]" else ")"))
  }
  num1(ext_temp, "ext_temp", 1, 350); num1(ext_pres, "ext_pres", 1, 220); num1(inlet_temp, "inlet_temp", 0.5, 99)
  num1(hx_eff, "hx_eff", 0, 1); if (hx_eff >= 1) stop("'hx_eff' must be below 1!")
  if (!is.na(cool_temp)) num1(cool_temp, "cool_temp", 0.5, 350)
  num1(ro_conc, "ro_conc", 0, 100, incl = FALSE); num1(ro_kwh_m3, "ro_kwh_m3", 0, Inf)
  num1(effects, "effects", 1, 20); effects <- round(effects)
  num1(economy, "economy", 0, 1.5, incl = FALSE); num1(steam_temp, "steam_temp", 50, 250)
  num1(mvr_kwh_t, "mvr_kwh_t", 0, Inf); num1(evap_conc, "evap_conc", 0, 100, incl = FALSE)
  num1(product_moist, "product_moist", 0, 100); if (product_moist >= 100) stop("'product_moist' must be below 100!")
  num1(spray_mj_kg, "spray_mj_kg", 0, Inf); num1(spray_kwh_kg, "spray_kwh_kg", 0, Inf); num1(freeze_kwh_kg, "freeze_kwh_kg", 0, Inf)
  num1(porosity, "porosity", 0, 1); num1(base_kw, "base_kw", 0, Inf)
  num1(tvr_gain, "tvr_gain", 1, 4)
  if (!is.null(steam_economy) && !(is.numeric(steam_economy) && length(steam_economy) == 1 && is.finite(steam_economy) &&
                                   steam_economy > 0 && steam_economy <= 15))
    stop("'steam_economy' must be NULL or a single number in (0, 15]!")
  num1(hp_source_temp, "hp_source_temp", -50, 300); num1(hp_max_temp, "hp_max_temp", 30, 400)
  num1(spray_air_temp, "spray_air_temp", 50, 400)
  if (ext_temp <= inlet_temp) stop("'ext_temp' must be above 'inlet_temp'!")

  # ---- water and extract per batch ----
  if (is.null(extract_kg) && !is.null(load_kg) && !is.null(yield_pct)) extract_kg <- load_kg * yield_pct / 100
  if (!is.null(water_kg)) {
    m <- water_kg
  } else if (!is.null(flow) && !is.null(time)) {
    m <- flow * time / 60
  } else if (!is.null(wf_ratio) && !is.null(load_kg)) {
    m <- wf_ratio * load_kg
  } else stop("Give the water per batch: 'water_kg', or 'flow' (kg/h) and 'time' (min), or 'wf_ratio' and 'load_kg'!")
  if (!is.numeric(m) || length(m) != 1 || !is.finite(m) || m <= 0) stop("The water per batch must be a single positive number!")
  if (!is.null(extract_kg) && (!is.numeric(extract_kg) || length(extract_kg) != 1 || !is.finite(extract_kg) || extract_kg < 0))
    stop("'extract_kg' must be a single non-negative number!")
  removal <- isTRUE(ro) || evap != "none" || dryer != "none"
  if (removal && (is.null(extract_kg) || extract_kg <= 0))
    stop("Water removal needs the extract solids per batch: give 'extract_kg' or 'load_kg' and 'yield_pct' (or set ro = FALSE, evap = dryer = \"none\").")

  # ---- emission factors ----
  eft <- sfe_emission_factors()
  if (is.character(grid_ef)) {
    if (!grid_ef %in% eft$key[eft$type == "grid"]) stop("Unknown 'grid_ef' key. Use one of: ", paste(eft$key[eft$type == "grid"], collapse = ", "), " or a number.")
    grid_ef <- eft$ef[eft$key == grid_ef]
  }
  if (is.null(fuel_ef)) fuel_ef <- if (heat_source %in% eft$key) eft$ef[eft$key == heat_source] else 0

  # ---- water states ----
  P_atm <- 1.01325
  psat_ex <- 10 * h2o_prop("psat", ext_temp + 273.15)
  if (ext_pres <= psat_ex) stop(sprintf("At %g degC water boils below %.1f bar: raise 'ext_pres' above the saturation pressure.", ext_temp, psat_ex))
  w_in <- .h2o_liq(inlet_temp, P_atm)
  w_ex <- .h2o_liq(ext_temp, ext_pres)
  wp <- (ext_pres - P_atm) * 100 / w_in[["rho"]] / ef$pump              # kJ/kg (bar x 100 = kPa; kPa m3/kg = kJ/kg)
  h1 <- w_in[["h"]] + wp                                                # pump outlet
  q_max <- w_ex[["h"]] - h1                                             # kJ/kg, largest recoverable heat
  q_rec <- hx_eff * q_max
  h_cold <- h1 + q_rec                                                  # feed after the exchanger
  h2 <- w_ex[["h"]] - q_rec                                             # effluent after the exchanger
  kwh <- function(dh, mass = m) mass * dh / 3600

  rows <- list()
  add <- function(unit, group, thermal = NA_real_, elec = 0, fuel = 0)
    rows[[length(rows) + 1]] <<- data.frame(unit = unit, group = group, thermal_kWh = thermal,
                                             electric_kWh = elec, fuel_kWh = fuel, stringsAsFactors = FALSE)

  # ---- heat pump: COP = eta_II x T_sink / (T_sink - T_source) per heating duty (Carnot fraction), resistance
  # heating above hp_max_temp; a user-fixed eff$heat_pump_cop is applied to every duty (with feasibility warnings)
  hp_rows <- list()
  hp_cop_carnot <- function(T_sink) { Tk <- T_sink + 273.15; Tk / (Tk - (hp_source_temp + 273.15)) }
  hp_rec <- function(unit, T_sink, cc, cop, share)
    hp_rows[[length(hp_rows) + 1]] <<- data.frame(unit = unit, sink_temp = T_sink, cop_carnot = cc, cop = cop,
                                                   hp_share = share, stringsAsFactors = FALSE)
  hp_elec <- function(Q, T_sink, unit, share = 1) {                     # electricity for Q kWh delivered at T_sink
    lift_ok <- T_sink > hp_source_temp
    cc <- if (lift_ok) hp_cop_carnot(T_sink) else Inf
    if (hp_user) {
      if (lift_ok && ef$heat_pump_cop >= cc)
        warning(sprintf("%s: the heat-pump COP %g reaches the Carnot limit T_sink/(T_sink - T_source) = %.2f at %g degC (source %g degC).",
                        unit, ef$heat_pump_cop, cc, T_sink, hp_source_temp), call. = FALSE)
      if (T_sink > hp_max_temp)
        warning(sprintf("%s: %g degC is above the supply temperature of industrial heat pumps (%g degC).", unit, T_sink, hp_max_temp),
                call. = FALSE)
      hp_rec(unit, T_sink, cc, ef$heat_pump_cop, share)
      return(Q / ef$heat_pump_cop)
    }
    if (!lift_ok) stop(sprintf("The heat-pump source (%g degC) must be colder than the heat sink of the %s (%g degC): lower 'hp_source_temp'.",
                               hp_source_temp, tolower(unit), T_sink))
    if (T_sink > hp_max_temp) {
      warning(sprintf("%s: %g degC is above the heat-pump supply limit (hp_max_temp = %g degC); electric resistance heating is used.",
                      unit, T_sink, hp_max_temp), call. = FALSE)
      hp_rec(unit, T_sink, cc, NA_real_, 0)
      return(Q / ef$electric_heater)
    }
    cop <- ef$heat_pump_eta * cc
    if (cop < 1) warning(sprintf("%s: the heat-pump COP is only %.2f at %g degC; resistance heating would use less electricity.",
                                 unit, cop, T_sink), call. = FALSE)
    hp_rec(unit, T_sink, cc, cop, share)
    Q / cop
  }
  # Q >= 0: heating delivered at target_T (heat-pump sink); Q < 0: cooling to target_T
  utility <- function(Q, target_T, unit = "") {
    if (Q >= 0) {
      switch(heat_source,
             electric = c(elec = Q / ef$electric_heater, fuel = 0),
             heat_pump = c(elec = hp_elec(Q, target_T, unit), fuel = 0),
             c(elec = 0, fuel = Q / ef$boiler))
    } else if (target_T >= cw_temp) c(elec = -Q * ef$cw_elec, fuel = 0) else c(elec = -Q / ef$chiller_cop, fuel = 0)
  }
  add_thermal <- function(unit, group, Q, target_T) { u <- utility(Q, target_T, unit); add(unit, group, Q, u[["elec"]], u[["fuel"]]) }

  add("Water pump", "Pump", NA_real_, kwh(wp) / ef$motor, 0)
  Qh <- kwh(w_ex[["h"]] - h_cold)
  if (heat_source == "heat_pump" && !hp_user && ext_temp > hp_max_temp) {
    # heat pump up to hp_max_temp, electric resistance heating from there to ext_temp
    h_mx <- .h2o_liq(hp_max_temp, ext_pres)[["h"]]
    Q_hp <- kwh(max(0, h_mx - h_cold))
    warning(sprintf("Water heater: %g degC is above the heat-pump supply limit (hp_max_temp = %g degC); the water is heated by the heat pump to %g degC and by electric resistance heating above.",
                    ext_temp, hp_max_temp, hp_max_temp), call. = FALSE)
    el <- (if (Q_hp > 0) hp_elec(Q_hp, hp_max_temp, "Water heater", share = Q_hp / Qh) else 0) + (Qh - Q_hp) / ef$electric_heater
    if (Q_hp <= 0) hp_rec("Water heater", ext_temp, hp_cop_carnot(ext_temp), NA_real_, 0)
    add("Water heater", "Heating", Qh, el, 0)
  } else add_thermal("Water heater", "Heating", Qh, ext_temp)
  T2 <- tryCatch(.h2o_T_at_h(ext_pres, h2), error = function(e) NA_real_)
  st <- list(data.frame(state = "Fresh water (pump inlet)", temp = inlet_temp, pres = P_atm, rho = w_in[["rho"]], h = w_in[["h"]]),
             data.frame(state = "Pump outlet", temp = tryCatch(.h2o_T_at_h(ext_pres, h1), error = function(e) NA_real_),
                        pres = ext_pres, rho = NA_real_, h = h1),
             data.frame(state = "Feed after heat exchanger", temp = tryCatch(.h2o_T_at_h(ext_pres, h_cold), error = function(e) NA_real_),
                        pres = ext_pres, rho = NA_real_, h = h_cold),
             data.frame(state = "Extractor", temp = ext_temp, pres = ext_pres, rho = w_ex[["rho"]], h = w_ex[["h"]]),
             data.frame(state = "Effluent after heat exchanger", temp = T2, pres = ext_pres, rho = NA_real_, h = h2))
  if (!is.na(cool_temp)) {
    w_c <- .h2o_liq(cool_temp, ext_pres)
    Qc <- kwh(w_c[["h"]] - h2)
    if (Qc < 0) add_thermal("Extract cooler", "Cooling", Qc, cool_temp)
    st[[length(st) + 1]] <- data.frame(state = "Effluent after cooler", temp = if (Qc < 0) cool_temp else T2, pres = ext_pres,
                                       rho = if (Qc < 0) w_c[["rho"]] else NA_real_, h = if (Qc < 0) w_c[["h"]] else h2)
  }
  states <- do.call(rbind, st); rownames(states) <- NULL

  # ---- water removal: RO -> evaporation -> drying ----
  S <- if (is.null(extract_kg)) 0 else extract_kg
  M0 <- m + S
  mass <- list(data.frame(stream = "Water fed", mass_kg = m, solids_pct = 0),
               data.frame(stream = "Aqueous extract", mass_kg = M0, solids_pct = 100 * S / M0))
  M <- M0; perm <- 0; E <- 0; D <- 0; steam <- 0
  se <- if (evap %in% c("single", "multi", "tvr")) {
    if (!is.null(steam_economy)) steam_economy
    else economy * (if (evap == "single") 1 else effects) * (if (evap == "tvr") tvr_gain else 1)
  } else NA_real_
  if (removal) {
    if (isTRUE(ro) && S / M < ro_conc / 100) {
      M1 <- S / (ro_conc / 100); perm <- M - M1; M <- M1
      add("Reverse osmosis", "Water removal", NA_real_, perm / 1000 * ro_kwh_m3, 0)
      mass[[length(mass) + 1]] <- data.frame(stream = "RO permeate", mass_kg = perm, solids_pct = 0)
      mass[[length(mass) + 1]] <- data.frame(stream = "RO concentrate", mass_kg = M, solids_pct = ro_conc)
    }
    if (evap != "none" && S / M < evap_conc / 100) {
      M2 <- S / (evap_conc / 100); E <- M - M2; M <- M2
      if (evap == "mvr") {
        add("MVR evaporator", "Water removal", NA_real_, E * mvr_kwh_t / 1000, 0)
      } else {
        steam <- E / se                                                   # SE = e N (Hackett 2018, Eq. 5), x g_TVR
        Qe <- steam * .h2o_sat(steam_temp)[["h_fg"]] / 3600
        add_thermal(switch(evap, single = "Single-effect evaporator", multi = "Multiple-effect evaporator",
                           tvr = "Multiple-effect evaporator with TVR"), "Water removal", Qe, steam_temp)
      }
      mass[[length(mass) + 1]] <- data.frame(stream = "Water evaporated", mass_kg = E, solids_pct = 0)
      mass[[length(mass) + 1]] <- data.frame(stream = "Evaporator concentrate", mass_kg = M, solids_pct = evap_conc)
    }
    Mp <- S / (1 - product_moist / 100)
    if (dryer != "none" && M > Mp) {
      D <- M - Mp; M <- Mp
      if (dryer == "spray") {
        u <- utility(D * spray_mj_kg / 3.6, spray_air_temp, "Spray dryer")
        add("Spray dryer", "Drying", D * spray_mj_kg / 3.6, u[["elec"]] + D * spray_kwh_kg, u[["fuel"]])
      } else add("Freeze dryer", "Drying", NA_real_, D * freeze_kwh_kg, 0)
      mass[[length(mass) + 1]] <- data.frame(stream = "Water removed in dryer", mass_kg = D, solids_pct = 0)
    }
  }
  mass[[length(mass) + 1]] <- data.frame(stream = "Product", mass_kg = M, solids_pct = if (M > 0) 100 * S / M else NA_real_)
  mass <- do.call(rbind, mass); rownames(mass) <- NULL
  if (base_kw > 0) {
    if (is.null(time)) stop("'base_kw' needs 'time'!")
    add("Base load", "Base load", NA_real_, base_kw * time / 60, 0)
  }

  duties <- do.call(rbind, rows)
  duties$co2e_kg <- duties$electric_kWh * grid_ef + duties$fuel_kWh * fuel_ef
  duties$final_kWh <- duties$electric_kWh + duties$fuel_kWh
  rownames(duties) <- NULL
  wr <- duties$group %in% c("Water removal", "Drying")
  totals <- c(electric_kWh = sum(duties$electric_kWh), fuel_kWh = sum(duties$fuel_kWh),
              final_kWh = sum(duties$final_kWh),
              heating_kWh = sum(pmax(duties$thermal_kWh, 0), na.rm = TRUE),
              cooling_kWh = -sum(pmin(duties$thermal_kWh, 0), na.rm = TRUE),
              heat_recovered_kWh = kwh(q_rec),
              extraction_final_kWh = sum(duties$final_kWh[!wr]),
              water_removal_final_kWh = sum(duties$final_kWh[wr]),
              co2e_kg = sum(duties$co2e_kg),
              water_removed_kg = perm + E + D,
              steam_kg = steam)
  per_kg <- if (!is.null(extract_kg) && extract_kg > 0)
    c(electric_kWh = totals[["electric_kWh"]], fuel_kWh = totals[["fuel_kWh"]], final_kWh = totals[["final_kWh"]],
      extraction_final_kWh = totals[["extraction_final_kWh"]], water_removal_final_kWh = totals[["water_removal_final_kWh"]],
      co2e_kg = totals[["co2e_kg"]], water_kg = m) / extract_kg else NULL
  tau <- if (!is.null(volex) && !is.null(flow) && is.finite(volex) && volex > 0 && is.finite(flow) && flow > 0)
    porosity * volex / 1000 * w_ex[["rho"]] / flow * 60 else NA_real_
  water <- c(water_kg = m, water_per_kg_extract = if (S > 0) m / S else NA_real_,
             water_per_kg_feed = if (!is.null(load_kg) && load_kg > 0) m / load_kg else NA_real_,
             rho_ext = w_ex[["rho"]], residence_min = tau)

  pd <- rbind(data.frame(unit = duties$unit, metric = "Final energy (kWh/batch)",
                         carrier = ifelse(duties$fuel_kWh > 0, "Fuel", "Electricity"), value = duties$final_kWh),
              data.frame(unit = duties$unit, metric = "Emissions (kg CO2e/batch)",
                         carrier = ifelse(duties$fuel_kWh > 0, "Fuel", "Electricity"), value = duties$co2e_kg))
  pd <- pd[is.finite(pd$value) & pd$value > 0, ]
  pd$metric <- factor(pd$metric, levels = c("Final energy (kWh/batch)", "Emissions (kg CO2e/batch)"))
  pd$unit <- factor(pd$unit, levels = rev(unique(duties$unit)))
  plt <- ggplot(pd, aes(x = .data[["value"]], y = .data[["unit"]], fill = .data[["carrier"]])) +
    geom_col(width = 0.7) +
    facet_wrap(~ metric, scales = "free_x") +
    scale_fill_manual(values = c(Electricity = "#2C7FB8", Fuel = "#D95F0E")) +
    labs(x = NULL, y = NULL, fill = NULL,
         title = "SWE energy & carbon breakdown per batch",
         subtitle = if (!is.null(per_kg)) sprintf("%.1f kWh and %.2f kg CO2e per kg extract",
                                                    per_kg[["final_kWh"]], per_kg[["co2e_kg"]]) else NULL) +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")

  hp_tab <- if (heat_source == "heat_pump" && length(hp_rows)) { h <- do.call(rbind, hp_rows); rownames(h) <- NULL; h } else NULL
  res <- list(duties = duties, totals = totals, per_kg = per_kg, mass = mass, states = states, water = water,
              heat_pump = hp_tab, plot = plt,
              inputs = list(ext_temp = ext_temp, ext_pres = ext_pres, inlet_temp = inlet_temp, flow = flow, time = time,
                            water_kg = m, extract_kg = extract_kg, load_kg = load_kg, hx_eff = hx_eff, cool_temp = cool_temp,
                            heat_source = heat_source, grid_ef = grid_ef, fuel_ef = fuel_ef, eff = ef,
                            ro = isTRUE(ro), ro_conc = ro_conc, ro_kwh_m3 = ro_kwh_m3, evap = evap, effects = effects,
                            economy = economy, tvr_gain = tvr_gain, steam_economy = se, steam_temp = steam_temp,
                            mvr_kwh_t = mvr_kwh_t, evap_conc = evap_conc,
                            dryer = dryer, product_moist = product_moist, spray_mj_kg = spray_mj_kg,
                            spray_kwh_kg = spray_kwh_kg, freeze_kwh_kg = freeze_kwh_kg, volex = volex,
                            porosity = porosity, base_kw = base_kw, hp_source_temp = hp_source_temp,
                            hp_max_temp = hp_max_temp, hp_cop_fixed = hp_user, spray_air_temp = spray_air_temp))
  class(res) <- c("swe_energy", "list")
  res
}

#' @export
print.swe_energy <- function(x, ...) {
  cat("SWE energy balance per batch (", format(x$inputs$ext_temp), " degC, ", format(x$inputs$ext_pres),
      " bar; heat: ", x$inputs$heat_source, ")\n", sep = "")
  d <- x$duties
  cols <- c("thermal_kWh", "electric_kWh", "fuel_kWh", "co2e_kg")
  d[, cols] <- round(d[, cols], 3)
  print(d[, c("unit", cols)], row.names = FALSE)
  cat(sprintf("\nWater %.1f kg/batch; heat recovered %.2f kWh; water removed %.1f kg\n",
              x$water[["water_kg"]], x$totals[["heat_recovered_kWh"]], x$totals[["water_removed_kg"]]))
  cat(sprintf("Total: %.2f kWh electricity, %.2f kWh fuel, %.2f kg CO2e\n",
              x$totals[["electric_kWh"]], x$totals[["fuel_kWh"]], x$totals[["co2e_kg"]]))
  if (!is.null(x$per_kg)) cat(sprintf("Per kg extract: %.2f kWh final energy, %.3f kg CO2e\n",
                                      x$per_kg[["final_kWh"]], x$per_kg[["co2e_kg"]]))
  hp <- x$heat_pump
  if (!is.null(hp) && nrow(hp))
    cat("Heat pump COP:", paste(sprintf("%s %s (Carnot %.2f at %g degC)", hp$unit,
                                         ifelse(is.finite(hp$cop), sprintf("%.2f", hp$cop), "resistance heating"),
                                         hp$cop_carnot, hp$sink_temp), collapse = "; "), "\n")
  invisible(x)
}

#' @title Convert an SWE energy balance into calcom() utility inputs
#'
#' @description Turns a \code{\link{swe_energy}} result into the \code{cut} vector expected by
#' \code{\link{calcom}} for a subcritical water extraction (\code{comode = "swe"}), so that the Cost of
#' Utilities comes from the energy model instead of typed power ratings. The SWE counterpart of
#' \code{\link{sfe_energy_to_cut}}.
#'
#' @param en A \code{\link{swe_energy}} result.
#' @param pr_kwh Electricity price (USD/kWh).
#' @param pr_fuel Fuel price (USD per kWh of fuel). Required when the energy model uses a fuel heat
#' source; fuel energy is converted into \strong{electricity-equivalent} kWh (\code{fuel_kWh * pr_fuel /
#' pr_kwh}) because \code{calcom} prices all utilities at \code{pr_kwh}.
#' @param time Extraction time (min) of the energy balance; defaults to the one stored in \code{en}.
#' @param cut Optional existing \code{cut} vector whose other entries (e.g. milling \code{pw_com}/\code{cap_com},
#' raw-material drying \code{pw_dry}/\code{cap_dry}, \code{pw_aux}) are kept; the entries computed here replace theirs.
#'
#' @details In SWE mode \code{calcom} computes the main power use as \code{pw_main x extraction time x cycles}
#' and the evaporation power as \code{pw_evap x water used / cap_evap}, where the water used is the main
#' solvent per batch (flow x extraction time) times the cycles. Accordingly:
#' \itemize{
#'   \item \code{pw_main} (kW) = electricity-equivalent energy of the extraction loop (water pump, heater,
#'   extract cooler, base load) per batch / extraction hours;
#'   \item \code{pw_evap} (kWh per kg of water passed, with \code{cap_evap = 1}) = electricity-equivalent
#'   energy of the whole water removal (reverse osmosis, evaporation and product drying) per batch / water
#'   per batch. \code{calcom} has no separate product-drying input (its \code{pw_dry} is raw-material
#'   drying), so product drying is included here.
#' }
#' Both scale with the water used, as the energy does, so a different extraction time with the same flow
#' is represented correctly; re-run \code{swe_energy} when the temperature, the heat recovery or the target
#' concentrations change.
#'
#' @return A named \code{numeric} vector for the \code{cut} argument of \code{\link{calcom}}.
#' @export
#'
#' @examples
#' # Todd & Baroutian (2017) SWE plant (see swe_energy()), natural-gas heating with an 80 % boiler;
#' # electricity NZ$0.60/kWh (their Table 4); the fuel price is illustrative
#' en <- swe_energy(ext_temp = 125, ext_pres = 100, flow = 20202, time = 30, load_kg = 505.05,
#'                  yield_pct = 2.5, hx_eff = 0, evap = "none", dryer = "none",
#'                  heat_source = "natural_gas", eff = list(boiler = 0.8))
#' swe_energy_to_cut(en, pr_kwh = 0.60, pr_fuel = 0.05)
#'
#' @seealso \code{\link{swe_energy}}, \code{\link{sfe_energy_to_cut}}, \code{\link{calcom}}
swe_energy_to_cut <- function(en, pr_kwh, pr_fuel = NULL, time = NULL, cut = NULL) {
  if (!inherits(en, "swe_energy")) stop("'en' must be the output of swe_energy()!")
  if (!is.numeric(pr_kwh) || length(pr_kwh) != 1 || !is.finite(pr_kwh) || pr_kwh <= 0) stop("'pr_kwh' must be a positive number!")
  if (is.null(time)) time <- en$inputs$time
  if (is.null(time) || !is.finite(time) || time <= 0) stop("The extraction time is unknown: give 'time' (min).")
  d <- en$duties
  if (any(d$fuel_kWh > 0) && is.null(pr_fuel)) stop("The energy model uses fuel heating: give 'pr_fuel' (USD per kWh fuel).")
  fuel_fac <- if (is.null(pr_fuel)) 0 else pr_fuel / pr_kwh
  eq <- d$electric_kWh + d$fuel_kWh * fuel_fac                          # electricity-equivalent kWh
  wr <- d$group %in% c("Water removal", "Drying")
  out <- c(pw_main = sum(eq[!wr]) / (time / 60), pr_kwh = pr_kwh)
  if (any(wr)) out <- c(out, pw_evap = sum(eq[wr]) / en$inputs$water_kg, cap_evap = 1)
  if (!is.null(cut)) {
    keep <- cut[setdiff(names(cut), names(out))]
    out <- c(out, keep)
  }
  out
}
