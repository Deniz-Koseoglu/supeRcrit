# SWE energy balance: IAPWS-95 enthalpies, heat recovery, water removal and calcom() utilities (R/swe_energy.R)

test_that("IAPWS-95 enthalpy reproduces the Wagner-Pruss verification values and steam tables", {
  # Wagner & Pruss (2002) Table 6.6: T = 500 K, rho = 838.025 kg/m3
  d <- 838.025 / 322; tau <- 647.096 / 500
  expect_equal(.h2o_phi0_t(tau), 0.904611106e1, tolerance = 1e-8)
  expect_equal(.h2o_phir_t(d, tau), -0.581403435e1, tolerance = 1e-8)
  # liquid enthalpies (kJ/kg): 25 degC / 1 atm = 104.92; IAPWS-IF97 verification points (300 K and 500 K at 3 MPa,
  # 115.331 and 975.542) agree with IAPWS-95 to the IF97 consistency (< 0.05 kJ/kg)
  expect_lt(abs(.h2o_liq(25, 1.01325)[["h"]] - 104.92), 0.01)
  expect_lt(abs(.h2o_liq(26.85, 30)[["h"]] - 115.331), 0.05)
  expect_lt(abs(.h2o_liq(226.85, 30)[["h"]] - 975.542), 0.05)
  # latent heat of evaporation: 2256.4 kJ/kg at 100 degC, 2202.1 kJ/kg at 120 degC (steam tables)
  s100 <- .h2o_sat(100)
  expect_lt(abs(s100[["h_fg"]] - 2256.4), 0.5)
  expect_lt(abs(s100[["psat_bar"]] - 1.0142), 1e-3)
  expect_lt(abs(.h2o_sat(120)[["h_fg"]] - 2202.1), 0.5)
  # inverse T(h) at constant pressure
  expect_equal(.h2o_T_at_h(50, .h2o_liq(150, 50)[["h"]]), 150, tolerance = 1e-4)
})

test_that("sensible heat of the water, pump work and feed-effluent heat recovery", {
  base <- function(...) swe_energy(ext_temp = 150, ext_pres = 50, inlet_temp = 20, water_kg = 100,
                                   evap = "none", dryer = "none", cool_temp = NA, ...)
  e0 <- base(hx_eff = 0)
  d0 <- e0$duties
  heat0 <- d0$thermal_kWh[d0$unit == "Water heater"]
  # IAPWS-95 enthalpy rise vs a mean cp of ~4.23 kJ/(kg K) between 20 and 150 degC (within 1%)
  dh <- .h2o_liq(150, 50)[["h"]] - .h2o_liq(20, 1.01325)[["h"]]
  expect_equal(dh, 4.23 * 130, tolerance = 0.01)
  # pump: (P - Patm) v / eta_pump; its losses heat the water, so heater + pump work = m dh
  wp <- (50 - 1.01325) * 100 / .h2o_liq(20, 1.01325)[["rho"]] / 0.65
  expect_equal(d0$electric_kWh[d0$unit == "Water pump"], 100 * wp / 3600 / 0.92, tolerance = 1e-10)
  expect_equal(heat0 + 100 * wp / 3600, 100 * dh / 3600, tolerance = 1e-10)
  expect_equal(d0$electric_kWh[d0$unit == "Water heater"], heat0 / 0.98)   # electric heater efficiency
  # heat recovery: Q_heat = (1 - eps) Q_max, recovered = eps Q_max
  for (eps in c(0.5, 0.8)) {
    e <- base(hx_eff = eps)
    expect_equal(e$duties$thermal_kWh[e$duties$unit == "Water heater"], (1 - eps) * heat0, tolerance = 1e-10)
    expect_equal(e$totals[["heat_recovered_kWh"]], eps * heat0, tolerance = 1e-10)
  }
  # the effluent leaving the exchanger is cooled to 40 degC with cooling water
  ec <- swe_energy(ext_temp = 150, ext_pres = 50, water_kg = 100, evap = "none", dryer = "none", hx_eff = 0.5)
  st <- ec$states
  qc <- ec$duties$thermal_kWh[ec$duties$unit == "Extract cooler"]
  expect_equal(qc, 100 * (st$h[st$state == "Effluent after cooler"] - st$h[st$state == "Effluent after heat exchanger"]) / 3600)
  expect_equal(ec$duties$electric_kWh[ec$duties$unit == "Extract cooler"], -qc * 0.02)
  # water must be liquid
  expect_error(swe_energy(ext_temp = 250, ext_pres = 20, water_kg = 10, evap = "none", dryer = "none"), "saturation")
})

test_that("evaporation: latent heat, number of effects, MVR and RO; the mass balance closes", {
  run <- function(...) swe_energy(ext_temp = 120, ext_pres = 20, water_kg = 200, extract_kg = 4, ...)
  e1 <- run(evap = "single", dryer = "none")
  E <- 200 + 4 - 4 / 0.40                                                 # water evaporated to 40% solids
  q1 <- e1$duties$thermal_kWh[e1$duties$group == "Water removal"]
  expect_equal(e1$mass$mass_kg[e1$mass$stream == "Water evaporated"], E)
  expect_equal(q1, E / 0.85 * .h2o_sat(120)[["h_fg"]] / 3600)
  # N effects divide the steam (economy x N)
  e3 <- run(evap = "multi", effects = 3, dryer = "none")
  e5 <- run(evap = "multi", effects = 5, dryer = "none")
  expect_equal(e3$duties$thermal_kWh[e3$duties$group == "Water removal"], q1 / 3)
  expect_equal(e5$duties$thermal_kWh[e5$duties$group == "Water removal"], q1 / 5)
  # MVR: electricity only, kWh per tonne evaporated
  em <- run(evap = "mvr", mvr_kwh_t = 15, dryer = "none")
  expect_equal(em$duties$electric_kWh[em$duties$group == "Water removal"], E * 15 / 1000)
  expect_true(is.na(em$duties$thermal_kWh[em$duties$group == "Water removal"]))
  expect_lt(em$totals[["water_removal_final_kWh"]], e3$totals[["water_removal_final_kWh"]] / 10)
  # RO pre-concentration to 20% removes most of the water at a few kWh/m3; evaporation takes the rest
  er <- run(ro = TRUE, ro_conc = 20, ro_kwh_m3 = 6, evap = "multi", dryer = "none")
  perm <- 204 - 4 / 0.2
  expect_equal(er$duties$electric_kWh[er$duties$unit == "Reverse osmosis"], perm / 1000 * 6)
  expect_equal(er$mass$mass_kg[er$mass$stream == "Water evaporated"], 4 / 0.2 - 4 / 0.4)
  # spray / freeze drying to 5% moisture; water balance: fed = removed + water left in the product
  es <- run(evap = "multi", dryer = "spray")
  D <- 4 / 0.4 - 4 / 0.95
  sp <- es$duties[es$duties$unit == "Spray dryer", ]
  expect_equal(sp$thermal_kWh, D * 4.7 / 3.6)
  expect_equal(sp$electric_kWh, D * 4.7 / 3.6 / 0.98 + D * 0.05)
  ef <- run(evap = "multi", dryer = "freeze", freeze_kwh_kg = 4)
  expect_equal(ef$duties$electric_kWh[ef$duties$unit == "Freeze dryer"], D * 4)
  for (e in list(es, ef, er)) {
    prod <- e$mass[e$mass$stream == "Product", ]
    expect_equal(200, e$totals[["water_removed_kg"]] + prod$mass_kg - 4, tolerance = 1e-10)
  }
  expect_equal(es$mass$solids_pct[es$mass$stream == "Product"], 95)
  # fuel heating: boiler efficiency and fuel emission factor
  eg <- run(evap = "single", dryer = "none", heat_source = "natural_gas", grid_ef = 0.4)
  w <- eg$duties[eg$duties$group == "Water removal", ]
  expect_equal(w$fuel_kWh, q1 / 0.9)
  expect_equal(w$co2e_kg, q1 / 0.9 * 0.202)
  expect_equal(eg$totals[["co2e_kg"]], sum(eg$duties$co2e_kg))
  expect_equal(eg$per_kg[["final_kWh"]], eg$totals[["final_kWh"]] / 4)
  expect_error(swe_energy(water_kg = 100), "extract solids")
  expect_error(swe_energy(water_kg = 100, extract_kg = 1, eff = list(dryer = 0.5)), "Unknown efficiency")
})

test_that("water per batch from flow x time or water-to-feed ratio; residence time", {
  a <- swe_energy(flow = 60, time = 90, load_kg = 5, yield_pct = 10, volex = 20, porosity = 0.4)
  expect_equal(a$water[["water_kg"]], 90)
  expect_equal(a$water[["water_per_kg_feed"]], 18)
  expect_equal(a$water[["residence_min"]], 0.4 * 20 / 1000 * .h2o_liq(150, 50)[["rho"]] / 60 * 60)
  b <- swe_energy(wf_ratio = 15, load_kg = 4, extract_kg = 0.4)
  expect_equal(b$water[["water_kg"]], 60)
  expect_error(swe_energy(extract_kg = 1), "water per batch")
})

test_that("swe_energy_to_cut gives calcom (SWE) utility inputs that reproduce the energy model", {
  en <- swe_energy(ext_temp = 160, ext_pres = 40, flow = 72, time = 60, load_kg = 6, yield_pct = 25, base_kw = 1)
  cut <- swe_energy_to_cut(en, pr_kwh = 0.13, cut = c(pw_com = 1, cap_com = 20, pw_main = 999, pw_evap = 5))
  d <- en$duties
  wr <- d$group %in% c("Water removal", "Drying")
  expect_equal(cut[["pw_main"]] * 1, sum(d$electric_kWh[!wr]))            # kW x 1 h = kWh/batch
  expect_equal(cut[["pw_evap"]] * 72, sum(d$electric_kWh[wr]))            # kWh per kg water x water per batch
  expect_equal(cut[["cap_evap"]], 1)
  expect_equal(cut[["pw_com"]], 1)                                        # kept from 'cut'
  # round trip: calcom in SWE mode with the same water flow (72 kg/h = 1200 g/min) and extraction time
  args <- list(input = c(time = 60, yield = 25),
               gen = c(volex = 20, load = 6, pres = 40, temp = 160, flow = 1200, extime = 30, pr_sale = 40),
               crm = c(bh = 100, id = 15, pr_mat = 0.5, pr_msol = 0.002),
               cut = cut, col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
               fci = c(capex = 150000), comode = "swe", mass_flow = TRUE, draw = FALSE)
  sink(nullfile()); r <- do.call(calcom, args); sink()
  so <- r$simple_output; out <- r$output
  getp <- function(p) out[out$parameter == p, 4]
  expect_equal(getp("msol_req"), 72 * so$monthly_cycles)                  # water per month
  expect_equal(getp("pwm_req"), sum(d$electric_kWh[!wr]) * so$monthly_cycles)
  expect_equal(getp("pwevap_req"), sum(d$electric_kWh[wr]) * so$monthly_cycles)
  # fuel heating needs a fuel price; it is then priced as electricity-equivalent kWh
  eg <- swe_energy(ext_temp = 160, ext_pres = 40, flow = 72, time = 60, load_kg = 6, yield_pct = 25, heat_source = "natural_gas")
  expect_error(swe_energy_to_cut(eg, 0.13), "pr_fuel")
  cg <- swe_energy_to_cut(eg, 0.13, pr_fuel = 0.065)
  g <- eg$duties; gw <- g$group %in% c("Water removal", "Drying")
  expect_equal(cg[["pw_main"]], sum(g$electric_kWh[!gw]) + 0.5 * sum(g$fuel_kWh[!gw]))
  expect_equal(cg[["pw_evap"]] * 72, sum(g$electric_kWh[gw]) + 0.5 * sum(g$fuel_kWh[gw]))
  expect_error(swe_energy_to_cut(list(), 0.13), "swe_energy")
  # no water removal: pw_evap is not touched
  en0 <- swe_energy(flow = 72, time = 60, evap = "none", dryer = "none")
  expect_false("pw_evap" %in% names(swe_energy_to_cut(en0, 0.13)))
})

test_that("saturation properties work below 100 degC (liquid root of IAPWS-95; CoolProp reference values)", {
  # CoolProp 6 (IAPWS-95): psat (bar), h_liq, h_vap, h_fg (kJ/kg)
  ref <- data.frame(T = c(60, 80, 100, 150, 250),
                    psat = c(0.19946, 0.47414, 1.01418, 4.76165, 39.76175),
                    hl = c(251.180, 335.012, 419.166, 632.179, 1085.767),
                    hv = c(2608.835, 2643.016, 2675.570, 2745.925, 2800.933),
                    hfg = c(2357.655, 2308.004, 2256.404, 2113.746, 1715.166))
  for (i in seq_len(nrow(ref))) {
    s <- .h2o_sat(ref$T[i])
    expect_lt(abs(s[["h_fg"]] - ref$hfg[i]), 0.01)
    expect_lt(abs(s[["h_liq"]] - ref$hl[i]), 0.01)
    expect_lt(abs(s[["h_vap"]] - ref$hv[i]), 0.01)
    expect_lt(abs(s[["psat_bar"]] / ref$psat[i] - 1), 1e-4)            # Wagner-Pruss ancillary vapour pressure
  }
  expect_equal(.h2o_sat(80)[["h_fg"]], 2308.0, tolerance = 1e-4)
  expect_equal(.h2o_sat(50)[["h_fg"]], 2381.95, tolerance = 1e-5)
  # vacuum-evaporator heating vapour (Hackett 2018: effects at 82/68/57 degC) is accepted
  e80 <- swe_energy(ext_temp = 150, ext_pres = 50, water_kg = 1000, extract_kg = 20, evap = "single", steam_temp = 80, dryer = "none")
  E <- 1000 + 20 - 20 / 0.4
  expect_equal(e80$duties$thermal_kWh[e80$duties$group == "Water removal"], E / 0.85 * .h2o_sat(80)[["h_fg"]] / 3600)
  expect_no_error(swe_energy(ext_temp = 150, ext_pres = 50, water_kg = 1000, extract_kg = 20, evap = "multi", steam_temp = 50,
                             dryer = "none"))
})

test_that("multiple-effect evaporator with thermal vapour recompression (TVR)", {
  run <- function(...) swe_energy(ext_temp = 150, ext_pres = 50, flow = 60, time = 60, load_kg = 5, yield_pct = 20,
                                  dryer = "none", ...)
  m <- run(evap = "multi", effects = 3, economy = 0.85)
  t2 <- run(evap = "tvr", effects = 3, economy = 0.85, tvr_gain = 2)
  E <- t2$mass$mass_kg[t2$mass$stream == "Water evaporated"]
  wr <- function(e) e$duties$thermal_kWh[e$duties$group == "Water removal"]
  # steam = E / (g_TVR e N) = E / 5.1 (Hackett 2018: TVR roughly doubles the economy of a triple effect; SE 4-8)
  expect_equal(t2$totals[["steam_kg"]], E / 5.1)
  expect_equal(t2$inputs$steam_economy, 5.1)
  expect_equal(wr(t2), E / 5.1 * .h2o_sat(120)[["h_fg"]] / 3600)
  expect_equal(wr(t2), wr(m) * 2.55 / 5.1)                               # duty scales as 2.55 / SE
  expect_identical(t2$duties$unit[t2$duties$group == "Water removal"], "Multiple-effect evaporator with TVR")
  # tvr_gain = 1 reproduces the plain multiple-effect evaporator; an overall steam economy overrides e x N
  expect_equal(wr(run(evap = "tvr", tvr_gain = 1)), wr(m))
  expect_equal(wr(run(evap = "tvr", steam_economy = 7.7)), E / 7.7 * .h2o_sat(120)[["h_fg"]] / 3600)   # Tetra Pak 3-effect + TVR
  expect_equal(wr(run(evap = "multi", steam_economy = 2.55)), wr(m))
  expect_error(run(evap = "tvr", tvr_gain = 5), "tvr_gain")
  expect_error(run(evap = "tvr", tvr_gain = 0.9), "tvr_gain")
  expect_error(run(evap = "tvr", steam_economy = 20), "steam_economy")
  expect_true(is.na(run(evap = "mvr")$inputs$steam_economy))
})

test_that("heat pump: COP from a Carnot fraction of the duty temperatures, supply-temperature limit, fixed-COP warnings", {
  hp <- function(Tx, ...) swe_energy(ext_temp = Tx, ext_pres = 60, water_kg = 100, evap = "none", dryer = "none",
                                     hx_eff = 0, cool_temp = NA, heat_source = "heat_pump", ...)
  carnot <- function(T, Ts = 20) (T + 273.15) / (T - Ts)
  # 150 degC sink, 20 degC source, eta_II = 0.5: COP 1.63 (Carnot 3.25)
  e <- hp(150)
  q <- e$duties$thermal_kWh[e$duties$unit == "Water heater"]
  expect_equal(e$heat_pump$cop_carnot, carnot(150))
  expect_equal(e$heat_pump$cop, 0.5 * carnot(150))
  expect_equal(e$duties$electric_kWh[e$duties$unit == "Water heater"], q / (0.5 * carnot(150)))
  expect_equal(round(0.5 * carnot(c(120, 150, 180)), 2), c(1.97, 1.63, 1.42))
  # second-law efficiency and source temperature are inputs (a warmer waste-heat source raises the COP)
  e2 <- hp(150, eff = list(heat_pump_eta = 0.6), hp_source_temp = 60)
  expect_equal(e2$heat_pump$cop, 0.6 * carnot(150, 60))
  expect_error(hp(150, hp_source_temp = 160), "colder than the heat sink")
  expect_error(hp(150, eff = list(heat_pump_eta = 1.2)), "at most 1")
  # above hp_max_temp (160 degC) the heat pump heats to 160 degC, electric resistance heating does the rest
  w <- NULL
  e3 <- withCallingHandlers(hp(200), warning = function(cnd) { w <<- c(w, conditionMessage(cnd)); invokeRestart("muffleWarning") })
  expect_match(paste(w, collapse = " "), "supply limit")
  h160 <- .h2o_liq(160, 60)[["h"]]; hc <- e3$states$h[e3$states$state == "Feed after heat exchanger"]
  q3 <- e3$duties$thermal_kWh[e3$duties$unit == "Water heater"]
  qhp <- 100 * (h160 - hc) / 3600
  expect_equal(e3$duties$electric_kWh[e3$duties$unit == "Water heater"], qhp / (0.5 * carnot(160)) + (q3 - qhp) / 0.98)
  expect_equal(e3$heat_pump$hp_share, qhp / q3)
  # the spray dryer (200 degC air by default) is beyond the heat pump: resistance heating
  sp <- suppressWarnings(swe_energy(ext_temp = 120, ext_pres = 20, water_kg = 200, extract_kg = 4, heat_source = "heat_pump",
                                    evap = "none", dryer = "spray"))
  D <- 204 - 4 / 0.95
  expect_equal(sp$duties$electric_kWh[sp$duties$unit == "Spray dryer"], D * 4.7 / 3.6 / 0.98 + D * 0.05)
  expect_true(is.na(sp$heat_pump$cop[sp$heat_pump$unit == "Spray dryer"]))
  # a fixed COP (former interface) is still applied to every duty, with a warning beyond the Carnot limit
  w <- NULL
  e4 <- withCallingHandlers(hp(250, eff = list(heat_pump_cop = 3)),
                            warning = function(cnd) { w <<- c(w, conditionMessage(cnd)); invokeRestart("muffleWarning") })
  expect_true(any(grepl("Carnot limit", w)) && any(grepl("supply temperature of industrial heat pumps", w)))
  expect_equal(e4$duties$electric_kWh[e4$duties$unit == "Water heater"], e4$duties$thermal_kWh[e4$duties$unit == "Water heater"] / 3)
  expect_no_warning(hp(100, eff = list(heat_pump_cop = 3)))              # Carnot 4.66 at 100 degC
  expect_null(swe_energy(water_kg = 100, evap = "none", dryer = "none")$heat_pump)
})

test_that("literature check: heater duty of the Todd & Baroutian (2017) SWE plant", {
  # J. Clean. Prod. 158:349-358, Sec. 2.1.1: 125 degC, 100 bar, 30-min batches, 7920 cycles/y, water-to-dry-feed 20,
  # 2.5 % yield, 100 t/y extract -> 505.05 kg dry feed and 10101 kg water per batch (20202 kg/h over 30 min).
  # No heat integration and no water removal (product separated by decantation). Table 5: heating/cooling 355.0 MJ/kg.
  en <- swe_energy(ext_temp = 125, ext_pres = 100, inlet_temp = 20, flow = 20202, time = 30, load_kg = 505.05,
                   yield_pct = 2.5, hx_eff = 0, evap = "none", dryer = "none")
  ext <- 505.05 * 0.025
  heat_mj_kg <- en$duties$thermal_kWh[en$duties$unit == "Water heater"] * 3.6 / ext
  expect_equal(heat_mj_kg, 346.1, tolerance = 1e-3)
  expect_lt(abs(heat_mj_kg / 355.0 - 1), 0.03)                          # -2.5 % from Todd & Baroutian (2017), Table 5
  # the IAPWS-95 enthalpy rise of the water itself (pump work included): 358.3 MJ/kg (+0.9 %)
  dh <- .h2o_liq(125, 100)[["h"]] - .h2o_liq(20, 1.01325)[["h"]]
  expect_equal(10101 * dh / 1000 / ext, 358.3, tolerance = 1e-3)
  expect_equal(en$water[["water_per_kg_feed"]], 20, tolerance = 1e-4)
  expect_equal(en$per_kg[["water_kg"]], 800, tolerance = 1e-4)          # kg water per kg extract
  # the paper's extraction electricity (152.6 kW) is not reproduced by a pump calculation: ~93 kW over 30 min
  expect_equal(en$duties$electric_kWh[en$duties$unit == "Water pump"] / 0.5, 93.06, tolerance = 1e-3)
})
