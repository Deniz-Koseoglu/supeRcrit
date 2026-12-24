# SFE energy & carbon footprint (R/sfe_energy.R)
#
# Reference values: NIST Chemistry WebBook, Thermophysical Properties of Fluid Systems (CO2,
# Span-Wagner EoS, default IIR reference state), retrieved 2026-12. Only differences are compared
# because the package datum (ideal gas h = 0 at 298.15 K) differs from NIST's.
#   state (bar, C)   rho (kg/m3)  h (kJ/kg)  s (kJ/kg/K)  phase
#   50, 40           113.052      467.126    1.92002      vapour
#   50, 5            907.430      211.025    1.03401      liquid
#   50, 0            940.517      198.534    0.988694     liquid
#   300, 0           1054.33      194.020    0.881136     liquid
#   300, 20          984.717      231.616    1.01395      liquid
#   300, 30          947.983      250.756    1.07815      liquid
#   300, 40          909.888      270.168    1.14115      supercritical
# Saturation at 50 bar: T = 14.2839 C, rho' = 827.316, rho'' = 156.673.

test_that("co2_props reproduces NIST densities and enthalpy/entropy differences", {
  P <- c(50, 50, 50, 300, 300, 300, 300)
  T <- c(40, 5, 0, 0, 20, 30, 40)
  nist <- data.frame(rho = c(113.052, 907.430, 940.517, 1054.33, 984.717, 947.983, 909.888),
                     h = c(467.126, 211.025, 198.534, 194.020, 231.616, 250.756, 270.168),
                     s = c(1.92002, 1.03401, 0.988694, 0.881136, 1.01395, 1.07815, 1.14115))
  p <- co2_props(P, T)
  expect_equal(p$rho, nist$rho, tolerance = 1e-4)                         # relative, < 0.01%
  expect_lt(max(abs((p$h - p$h[1]) - (nist$h - nist$h[1]))), 0.01)       # kJ/kg (observed < 0.001)
  expect_lt(max(abs((p$s - p$s[1]) - (nist$s - nist$s[1]))), 1e-4)       # kJ/kg/K
  expect_equal(p$phase, c("gas", "liquid", "liquid", "liquid", "liquid", "liquid", "supercritical"))
  # branch selection either side of saturation at 50 bar (Tsat = 14.28 C)
  expect_gt(co2_props(50, 14.0)$rho, 820); expect_lt(co2_props(50, 14.6)$rho, 160)
  # identical to swdens() in the supercritical region
  for (st in list(c(300, 40), c(150, 60), c(100, 35))) {
    sw <- swdens(st[1], st[2])
    cp <- co2_props(st[1], st[2])
    expect_equal(cp$rho, sw[["rho"]], tolerance = 1e-8)
    expect_equal(cp$h, sw[["ent"]], tolerance = 1e-8)
  }
  # low-pressure ideal-gas limit vs JANAF: H(400 K) - H(300 K) = 4.003 - 0.067 kJ/mol = 89.43 kJ/kg
  dh <- diff(co2_props(c(0.01, 0.01), c(26.85, 126.85))$h)
  expect_equal(dh, (4.003 - 0.067) / 0.0440098, tolerance = 2e-3)
})

test_that("isentropic pump work matches NIST interpolation", {
  # 50 bar / 5 C liquid (s = 1.03401) compressed to 300 bar: NIST s lies between 20 C (1.01395,
  # h 231.616) and 30 C (1.07815, h 250.756) -> linear interpolation h2s = 237.60, w_s = 26.57 kJ/kg
  # (linear interpolation over 10 K is itself good to ~0.1 kJ/kg).
  s1 <- co2_props(50, 5)
  T2 <- supeRcrit:::.co2_T_at(300, s1$s, "s")
  ws <- co2_props(300, T2)$h - s1$h
  expect_equal(ws, 237.597 - 211.025, tolerance = 0.3 / 26.6)
  expect_equal(T2, 20 + 10 * (1.03401 - 1.01395) / (1.07815 - 1.01395), tolerance = 0.3 / 23)
})

test_that("duties close the cycle energy balance and totals equal the sum of parts", {
  en <- sfe_energy(ext_pres = 300, ext_temp = 40, sep_pres = 50, sep_temp = 40, flow = 100, time = 120,
                   cond_temp = 5, extract_kg = 2, grid_ef = 0.5, makeup_ef = 1, loss_frac = 0.01,
                   eff = list(pump = 0.65, motor = 1, electric_heater = 1, chiller_cop = 3))
  d <- en$duties
  m <- 200                                                       # kg CO2 per batch
  # hand check with NIST enthalpies (kJ/kg): separator 467.126 - 270.168 = 196.958
  expect_equal(d$thermal_kWh[d$unit == "Separator"], m * 196.958 / 3600, tolerance = 1e-4)
  # condenser 211.025 - 467.126 = -256.101 kJ/kg; chiller electricity = |Q| / COP
  qc <- d$thermal_kWh[d$unit == "Condenser / sub-cooler"]
  expect_equal(qc, -m * 256.101 / 3600, tolerance = 1e-4)
  expect_equal(d$electric_kWh[d$unit == "Condenser / sub-cooler"], -qc / 3)
  # first law over the closed CO2 loop: heat in + shaft work = heat out
  w <- d$electric_kWh[d$unit == "CO2 pump"]                      # motor eff = 1 -> shaft work
  q <- sum(d$thermal_kWh, na.rm = TRUE)
  expect_equal(q + w, 0, tolerance = 1e-6)
  # totals and per-kg values are the sum of the parts
  expect_equal(en$totals[["electric_kWh"]], sum(d$electric_kWh))
  expect_equal(en$totals[["final_kWh"]], sum(d$electric_kWh) + sum(d$fuel_kWh))
  expect_equal(en$totals[["co2e_kg"]], sum(d$electric_kWh) * 0.5 + 0.01 * m * 1)
  expect_equal(en$per_kg[["co2e_kg"]], en$totals[["co2e_kg"]] / 2)
  expect_s3_class(en$plot, "ggplot")
})

test_that("compressor, fuel heating, drying, evaporation and multi-stage separation", {
  en <- sfe_energy(flow = 100, time = 120, sep_pres = c(90, 50), sep_temp = c(50, 40), recycle = "compressor",
                   comp_stages = 2, heat_source = "natural_gas", grid_ef = "TR", extract_kg = 1.5,
                   cosolvent_kg = 5, dry = c(feed_kg = 60, moist_in = 12, moist_out = 8), volex = 30)
  d <- en$duties
  expect_true(all(c("Separator 1", "Separator 2", "Intercooler 1", "CO2 compressor", "Co-solvent evaporator",
                    "Biomass dryer") %in% d$unit))
  # separator duties telescope: sum = h(50 bar, 40 C) - h(300 bar, 40 C) per kg processed
  qs <- sum(d$thermal_kWh[grepl("^Separator", d$unit)])
  expect_equal(qs, en$co2[["processed"]] * diff(co2_props(c(300, 50), c(40, 40))$h) / 3600, tolerance = 1e-8)
  # natural gas: fuel = heat / 0.9, CO2e = fuel x 0.202
  sep1 <- d[d$unit == "Separator 1", ]
  expect_equal(sep1$fuel_kWh, sep1$thermal_kWh / 0.9)
  expect_equal(sep1$co2e_kg, sep1$fuel_kWh * 0.202)
  # drying: 60 kg at 12% -> 8% removes 60 x (1 - 0.88/0.92) = 2.6087 kg water
  expect_equal(en$inputs$water_removed_kg, 60 * (1 - 0.88 / 0.92))
  expect_equal(d$thermal_kWh[d$unit == "Biomass dryer"], 2.6087 * 2400 / 3600 / 0.5, tolerance = 1e-4)
  # vessel fill and vent (calcom basis: rho at vent pressure / separator temperature x volume)
  expect_equal(en$co2[["vented"]], co2_props(50, 40)$rho * 30 / 1000)
  expect_equal(en$co2[["makeup"]], en$co2[["vented"]] + 0.01 * 200)
  expect_equal(en$totals[["co2e_kg"]], sum(d$co2e_kg))
  expect_error(sfe_energy(flow = 100), "co2_mass")
  expect_error(sfe_energy(co2_mass = 10, eff = list(pumpp = 0.5)), "Unknown efficiency")
})

test_that("sfe_energy_to_cut gives calcom utility inputs that reproduce the energy model", {
  en <- sfe_energy(flow = 100, time = 120, extract_kg = 1.5, load_kg = 55, cosolvent_kg = 5,
                   dry = c(feed_kg = 60, moist_in = 12, moist_out = 8))
  cut <- sfe_energy_to_cut(en, pr_kwh = 0.13, cut = c(pw_com = 1, cap_com = 20, pw_main = 999))
  d <- en$duties
  main <- !d$group %in% c("Drying", "Evaporation", "CO2 make-up")
  expect_equal(cut[["pw_main"]] * 2, sum(d$electric_kWh[main]))                 # kW x 2 h = kWh/batch
  expect_equal(cut[["pw_dry"]] * 55, sum(d$electric_kWh[d$group == "Drying"]))
  expect_equal(cut[["pw_evap"]] * 5, sum(d$electric_kWh[d$group == "Evaporation"]))
  expect_equal(cut[["pw_com"]], 1)                                                # kept from 'cut'
  # calcom accepts it and its monthly main power = pw_main x hours x cycles
  args <- list(input = c(time = 120, yield = 2.7),
               gen = c(volex = 30, load = 55, pres = 300, temp = 40, flow = 100000 / 60, extime = 60, pr_sale = 90),
               crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8),
               cut = cut, col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
               fci = c(capex = 150000), mass_flow = TRUE, draw = FALSE)
  sink(nullfile()); r <- do.call(calcom, args); sink()
  so <- r$simple_output
  expect_equal(r$output[r$output$parameter == "pwm_req", 4], cut[["pw_main"]] * 2 * so$monthly_cycles)
  # fuel heating needs a fuel price; it is then priced as electricity-equivalent kWh
  eg <- sfe_energy(flow = 100, time = 120, heat_source = "natural_gas")
  expect_error(sfe_energy_to_cut(eg, 0.13), "pr_fuel")
  cg <- sfe_energy_to_cut(eg, 0.13, pr_fuel = 0.065)
  expect_equal(cg[["pw_main"]] * 2, sum(eg$duties$electric_kWh) + 0.5 * sum(eg$duties$fuel_kWh))
})
