# Tests for SFE transport properties (R/sfe_transport.R) and the scale-up calculator (R/sfe_scaleup.R)

# ---------------------------------------------------------------------------
# CO2 viscosity
# ---------------------------------------------------------------------------
test_that("co2_viscosity reproduces the Fenghour et al. (1998) verification values", {
  # Fenghour, Wakeham & Vesovic (1998) J. Phys. Chem. Ref. Data 27, 31, table of values for
  # computer verification (critical enhancement excluded), T (K), rho (kg/m3) -> eta (uPa s):
  #   300 K,    1.773  -> 15.02
  #   800 K,    0.662  -> 35.09
  #   220 K, 1194.86   -> 269.37
  #   300 K, 1029.27   -> 132.55
  #   800 K,  407.83   -> 48.74
  Tk  <- c(300, 800, 220, 300, 800)
  rho <- c(1.773, 0.662, 1194.86, 1029.27, 407.83)
  ref <- c(15.02, 35.09, 269.37, 132.55, 48.74)
  eta <- co2_viscosity(Tk - 273.15, rho = rho)
  expect_equal(eta, ref, tolerance = 5e-4)
})

test_that("co2_viscosity at SFE conditions agrees with independent reference values", {
  # NIST Chemistry WebBook (CO2, Span-Wagner density / reference viscosity), 40 degC isotherm:
  #   1 bar   -> ~15.7 uPa s (dilute gas)
  #   100 bar -> rho 628.6 kg/m3, ~47.8 uPa s
  expect_equal(co2_viscosity(40, 1), 15.7, tolerance = 0.01)
  expect_equal(co2_viscosity(40, 100), 47.8, tolerance = 0.02)
  # Jokic et al. (2013) Croat. J. Food Sci. Technol. 5, 70 (Vesovic et al. 1990 correlation, Bender density):
  #   40 degC, 400 bar, rho = 957.2 kg/m3 -> 1.07e-4 Pa s
  expect_equal(co2_viscosity(40, rho = 957.2, units = "Pa.s"), 1.07e-4, tolerance = 0.01)
  # vectorised, increasing with pressure along the isotherm
  v <- co2_viscosity(40, c(100, 200, 300, 400))
  expect_length(v, 4)
  expect_true(all(diff(v) > 0))
  expect_true(v[3] > 80 && v[3] < 100)
})

test_that("ethanol viscosity and CO2 + ethanol fluid properties are sensible", {
  # Experimental liquid ethanol viscosity: 1.074 mPa s (25 degC), 0.826 mPa s (40 degC)
  expect_equal(etoh_viscosity(c(25, 40)) * 1000, c(1.074, 0.826), tolerance = 0.015)
  fp0 <- sfe_fluid_props(40, 200)
  fp5 <- sfe_fluid_props(40, 200, etoh_frac = 0.05)
  # NIST: CO2 at 40 degC / 200 bar has rho = 839.8 kg/m3
  expect_equal(fp0$rho, 839.8, tolerance = 0.002)
  expect_equal(fp0$mu, fp0$mu_co2)
  expect_gt(fp5$mu, fp0$mu)                  # ethanol raises the viscosity ...
  expect_lt(fp5$mu / fp0$mu, 1.5)            # ... by 10-30%, not several-fold
  expect_equal(fp5$nu, fp5$mu / fp5$rho)
})

# ---------------------------------------------------------------------------
# Diffusivity
# ---------------------------------------------------------------------------
test_that("diffusivity_sc gives scCO2-typical values for naphthalene", {
  # Naphthalene in CO2 at 40 degC: measured D12 is ~1e-8 m2/s at 150-300 bar
  # (e.g. Iomtev & Tsekhanskaya 1964; Sassiat et al. 1987), decreasing with density.
  d_wc <- diffusivity_sc(40, c(100, 200, 300), formula = "C10H8", rings = c(r6 = 2))
  d_sc <- diffusivity_sc(40, c(100, 200, 300), formula = "C10H8", rings = c(r6 = 2), method = "scheibel")
  expect_equal(d_wc$vb[1], 147.6)            # Le Bas: 10*14.8 + 8*3.7 - 2*15
  expect_true(all(d_wc$D12 > 5e-9 & d_wc$D12 < 3e-8))
  expect_true(all(d_sc$D12 > 5e-9 & d_sc$D12 < 3e-8))
  expect_true(all(diff(d_wc$D12) < 0))
  # Hand-computed Wilke-Chang: 7.4e-8 * sqrt(44.0098) * T / (eta_cP * Vb^0.6) cm2/s
  mu_cp <- co2_viscosity(40, 200, units = "Pa.s") * 1000
  hand <- 7.4e-8 * sqrt(44.0098) * 313.15 / (mu_cp * 147.6^0.6) * 1e-4
  expect_equal(d_wc$D12[2], hand, tolerance = 1e-8)
  # vc route (Tyn-Calus) and explicit vb agree
  expect_equal(diffusivity_sc(40, 200, vc = 413)$vb, 0.285 * 413^1.048)
  # large solutes diffuse slower; ethanol (more viscous solvent) slows diffusion
  tg <- diffusivity_sc(40, 200, formula = "C57H104O6")
  expect_lt(tg$D12, d_wc$D12[2])
  expect_lt(diffusivity_sc(40, 200, vb = 148, etoh_frac = 0.1)$D12, diffusivity_sc(40, 200, vb = 148)$D12)
  expect_error(diffusivity_sc(40, 200), "molar volume")
})

# ---------------------------------------------------------------------------
# Mass-transfer correlations
# ---------------------------------------------------------------------------
test_that("mt_correlation reproduces each Sherwood formula for a hand-computed case", {
  rho <- 900; mu <- 9e-5; D12 <- 1e-8; dp <- 5e-4; u <- 2e-3; eps <- 0.4
  Re <- rho * u * dp / mu          # = 10
  Sc <- mu / (rho * D12)           # = 10
  r <- mt_correlation(40, 300, dp = dp, D12 = D12, u = u, porosity = eps, rho = rho, mu = mu,
                      method = c("tan_liou", "wakao_kaguei", "puiggene", "king", "wilson_geankoplis"))
  expect_equal(r$Re, rep(10, 5))
  expect_equal(r$Sc, rep(10, 5))
  sh_hand <- c(tan_liou = 0.38 * Re^0.83 * Sc^(1/3),
               wakao_kaguei = 2 + 1.1 * Re^0.6 * Sc^(1/3),
               puiggene = 0.206 * Re^0.8 * Sc^(1/3),
               king = 0.2548 * Re^0.5 * Sc^(1/3),
               wilson_geankoplis = 1.09 / eps * Re^(1/3) * Sc^(1/3))
  expect_equal(r$Sh, unname(sh_hand[r$method]))
  expect_equal(r$kf, r$Sh * D12 / dp)
  # flow + diameter route equals the velocity route
  A <- pi * 0.05^2 / 4
  r2 <- mt_correlation(40, 300, dp = dp, D12 = D12, flow = u * rho * A * 3600, D = 0.05,
                       rho = rho, mu = mu, method = "wakao_kaguei")
  expect_equal(r2$Sh, unname(sh_hand["wakao_kaguei"]))
  # mixed convection: needs Gr; is >= forced-only value
  expect_warning(m0 <- mt_correlation(40, 300, dp = dp, D12 = D12, u = u, method = "mixed"), "Grashof")
  expect_true(is.na(m0$Sh))
  m1 <- mt_correlation(40, 300, dp = dp, D12 = D12, u = u, rho = rho, mu = mu, method = "mixed", drho = 5)
  Gr <- 9.80665 * dp^3 * rho * 5 / mu^2
  ShN <- 2 + 0.589 * (Gr * Sc)^0.25 / (1 + (0.469 / Sc)^(9/16))^(4/9)
  expect_equal(m1$Gr, Gr)
  expect_equal(m1$Sh, (sh_hand[["wakao_kaguei"]]^3 + ShN^3)^(1/3))
  expect_gte(m1$Sh, sh_hand[["wakao_kaguei"]])
})

# ---------------------------------------------------------------------------
# Scale-up
# ---------------------------------------------------------------------------
lab_run <- list(V = 0.1, D = 0.03, mass = 0.05, dp = 5e-4, flow = 0.6, time = 180)
lab_oec <- data.frame(time = c(0, 15, 30, 60, 90, 120, 180),
                      yield = c(0, 1.6, 3.0, 5.0, 6.1, 6.7, 7.2))

test_that("constant S/F gives identical yield on the S/F axis and keeps the time", {
  res <- suppressWarnings(sfe_scaleup(lab_run, list(V = 50, HD = 4), criterion = "sf",
                                      temp = 40, pres = 300, curve = lab_oec))
  s <- res$summary
  lab_sf <- lab_run$flow * lab_oec$time / 60 / lab_run$mass
  expect_equal(res$curve$sf, lab_sf)
  # industrial S/F at each industrial time equals the lab S/F at the corresponding point
  ind <- s[s$criterion == "sf", ]
  expect_equal(ind$flow_kg_h * res$curve$time_ind_min / 60 / ind$mass_kg, lab_sf)
  expect_equal(res$curve$time_ind_min, lab_oec$time)     # same time by default
  expect_equal(ind$sf_end, s$sf_end[1])
  expect_equal(ind$time_min, lab_run$time)
  # flow scales with the charge
  expect_equal(ind$flow_kg_h / lab_run$flow, ind$mass_kg / lab_run$mass)
  # a longer industrial time lowers the flow proportionally, S/F unchanged
  res2 <- suppressWarnings(sfe_scaleup(lab_run, list(V = 50, HD = 4), "sf", target_time = 360))
  ind2 <- res2$summary[res2$summary$criterion == "sf", ]
  expect_equal(ind2$flow_kg_h, ind$flow_kg_h / 2)
  expect_equal(ind2$sf_end, ind$sf_end)
})

test_that("x10 volume at constant residence time gives x10 flow", {
  # geometric similarity (no HD given -> lab H/D kept) and same bed density
  # (constant residence at x10 volume raises u by 10^(1/3) = 2.15 -> expected velocity warning)
  expect_warning(res <- sfe_scaleup(list(V = 1, HD = 5, mass = 0.5, dp = 5e-4, flow = 3, time = 120),
                                    list(V = 10), criterion = "residence"), "Superficial velocity")
  s <- res$summary
  ind <- s[s$criterion == "residence", ]
  expect_equal(ind$flow_kg_h, 30)
  expect_equal(ind$tau_min, s$tau_min[1])
  expect_equal(ind$HD_ratio, 1)
  # with same bed density, residence and S/F criteria coincide
  expect_equal(s$flow_kg_h[s$criterion == "sf"], 30)
  # constant velocity: flow scales with cross-section (10^(2/3)) and time with bed length (10^(1/3))
  vel <- s[s$criterion == "velocity", ]
  expect_equal(vel$flow_kg_h, 3 * 10^(2/3))
  expect_equal(vel$u_mm_s, s$u_mm_s[1])
  expect_equal(vel$time_min, 120 * 10^(1/3))
  expect_equal(vel$Re_ratio, 1)
  # parallel vessels multiply the total flow
  res3 <- suppressWarnings(sfe_scaleup(list(V = 1, HD = 5, mass = 0.5, dp = 5e-4, flow = 3, time = 120),
                                       list(V = 10, n_vessels = 3), criterion = "residence"))
  expect_equal(res3$summary$flow_total_kg_h[res3$summary$criterion == "residence"], 90)
})

test_that("pump-capacity, H/D and velocity warnings trigger", {
  res <- suppressWarnings(sfe_scaleup(lab_run, list(V = 100, HD = 4, n_vessels = 2), criterion = "sf",
                                      pump_max = 1000, curve = lab_oec))
  expect_true(any(grepl("exceeds pump capacity", res$warnings)))
  expect_warning(sfe_scaleup(lab_run, list(V = 100, HD = 4, n_vessels = 2), criterion = "velocity",
                             pump_max = 100), "exceeds pump capacity")
  ind <- res$summary[res$summary$chosen, ]
  expect_false(ind$pump_ok)
  # at full pump capacity: t = S/F * M_total / pump_max
  sf_end <- lab_run$flow * lab_run$time / 60 / lab_run$mass
  expect_equal(ind$time_at_pump_min, sf_end * ind$mass_kg * 2 / 1000 * 60)
  expect_equal(res$curve$time_ind_pump_min[nrow(res$curve)], ind$time_at_pump_min)
  expect_true(any(grepl("Superficial velocity changes", res$warnings)))
  # sufficient pump: no pump warning
  ok <- suppressWarnings(sfe_scaleup(lab_run, list(V = 100, HD = 4), "sf", pump_max = 1e4))
  expect_true(ok$summary$pump_ok[ok$summary$chosen])
  expect_false(any(grepl("pump", ok$warnings)))
  # strongly different H/D
  expect_warning(sfe_scaleup(lab_run, list(V = 100, HD = 0.8), "velocity"), "H/D changes")
  # constant velocity with geometric similarity: no velocity warning
  gs <- sfe_scaleup(list(V = 1, HD = 5, mass = 0.5, dp = 5e-4, flow = 3, time = 120), list(V = 10), "velocity")
  expect_length(gs$warnings, 0)
  # print method
  expect_output(print.sfe_scaleup(res), "criterion: sf")
})

test_that("Prado et al. (2012) grape-seed scale-up: S/F criterion reproduces the published pilot flow", {
  # Prado et al. (2012) J. Food Eng. 109, 249, Table 1 (p. 251): lab 290 mL vessel, 280 g at rho_a 966 kg/m3,
  # Hb/db 2.31, Q 0.128e-3 kg/s, S/F 8.4 in 300 min; pilot 5.15 L vessel, 4.677 kg at rho_a 908 kg/m3, Hb/db 5.94,
  # Q 2.14e-3 kg/s (= 7.70 kg/h), S/F 8.21 in 300 min. dp 0.779 mm, true density 1408 kg/m3 (He pycnometry),
  # 313 K, 35 MPa. Total porosity (1 - rho_a/rho_t) 0.32 / 0.36; tRES 11 min at both scales.
  res <- suppressWarnings(sfe_scaleup(
    lab = list(V = 0.290, HD = 2.31, mass = 0.280, bed_density = 966, dp = 7.79e-4, flow = 0.128e-3 * 3600,
               time = 300, solid_density = 1408),
    target = list(V = 5.15, HD = 5.94, mass = 4.677, bed_density = 908), criterion = "sf", temp = 40, pres = 350))
  s <- res$summary
  sf <- s[s$criterion == "sf", ]
  expect_equal(sf$flow_kg_h, 2.14e-3 * 3600, tolerance = 2e-3)           # 7.697 vs 7.70 kg/h
  expect_equal(s$sf_end[1], 8.4, tolerance = 0.03)                         # 8.23 (paper 8.4 +/- 0.3)
  expect_equal(sf$sf_end, 8.21, tolerance = 0.01)
  expect_equal(s$porosity_total[1], 0.32, tolerance = 0.03)                # 0.314
  expect_equal(sf$porosity_total, 0.36, tolerance = 0.03)                  # 0.355
  expect_equal(s$tau_min[1], 11, tolerance = 0.02)                         # 11.1 min (paper 11)
  # pilot tau: the paper's own Table 1 data imply 13.5 min (printed 11); this package gives 13.3 min
  expect_equal(sf$tau_min, 13.33, tolerance = 0.01)
  expect_equal(sf$u_mm_s, 0.27, tolerance = 0.02)                          # paper 0.25 (as printed)
  # the paper's caveats are visible: H/D 2.31 -> 5.94 and a ~4.6-fold velocity change
  expect_true(any(grepl("H/D changes", res$warnings)))
  expect_true(any(grepl("Superficial velocity changes", res$warnings)))
  # pilot bed: negligible pressure drop, far from lift
  expect_lt(sf$dP_bar, 1e-3)
  expect_lt(sf$lift_ratio, 0.05)
})

test_that("solid density at one scale only: residence on the bed porosity at both scales", {
  res <- suppressWarnings(sfe_scaleup(list(V = 1, HD = 5, mass = 0.5, dp = 5e-4, flow = 3, time = 120, porosity = 0.4),
                                      list(V = 10, solid_density = 1300), "residence"))
  s <- res$summary
  # geometric similarity, same porosity basis: Q scales with the bed volume (10x), not 1.54 x 10 (was 46.15 kg/h)
  expect_equal(s$flow_kg_h[s$criterion == "residence"], 30)
  expect_equal(s$tau_min[s$criterion == "residence"], s$tau_min[1])
  expect_true(any(grepl("Solid density given for one scale only", res$notes)))
  expect_false(any(grepl("^Residence time from the total porosity", res$notes)))
})

test_that("sfe_scaleup validates its inputs", {
  expect_error(sfe_scaleup(list(V = 1, mass = 0.5, dp = 5e-4, flow = 3), list(V = 10)), "lab\\$time")
  expect_error(sfe_scaleup(list(V = 1, mass = 0.5, dp = 5e-4, flow = 3, time = 60), list(V = 10)), "HD")
  expect_error(sfe_scaleup(list(V = 1, HD = 4, mass = 2, bed_density = 500, dp = 5e-4, flow = 3, time = 60),
                           list(V = 10)), "does not fit")
})
