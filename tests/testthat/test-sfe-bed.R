# Tests for packed-bed hydraulics (R/sfe_bed.R): IAPWS 2008 water viscosity, Ergun pressure drop,
# bed lift / compaction, residence time and the hydraulics columns of sfe_scaleup()

# ---------------------------------------------------------------------------
# Water viscosity
# ---------------------------------------------------------------------------
test_that("h2o_viscosity reproduces the IAPWS 2008 verification values (mu_2 = 1)", {
  # IAPWS R12-08, Table 4: T (K), rho (kg/m3) -> mu (micro-Pa s)
  Tk  <- c(298.15, 298.15, 373.15, 433.15, 433.15, 873.15, 873.15, 873.15, 1173.15, 1173.15, 1173.15)
  rho <- c(998, 1200, 1000, 1, 1000, 1, 100, 600, 1, 100, 400)
  ref <- c(889.735100, 1437.649467, 307.883622, 14.538324, 217.685358, 32.619287, 35.802262, 77.430195,
           44.217245, 47.640433, 64.154608)
  expect_equal(h2o_viscosity(Tk - 273.15, rho = rho), ref, tolerance = 1e-7)
  expect_equal(h2o_viscosity(25, rho = 998, units = "Pa.s"), 889.7351e-6, tolerance = 1e-7)
})

test_that("h2o_viscosity from pressure follows the liquid and rejects steam", {
  # The release reproduces the ISO/TR 3666 recommended value at 20 degC and 1 atm (1.0016 mPa s) to the digits given
  expect_equal(h2o_viscosity(20, 1.01325), 1001.6, tolerance = 5e-5)
  expect_equal(h2o_viscosity(25, 1.01325), 890.0, tolerance = 1e-3)
  v <- h2o_viscosity(c(50, 100, 150, 200, 250), pres = 50)
  expect_true(all(diff(v) < 0))                       # falls with temperature
  expect_true(v[4] > 130 && v[4] < 140)               # ~135 micro-Pa s at 200 degC
  expect_true(is.na(h2o_viscosity(200, pres = 5)))    # 5 bar < psat(200 degC) = 15.5 bar: steam
})

# ---------------------------------------------------------------------------
# Ergun pressure drop, residence time
# ---------------------------------------------------------------------------
test_that("sfe_bed_hydraulics reproduces a hand Ergun calculation and the residence time", {
  # 0.2 m x 1.0 m bed, 300 bar / 40 degC CO2, 200 kg/h, eps 0.4, dp 0.5 mm, sphericity 0.8
  fp <- sfe_fluid_props(40, 300)
  A <- pi * 0.2^2 / 4
  u <- 200 / 3600 / (fp$rho * A)
  dpe <- 0.8 * 5e-4
  grad <- 150 * fp$mu * u * 0.6^2 / (0.4^3 * dpe^2) + 1.75 * fp$rho * u^2 * 0.6 / (0.4^3 * dpe)
  bh <- sfe_bed_hydraulics(200, 40, 300, D = 0.2, L = 1, porosity = 0.4, dp = 5e-4, sphericity = 0.8, quiet = TRUE)
  r <- bh$results
  expect_equal(r$u_mm_s, u * 1000)
  expect_equal(r$u_int_mm_s, u / 0.4 * 1000)
  expect_equal(r$dPdL_bar_m, grad / 1e5)
  expect_equal(r$dP_bar, grad / 1e5 * 1)
  expect_equal(r$Re, fp$rho * u * 5e-4 / fp$mu)
  expect_equal(r$Re_m, fp$rho * u * dpe / (fp$mu * 0.6))
  # residence time = void volume x density / mass flow
  expect_equal(r$tau_min, 0.4 * A * 1 * fp$rho / (200 / 3600) / 60)
  # numbers by hand: rho 909.9 kg/m3, mu 9.383e-5 Pa s -> u = 1.9435 mm/s; viscous term 961.7 Pa/m,
  # inertial term 141.0 Pa/m -> 1102.6 Pa/m (0.01103 bar/m), viscous share 0.872
  expect_equal(r$u_mm_s, 1.9435, tolerance = 1e-4)
  expect_equal(r$dPdL_bar_m * 1e5, 1102.6, tolerance = 1e-3)
  expect_equal(r$visc_frac, 0.872, tolerance = 1e-3)
  # vectorised over the flow; doubling the flow more than doubles the pressure drop (inertial term)
  v <- sfe_bed_hydraulics(c(0, 100, 200, 400), 40, 300, D = 0.2, L = 1, porosity = 0.4, dp = 5e-4,
                          sphericity = 0.8, quiet = TRUE)$results
  expect_equal(v$dP_bar[3], r$dP_bar)
  expect_equal(v$dP_bar[1], 0)
  expect_true(is.infinite(v$tau_min[1]))
  expect_gt(v$dP_bar[4] / v$dP_bar[3], 2)
  # outlet state: downflow (default) has its outlet at the bottom, so the hydrostatic head raises P_out;
  # the density drop is the EoS density at that outlet pressure
  expect_equal(r$dP_static_bar, fp$rho * 9.80665 * 1 / 1e5)
  expect_equal(r$P_out_bar, 300 - r$dP_bar + r$dP_static_bar)
  expect_equal(r$rho_out, sfe_fluid_props(40, r$P_out_bar)$rho)
  expect_equal(r$drho_pct, 100 * (fp$rho - r$rho_out) / fp$rho)
})

test_that("the hydrostatic head enters the outlet pressure with the sign of the flow direction", {
  # del Valle et al. (2019) bed (3.6 m, 10 MPa, 50 degC, dp 0.5 mm, eps 0.30, 4.54 kg/(s m2) per 1 m2):
  # rho_in 384.33 kg/m3, frictional dP 0.3066 bar, rho g L 0.1357 bar
  args <- list(flow = 4.54 * 3600, temp = 50, pres = 100, D = sqrt(4 / pi), L = 3.6, porosity = 0.30,
               particle_density = 1625, pores = "closed", dp = 5e-4, quiet = TRUE)
  up <- do.call(sfe_bed_hydraulics, c(args, list(direction = "up")))$results
  dn <- do.call(sfe_bed_hydraulics, c(args, list(direction = "down")))$results
  expect_equal(up$dP_bar, dn$dP_bar)                       # the frictional drop does not depend on the direction
  expect_equal(up$dP_bar, 0.3066, tolerance = 1e-3)
  expect_equal(up$dP_static_bar, 0.1357, tolerance = 1e-3)
  expect_equal(up$P_out_bar, 100 - up$dP_bar - up$dP_static_bar)   # outlet at the top
  expect_equal(dn$P_out_bar, 100 - dn$dP_bar + dn$dP_static_bar)   # outlet at the bottom
  expect_equal(up$P_out_bar, 99.558, tolerance = 1e-5)
  expect_equal(up$drho_pct, 1.356, tolerance = 2e-3)       # 0.942% with the friction alone
  expect_equal(dn$drho_pct, 0.526, tolerance = 5e-3)
  expect_true(up$high_drho)
  expect_false(dn$high_drho)
})

test_that("geometry and porosity routes agree", {
  base <- sfe_bed_hydraulics(100, 45, 250, D = 0.15, L = 0.6, porosity = 0.45, dp = 4e-4, quiet = TRUE)$results
  V_L <- pi * 0.15^2 / 4 * 0.6 * 1000
  # volume + H/D
  b2 <- sfe_bed_hydraulics(100, 45, 250, V = V_L, HD = 4, porosity = 0.45, dp = 4e-4, quiet = TRUE)$results
  expect_equal(b2$dP_bar, base$dP_bar)
  # charge mass + bed density + diameter; porosity from bed and particle density
  rb <- 520; rp <- rb / 0.55
  b3 <- sfe_bed_hydraulics(100, 45, 250, mass = rb * V_L / 1000, bed_density = rb, D = 0.15,
                           particle_density = rp, dp = 4e-4, quiet = TRUE)
  expect_equal(b3$bed$porosity, 0.45)
  expect_equal(b3$results$dP_bar, base$dP_bar)
  expect_equal(b3$results$tau_min, base$tau_min)
  expect_error(sfe_bed_hydraulics(100, 45, 250, D = 0.15, L = 0.6, dp = 4e-4), "porosity")
  expect_error(sfe_bed_hydraulics(100, 45, 250, D = 0.15, porosity = 0.4, dp = 4e-4), "geometry")
  expect_error(sfe_bed_hydraulics(100, 45, 250, D = 0.15, L = 0.6, V = 5, porosity = 0.4, dp = 4e-4), "inconsistent")
})

# ---------------------------------------------------------------------------
# Bed lift / compaction
# ---------------------------------------------------------------------------
test_that("lift ratio is 1 at the computed fluidisation-onset flow", {
  args <- list(temp = 40, pres = 300, D = 0.3, L = 1.2, porosity = 0.45, particle_density = 1200,
               dp = 3e-4, sphericity = 0.8, direction = "up", quiet = TRUE)
  b <- do.call(sfe_bed_hydraulics, c(list(flow = 500), args))
  ql <- b$results$flow_lift_kg_h
  W <- (1 - 0.45) * (1200 - b$fluid$rho) * 9.80665           # buoyant bed weight, Pa/m
  expect_equal(b$results$dP_lift_bar, W * 1.2 / 1e5)
  on <- do.call(sfe_bed_hydraulics, c(list(flow = ql), args))$results
  expect_equal(on$lift_ratio, 1, tolerance = 1e-8)
  expect_equal(on$dP_bar, on$dP_lift_bar, tolerance = 1e-8)
  # above the onset: lift warning; below 80%: none; between: approaching lift
  expect_warning(do.call(sfe_bed_hydraulics, c(list(flow = 1.2 * ql), modifyList(args, list(quiet = FALSE)))),
                 "bed will lift")
  expect_length(do.call(sfe_bed_hydraulics, c(list(flow = 0.5 * ql), args))$warnings, 0)
  near <- do.call(sfe_bed_hydraulics, c(list(flow = 0.95 * ql), args))
  expect_true(near$results$near_lift)
  expect_match(near$warnings, "lifts at")
  # the same ratio in downflow is a compaction load, not a lift
  dn <- do.call(sfe_bed_hydraulics, c(list(flow = 1.5 * ql), modifyList(args, list(direction = "down"))))
  expect_false(dn$results$lift)
  expect_true(dn$results$compaction)
  expect_match(dn$warnings, "Downflow")
  # a curve names the lowest flow at which a condition starts
  cv <- do.call(sfe_bed_hydraulics, c(list(flow = seq(0.1, 2, by = 0.1) * ql), args))
  expect_match(cv$warnings[grepl("will lift", cv$warnings)], "^From ")
  expect_true(all(diff(cv$results$dP_bar) > 0))
})

test_that("only a skeleton lighter than the fluid floats; particle density can be estimated", {
  # CO2 at 40 degC / 400 bar: 956 kg/m3. A solid (true) density of 900 kg/m3 floats with open pores ...
  fl <- sfe_bed_hydraulics(10, 40, 400, D = 0.1, L = 0.5, porosity = 0.4, bed_density = 500, solid_density = 900,
                           dp = 5e-4, direction = "up", quiet = TRUE)
  expect_true(is.infinite(fl$results$lift_ratio))
  expect_true(is.na(fl$results$flow_lift_kg_h))
  expect_match(fl$warnings, "not denser than the solvent")
  # ... and so does an envelope density of 900 kg/m3 when the pores are declared closed (sealed, empty)
  cl <- sfe_bed_hydraulics(10, 40, 400, D = 0.1, L = 0.5, porosity = 0.4, particle_density = 900, dp = 5e-4,
                           direction = "up", pores = "closed", quiet = TRUE)
  expect_true(is.infinite(cl$results$lift_ratio))
  expect_equal(cl$bed$weight_basis, "envelope_closed")
  expect_match(cl$warnings, "closed pores")
  # With open pores an envelope density below the fluid density says nothing about floating (the pores fill
  # with solvent): no float warning, the lift check needs the solid density
  op <- sfe_bed_hydraulics(10, 40, 400, D = 0.1, L = 0.5, porosity = 0.4, particle_density = 900, dp = 5e-4,
                           direction = "up", quiet = TRUE)
  expect_true(is.na(op$results$lift_ratio))
  expect_length(op$warnings, 0)
  expect_true(any(grepl("give 'solid_density'", op$notes)))
  # Black pepper (Sovova et al. 1995, p. 297: true density 1339 kg/m3) in that envelope bed sinks
  sk <- sfe_bed_hydraulics(10, 40, 400, D = 0.1, L = 0.5, porosity = 0.4, particle_density = 900,
                           solid_density = 1339, dp = 5e-4, direction = "up", quiet = TRUE)
  expect_true(is.finite(sk$results$lift_ratio) && sk$bed$bed_weight_Pa_m > 0)
  es <- sfe_bed_hydraulics(10, 40, 300, D = 0.1, L = 0.5, porosity = 0.4, bed_density = 600, dp = 5e-4, quiet = TRUE)
  expect_true(es$bed$particle_density_estimated)
  expect_equal(es$bed$particle_density, 1000)
  expect_equal(es$bed$weight_basis, "envelope")
  nb <- sfe_bed_hydraulics(10, 40, 300, D = 0.1, L = 0.5, porosity = 0.4, dp = 5e-4, quiet = TRUE)
  expect_true(is.na(nb$results$lift_ratio))
  expect_true(any(grepl("lift check not available", nb$notes)))
})

test_that("open pores: the buoyant bed weight follows the solid density (Sovova et al. 1995 pepper)", {
  # Ground black pepper: bulk density 636, pycnometer (true) density 1339 kg/m3 (Sovova et al. 1995, p. 297);
  # inter-particle porosity 0.36 (random packing). CO2 at 40 degC / 280 bar = 898.5 kg/m3.
  # W = rho_b (1 - rho/rho_s) g = 2052 Pa/m; the envelope form (pores empty) gives only 598 Pa/m.
  b <- sfe_bed_hydraulics(10, 40, 280, D = 0.1, L = 0.5, porosity = 0.36, bed_density = 636, solid_density = 1339,
                          dp = 5e-4, quiet = TRUE)
  rho <- b$fluid$rho
  expect_equal(rho, 898.5, tolerance = 1e-3)
  expect_equal(b$bed$weight_basis, "solid")
  expect_equal(b$bed$bed_weight_Pa_m, 636 * (1 - rho / 1339) * 9.80665)
  expect_equal(b$bed$bed_weight_Pa_m, 2052, tolerance = 1e-3)
  # the same weight from the porosity split (1 - eps_b)(1 - eps_p)(rho_s - rho) g
  expect_equal(b$bed$porosity_total, 1 - 636 / 1339)
  expect_equal(b$bed$porosity_particle, (b$bed$porosity_total - 0.36) / (1 - 0.36))
  expect_equal(b$bed$bed_weight_Pa_m, (1 - 0.36) * (1 - b$bed$porosity_particle) * (1339 - rho) * 9.80665)
  env <- sfe_bed_hydraulics(10, 40, 280, D = 0.1, L = 0.5, porosity = 0.36, bed_density = 636, dp = 5e-4, quiet = TRUE)
  expect_equal(env$bed$bed_weight_Pa_m, 598, tolerance = 2e-3)
  expect_equal(b$results$lift_ratio / env$results$lift_ratio, 598 / 2052, tolerance = 2e-3)
  # residence time: the solvent also fills the open particle pores (total porosity)
  expect_equal(b$results$tau_min, env$results$tau_min * b$bed$porosity_total / 0.36)
  # closed pores keep the envelope weight
  cl <- sfe_bed_hydraulics(10, 40, 280, D = 0.1, L = 0.5, porosity = 0.36, bed_density = 636, solid_density = 1339,
                           dp = 5e-4, pores = "closed", quiet = TRUE)
  expect_equal(cl$bed$bed_weight_Pa_m, env$bed$bed_weight_Pa_m)
  expect_equal(cl$results$tau_min, env$results$tau_min)
})

test_that("density and porosity inputs are checked for consistency", {
  # porosity, bed density and particle density all given but disagreeing
  ic <- sfe_bed_hydraulics(10, 40, 300, D = 0.1, L = 0.5, porosity = 0.5, bed_density = 600, particle_density = 1000,
                           dp = 5e-4, quiet = TRUE)
  expect_match(ic$warnings, "disagree")
  expect_warning(sfe_bed_hydraulics(10, 40, 300, D = 0.1, L = 0.5, porosity = 0.5, bed_density = 600,
                                    particle_density = 1000, dp = 5e-4), "disagree")
  ok <- sfe_bed_hydraulics(10, 40, 300, D = 0.1, L = 0.5, porosity = 0.41, bed_density = 600, particle_density = 1000,
                           dp = 5e-4, quiet = TRUE)
  expect_false(any(grepl("disagree", ok$warnings)))
  # the envelope density cannot exceed the solid density
  expect_error(sfe_bed_hydraulics(10, 40, 300, D = 0.1, L = 0.5, porosity = 0.4, particle_density = 1400,
                                  solid_density = 1300, dp = 5e-4), "cannot exceed")
  # an inter-particle porosity above the total porosity is flagged
  hi <- sfe_bed_hydraulics(10, 40, 300, D = 0.1, L = 0.5, porosity = 0.6, bed_density = 600, solid_density = 1200,
                           dp = 5e-4, quiet = TRUE)
  expect_match(hi$warnings, "exceeds the total porosity")
  # bed + solid density only: the total porosity stands in for the inter-particle porosity (flagged)
  so <- sfe_bed_hydraulics(10, 40, 300, D = 0.1, L = 0.5, bed_density = 600, solid_density = 1200, dp = 5e-4, quiet = TRUE)
  expect_equal(so$bed$porosity, 0.5)
  expect_equal(so$bed$porosity_source, "solid_density")
  expect_true(any(grepl("upper limit of the inter-particle", so$notes)))
  expect_error(sfe_bed_hydraulics(10, 40, 300, D = 0.1, L = 0.5, bed_density = 1300, solid_density = 1200,
                                  dp = 5e-4), "total porosity")
})

test_that("liquid CO2 below its vapour pressure at the outlet is flagged", {
  # 20 degC: vapour pressure of CO2 57.29 bar (Span-Wagner). Inlet 58 bar, fine tight bed, downflow.
  b <- sfe_bed_hydraulics(c(5, 60, 120), 20, 58, D = 0.03, L = 1, porosity = 0.35, dp = 1e-4, quiet = TRUE)
  r <- b$results
  expect_equal(r$flashing, r$P_out_bar < 57.29 & r$P_out_bar > 0)
  expect_true(any(r$flashing) && !all(r$flashing))
  expect_true(any(grepl("vapour pressure of liquid CO2", b$warnings)))
  # supercritical temperature: no vapour-pressure check
  sc <- sfe_bed_hydraulics(c(5, 60, 120), 40, 58, D = 0.03, L = 1, porosity = 0.35, dp = 1e-4, quiet = TRUE)$results
  expect_false(any(sc$flashing))
})

# ---------------------------------------------------------------------------
# Prado et al. (2011): clove pilot runs (validated residence time)
# ---------------------------------------------------------------------------
test_that("Prado et al. (2011) clove pilot runs: published solvent residence times are reproduced", {
  # Prado, Prado & Meireles (2011) J. Supercrit. Fluids 56, 231, Table 1 (p. 233): Thar 5.15 L vessel, 313 K,
  # 15 MPa, dp 0.884 mm, true density 1389 kg/m3 (He pycnometry); porosity = 1 - rho_a/rho_t (total porosity).
  # PS1: 3.434 kg at rho_a 670 kg/m3, Hb/db 5.94, Q 1.45e-3 kg/s -> tRES 24 min (porosity 0.518)
  # PS3: 2.803 kg at rho_a 742 kg/m3, Hb/db 4.35, Q 3.0e-3 kg/s  -> tRES 8 min  (porosity 0.466)
  ps1 <- sfe_bed_hydraulics(1.45e-3 * 3600, 40, 150, mass = 3.434, bed_density = 670, HD = 5.94,
                            solid_density = 1389, dp = 8.84e-4, quiet = TRUE)
  ps3 <- sfe_bed_hydraulics(3.0e-3 * 3600, 40, 150, mass = 2.803, bed_density = 742, HD = 4.35,
                            solid_density = 1389, dp = 8.84e-4, quiet = TRUE)
  expect_equal(ps1$bed$porosity_total, 0.518, tolerance = 2e-3)
  expect_equal(ps3$bed$porosity_total, 0.466, tolerance = 2e-3)
  expect_equal(ps1$bed$V_L, 5.125, tolerance = 1e-3)              # charge / bed density = the 5.15 L vessel
  expect_equal(ps1$results$tau_min, 24, tolerance = 0.03)          # 23.8 min
  expect_equal(ps3$results$tau_min, 8, tolerance = 0.06)           # 7.6 min (paper rounds to whole minutes)
  # the inter-particle porosity is not reported: the total porosity stands in (dP is a lower bound)
  expect_equal(ps1$bed$porosity_source, "solid_density")
  # pilot-scale beds: negligible pressure drop, far from lift (weight from the solid density, open pores)
  expect_lt(ps1$results$dP_bar, 1e-3)
  expect_lt(ps1$results$lift_ratio, 0.01)
  expect_equal(ps1$bed$weight_basis, "solid")
  expect_length(ps1$warnings, 0)
})

# ---------------------------------------------------------------------------
# del Valle, Calderon & Nunez (2019): 3.6 m citrus-peel bed
# ---------------------------------------------------------------------------
test_that("del Valle et al. (2019) tall-bed case: consistency check of the stated operating point", {
  # NOT a validation: the paper (abstract) gives only the inputs - 3.6 m bed, 10 MPa inlet, 50 degC, dp 0.5 mm,
  # eps 0.30, CO2 flux 4.54 kg/(s m2) "under incipient fluidization conditions" - but no particle density,
  # pressure drop or density drop. Per 1 m2 of cross-section (D = sqrt(4/pi), a normalisation, not a vessel):
  # 4.54 kg/s = 16344 kg/h. The particle density 1625 kg/m3 is back-calculated so that this flux is the
  # minimum-fluidisation flux: rho_p = rho + (dP/L)/[(1 - eps) g] = 384.33 + 8515.4/(0.70 x 9.80665).
  D <- sqrt(4 / pi)
  b <- sfe_bed_hydraulics(4.54 * 3600, temp = 50, pres = 100, D = D, L = 3.6, porosity = 0.30,
                          particle_density = 1625, pores = "closed", dp = 5e-4, direction = "up", quiet = TRUE)
  r <- b$results
  expect_equal(b$fluid$rho, 384.3, tolerance = 0.003)       # CO2 at 50 degC / 100 bar (Span-Wagner)
  expect_equal(r$u_mm_s, 4.54 / b$fluid$rho * 1000)
  expect_equal(r$dP_bar, 0.3066, tolerance = 1e-3)           # this package's Ergun value (not in the paper)
  expect_equal(r$drho_pct, 1.356, tolerance = 2e-3)          # incl. the hydrostatic head of the upflow bed
  expect_true(r$lift_ratio > 0.99 && r$lift_ratio < 1.01)    # incipient fluidisation by construction
  expect_true(r$near_lift)
  expect_match(b$warnings[1], "Lack & Seidlitz 1993")       # Ergun caveat for compressible plant beds
  # Generic Ergun property at a FIXED flux (not the paper's comparison): finer or tighter beds give more dP
  fine <- sfe_bed_hydraulics(4.54 * 3600, 50, 100, D = D, L = 3.6, porosity = 0.20, dp = 5e-4, quiet = TRUE)$results
  coarse <- sfe_bed_hydraulics(4.54 * 3600, 50, 100, D = D, L = 3.6, porosity = 0.30, dp = 2e-3, quiet = TRUE)$results
  expect_gt(fine$dP_bar, r$dP_bar)
  expect_lt(coarse$dP_bar, r$dP_bar)
  expect_true(fine$high_drho)
  # Under the paper's condition (each case at its own incipient-fluidisation flux) the frictional pressure drop
  # equals the buoyant bed weight (1 - eps)(rho_p - rho) g L and does not depend on dp
  at_lift <- function(dp, eps) {
    q <- sfe_bed_hydraulics(1, 50, 100, D = D, L = 3.6, porosity = eps, particle_density = 1625, pores = "closed", dp = dp,
                            direction = "up", quiet = TRUE)$results$flow_lift_kg_h
    sfe_bed_hydraulics(q, 50, 100, D = D, L = 3.6, porosity = eps, particle_density = 1625, pores = "closed", dp = dp,
                       direction = "up", quiet = TRUE)$results
  }
  a05 <- at_lift(5e-4, 0.30); a20 <- at_lift(2e-3, 0.30); b02 <- at_lift(5e-4, 0.20)
  W <- function(eps) (1 - eps) * (1625 - b$fluid$rho) * 9.80665 * 3.6 / 1e5
  expect_equal(a05$dP_bar, W(0.30), tolerance = 1e-8)
  expect_equal(a20$dP_bar, W(0.30), tolerance = 1e-8)
  expect_equal(b02$dP_bar, W(0.20), tolerance = 1e-8)
  expect_equal(a05$dP_bar, 0.307, tolerance = 2e-3)
  expect_equal(b02$dP_bar, 0.350, tolerance = 2e-3)
  expect_equal(a05$flow_kg_h / 3600, 4.54, tolerance = 1e-3)  # the stated flux
  expect_equal(a20$flow_kg_h / 3600, 11.59, tolerance = 2e-3)
  expect_output(print.sfe_bed_hydraulics(b), "Packed-bed hydraulics")
})

# ---------------------------------------------------------------------------
# Water
# ---------------------------------------------------------------------------
test_that("water beds use IAPWS density and viscosity and flag flashing", {
  b <- sfe_bed_hydraulics(6, 150, 40, fluid = "water", V = 1, HD = 4, porosity = 0.4, dp = 5e-4, quiet = TRUE)
  rho <- h2o_dens(150, 40)
  expect_equal(b$fluid$rho, rho)
  expect_equal(b$fluid$mu, h2o_viscosity(150, rho = rho, units = "Pa.s"))
  expect_equal(b$results$tau_min, 0.4 * 1e-3 * rho / (6 / 3600) / 60)      # 1 L bed, 40% voids
  expect_error(sfe_bed_hydraulics(6, 200, 10, fluid = "water", V = 1, HD = 4, porosity = 0.4, dp = 5e-4), "steam")
  expect_error(sfe_bed_hydraulics(6, 150, 40, fluid = "water", etoh_frac = 0.1, V = 1, HD = 4, porosity = 0.4,
                                  dp = 5e-4), "CO2 only")
  # back-pressure just above psat(200 degC) = 15.55 bar with a fine, tight bed (~1.2 bar/m): the outlet flashes
  fl <- sfe_bed_hydraulics(20, 200, 16, fluid = "water", D = 0.05, L = 1, porosity = 0.3, dp = 1e-4, quiet = TRUE)
  expect_true(fl$results$P_out_bar > 0 && fl$results$P_out_bar < 15.55)
  expect_true(fl$results$flashing)
  expect_match(fl$warnings, "flash to steam")
  # downflow near the 220.64 bar limit: the hydrostatic head lifts P_out slightly above the inlet; still liquid
  w <- sfe_bed_hydraulics(1, 150, 220.6, fluid = "water", D = 0.05, L = 1, porosity = 0.4, dp = 1e-3, quiet = TRUE)
  expect_gt(w$results$P_out_bar, 220.64)
  expect_false(w$results$flashing)
  expect_true(is.finite(w$results$rho_out))
  expect_false(any(grepl("flash", w$warnings)))
})

# ---------------------------------------------------------------------------
# Scale-up integration
# ---------------------------------------------------------------------------
test_that("sfe_scaleup reports per-vessel hydraulics consistent with sfe_bed_hydraulics", {
  lab <- list(V = 1, HD = 5, mass = 0.5, dp = 5e-4, flow = 3, time = 120, particle_density = 1100)
  res <- sfe_scaleup(lab, list(V = 10), "velocity", temp = 40, pres = 300, sphericity = 0.8)
  s <- res$summary
  # existing columns are unchanged and still come first
  expect_equal(names(s)[1:28], c("scale", "criterion", "chosen", "n_vessels", "V_L", "D_m", "H_m", "L_bed_m", "HD",
                                  "mass_kg", "bed_density", "porosity", "flow_kg_h", "flow_total_kg_h", "etoh_kg_h",
                                  "u_mm_s", "tau_min", "sf_rate_h", "time_min", "sf_end", "sf_at_lab_time", "Re",
                                  "kf_m_s", "HD_ratio", "u_ratio", "Re_ratio", "kf_ratio", "flow_ratio"))
  expect_true(all(c("dP_bar", "dPdL_bar_m", "drho_pct", "lift_ratio", "flow_lift_kg_h") %in% names(s)))
  # lab row: same residence time and pressure drop as the stand-alone function
  bh <- sfe_bed_hydraulics(3, 40, 300, D = s$D_m[1], L = s$L_bed_m[1], porosity = s$porosity[1],
                           bed_density = s$bed_density[1], particle_density = 1100, dp = 5e-4, sphericity = 0.8,
                           quiet = TRUE)$results
  expect_equal(s$tau_min[1], bh$tau_min)
  expect_equal(s$dP_bar[1], bh$dP_bar)
  expect_equal(s$lift_ratio[1], bh$lift_ratio)
  # each row: dP = gradient x bed length
  expect_equal(s$dP_bar, s$dPdL_bar_m * s$L_bed_m)
  # constant velocity at geometric similarity: same gradient, longer bed -> larger pressure drop
  vel <- s[s$criterion == "velocity", ]
  expect_equal(vel$dPdL_bar_m, s$dPdL_bar_m[1])
  expect_equal(vel$dP_bar / s$dP_bar[1], vel$L_bed_m / s$L_bed_m[1])
  expect_length(res$warnings, 0)
  # upflow above the lift flow of the industrial bed -> warning tagged with the criterion
  ql <- vel$flow_lift_kg_h
  lab2 <- modifyList(lab, list(flow = 3 * 1.3 * ql / vel$flow_kg_h))
  up <- suppressWarnings(sfe_scaleup(lab2, list(V = 10), "velocity", sphericity = 0.8, direction = "up"))
  expect_true(any(grepl("^\\[velocity\\] Upflow", up$warnings)))
  expect_true(any(grepl("^\\[lab\\] Upflow", up$warnings)))
  expect_error(sfe_scaleup(lab, list(V = 10), sphericity = 1.5), "sphericity")
})

test_that("sfe_scaleup: solid density gives the total porosity for tau and the bed weight; assumed porosity flagged", {
  lab <- list(V = 1, HD = 5, mass = 0.5, bed_density = 500, dp = 5e-4, flow = 3, time = 120, porosity = 0.38,
              solid_density = 1300)
  res <- sfe_scaleup(lab, list(V = 10, bed_density = 550), "velocity", temp = 40, pres = 300)
  s <- res$summary
  expect_equal(s$porosity[1], 0.38)                                    # Ergun: the inter-particle porosity
  expect_equal(s$porosity_total, c(1 - 500 / 1300, rep(1 - 550 / 1300, 3)))
  rho <- res$fluid$rho
  expect_equal(s$tau_min[1], s$porosity_total[1] * pi * s$D_m[1]^2 / 4 * s$L_bed_m[1] * rho / (3 / 3600) / 60)
  # residence criterion on the solvent hold-up (total porosity)
  Vb <- pi * s$D_m^2 / 4 * s$L_bed_m
  expect_equal(s$flow_kg_h[s$criterion == "residence"], 3 * (s$porosity_total[2] * Vb[2]) / (s$porosity_total[1] * Vb[1]))
  expect_equal(s$tau_min[s$criterion == "residence"], s$tau_min[1])
  # lab row agrees with the stand-alone function (bed weight from the solid density)
  bh <- sfe_bed_hydraulics(3, 40, 300, D = s$D_m[1], L = s$L_bed_m[1], porosity = 0.38, bed_density = 500,
                           solid_density = 1300, dp = 5e-4, quiet = TRUE)
  expect_equal(bh$bed$weight_basis, "solid")
  expect_equal(s$lift_ratio[1], bh$results$lift_ratio)
  expect_equal(s$tau_min[1], bh$results$tau_min)
  expect_true(any(grepl("total porosity", res$notes)))
  # only bed + solid density: total porosity used in Ergun (lower-bound note); target follows the same route
  so <- suppressWarnings(sfe_scaleup(modifyList(lab, list(porosity = NULL)), list(V = 10, bed_density = 550), "velocity"))
  expect_equal(so$summary$porosity, so$summary$porosity_total)
  expect_true(any(grepl("upper limit of the", so$notes)))
  # explicit lab porosity carries over to the target instead of the target total porosity
  expect_equal(s$porosity[2], 0.38)
  # no porosity information at all: assumed 0.4, with the full list of what it affects
  na <- suppressWarnings(sfe_scaleup(list(V = 1, HD = 5, mass = 0.5, dp = 5e-4, flow = 3, time = 120), list(V = 10)))
  expect_true(all(is.na(na$summary$lift_ratio)))
  expect_true(all(is.na(na$summary$porosity_total)))
  expect_true(any(grepl("0.4 assumed.*Ergun pressure drop", na$notes)))
  expect_true(any(grepl("indicative only", na$notes)))
  expect_error(sfe_scaleup(modifyList(lab, list(solid_density = 400)), list(V = 10)), "total porosity")
})
