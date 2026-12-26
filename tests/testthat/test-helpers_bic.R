#FUNCTION 1
test_that("Estimation of suitable OEC breakpoint works...", {
  sink(nullfile())
  res <- oec_bp(input = sfex[[1]][["data"]], x = "time_min", y = "yield_g")
  sink()

  expect_true(is.numeric(res))
})

#FUNCTION 2
test_that("Estimation of CO2 density works...", {
  res <- c(bendens(300, 45), bendens(800, 70, "g/mL"))
  expect_true(length(res)==4 & is.numeric(res))
})

#FUNCTION 2b
test_that("Span-Wagner CO2 density (swdens) matches reference values...", {
  # Density (kg/m3 = g/L) from the Span-Wagner (1996) reference EoS / NIST WebBook
  expect_equal(unname(swdens(100, 40)["rho"]), 628.61,  tolerance = 1e-3)
  expect_equal(unname(swdens(150, 40)["rho"]), 780.23,  tolerance = 1e-3)
  expect_equal(unname(swdens(200, 50)["rho"]), 784.29,  tolerance = 1e-3)
  # g/mL unit conversion
  expect_equal(unname(swdens(100, 40, "g/mL")["rho"]), 0.62861, tolerance = 1e-3)
  # specific enthalpy (kJ/kg), referenced to the ideal gas = 0 at 298.15 K (as bendens)
  expect_equal(unname(swdens(100, 40)["ent"]), -193.74, tolerance = 1e-2)
  # subcritical input is outside scope -> error
  expect_error(swdens(60, 20))
})

#FUNCTION 2c
test_that("co2dens dispatches between equations of state and falls back safely...", {
  # default is Bender, identical to bendens()
  expect_identical(co2dens(300, 45), bendens(300, 45))
  expect_identical(co2dens(300, 45, eos = "bender"), bendens(300, 45))
  # spanwagner routes to swdens()
  expect_equal(co2dens(300, 45, eos = "spanwagner"), swdens(300, 45))
  # near-critical: the two EoS differ by >2% (Bender's weak spot)
  rb <- unname(co2dens(80, 36, eos = "bender")["rho"])
  rs <- unname(co2dens(80, 36, eos = "spanwagner")["rho"])
  expect_gt(abs(rb - rs) / rs, 0.02)
  # subcritical + spanwagner -> warns and falls back to Bender (no error)
  expect_warning(r <- co2dens(60, 20, eos = "spanwagner"))
  expect_equal(suppressWarnings(co2dens(60, 20, eos = "spanwagner")), bendens(60, 20))
})

#FUNCTION 3
test_that("Estimation of EtOH density works...", {
  res <- c(etoh_dens(55), etoh_dens(55, 0.90, 880))
  expect_true(length(res)==4 & is.numeric(res))
})

#FUNCTION 4
test_that("Prediction of responses from built BIC models works...", {
  sink(nullfile())
  model <- bicmod(oec = sfex[[2]][["data"]],
                  oec_vars = c(x = "Time_min", y = "Yield_g", slv = "Solvent_mL"),
                  pars = c(pres = 300,
                           cu = 0.165,
                           temp = 45,
                           flow = NA,
                           mass_in = 0.5125,
                           moisture = 8.6,
                           D = 0.015,
                           L = 0.015,
                           etoh = 0.5,
                           dr = 1554,
                           dp = 0.0004,
                           n = 2),
                  opt_est = "default",
                  flowpar = c(1.01325, 25),
                  etoh_frac = 0.06, #Required when CO2 flow is not provided but 'etoh' is non-zero
                  ro_co2 = NA,
                  tmax = NA,
                  qmax = NA,
                  cumulative = FALSE,
                  mass_flow = FALSE,
                  draw = TRUE,
                  units = c(flow = "none", resp = "g"),
                  modtype = "all")

  res <- predict_bic(model, c(13, 15, 40, 63, 90, 105), units = "time", get_yields = TRUE)
  sink()

  expect_named(res, c("predictions", "unit_chart", "description"))
})

#FUNCTION 5
test_that("show_pars('bic') gives the BIC mass-transfer units of Sovova (2005) and the complete-model names", {
  sp <- show_pars("bic")
  u <- function(type, p) sp$units[sp$type == type & sp$parameter == p]
  expect_identical(u("adjustable", "kf"), "m/s")       # Sovova (2005) p. 48: kf, ks in m/s
  expect_identical(u("adjustable", "ks"), "m/s")
  expect_identical(u("adjustable", "kfa0"), "1/s")     # Tables 3-5: products in 1/s
  expect_identical(u("adjustable", "ksas"), "1/s")
  expect_identical(u("adjustable", "ksa0"), "1/s")
  expect_identical(u("adjustable", "ksas_equiv"), "1/s")
  expect_identical(u("input", "Nm"), "kg")             # bicmod() works with Nm in kg
  expect_identical(which(sp$parameter == "ksa0"), which(sp$parameter == "ksas") + 1L)
  expect_identical(.bic_desc_fix(sp), sp)              # idempotent
})

#FUNCTION 6
test_that("complete-model equations are continuous and overflow-free (Sovova 2005, Eq. 58-59)", {
  xu <- 0.2; ys <- 0.004; por <- 0.5; Q <- 1e-5; gam <- 0.5; Nm <- 0.01; a0 <- 1000; r <- 0.5
  kf <- por * Q / (gam * 0.5 * a0 * Nm); ksa0 <- (1 - por) * Q / (200 * Nm)
  p <- .bic_cmp_pars(r, ksa0, kf, xu, ys, por, Q, gam, Nm, a0)
  f <- function(q) cmp3_eq(r, ksa0, q, kf, xu, ys, por, Q, gam, Nm, a0)
  d <- 1e-9
  expect_lt(abs(f(p$qm - d) - f(p$qm + d)), 1e-9)
  expect_lt(abs(f(p$qn - d) - f(p$qn + d)), 1e-9)
  # identical to the direct (pre-2026-12) expressions where those are finite
  qq <- seq(0, 1000, length.out = 101)
  th_e <- p$thetae; th_i <- p$thetai; b <- p$beta; qm <- p$qm
  direct <- suppressWarnings(ifelse(qq < qm, qq * ys * (1 - exp(-1 / th_e)),
            ifelse(qq < p$qn, ys * qq - r * xu * th_e * exp((b / th_e) * log(1 + (1 / r) * (exp((qq - qm) / (gam * th_i)) - 1)) - 1 / th_e),
                   xu * (1 - b * log(1 + (1 - r) * (exp(1 / b) - 1) * exp(-(qq - qm) / (gam * th_i)))))))
  expect_equal(suppressWarnings(f(qq)), direct, tolerance = 1e-12)
  # small beta (1/beta = 1e5): the direct forms overflow (qn = Inf, NaN yields); the stable forms do not
  big <- fer_cmp_eq(r, 1, c(100, 1000), kf, xu, ys, por, Q, gam, Nm, a0, out = "all")
  expect_true(all(is.finite(big$pars)))
  expect_equal(big$y3, c(xu, xu), tolerance = 1e-6)
  expect_true(all(is.finite(cmp3_eq(r, 1, c(0, 10, 100, 1000), kf, xu, ys, por, Q, gam, Nm, a0))))
})
