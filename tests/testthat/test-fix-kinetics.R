# Regression tests for the kinetic (BIC / TWS) modelling fixes.

# A condition that carries values out of a mocked internal function,
# so the wrappers can be checked without running the (slow) curve fits.
kin_capture <- function(...) {
  stop(structure(class = c("fix_kin_capture", "error", "condition"),
                 list(message = "captured", call = NULL, ...)))
}

# Synthetic TWS extraction curve (permille): c0 = 77, F = 0.3, k1 = 0.2, k2 = 0.02
tws_t <- c(0, 5, 10, 20, 30, 45, 60, 90)
tws_y <- 77 * (1 - 0.3 * exp(-0.2 * tws_t) - 0.7 * exp(-0.02 * tws_t))
tws_oec <- data.frame(Time_min = tws_t, Yield = tws_y)

# Runs ktsmod() with tws_cmp() mocked and returns the captured S/M ratio 'q'
kts_captured_q <- function(...) {
  testthat::local_mocked_bindings(
    tws_cmp = function(x, y, c0, q, ...) kin_capture(q = q, y = y),
    .package = "supeRcrit", .env = environment()
  )
  res <- NULL
  invisible(capture.output(
    res <- suppressWarnings(tryCatch(ktsmod(..., draw = FALSE, silent = TRUE),
                                     fix_kin_capture = function(e) e))
  ))
  res
}

bic_pars <- function(...) {
  out <- c(pres = 300, cu = 0.165, temp = 45, flow = NA, mass_in = 0.5125, moisture = 8.6,
           D = 0.015, L = 0.015, etoh = 0, dr = 1554, dp = 0.0004, n = 2)
  new <- c(...)
  if(length(new) > 0) out[names(new)] <- new
  out
}

# Runs bicmod() with the given internal function mocked; returns the captured condition
bic_captured <- function(mock, ...) {
  do.call(testthat::local_mocked_bindings, c(mock, list(.package = "supeRcrit", .env = environment())))
  res <- NULL
  invisible(capture.output(
    res <- suppressWarnings(tryCatch(bicmod(..., draw = FALSE, silent = TRUE),
                                     fix_kin_capture = function(e) e))
  ))
  res
}
mock_bic_sm <- list(bic_sm = function(yield, q, ...) kin_capture(q = q, aggreg = list(...)[["aggreg"]]))
mock_etoh <- list(etoh_dens = function(temp, co2_frac = 0, co2_rho = 0) kin_capture(co2_frac = co2_frac))

test_that("moderr returns the coefficient of determination", {
  # SSE = 2 and SST = 2, so R2 is 0
  expect_equal(moderr(act = c(1, 2, 3), pred = c(2, 2, 2))[["r2"]], 0)
  # SSE = 0.01 + 0.01 + 0.04 + 0.01 = 0.07, SST = 5
  expect_equal(moderr(act = c(1, 2, 3, 4), pred = c(1.1, 1.9, 3.2, 3.9))[["r2"]], 1 - 0.07 / 5)
})

test_that("default axis limit never falls below the data maximum", {
  expect_equal(supeRcrit:::kin_axlim(c(10, 60)), 70) # 72 rounds to 70, as before
  expect_equal(supeRcrit:::kin_axlim(3.5), 4.2)      # used to be 0
  expect_equal(supeRcrit:::kin_axlim(12), 14)        # used to be 10
})

test_that("ktsmod evaluates water density at the right temperature and pressure", {
  skip_if(utils::packageVersion("testthat") < "3.2.0")
  pars <- c(pres = 50, temp = 250, flow = 2, c0 = 77, m_in = 2, f = 0.3)

  # 250 degC / 50 bar is valid subcritical water (swapped it reads as 50 degC / 250 bar and stops)
  res <- kts_captured_q(oec = tws_oec, oec_vars = c(x = "Time_min", y = "Yield"), pars = pars,
                        units = c(flow = "mL/min", resp = "permille"), mass_flow = FALSE)
  expect_s3_class(res, "fix_kin_capture")
  # q = t * flow * rho / 1e6 / (m_in / 1000) = t * rho / 1000 for 2 mL/min and 2 g
  expect_equal(res$q, tws_t * h2o_dens(temp = 250, pres = 50) / 1000, tolerance = 1e-8)

  # Flow measured at ambient conditions: 'flowpar' is c(pressure, temperature)
  res <- kts_captured_q(oec = tws_oec, oec_vars = c(x = "Time_min", y = "Yield"), pars = pars,
                        units = c(flow = "mL/min", resp = "permille"), mass_flow = FALSE,
                        flowpar = c(1.01325, 25))
  expect_s3_class(res, "fix_kin_capture")
  expect_equal(res$q, tws_t * h2o_dens(temp = 25, pres = 1.01325) / 1000, tolerance = 1e-8)

  # With a mass flow no density is needed, so high temperatures must not stop the model
  res <- kts_captured_q(oec = tws_oec, oec_vars = c(x = "Time_min", y = "Yield"), pars = pars,
                        units = c(flow = "g/min", resp = "permille"), mass_flow = TRUE)
  expect_s3_class(res, "fix_kin_capture")
  expect_equal(res$q, tws_t * 2 / 2) # t * 2 g/min over 2 g of material
})

test_that("ktsmod treats 'L/h' as litres", {
  skip_if(utils::packageVersion("testthat") < "3.2.0")
  args <- list(oec = tws_oec, oec_vars = c(x = "Time_min", y = "Yield"), mass_flow = FALSE)
  # 0.12 L/h is 2 mL/min
  res_ml <- do.call(kts_captured_q, c(args, list(pars = c(pres = 15, temp = 100, flow = 2, c0 = 77, m_in = 2, f = 0.3),
                                                 units = c(flow = "mL/min", resp = "permille"))))
  res_lh <- do.call(kts_captured_q, c(args, list(pars = c(pres = 15, temp = 100, flow = 0.12, c0 = 77, m_in = 2, f = 0.3),
                                                 units = c(flow = "L/h", resp = "permille"))))
  expect_s3_class(res_ml, "fix_kin_capture")
  expect_s3_class(res_lh, "fix_kin_capture")
  expect_equal(res_lh$q, res_ml$q, tolerance = 1e-8)
})

test_that("ktsmod ignores the solvent column when a flow rate is given", {
  skip_if(utils::packageVersion("testthat") < "3.2.0")
  oec <- cbind(tws_oec, Solvent_mL = tws_t * 7)
  pars <- c(pres = 15, temp = 100, flow = 2, c0 = 77, m_in = 2, f = 0.3)
  res_slv <- kts_captured_q(oec = oec, oec_vars = c(x = "Time_min", y = "Yield", slv = "Solvent_mL"), pars = pars,
                            units = c(flow = "mL/min", resp = "permille"))
  res_ref <- kts_captured_q(oec = tws_oec, oec_vars = c(x = "Time_min", y = "Yield"), pars = pars,
                            units = c(flow = "mL/min", resp = "permille"))
  expect_s3_class(res_slv, "fix_kin_capture")
  expect_equal(res_slv$q, res_ref$q)
})

test_that("ktsmod reports the true average flow and a cumulative fractional yield", {
  skip_on_cran()
  # Per-fraction yields, converted to cumulative by the function
  oec <- data.frame(Time_min = tws_t, Yield = diff(c(0, tws_y)))
  invisible(capture.output(
    res <- suppressWarnings(ktsmod(oec = oec, oec_vars = c(x = "Time_min", y = "Yield"),
                                   pars = c(pres = 15, temp = 100, flow = 2, c0 = 77, m_in = 2, f = 0.3),
                                   units = c(flow = "g/min", resp = "permille"),
                                   cumulative = FALSE, mass_flow = TRUE, draw = FALSE, silent = TRUE))
  ))
  # A constant 2 g/min is 2/1000/60 kg/s
  expect_equal(res$input[["flow"]], 2 / 1000 / 60, tolerance = 1e-8)
  expect_equal(res$data$yield_cc0, tws_y / 77, tolerance = 1e-8)
  expect_equal(res$data$yield_cc0, res$tws$ordt$cc0, tolerance = 1e-8)
})

test_that("tws_cmp with nlrob and a fixed F does not crash", {
  skip_on_cran()
  # Small deterministic scatter so the robust scale estimate is not zero
  y <- tws_y * (1 + 0.01 * c(0, 1, -1, 1, -1, 1, -1, 1))
  res <- "unset"
  expect_no_error(
    res <- suppressWarnings(tws_cmp(x = tws_t, y = y, c0 = 77, f = 0.3, k1_0 = 0.1, k2_0 = 0.1,
                                    est_f = FALSE, maxt = 100, optmet = "nlrob"))
  )
  if(is.list(res)) {
    expect_equal(res$mod_pars[["f"]], 0.3)
    expect_true(all(is.finite(res$mod_pars[c("k1", "k2")])))
    expect_true(is.finite(res$resid[["aard"]]))
  }
})

test_that("predict_kts converts yields to mass and percentage correctly", {
  fake <- list(tws = list(mod_pars = c(c0 = 77, f = 0.3, k1 = 0.2, k2 = 0.02)),
               plots = list(), data = data.frame(),
               input = c(pres = 15, temp = 100, flow = 2 / 1000 / 60, c0 = 77, mass_in = 2, m = 8),
               units = c(flow = "g/min", response = "permille"),
               call = quote(ktsmod()))
  cc0 <- tws_eq(t = c(10, 30), k1 = 0.2, k2 = 0.02, f = 0.3)

  # Permille response with 10% moisture: mass has no moisture term, percent is on dry mass
  invisible(capture.output(res <- predict_kts(fake, c(10, 30), moisture = 10)))
  pr <- res$predictions
  expect_equal(pr$yield_g, cc0 * 77 / 1000 * 2)
  expect_equal(pr$yield_percent, (cc0 * 77 / 1000 * 2) / (2 * 0.9) * 100)

  # Without moisture the percentage is simply permille / 10
  invisible(capture.output(res <- predict_kts(fake, c(10, 30))))
  expect_equal(res$predictions$yield_percent, cc0 * 77 / 10)

  # Gram response: 0.2 g maximum from 2 g of material
  fake$tws$mod_pars[["c0"]] <- 0.2
  fake$input[["c0"]] <- 0.2
  fake$units <- c(flow = "g/min", response = "g")
  invisible(capture.output(res <- predict_kts(fake, c(10, 30))))
  pr <- res$predictions
  expect_equal(sum(colnames(pr) == "yield_g"), 1)
  expect_equal(pr$yield_g, cc0 * 0.2)
  expect_equal(pr$yield_percent, cc0 * 0.2 / 2 * 100)
})

test_that("predict_bic keeps the input order and reports dry-weight percentage yield", {
  # 10 g at 20% moisture: 8 g dry, of which 25% extractable -> 6 g insoluble solid
  inpr <- c(pres = 300, temp = 45, D = 0.015, L = 0.015, flow = 1e-4, etoh = 0,
            a0 = 1000, porosity = 0.5, gamma = 0.5, mass_in = 10, moisture = 20, Ng = 8,
            Nm = 0.006, cu = 0.25, xu = 0.25 * 8 / 6, ys = 0.01)
  r <- 0.5; ksas <- 1 / 600; kf <- 1 / 60000
  eq <- function(x3, x1 = NA, x2 = NA) {
    supeRcrit:::fer_cmp_eq(r, ksas, x3, kf, inpr[["xu"]], inpr[["ys"]], inpr[["porosity"]], inpr[["flow"]],
                           inpr[["gamma"]], inpr[["Nm"]], inpr[["a0"]], out = "all", x1 = x1, x2 = x2)
  }
  cmp_pars <- eq(100)[["pars"]] # thetae = 1, qm = 16.67, qn = ca. 46.5
  expect_gt(cmp_pars[["qm"]], 10)
  expect_gt(cmp_pars[["qn"]], 30)
  expect_lt(cmp_pars[["qn"]], 100)

  fake <- list(sim = list(ordt = data.frame(t = 1), mod_pars = c(qm = 1e6, c1 = 0.5, c2 = 0.01)),
               cmp = list(ordt = data.frame(t = 1),
                          mod_pars = c(r = r, ksas = ksas, kf = kf, qm = cmp_pars[["qm"]],
                                       qn = cmp_pars[["qn"]], qs = 30)),
               plots = list(), data = data.frame(), input = inpr, call = quote(bicmod()))

  # Unsorted input covering the DC, CER and FER periods (in that order)
  invisible(capture.output(res <- predict_bic(fake, c(100, 10, 30), units = "sm", get_yields = TRUE)))
  pr <- res$predictions

  expected3 <- c(eq(100)[["y3"]], eq(100, x1 = 10)[["y1"]], eq(100, x2 = 30)[["y2"]])
  expect_equal(pr$cmp3$q, c(100, 10, 30))
  expect_equal(pr$cmp3$yield, expected3)
  expect_equal(pr$cmp3$yield[2], 10 * 0.01 * (1 - exp(-1))) # CER: q * ys * (1 - exp(-1/thetae))
  expect_gt(pr$cmp3$yield[1], pr$cmp3$yield[3])
  # Two-period model: 10 and 30 are before qs = 30 (inclusive), 100 after
  expect_equal(pr$cmp2$yield, c(eq(100)[["y3"]], eq(100, x1 = c(10, 30))[["y1"]]))

  # Simple model, CER period: 10 kg/kg * 0.01 = 0.1 g/g insoluble -> 0.6 g -> 0.6/8 g dry = 7.5%
  expect_equal(pr$sim$yield_mass, c(6, 0.6, 1.8))
  expect_equal(pr$sim$yield_percent, c(75, 7.5, 22.5))
  expect_equal(pr$cmp3$yield_percent, pr$cmp3$yield_mass / 8 * 100)
})

test_that("bicmod treats 'L/h' as litres", {
  skip_if(utils::packageVersion("testthat") < "3.2.0")
  oec <- sfex[[2]][["data"]]
  # 0.6 L/h is 10 mL/min
  res_ml <- bic_captured(mock_bic_sm, oec = oec, oec_vars = c(x = "Time_min", y = "Yield_g"),
                         pars = bic_pars(flow = 10), ro_co2 = 900, mass_flow = FALSE,
                         units = c(flow = "mL/min", resp = "g"))
  res_lh <- bic_captured(mock_bic_sm, oec = oec, oec_vars = c(x = "Time_min", y = "Yield_g"),
                         pars = bic_pars(flow = 0.6), ro_co2 = 900, mass_flow = FALSE,
                         units = c(flow = "L/h", resp = "g"))
  expect_s3_class(res_ml, "fix_kin_capture")
  expect_s3_class(res_lh, "fix_kin_capture")
  expect_equal(res_lh$q, res_ml$q, tolerance = 1e-8)
})

test_that("bicmod derives the CO2 volume fraction from flows in consistent units", {
  skip_if(utils::packageVersion("testthat") < "3.2.0")
  oec <- sfex[[2]][["data"]]
  run <- function(flow, unit, mass_flow) {
    bic_captured(mock_etoh, oec = oec, oec_vars = c(x = "Time_min", y = "Yield_g"),
                 pars = bic_pars(flow = flow, etoh = 0.5), etoh_frac = 0, ro_co2 = 900,
                 mass_flow = mass_flow, units = c(flow = unit, resp = "g"))
  }
  # 10 g/min at 900 g/L is 11.11 mL/min of CO2 against 0.5 mL/min of ethanol
  mass_frac <- (10 / 900 * 1000) / (10 / 900 * 1000 + 0.5)
  res <- run(10, "g/min", TRUE)
  expect_s3_class(res, "fix_kin_capture")
  expect_equal(res$co2_frac, mass_frac, tolerance = 1e-8)
  # 0.6 kg/h is the same 10 g/min
  expect_equal(run(0.6, "kg/h", TRUE)$co2_frac, mass_frac, tolerance = 1e-8)
  # Volumetric flows are used directly: 10 mL/min against 0.5 mL/min
  expect_equal(run(10, "mL/min", FALSE)$co2_frac, 10 / 10.5, tolerance = 1e-8)
  expect_equal(run(0.6, "L/h", FALSE)$co2_frac, 10 / 10.5, tolerance = 1e-8)
  # A very small co-solvent flow is capped at the limit accepted by etoh_dens()
  res <- bic_captured(mock_etoh, oec = oec, oec_vars = c(x = "Time_min", y = "Yield_g"),
                      pars = bic_pars(flow = 10, etoh = 0.001), etoh_frac = 0, ro_co2 = 900,
                      mass_flow = TRUE, units = c(flow = "g/min", resp = "g"))
  expect_equal(res$co2_frac, 0.99)
})

test_that("bicmod ignores the solvent column when a flow rate is given, even with missing yields", {
  skip_if(utils::packageVersion("testthat") < "3.2.0")
  oec <- sfex[[2]][["data"]]
  skip_if(nrow(oec) < 5)
  oec[3, "Yield_g"] <- NA
  res <- bic_captured(mock_bic_sm, oec = oec, oec_vars = c(x = "Time_min", y = "Yield_g", slv = "Solvent_mL"),
                      pars = bic_pars(flow = 10), ro_co2 = 900, mass_flow = TRUE,
                      units = c(flow = "g/min", resp = "g"))
  expect_s3_class(res, "fix_kin_capture")
  expect_length(res$q, nrow(oec) - 1)
})

test_that("bicmod passes 'aggreg' on to the model builders", {
  skip_if(utils::packageVersion("testthat") < "3.2.0")
  oec <- sfex[[2]][["data"]]
  res <- bic_captured(mock_bic_sm, oec = oec, oec_vars = c(x = "Time_min", y = "Yield_g"),
                      pars = bic_pars(flow = 10), ro_co2 = 900, mass_flow = TRUE,
                      units = c(flow = "g/min", resp = "g"), aggreg = "mean")
  expect_s3_class(res, "fix_kin_capture")
  expect_identical(res$aggreg, "mean")
  expect_error(suppressWarnings(bicmod(oec = oec, oec_vars = c(x = "Time_min", y = "Yield_g"),
                                       pars = bic_pars(flow = 10), aggreg = c("aard", "mean"),
                                       draw = FALSE, silent = TRUE)), "aggreg")
})

test_that("bicmod returns a flat list of plots without the complete model", {
  skip_on_cran()
  invisible(capture.output(
    res <- suppressWarnings(bicmod(oec = sfex[[2]][["data"]],
                                   oec_vars = c(x = "Time_min", y = "Yield_g", slv = "Solvent_mL"),
                                   pars = bic_pars(etoh = 0.5), flowpar = c(1.01325, 25), etoh_frac = 0.06,
                                   cumulative = FALSE, mass_flow = FALSE, draw = FALSE, silent = TRUE,
                                   units = c(flow = "none", resp = "g"), modtype = c("sim", "ct")))
  ))
  expect_named(res$plots, c("sim", "sim_time", "ct"))
  is_gg <- vapply(res$plots, function(p) inherits(p, "ggplot") || inherits(p, "ggplot2::ggplot"), logical(1))
  expect_true(all(is_gg))
})

test_that("moderr returns a true root-mean-square error", {
  # Squared errors 0.01 + 0.01 + 0.04 + 0.01 = 0.07 over 4 points (the mean absolute error would be 0.125)
  expect_equal(moderr(act = c(1, 2, 3, 4), pred = c(1.1, 1.9, 3.2, 3.9))[["rmse"]], sqrt(0.07 / 4))
  # Errors of 3 and 4: sqrt((9 + 16) / 2)
  expect_equal(moderr(act = c(1, 1), pred = c(4, 5))[["rmse"]], sqrt(12.5))
})

test_that("ktsmod uses a supplied water density only at extraction conditions", {
  skip_if(utils::packageVersion("testthat") < "3.2.0")
  pars <- c(pres = 15, temp = 100, flow = 2, c0 = 77, m_in = 2, f = 0.3)
  # q = t * flow * rho / 1e6 / (m_in / 1000) = t * rho / 1000 for 2 mL/min and 2 g
  res <- kts_captured_q(oec = tws_oec, oec_vars = c(x = "Time_min", y = "Yield"), pars = pars,
                        units = c(flow = "mL/min", resp = "permille"), mass_flow = FALSE, ro_h2o = 900)
  expect_s3_class(res, "fix_kin_capture")
  expect_equal(res$q, tws_t * 900 / 1000, tolerance = 1e-8)

  # Flow measured elsewhere: the density at those conditions is used instead
  res <- kts_captured_q(oec = tws_oec, oec_vars = c(x = "Time_min", y = "Yield"), pars = pars,
                        units = c(flow = "mL/min", resp = "permille"), mass_flow = FALSE, ro_h2o = 900,
                        flowpar = c(1.01325, 25))
  expect_s3_class(res, "fix_kin_capture")
  expect_equal(res$q, tws_t * h2o_dens(temp = 25, pres = 1.01325) / 1000, tolerance = 1e-8)

  # A mass flow needs no density at all
  res <- kts_captured_q(oec = tws_oec, oec_vars = c(x = "Time_min", y = "Yield"), pars = pars,
                        units = c(flow = "g/min", resp = "permille"), mass_flow = TRUE, ro_h2o = 900)
  expect_s3_class(res, "fix_kin_capture")
  expect_equal(res$q, tws_t * 2 / 2)
})

test_that("predict_kts rejects a moisture content of 100% or more", {
  fake <- list(tws = list(mod_pars = c(c0 = 77, f = 0.3, k1 = 0.2, k2 = 0.02)),
               plots = list(), data = data.frame(),
               input = c(pres = 15, temp = 100, flow = 2 / 1000 / 60, c0 = 77, mass_in = 2, m = 8),
               units = c(flow = "g/min", response = "permille"),
               call = quote(ktsmod()))
  expect_error(predict_kts(fake, c(10, 30), moisture = 100), "moisture")
  expect_error(predict_kts(fake, c(10, 30), moisture = -5), "moisture")
  invisible(capture.output(res <- predict_kts(fake, c(10, 30), moisture = 99)))
  expect_true(all(is.finite(res$predictions$yield_percent)))
})
