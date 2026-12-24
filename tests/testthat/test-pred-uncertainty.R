# Empirical prediction intervals (R/pred_uncertainty.R): pred_interval(), pred_residuals(), pred_uncertainty_table().

test_that("pred_interval returns a well-formed, vectorised result", {
  r <- pred_interval(c(400, 500, NA), "Tb", "JR_corr")
  expect_s3_class(r, "data.frame")
  expect_named(r, c("value", "lower", "upper", "level", "property", "method", "scale", "n"))
  expect_equal(nrow(r), 3)
  expect_true(all(r$n > 1000))
  expect_true(all(is.na(r[3, c("lower", "upper")])))
  # absolute scale: the offsets are the same for every value
  expect_equal(r$lower[2] - r$lower[1], 100, tolerance = 1e-9)
  # aliases resolve to canonical names
  expect_equal(pred_interval(350, "tm", "ml")$method, "gcm_mp")
  expect_equal(pred_interval(25, "Hfus", "gcm_fusion")$method, "CHICKOS_FUS")
  expect_equal(pred_interval(1e-4, "log10_solubility", "CSP-2021")$method, "csp")
})

test_that("intervals contain the reported value (all app-relevant methods)", {
  u <- pred_uncertainty_table(cv = FALSE)
  contains0 <- u$lower_offset <= 0 & u$upper_offset >= 0
  # Only the Zhao VDW set fails (its 'experimental' values are the method's own tabulated volumes, so the
  # residuals are a ~0.01 % one-sided rounding offset) — every method the app shows a range for contains 0.
  expect_true(all(contains0 | (u$property == "VDW" & u$method == "ZHAO")))
  vals <- list(Tb = 450, Tc = 700, Pc = 35, Vc = 450, VDW = 150, dD = 17, dP = 6, dHB = 9, Tm = 380,
               Hvap = 70, Hfus = 28, solubility = 3e-4)
  for (i in which(contains0 & u$stratum == "")) {
    v <- vals[[u$property[i]]]
    r <- pred_interval(v, u$property[i], u$method[i], quiet = TRUE)
    expect_true(r$lower <= v && v <= r$upper, info = paste(u$property[i], u$method[i]))
    if (u$scale[i] != "absolute") expect_true(r$lower > 0, info = paste(u$property[i], u$method[i]))
  }
})

test_that("intervals widen (nest) as the level increases", {
  for (pm in list(c("Tb", "NL04"), c("Pc", "JR"), c("dHB", "SP12"), c("Tm", "gcm_mp"), c("Hfus", "CHICKOS_FUS"),
                  c("solubility", "csp"), c("solubility", "ocrsphi_psat"), c("solubility", "makarov"))) {
    a <- pred_interval(1e-3 * (pm[1] == "solubility") + 300 * (pm[1] != "solubility"), pm[1], pm[2], level = 0.5)
    b <- pred_interval(a$value, pm[1], pm[2], level = 0.9)
    cc <- pred_interval(a$value, pm[1], pm[2], level = 0.98)
    expect_true(b$lower <= a$lower && b$upper >= a$upper, info = paste(pm, collapse = "/"))
    expect_true(cc$lower <= b$lower && cc$upper >= b$upper, info = paste(pm, collapse = "/"))
    expect_gt(b$upper - b$lower, a$upper - a$lower)
  }
  expect_error(pred_interval(1, "Tb", "JR", level = 1.2), "level")
})

test_that("coverage on the validation sets matches the nominal level", {
  for (pm in list(c("Tb", "JR_corr"), c("Tc", "NL07"), c("Pc", "NL07"), c("Vc", "JR"), c("dP", "SP08"),
                  c("Tm", "gcm_mp"), c("Hvap", "gcm_hvap"), c("Hfus", "CHICKOS_FUS"), c("solubility", "makarov"),
                  c("solubility", "csp"), c("solubility", "ocrsphi_raw"), c("solubility", "ocrsphi_psat"),
                  c("solubility", "CHRASTIL"))) {
    s <- pred_residuals(pm[1], pm[2])
    expect_false(is.null(s), info = paste(pm, collapse = "/"))
    for (lev in c(0.8, 0.9)) {
      r <- pred_interval(s$predicted, pm[1], pm[2], level = lev, log10 = pm[1] == "solubility")
      hit <- s$experimental >= r$lower & s$experimental <= r$upper
      w <- 1 / as.numeric(table(s$compound)[s$compound])
      cov_w <- sum(w * hit) / sum(w)                          # compound-weighted (how the quantiles are taken)
      expect_equal(cov_w, lev, tolerance = 0.02, info = paste(pm[1], pm[2], lev))
      expect_equal(mean(hit), lev, tolerance = 0.08, info = paste(pm[1], pm[2], lev, "point-level"))
    }
  }
})

test_that("pred_uncertainty_table lists every method with sane statistics and honest CV coverage", {
  u <- pred_uncertainty_table(level = 0.9)
  expect_true(all(c("property", "method", "n", "n_compounds", "bias", "rmse", "lower_offset", "upper_offset",
                    "half_width", "coverage", "cv_coverage") %in% names(u)))
  need <- c("Tb|JR_corr", "Tb|NL04", "Tc|NL07", "Pc|JR", "Vc|NL07", "dD|SP08", "dP|SP12", "dHB|SP_ENK", "VDW|BND",
            "Tm|gcm_mp", "Hvap|gcm_hvap", "Hfus|CHICKOS_FUS", "solubility|makarov", "solubility|csp",
            "solubility|ocrsphi_raw", "solubility|ocrsphi_psat", "solubility|CHRASTIL")
  expect_true(all(need %in% paste(u$property, u$method, sep = "|")))
  expect_true(all(u$rmse >= abs(u$bias)))
  expect_true(all(abs(u$coverage - 0.9) < 0.05))
  main <- u$stratum == "" & u$n_compounds >= 40
  expect_true(all(u$cv_coverage[main] > 0.82, na.rm = TRUE))
  # CSP residual set was derived from the source data (cached rds) for many compounds
  cs <- u[u$property == "solubility" & u$method == "csp", ]
  expect_gt(cs$n, 1000); expect_gt(cs$n_compounds, 50)
  expect_true(cs$half_width > 0.3 && cs$half_width < 3)
})

test_that("solubility intervals are multiplicative and the log10 input mode round-trips", {
  a <- pred_interval(c(1e-5, 1e-3), "solubility", "csp")
  expect_equal(a$lower[2] / a$lower[1], 100, tolerance = 1e-9)
  b <- pred_interval(log10(1e-3), "solubility", "csp", log10 = TRUE)
  expect_equal(10^b$lower, a$lower[2], tolerance = 1e-9)
  expect_true(all(is.na(pred_interval(c(0, -1), "solubility", "csp")$lower)))
})

test_that("missing residual sets degrade to NA bounds", {
  expect_warning(r <- pred_interval(400, "Tb", "HKR_STW"), "No validation residuals")
  expect_equal(r$n, 0L); expect_true(is.na(r$lower) && is.na(r$upper))
  expect_silent(pred_interval(400, "Tb", "HKR_STW", quiet = TRUE))
  expect_null(pred_residuals("Tb", "nonexistent"))
})

test_that("openCOSMO-RS-Phi route and dHfus reliability tier select the right residual subset", {
  d <- ocrsphi_data()
  raw <- d$meta$compound[grepl("raw solubility", d$meta$calibration)][1]
  psat <- d$meta$compound[grepl("Psat\\+vliq fit", d$meta$calibration)][1]
  skip_if(is.na(raw) || is.na(psat), "no raw/Psat-route compounds in the bundle")
  expect_equal(pred_interval(1e-4, "solubility", "ocrsphi", compound = raw)$method, "ocrsphi_raw")
  expect_equal(pred_interval(1e-4, "solubility", "ocrsphi", compound = psat)$method, "ocrsphi_psat")
  expect_equal(pred_interval(1e-4, "solubility", "ocrsphi")$method, "ocrsphi_psat")
  g <- pred_interval(30, "Hfus", "CHICKOS_FUS", tier = "good")
  f <- pred_interval(30, "Hfus", "CHICKOS_FUS", tier = "fair")
  all <- pred_interval(30, "Hfus", "CHICKOS_FUS")
  expect_lt(g$n, all$n); expect_lt(f$n, all$n)
  expect_false(isTRUE(all.equal(c(g$lower, g$upper), c(f$lower, f$upper))))
  # a tier with < 20 compounds falls back to the pooled set
  expect_equal(pred_interval(30, "Hfus", "CHICKOS_FUS", tier = "poor")$n, all$n)
})
