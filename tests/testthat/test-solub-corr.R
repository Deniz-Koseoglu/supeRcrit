# Semi-empirical solubility correlations (solub_corr_*) and engine calibration (solub_calibrate).

# Synthetic grid with a fixed density column (so the generating equations are written independently
# of the package's design matrices and no EoS call is needed).
.syn_grid <- function(x_levels = 0) {
  g <- expand.grid(P = seq(100, 350, by = 25), T = c(308.15, 318.15, 328.15, 338.15), x_cs = x_levels)
  # a smooth, realistic-looking density surface (g/L); exact values are irrelevant for recovery
  g$rho <- 1000 * (1 - exp(-g$P / 120)) * (1 - 0.004 * (g$T - 308.15)) - 60
  g
}

test_that("each correlation recovers its own coefficients from noise-free synthetic data", {
  g <- .syn_grid(); T <- g$T; P <- g$P; r <- g$rho
  truth <- list(
    chrastil = list(c(k = 4.5, A = -5000, B = -20), 4.5 * log(r) - 5000 / T - 20),
    del_valle_aguilera = list(c(k = 5, a = -30, b = 2000, c = -1.5e6),
                              5 * log(r) - 30 + 2000 / T - 1.5e6 / T^2),
    adachi_lu = list(c(e0 = 8, e1 = -0.008, e2 = 4e-6, A = -5000, B = -20),
                     (8 - 0.008 * r + 4e-6 * r^2) * log(r) - 5000 / T - 20),
    mst = list(c(A = -10000, B = 3, C = 20), (-10000 + 3 * r + 20 * T) / T - log(P)),
    bartle = list(c(A = 15, B = -6000, C = 0.01), 15 - 6000 / T + 0.01 * (r - 700) - log(P)),
    kumar_johnston = list(c(a = -5, b = 0.008, c = -2000), -5 + 0.008 * r - 2000 / T))
  for (m in names(truth)) {
    d <- data.frame(T = T, P = P, rho = r, y = exp(truth[[m]][[2]]))
    expect_true(all(d$y > 0 & d$y < 1), info = m)
    f <- solub_corr_fit(d, m)
    expect_s3_class(f, "solub_corr")
    expect_equal(f$coefficients, truth[[m]][[1]], tolerance = 1e-6, info = m)
    expect_lt(f$aard, 1e-6)
    expect_equal(f$r2, 1, tolerance = 1e-10)
  }
})

test_that("co-solvent models recover coefficients (chrastil_cs, mst + D x_cs)", {
  g <- .syn_grid(c(0.01, 0.03, 0.05)); T <- g$T; P <- g$P; r <- g$rho; x <- g$x_cs
  d1 <- data.frame(T = T, P = P, rho = r, x_cs = x,
                   y = exp(4.5 * log(r) - 5000 / T - 20 + 0.8 * log(x)))
  f1 <- solub_corr_fit(d1, "chrastil_cs")
  expect_equal(f1$coefficients, c(k = 4.5, A = -5000, B = -20, C = 0.8), tolerance = 1e-6)
  d2 <- data.frame(T = T, P = P, rho = r, x_cs = x,
                   y = exp((-10000 + 3 * r + 20 * T + 20000 * x) / T - log(P)))
  f2 <- solub_corr_fit(d2, "mst")
  expect_true(f2$cosolvent_term)
  expect_equal(f2$coefficients, c(A = -10000, B = 3, C = 20, D = 20000), tolerance = 1e-6)
  # chrastil_cs refuses pure-CO2 data
  expect_error(solub_corr_fit(d1[, c("T", "P", "rho", "y")], "chrastil_cs"), "co-solvent")
})

test_that("temperature in Celsius and alternative column names are accepted", {
  g <- .syn_grid()
  d <- data.frame(temp_C = g$T - 273.15, pres_bar = g$P, rho = g$rho,
                  y2 = exp(4.5 * log(g$rho) - 5000 / g$T - 20))
  f <- solub_corr_fit(d, "chrastil")
  expect_equal(unname(f$coefficients["A"]), -5000, tolerance = 1e-6)
  d2 <- data.frame(T = g$T - 273.15, P = g$P, rho = g$rho, y = d$y2)
  f2 <- solub_corr_fit(d2, "chrastil", T_unit = "C")
  expect_equal(f2$coefficients, f$coefficients, tolerance = 1e-10)
})

test_that("chrastil model matches chrastil_fit()", {
  d <- solubility_source_data()
  fl <- d[which(d$matched_name == "Fluoranthene" & is.na(d$cosolvent) & d$T_K > 305), c("T_K", "P_bar", "y")]
  f <- suppressWarnings(solub_corr_fit(fl, "chrastil"))
  cf <- chrastil_fit(data.frame(S = f$data$y, T_K = f$data$T, rho = f$data$rho))
  expect_equal(unname(f$coefficients[c("k", "A", "B")]), c(cf$k, cf$A, cf$B), tolerance = 1e-8)
  expect_equal(f$aard, cf$aard, tolerance = 1e-8)
  # and the density it used is chrastil_fit's own default (Span-Wagner) density
  cf2 <- suppressWarnings(chrastil_fit(data.frame(S = fl$y, T_K = fl$T_K, temp_C = fl$T_K - 273.15,
                                                  pres_bar = fl$P_bar)))
  expect_equal(c(cf2$k, cf2$A, cf2$B), c(cf$k, cf$A, cf$B), tolerance = 1e-8)
})

test_that("fits on a real compound give finite AARD; compare ranks and plots", {
  d <- solubility_source_data()
  cf <- d[which(tolower(d$matched_name) == "caffeine" & is.na(d$cosolvent) & !is.na(d$y) & grepl("Johannsen", d$source)),
          c("T_K", "P_bar", "y")]
  expect_gt(nrow(cf), 15)
  cmp <- suppressWarnings(solub_corr_compare(cf))
  expect_setequal(cmp$table$model, c("chrastil", "del_valle_aguilera", "adachi_lu", "mst", "bartle", "kumar_johnston"))
  expect_true(all(is.finite(cmp$table$aard)))
  expect_true(all(cmp$table$aard < 100))
  expect_equal(min(cmp$table$delta_aic), 0)
  expect_s3_class(cmp$parity, "ggplot")
  expect_s3_class(cmp$isotherms, "ggplot")
  expect_true(all(is.finite(cmp$fits$mst$se)))
})

test_that("real co-solvent data (palmitic acid + ethanol) fit with chrastil_cs and mst", {
  d <- solubility_source_data()
  s <- d[which(grepl("palmitic", d$solute) & tolower(d$cosolvent) == "ethanol" & !is.na(d$y)), ]
  s$x_cs <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*mol\\s*%.*$", "\\1", s$cosolvent_fraction))) / 100
  s <- s[is.finite(s$x_cs) & s$x_cs > 0, c("T_K", "P_bar", "y", "x_cs")]
  skip_if(nrow(s) < 8 || length(unique(s$x_cs)) < 2, "co-solvent data not available")
  f1 <- suppressWarnings(solub_corr_fit(s, "chrastil_cs"))
  f2 <- suppressWarnings(solub_corr_fit(s, "mst"))
  expect_true(is.finite(f1$aard) && is.finite(f2$aard))
  expect_gt(unname(f1$coefficients["C"]), 0)       # entrainer raises solubility
  expect_true(f2$cosolvent_term)
  cmp <- suppressWarnings(solub_corr_compare(s))
  expect_true("chrastil_cs" %in% cmp$table$model)
  expect_match(cmp$table$note[cmp$table$model == "del_valle_aguilera"], "not identifiable")   # only 2 isotherms
})

test_that("range flags mark extrapolation", {
  g <- .syn_grid()
  d <- data.frame(T = g$T, P = g$P, rho = g$rho, y = exp(4.5 * log(g$rho) - 5000 / g$T - 20))
  f <- solub_corr_fit(d, "chrastil")
  p <- solub_corr_predict(f, T = c(318.15, 318.15, 360, 318.15), P = c(200, 200, 200, 500),
                          rho = c(800, 800, 800, 990))
  expect_equal(p$in_range, c(TRUE, TRUE, FALSE, FALSE))
  expect_match(p$flag[3], "T")
  expect_match(p$flag[4], "P")
  expect_match(p$flag[4], "rho")
  expect_identical(p$flag[1], "")
  expect_equal(p$y[1], exp(4.5 * log(800) - 5000 / 318.15 - 20), tolerance = 1e-10)
  # predict method (called directly: S3 registration needs document())
  pm <- predict.solub_corr(f)
  expect_equal(pm$y, f$data$y_fit, tolerance = 1e-10)
  expect_true(all(pm$in_range))
  # density from the EoS when rho is not given
  p2 <- solub_corr_predict(f, T = 45, P = 200, T_unit = "C")
  expect_equal(p2$rho, unname(co2dens(200, 45, "g/L", "spanwagner")[["rho"]]), tolerance = 1e-8)
})

test_that("unidentifiable terms are fixed at zero with a warning (single isotherm)", {
  g <- .syn_grid(); g <- g[g$T == 318.15, ]
  d <- data.frame(T = g$T, P = g$P, rho = g$rho, y = exp(-12 + 0.008 * g$rho))
  expect_warning(f <- solub_corr_fit(d, "kumar_johnston"), "not identifiable")
  expect_equal(f$aard, 0, tolerance = 1e-8)
  expect_equal(unname(f$coefficients["b"]), 0.008, tolerance = 1e-8)
})

test_that("calibration passes exactly through a single anchor point", {
  eng <- function(T, P) 1e-4 * (P / 100)^2 * exp(-(T - 300) / 50)
  cal <- solub_calibrate(eng, T_ref = 320, P_ref = 200, y_ref = 7e-4)
  expect_s3_class(cal, "solub_calib")
  expect_identical(cal$method, "shift")
  expect_equal(cal$predict(320, 200)$y, 7e-4, tolerance = 1e-12)
  expect_equal(cal$aard_anchor_after, 0, tolerance = 1e-10)
  # constant log-shift elsewhere
  pp <- cal$predict(c(310, 330), c(150, 300))
  expect_equal(log(pp$y) - log(pp$y_engine), rep(log(7e-4 / eng(320, 200)), 2), tolerance = 1e-12)
  # several anchors -> ln-linear correction recovers a known distortion
  Ta <- c(310, 320, 330, 315); Pa <- c(120, 200, 300, 250)
  yt <- exp(1 + 0.8 * log(eng(Ta, Pa)))
  cal2 <- solub_calibrate(eng, T_ref = Ta, P_ref = Pa, y_ref = yt)
  expect_identical(cal2$method, "linear")
  expect_equal(unname(cal2$correction), c(1, 0.8), tolerance = 1e-8)
})

test_that("calibration of a named engine reproduces the anchor; unknown compounds error clearly", {
  cal <- solub_calibrate("csp", "FLUORANTHENE", T_ref = 328.15, P_ref = 243.2, y_ref = 6.28e-4)
  expect_equal(cal$engine, "csp")
  expect_equal(cal$predict(328.15, 243.2)$y, 6.28e-4, tolerance = 1e-10)
  expect_error(solub_calibrate("csp", "not-a-real-compound-xyz", 320, 200, 1e-4), "not in the CSP database")
  expect_error(solub_calibrate("ocrsphi", "not-a-real-compound-xyz", 320, 200, 1e-4), "openCOSMO-RS-Phi")
})

test_that("one-point calibration reduces held-out error for most compounds (CSP)", {
  d <- solubility_source_data()
  pc <- d[is.na(d$cosolvent) & !is.na(d$y) & (is.na(d$phase) | d$phase == "SFV"), ]
  cmpds <- c(Fluoranthene = "FLUORANTHENE", Triphenylene = "TRIPHENYLENE", Acenaphthene = "ACENAPHTHENE",
             Pyrene = "PYRENE", `Benzoic Acid` = "BENZOIC ACID")
  better <- logical(0)
  for (nm in names(cmpds)) {
    sub <- pc[which(tolower(pc$matched_name) == tolower(nm)), ]
    src <- names(sort(table(sub$source), decreasing = TRUE))[1]
    sub <- sub[sub$source == src & sub$T_K > 304.2, c("T_K", "P_bar", "y")]
    sub <- sub[!duplicated(sub[, 1:2]), ]
    z <- cbind(scale(sub$T_K), scale(sub$P_bar)); z[is.na(z)] <- 0
    ia <- which.min(rowSums(z^2))                       # anchor at mid conditions
    cal <- solub_calibrate("csp", cmpds[[nm]], sub$T_K[ia], sub$P_bar[ia], sub$y[ia])
    rest <- sub[-ia, ]
    p <- cal$predict(rest$T_K, rest$P_bar)
    ok <- is.finite(p$y_engine) & p$y_engine > 0
    before <- mean(abs(p$y_engine[ok] - rest$y[ok]) / rest$y[ok])
    after <- mean(abs(p$y[ok] - rest$y[ok]) / rest$y[ok])
    better[nm] <- after < before
  }
  expect_gte(sum(better), 4)
})
