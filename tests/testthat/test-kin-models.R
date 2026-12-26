#Tests for the extended kinetics toolbox (R/kin_models.R, R/kin_uncertainty.R)

kin_gen <- function(model, x, pars, const = list()) {
  def <- supeRcrit:::.kin_def(model)
  cc <- def$prep(const)
  if (model == "shrinking_core" && is.null(cc$tmax)) cc$tmax <- max(x)
  def$fun(x, pars, cc)
}

kin_truth <- list(
  logistic = c(m0 = 5, b = 0.03, tm = 20),
  esquivel = c(e_lim = 6, b = 40),
  zekovic = c(e_lim = 5, k = 0.02),
  pkm = c(e_w = 2, k_w = 0.1, e_d = 3, k_d = 0.008),
  spline = c(b0 = 0, a1 = 0.05, a2 = 0.015, a3 = 0.003, x1 = 52, x2 = 140),
  hot_ball = c(De = 2e-12, y_inf = 5)
)
kin_const <- list(hot_ball = list(dp = 5e-4))
x_syn <- seq(0, 240, by = 15)

test_that("each model recovers its parameters from noise-free synthetic data", {
  for (m in names(kin_truth)) {
    cst <- if (is.null(kin_const[[m]])) list() else kin_const[[m]]
    y <- kin_gen(m, x_syn, kin_truth[[m]], cst)
    f <- kin_fit(x_syn, y, model = m, const = cst)
    expect_s3_class(f, "kin_fit")
    expect_equal(f$pars[names(kin_truth[[m]])], kin_truth[[m]], tolerance = 1e-6, info = m)
    expect_gt(f$metrics[["r2"]], 1 - 1e-10)
    expect_true(f$convergence$converged, info = m)
    expect_equal(nrow(f$curve), 200)
  }
})

test_that("each model recovers its parameters from slightly noisy data", {
  set.seed(123)
  for (m in names(kin_truth)) {
    cst <- if (is.null(kin_const[[m]])) list() else kin_const[[m]]
    y0 <- kin_gen(m, x_syn, kin_truth[[m]], cst)
    y <- y0 + c(0, stats::rnorm(length(x_syn) - 1, 0, 0.005 * max(y0)))
    f <- kin_fit(x_syn, y, model = m, const = cst)
    tr <- kin_truth[[m]]
    nz <- tr != 0
    expect_true(all(abs(f$pars[names(tr)][nz] / tr[nz] - 1) < 0.25), info = m)
    expect_gt(f$metrics[["r2"]], 0.999)
  }
})

test_that("one-parameter Zekovic form and fixed parameters work", {
  y <- kin_gen("zekovic", x_syn, c(e_lim = 5, k = 0.02))
  f <- kin_fit(x_syn, y, model = "zekovic", fixed = c(e_lim = 5))
  expect_equal(f$fit_pars, "k")
  expect_equal(f$pars[["k"]], 0.02, tolerance = 1e-8)
  expect_equal(f$metrics[["k"]], 1)
})

test_that("kin_fit is deterministic and restores the RNG state", {
  y <- kin_gen("pkm", x_syn, kin_truth$pkm)
  set.seed(42)
  s0 <- .Random.seed
  f1 <- kin_fit(x_syn, y, model = "pkm", seed = 7)
  expect_identical(.Random.seed, s0)
  f2 <- kin_fit(x_syn, y, model = "pkm", seed = 7)
  expect_identical(f1$pars, f2$pars)
})

test_that("hot-ball series converges and matches the short-time solution", {
  hb <- supeRcrit:::.kin_hotball_frac
  tau <- c(0.01, 0.02, 0.05, 0.1, 0.3, 1, 2)
  expect_equal(hb(tau, nterms = 50), hb(tau, nterms = 100), tolerance = 1e-14)
  #Short-time branch vs a long (2000-term) series in the region where the series is slow
  ts <- c(1e-4, 1e-3, 5e-3, 0.0099)
  expect_equal(hb(ts), hb(ts, nterms = 2000, tau_switch = 0), tolerance = 1e-6)
  expect_equal(hb(0), 0)
  expect_equal(hb(50), 1, tolerance = 1e-12)
  #Continuity across the switch
  expect_lt(abs(hb(0.01 - 1e-12) - hb(0.01)), 1e-9)
})

test_that("shrinking-core model respects mass balance and recovers De and kf", {
  cst <- list(dp = 5e-4, eps = 0.4, L = 0.15, D = 0.03, mass_in = 50, flow = 10, ys = 0.005, x0 = 0.1,
              pres = 300, temp = 40, nz = 15, nt = 150, tmax = 300)
  x <- seq(0, 300, 20)
  cc <- supeRcrit:::.kin_prep_sc(cst)
  expect_equal(cc$rho, co2dens(300, 40)[["rho"]])
  #Fraction can never exceed the solubility-limited (CER) maximum, also at very large Biot numbers
  Fmax <- pmin(1, (cst$flow / 1000 / 60 * cst$ys) / (cst$x0 * cst$mass_in / 1000) * x * 60)
  for (pp in list(c(1e-12, 1e-4), c(1e-11, 1e-5), c(1e-10, 1e-6))) {
    Fv <- supeRcrit:::.kin_sc_frac(x * 60, pp[1], pp[2], cc)
    expect_true(all(Fv <= Fmax + 1e-9))
    expect_true(all(diff(Fv) >= -1e-12))
  }
  y <- kin_gen("shrinking_core", x, c(De = 1e-11, kf = 2e-5, y_inf = 5), cst)
  f <- kin_fit(x, y, model = "shrinking_core", const = cst, fixed = c(y_inf = 5))
  expect_equal(f$pars[c("De", "kf")], c(De = 1e-11, kf = 2e-5), tolerance = 1e-5)
  expect_equal(f$derived[["Bi"]], 2e-5 * 2.5e-4 / 1e-11, tolerance = 1e-5)
})

test_that("global fit recovers a shared parameter", {
  set.seed(11)
  ks <- 0.015
  einf <- c(A = 3, B = 5, C = 8)
  curves <- lapply(einf, function(e) {
    y0 <- kin_gen("zekovic", x_syn, c(e_lim = e, k = ks))
    data.frame(x = x_syn, y = y0 + c(0, stats::rnorm(length(x_syn) - 1, 0, 0.01)))
  })
  gf <- kin_global_fit(curves, model = "zekovic", shared = "k")
  expect_s3_class(gf, "kin_global_fit")
  expect_equal(gf$shared[["k"]], ks, tolerance = 0.03)
  expect_equal(unname(gf$pars$e_lim), unname(einf), tolerance = 0.03)
  expect_true(all(gf$pars$k == gf$shared[["k"]]))
  expect_gt(gf$sharing_test[["p_value"]], 0.01)

  #Noise-free hot-ball curves with different radii sharing De
  De <- 3e-12
  hbc <- list(r1 = list(dp = 4e-4), r2 = list(dp = 6e-4), r3 = list(dp = 8e-4))
  curves2 <- lapply(names(hbc), function(nm) data.frame(x = x_syn, y = kin_gen("hot_ball", x_syn, c(De = De, y_inf = 4), hbc[[nm]])))
  names(curves2) <- names(hbc)
  gh <- kin_global_fit(curves2, model = "hot_ball", shared = "De", const = hbc)
  expect_equal(gh$shared[["De"]], De, tolerance = 1e-6)
  pr <- kin_predict(gh, c(30, 60))
  expect_equal(nrow(pr), 6)
  expect_true(all(is.finite(pr$y)))
})

test_that("global fits work for logistic and pkm with shared parameters", {
  set.seed(5)
  cl <- lapply(c(a = 4, b = 6), function(m0) {
    y0 <- kin_gen("logistic", x_syn, c(m0 = m0, b = 0.03, tm = 20))
    data.frame(x = x_syn, y = y0 + c(0, stats::rnorm(length(x_syn) - 1, 0, 0.01)))
  })
  gl <- kin_global_fit(cl, model = "logistic", shared = "b")
  expect_equal(gl$shared[["b"]], 0.03, tolerance = 0.1)
  cp <- lapply(c(a = 2, b = 3), function(ew) {
    data.frame(x = x_syn, y = kin_gen("pkm", x_syn, c(e_w = ew, k_w = 0.1, e_d = 3, k_d = 0.008)))
  })
  gp <- kin_global_fit(cp, model = "pkm", shared = c("k_w", "k_d", "e_d"))
  expect_equal(gp$shared[c("k_w", "k_d", "e_d")], c(k_w = 0.1, k_d = 0.008, e_d = 3), tolerance = 1e-5)
})

test_that("global fits with a single free (shared) parameter work and seeded starts are unchanged", {
  #Regression: one shared parameter with the others fixed made the random-start matrix 1 x nstart
  set.seed(9)
  cl <- lapply(c(a = 1, b = 2, c = 3), function(i)
    data.frame(x = x_syn, y = kin_gen("zekovic", x_syn, c(e_lim = 5, k = 0.02)) + c(0, stats::rnorm(length(x_syn) - 1, 0, 0.01))))
  gz <- kin_global_fit(cl, model = "zekovic", shared = "k", fixed = c(e_lim = 5))
  expect_length(gz$estimates, 1)
  expect_equal(gz$shared[["k"]], 0.02, tolerance = 0.01)
  expect_equal(gz$sharing_test[["df1"]], 2)
  gh <- kin_global_fit(cl, model = "hot_ball", shared = "De", fixed = c(y_inf = 5), const = list(dp = 5e-4))
  expect_length(gh$estimates, 1)
  #The row-wise start matrix draws the random numbers in the same order as the former t(replicate(...)) form
  th0 <- c(a = 1, b = -2, c = 0.5); sdv <- c(0.1, 0.2, 0.3)
  set.seed(4); old <- t(replicate(6, th0 + stats::rnorm(3, 0, sdv)))
  set.seed(4); new <- matrix(replicate(6, th0 + stats::rnorm(3, 0, sdv)), nrow = 6, byrow = TRUE)
  expect_identical(unname(old), new)
})

test_that("hessian confidence intervals cover the true values", {
  set.seed(2024)
  tr <- c(e_lim = 5, k = 0.02)
  y0 <- kin_gen("zekovic", x_syn, tr)
  y <- y0 + c(0, stats::rnorm(length(x_syn) - 1, 0, 0.05))
  f <- kin_fit(x_syn, y, model = "zekovic")
  u <- kin_uncertainty(f, method = "hessian")
  expect_s3_class(u, "kin_uncertainty")
  expect_true(all(u$table$lower <= tr & u$table$upper >= tr))
  expect_true(all(u$table$se > 0))
  expect_equal(dim(u$corr), c(2, 2))
  un <- kin_uncertainty(f, method = "hessian", hessian = "numerical")
  expect_equal(un$table$se, u$table$se, tolerance = 0.05)
  #Global fit uncertainty
  curves <- lapply(c(A = 3, B = 6), function(e) {
    data.frame(x = x_syn, y = kin_gen("zekovic", x_syn, c(e_lim = e, k = 0.02)) + c(0, stats::rnorm(length(x_syn) - 1, 0, 0.03)))
  })
  gf <- kin_global_fit(curves, model = "zekovic", shared = "k")
  ug <- kin_uncertainty(gf)
  kr <- ug$table[ug$table$parameter == "k", ]
  expect_true(kr$lower <= 0.02 && kr$upper >= 0.02)
})

test_that("bootstrap uncertainty is seeded, restores RNG and agrees with hessian", {
  set.seed(77)
  y <- kin_gen("esquivel", x_syn, c(e_lim = 6, b = 40)) + c(0, stats::rnorm(length(x_syn) - 1, 0, 0.05))
  f <- kin_fit(x_syn, y, model = "esquivel")
  s0 <- .Random.seed
  b1 <- kin_uncertainty(f, method = "bootstrap", n = 60, seed = 3)
  expect_identical(.Random.seed, s0)
  b2 <- kin_uncertainty(f, method = "bootstrap", n = 60, seed = 3)
  expect_identical(b1$boot, b2$boot)
  expect_equal(b1$n_success, 60)
  h <- kin_uncertainty(f)
  expect_true(all(b1$table$se / h$table$se > 0.4 & b1$table$se / h$table$se < 2.5))
})

test_that("identifiability warning is raised for strongly correlated parameters", {
  #Hot-ball curve observed only in its short-time (sqrt t) regime: only y_inf*sqrt(De) is identifiable
  x <- seq(0, 30, 3)
  set.seed(9)
  y <- kin_gen("hot_ball", x, c(De = 1e-13, y_inf = 5), list(dp = 1e-3)) * (1 + stats::rnorm(length(x), 0, 0.01))
  f <- kin_fit(x, y, model = "hot_ball", const = list(dp = 1e-3))
  expect_warning(u <- kin_uncertainty(f), "identifiability")
  expect_true(length(u$flags) > 0)
})

test_that("kin_pt_model reproduces an exactly quadratic parameter surface", {
  runs <- expand.grid(pres = c(150, 250, 350), temp = c(40, 50, 60))
  fe <- function(P, T) 2 + 0.01 * P - 0.03 * T + 1e-5 * P^2 + 2e-4 * T^2 - 5e-5 * P * T
  fk <- function(P, T) 0.01 + 4e-5 * P + 2e-4 * T - 3e-8 * P^2 - 1e-6 * T^2 + 1e-7 * P * T
  pars <- data.frame(runs, e_lim = fe(runs$pres, runs$temp), k = fk(runs$pres, runs$temp))
  xs <- seq(0, 300, 10)
  pt <- kin_pt_model(pars = pars, model = "zekovic", new_pres = c(200, 300), new_temp = c(45, 55), x = xs)
  expect_equal(pt$fit_stats$r2, c(1, 1), tolerance = 1e-10)
  expect_equal(pt$predicted_pars$e_lim, fe(c(200, 300), c(45, 55)), tolerance = 1e-10)
  expect_equal(pt$predicted_pars$k, fk(c(200, 300), c(45, 55)), tolerance = 1e-10)
  exp_curve <- kin_gen("zekovic", xs, c(e_lim = fe(200, 45), k = fk(200, 45)))
  expect_equal(pt$curves$y[pt$curves$pres == 200], exp_curve, tolerance = 1e-10)
  expect_true(all(pt$extrapolation$in_hull))
  #Extrapolation warning
  expect_warning(kin_pt_model(pars = pars, model = "zekovic", new_pres = 450, new_temp = 50, x = xs), "extrapolates")
  #From a list of kin_fit objects (P, T taken from const)
  fits <- lapply(seq_len(nrow(runs)), function(i) {
    y <- kin_gen("zekovic", x_syn, c(e_lim = pars$e_lim[i], k = pars$k[i]))
    kin_fit(x_syn, y, model = "zekovic", const = list(pres = runs$pres[i], temp = runs$temp[i]))
  })
  pt2 <- kin_pt_model(fits = fits, new_pres = 220, new_temp = 48, transform = "none")
  expect_equal(pt2$predicted_pars$k, fk(220, 48), tolerance = 1e-6)
  expect_equal(pt2$fit_stats$r2, c(1, 1), tolerance = 1e-8)
})

test_that("kin_compare picks the generating model on synthetic data", {
  x <- seq(0, 300, by = 15)
  set.seed(31)
  y <- kin_gen("pkm", x, c(e_w = 2, k_w = 0.1, e_d = 3, k_d = 0.006))
  y <- y + c(0, stats::rnorm(length(x) - 1, 0, 0.01))
  cmp <- kin_compare(x, y, models = c("logistic", "esquivel", "zekovic", "pkm", "spline"))
  expect_equal(cmp$best, "pkm")
  expect_true(all(c("aic", "aicc", "bic", "aard", "weight", "rank") %in% names(cmp$table)))
  expect_s3_class(cmp$plot, "ggplot")
  set.seed(32)
  y2 <- kin_gen("esquivel", x, c(e_lim = 6, b = 40)) + c(0, stats::rnorm(length(x) - 1, 0, 0.01))
  expect_equal(kin_compare(x, y2, models = c("logistic", "esquivel", "zekovic", "pkm"))$best, "esquivel")
})

test_that("kin_compare wraps the BIC and TWS models", {
  bic_args <- list(oec = sfex[[2]][["data"]], oec_vars = c(x = "Time_min", y = "Yield_g", slv = "Solvent_mL"),
                   pars = c(pres = 300, cu = 0.165, temp = 45, flow = NA, mass_in = 0.5125, moisture = 8.6, D = 0.015,
                            L = 0.015, etoh = 0.5, dr = 1554, dp = 0.0004, n = 2),
                   flowpar = c(1.01325, 25), etoh_frac = 0.06, units = c(flow = "none", resp = "g"))
  cb <- suppressMessages(kin_compare(bic_args = bic_args, x_type = "q", models = c("zekovic", "esquivel")))
  expect_true("bic_sim" %in% cb$table$model)
  expect_true(all(is.finite(unlist(cb$table[, c("aic", "aard", "r2")]))))
  sw <- swex[["duba1"]][["data"]]
  tws_args <- list(oec = sw, oec_vars = c(x = "Time_min", y = "Yield_100C"),
                   pars = c(pres = 15, temp = 100, flow = 2, c0 = 77, m_in = 2, f = 0.24),
                   units = c(flow = "mL/min", resp = "permille"), cumulative = TRUE)
  ct <- suppressMessages(kin_compare(sw$Time_min, sw$Yield_100C, tws_args = tws_args, models = c("zekovic", "pkm")))
  expect_true("tws" %in% ct$table$model)
  expect_true(is.finite(ct$table$aicc[ct$table$model == "tws"]))
})

test_that("bundled example curves (sfex/swex) give finite fits", {
  oec <- sfex[["dimic"]][["data"]]
  cmp <- suppressMessages(kin_compare(oec$time_min, oec$yield_percent, const = list(dp = 0.001)))
  expect_true(all(c("logistic", "esquivel", "zekovic", "pkm", "spline", "hot_ball") %in% cmp$table$model))
  expect_true(all(is.finite(cmp$table$aic)))
  expect_true(all(is.finite(cmp$table$r2)))
  for (nm in names(swex)) {
    d <- swex[[nm]][["data"]]
    for (cn in setdiff(names(d), names(d)[1])) {
      f <- kin_fit(d[[1]], d[[cn]], model = "zekovic")
      expect_true(all(is.finite(f$pars)), info = paste(nm, cn))
      expect_true(all(is.finite(f$metrics[c("rmse", "r2", "aic")])), info = paste(nm, cn))
    }
  }
  #Rizza curves (non-cumulative masses)
  r1 <- sfex[["rizza1"]][["data"]]
  f <- kin_fit(r1$Time_min, r1$Yield_g, model = "logistic", cumulative = FALSE)
  expect_true(all(is.finite(f$pars)))
  expect_equal(f$data$y, cumsum(r1$Yield_g))
})

test_that("kin_models lists all models and input validation works", {
  km <- kin_models()
  expect_setequal(km$model, c("logistic", "esquivel", "zekovic", "pkm", "spline", "hot_ball", "shrinking_core",
                              "sovova_plug", "sovova_mix", "kubatova"))
  expect_error(kin_fit(x_syn, x_syn, model = "nope"), "Unknown kinetic model")
  expect_error(kin_fit(x_syn, x_syn, model = "hot_ball"), "radius")
  expect_error(kin_fit(x_syn, x_syn, model = "hot_ball", x_type = "q", const = list(dp = 1e-3)), "time abscissa")
  expect_error(kin_fit(1:4, 1:4, model = "spline"), "data points")
})
