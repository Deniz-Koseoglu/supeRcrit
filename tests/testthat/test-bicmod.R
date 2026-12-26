test_that("Kinetic BIC modeling works...", {
  sink(nullfile())
  bic_res <- bicmod(oec = sfex[[2]][["data"]],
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
                    draw = FALSE,
                    units = c(flow = "none", resp = "g"),
                    modtype = "all")
  sink()
  expect_named(bic_res, c("sim", "ct", "cmp", "plots", "data", "input", "call"))
  # Complete model: ks*a0 (Sovova 1994) reported as "ksa0", its ks*as equivalent ksa0*(1 - r) as "ksas_equiv"
  expect_named(bic_res$cmp$mod_pars, c("thetae", "kfa0", "qm", "qn", "qs", "beta", "G", "kf", "r", "ksa0", "ksas_equiv"))
  expect_identical(bic_res$cmp$fit_pars, c("kf", "r", "ksa0"))
  expect_equal(bic_res$cmp$mod_pars[["ksas_equiv"]], bic_res$cmp$mod_pars[["ksa0"]] * (1 - bic_res$cmp$mod_pars[["r"]]))
  expect_true("ksas" %in% names(bic_res$sim$mod_pars))   # the simplified model's ks*as keeps its name
})

# ---------------------------------------------------------------------------------------------------------------
# Regression tests for the Sovova-model fitting fixes (2026-12). Sources:
#   Sovova, H. (2005), J. Supercrit. Fluids 33, 35-52 (Eqs. 55-59, p. 47-48);
#   Sovova, H. (2012), J. Supercrit. Fluids 66, 73-79 (Eq. 16);
#   Martinez, J., Martinez, J.M. (2008), Comput. Chem. Eng. 32, 1735-1745 (Tables 1 and 3, vetiver roots, 200 bar, 40 C).
# ---------------------------------------------------------------------------------------------------------------
bic_quiet <- function(expr) { sink(nullfile()); on.exit(sink()); suppressWarnings(force(expr)) }

test_that("simplified model fits Sovova (2005) Eq. 56 to the points after the CER only (recovers synthetic C1, C2, r)", {
  # Exact Eq. 55 (line) / Eq. 56 (curve) data; point n is the crossing point qc. The pre-2026-12 fit used all points
  # (CER included) and returned C1 = 0.85, C2 = 0.0077, r = 0.19 instead of 0.6, 0.004, 0.4265.
  xu <- 0.20; ys <- 0.004; C1 <- 0.6; C2 <- 0.004
  qc <- uniroot(function(x) xu * (1 - C1 * exp(-C2 * x)) - x * ys, c(1, 100), tol = 1e-12)$root
  q <- c(0, 5, 10, 15, qc, 40, 80, 150, 300, 500, 800, 1200)
  e <- ifelse(q <= qc, q * ys, xu * (1 - C1 * exp(-C2 * q)))
  s <- bic_quiet(bic_sm(e, q, n = 5, xu = xu, qaver = 1e-5, Nm = 0.01, porosity = 0.5, ys = ys))
  expect_equal(s$mod_pars[["c1"]], C1, tolerance = 1e-4)
  expect_equal(s$mod_pars[["c2"]], C2, tolerance = 1e-4)
  expect_equal(s$mod_pars[["qm"]], qc, tolerance = 1e-4)
  expect_equal(s$mod_pars[["r"]], 1 - C1 * exp(-C2 * qc / 2), tolerance = 1e-4)          # Eq. 57
  expect_equal(s$mod_pars[["ksas"]], (1 - s$mod_pars[["r"]]) * 0.5 * 1e-5 * C2 / 0.01, tolerance = 1e-4)
  expect_equal(s$ordt$mod_y, e, tolerance = 1e-6)                                          # line up to qc, then Eq. 56
  expect_error(bic_quiet(bic_sm(e, q, n = 11, xu = xu, qaver = 1e-5, Nm = 0.01, porosity = 0.5, ys = ys)), "points after the CER")
})

test_that("complete model fits the whole piecewise Sovova (2005) Eq. 58 (recovers synthetic r and ks*a0)", {
  # Exact Eq. 58 data with five points in the FER period. Fitting the DC expression alone to points n..m (Rizza 2014 code,
  # used before 2026-12) gave r = 0.35 and ks*a0 = 4.3e-6 instead of 0.5 and 2.5e-6 (AARD 5.6 %).
  xu <- 0.20; ys <- 0.004; por <- 0.5; Q <- 1e-5; gam <- 0.5; Nm <- 0.01; a0 <- 1000
  r <- 0.5; kf <- por * Q / (gam * 0.5 * a0 * Nm); ksa0 <- (1 - por) * Q / (200 * Nm)   # theta_e = 0.5, gamma*theta_i = 200
  q <- c(0, 3, 6, 9, 12, 16, 20, 25, 30, 35, 45, 80, 150, 300, 600)
  e <- cmp3_eq(r, ksa0, q, kf, xu, ys, por, Q, gam, Nm, a0)
  cm <- bic_quiet(bic_cmp(e, q, 5, a0, gam, por, Q, Nm, ys, xu, r0 = 0.45, ksas0 = 2e-6))
  expect_equal(cm$mod_pars[["kf"]], kf, tolerance = 1e-4)
  expect_equal(cm$mod_pars[["r"]], r, tolerance = 1e-4)
  expect_equal(cm$mod_pars[["ksa0"]], ksa0, tolerance = 1e-4)
  expect_equal(cm$mod_pars[["ksas_equiv"]], ksa0 * (1 - r), tolerance = 1e-4)
  expect_equal(cm$mod_pars[["qm"]], 12.5, tolerance = 1e-4)                                  # r xu theta_e / ys
  expect_lt(cm$resid[["aard"]], 1e-3)
  expect_equal(cm$ordt$y_cmp3, e, tolerance = 1e-6)                                         # fitted = reported curve
})

test_that("characteristic-times model ties t' to G (Sovova 2012, Eq. 16) in the fit", {
  # Exact Eq. 15/16 data. With t1 fixed at the observed t[n] (pre-2026-12) the fit gave G = 0.415, ti = 32.9 min, t' = 40 min.
  cu <- 0.2; G <- 0.5; ti <- 30; thf <- 0.5; ys <- 0.004; qaver <- 1e-4; N <- 0.01; qspec <- qaver / N * 60
  t1 <- G * cu / (ys * qspec * (1 - exp(-1 / thf)))
  tt <- c(0, 10, 20, 30, 40, 60, 80, 100, 130, 160, 200, 260)
  e <- ifelse(tt <= t1, ys * qspec * tt * (1 - exp(-1 / thf)), cu * (1 - (1 - G) * exp(-(tt - t1) / ti)))
  ct <- bic_quiet(bic_ct(e, tt, 5, qaver, cu, N, Nm = 0.008, ys = ys))
  expect_equal(ct$mod_pars[["thetaf"]], thf, tolerance = 1e-4)
  expect_equal(ct$mod_pars[["G"]], G, tolerance = 1e-4)
  expect_equal(ct$mod_pars[["ti"]], ti, tolerance = 1e-4)
  expect_equal(ct$mod_pars[["tprime"]], t1, tolerance = 1e-4)
  expect_equal(ct$ordt$mod_y, e, tolerance = 1e-6)
})

# Martinez & Martinez (2008), Tables 1 (Problem 1) and 3 (Problem 2): measured cumulative extract (g) and the curve
# of their global Sovova (1994) fit ("computed y"); common data X0 = 0.0619 kg/kg extract-free solid, Y* = 0.06,
# Q = 0.85 g/min, m_total = 3.53 g, H = 2.9 cm, d_b = 2 cm, eps = 0.557; fitted (global) tCER, tFER (min), Z, W.
mm08 <- list(
  `1` = list(obs = c(0, 0.0408, 0.0871, 0.0961, 0.1098, 0.1181, 0.1212, 0.1258, 0.1301, 0.1343),
             fit = c(0, 0.04080002, 0.08160003, 0.10512415, 0.10980000, 0.11425753, 0.11987873, 0.12515252, 0.13010027,
                     0.13474203),
             par = c(tCER = 24.372, tFER = 26.411, Z = 0.083382, W = 0.012494)),
  `2` = list(obs = c(0, 0.0508, 0.0914, 0.1030, 0.1118, 0.1131, 0.1140, 0.1206, 0.1231, 0.1255),
             fit = c(0, 0.05080000, 0.09979088, 0.10300002, 0.10666094, 0.11019149, 0.11470404, 0.11900352, 0.12309994,
                     0.12700285),
             par = c(tCER = 18.766, tFER = 20.740, Z = 0.104925, W = 0.009490)))
mm08_t <- c(0, 10, 20, 30, 45, 60, 80, 100, 120, 140)

test_that("complete-model equations reproduce the Sovova (1994) curves of Martinez & Martinez (2008)", {
  # Mapping: theta_e = 1/Z, r = Xp/X0 = tCER*Y*Z*Q/(mSI*X0), gamma*theta_i = 1/W (q basis), mSI = m_total/(1 + X0).
  X0 <- 0.0619; Y <- 0.06; Q <- 0.85; mSI <- 3.53 / (1 + X0); eps <- 0.557
  for (P in names(mm08)) {
    p <- mm08[[P]]$par
    q <- Q * mm08_t / mSI
    r <- p[["tCER"]] * Y * p[["Z"]] * Q / (mSI * X0)
    kf <- eps / (1 / p[["Z"]]); ksa0 <- (1 - eps) * p[["W"]]                     # with gam = qaver = Nm = a0 = 1
    y <- cmp3_eq(r, ksa0, q, kf, X0, Y, eps, 1, 1, 1, 1) * mSI
    expect_lt(max(abs(y - mm08[[P]]$fit)), 2e-4)                                 # g (paper's parameters have 5 s.f.)
    pp <- .bic_cmp_pars(r, ksa0, kf, X0, Y, eps, 1, 1, 1, 1)
    expect_equal(pp$qm * mSI / Q, p[["tCER"]], tolerance = 1e-4)
    expect_equal(pp$qn * mSI / Q, p[["tFER"]], tolerance = 1e-4)
  }
})

test_that("bicmod complete model fits the vetiver curves of Martinez & Martinez (2008) about as well as their global fit", {
  # Published global fits: AARD 2.29 % (P1) and 2.11 % (P2); r = Xp/X0 = 0.504 and 0.488. bicmod (Y* = 0.06 supplied as
  # pars["ys"], n = 3): AARD 2.54 % and 2.19 %, r = 0.4875 and 0.5068 (before 2026-12: AARD 2.86 % and 2.67 %, and a
  # named pars["ys"] stopped the complete model with "subscript out of bounds").
  V <- pi * 0.02^2 / 4 * 0.029; dr <- 3.53e-3 / V / (1 - 0.557)          # dr chosen so that the bed porosity is 0.557
  r_pub <- c(`1` = 0.5037, `2` = 0.4880); aard_pub <- c(`1` = 2.293, `2` = 2.112)
  for (P in names(mm08)) {
    res <- bic_quiet(bicmod(oec = data.frame(time_min = mm08_t, y_g = mm08[[P]]$obs), oec_vars = c(x = "time_min", y = "y_g"),
                            pars = c(pres = 200, temp = 40, flow = 0.85, mass_in = 3.53, moisture = 0, D = 0.02, L = 0.029,
                                     etoh = 0, dr = dr, dp = 0.0005, n = 3, cu = 0.0619 / 1.0619, ys = 0.06),
                            units = c(flow = "g/min", resp = "g"), mass_flow = TRUE, cumulative = TRUE,
                            draw = FALSE, silent = TRUE, modtype = "all"))
    expect_equal(res$input[["porosity"]], 0.557, tolerance = 1e-6)
    expect_equal(res$input[["ys"]], 0.06)
    if (P == "1") expect_equal(1 / res$cmp$mod_pars[["thetae"]], mm08[[P]]$par[["Z"]], tolerance = 0.01)
    expect_equal(res$cmp$mod_pars[["r"]], r_pub[[P]], tolerance = 0.05)
    expect_lt(res$cmp$resid[["aard"]], 1.2 * aard_pub[[P]])
  }
})

test_that("predict_bic reproduces the fitted complete-model curve and accepts results that store 'ksas'", {
  res <- bic_quiet(bicmod(oec = sfex[["rizza1"]][["data"]], oec_vars = c(x = "Time_min", y = "Yield_g", slv = "Solvent_mL"),
                          pars = c(pres = 300, cu = 0.165, temp = 45, flow = NA, mass_in = 0.5125, moisture = 8.6,
                                   D = 0.015, L = 0.015, etoh = 0.5, dr = 1554, dp = 0.0004, n = 2),
                          flowpar = c(1.01325, 25), etoh_frac = 0.06, mass_flow = FALSE, draw = FALSE, silent = TRUE,
                          units = c(flow = "none", resp = "g"), modtype = c("sim", "cmp3")))
  q <- res$data$q
  p_new <- bic_quiet(predict_bic(res, q, units = "sm", get_yields = FALSE))$predictions
  expect_equal(p_new$cmp3$yield, res$cmp$ordt$y_cmp3, tolerance = 1e-10)
  # a result fitted before the rename (ks*a0 stored as "ksas") gives the same predictions
  old <- res
  names(old$cmp$mod_pars)[names(old$cmp$mod_pars) == "ksa0"] <- "ksas"
  old$cmp$mod_pars <- old$cmp$mod_pars[names(old$cmp$mod_pars) != "ksas_equiv"]
  p_old <- bic_quiet(predict_bic(old, q, units = "sm", get_yields = FALSE))$predictions
  expect_equal(p_old$cmp3$yield, p_new$cmp3$yield)
  expect_equal(p_old$cmp2$yield, p_new$cmp2$yield)
  # bundled example (Rizza 2014, S. obliquus): the whole-curve fit is better than with the DC-only objective
  # (AARD 1.05 % -> 0.58 %; r 0.431 -> 0.484, ks*a0 5.31e-5 -> 5.01e-5 1/s)
  expect_lt(res$cmp$resid[["aard"]], 0.8)
  expect_equal(res$cmp$mod_pars[["r"]], 0.484, tolerance = 0.03)
  expect_equal(res$cmp$mod_pars[["ksa0"]], 5.01e-5, tolerance = 0.05)
})

test_that("aggreg = 'mean' averages only the candidates that fit (no degenerate robust estimates)", {
  # On the few post-CER points the robust nlrob() estimators can return degenerate solutions (e.g. C2 at its upper bound,
  # AARD 36 %); averaging them in gave simplified AARD 36 % and a complete-model qs < 0 before the candidate filter.
  res <- bic_quiet(bicmod(oec = sfex[["rizza1"]][["data"]], oec_vars = c(x = "Time_min", y = "Yield_g", slv = "Solvent_mL"),
                          pars = c(pres = 300, cu = 0.165, temp = 45, flow = NA, mass_in = 0.5125, moisture = 8.6,
                                   D = 0.015, L = 0.015, etoh = 0.5, dr = 1554, dp = 0.0004, n = 2),
                          flowpar = c(1.01325, 25), etoh_frac = 0.06, mass_flow = FALSE, draw = FALSE, silent = TRUE,
                          units = c(flow = "none", resp = "g"), modtype = c("sim", "cmp3"), aggreg = "mean"))
  expect_lt(res$sim$resid[["aard"]], 1.5)                                   # 0.95 % (36 % without the filter)
  expect_lt(res$cmp$resid[["aard"]], 1.5)                                   # 0.62 % (21 % without the filter)
  expect_gt(res$cmp$mod_pars[["r"]], 0)
  expect_lt(res$cmp$mod_pars[["r"]], 1)
  expect_gt(res$cmp$mod_pars[["qs"]], 0)
  expect_gt(res$cmp$mod_pars[["G"]], 0)
  expect_lt(res$cmp$mod_pars[["G"]], 1)
})
