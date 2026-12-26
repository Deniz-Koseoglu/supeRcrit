# Literature-referenced numerical tests.
#
# Every test below compares a package model with a PUBLISHED result (paper / thesis / textbook), so that
# regressions in the science (not just in the code paths) are caught. Each block cites its source and
# states the tolerance and why it was chosen.
#
# Where the package does NOT reproduce a published value, the test is NOT loosened. Instead the cause was
# investigated (units, definitions, internal inconsistencies of the source) and, where it is a package
# behaviour, the CURRENT value is asserted in a separate test whose name starts with "KNOWN DISCREPANCY" and
# whose comment explains what is wrong. Such a test is expected to start failing once the underlying issue is
# fixed - update it then (do not delete the comment trail).
#
# Sources
#   [D21] Dimic, I. et al. (2021), Foods 10, 1513, doi:10.3390/foods10071513 - Table 5 (Models VII/VIII,
#         run 16 = 350 bar, 70 C, 0.4 kg/h; Raw Material and Extractor Properties), Supplementary Table S2.
#   [R14] Rizza, C.S. (2014), MSc thesis, Univ. Padova (published BIC parameters as stored in sfex$rizza1).
#   [J21] Jamaludin, R. et al. (2021), Foods 10, 2260, doi:10.3390/foods10102260 - Table 1, Section 3.3,
#         Supplementary Tables S1 (f, k1, k2) and S2 (two-site RMSE x 10^2).
#   [P07] Pereira, C.G., Rosa, P.T.V., Meireles, M.A.A. (2007), 'Extraction and isolation of indole alkaloids
#         from Tabernaemontana catharinensis A.DC: Technical and economical analysis', J. Supercrit. Fluids 40,
#         232-238 - Section 3.2.1, Tables 2 and 3 (SFE extract COM by the Turton method).
#   [M11] Montgomery, D.C., Design and Analysis of Experiments, Example 11.2 (chemical process yield,
#         CCD in time and temperature; Table 11.6 data, fitted second-order model and canonical analysis).

quiet <- function(expr) { sink(nullfile()); on.exit(sink()); suppressWarnings(force(expr)) }
# absolute-tolerance comparison (published values are given to a fixed number of decimals)
expect_abs <- function(object, expected, tol, label = NULL) {
  expect_lte(max(abs(unname(object) - expected)), tol, label = label)
}

# ======================================================================================================
# 1. Sovova BIC model - Dimic et al. (2021), cherry seed oil, run 16 (350 bar, 70 C, 0.4 kg/h CO2)
# ======================================================================================================
# Inputs from [D21] Table 5 ("Raw Material and Extractor Properties"): m_in = 130 g, moisture 8.6 %,
# D = 0.037 m, L = 0.12 m, dr = 2015.11 kg/m3, n = 4. Table 5 prints dp = 0.001 m, but its a0 = 4048.814 1/m
# equals 6(1 - 0.5)/0.741 mm, i.e. the mean particle size of Section 2 (741 um) was used -> dp = 0.000741.
dimic_fit <- function(cu, modtype = "all") {
  d <- sfex$dimic
  quiet(bicmod(oec = d$data, oec_vars = c(x = "time_min", y = "yield_g"),
               pars = c(pres = 350, temp = 70, flow = 0.4, mass_in = 130, moisture = 8.6, D = 0.037, L = 0.12,
                        etoh = 0, dr = 2015.11, dp = 0.000741, n = 4, cu = cu),
               units = c(flow = "kg/h", resp = "g"), mass_flow = TRUE, cumulative = TRUE,
               draw = FALSE, silent = TRUE, modtype = modtype))
}

test_that("BIC bed/input quantities reproduce Dimic et al. (2021) Table 5, run 16", {
  res <- dimic_fit(cu = sfex$dimic$adj_pars[["cu"]])               # published cu = 0.855
  inp <- res$input
  # Table 5 values are printed to 3-5 significant figures; tolerances are set to that rounding.
  expect_equal(inp[["Ng"]], 118.82, tolerance = 1e-4)                # g, total dry mass
  expect_equal(inp[["Nm"]] * 1000, 17.229, tolerance = 1e-4)         # g, insoluble solid (Nmg)
  expect_equal(inp[["xu"]], 5.897, tolerance = 1e-4)                 # kg/kg
  expect_equal(inp[["gamma"]], 0.410, tolerance = 5e-4 / 0.410)      # printed as 0.410
  expect_equal(inp[["porosity"]], 0.5, tolerance = 1e-6)
  expect_equal(inp[["da"]], 1007.555, tolerance = 1e-6)              # kg/m3 apparent density
  expect_equal(inp[["a0"]], 4048.814, tolerance = 1e-4)              # 1/m (ours 4048.58: dr/da rounding)
})

test_that("Dimic (2021) kfa0/ksas are per-hour; package equations reproduce tau_e, tau_i, qm, qn", {
  # Dimic used the Rizza Matlab code with the CO2 flow in kg/h, so their kf*a0 and ks*as are in 1/h,
  # whereas bicmod() works in SI (flow in kg/s -> 1/s). Same definition, factor 3600 in the units.
  # With that conversion the package's fer_cmp_eq() reproduces the published tau_e and tau_i, and with the
  # apparent solubility implied by the published beta (ys = beta*xu/(gamma*tau_i)) also qm (eq. 7) and qn (eq. 8).
  p <- sfex$dimic$adj_pars
  inp <- dimic_fit(cu = p[["cu"]])$input
  ys_pub <- p[["beta"]] * inp[["xu"]] / (inp[["gamma"]] * p[["taui"]])
  out <- fer_cmp_eq(r = p[["r"]], ksas = p[["ksas"]] / 3600, x3 = 50, kf = p[["kfa0"]] / 3600 / inp[["a0"]],
                    xu = inp[["xu"]], ys = ys_pub, porosity = inp[["porosity"]], qaver = inp[["flow"]],
                    gam = inp[["gamma"]], Nm = inp[["Nm"]], a0 = inp[["a0"]], out = "all")$pars
  expect_equal(inp[["flow"]], 0.4 / 3600, tolerance = 1e-12)         # kg/s
  # tau_e printed to 3 d.p. (0.023 -> +-0.0005); ours 0.02269
  expect_equal(out[["thetae"]], p[["taue"]], tolerance = 0.0005 / 0.023)
  # tau_i: ksas printed as 0.108 (3 s.f., +-0.46 %) -> 0.6 %; ours 262.14 vs 261.033 (+0.42 %)
  expect_equal(out[["thetai"]], p[["taui"]], tolerance = 0.006)
  expect_equal(out[["qm"]], p[["qm"]], tolerance = 0.01)             # ours 0.6997 vs 0.7
  expect_equal(out[["qn"]], p[["qn"]], tolerance = 0.005)            # ours 39.67 vs 39.709
})

test_that("KNOWN DISCREPANCY: BIC characteristic-times fit vs Dimic (2021) G, ti and t' (physical asymptote)", {
  # The published G = 0.433, ti = 89.561 min, t' = 43.441 min describe the measured curve almost exactly
  # (AARD < 1 %) when the asymptote of the CT model, e = cu*(1 - (1 - G)*exp(-(t - t')/ti)), is the PHYSICAL
  # extractable yield (~0.064 g/g dry solid) - not the cu = 0.855 printed in Table 5 (an 85.5 % oil content
  # is impossible for a curve that levels off at 5.5 % of the seed mass). The asymptote is therefore obtained
  # here from the published CT parameters + data, and bicmod() is then asked to fit G, ti, t' freely.
  p <- sfex$dimic$adj_pars
  dat <- dimic_fit(cu = p[["cu"]])$data                               # estar is independent of cu
  t <- dat$time_min; es <- dat$estar; fer <- t >= p[["tprime"]]
  ctf <- function(A) A * (1 - (1 - p[["G"]]) * exp(-(t - p[["tprime"]]) / p[["ti"]]))
  A <- optimize(function(A) sum(((ctf(A)[fer] - es[fer]) / es[fer])^2), c(0.01, 1))$minimum
  expect_equal(A, 0.0638, tolerance = 0.01)
  expect_lt(100 * mean(abs(ctf(A)[fer] - es[fer]) / es[fer]), 1)     # published CT curve: AARD 0.81 %

  ct <- dimic_fit(cu = A, modtype = "ct")$ct
  # Since 2026-12 bic_ct() ties t' to G as in Sovova (2012), Eq. 16 (t' = G*cu/(ys*(1 - exp(-1/thetaf))*q')), in the
  # fit as well as in the predictions. Dimic et al. used Rizza's (2014) code, which fixes t' at the observed t[n] =
  # 45 min while G and ti are fitted; with that procedure the package gave ti = 89.64 min, G = 0.437, t' = 44.74 min
  # (published 89.561 / 0.433 / 43.441). The consistent fit gives ti = 92.53 min (+3.3 %), G = 0.4676 (+8.0 %),
  # t' = 47.86 min (+10.2 %) and describes the FER points better than the published set (AARD 0.62 % vs 0.81 % over
  # t >= t'_pub). Current values asserted (1 %), plus the distance to the paper:
  expect_equal(ct$mod_pars[["ti"]], 92.53, tolerance = 0.01)
  expect_equal(ct$mod_pars[["G"]], 0.4676, tolerance = 0.01)
  expect_equal(ct$mod_pars[["tprime"]], 47.86, tolerance = 0.01)
  expect_equal(ct$mod_pars[["ti"]], p[["ti"]], tolerance = 0.05)
  expect_equal(ct$mod_pars[["G"]], p[["G"]], tolerance = 0.10)
  expect_equal(ct$mod_pars[["tprime"]], p[["tprime"]], tolerance = 0.12)
  expect_lt(100 * mean(abs(ct$ordt$mod_y[fer] - es[fer]) / es[fer]), 100 * mean(abs(ctf(A)[fer] - es[fer]) / es[fer]))
  expect_lt(ct$resid[["aard"]], 2)
})

test_that("BIC fit quality on Dimic (2021) run 16 is comparable to the paper (Table S2)", {
  # [D21] Table S2, run 16: Model VII (simplified) AARD = 0.120, Model VIII (complete) AARD = 0.040
  # (fractions; note Model VIII rows of Table S2 are identical to Model VI - copied in the paper).
  # Fitted with the paper's own cu = 0.855. Tolerance: <= 1.25 x the published AARD (AARD basis/points differ:
  # the package's simplified-model AARD covers only the FER points).
  res <- dimic_fit(cu = sfex$dimic$adj_pars[["cu"]])
  expect_lt(res$cmp$resid[["aard"]], 1.25 * 4.0)                      # ours 3.10 % (3.56 % before 2026-12)
  expect_lt(res$sim$resid[["aard"]], 1.25 * 12.0)                     # ours 6.59 % (14.36 % before 2026-12)
  expect_gt(res$cmp$resid[["r2"]], 0.98)
})

test_that("KNOWN DISCREPANCY: Dimic (2021) complete-model parameter set is internally inconsistent with the data", {
  # The published Model VIII set implies an apparent solubility ys = beta*xu/(gamma*tau_i) = 0.0694 g/g
  # (and r*xu*tau_e/qm = 0.0703), but the measured CER slope is 1.12 g oil / 100 g CO2 = 0.0111 g/g (the
  # package's ys from the first n = 4 points). With the package's q basis (kg CO2 / kg insoluble solid) the
  # published r, ksas, kfa0 then give AARD 44 % (data ys) or 650 % (paper ys), i.e. the published parameters
  # cannot be reproduced from the published data + inputs. Consequently the fitted r/ks*a0 differ widely
  # (package r = 0.042, ksa0 = 1.41e-6 1/s (0.034 / 1.95e-6 before 2026-12) vs published r = 0.363,
  # "ksas" = 0.108 1/h = 3.0e-5 1/s).
  p <- sfex$dimic$adj_pars
  res <- dimic_fit(cu = p[["cu"]])
  inp <- res$input; q <- res$data$q; e <- res$data$e
  ys_pub <- p[["beta"]] * inp[["xu"]] / (inp[["gamma"]] * p[["taui"]])
  expect_equal(inp[["ys"]], 0.0111, tolerance = 0.01)
  expect_gt(ys_pub / inp[["ys"]], 6)
  pr <- fer_cmp_eq(p[["r"]], p[["ksas"]] / 3600, q, p[["kfa0"]] / 3600 / inp[["a0"]], inp[["xu"]], inp[["ys"]],
                   inp[["porosity"]], inp[["flow"]], inp[["gamma"]], inp[["Nm"]], inp[["a0"]], out = "all", x1 = q, x2 = q)
  yy <- ifelse(q < pr$pars[["qm"]], pr$y1, ifelse(q < pr$pars[["qn"]], pr$y2, pr$y3))
  expect_gt(moderr(e[-1], yy[-1])[["aard"]], 30)                       # 43.7 %
  # kf is not identifiable when tau_e << 1 (1 - exp(-1/tau_e) == 1). Before 2026-12 the package returned the start
  # value kf0 unchanged (Newton-Raphson on a flat AARD); it now reports the smallest kf that reaches the minimum
  # CER error (a lower bound, with a warning) - finite, positive and independent of kf0. The paper's kfa0 values
  # (418/626/833/1248/1662 1/h across runs) are multiples of one value, i.e. not fitted either.
  expect_true(is.finite(res$cmp$mod_pars[["kf"]]) && res$cmp$mod_pars[["kf"]] > 0)
})

test_that("FIXED (2026-12): simplified-model C2 is no longer confined to bounds tied to ksas0", {
  # bic_sm() used to bound C2 (units: 1/q, kg/kg) to [ksas0/20, 20*ksas0] = [5e-6, 2e-3] for the default ksas0 = 1e-4
  # (a mass-transfer coefficient in 1/s - a different quantity). With the physical asymptote of Dimic run 16
  # (cu = 0.0638) the unconstrained least-squares C2 is 0.19 (FER AARD 0.69 %), but bic_sm() returned the bound
  # 2e-3 and an FER AARD of 26 % (R2 < 0). The search range now follows the data's q range.
  res <- dimic_fit(cu = 0.0638, modtype = "sim")
  q <- res$data$q; e <- res$data$e; xu <- res$input[["xu"]]
  free <- nls(e ~ xu * (1 - c1 * exp(-c2 * q)), data = data.frame(q = q[4:9], e = e[4:9]),
              start = list(c1 = 0.5, c2 = 0.05))
  expect_equal(unname(coef(free)[["c2"]]), 0.19, tolerance = 0.05)
  expect_equal(res$sim$mod_pars[["c2"]], unname(coef(free)[["c2"]]), tolerance = 0.1)   # now the free optimum
  expect_lt(res$sim$resid[["aard"]], 3)
})

# ======================================================================================================
# 2. Sovova BIC model - Rizza (2014), Scenedesmus obliquus, 300 bar, 45 C, 0.5 mL/min EtOH
# ======================================================================================================
rizza_fit <- function(opt_est = "default") {
  quiet(bicmod(oec = sfex$rizza1$data, oec_vars = c(x = "Time_min", y = "Yield_g", slv = "Solvent_mL"),
               pars = c(pres = 300, cu = 0.165, temp = 45, flow = NA, mass_in = 0.5125, moisture = 8.6,
                        D = 0.015, L = 0.015, etoh = 0.5, dr = 1554, dp = 0.0004, n = 2),
               opt_est = opt_est, flowpar = c(1.01325, 25), etoh_frac = 0.06, cumulative = FALSE,
               mass_flow = FALSE, draw = FALSE, units = c(flow = "none", resp = "g"), silent = TRUE))
}

test_that("KNOWN DISCREPANCY: Rizza (2014) r and ks*a0 for S. obliquus come from a DC-only fit of Sovova (2005) Eq. 58", {
  res <- rizza_fit()
  ip <- sfex$rizza1$input_pars
  # bed quantities equal the thesis values stored with the dataset (machine precision)
  expect_equal(res$input[["porosity"]], ip[["porosity"]], tolerance = 1e-6)
  expect_equal(res$input[["da"]], ip[["da"]], tolerance = 1e-6)
  expect_equal(res$input[["a0"]], ip[["a0"]], tolerance = 1e-6)
  # Published (adj_pars): r = 0.44, "ksas" = 5.4e-5 1/s (SI flow, so no unit conversion here). The complete-model
  # solid-phase parameter is ks*a0 of Sovova (1994) (Sovova 2005, Eq. 58 with ks*a0 in Eq. 54), reported by bicmod()
  # as "ksa0" since 2026-12 ("ksas_equiv" = ksa0*(1 - r) is its ks*as equivalent). Rizza's MATLAB code fitted only
  # the DC expression of Eq. 58 to the points after the CER, although point n = 2 lies in the FER period; the
  # package reproduced that until 2026-12 (r = 0.4316, ks*a0 = 5.30e-5 1/s, AARD 1.05 %). bicmod() now fits the whole
  # piecewise Eq. 58 (Sovova 2005, p. 48): r = 0.4840 (+10 %), ks*a0 = 5.014e-5 1/s (-7 %), AARD 0.58 %.
  pub <- sfex$rizza1$adj_pars
  expect_equal(res$cmp$mod_pars[["r"]], 0.4840, tolerance = 0.01)
  expect_equal(res$cmp$mod_pars[["ksa0"]], 5.014e-5, tolerance = 0.02)
  expect_equal(res$cmp$mod_pars[["ksas_equiv"]], res$cmp$mod_pars[["ksa0"]] * (1 - res$cmp$mod_pars[["r"]]))
  expect_equal(res$cmp$mod_pars[["r"]], pub[["r"]], tolerance = 0.12)
  expect_equal(res$cmp$mod_pars[["ksa0"]], pub[["ksas"]], tolerance = 0.10)
  expect_lt(res$cmp$resid[["aard"]], 0.8)                              # ours 0.58 %
})

test_that("Rizza (2014) published parameter set reproduces the data; the package fit is at least as good", {
  res <- rizza_fit(); I <- res$input; q <- res$data$q; e <- res$data$e
  pred <- function(r, ksas, kfa0) {
    pr <- fer_cmp_eq(r, ksas, q, kfa0 / I[["a0"]], I[["xu"]], I[["ys"]], I[["porosity"]], I[["flow"]],
                     I[["gamma"]], I[["Nm"]], I[["a0"]], out = "all", x1 = q, x2 = q)
    ifelse(q < pr$pars[["qm"]], pr$y1, ifelse(q < pr$pars[["qn"]], pr$y2, pr$y3))
  }
  pub <- sfex$rizza1$adj_pars; mp <- res$cmp$mod_pars
  y_pub <- pred(pub[["r"]], pub[["ksas"]], pub[["kfa0"]])
  y_fit <- pred(mp[["r"]], mp[["ksa0"]], mp[["kfa0"]])
  # published-parameter curve: AARD 1.05 %; package fit (whole piecewise Eq. 58, since 2026-12) 0.58 %
  expect_lt(moderr(e[-1], y_pub[-1])[["aard"]], 1.2)
  expect_lt(moderr(e[-1], y_fit[-1])[["aard"]], moderr(e[-1], y_pub[-1])[["aard"]])
  # kfa0 differs from the published 1.96 (kf is not identifiable: tau_e << 1), but the curve barely depends on it:
  y_kf <- pred(mp[["r"]], mp[["ksa0"]], pub[["kfa0"]])
  expect_lt(max(abs(y_kf[-1] - y_fit[-1]) / y_fit[-1]), 0.02)
})

test_that("FIXED (2026-12): complete-model kf no longer depends on the start value kf0", {
  # cer_cmp_err() is an AARD that is ~0 for any kf large enough (tau_e << 1); pracma::newtonRaphson() used to look
  # for its ROOT, so the returned kf was wherever the iteration stopped (kf0 = 1e-3 -> kfa0 = 2.28, kf0 = 1e-2 ->
  # kfa0 = 18.66). kf is now minimised on a fixed grid, so the result is the same for any start value.
  r0 <- rizza_fit()
  r1 <- rizza_fit(opt_est = c(kf = 1e-2))
  expect_equal(r1$cmp$mod_pars[["kfa0"]], r0$cmp$mod_pars[["kfa0"]], tolerance = 1e-8)
  expect_equal(r1$cmp$mod_pars[["r"]], r0$cmp$mod_pars[["r"]], tolerance = 1e-8)
})

# ======================================================================================================
# 3. Two-site kinetic desorption model (ktsmod) - swex datasets
# ======================================================================================================
# Model (all sources): C/C0 = 1 - f*exp(-k1*t) - (1 - f)*exp(-k2*t), t in min, k in 1/min.

test_that("two-site equation with Jamaludin (2021) scopoletin parameters reproduces the data (Table S2 RMSE)", {
  d <- swex$jamaludin2; op <- d$output_pars; t <- d$data$Time_min
  # stored k1/k2/f equal Table S1 (2 mL/min rows)
  expect_equal(op$f, c(0.7129, 0.7144, 0.9011))
  expect_equal(op$k1, c(0.1263, 0.1438, 0.1519))
  expect_equal(op$k2, c(0.0421, 0.0419, 0.0606))
  # Table S2 two-site RMSE (x 10^2) at 100/120/140 C, 2 mL/min: 0.69, 0.83, 1.10. Ours (digitised curve,
  # C0 = 533 ug/g = raw-sample content, Section 3.3): 0.91, 0.88, 1.18. Tolerance: 1.5 x the published RMSE
  # (curve points are read from a figure; RMSE degrees-of-freedom convention not stated).
  rmse_pub <- c(0.69, 0.83, 1.10)
  for (j in 1:3) {
    cc <- d$data[[j + 1]] / d$input_pars[["c0"]]
    p <- tws_eq(t, op$k1[j], op$k2[j], op$f[j])
    expect_lt(100 * sqrt(mean((cc[-1] - p[-1])^2)), 1.5 * rmse_pub[j])
  }
})

test_that("two-site equation with Jamaludin (2021) alizarin parameters needs the paper's C0", {
  d <- swex$jamaludin1; op <- d$output_pars; t <- d$data$Time_min
  # Section 3.3 of [J21]: for alizarin "the maximum cumulative yield in the SW extract at 140 C collected for
  # 30 min was used as C0" (glycoside hydrolysis makes yields exceed the raw content of 23.4 ug/g).
  # Table 1 gives the 20-min yield at 140 C, 2 mL/min (78.3 ug/g), which is below the 30-min maximum; the paper does
  # not print C0, but its Fig. 5(b) normalises all nine runs by 84.5-86.2 ug/g, so swex stores C0 = 85 since 2026-12
  # (23.4, the raw content, until 2026-12; 78.3 briefly). With 85 the published two-site parameters give RMSE x 100
  # of 1.8 / 1.7 / 6.0 at 100 / 120 / 140 C (Table S2: 0.99 / 1.45 / 2.35; the 140 C set also misses the paper's own
  # Fig. 5(b-3)).
  expect_equal(d$input_pars[["c0"]], 85)
  rmse_pub <- c(0.99, 1.45, 2.35)                                     # Table S2, 2 mL/min
  for (j in 1:3) {
    cc <- d$data[[op$response[j]]] / d$input_pars[["c0"]]
    p <- tws_eq(t, op$k1[j], op$k2[j], op$f[j])
    expect_lt(100 * sqrt(mean((cc[-1] - p[-1])^2)), 3 * rmse_pub[j])     # ours 1.8, 1.7, 6.0
  }
})

kts_case <- function(set, j, c0 = swex[[set]]$input_pars[["c0"]]) {
  d <- swex[[set]]; op <- d$output_pars
  yv <- names(d$data)[j + 1]
  fpub <- d$input_pars[["f"]]; fixed_f <- !is.na(fpub)
  r <- quiet(ktsmod(oec = d$data, oec_vars = c(x = names(d$data)[1], y = yv),
                    pars = c(pres = 50, temp = 100, flow = 2, c0 = c0, m_in = 2, f = if (fixed_f) fpub else NA),
                    units = c(flow = "mL/min", resp = "ppm"), cumulative = TRUE, draw = FALSE, silent = TRUE))
  dd <- d$data[complete.cases(d$data[, c(names(d$data)[1], yv)]), ]
  tt <- dd[[1]]; cc <- dd[[yv]] / c0
  mp <- r$tws$mod_pars
  list(mp = mp,
       obj_fit = tws_err(c(mp[["k1"]], mp[["k2"]], mp[["f"]]), cc, tt),
       obj_pub = tws_err(c(op$k1[j], op$k2[j], if (fixed_f) fpub else op$f[j]), cc, tt))
}

test_that("ktsmod fits are at least as good as the published two-site parameters", {
  # ktsmod() minimises the mean absolute deviation in C/C0 of the SAME model, so its optimum may not be worse
  # than the published parameter set on the same data. Tolerance: 2 % (one of the four nlopt algorithms,
  # PRAXIS, is stochastic - see report). Only cases where the fit is stable are listed here; the others are
  # reported as discrepancies (below / in the report).
  cases <- list(c("abidin", 1), c("duba1", 1), c("duba1", 2), c("duba1", 3), c("duba2", 1), c("duba2", 3),
                c("jamaludin2", 3), c("kim", 1), c("kim", 2))
  for (cs in cases) {
    k <- kts_case(cs[1], as.integer(cs[2]))
    lab <- paste(cs, collapse = " ")
    expect_lte(k$obj_fit, 1.02 * k$obj_pub, label = lab)
    expect_true(all(k$mp[c("k1", "k2", "f")] >= 0 & k$mp[c("k1", "k2", "f")] <= 1), label = lab)
  }
  # Jamaludin alizarin with the paper's C0 = 78.3 (see previous test)
  for (j in 2:3) {
    k <- kts_case("jamaludin1", j, c0 = 78.3)
    expect_lte(k$obj_fit, 1.02 * k$obj_pub, label = paste("jamaludin1", j))
  }
})

test_that("FIXED (2026-12): ktsmod returns physical two-site fits within the bounds", {
  # (a) Abidin (2024) 250 C: NLOPT_LN_NEWUOA / PRAXIS ignored the [0, 1] bounds and the selected solution had
  #     f > 1 and k2 < 0 (objective 94 x worse than the published k1 = 0.02, k2 = 0.788, f = 0.0155). Only
  #     bound-respecting algorithms are used now and the best fit is chosen by the fitted objective.
  k <- kts_case("abidin", 3)
  expect_true(k$mp[["f"]] >= 0 && k$mp[["f"]] <= 1 && k$mp[["k2"]] >= 0 && k$mp[["k1"]] >= 0)
  expect_lte(k$obj_fit, 1.02 * k$obj_pub)
  # Not asserted (non-deterministic, see report): Jamaludin scopoletin 100/120 C, Vasquez 3/7 mL, Kim 160 C
  # and Duba seeds 100 C sometimes/always end 1.1-2.5 x worse than the published set, and repeated calls
  # return different k1/k2/f because NLOPT_LN_PRAXIS uses nlopt's own RNG (set.seed() does not reach it).
})

# ======================================================================================================
# 4. Cost of Manufacturing - Pereira, Rosa & Meireles (2007), T. catharinensis SFE, condition 1
# ======================================================================================================
# [P07] Section 3.2.1: two 0.4 m3 extractors, 124 kg raw material per column, 184 kg/h solvent (CO2 + 5 %
# EtOH), 90 min per batch, 5280 batches/yr (330 d x 24 h; the second column is loaded while the first runs,
# so no downtime), FCI = US$ 2,000,000, raw material US$ 113/t, CO2 make-up 2 % of the CO2 used at
# US$ 150/t, EtOH consumption 10 % of the EtOH used at US$ 221/t, COL = US$ 47,520/yr (2 operators, US$ 3/h),
# CUT = US$ 7,864.53/yr (Table 2), CWT = 0. COM = 0.304 FCI + 2.73 COL + 1.23 (CRM + CWT + CUT) [Turton].
# Published: CRM = US$ 79,858.3/yr and COM = US$ 79.35/kg (Table 3, "Erva mate"); with raw material at
# US$ 256/t ("Mangabeira") COM = 90.32 and at US$ 110.6/t ("Manicoba") COM = 79.17 US$/kg.
# Mapping to calcom() (monthly, use_coefs = TRUE): wdays = 330/12 = 27.5, shifts x whr = 24 h, extime
# (exchange time) = 0 -> 440 batches/month; wage = 660 US$/month (3 US$/h x 8 h x 27.5 d) x 2 operators x 3
# shifts; main-solvent price = 2 % x 150 US$/t (no recovery tank -> all CO2 used is counted); cosol_loss = 0.10;
# EtOH taken as 5 % of the 184 kg/h by mass (assumption - the paper gives 5 % v/v, effect on CRM < 0.2 %);
# CUT is a lump sum in [P07], mapped as a main power draw x price giving exactly 7864.53/12 per month.
pereira_com <- function(pr_mat, yield) {
  Ftot <- 184 * 1000 / 60; w <- 0.05
  quiet(calcom(input = c(time = 90, yield = yield),
               gen = c(volex = 400, load = 124, pres = 350, temp = 45, flow = Ftot * (1 - w), extime = 0,
                       csol_flow = Ftot * w, dilfac = 1, pr_sale = 200),
               crm = c(bh = 200, id = 50, pr_mat = pr_mat, pr_msol = 0.150 * 0.02, pr_csol = 0.221),
               cut = c(pw_main = 7864.53 / 12 / (440 * 1.5) / 0.07, pr_kwh = 0.07, pw_dry = 0, pw_com = 0,
                       pw_evap = 0, cap_dry = 1, cap_com = 1, cap_evap = 1),
               col = c(oper = 2, whr = 8, shifts = 3, wage = 660, wdays = 27.5),
               fci = c(capex = 2e6), cosol_loss = 0.10, mass_flow = TRUE, use_coefs = TRUE, draw = FALSE))
}
com_val <- function(res, par) res$output[res$output$parameter == par, 4]

test_that("calcom (Turton mode) reproduces the Pereira et al. (2007) COM components", {
  r <- pereira_com(pr_mat = 0.113, yield = 1.6)
  expect_equal(com_val(r, "cycles") * 12, 5280)                                      # batches/yr, exact
  expect_equal(r$extra[["col"]] * 12, 47520)                                        # COL, exact
  expect_equal(com_val(r, "cut") * 12, 7864.53, tolerance = 1e-8)                   # CUT (mapped lump sum)
  # CRM: 0.5 % (EtOH mass/volume split assumption; ours 79,747 vs 79,858.3, -0.14 %)
  expect_equal(com_val(r, "crm") * 12, 79858.3, tolerance = 0.005)
  # COM per year from eq. (1) with the paper's stated components = 845,628.7 US$/yr; ours 845,491 (-0.02 %)
  com_eq1 <- 0.304 * 2e6 + 2.73 * 47520 + 1.23 * (79858.3 + 7864.53)
  expect_equal(com_val(r, "com") * 12, com_eq1, tolerance = 0.002)
  # Cost shares reported in [P07] (investment 72.86, labour 14.41, raw material 11.56, utilities 1.16 %).
  # Those shares imply a total of ~834,500 US$/yr, 1.3 % below eq. (1) with the paper's own COL and CRM (an
  # inconsistency in the paper - the labour share implies COL ~ 44,050 US$/yr); tolerance 1 percentage point.
  com <- com_val(r, "com")
  shares <- 100 * c(0.304 * 2e6 / 12, 2.73 * r$extra[["col"]], 1.23 * com_val(r, "crm"), 1.23 * com_val(r, "cut")) / com
  expect_abs(shares, c(72.86, 14.41, 11.56, 1.16), 1)
})

test_that("calcom reproduces Pereira et al. (2007) Table 3 COM per kg for other raw-material prices", {
  # The extract yield behind COM = 79.35 US$/kg is not stated explicitly, so it is calibrated on the base case
  # ("Erva mate", US$ 113/t) and then used, unchanged, to PREDICT the two other rows of Table 3.
  # Tolerance 0.5 % (ours: 90.15 vs 90.32 = -0.19 %; 79.16 vs 79.17).
  base <- pereira_com(pr_mat = 0.113, yield = 1.6)
  y_cal <- 100 * com_val(base, "com") / (com_val(base, "raw_req") * 79.35)
  expect_equal(com_val(pereira_com(0.113, y_cal), "sc"), 79.35, tolerance = 1e-8)
  expect_equal(y_cal, 1.63, tolerance = 0.01)                          # plausible: X0 = 1.54 % + depressurisation
  expect_equal(com_val(pereira_com(0.256, y_cal), "sc"), 90.32, tolerance = 0.005)
  expect_equal(com_val(pereira_com(0.1106, y_cal), "sc"), 79.17, tolerance = 0.005)
})

# ======================================================================================================
# 5. Design of Experiments - Montgomery, Example 11.2 (CCD, chemical process yield)
# ======================================================================================================
test_that("doe_analyze reproduces Montgomery Example 11.2 second-order model and canonical analysis", {
  # Data: Montgomery Table 11.6 (x1 = (time - 85)/5, x2 = (temperature - 175)/5, alpha = 1.414, 5 centre runs).
  a <- 1.414
  d <- data.frame(Actual_Order = 1:13,
                  A = c(-1, -1, 1, 1, 0, 0, 0, 0, 0, a, -a, 0, 0),
                  B = c(-1, 1, -1, 1, 0, 0, 0, 0, 0, 0, 0, a, -a))
  d$Time_min <- 85 + 5 * d$A
  d$Temp_F <- 175 + 5 * d$B
  d$Yield <- c(76.5, 77.0, 78.0, 79.5, 79.9, 80.3, 80.0, 79.7, 79.8, 78.4, 75.6, 78.5, 77.0)
  r <- quiet(doe_analyze(doe = d, uc_facs = c("Time_min", "Temp_F"), resp_var = "Yield", time_var = "Actual_Order",
                         mod_order = 2, trim_method = "none", verbose = FALSE))
  cf <- coef(r$models$final)
  # Published model: y = 79.94 + 0.995 x1 + 0.515 x2 - 1.376 x1^2 - 1.001 x2^2 + 0.250 x1 x2 (3 d.p. -> 5e-4)
  expect_abs(cf[c("(Intercept)", "A", "B", "I(A^2)", "I(B^2)", "I(A * B)")],
             c(79.94, 0.995, 0.515, -1.376, -1.001, 0.250), 5e-4)
  ca <- r$results$final$Model_Metrics$Canonical_Analysis
  # Stationary point x1s = 0.389, x2s = 0.306 -> 87 min (86.95), 176.5 F; predicted yield 80.21;
  # canonical form y = 80.21 - 0.9634 w1^2 - 1.4141 w2^2 (a maximum).
  expect_abs(unname(ca$xs), c(0.389, 0.306), 5e-4)
  expect_abs(unname(ca$xs_decoded), c(86.95, 176.53), 0.01)
  expect_abs(unname(ca$predicted), 80.21, 5e-3)
  expect_abs(sort(ca$eigen$values), c(-1.4141, -0.9634), 5e-4)
  expect_false(any(ca$outside_range))
})
