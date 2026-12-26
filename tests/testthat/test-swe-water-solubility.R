#Tests for the solubility of organics in subcritical water: swe_water_solubility, swe_fit_water_solubility

test_that("the correlations reduce to the ambient value at T0 and have the published forms...", {
  r <- swe_water_solubility(c(25, 150), x0 = 1e-8, warn = FALSE)
  expect_equal(r$x[1], 1e-8)
  T0 <- 298.15; T <- 423.15
  expect_equal(log(r$x[2]), (T0/T)*log(1e-8) + 15*(T/T0 - 1)^3)
  expect_equal(log(swe_water_solubility(150, x0 = 1e-8, C = 0, warn = FALSE)$x), (T0/T)*log(1e-8))
  s <- swe_water_solubility(c(25, 120), x0 = 1e-3, model = "srinivas", solute_class = "phenolic", warn = FALSE)
  expect_equal(s$x[1], 1e-3)
  expect_equal(log(s$x[2]), (T0/393.15)*log(1e-3) + 11*(1 - T0/393.15))
  expect_equal(attr(s, "settings")$C, 11)
})

test_that("Miller and Srinivas forms reproduce tabulated literature solubilities...", {
  #Chrysene, Miller et al. (1998), end points of the 298-498 K range as tabulated by Yabalak et al. (2023), Table 1:
  #x = 6.30e-10 (298 K) and 7.58e-5 (498 K). The cubic term is essential (without it: ~25x too low). Loose check only: the
  #review gives the 298-498 K range per table row, not the temperature of each upper value.
  ch <- swe_water_solubility(498 - 273.15, x0 = 6.30e-10, T0_C = 298 - 273.15, M = 228.29, warn = FALSE)
  ratio <- ch$x/7.58e-5
  expect_gt(ratio, 1/4); expect_lt(ratio, 4)
  ch0 <- swe_water_solubility(498 - 273.15, x0 = 6.30e-10, T0_C = 298 - 273.15, C = 0, warn = FALSE)
  expect_lt(ch0$x/7.58e-5, 1/10)
  #Gallic acid, Srinivas et al. (2010), Yabalak et al. (2023) Table 3: x = 1.24e-3 (298 K) to 2.33e-1 (415 K)
  ga <- swe_water_solubility(415 - 273.15, x0 = 1.24e-3, T0_C = 298 - 273.15, model = "srinivas",
                             solute_class = "phenolic", warn = FALSE)
  expect_gt(ga$x/0.233, 1/1.5); expect_lt(ga$x/0.233, 1.5)
})

test_that("unit conversions, g/L input and the minimum water-to-feed ratio are consistent...", {
  r <- swe_water_solubility(c(25, 100, 150, 200), S0_gL = 0.5, M = 150, loading = 20, warn = FALSE)
  #The ambient g/L is recovered at T0 (per litre of water, 25 degC, 1 atm)
  expect_equal(r$g_per_L[1], 0.5, tolerance = 1e-10)
  expect_equal(r$rho_kgm3[1], 997.05, tolerance = 1e-4)
  Mw <- 18.015268
  expect_equal(r$g_per_kg, 1000*(150/Mw)*r$x/(1 - r$x))
  expect_equal(r$g_per_L, r$g_per_kg*r$rho_kgm3/1000)
  expect_equal(r$SF_min, 20/r$g_per_kg)
  expect_true(all(diff(r$SF_min) < 0))                    #solubility rises with T -> less water needed
  expect_equal(r$enhancement, r$x/r$x[1])
  #Without M the mass-based outputs are NA, without loading SF_min is NA
  r2 <- swe_water_solubility(c(25, 100), x0 = 1e-6, warn = FALSE)
  expect_true(all(is.na(r2$g_per_kg)) && all(is.na(r2$SF_min)))
  expect_true(all(is.finite(r2$rho_kgm3)))
  #Custom pressure only changes the density
  r3 <- swe_water_solubility(150, x0 = 1e-6, M = 200, P_bar = 100, warn = FALSE)
  expect_equal(r3$P_bar, 100)
  expect_equal(r3$x, swe_water_solubility(150, x0 = 1e-6, warn = FALSE)$x)
  expect_gt(r3$rho_kgm3, swe_water_solubility(150, x0 = 1e-6, M = 200, warn = FALSE)$rho_kgm3)
})

test_that("applicability notes and row flags are raised where the correlation is outside its basis...", {
  expect_no_warning(ok <- swe_water_solubility(c(25, 150, 200), x0 = 1e-8))
  expect_length(attr(ok, "applicability"), 0)
  expect_true(all(ok$flag == "ok"))
  expect_warning(swe_water_solubility(150, x0 = 1e-4, solute_class = "acid"), "Ionisable")
  expect_warning(swe_water_solubility(150, x0 = 1e-4, solute_class = "sugar"), "outside the basis")
  expect_warning(swe_water_solubility(150, x0 = 1e-4, solute_class = "phenolic"), "Srinivas")
  n_sr <- attr(swe_water_solubility(120, x0 = 1e-3, model = "srinivas", solute_class = "acid", warn = FALSE), "applicability")
  expect_named(n_sr, c("acid_srinivas", "srinivas_spread"))
  #C = 11 is a compromise over three phenolics: the spread note comes with phenolics too
  expect_warning(swe_water_solubility(120, x0 = 1e-3, model = "srinivas", solute_class = "phenolic"), "compromise")
  #...but only with the published C = 11, not with a C fitted to measured data
  expect_false("srinivas_spread" %in% names(attr(swe_water_solubility(120, x0 = 1e-3, model = "srinivas", solute_class = "phenolic",
                                                                      C = 6.5, warn = FALSE), "applicability")))
  expect_true("srinivas_spread" %in% names(attr(swe_water_solubility(120, x0 = 1e-3, model = "srinivas", solute_class = "acid",
                                                                     C = 11, warn = FALSE), "applicability")))
  #150 degC (423 K) lies above the Srinivas basis (415.85 K)
  expect_true("extrapolated" %in% names(attr(swe_water_solubility(150, x0 = 1e-3, model = "srinivas",
                                                                  solute_class = "phenolic", warn = FALSE), "applicability")))
  hi <- swe_water_solubility(c(150, 300), x0 = 1e-8, warn = FALSE)
  expect_true("extrapolated" %in% names(attr(hi, "applicability")))
  expect_match(hi$flag[2], "extrapolated")
  big <- swe_water_solubility(c(50, 250), x0 = 0.05, warn = FALSE)
  expect_true("x0_high" %in% names(attr(big, "applicability")))
  expect_true(is.na(big$x[2]))
  expect_match(big$flag[2], ">= 1")
  sc <- swe_water_solubility(380, x0 = 1e-8, M = 100, warn = FALSE)
  expect_true(is.na(sc$rho_kgm3))
  expect_match(sc$flag, "not liquid")
  expect_match(swe_water_solubility(10, x0 = 1e-8, warn = FALSE)$flag, "below the reference")
})

test_that("swe_water_solubility validates its arguments...", {
  expect_error(swe_water_solubility(100), "either")
  expect_error(swe_water_solubility(100, x0 = 1e-6, S0_gL = 1, M = 100), "either")
  expect_error(swe_water_solubility(100, S0_gL = 1), "molar mass")
  expect_error(swe_water_solubility(100, x0 = 1.2), "below 1")
  expect_error(swe_water_solubility(100, x0 = -1), "x0")
  expect_error(swe_water_solubility(NA_real_, x0 = 1e-6), "T_C")
  expect_error(swe_water_solubility(100, x0 = 1e-6, P_bar = "high"), "sat")
  expect_error(swe_water_solubility(100, x0 = 1e-6, model = "kayan"))
  expect_error(swe_water_solubility(100, x0 = 1e-6, S0_gkg = 1, M = 100), "either")
  expect_error(swe_water_solubility(100, S0_gkg = 1), "molar mass")
  expect_error(swe_water_solubility(100, x0 = 1e-6, solute_state = "gas"))
})

test_that("the published constants against measured data (Srinivas et al. 2010; Karasek et al. 2006)...", {
  #Srinivas, King, Howard & Monrad (2010), J. Chem. Eng. Data 55:3101, NIST ThermoML record je901097n: mass concentrations
  #(kg/m3 per volume of water, up to 2870 g/L) read as g per kg water; T0 = 298.75 K, x0 held fixed
  TT <- c(41.5, 61.8, 82.1, 102.2, 122.5, 142.7)
  ga_S <- c(25, 83.7, 211, 532, 1000, 2870); pc_S <- c(44.3, 95.3, 175, 305, 773, 1180); ct_S <- c(5.03, 44.4, 128, 263, 423, 576)
  ga <- swe_fit_water_solubility(TT, S_gkg = ga_S, M = 170.12, S0_gkg = 13, T0_C = 25.6, model = "srinivas")
  pc <- swe_fit_water_solubility(TT, S_gkg = pc_S, M = 154.12, S0_gkg = 29.4, T0_C = 25.6, model = "srinivas")
  ct <- swe_fit_water_solubility(TT, S_gkg = ct_S, M = 290.27, S0_gkg = 2.26, T0_C = 25.6, model = "srinivas")
  expect_lt(abs(ga$C - 11.12), 0.02); expect_lt(abs(pc$C - 6.50), 0.02); expect_lt(abs(ct$C - 12.88), 0.02)
  expect_gt(pc$C, 6); expect_lt(pc$C, 7.5)
  #Read per kg water, 2870 g/L of gallic acid is the mole fraction tabulated by Yabalak et al. (2023, Table 3): 0.233
  expect_lt(abs(ga$fitted$x_obs[6] - 0.233), 0.001)
  #The published C = 11: within 1.3-fold for gallic acid, up to ~3.1-fold too high for protocatechuic acid and ~2.4-fold
  #too low for catechin
  rat <- function(S, S0, M) swe_water_solubility(TT, S0_gkg = S0, M = M, T0_C = 25.6, model = "srinivas", warn = FALSE)$x/
    ((S/M)/(S/M + 1000/18.015268))        #ratio of mole fractions
  r_ga <- rat(ga_S, 13, 170.12); r_pc <- rat(pc_S, 29.4, 154.12); r_ct <- rat(ct_S, 2.26, 290.27)
  expect_lt(max(r_ga, 1/r_ga), 1.3)
  expect_gt(max(r_pc), 2.9); expect_lt(max(r_pc), 3.3)
  expect_gt(1/min(r_ct), 2.2); expect_lt(1/min(r_ct), 2.6)
  #Protocatechuic end points of Yabalak et al. (2023, Table 3): x = 3.55e-3 (298.75 K) and 0.126 (415.85 K); C = 11 -> ~0.385
  pe <- swe_water_solubility(415.85 - 273.15, x0 = 3.55e-3, T0_C = 25.6, model = "srinivas", warn = FALSE)$x
  expect_gt(pe/0.126, 2.9); expect_lt(pe/0.126, 3.2)
  #Anthracene (crystalline), Karasek, Planeta & Roth (2006), J. Chem. Eng. Data 51:616 (ThermoML je050427r), mole fractions at
  #3.9-7.7 MPa, with x0 = 8.1e-9 at 25 degC (Miller et al. 1998 via Yabalak et al. 2023): C = 15 within 1.7-fold, fitted C ~14.4
  TA <- c(40.05, 60.05, 80.05, 100.05, 120.05, 140.05, 160.05, 180.05, 200.05, 210.05)
  xA <- c(1.19e-8, 4.22e-8, 1.37e-7, 4.57e-7, 1.54e-6, 5.37e-6, 1.59e-5, 4.84e-5, 1.30e-4, 2.20e-4)
  pA <- swe_water_solubility(TA, x0 = 8.1e-9, warn = FALSE)$x/xA
  expect_lt(max(pA, 1/pA), 1.7)
  fA <- swe_fit_water_solubility(TA, x = xA, x0 = 8.1e-9)
  expect_lt(abs(fA$C - 14.44), 0.02)
  expect_lt(abs(fA$se[["C"]] - 0.98), 0.02)
})

test_that("liquid solutes: C = 15 over-predicts, C = 0 is the default and C can be fitted (Mathis et al. 2004)...", {
  #Mathis, Gizir & Yang (2004), J. Chem. Eng. Data 49:1269 (NIST ThermoML je034235c): liquid alkylbenzenes in water at 50 bar,
  #298 / 373 / 423 / 473 K. The Miller C = 15 (fitted to crystalline solids) over-predicts them 3-5x at 373 K and ~33-35x at 473 K.
  T_C <- c(298, 373, 423, 473) - 273.15
  liq <- list(ethylbenzene = c(2.8e-5, 9.2e-5, 2.4e-4, 8.1e-4), m_xylene = c(3.7e-5, 8e-5, 2.7e-4, 1.02e-3),
              benzene = c(4.2e-4, 8.1e-4, 1.7e-3, 4.6e-3))
  for (xx in liq) {
    s15 <- swe_water_solubility(T_C[-1], x0 = xx[1], T0_C = T_C[1], warn = FALSE)$x/xx[-1]
    expect_true(all(s15 > 3)); expect_gt(s15[3], 30)
    l <- swe_water_solubility(T_C[-1], x0 = xx[1], T0_C = T_C[1], solute_state = "liquid", warn = FALSE)
    expect_equal(attr(l, "settings")$C, 0)
    expect_equal(attr(l, "settings")$solute_state, "liquid")
    r0 <- l$x/xx[-1]
    expect_true(all(r0 > 1 & r0 < 3.7))                  #C = 0 over-predicts, but within a factor of ~3.6
    f <- swe_fit_water_solubility(T_C[-1], x = xx[-1], x0 = xx[1], T0_C = T_C[1])
    expect_gt(f$C, -4.6); expect_lt(f$C, -3.4)           #liquids give C of about -4 in the Miller form
  }
  #Notes: C = 0 for a liquid -> accuracy note; C > 0 for a liquid -> warning; a fitted negative C -> no liquid note
  n0 <- attr(swe_water_solubility(150, x0 = 2.8e-5, solute_state = "liquid", warn = FALSE), "applicability")
  expect_true("liquid_solute" %in% names(n0))
  expect_warning(swe_water_solubility(150, x0 = 2.8e-5, C = 15, solute_state = "liquid"), "liquid at T0 but C > 0")
  nneg <- attr(swe_water_solubility(150, x0 = 2.8e-5, C = -4, solute_state = "liquid", warn = FALSE), "applicability")
  expect_false(any(c("liquid_solute", "liquid_C") %in% names(nneg)))
  #The Srinivas form gives the same C = 0 estimate for a liquid; model-choice notes are not issued for liquids
  ls <- swe_water_solubility(c(100, 150), x0 = 2.8e-5, model = "srinivas", solute_class = "phenolic", solute_state = "liquid", warn = FALSE)
  expect_equal(ls$x, swe_water_solubility(c(100, 150), x0 = 2.8e-5, solute_state = "liquid", warn = FALSE)$x)
  expect_false(any(c("phenolic_miller", "srinivas_spread") %in% names(attr(ls, "applicability"))))
  #Liquid-solute data end at 473 K: higher temperatures are flagged
  hi <- swe_water_solubility(c(150, 220), x0 = 2.8e-5, solute_state = "liquid", warn = FALSE)
  expect_true("extrapolated_liquid" %in% names(attr(hi, "applicability")))
  expect_match(hi$flag[2], "extrapolated"); expect_equal(hi$flag[1], "ok")
  #Solids are unchanged by the new argument
  expect_equal(swe_water_solubility(150, x0 = 1e-8, solute_state = "solid", warn = FALSE)$x, swe_water_solubility(150, x0 = 1e-8, warn = FALSE)$x)
})

test_that("the bundled measured data (extdata/examples) reproduce the documented fits...", {
  f <- system.file("extdata", "examples", "swe_water_solubility_measured.csv", package = "supeRcrit")
  skip_if(!nzchar(f), "swe_water_solubility_measured.csv is not installed")
  d <- utils::read.csv(f, stringsAsFactors = FALSE)
  expect_true(all(c("compound", "solute_state", "M_g_mol", "T_C", "value", "unit", "reference", "doi") %in% names(d)))
  fit1 <- function(cmp, model, x0 = NULL) {
    s <- d[d$compound == cmp, ]; s <- s[order(s$T_C), ]
    if (is.null(x0)) {    #first (lowest-temperature) point is the ambient value
      a <- s[1, ]; s <- s[-1, ]
      if (a$unit == "x") swe_fit_water_solubility(s$T_C, x = s$value, x0 = a$value, T0_C = a$T_C, model = model)
      else swe_fit_water_solubility(s$T_C, S_gkg = s$value, M = a$M_g_mol, S0_gkg = a$value, T0_C = a$T_C, model = model)
    } else swe_fit_water_solubility(s$T_C[s$T_C > 30], x = s$value[s$T_C > 30], x0 = x0, model = model)
  }
  expect_lt(abs(fit1("gallic acid", "srinivas")$C - 11.12), 0.02)
  expect_lt(abs(fit1("protocatechuic acid", "srinivas")$C - 6.50), 0.02)
  expect_lt(abs(fit1("(+)-catechin", "srinivas")$C - 12.88), 0.02)
  expect_lt(abs(fit1("anthracene", "miller", x0 = 8.1e-9)$C - 14.44), 0.02)
  for (cmp in c("ethylbenzene", "m-xylene", "benzene")) {
    expect_true(all(d$solute_state[d$compound == cmp] == "liquid"))
    C <- fit1(cmp, "miller")$C
    expect_gt(C, -4.2); expect_lt(C, -3.7)
  }
})

test_that("solubilities in g per kg water need no density...", {
  M <- 170.12; Mw <- 18.015268
  r <- swe_water_solubility(c(25.6, 100), S0_gkg = 13, M = M, T0_C = 25.6, model = "srinivas", warn = FALSE)
  expect_equal(r$x[1], (13/M)/(13/M + 1000/Mw))
  expect_equal(r$g_per_kg[1], 13, tolerance = 1e-12)
  TT <- c(60, 90, 120)
  xs <- swe_water_solubility(TT, x0 = 1e-3, T0_C = 25.6, model = "srinivas", C = 9, M = M, warn = FALSE)
  w <- 1000*(M/Mw)*xs$x/(1 - xs$x)
  expect_equal(xs$g_per_kg, w)
  f_w <- swe_fit_water_solubility(TT, S_gkg = w, M = M, S0_gkg = 1000*(M/Mw)*1e-3/(1 - 1e-3), T0_C = 25.6, model = "srinivas")
  expect_equal(f_w$C, 9, tolerance = 1e-10)
  expect_equal(f_w$x0, 1e-3, tolerance = 1e-12)
  expect_error(swe_fit_water_solubility(TT, S_gkg = w), "molar mass")
  expect_error(swe_fit_water_solubility(TT, x = xs$x, S_gkg = w, M = M), "either")
  expect_error(swe_fit_water_solubility(TT, x = xs$x, x0 = 1e-3, S0_gkg = 1, M = M), "not several")
})

test_that("swe_fit_water_solubility recovers C (and x0) from measured points...", {
  TT <- c(50, 100, 150, 200)
  xx <- swe_water_solubility(TT, x0 = 2e-7, C = 12.5, warn = FALSE)$x
  f1 <- swe_fit_water_solubility(TT, x = xx, x0 = 2e-7)
  expect_equal(f1$C, 12.5, tolerance = 1e-10)
  expect_false(f1$fit_x0)
  expect_equal(f1$max_fold, 1, tolerance = 1e-10)
  f2 <- swe_fit_water_solubility(TT, x = xx)
  expect_true(f2$fit_x0)
  expect_equal(f2$C, 12.5, tolerance = 1e-8)
  expect_equal(f2$x0, 2e-7, tolerance = 1e-8)
  #Noisy data: standard errors are reported and the fit is centred
  noisy <- xx*exp(c(0.1, -0.1, 0.05, -0.05))
  f3 <- swe_fit_water_solubility(TT, x = noisy)
  expect_true(all(is.finite(f3$se)))
  expect_gt(f3$max_fold, 1)
  #g/L input (per litre of water at each temperature) gives the same C as the mole fractions
  gl <- swe_water_solubility(TT, x0 = 2e-7, C = 12.5, M = 180, warn = FALSE)$g_per_L
  f4 <- swe_fit_water_solubility(TT, S_gL = gl, M = 180, x0 = 2e-7)
  expect_equal(f4$C, 12.5, tolerance = 1e-8)
  #Srinivas form
  xs <- swe_water_solubility(c(60, 90, 120), x0 = 1e-3, model = "srinivas", C = 9, warn = FALSE)$x
  expect_equal(swe_fit_water_solubility(c(60, 90, 120), x = xs, x0 = 1e-3, model = "srinivas")$C, 9, tolerance = 1e-10)
  #Errors
  expect_error(swe_fit_water_solubility(c(25, 25), x = c(1e-6, 1e-6)), "distinct")
  expect_error(swe_fit_water_solubility(25, x = 1e-6, x0 = 1e-6), "other than T0")
  expect_error(swe_fit_water_solubility(TT, S_gL = gl), "molar mass")
  expect_error(swe_fit_water_solubility(TT, x = xx, fit_x0 = FALSE), "ambient")
  expect_warning(swe_fit_water_solubility(c(TT, 120), x = c(xx, NA), x0 = 2e-7), "dropped")
})
