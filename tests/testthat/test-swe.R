#Tests for subcritical water properties (water_props), SWE kinetics with degradation
#(tws_deg_eq, swe_fit_deg, swe_arrhenius, swe_window) and two-stage biorefinery economics (biorefinery_com)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Ionic product (Bandura & Lvov 2006)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("pKw reproduces the IAPWS program-verification values...", {
  #IAPWS R11-07(2019), Table 3 (T/K, rho/(g cm-3), pKw). Printed to 6-7 significant digits -> tolerance 2e-6.
  r07 <- data.frame(T = c(300, 600, 600, 800, 800), rho = c(1.0, 0.07, 0.7, 0.2, 1.2),
                    pkw = c(13.906565, 21.048874, 11.203153, 15.089765, 6.438330))
  expect_lt(max(abs(supeRcrit:::.swe_pkw(r07$T, r07$rho, "R11-07") - r07$pkw)), 2e-6)
  #IAPWS R11-24 (2024 revision), Table 2
  r24 <- data.frame(T = c(300, 600, 600, 800, 800, 1270), rho = c(1.0, 0.07, 0.7, 0.2, 1.2, 0),
                    pkw = c(13.906672, 20.161651, 11.147093, 14.487671, 6.4058649, 35.081557))
  expect_lt(max(abs(supeRcrit:::.swe_pkw(r24$T, r24$rho, "R11-24") - r24$pkw)), 2e-6)
})

test_that("water_props pKw follows the IAPWS tabulated values along the saturation curve...", {
  #IAPWS R11-24 Table 3, row "psat" (2 decimals; densities from IAPWS-95): 25 -> 13.99, 100 -> 12.25,
  #200 -> 11.31, 250 -> 11.19, 300 -> 11.29 (at 25 degC the table row is at 0.1 MPa). Tolerance 0.01 = rounding + density.
  wp <- water_props(c(25, 100, 200, 250, 300), P_bar = "sat", pkw_model = "R11-24")
  expect_lt(max(abs(wp$pKw - c(13.99, 12.25, 11.31, 11.19, 11.29))), 0.011)
  #R11-07 at 25 degC / 1 atm: the classical 13.995 (IAPWS tables: 13.99 at 25 degC, 0.1 MPa)
  expect_lt(abs(water_props(25, 1.01325)$pKw - 13.995), 0.002)
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Relative permittivity (Uematsu & Franck 1980)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("Uematsu-Franck permittivity agrees with the IAPWS R8-97 reference values in the liquid...", {
  #IAPWS R8-97 (Fernandez et al. 1997): Table 4 (program verification; rho in mol/dm3 x 18.015268) and Table 3.
  #Uematsu-Franck is a different (older) correlation, so agreement is checked to 0.5% (actual: 0.05-0.3%).
  ref <- data.frame(T = c(300, 300, 323, 373, 523),
                    rho = c(55.31735*18.015268, 55.56148*18.015268, 988.10, 958.46, 900),
                    eps = c(77.74735, 78.11269, 69.96, 55.57, 32.23))
  uf <- supeRcrit:::.swe_eps_uf(ref$T, ref$rho)
  expect_true(all(abs(uf/ref$eps - 1) < 0.005))
  #End to end (density from h2o_dens): 25 degC / 1 atm -> 78.41 (IAPWS R8-97), 100 degC sat ~55.5, 250 degC sat ~27
  wp <- water_props(c(25, 100, 250))
  expect_equal(wp$eps_r[1], 78.41, tolerance = 0.005)
  expect_equal(wp$eps_r[2], 55.5, tolerance = 0.005)
  expect_equal(wp$eps_r[3], 27.0, tolerance = 0.01)
  #Density itself: IAPWS R8-97 Table 4 gives 55.31735 mol/dm3 at 300 K, 0.101325 MPa
  expect_equal(water_props(26.85, 1.01325)$rho_kgm3, 55.31735*18.015268, tolerance = 1e-4)
  #Equivalent solvents: room-temperature water is water; ~250 degC water behaves like ethanol (eps ~24.5-27)
  expect_equal(wp$equiv_solvent[1], "water")
  expect_equal(wp$equiv_solvent[3], "ethanol")
})

test_that("water_props flags invalid states instead of failing...", {
  wp <- water_props(c(200, 250, 400, 25), P_bar = c(10, 300, 100, 1))
  expect_equal(wp$valid, c(FALSE, FALSE, FALSE, TRUE))
  expect_true(all(is.na(wp$rho_kgm3[1:3])))
  expect_match(wp$flag[1], "saturation")
  expect_true(is.finite(wp$eps_r[4]))
  expect_error(water_props(100, P_bar = "foo"), "sat")
  expect_s3_class(water_props_plot(), "ggplot")
})

test_that("Hansen parameters equal the reference at 25 degC / 1 atm and decrease with temperature...", {
  hsp <- water_props(25, 1.01325)
  expect_equal(unname(unlist(hsp[, c("dD", "dP", "dH")])), c(15.5, 16.0, 42.3), tolerance = 1e-10)
  wp <- water_props(c(25, 100, 200))
  expect_true(all(diff(wp$dH) < 0) && all(diff(wp$dP) < 0) && all(diff(wp$dD) < 0))
  #Closed form == integral of the Hansen-Beerbower rate with alpha from finite differences (100 -> 101 degC)
  a <- water_props(100.5, 2)$alpha_K
  w <- water_props(c(100, 101), 2)
  expect_equal(log(w$dD[2]/w$dD[1]), -1.25*a*1, tolerance = 1e-3)
  expect_equal(log(w$dH[2]/w$dH[1]), -(1.22e-3 + 0.5*a)*1, tolerance = 1e-3)
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Kinetics with degradation
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("tws_deg_eq reduces exactly to tws_eq when kd = 0 and conserves mass...", {
  tt <- c(0, 1, 5, 10, 30, 60, 120, 300)
  for(md in c("parallel", "consecutive")) {
    expect_equal(tws_deg_eq(tt, 0.2, 0.01, 0.65, kd = 0, c0 = 1, mode = md), tws_eq(tt, 0.2, 0.01, 0.65), tolerance = 1e-14)
    expect_equal(tws_deg_eq(tt, 0.2, 0.01, 0.65, kd = 0, c0 = 7, mode = md), 7*tws_eq(tt, 0.2, 0.01, 0.65), tolerance = 1e-14)
    all <- tws_deg_eq(tt, 0.2, 0.01, 0.65, kd = 0.02, c0 = 3, mode = md, what = "all")
    expect_equal(all$yield + all$degraded + all$remaining, rep(3, length(tt)), tolerance = 1e-12)
  }
  #Parallel plateau = c0 [f k1/(k1+kd) + (1-f) k2/(k2+kd)]
  expect_equal(tws_deg_eq(1e5, 0.2, 0.01, 0.65, 0.02, c0 = 3), 3*(0.65*0.2/0.22 + 0.35*0.01/0.03), tolerance = 1e-10)
  #Consecutive: k = kd limit is continuous
  expect_equal(tws_deg_eq(10, 0.05, 0.01, 1, kd = 0.05, mode = "consecutive"),
               tws_deg_eq(10, 0.05, 0.01, 1, kd = 0.05*(1 + 1e-7), mode = "consecutive"), tolerance = 1e-6)
})

test_that("swe_fit_deg recovers the parameters of synthetic yield curves...", {
  tt <- c(2, 5, 10, 15, 20, 30, 45, 60, 90, 120)
  yy <- tws_deg_eq(tt, k1 = 0.25, k2 = 0.03, f = 0.55, kd = 0.01, c0 = 10)
  fit <- swe_fit_deg(tt, yy, c0 = 10)
  expect_equal(unname(fit$pars[c("k1", "k2", "f", "kd")]), c(0.25, 0.03, 0.55, 0.01), tolerance = 1e-3)
  expect_gt(fit$errors[["r2"]], 0.99999)
  expect_s3_class(fit$plot, "ggplot")
  #Fast site always labelled 1, whichever way round the data were generated
  yy2 <- tws_deg_eq(tt, k1 = 0.03, k2 = 0.25, f = 0.45, kd = 0.01, c0 = 10)
  fit2 <- swe_fit_deg(data.frame(t = tt, y = yy2), c0 = 10)
  expect_equal(unname(fit2$pars[c("k1", "k2", "f")]), c(0.25, 0.03, 0.55), tolerance = 1e-3)
  #Consecutive scheme: c0 and kd both identifiable
  yy3 <- tws_deg_eq(tt, 0.25, 0.03, 0.55, 0.01, 10, mode = "consecutive")
  fit3 <- swe_fit_deg(tt, yy3, c0 = NULL, mode = "consecutive")
  expect_equal(unname(fit3$pars), c(0.25, 0.03, 0.55, 0.01, 10), tolerance = 1e-3)
  #Parallel with c0 AND kd free is not identifiable
  expect_error(swe_fit_deg(tt, yy, c0 = NULL), "identifiable")
  #Fixed kd = 0 on a plain two-site curve
  fit4 <- swe_fit_deg(tt, 5*tws_eq(tt, 0.3, 0.02, 0.7), c0 = 5, kd = 0)
  expect_equal(unname(fit4$pars[c("k1", "k2", "f", "kd")]), c(0.3, 0.02, 0.7, 0), tolerance = 1e-3)
})

test_that("swe_arrhenius recovers A and Ea from synthetic k(T)...", {
  TT <- c(120, 140, 160, 180, 200)
  kk <- 5e6*exp(-60000/(8.314462618*(TT + 273.15)))
  arr <- swe_arrhenius(TT, kk)
  expect_equal(arr$A, 5e6, tolerance = 1e-8)
  expect_equal(arr$Ea, 60000, tolerance = 1e-8)
  expect_equal(arr$r2, 1, tolerance = 1e-12)
  expect_equal(arr$predict(150), 5e6*exp(-60000/(8.314462618*423.15)), tolerance = 1e-8)
  #With 3% multiplicative noise the estimate is still close
  set.seed(42)
  arr2 <- swe_arrhenius(TT, kk*exp(stats::rnorm(5, 0, 0.03)))
  expect_lt(abs(arr2$Ea_kJ - 60), 5)
  expect_warning(swe_arrhenius(c(TT, 210), c(kk, 0)), "dropped")
})

test_that("swe_window respects the by-product and degradation limits...", {
  k1 <- c(A = 2e5, Ea = 50000); k2 <- c(A = 5e4, Ea = 55000); kd <- c(A = 1e9, Ea = 90000)
  hmf <- list(k = c(A = 1e10, Ea = 110000), order = 0, limit = 0.01, name = "HMF")
  free <- swe_window(k1, k2, kd, f = 0.6, c0 = 10, byproduct = c(hmf[c("k", "order", "name")], limit = Inf))
  win <- swe_window(k1, k2, kd, f = 0.6, c0 = 10, byproduct = hmf)
  #The limit binds: the unconstrained optimum exceeds it, the constrained one does not
  expect_gt(free$best$byproduct, 0.01)
  expect_lte(win$best$byproduct, 0.01)
  expect_true(all(win$grid$byproduct[win$grid$feasible] <= 0.01))
  expect_lte(win$best$yield, free$best$yield)
  #The optimum is the best feasible yield on the grid
  expect_equal(win$best$yield, max(win$grid$yield[win$grid$feasible & win$grid$t > 0]))
  expect_s3_class(win$plot, "ggplot")
  #Degradation cap
  win2 <- swe_window(k1, k2, kd, f = 0.6, c0 = 10, max_degraded = 0.05)
  expect_lte(win2$best$degraded_frac, 0.05)
  #First-order by-product from a precursor with its own loss term
  win3 <- swe_window(k1, k2, kd, f = 0.6, c0 = 10,
                     byproduct = list(k = c(A = 1e8, Ea = 100000), order = 1, precursor = 50, k_loss = 0.001, limit = 0.5))
  expect_lte(win3$best$byproduct, 0.5)
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Biorefinery cascade economics
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("biorefinery_com combines two calcom stages with a free residue feed...", {
  common <- list(cut = c(pw_main = 25, pr_kwh = 0.13, pw_dry = 2, pw_com = 1, pw_evap = 13.3,
                         cap_dry = 4.16, cap_com = 20, cap_evap = 60),
                 col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
                 fci = c(capex = 150000, maint = 250, other = 1210))
  s1 <- c(list(input = c(time = 120, yield = 5), comode = "sfe",
               gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 30, pr_sale = 90),
               crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, recp = 60, rect = 10, sept = 55)), common)
  s2 <- c(list(input = c(time = 120, yield = 15), comode = "swe",
               gen = c(volex = 30, load = 9, pres = 50, temp = 160, flow = 3000, extime = 30, pr_sale = 25),
               crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.01)), common)
  bio <- biorefinery_com(s1, s2, labels = c("SFE", "SWE"))
  sm <- bio$summary
  expect_equal(sm$stage, c("SFE", "SWE", "Combined"))
  for(cl in c("COM", "revenue", "profit", "extract_kg", "CRM", "CUT"))
    expect_equal(sm[3, cl], sm[1, cl] + sm[2, cl], tolerance = 1e-12)
  expect_equal(sm[3, "SC_per_kg"], sm[3, "COM"]/sm[3, "extract_kg"], tolerance = 1e-12)
  #Stage 2: zero raw-material cost, loaded with the stage-1 residue (9 kg x (1 - 5%))
  expect_equal(sm[2, "raw_material_cost"], 0)
  expect_equal(sm[2, "load_kg"], 9*(1 - 0.05))
  expect_equal(bio$stage_args$SWE$crm[["pr_mat"]], 0)
  #Same cycle time -> stage 1 makes exactly the residue stage 2 needs
  expect_equal(bio$residue$coverage, 1)
  #Stage 1 is plain calcom
  r1 <- NULL
  utils::capture.output(r1 <- do.call(calcom, c(s1, draw = FALSE)))
  expect_equal(sm[1, "COM"], r1$simple_output$COM)
  expect_s3_class(bio$plot, "ggplot")
  #A shorter stage-2 cycle needs more residue than stage 1 produces
  s2b <- s2; s2b$input <- c(time = 60, yield = 15)
  expect_warning(biorefinery_com(s1, s2b), "residue")
})
