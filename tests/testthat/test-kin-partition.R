#Tests for the partition-regime extraction models (R/kin_partition.R): broken/intact-cell partition model after
#Sovova (2005) with solid-fluid equilibrium (plug flow / ideal mixing, optional solubility limit) and the Kubatova et
#al. (2002) thermodynamic partition (K_D) model (stepwise published form by default).

sov_gen <- function(model, x, pars, const) {
  def <- .kin_def(model)
  def$fun(x, pars, def$prep(const))
}

# Brute-force reference: n ideal mixers in series with local equilibrium y = min(ys, beta*P) (RK4)
sov_sim <- function(tout, xu, G, K, k, qp, gam, ys, n, dt) {
  beta <- K / (1 + gam * K)
  P <- rep(G * xu, n); e <- 0; t <- 0; out <- numeric(length(tout))
  rhs <- function(t, P) {
    y <- pmin(ys, beta * P)
    list(dP = (1 - G) * xu * k * exp(-k * t) + n * qp * (c(0, y[-n]) - y), de = qp * y[n])
  }
  for (j in seq_along(tout)) {
    while (t + dt <= tout[j] + 1e-12) {
      k1 <- rhs(t, P); k2 <- rhs(t + dt / 2, P + dt / 2 * k1$dP)
      k3 <- rhs(t + dt / 2, P + dt / 2 * k2$dP); k4 <- rhs(t + dt, P + dt * k3$dP)
      P <- P + dt / 6 * (k1$dP + 2 * k2$dP + 2 * k3$dP + k4$dP)
      e <- e + dt / 6 * (k1$de + 2 * k2$de + 2 * k3$de + k4$de); t <- t + dt
    }
    out[j] <- e
  }
  out
}

test_that("ideal-mixing limits reproduce Sovova et al. (2016) Eqs. 11, 12 and 25 with negligible mass-transfer time", {
  q <- c(0.5, 1, 2, 5, 10, 20, 40)
  #No intact cells, no solubility limit: e = x_u [1 - exp(-K q/(1 + gamma K))]
  e <- .kin_sov_mix(q, xu = 0.3, G = 1, K = 0.05, k = 1, qp = 1, gam = 0.4, ys = Inf)
  expect_equal(e, 0.3 * (1 - exp(-0.05 * q / (1 + 0.4 * 0.05))), tolerance = 1e-12)
  #With solubility: constant-rate period e = ys q up to q1, then desorption (Nannochloropsis-like values, Table 2)
  xu <- 0.345; ys <- 0.0093; K <- 0.049; gam <- 0.5
  xt <- ys / K
  q1 <- (xu - xt) / ys - gam                       #Eq. 12 with t_c = 0: t1 = (xu - xt)/(gamma ys) t_r - t_r
  e1 <- xu - xt - gam * ys                         #Eq. 12
  qq <- c(0.3, 0.6, 0.9) * q1
  expect_equal(.kin_sov_mix(qq, xu, 1, K, 1, 1, gam, ys), ys * qq, tolerance = 1e-10)          #Eq. 11
  expect_equal(.kin_sov_mix(q1, xu, 1, K, 1, 1, gam, ys), e1, tolerance = 1e-9)
  qd <- q1 + c(1, 5, 20, 60)
  expect_equal(.kin_sov_mix(qd, xu, 1, K, 1, 1, gam, ys),
               xu - (xu - e1) * exp(-K * (qd - q1) / (1 + gam * K)), tolerance = 1e-9)         #Eq. 25, t_c = 0
})

test_that("plug-flow limits reproduce Sovova et al. (2016) Eq. 8 and the two-line evaluation of Coelho et al. (2012)", {
  #G = 1, gamma = 0: e = K x0 q until the partition front leaves the bed at q = 1/K
  q <- c(0.5, 1, 1.9, 2.5, 5)
  expect_equal(.kin_sov_plug(q, xu = 0.03, G = 1, K = 0.5, k = 1, qp = 1, gam = 0, ys = Inf),
               pmin(0.5 * 0.03 * q, 0.03), tolerance = 1e-12)
  #Initial slope C0 and Coelho Eq. 12: K' = q0/C0 - gamma/r equals 1/(G K)
  xu <- 0.034; G <- 0.6; K <- 0.8; gam <- 0.25; k <- 0.02
  C0 <- .kin_sov_plug(1e-6, xu, G, K, k, 1, gam, Inf) / 1e-6
  expect_equal(C0, K * G * xu / (1 + gam * K), tolerance = 1e-5)
  expect_equal(xu / C0 - gam / G, 1 / (G * K), tolerance = 1e-4)
  #Second period: e = x_u [1 - C1 exp(-C2 t)] with C2 = k_i (Coelho Eq. 9)
  tf <- (1 + gam * K) / K
  tt <- tf + c(5, 20, 60, 120)
  ee <- .kin_sov_plug(tt, xu, G, K, k, 1, gam, Inf)
  expect_equal(unname(-stats::coef(stats::lm(log(xu - ee) ~ tt))[2]), k, tolerance = 1e-8)
})

test_that("closed-form solutions agree with a brute-force mixers-in-series integration", {
  tt <- c(10, 30, 60, 100, 160)
  cases <- list(c(xu = 5, G = 0.6, K = 0.8, k = 0.01, qp = 0.1, gam = 0.3, ys = Inf),
                c(xu = 5, G = 0.6, K = 0.8, k = 0.01, qp = 0.1, gam = 0.3, ys = 0.6),
                c(xu = 5, G = 0.05, K = 0.5, k = 0.2, qp = 0.1, gam = 0.2, ys = 0.4))
  for (cs in cases) {
    a <- as.list(cs)
    mix <- do.call(.kin_sov_mix, c(list(t = tt), a))
    expect_equal(mix, sov_sim(tt, a$xu, a$G, a$K, a$k, a$qp, a$gam, a$ys, n = 1, dt = 0.02), tolerance = 1e-4)
    plug <- do.call(.kin_sov_plug, c(list(t = tt), a))
    expect_equal(plug, sov_sim(tt, a$xu, a$G, a$K, a$k, a$qp, a$gam, a$ys, n = 200, dt = 0.02), tolerance = 2e-3)
    #Mass conservation
    expect_equal(do.call(.kin_sov_mix, c(list(t = 1e5), a)), a$xu, tolerance = 1e-8)
    expect_equal(do.call(.kin_sov_plug, c(list(t = 1e5), a)), a$xu, tolerance = 1e-8)
  }
})

test_that("the K_D model reproduces the published stepwise equation and its continuous limit", {
  #Kubatova et al. (2002) Eq. (1) evaluated by hand with numbers resembling Jamaludin et al. (2021): K_D = 9
  #(scopoletin, 100 degC, Table 2: 9.0-9.3), m = 2 g, 2.5 mL fractions (2.5 min at 1 mL/min, Sec. 2.3) and water at
  #100 degC (958.4 kg/m3)
  KD <- 9; m <- 2000; rho <- 0.9584 * 1000; dV <- 2.5
  F1 <- 0 + (1 - 0) / (KD * m / (rho * dV) + 1)
  F2 <- F1 + (1 - F1) / (KD * m / (rho * dV) + 1)
  F3 <- F2 + (1 - F2) / (KD * m / (rho * 2 * dV) + 1)      #a double-volume third fraction
  V <- c(2.5, 5, 10)
  q <- rho * V / m
  expect_equal(.kin_kd_frac(q, KD, "stepwise", qb = q), c(F1, F2, F3), tolerance = 1e-12)
  expect_equal(F1, 1 / (1 + 18000 / 2396), tolerance = 1e-12)
  #Between boundaries the same equation with V_b = requested volume
  expect_equal(.kin_kd_frac(rho * 7 / m, KD, "stepwise", qb = q), F2 + (1 - F2) / (KD * m / (rho * 2) + 1), tolerance = 1e-12)
  #Continuous limit
  qs <- seq(0.002, 20, by = 0.002)
  expect_equal(.kin_kd_frac(c(1, 5, 20), KD, "stepwise", qb = qs), 1 - exp(-c(1, 5, 20) / KD), tolerance = 1e-3)
  expect_equal(.kin_kd_frac(c(1, 5, 20), KD), 1 - exp(-c(1, 5, 20) / KD), tolerance = 1e-14)
})

test_that("kubatova fits recover K_D (q and time abscissa, continuous and stepwise forms)", {
  set.seed(11)
  q <- c(0, 0.5, 1, 2, 3, 5, 7, 10, 14, 20)
  y <- 8 * .kin_kd_frac(q, 4) + c(0, stats::rnorm(9, 0, 0.01))
  cont <- list(kd_form = "continuous")
  f <- kin_fit(q, y, model = "kubatova", x_type = "q", const = cont)
  expect_equal(f$pars[["K_D"]], 4, tolerance = 0.02)
  expect_equal(f$pars[["S0"]], 8, tolerance = 0.01)
  expect_equal(f$derived[["q_half"]], log(2) * f$pars[["K_D"]])
  #The continuous form is the Zekovic exponential with k = 1/K_D on the q abscissa
  z <- kin_fit(q, y, model = "zekovic", x_type = "q")
  expect_equal(1 / z$pars[["k"]], f$pars[["K_D"]], tolerance = 1e-5)
  #Time abscissa: q = flow * t / mass (6 g/min, 300 g -> q' = 0.02 per min)
  tt <- q / 0.02
  ft <- kin_fit(tt, y, model = "kubatova", const = list(flow = 6, mass_in = 300, kd_form = "continuous"))
  expect_equal(ft$pars[["K_D"]], f$pars[["K_D"]], tolerance = 1e-5)
  expect_equal(ft$const_input$x_type, "time")
  expect_error(kin_fit(tt, y, model = "kubatova"), "qprime")
  #Stepwise data (fractions collected at the data abscissa) are fitted exactly by the stepwise form
  ys <- 8 * .kin_kd_frac(q, 4, "stepwise", qb = q[q > 0])
  fs <- kin_fit(q, ys, model = "kubatova", x_type = "q", const = list(kd_form = "stepwise"))
  expect_equal(fs$pars[["K_D"]], 4, tolerance = 1e-6)
  expect_equal(fs$const_input$fractions, q[q > 0])
  expect_equal(kin_predict(fs, q)$y, ys, tolerance = 1e-6)
  #The stepwise form is the default; the data abscissae become the fraction boundaries and are kept in the fit,
  #so a prediction on a fine grid uses the same boundaries
  fd <- kin_fit(q, ys, model = "kubatova", x_type = "q")
  expect_equal(fd$const_input$kd_form, "stepwise")
  expect_equal(fd$pars, fs$pars, tolerance = 1e-8)
  expect_equal(fd$const$qb, q[q > 0])
  qq <- seq(0, 20, 0.25)
  expect_equal(kin_predict(fd, qq)$y, 8 * .kin_kd_frac(qq, 4, "stepwise", qb = q[q > 0]), tolerance = 1e-6)
  #Time abscissa with explicit fraction boundaries (in abscissa units)
  ftt <- kin_fit(q / 0.02, ys, model = "kubatova", const = list(qprime = 0.02, fractions = q[q > 0] / 0.02))
  expect_equal(ftt$pars[["K_D"]], 4, tolerance = 1e-6)
})

test_that("the default stepwise K_D equals the published value; the continuous K_D is larger by about dq/2", {
  #Kubatova et al. (2002) Eq. (1) data with equal fractions dq = 2.4 (e.g. 2.5 mL of water at 100 degC per 1 g)
  KD <- 9.1; dq <- 2.4
  q <- c(0, dq * 1:12)
  y <- 500 * .kin_kd_frac(q, KD, "stepwise", qb = q[q > 0])
  fs <- kin_fit(q, y, model = "kubatova", x_type = "q", fixed = c(S0 = 500))
  expect_equal(fs$pars[["K_D"]], KD, tolerance = 1e-6)
  fc <- kin_fit(q, y, model = "kubatova", x_type = "q", fixed = c(S0 = 500), const = list(kd_form = "continuous"))
  expect_equal(fc$pars[["K_D"]], dq / log1p(dq / KD), tolerance = 1e-4)              #10.25
  expect_gt(fc$pars[["K_D"]] - KD, 0.45 * dq)
  #Derived conversions between the two forms at the mean fraction size
  expect_equal(fs$derived[["dq_mean"]], dq)
  expect_equal(fs$derived[["K_D_continuous"]], dq / log1p(dq / KD), tolerance = 1e-6)
  expect_equal(fc$derived[["K_D_stepwise"]], KD, tolerance = 1e-4)
  #Without data or fraction boundaries (e.g. a parameter table) the default falls back to the continuous form
  def <- .kin_def("kubatova")
  expect_warning(cc <- def$prep(list(x_type = "q")), "continuous form")
  expect_equal(cc$form, "continuous")
  expect_error(def$prep(list(x_type = "q", kd_form = "stepwise")), "fractions")
  expect_error(def$prep(list(x_type = "q", kd_form = "nope")), "kd_form")
})

test_that("beyond the last fraction boundary the stepwise K_D model continues fractions of the last size", {
  KD <- 9.1; dq <- 2.4
  q <- c(0, dq * 1:8)
  qext <- dq * 1:60                                   #the same sampling scheme, continued
  qq <- seq(0, 3 * max(q), length.out = 97)
  expect_equal(.kin_kd_frac(qq, KD, "stepwise", qb = q[q > 0]), .kin_kd_frac(qq, KD, "stepwise", qb = qext), tolerance = 1e-12)
  #Unequal fractions: the size of the last one is continued
  qb <- c(1, 2, 4, 7)
  qx <- c(7, 8.5, 10, 11.5, 13, 20)
  expect_equal(.kin_kd_frac(qx, 5, "stepwise", qb = qb), .kin_kd_frac(qx, 5, "stepwise", qb = c(qb, 7 + 3 * 1:5)), tolerance = 1e-12)
  #Continuous across the boundaries, monotone, and NA-safe
  f <- .kin_kd_frac(qq, KD, "stepwise", qb = q[q > 0])
  expect_true(all(diff(f) > 0))
  eps <- 1e-9
  expect_equal(.kin_kd_frac(dq * 11 + c(-eps, eps), KD, "stepwise", qb = q[q > 0]),
               rep(.kin_kd_frac(dq * 11, KD, "stepwise", qb = q[q > 0]), 2), tolerance = 1e-8)
  expect_equal(.kin_kd_frac(c(NA, 5), KD, "stepwise", qb = q[q > 0])[1], NA_real_)
  #kin_predict beyond the data equals the periodic-boundary value, above the former single-fraction value
  y <- 500 * .kin_kd_frac(q, KD, "stepwise", qb = q[q > 0])
  fs <- kin_fit(q, y, model = "kubatova", x_type = "q", fixed = c(S0 = 500))
  xp <- c(25, 30, 40, 60)
  pr <- kin_predict(fs, xp)$y
  expect_equal(pr, 500 * .kin_kd_frac(xp, KD, "stepwise", qb = qext), tolerance = 1e-6)
  single <- 500 * (1 - (KD / (KD + dq))^8 * KD / (KD + xp - max(q)))
  expect_true(all(pr > single))
})

test_that("with S0 fixed at the measured content the stepwise K_D reproduces Kim and Lim (2020)", {
  #Hesperidin from citrus peel, 120 degC, 1.5 mL/min water, 1.0 g, 5 MPa (swex$kim); Kim and Lim (2020),
  #Sep. Purif. Technol. 250, 117259, Table 1: K_D = 62.2 +/- 2.6. Mass-basis specific flow (water density).
  kw <- swex[["kim"]]
  c0 <- kw$input_pars[["c0"]]
  qp <- 1.5 * h2o_dens(temp = 120, pres = 50) / 1000 / 1.0
  kd <- kin_fit(kw$data$Time_min, kw$data$Yield_120C, model = "kubatova", const = list(qprime = qp), fixed = c(S0 = c0))
  expect_equal(kd$pars[["K_D"]], 62.2, tolerance = 2.6 / 62.2)
  expect_equal(kd$fit_pars, "K_D")
  #With S0 free S0 absorbs the slow fraction: much smaller K_D, flagged through the measured content c0
  expect_warning(kf <- kin_fit(kw$data$Time_min, kw$data$Yield_120C, model = "kubatova", const = list(qprime = qp, c0 = c0)),
                 "measured content")
  expect_lt(kf$pars[["K_D"]], 0.3 * kd$pars[["K_D"]])
  expect_equal(kf$derived[["S0_C0"]], kf$pars[["S0"]] / c0)
  expect_lt(kf$derived[["S0_C0"]], 0.9)
  expect_no_warning(kin_fit(kw$data$Time_min, kw$data$Yield_120C, model = "kubatova", const = list(qprime = qp, c0 = c0),
                            fixed = c(S0 = c0)))
})

test_that("kin_global_fit runs with a single global parameter (shared K_D, S0 fixed): regression for B1", {
  set.seed(7)
  q <- c(0, 0.5, 1, 2, 3, 5, 7, 10, 14, 20)
  qps <- c(A = 0.5, B = 1, C = 1.5)
  cl <- lapply(qps, function(qp) data.frame(x = q / qp, y = 24 * .kin_kd_frac(q, 40, "stepwise", qb = q[q > 0]) +
                                              c(0, stats::rnorm(9, 0, 0.05))))
  cst <- lapply(qps, function(qp) list(qprime = qp))
  gf <- kin_global_fit(cl, "kubatova", shared = "K_D", fixed = c(S0 = 24), const = cst)
  expect_length(gf$estimates, 1)
  expect_equal(gf$shared[["K_D"]], 40, tolerance = 0.02)
  expect_equal(unname(gf$pars$S0), rep(24, 3))
  expect_equal(gf$sharing_test[["df1"]], length(cl) - 1)
  expect_gt(gf$sharing_test[["p_value"]], 0.05)
  u <- kin_uncertainty(gf, warn = FALSE)
  expect_equal(nrow(u$table), 1)
})

test_that("sovova models recover their parameters and are consistent between abscissas", {
  set.seed(5)
  q <- c(0, 0.25, 0.5, 1, 1.5, 2, 3, 4, 6, 8, 11, 15, 20, 25)
  truth <- c(x_u = 6, G = 0.55, K = 0.9, k_i = 0.12)
  for (m in c("sovova_plug", "sovova_mix")) {
    y <- sov_gen(m, q, truth, list(x_type = "q")) + c(0, stats::rnorm(length(q) - 1, 0, 0.005))
    f <- kin_fit(q, y, model = m, x_type = "q")
    expect_equal(f$pars, truth, tolerance = 0.06, info = m)
    expect_gt(f$metrics[["r2"]], 0.999)
    #Same curve on a time abscissa (q' = flow/mass = 0.05 per min): K unchanged, k_i scaled by q'
    tt <- q / 0.05
    ft <- kin_fit(tt, y, model = m, const = list(qprime = 0.05), start = c(f$pars[1:3], k_i = f$pars[["k_i"]] * 0.05))
    expect_equal(ft$pars[["K"]], f$pars[["K"]], tolerance = 1e-3, info = m)
    expect_equal(ft$pars[["k_i"]], f$pars[["k_i"]] * 0.05, tolerance = 1e-3, info = m)
    expect_equal(ft$metrics[["sse"]], f$metrics[["sse"]], tolerance = 1e-3, info = m)
  }
  #Solubility-limited start (broken-line equilibrium): initial slope equals ys
  y <- sov_gen("sovova_plug", q, truth, list(x_type = "q", y_sat = 1.5))
  expect_equal(y[2] / q[2], 1.5, tolerance = 1e-10)
  #In plug flow a saturated start washes the broken cells out as a sharp front whatever K is, so G and K are
  #only jointly identifiable (through the tail amplitude): check the curve, x_u and k_i
  f <- kin_fit(q, y, model = "sovova_plug", x_type = "q", const = list(y_sat = 1.5))
  expect_gt(f$metrics[["r2"]], 1 - 1e-8)
  expect_equal(f$pars[c("x_u", "k_i")], truth[c("x_u", "k_i")], tolerance = 1e-3)
  expect_equal(f$derived[["y0"]], 1.5)
  expect_equal(f$derived[["x_t"]], 1.5 / f$pars[["K"]])
})

test_that("ideal mixing with G = 1 and gamma = 0 equals the continuous K_D model with K_D = 1/K", {
  q <- seq(0, 30, 2)
  expect_equal(sov_gen("sovova_mix", q, c(x_u = 5, G = 1, K = 0.2, k_i = 0.1), list(x_type = "q")),
               sov_gen("kubatova", q, c(K_D = 5, S0 = 5), list(x_type = "q", kd_form = "continuous")), tolerance = 1e-12)
})

test_that("partition models work in the global fit, uncertainty, prediction and P/T workflows", {
  set.seed(2)
  q <- c(0, 0.5, 1, 2, 3, 5, 7, 10, 14, 20)
  cl <- lapply(c(A = 4, B = 6, C = 9), function(s0) data.frame(x = q, y = s0 * .kin_kd_frac(q, 3) + c(0, stats::rnorm(9, 0, 0.01))))
  gf <- kin_global_fit(cl, model = "kubatova", shared = "K_D", x_type = "q", const = list(kd_form = "continuous"))
  expect_equal(gf$shared[["K_D"]], 3, tolerance = 0.02)
  expect_equal(unname(gf$pars$S0), c(4, 6, 9), tolerance = 0.02)
  expect_true(all(vapply(gf$const_input, function(cc) identical(cc$x_type, "q"), TRUE)))
  f <- kin_fit(q, cl$B$y, model = "sovova_mix", x_type = "q")
  u <- kin_uncertainty(f, warn = FALSE)
  expect_equal(u$table$parameter, c("x_u", "G", "K", "k_i"))
  expect_equal(nrow(kin_predict(f, c(1, 2))), 2)
  #P/T model from parameter tables: const carries the abscissa type
  runs <- expand.grid(pres = c(150, 250, 350), temp = c(40, 60))
  pars <- data.frame(K_D = 2 + 0.01 * runs$pres, S0 = 5 + 0.01 * runs$temp)
  pt <- suppressWarnings(kin_pt_model(pars = cbind(runs, pars), model = "kubatova", new_pres = 300, new_temp = 50,
                                      x = q, const = list(x_type = "q")))
  expect_equal(pt$curves$y, 5.5 * .kin_kd_frac(q, 5), tolerance = 1e-8)        #no fraction boundaries: continuous
  expect_warning(kin_pt_model(pars = cbind(runs, pars), model = "kubatova", new_pres = 300, new_temp = 50, x = q,
                              const = list(x_type = "q")), "continuous form")
  ps <- suppressWarnings(kin_pt_model(pars = cbind(runs, pars), model = "kubatova", new_pres = 300, new_temp = 50,
                                      x = q, const = list(x_type = "q", fractions = q)))
  expect_equal(ps$curves$y, 5.5 * .kin_kd_frac(q, 5, "stepwise", qb = q[q > 0]), tolerance = 1e-8)
  expect_error(kin_pt_model(pars = cbind(runs, pars), model = "kubatova", new_pres = 300, new_temp = 50, x = q), "qprime")
})

test_that("kin_models lists the partition models and kin_compare can rank them", {
  km <- kin_models()
  expect_true(all(c("sovova_plug", "sovova_mix", "kubatova") %in% km$model))
  expect_equal(km$x[km$model == "kubatova"], "time or q")
  oec <- sfex[["dimic"]][["data"]]
  q <- oec$solvent_kg / 0.130
  #Cherry seed oil is solubility limited (Type A of Sovova 2005): the partition model gets the solubility from the
  #initial straight section (e = q*y_s, about 1.12 %/(kg/kg)). The continuous K_D form is the Zekovic exponential.
  ys <- unname(stats::coef(stats::lm(yield_percent ~ 0 + q, data = data.frame(q = q, oec)[2:4, ])))
  expect_equal(ys, 1.12, tolerance = 0.02)
  cmp <- kin_compare(q, oec$yield_percent, models = c("zekovic", "kubatova", "sovova_plug"), x_type = "q", nstart = 20,
                     const = list(y_sat = ys, kd_form = "continuous"))
  expect_setequal(cmp$table$model, c("zekovic", "kubatova", "sovova_plug"))
  expect_equal(cmp$table$sse[cmp$table$model == "kubatova"], cmp$table$sse[cmp$table$model == "zekovic"], tolerance = 1e-6)
  sv <- cmp$fits$sovova_plug
  expect_equal(sv$derived[["y0"]], ys)
  expect_equal(sv$pars[["x_u"]], 6.04, tolerance = 0.02)
  expect_error(kin_fit(q, oec$yield_percent, model = "sovova_plug", x_type = "q", const = list(gamma = -1)), "gamma")
})
