#Tests for the two-flow-rate regime diagnostic kin_regime() (R/kin_regime.R)

rg_t <- c(0, 5, 10, 20, 30, 45, 60, 90, 120)
rg_noise <- function(n, sd) c(0, stats::rnorm(n - 1, 0, sd))

test_that("curves controlled by partition (K_D) superimpose on S/F: verdict 'partition'", {
  #Published scenario: K_D elution with K_D independent of flow (Jamaludin et al. 2021, Foods 10, 2260, Table 2:
  #K_D ~ 9 for scopoletin at 100 degC at 1-3 mL/min, 2 g). Synthetic curves from the continuous K_D model at 1 and
  #3 mL/min.
  set.seed(3)
  KD <- 9; m <- 2; rho <- 0.958
  mk <- function(Q) data.frame(x = rg_t, y = 2.5 * (1 - exp(-rho * Q * rg_t / m / KD)) + rg_noise(length(rg_t), 0.01))
  rg <- kin_regime(list(`1 mL/min` = mk(1), `3 mL/min` = mk(3)), flow = c(1, 3) * rho, mass = m)
  expect_s3_class(rg, "kin_regime")
  expect_equal(rg$verdict, "partition")
  expect_equal(rg$scaleup, "S/F")
  expect_gt(rg$stats$p_value[rg$stats$abscissa == "S/F"], 0.05)
  expect_lt(rg$stats$p_value[rg$stats$abscissa == "time"], 0.05)
  expect_gt(rg$sse_ratio, 10)
  expect_lt(rg$stats$overlap_rms[1], rg$stats$overlap_rms[2])
  expect_equal(rg$stats$superimposes, c(TRUE, FALSE))
  expect_lt(abs(rg$initial_exponent), 0.25)          #no linear first period: chord slopes over a common S/F window
  #The K_D fitted on the S/F abscissa recovers the generating value (q = rho V / m); pooled curves with different
  #sampling are fitted with the continuous form
  d <- rg$data
  f <- kin_fit(d$sf, d$y, model = "kubatova", x_type = "q", const = list(kd_form = "continuous"))
  expect_equal(f$pars[["K_D"]], KD, tolerance = 0.05)
})

test_that("curves controlled by kinetics superimpose on time: verdict 'kinetic'", {
  set.seed(4)
  ft <- function(t) 8 * (1 - 0.6 * exp(-0.08 * t) - 0.4 * exp(-0.01 * t))
  cl <- list(lo = data.frame(x = rg_t, y = ft(rg_t) + rg_noise(9, 0.02)),
             hi = data.frame(x = rg_t, y = ft(rg_t) + rg_noise(9, 0.02)))
  rg <- kin_regime(cl, flow = c(2, 6), mass = 10)
  expect_equal(rg$model, "pkm")
  expect_equal(rg$verdict, "kinetic")
  expect_equal(rg$scaleup, "time")
  expect_lt(rg$sse_ratio, 0.1)
  expect_false(rg$stats$superimposes[1])
  expect_lt(rg$stats$overlap_rms[2], rg$stats$overlap_rms[1])
  expect_gt(rg$initial_exponent, 0.7)
  #Separate fits are the same on both abscissas (scale-invariant model)
  expect_equal(rg$stats$sse_separate[1], rg$stats$sse_separate[2], tolerance = 1e-4)
})

test_that("a saturated first period followed by intact-cell diffusion gives a mixed verdict leaning to S/F", {
  set.seed(5)
  fs <- function(t, qp) .kin_sov_plug(t, 10, 0.5, 2, 0.02, qp, 0, 0.8)
  cl <- list(lo = data.frame(x = rg_t, y = fs(rg_t, 0.2) + rg_noise(9, 0.03)),
             hi = data.frame(x = rg_t, y = fs(rg_t, 0.6) + rg_noise(9, 0.03)))
  rg <- kin_regime(cl, flow = c(2, 6), mass = 10)
  expect_equal(rg$verdict, "mixed")
  expect_equal(rg$leaning, "S/F")
  expect_true(is.na(rg$scaleup))
  #Equal initial slopes de/dq (saturated initial extract, Sovova 2012): slope = solubility
  expect_equal(rg$initial_exponent, 0, tolerance = 0.05)
  expect_equal(rg$initial$slope_sf, c(0.8, 0.8), tolerance = 0.02)
})

test_that("initial slopes decreasing with flow give the extrapolated solubility (ideal mixer, Sovova et al. 2016 Eq. 11)", {
  #e = ys q/(1 + tc/tr) with tr = gamma/q'; ys = 0.8, tc/gamma = 2
  ys <- 0.8; qps <- c(0.1, 0.3)
  cl <- lapply(qps, function(qp) { q <- rg_t * qp; data.frame(x = rg_t, y = pmin(ys * q / (1 + 2 * qp), 6) ) })
  names(cl) <- c("a", "b")
  rg <- suppressWarnings(kin_regime(cl, flow = qps * 10, mass = 10, model = "zekovic", initial_frac = 0.3))
  expect_equal(rg$ys_extrapolated, ys, tolerance = 1e-6)
  expect_gt(rg$initial_exponent, 0.05)
  expect_true(any(grepl("ys_extrapolated assumes an ideal mixer", rg$messages)))
  #Mass-transfer time scaling as Q^-delta (k_f ~ U^delta, Sovova et al. 2016 Eqs. 21-22): t_c/t_r = c * q'^(1 - delta)
  #when q' is varied through the flow. The default (constant t_c) extrapolation is then biased; kf_exponent is exact.
  dl <- 0.8
  cl2 <- lapply(qps, function(qp) { q <- rg_t * qp; data.frame(x = rg_t, y = pmin(ys * q / (1 + 2 * qp^(1 - dl) * 0.1^dl), 6)) })
  names(cl2) <- c("a", "b")
  r0 <- suppressWarnings(kin_regime(cl2, flow = qps * 10, mass = 10, model = "zekovic", initial_frac = 0.3))
  r8 <- suppressWarnings(kin_regime(cl2, flow = qps * 10, mass = 10, model = "zekovic", initial_frac = 0.3, kf_exponent = dl))
  expect_lt(r0$ys_extrapolated, 0.95 * ys)
  expect_equal(r8$ys_extrapolated, ys, tolerance = 1e-6)
  expect_error(kin_regime(cl2, flow = qps * 10, mass = 10, kf_exponent = 2), "kf_exponent")
})

test_that("bundled multi-flow SWE data (swex$vasquez) run and the abscissa options agree", {
  d <- swex[["vasquez"]][["data"]]
  cl <- lapply(c("Yield_3mL", "Yield_5mL", "Yield_7mL"), function(cc) {
    ok <- !is.na(d[[cc]]); data.frame(x = d$Time_min[ok], y = d[[cc]][ok]) })
  names(cl) <- c("3 mL/min", "5 mL/min", "7 mL/min")
  rg <- kin_regime(cl, flow = c(3, 5, 7), mass = 1, nstart = 10)
  expect_equal(rg$model, "zekovic")                       #fewer than 7 points per curve
  expect_true(rg$verdict %in% c("partition", "kinetic", "mixed", "inconclusive"))
  expect_equal(nrow(rg$stats), 2)
  expect_equal(nrow(rg$initial), 3)
  expect_equal(nrow(rg$data), sum(vapply(cl, nrow, 1L)))
  expect_setequal(unique(rg$fit_curves$panel), c("S/F", "time"))
  expect_s3_class(rg$plot, "ggplot")
  expect_gt(rg$sse_ratio, 1)                              #S/F superimposes better than time
  #Same test from S/F abscissas
  clq <- lapply(seq_along(cl), function(i) data.frame(x = cl[[i]]$x * c(3, 5, 7)[i], y = cl[[i]]$y))
  names(clq) <- names(cl)
  rq <- kin_regime(clq, flow = c(3, 5, 7), mass = 1, x_type = "q", nstart = 10)
  expect_equal(rq$stats$sse_common, rg$stats$sse_common, tolerance = 1e-6)
  expect_equal(rq$verdict, rg$verdict)
  #Curves may carry their own flow and mass
  cl2 <- lapply(seq_along(cl), function(i) list(x = cl[[i]]$x, y = cl[[i]]$y, flow = c(3, 5, 7)[i], mass = 1))
  names(cl2) <- names(cl)
  expect_equal(kin_regime(cl2, nstart = 10)$sse_ratio, rg$sse_ratio, tolerance = 1e-8)
  expect_output(print(rg), "Verdict")
  #Points at the origin are excluded from n (each curve starts at (0, 0)): df2 = n - c k without the origins
  nfit <- sum(rg$data$time > 0)
  expect_equal(rg$stats$df2[1], nfit - 3 * 2)
  expect_equal(rg$verdict, "mixed")                       #Barrera Vazquez et al. (2015): curves do not overlap (Fig. 5b)
  expect_equal(rg$leaning, "S/F")
})

test_that("a published partition-controlled multi-flow case (Jamaludin et al. 2021, regenerated) gives 'partition'", {
  #Scopoletin from 2 g of noni fruit, 140 degC, 5 MPa, 1/2/3 mL/min: curves REGENERATED from the published two-site
  #fit parameters (Table S1), not measured points; the measured curves overlap against the water volume (Fig. 3b).
  f <- system.file("extdata", "examples", "kin_regime_jamaludin2021_scopoletin.csv", package = "supeRcrit")
  if (!nzchar(f) || !file.exists(f))
    f <- testthat::test_path("..", "..", "inst", "extdata", "examples", "kin_regime_jamaludin2021_scopoletin.csv")
  skip_if_not(file.exists(f), "Jamaludin example file not found")
  expect_true(any(grepl("REGENERATED FROM PUBLISHED FIT PARAMETERS", readLines(f, n = 3))))
  jd <- utils::read.csv(f, comment.char = "#")
  expect_equal(jd$Time_min, seq(0, 20, 2.5))
  #20-min recoveries vs S0 = 533.4 ug/g (published measured yields 78.0 / 92.4 / 99.4 %, Sec. 3.2)
  expect_equal(unname(unlist(jd[nrow(jd), -1])) / 533.4, c(0.762, 0.927, 0.984), tolerance = 0.002)
  cj <- lapply(c("Yield_1mL", "Yield_2mL", "Yield_3mL"), function(cc) data.frame(x = jd$Time_min, y = jd[[cc]]))
  names(cj) <- c("1 mL/min", "2 mL/min", "3 mL/min")
  rj <- kin_regime(cj, flow = c(1, 2, 3) * h2o_dens(temp = 140, pres = 50) / 1000, mass = 2)
  expect_equal(rj$verdict, "partition")
  expect_equal(rj$scaleup, "S/F")
  expect_gt(rj$sse_ratio, 100)
  expect_lt(rj$stats$overlap_rms[1], rj$stats$overlap_rms[2])
})

test_that("a dead volume shifts the time axis by V_d/Q and the S/F axis by V_d/m", {
  set.seed(3)
  KD <- 9; m <- 2
  mk <- function(Q, vd) { t <- rg_t + vd / Q
    data.frame(x = c(0, t[-1]), y = c(0, 2.5 * (1 - exp(-Q * rg_t[-1] / m / KD))) + rg_noise(length(rg_t), 0.005)) }
  cl <- list(lo = mk(1, 3), hi = mk(3, 3))
  rd <- kin_regime(cl, flow = c(1, 3), mass = m, model = "zekovic", dead_volume = 3)
  expect_equal(rd$verdict, "partition")
  d <- rd$data[rd$data$curve == "lo", ]
  expect_equal(d$time[-1], rg_t[-1], tolerance = 1e-12)
  expect_equal(d$sf[-1], rg_t[-1] / m, tolerance = 1e-12)
  expect_error(kin_regime(cl, flow = c(1, 3), mass = m, dead_volume = -1), "dead_volume")
})

test_that("similar flows are inconclusive and inputs are validated", {
  cl <- list(a = data.frame(x = rg_t, y = 5 * (1 - exp(-0.03 * rg_t))), b = data.frame(x = rg_t, y = 5 * (1 - exp(-0.031 * rg_t))))
  rg <- suppressWarnings(kin_regime(cl, flow = c(5, 5.5), mass = 10, model = "zekovic"))
  expect_equal(rg$verdict, "inconclusive")
  expect_true(any(grepl("differ by a factor", rg$messages)))
  expect_error(kin_regime(cl["a"], flow = 5, mass = 10), "at least two")
  expect_error(kin_regime(cl, flow = c(5, NA), mass = 10), "flow")
  expect_error(kin_regime(cl, flow = c(5, 6)), "mass")
  expect_error(kin_regime(cl, flow = c(5, 6, 7), mass = 10), "one value per curve")
})
