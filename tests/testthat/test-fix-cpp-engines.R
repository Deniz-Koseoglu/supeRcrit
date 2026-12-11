# Regression tests for the compiled-engine fixes (src/csp_core.cpp, src/gceos_core.cpp).

# csp_psat_cpp: a returned saturation point must be an equal-fugacity point. Below the vapor-grid
# floor there is no sign change of lnphi(L) - lnphi(V) in the bracket and the result is NA, never
# the loop-maximum (spinodal) pressure.
test_that("csp_psat_cpp returns NA or a true equal-fugacity point, never the spinodal pressure", {
  d <- supeRcrit:::csp_dataset()
  ch4 <- d$profiles[["METHANE"]]
  skip_if(is.null(ch4), "METHANE profile not bundled")
  par <- c(49.70, 11.63, 0.526, 305.0)
  hbt <- as.integer(ch4$hbt)
  sat <- function(t) supeRcrit:::csp_psat_cpp(ch4$sig, ch4$area, hbt, par[1], par[2],
                                              supeRcrit:::csp_disp_of(par, t), t)
  gap <- function(t, r) {
    pL <- supeRcrit:::csp_point(ch4, t, r[2], par)
    pV <- supeRcrit:::csp_point(ch4, t, r[3], par)
    abs(pL$lnphi[1] - pV$lnphi[1])
  }
  # a normal subcritical point still solves
  r130 <- sat(130)
  expect_false(anyNA(r130))
  expect_lt(gap(130, r130), 1e-4)
  # far below the triple point the model Psat is under the vapor-grid floor
  for (t in c(40, 45, 50, 60)) {
    r <- sat(t)
    expect_length(r, 3L)
    if (!anyNA(r)) {
      # near the grid floor the volume-root tolerance (1e-7 bar) is ~1e-4 of Psat; a spinodal
      # pressure would miss by several units
      expect_lt(gap(t, r), 1e-2)
      expect_lt(r[1], r130[1])                       # Psat rises with T
    } else {
      expect_true(all(is.na(r)))
    }
  }
})

# Fusion route above the melting point: the solute is a liquid, so the pure-liquid fugacity is the
# reference and the result cannot depend on dHfus or dCp.
test_that("csp_solubility_raw drops the fusion term at T >= Tm", {
  d <- supeRcrit:::csp_dataset()
  sol <- d$profiles[["NAPHTHALENE"]]; par <- d$par21[["NAPHTHALENE"]]
  skip_if(is.null(sol) || is.null(par), "NAPHTHALENE not bundled")
  f <- function(Tm, dHfus, dCp = NA_real_)
    supeRcrit:::csp_solubility_raw(d$co2, sol, d$co2_par21, par, T = 333.15, P = 200,
                                   Tm = Tm, dHfus = dHfus, vs_solid = 110, dCp = dCp)
  y1 <- f(320, 19000); y2 <- f(320, 38000); y3 <- f(320, 19000, dCp = 50)
  expect_true(is.finite(y1) && y1 > 0)
  expect_equal(y2, y1, tolerance = 1e-10)
  expect_equal(y3, y1, tolerance = 1e-10)
  # below Tm the fusion term still acts: a larger dHfus lowers the solubility
  expect_lt(f(353.4, 38000), f(353.4, 19000))
  # and a solid is less soluble than the same compound treated as molten
  expect_lt(f(353.4, 19000), y1)
})

# Warm-started volume roots: the value at (T, P) is the same whether or not a denser grid point
# precedes it. At 250 K CO2 is subcritical, so after a 100 bar (liquid) point the seeded window
# holds a metastable liquid root while the cold scan picks the vapor root.
test_that("csp_solubility does not depend on the preceding grid point", {
  skip_on_cran()
  for (p in c(12, 8, 5)) {
    seq2  <- csp_solubility("NAPHTHALENE", T = 250, P = c(100, p))
    alone <- csp_solubility("NAPHTHALENE", T = 250, P = p)
    expect_equal(seq2[2], alone, tolerance = 1e-6)
  }
  # supercritical sweep: ascending and descending orders agree point by point
  P <- c(100, 150, 200, 300)
  up <- csp_solubility("NAPHTHALENE", T = 308.15, P = P)
  dn <- csp_solubility("NAPHTHALENE", T = 308.15, P = rev(P))
  expect_equal(rev(dn), up, tolerance = 1e-6)
})

# gceos_flash3: a two-phase answer (including one returned after a rejected three-phase attempt)
# is the converged two-phase flash, so the phases are normalised and close the material balance.
test_that("gceos_flash3_solve two-phase results satisfy the material balance", {
  skip_on_cran()
  core_ok <- tryCatch({
    supeRcrit:::gceos_ar_rt(300, 1e7, 1, 3.3, 1.261, matrix(1, 1, 1), matrix(5e5, 1, 1),
                            matrix(0, 1, 1), matrix(0, 1, 1), 82.06); TRUE
  }, error = function(e) FALSE)
  skip_if_not(core_ok, "compiled GC-EOS core not available")
  wc <- list(water  = list(groups = c(H2O = 1), dc = 2.0, Tc = 647.1),
             hexane = list(groups = c(CH3 = 2, CH2 = 4), dc = 4.4, Tc = 507.6),
             CO2    = list(groups = c(CO2 = 1), dc = 3.1289, Tc = 304.2))
  feeds <- list(c(0.4, 0.3, 0.3), c(0.02, 0.38, 0.6), c(0.6, 0.02, 0.38), c(0.05, 0.05, 0.9),
                c(0.9, 0.05, 0.05), c(0.01, 0.6, 0.39), c(0.3, 0.01, 0.69), c(0.2, 0.7, 0.1),
                c(0.005, 0.3, 0.695), c(0.3, 0.005, 0.695))
  for (Pbar in c(20, 50, 80, 120)) for (z in feeds) {
    fl <- tryCatch(gceos_flash3_solve(313, Pbar * 1e5 / 101325, z, wc, "gcaeos"),
                   error = function(e) NULL)
    if (is.null(fl) || !isTRUE(fl$nphase == 2L)) next
    x <- unname(fl$x); y <- unname(fl$y)
    expect_equal(sum(x), 1, tolerance = 1e-3)
    expect_equal(sum(y), 1, tolerance = 1e-3)
    expect_lt(max(abs(fl$beta * y + (1 - fl$beta) * x - z)), 1e-3)
  }
})
