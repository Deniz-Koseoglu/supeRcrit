# Regression tests for the 2026-12 Phase 0 correctness fixes (DoE, desirability, kinetics, COM, run_app).

quiet <- function(expr) { sink(nullfile()); on.exit(sink()); force(expr) }

# ---- DoE: Taguchi arrays exist for every UI-reachable combination and are orthogonal ----------------
test_that("doe_tm builds a balanced orthogonal array for every levels x factors combination", {
  for (lv in 2:4) for (nf in 3:5) {
    res <- quiet(doe_tm(levels = lv, factors = nf, fnames = paste0("F", seq_len(nf)),
                        flims = rep(list(c(0, 10)), nf), randomize = FALSE))
    df <- res$doe[[1]]
    expect_equal(sum(LETTERS[1:nf] %in% names(df)), nf, info = paste(lv, nf))
    cols <- df[, LETTERS[1:nf], drop = FALSE]
    # every column uses all levels equally often
    for (cl in cols) expect_equal(length(unique(table(cl))), 1, info = paste(lv, nf))
    # every pair of columns contains every level combination equally often (strength 2)
    for (i in 1:(nf - 1)) for (j in (i + 1):nf) {
      tb <- table(cols[[i]], cols[[j]])
      expect_equal(length(tb), lv^2, info = paste(lv, nf, i, j))
      expect_equal(length(unique(as.vector(tb))), 1, info = paste(lv, nf, i, j))
    }
  }
})

# ---- DoE: complete defining relation for 2^(5-2) designs ---------------------------------------------
test_that("doe_frfd lists the generalized interaction word and rejects aliased main effects", {
  res <- quiet(doe_frfd(factors = 5, p = 2, fnames = paste0("F", 1:5), flims = rep(list(c(0, 1)), 5),
                        randomize = FALSE))
  conf <- res$doe[["CONFOUNDING PATTERN"]]
  expect_true("I=BCDE" %in% names(conf))                       # D = AB, E = AC -> ABD * ACE = BCDE
  expect_equal(conf[conf$Effect == "BC", "I=BCDE"], "DE")       # BC aliased with DE
  expect_match(names(res$doe)[1], "Res_III")
  # duplicate generators alias D with E (resolution II) -> refused
  expect_error(quiet(doe_frfd(factors = 5, p = 2, aliasing = c("AB", "AB"), fnames = paste0("F", 1:5),
                              flims = rep(list(c(0, 1)), 5))), "resolution 2")
})

# ---- DoE: canonical analysis agrees with the rsm package and honours canon_thres ---------------------
test_that("canonical analysis matches rsm and the threshold is applied", {
  skip_if_not_installed("rsm")
  d <- doex[["ccd3"]][["data"]]
  run <- function(th) quiet(doe_analyze(doe = d, uc_facs = c("P_bar", "T_degC", "EtOH_gmin"), resp_var = "ExtYield",
                                        time_var = "Actual_Order", mod_order = 2, trim_method = "none",
                                        canon_thres = th, verbose = FALSE))
  r_auto <- run("auto")
  ca <- r_auto$results$final$Model_Metrics$Canonical_Analysis
  fit <- rsm::rsm(ExtYield ~ SO(A, B, C), data = d)
  ref <- rsm::canonical(fit, threshold = 0.1 * max(abs(rsm::canonical(fit, threshold = 0)$eigen$values)))
  expect_equal(unname(ca$xs), unname(ref$xs), tolerance = 1e-6)
  expect_equal(sort(ca$eigen$values), sort(ref$eigen$values), tolerance = 1e-6)
  # coefficients identical to a direct least-squares fit (term order differs between the two)
  expect_equal(sort(unname(coef(r_auto$models$final))), sort(unname(coef(fit))), tolerance = 1e-8)

  # a larger threshold drops the small eigenvalues -> different (minimum-norm) stationary point, as in rsm
  r_half <- run(0.5)
  ca5 <- r_half$results$final$Model_Metrics$Canonical_Analysis
  ref5 <- rsm::canonical(fit, threshold = 0.5 * max(abs(ref$eigen$values)))
  expect_equal(unname(ca5$xs), unname(ref5$xs), tolerance = 1e-6)
  expect_false(isTRUE(all.equal(unname(ca5$xs), unname(ca$xs))))
  expect_error(run(1.5), "canon_thres")
})

# ---- DoE: unreplicated designs are still trimmed ------------------------------------------------------
test_that("p-value trimming works without replicated runs (no pure error)", {
  d <- doex[["ccd3"]][["data"]]
  cen <- which(rowSums(abs(d[, c("A", "B", "C")])) == 0)
  d1 <- d[-cen[-1], ]                                   # keep a single centre point -> no replicates
  r <- quiet(doe_analyze(doe = d1, uc_facs = c("P_bar", "T_degC", "EtOH_gmin"), resp_var = "ExtYield",
                         time_var = "Actual_Order", mod_order = 2, trim_method = "p_cutoff", p_cutoff = 0.01,
                         verbose = FALSE))
  expect_lt(length(coef(r$models$final)), length(coef(r$models$initial)))
})

# ---- Two-site kinetics: sites labelled fast/slow and parameters recovered from synthetic data -------
test_that("ktsmod recovers known two-site parameters with k1 > k2", {
  k1 <- 0.15; k2 <- 0.008; f <- 0.65; c0 <- 50
  t <- c(0, 5, 10, 15, 20, 30, 45, 60, 90, 120, 150, 180, 240, 300)
  y <- c0 * (1 - f * exp(-k1 * t) - (1 - f) * exp(-k2 * t))
  oec <- data.frame(Time_min = t, Yield = y)
  res <- quiet(ktsmod(oec = oec, oec_vars = c(x = "Time_min", y = "Yield"),
                      pars = c(pres = 15, temp = 100, flow = 2, c0 = c0, m_in = 2),
                      opt_est = c(k1 = 0.01, k2 = 0.2, f = 0.3),        # deliberately swapped start
                      units = c(flow = "mL/min", resp = "permille"), plot_units = c(x = "time", y = "abs"),
                      cumulative = TRUE, mass_flow = FALSE, flowpar = rep(NA, 2), ro_h2o = NA, tmax = NA, qmax = NA,
                      draw = FALSE, optmet = "nlopt"))
  mp <- res$tws$mod_pars
  expect_gt(mp[["k1"]], mp[["k2"]])
  expect_equal(mp[["k1"]], k1, tolerance = 0.05)
  expect_equal(mp[["k2"]], k2, tolerance = 0.05)
  expect_equal(mp[["f"]], f, tolerance = 0.05)
})

# ---- COM: Turton formula uses the fixed capital investment ------------------------------------------
test_that("calcom Turton mode = 1.23(CRM+CUT) + 2.73 COL + 0.304 capex/12 per month", {
  args <- list(input = c(time = 120, yield = 6),
    gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 120, csol_flow = 300, dilfac = 2, pr_sale = 90),
    crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, pr_csol = 2, recp = 60, rect = 10, sept = 55),
    cut = c(pw_main = 25, pr_kwh = 0.13),
    col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
    fci = c(capex = 150000, maint = 250, other = 1210, depr = 0.1), draw = FALSE)
  a <- quiet(do.call(calcom, c(args, use_coefs = TRUE)))
  so <- a$simple_output
  col <- 940 * 1 * 3
  expect_equal(so$COM, 1.23 * (so$CRM + so$CUT) + 2.73 * col + 0.304 * 150000 / 12, tolerance = 1e-8)
  # maintenance / other / depreciation are absorbed in the 0.304 coefficient: changing them has no effect
  args$fci <- c(capex = 150000, maint = 9999, other = 0, depr = 0.5)
  b <- quiet(do.call(calcom, c(args, use_coefs = TRUE)))
  expect_equal(b$simple_output$COM, so$COM)
})

# ---- run_app: start module validated -----------------------------------------------------------------
test_that("run_app rejects unknown modules before launching", {
  skip_if_not_installed("shiny")
  expect_error(run_app("not_a_module"), "not available")
})
