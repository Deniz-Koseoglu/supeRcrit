# Global sensitivity analysis: Sobol / Morris engines and com_gsa() (R/com_gsa.R)

gsa_com_args <- function() list(
  input = c(time = 120, yield = 6),
  gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 120, csol_flow = 300,
          dilfac = 2, pr_sale = 90),
  crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, pr_csol = 2, recp = 60, rect = 10, sept = 55),
  cut = c(pw_main = 25, pr_kwh = 0.13),
  col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
  fci = c(capex = 150000, maint = 250, other = 1210, depr = 0.1),
  auxpr = c(oil = 1.52), auxfr = c(oil = 1), draw = FALSE)

# Ishigami & Homma (1990) test function, x_i ~ U(-pi, pi), a = 7, b = 0.1
ishigami <- function(X, a = 7, b = 0.1) data.frame(y = sin(X$x1) + a * sin(X$x2)^2 + b * X$x3^4 * sin(X$x1))
ishigami_exact <- function(a = 7, b = 0.1) {
  V1 <- 0.5 * (1 + b * pi^4 / 5)^2; V2 <- a^2 / 8; V13 <- b^2 * pi^8 * (1 / 18 - 1 / 50)
  V <- V1 + V2 + V13
  list(S1 = c(V1, V2, 0) / V, ST = c(V1 + V13, V2, V13) / V)
}
unif_pi <- function() stats::setNames(rep(list(.gsa_qfun(list(dist = "uniform", min = -pi, max = pi))), 3), c("x1", "x2", "x3"))

test_that("Sobol indices of the Ishigami function match the analytic values within their CIs", {
  ex <- ishigami_exact()
  expect_equal(ex$S1, c(0.3139, 0.4424, 0), tolerance = 1e-3)            # textbook values
  expect_equal(ex$ST, c(0.5576, 0.4424, 0.2437), tolerance = 1e-3)
  set.seed(42)
  s <- .gsa_sobol(ishigami, unif_pi(), n = 20000, boot = 300)
  ind <- s$indices
  expect_equal(s$n_eval, 20000 * (3 + 2))
  expect_true(all(ind$S1_low <= ex$S1 & ex$S1 <= ind$S1_high))
  expect_true(all(ind$ST_low <= ex$ST & ex$ST <= ind$ST_high))
  expect_lt(max(abs(ind$S1 - ex$S1)), 0.03)
  expect_lt(max(abs(ind$ST - ex$ST)), 0.03)
  # x3 acts only through its interaction with x1: S1 ~ 0, ST clearly > 0
  expect_lt(abs(ind$S1[3]), 0.02); expect_gt(ind$ST_low[3], 0.2)
})

test_that("Morris screening ranks inputs and flags interactions", {
  # linear model: |EE| equals the coefficient x range, sigma = 0, mu keeps the sign
  lin <- function(X) data.frame(y = 3 * X$a - 1 * X$b + 0 * X$c)
  qf <- stats::setNames(rep(list(.gsa_qfun(list(dist = "uniform", min = 0, max = 2))), 3), c("a", "b", "c"))
  set.seed(1)
  m <- .gsa_morris(lin, qf, r = 10, levels = 4)
  ind <- m$indices
  expect_equal(m$n_eval, 10 * 4)
  expect_equal(ind$mu_star, c(6, 2, 0), tolerance = 1e-10)               # per full range (2 units)
  expect_equal(ind$mu, c(6, -2, 0), tolerance = 1e-10)
  expect_equal(ind$sigma, c(0, 0, 0), tolerance = 1e-8)
  # Ishigami: every input matters; x3 has a zero mean effect (odd in x3^4 sin x1) but a large spread
  set.seed(2)
  mi <- .gsa_morris(ishigami, unif_pi(), r = 60, levels = 4)$indices
  expect_true(all(mi$mu_star > 1))
  expect_lt(abs(mi$mu[3]), 0.5 * mi$mu_star[3])
  expect_gt(mi$sigma[3], mi$mu_star[3])
})

test_that("normal and triangular inputs use their quantile functions (truncated normal as Monte Carlo)", {
  q <- .gsa_qfun(list(dist = "triangular", min = 1, mode = 2, max = 4))
  expect_equal(q(c(0, 1)), c(1, 4)); expect_equal(q(1 / 3), 2)            # F(mode) = (2-1)/(4-1)
  qn <- .gsa_qfun(list(dist = "normal", mean = 1, sd = 1, relative = TRUE), base = 10)
  expect_false(attr(qn, "bounded"))
  expect_equal(qn(0), 0)                                                   # truncated at zero
  expect_equal(qn(0.5), 10 * stats::qnorm(stats::pnorm(0, 1, 1) + 0.5 * (1 - stats::pnorm(0, 1, 1)), 1, 1))
  expect_error(.gsa_qfun(list(dist = "beta")), "Unknown distribution")
})

test_that("com_gsa (Sobol) on the example COM: structure, exact zeros, near-additive profit", {
  g <- com_gsa(gsa_com_args(), vars = c("gen.pr_sale", "yield", "crm.pr_mat", "cut.pr_kwh", "fin.rate"),
               n = 256, boot = 200, seed = 11)
  expect_equal(g$engine, "fast")
  expect_equal(g$n_eval, 256 * (5 + 2))
  expect_setequal(unique(g$indices$output), c("SC_per_kg", "monthly_profit", "NPV"))
  expect_true(inherits(g$plot, "ggplot"))
  ix <- function(o, v) g$indices[g$indices$output == o & g$indices$variable == v, ]
  # the sale price and the discount rate do not enter the specific cost: exactly zero
  expect_equal(c(ix("SC_per_kg", "gen.pr_sale")$S1, ix("SC_per_kg", "gen.pr_sale")$ST), c(0, 0))
  expect_equal(ix("SC_per_kg", "fin.rate")$ST, 0)
  expect_equal(ix("monthly_profit", "fin.rate")$ST, 0)
  # specific cost is driven by the yield; price and yield dominate profit and NPV
  expect_gt(ix("SC_per_kg", "yield")$ST, 0.9)
  pr <- g$indices[g$indices$output == "NPV", ]
  expect_setequal(pr$variable[order(-pr$ST)][1:2], c("gen.pr_sale", "yield"))
  s1 <- sum(g$indices$S1[g$indices$output == "monthly_profit"])
  expect_gt(s1, 0.8); expect_lt(s1, 1.1)                                   # nearly additive (price x yield term)
  expect_true(all(g$indices$ST >= -1e-12))
  # base case equals a plain calcom run
  sink(nullfile()); r0 <- do.call(calcom, gsa_com_args()); sink()
  expect_equal(g$base[["SC_per_kg"]], r0$simple_output$SC_per_kg)
})

test_that("com_gsa: fast engine equals full calcom re-runs, seed is reproducible and restores the RNG", {
  set.seed(123); before <- .Random.seed
  a <- com_gsa(gsa_com_args(), vars = c("gen.pr_sale", "yield"), n = 8, boot = 20, seed = 5, engine = "fast")
  expect_identical(.Random.seed, before)
  b <- com_gsa(gsa_com_args(), vars = c("gen.pr_sale", "yield"), n = 8, boot = 20, seed = 5, engine = "full")
  expect_equal(b$engine, "full")
  expect_equal(a$design, b$design, tolerance = 1e-8)
  expect_equal(a$indices, b$indices, tolerance = 1e-8)
  a2 <- com_gsa(gsa_com_args(), vars = c("gen.pr_sale", "yield"), n = 8, boot = 20, seed = 5)
  expect_identical(a$indices, a2$indices)
  # progress callback reaches 1
  pr <- numeric(0)
  com_gsa(gsa_com_args(), vars = c("gen.pr_sale", "yield"), n = 8, boot = 0, seed = 5, progress = function(f) pr <<- c(pr, f))
  expect_equal(max(pr), 1)
  # a process input needs the full engine
  expect_error(com_gsa(gsa_com_args(), vars = "gen.pres", n = 8, engine = "fast"), "engine = 'full'")
})

test_that("com_gsa (Morris) ranks the COM inputs; ranges and Monte Carlo distributions are accepted", {
  m <- com_gsa(gsa_com_args(), vars = c("gen.pr_sale", "yield", "crm.pr_mat", "cut.pr_kwh"), method = "morris",
               r = 12, seed = 3, boot = 50)
  expect_equal(m$n_eval, 12 * 5)
  npv <- m$indices[m$indices$output == "NPV", ]
  expect_true(all(npv$mu_star[npv$variable %in% c("gen.pr_sale", "yield")] >
                    max(npv$mu_star[npv$variable %in% c("crm.pr_mat", "cut.pr_kwh")])))
  # prices of raw material / electricity act linearly on NPV here: sigma ~ 0, negative effect
  expect_true(all(npv$sigma[npv$variable %in% c("crm.pr_mat", "cut.pr_kwh")] < 1e-6 * max(npv$mu_star)))
  expect_true(all(npv$mu[npv$variable %in% c("crm.pr_mat", "cut.pr_kwh")] < 0))
  expect_equal(m$indices$mu_star[m$indices$output == "SC_per_kg" & m$indices$variable == "gen.pr_sale"], 0)
  # explicit ranges and com_montecarlo-style distributions
  g <- com_gsa(gsa_com_args(), vars = c("gen.pr_sale", "yield"), ranges = list(gen.pr_sale = c(70, 110), yield = c(0.8, 1.1)),
               n = 16, boot = 0, seed = 1)
  expect_equal(g$inputs$p50, c(90, 0.95))
  d <- com_gsa(gsa_com_args(), dists = list(gen.pr_sale = list(dist = "triangular", min = 70, mode = 90, max = 120),
                                            cut.pr_kwh = list(dist = "normal", mean = 1, sd = 0.1, relative = TRUE)),
               n = 16, boot = 0, seed = 1)
  expect_equal(d$inputs$dist, c("triangular", "normal"))
  expect_equal(d$inputs$p50[2], 0.13 * stats::qnorm(stats::pnorm(0, 1, 0.1) + 0.5 * (1 - stats::pnorm(0, 1, 0.1)), 1, 0.1))
})

test_that("Morris design: the number of levels must be even; even p visits every grid level equally", {
  # Campolongo et al. (2007, Sec. 2): Delta in {1/(p-1), ..., 1 - 1/(p-1)}; p even and Delta = p/[2(p-1)]
  unit <- stats::setNames(rep(list(.gsa_qfun(list(dist = "uniform", min = 0, max = 1))), 2), c("a", "b"))
  lin <- function(X) data.frame(y = X$a + X$b)
  for (p in c(3, 5, 7)) {
    expect_error(.gsa_morris(lin, unit, r = 4, levels = p), "even")
    expect_error(com_gsa(gsa_com_args(), vars = c("gen.pr_sale", "yield"), method = "morris", r = 4, levels = p), "even")
  }
  expect_error(com_gsa(gsa_com_args(), vars = c("gen.pr_sale", "yield"), method = "morris", r = 4, levels = 4.5), "even")
  # levels is not used by Sobol: an odd value must not stop a Sobol run
  expect_no_error(com_gsa(gsa_com_args(), vars = c("gen.pr_sale", "yield"), method = "sobol", n = 32, boot = 20, levels = 5))
  set.seed(7)
  for (p in c(4, 6, 8)) {
    d <- .gsa_morris(lin, unit, r = 400, levels = p, boot = 0)$design
    for (v in c("a", "b")) {
      expect_setequal(round(unique(d[[v]]), 6), round((0:(p - 1)) / (p - 1), 6))
      expect_lt(abs(mean(d[[v]]) - 0.5), 0.03)
      fr <- table(round(d[[v]], 6)) / nrow(d)                             # each level about 1/p of the points
      expect_lt(max(abs(fr - 1 / p)), 0.04)
    }
  }
})

test_that("com_gsa on the Todd & Baroutian (2017) SWE plant: published unit cost at the base case", {
  # J. Clean. Prod. 158:349-358: Tables 4 and 6 (NZ$); COM 8960.0 kNZ$/y = NZ$89.6 per kg of extract
  todd <- list(input = c(time = 30, yield = 2.5),
    gen = c(volex = 1500, load = 505.05, pres = 100, temp = 125, flow = 336700, extime = 30, csol_flow = 0, dilfac = 1, pr_sale = 100),
    crm = c(bh = 190, id = 100, pr_mat = 0.05, pr_msol = 0.0015, pr_csol = 0),
    cut = c(pw_main = 1240.3, pr_kwh = 0.60, pw_dry = 0, pw_com = 0, pw_evap = 0, cap_dry = 1, cap_com = 1, cap_evap = 1),
    col = c(oper = 2, whr = 8, shifts = 3, wage = 16805.56, wdays = 27.5),
    fci = c(capex = 5389000, maint = 0, other = 0, depr = 0.05),
    comode = "swe", mass_flow = TRUE, use_coefs = TRUE, taxrate = 28, draw = FALSE)
  g <- com_gsa(todd, vars = c("gen.pr_sale", "yield", "fci.capex", "cut.pr_kwh"), n = 512, boot = 50, seed = 1,
               cf_args = list(life = 20, rate = 0.25, tax = 0.28))
  expect_equal(g$base[["SC_per_kg"]], 89.6, tolerance = 1e-3)
  expect_equal(g$engine, "fast")
  # the unit cost does not depend on the sale price; the yield dominates it; price and yield dominate the NPV
  sc <- g$indices[g$indices$output == "SC_per_kg", ]
  expect_equal(sc$ST[sc$variable == "gen.pr_sale"], 0)
  expect_identical(sc$variable[which.max(sc$ST)], "yield")
  npv <- g$indices[g$indices$output == "NPV", ]
  expect_setequal(npv$variable[order(-npv$ST)][1:2], c("gen.pr_sale", "yield"))
})

test_that("shipped SWE example (com_swe_todd2017.json): calcom unit cost and energy panel as documented", {
  # inst/extdata/examples/com_swe_todd2017.json is what the app's "Load SWE example" loads; this guards it against drift
  skip_if_not_installed("jsonlite")
  p <- system.file("extdata", "examples", "com_swe_todd2017.json", package = "supeRcrit")
  skip_if(p == "", "com_swe_todd2017.json is not installed")
  ex <- jsonlite::read_json(p, simplifyVector = TRUE)
  v <- ex$inputs
  expect_identical(v$comode, "swe")
  args <- list(gen = unlist(v[c("volex", "load", "pres", "temp", "flow", "extime", "csol_flow", "dilfac", "pr_sale")]),
               crm = unlist(v[c("bh", "id", "pr_mat", "pr_msol", "pr_csol")]),
               cut = unlist(v[c("pw_main", "pr_kwh", "pw_dry", "pw_com", "pw_evap", "cap_dry", "cap_com", "cap_evap")]),
               col = unlist(v[c("oper", "whr", "shifts", "wage", "wdays")]),
               fci = unlist(v[c("capex", "maint", "other", "depr")]),
               comode = v$comode, mass_flow = v$mass_flow, use_coefs = v$use_coefs, taxrate = v$taxrate)
  expect_false(anyNA(unlist(args[c("gen", "crm", "cut", "col", "fci")])))
  utils::capture.output(r <- suppressMessages(do.call(calcom, c(list(input = c(time = v$single_time, yield = v$single_yield),
                                                                    draw = FALSE), args))))
  so <- r$simple_output
  expect_equal(so$SC_per_kg[1], ex$expected$SC_per_kg, tolerance = 1e-3)  # NZ$89.6/kg (Todd & Baroutian 2017, Tables 6-7)
  expect_equal(so$COM[1] * 12, ex$expected$COM_per_year, tolerance = 1e-3)
  expect_equal(so$monthly_cycles[1], 660)                                  # 7920 cycles/y
  # SWE energy panel as loaded (pumps 80 %, natural gas boiler 80 %, no heat recovery, no evaporation or drying)
  s <- ex$swe_energy
  en <- swe_energy(ext_temp = s$sw_temp, ext_pres = s$sw_pres, inlet_temp = s$sw_inlet_temp, flow = s$sw_flow,
                   time = s$sw_time, load_kg = s$sw_load, extract_kg = s$sw_extract, volex = s$sw_volex,
                   hx_eff = s$sw_hx_eff / 100, cool_temp = s$sw_cool_temp,
                   eff = list(pump = s$sw_eff_pump / 100, motor = s$sw_eff_motor / 100, boiler = s$sw_boiler_eff / 100),
                   heat_source = s$sw_heat, ro = s$sw_ro, evap = s$sw_evap, dryer = s$sw_dryer)
  heat <- en$duties$thermal_kWh[en$duties$unit == "Water heater"] * 3.6 / s$sw_extract
  expect_equal(heat, 348.36, tolerance = 1e-3)                                # MJ/kg of extract (notes: 348.4, -1.9 %)
  expect_lt(abs(heat / ex$expected$heating_MJ_per_kg_extract - 1), 0.03)     # Table 5: 355.0 MJ/kg
  pump_kw <- en$duties$electric_kWh[en$duties$unit == "Water pump"] / (s$sw_time / 60)
  expect_equal(pump_kw, 75.6, tolerance = 1e-3)                               # notes: about 76 kW (paper: 152.6 kW)
})
