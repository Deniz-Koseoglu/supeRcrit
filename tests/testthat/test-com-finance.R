# Investment appraisal, sensitivity, Monte Carlo, capex and vessel scheduling (R/com_finance.R)

quiet_cf <- function(expr) { sink(nullfile()); on.exit(sink()); force(expr) }

com_args <- function() list(
  input = c(time = 120, yield = 6),
  gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 120, csol_flow = 300,
          dilfac = 2, pr_sale = 90),
  crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, pr_csol = 2, recp = 60, rect = 10, sept = 55),
  cut = c(pw_main = 25, pr_kwh = 0.13),
  col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
  fci = c(capex = 150000, maint = 250, other = 1210, depr = 0.1),
  auxpr = c(oil = 1.52), auxfr = c(oil = 1), draw = FALSE)

# ---- cash flow --------------------------------------------------------------------------------------
test_that("NPV of a constant annuity equals the closed-form annuity formula", {
  # 10 kUSD/month net, no tax / WC / salvage: CF_t = 120,000 for t = 1..8
  cf <- com_cashflow(revenue = 10000, opex_var = 0, opex_fixed = 0, capex = 5e5, life = 8, rate = 0.12,
                     tax = 0, wc_frac = 0, salvage = 0)
  A <- 120000; r <- 0.12; N <- 8
  expect_equal(cf$metrics$npv, -5e5 + A * (1 - (1 + r)^-N) / r, tolerance = 1e-10)   # = 96,116.7
  expect_equal(cf$cashflow$cash_flow, c(-5e5, rep(A, N)))
  expect_equal(cf$metrics$pi, A * (1 - (1 + r)^-N) / r / 5e5, tolerance = 1e-10)
  expect_equal(cf$metrics$payback, 5e5 / A, tolerance = 1e-10)                        # 4.1667 yr
})

test_that("IRR recovers a known rate and is NA (with a reason) without a sign change", {
  # capex 100 and two equal inflows with IRR = 10%: CF = 100 / annuity factor(10%, 2) = 57.619...
  cf1 <- 100 / ((1 - 1.1^-2) / 0.1)
  cf <- com_cashflow(revenue = cf1 / 12, opex_var = 0, capex = 100, life = 2, rate = 0.05, tax = 0, wc_frac = 0)
  expect_equal(cf$metrics$irr, 0.10, tolerance = 1e-8)
  expect_equal(.npv(cf$cashflow$cash_flow, cf$metrics$irr), 0, tolerance = 1e-8)
  # a loss-making project: every cash flow negative -> IRR undefined
  bad <- com_cashflow(revenue = 100, opex_var = 500, capex = 1000, life = 5, tax = 0, wc_frac = 0)
  expect_true(is.na(bad$metrics$irr))
  expect_match(bad$metrics$irr_note, "never change sign")
  expect_true(is.na(bad$metrics$payback))
  # classic textbook case: -1000, +500, +400, +300, +100 -> IRR = 14.489%
  expect_equal(.irr(c(-1000, 500, 400, 300, 100))$irr, 0.144888, tolerance = 1e-5)
})

test_that("taxes, depreciation, working capital, salvage and ramp-up follow their definitions", {
  cf <- com_cashflow(revenue = 10000, opex_var = 4000, opex_fixed = 1000, capex = 100000, life = 5,
                     rate = 0.1, tax = 0.25, dep_years = 5, wc_frac = 0.1, salvage = 10000, ramp = 0.5)
  tb <- cf$cashflow
  expect_equal(tb$depreciation[-1], rep(18000, 5))                    # (100k - 10k) / 5
  expect_equal(tb$revenue[2], 60000)                                   # 120k x 0.5 ramp
  expect_equal(tb$variable_cost[2], 24000); expect_equal(tb$fixed_cost[2], 12000)
  # year 1 taxable = 60k - 36k - 18k = 6k -> tax 1.5k; WC: 0.1 x (120k - 60k) invested at end of year 1
  expect_equal(tb$tax[2], 1500)
  expect_equal(tb$working_capital_change[1:2], c(-6000, -6000))
  # WC fully recovered at the end and salvage at book value -> no gain tax
  expect_equal(sum(tb$working_capital_change), 0)
  expect_equal(tb$cash_flow[6], (120000 - 48000 - 12000) - 0.25 * (60000 - 18000) + 12000 + 10000)
  # discounted payback >= simple payback
  expect_gte(cf$metrics$disc_payback, cf$metrics$payback)
})

test_that("com_cashflow reads calcom results (sum and Turton modes) and handles extraction curves", {
  a <- com_args()
  r_sum <- quiet_cf(do.call(calcom, a))
  cf <- com_cashflow(r_sum, life = 10, rate = 0.1, tax = 0, wc_frac = 0)
  so <- r_sum$simple_output
  # cash cost = COM minus the depreciation share of FMC (capex x depr / 12)
  expect_equal(cf$inputs$monthly_var_cost + cf$inputs$monthly_fixed_cost, so$COM - 150000 * 0.1 / 12, tolerance = 1e-8)
  expect_equal(cf$inputs$monthly_revenue, so$sales_volume)
  expect_identical(cf$inputs$cost_basis, "sum")
  r_tur <- quiet_cf(do.call(calcom, c(a, use_coefs = TRUE)))
  ct <- com_cashflow(r_tur, tax = 0, wc_frac = 0)
  expect_identical(ct$inputs$cost_basis, "turton")
  # Turton COMd = COM - 0.1 FCI (depreciation share of the 0.304 FCI term)
  expect_equal(ct$inputs$monthly_var_cost + ct$inputs$monthly_fixed_cost,
               r_tur$simple_output$COM - 0.1 * 150000 / 12, tolerance = 1e-8)

  a$input <- data.frame(time = c(30, 60, 120, 180), yield = c(3, 4.5, 6, 6.6))
  rc <- quiet_cf(do.call(calcom, a))
  cc <- com_cashflow(rc, tax = 0.25)
  expect_equal(nrow(cc$by_time), 4)
  expect_equal(cc$time, cc$by_time$time[which.max(cc$by_time$npv)])
  c60 <- suppressMessages(com_cashflow(rc, time = 61, tax = 0.25))
  expect_equal(c60$time, 60)
  expect_equal(c60$metrics$npv, cc$by_time$npv[2])
})

# ---- sensitivity --------------------------------------------------------------------------------------
test_that("tornado is symmetric for linear inputs and has zero swing on NPV-only vars for COM", {
  s <- com_sensitivity(com_args(), vars = c("gen.pr_sale", "crm.pr_mat", "fin.rate"), delta = 0.2,
                       cf_args = list(life = 10, rate = 0.1, tax = 0, wc_frac = 0))
  d <- s$data
  for (v in c("gen.pr_sale", "crm.pr_mat")) for (m in c("monthly_profit", "NPV")) {
    r <- d[d$variable == v & d$metric == m, ]
    expect_equal(r$change_low, -r$change_high, tolerance = 1e-8, info = paste(v, m))
  }
  # sale price +20% raises monthly profit by exactly 0.2 x sales volume
  base <- quiet_cf(do.call(calcom, com_args()))$simple_output
  r <- d[d$variable == "gen.pr_sale" & d$metric == "monthly_profit", ]
  expect_equal(r$change_high, 0.2 * base$sales_volume, tolerance = 1e-8)
  # the discount rate does not affect the specific cost
  expect_equal(d$swing[d$variable == "fin.rate" & d$metric == "SC_per_kg"], 0)
  expect_s3_class(s$plot, "ggplot")
})

# ---- Monte Carlo -----------------------------------------------------------------------------------------
test_that("Monte Carlo is reproducible with a seed, restores the RNG and fast == full", {
  dists <- list(crm.pr_mat = list(dist = "triangular", min = 0.4, mode = 0.5, max = 0.8),
                gen.pr_sale = list(dist = "normal", mean = 90, sd = 10),
                yield = list(dist = "uniform", min = 0.85, max = 1.1),
                cut.pr_kwh = list(dist = "uniform", min = 0.10, max = 0.18),
                auxpr.oil = list(dist = "uniform", min = 0.9, max = 1.1, relative = TRUE))
  set.seed(42); before <- .Random.seed
  m1 <- com_montecarlo(com_args(), dists, n = 300, seed = 7, cf_args = list(tax = 0.25))
  expect_identical(.Random.seed, before)                       # global stream untouched
  m2 <- com_montecarlo(com_args(), dists, n = 300, seed = 7, cf_args = list(tax = 0.25))
  expect_identical(m1$draws, m2$draws)
  expect_identical(m1$method, "fast")
  expect_true(m1$p_npv_positive >= 0 && m1$p_npv_positive <= 1)
  expect_equal(m1$p_npv_positive, mean(m1$draws$NPV > 0))
  expect_true(all(m1$draws$crm.pr_mat >= 0.4 & m1$draws$crm.pr_mat <= 0.8))
  # the vectorised fast path reproduces full calcom re-runs exactly
  m3 <- com_montecarlo(com_args(), dists, n = 6, seed = 3, method = "full", cf_args = list(tax = 0.25))
  m4 <- com_montecarlo(com_args(), dists, n = 6, seed = 3, method = "fast", cf_args = list(tax = 0.25))
  expect_equal(m3$draws, m4$draws, tolerance = 1e-8)
  expect_s3_class(m1$plots$cdf, "ggplot")
  # no seed and no prior .Random.seed: nothing to restore, still runs
  expect_error(com_montecarlo(com_args(), list(fci.capex = list(dist = "normal", mean = 1, sd = 0.1, relative = TRUE)),
                              n = 5, method = "fast", cf_args = list(tax = 0)), NA)
  expect_error(com_montecarlo(com_args(), list(gen.pres = list(dist = "uniform", min = 250, max = 350)),
                              n = 5, method = "fast"), "full")
})

# ---- capex + scheduling ---------------------------------------------------------------------------------
test_that("capex_estimate applies the six-tenths rule, pressure and CEPCI factors", {
  ce <- capex_estimate(volume_L = 100, n_extractors = 2, pressure = 300, year = 2006)
  expect_equal(ce$total, 1.65e6 * (200 / 800)^0.6, tolerance = 1e-10)                # 718,212 USD
  expect_equal(sum(ce$breakdown$cost), ce$total, tolerance = 1e-10)
  # doubling capacity multiplies cost by 2^0.6 = 1.5157
  expect_equal(capex_estimate(200, 2, year = 2006)$total / ce$total, 2^0.6, tolerance = 1e-10)
  # pilot check (Meireles 2006): 2 x 5 L -> 119 kUSD, inside the quoted 100-200 kUSD
  pil <- capex_estimate(5, 2, year = 2006)$total
  expect_true(pil > 1e5 && pil < 2e5)
  # CEPCI escalation 2006 -> 2023 (797.9 / 499.6), pressure 400 bar, Lang factor
  e <- capex_estimate(400, 2, pressure = 400, year = 2023, lang = 1.5)
  expect_equal(e$total, 1.65e6 * (400 / 300)^0.3 * 797.9 / 499.6 * 1.5, tolerance = 1e-10)
  expect_equal(capex_estimate(400, 2, year = 2030, cepci = c(`2030` = 900))$factors[["cepci"]], 900 / 499.6)
  expect_error(capex_estimate(400, 2, year = 1950), "CEPCI")
})

test_that("vessel_schedule reproduces calcom's cycles for one vessel and finds the cost optimum", {
  one <- vessel_schedule(n_extractors = 1, extime = 120, changeover = 120, hours_per_day = 24, days_per_month = 24, load_kg = 9)
  so <- quiet_cf(do.call(calcom, com_args()))$simple_output
  expect_equal(one$schedule$batches_per_month, so$monthly_cycles)                      # 144
  two <- vessel_schedule(n_extractors = 2, extime = 120, changeover = 60, load_kg = 50)
  expect_equal(two$schedule$batch_interval_min, 120)                                   # max(120, 180/2)
  expect_equal(two$schedule$pump_utilisation, 1)
  expect_equal(two$schedule$annual_capacity_kg, 12 * 24 * 12 * 50)
  three <- vessel_schedule(n_extractors = 2, extime = 60, changeover = 90, load_kg = 50)
  expect_equal(three$schedule$pump_utilisation, 60 / 75)
  # optimum vs brute force on a smooth curve
  yc <- data.frame(time = seq(0, 300, 10), yield = 8 * (1 - exp(-seq(0, 300, 10) / 60)))
  cst <- c(fixed_month = 20000, per_batch = 60, per_hour = 25)
  vs <- vessel_schedule(n_extractors = 2, changeover = 45, load_kg = 50, yield_curve = yc, cost = cst, pr_sale = 120)
  cv <- vs$curve
  expect_equal(vs$optimum[["min_cost_per_kg"]], min(cv$cost_per_kg, na.rm = TRUE))
  expect_true(vs$optimum[["time_min_cost"]] > 10 && vs$optimum[["time_min_cost"]] < 300)
})
