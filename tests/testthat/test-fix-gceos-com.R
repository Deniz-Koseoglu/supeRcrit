#Regression tests for the GC-EOS flash and Cost of Manufacturing (calcom) fixes

#Runs calcom() quietly with a common SFE parameter set; '...' overrides any argument
com_run <- function(...) {
  args <- list(input = data.frame(time = c(30, 90, 150), yield = c(3, 5, 6)),
               gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 30, pr_sale = 90),
               crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, recp = 60, rect = 10, sept = 55),
               cut = c(pw_main = 25, pr_kwh = 0.13, pw_dry = 2, pw_com = 1, pw_evap = 13.3,
                       cap_dry = 4.16, cap_com = 20, cap_evap = 60),
               col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
               fci = c(capex = 150000, maint = 250, other = 1210),
               draw = FALSE)
  new <- list(...)
  args[names(new)] <- new
  res <- NULL
  utils::capture.output(res <- do.call(calcom, args))
  res
}

#Value of one row of the per-time CUT table
cut_val <- function(res, i, desc) {
  tb <- res[["tables_bytime"]][[i]][["cut"]]
  tb[tb[,"Description"] == desc, "Value"]
}

#With 24 working hours/day, 24 days/month and 30 min of extra time per cycle, the cycles per month are
#576, 288 and 192 at 30, 90 and 150 min, so the monthly raw material is 9 kg x cycles = 5184, 2592, 1728 kg.
test_that("calcom reports per-step auxiliary power per extraction time for a curve...", {
  res <- com_run()
  raw <- c(5184, 2592, 1728)
  for(i in 1:3) {
    expect_equal(cut_val(res, i, "Drying power consumption (monthly)"), round(2*raw[i]/4.16, 2), tolerance = 1e-6)
    expect_equal(cut_val(res, i, "Milling power consumption (monthly)"), round(1*raw[i]/20, 2), tolerance = 1e-6)
  }
  #No co-solvent, so there is nothing to evaporate
  expect_true(is.na(cut_val(res, 2, "Evaporation power consumption (monthly)")))
  #Main power at 90 min: 25 kW x 1.5 h x 288 cycles = 10800 kWh. The steps add up to the total.
  expect_equal(cut_val(res, 2, "Total electricity consumption (monthly)"),
               10800 + 2*2592/4.16 + 2592/20, tolerance = 1e-5)
})

test_that("calcom accepts a curve when a pre/post-processing step is not used...", {
  #One step unused (zero capacity)
  res <- NULL
  expect_no_error(res <- com_run(cut = c(pw_main = 25, pr_kwh = 0.13, pw_dry = 2, pw_com = 1, pw_evap = 13.3,
                                         cap_dry = 0, cap_com = 20, cap_evap = 60)))
  expect_true(is.na(cut_val(res, 2, "Drying power consumption (monthly)")))
  expect_equal(cut_val(res, 2, "Milling power consumption (monthly)"), 129.6, tolerance = 1e-6)
  expect_equal(cut_val(res, 2, "Total electricity consumption (monthly)"), 10800 + 129.6, tolerance = 1e-6)

  #All steps omitted
  res2 <- NULL
  expect_no_error(res2 <- com_run(cut = c(pw_main = 25, pr_kwh = 0.13)))
  expect_equal(cut_val(res2, 2, "Total electricity consumption (monthly)"), 10800, tolerance = 1e-6)
  expect_equal(nrow(res2[["simple_output"]]), 3)
})

test_that("calcom converts volumetric water flow with temperature and pressure the right way round...", {
  res <- com_run(input = c(time = 180, yield = 7), comode = "swe",
                 gen = c(volex = 30, load = 9, pres = 100, temp = 150, flow = 3000, extime = 30, pr_sale = 90),
                 crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.01))
  #S/M = density (g/L) / 1000 x flow (mL/min) x time (min) / load (g), with water at 150 degC and 100 bar
  sm_exp <- supeRcrit:::h2o_dens(temp = 150, pres = 100)/1000*3000*180/9000
  prod <- res[["tables_bytime"]][[1]][["production"]]
  sm_got <- as.numeric(prod[grep("^S/M mass ratio", prod[,"Description"])[1], "Value"])
  expect_lt(abs(sm_got - sm_exp), 0.011)
})

test_that("calcom accepts manual flow conditions with a co-solvent in SWE and CC-SFE modes...", {
  expect_no_error(com_run(input = c(time = 180, yield = 7), comode = "swe", flowpar = c(100, 150),
                          gen = c(volex = 30, load = 9, pres = 100, temp = 150, flow = 3000, extime = 30,
                                  csol_flow = 300, pr_sale = 90),
                          crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.01, pr_csol = 0.8)))
  expect_no_error(com_run(input = c(time = 180, yield = 7), comode = "cc_sfe", flowpar = c(60, 10),
                          gen = c(volex = 30, load = 50, pres = 300, temp = 40, flow = 3000, extime = 30,
                                  csol_flow = 300, pr_sale = 90),
                          crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, pr_csol = 2)))
})

test_that("SWE below the CO2 recovery pressure runs without a co-solvent and is refused with one...", {
  crm_rec <- c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.01, pr_csol = 0.8, recp = 60, rect = 40, sept = 25)
  gen_lo <- c(volex = 30, load = 9, pres = 50, temp = 150, flow = 3000, extime = 30, pr_sale = 90)
  expect_no_error(com_run(input = c(time = 180, yield = 7), comode = "swe", gen = gen_lo, crm = crm_rec))
  expect_error(com_run(input = c(time = 180, yield = 7), comode = "swe", gen = c(gen_lo, csol_flow = 300), crm = crm_rec),
               "recovery pressure")
  expect_error(com_run(input = c(time = 180, yield = 7), comode = "sfe",
                       gen = replace(gen_lo, c("temp"), 40), crm = crm_rec), "recovery pressure")
})

test_that("calcom input checks give accurate messages...", {
  #A missing sale price is reported by name
  expect_error(com_run(gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 30)),
               "pr_sale")
  #Recovery pressure above the extraction pressure
  expect_error(com_run(crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, recp = 350, rect = 10, sept = 55)),
               "recovery pressure .* cannot be higher than the extraction pressure")
})

test_that("calcom payback plot marks the shortest positive payback...", {
  #A low sale price makes every point loss-making, so there is no optimum to mark
  res <- com_run(gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 30, pr_sale = 0.01))
  expect_true(all(res[["simple_output"]][,"payback_yr"] < 0))
  expect_true(inherits(res[["plots"]][["payback"]], "ggplot"))
  expect_length(res[["plots"]][["payback"]]$layers, 2)
})

gceos_core_ok <- function() tryCatch({
  gceos_ar_rt(300, 1e7, 1, 3.3, 1.261, matrix(1,1,1), matrix(5e5,1,1),
              matrix(0,1,1), matrix(0,1,1), 82.06); TRUE
}, error = function(e) FALSE)

test_that("gceos_flash3_solve is exported...", {
  expect_true("gceos_flash3_solve" %in% getNamespaceExports("supeRcrit"))
  expect_false(".gceos_flash3_post" %in% getNamespaceExports("supeRcrit"))
})

test_that("gceos_flash finds a binary split from its default K guesses...", {
  skip_if_not(gceos_core_ok(), "compiled GC-EOS core not available")
  skip_on_cran()
  diaz <- gceos_params("diaz2005")
  mk <- function(nm) { g <- diaz$decomp[nm, ]; g <- g[g > 0]
    list(groups = g, dc = diaz$components[nm, "dc"], Tc = diaz$components[nm, "Tc"]) }
  P <- 6e6/101325                                   #well inside the CO2 + limonene two-phase region at 333 K
  ref <- gceos_flash(333, P, c(0.8, 0.2), list(CO2 = mk("CO2"), limonene = mk("limonene")), diaz,
                     Kinit = c(4, 0.03))
  fl <- gceos_flash(333, P, c(0.8, 0.2), list(CO2 = mk("CO2"), limonene = mk("limonene")), diaz)
  expect_false(is.null(ref))
  expect_false(is.null(fl))
  expect_gt(fl$K[["CO2"]], 1)
  expect_lt(fl$K[["limonene"]], 1)
  expect_equal(unname(fl$K), unname(ref$K), tolerance = 1e-4)

  #The component order does not matter
  fl2 <- gceos_flash(333, P, c(0.2, 0.8), list(limonene = mk("limonene"), CO2 = mk("CO2")), diaz)
  expect_false(is.null(fl2))
  expect_equal(fl2$K[["CO2"]], fl$K[["CO2"]], tolerance = 1e-4)
})
