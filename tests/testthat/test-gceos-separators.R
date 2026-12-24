# GC-EOS separator train (cascade depressurisation)

core_ok <- function() tryCatch({
  gceos_ar_rt(300, 1e7, 1, 3.3, 1.261, matrix(1,1,1), matrix(5e5,1,1),
              matrix(0,1,1), matrix(0,1,1), 82.06); TRUE
}, error = function(e) FALSE)

sep_cps <- function() {
  diaz <- gceos_params("diaz2005")
  mk <- function(nm) { g <- diaz$decomp[nm, ]; g <- g[g > 0]
    list(groups = g, dc = diaz$components[nm, "dc"], Tc = diaz$components[nm, "Tc"]) }
  list(diaz = diaz, cps = list(limonene = mk("limonene"), linalool = mk("linalool"), CO2 = mk("CO2")))
}

test_that("separator train conserves every component and separates physically", {
  skip_if_not(core_ok(), "core not available")
  d <- sep_cps()
  z <- c(limonene = 0.02, linalool = 0.005, CO2 = 0.975)
  s <- gceos_separator_train(z, d$cps, stages = data.frame(P_bar = c(80, 50), T_C = c(45, 30)),
                             flow = 10, model = d$diaz, MW = c(limonene = 136.24, linalool = 154.25, CO2 = 44.01))
  # every component's feed is fully accounted for (separators + recycle)
  tot <- rowSums(s$distribution[, c("S1", "S2", "recycle")])
  expect_equal(unname(tot), rep(1, 3), tolerance = 1e-8)
  # most CO2 is recycled, most solute is condensed
  expect_gt(s$distribution$recycle[s$distribution$component == "CO2"], 0.85)
  expect_gt(sum(s$distribution[s$distribution$component == "limonene", c("S1", "S2")]), 0.9)
  # the less volatile linalool is recovered preferentially in the first (high-pressure) separator
  rec <- stats::setNames(s$distribution$S1, s$distribution$component)
  expect_gt(rec[["linalool"]], rec[["limonene"]])
  expect_equal(sum(s$stages[1, c("limonene_wt_pct", "linalool_wt_pct")]), 100, tolerance = 1e-8)
  expect_s3_class(s$plot, "ggplot")
})

test_that("a supercritical single-phase separator passes the stream on unchanged", {
  skip_if_not(core_ok(), "core not available")
  d <- sep_cps()
  z <- c(limonene = 0.01, linalool = 0.002, CO2 = 0.988)
  s <- gceos_separator_train(z, d$cps, stages = data.frame(P_bar = 250, T_C = 50), model = d$diaz)
  expect_equal(s$stages$n_phases, 1L)
  expect_equal(s$distribution$recycle, rep(1, 3), tolerance = 1e-10)
})

test_that("separator scan raises first-separator recovery as its pressure falls", {
  skip_if_not(core_ok(), "core not available"); skip_on_cran()
  d <- sep_cps()
  sc <- gceos_separator_scan(c(limonene = 0.02, linalool = 0.005, CO2 = 0.975), d$cps,
                             stages = data.frame(P_bar = c(80, 50), T_C = c(45, 30)),
                             P1_bar = c(60, 75, 90), target = "linalool", model = d$diaz)
  expect_true(all(diff(sc$data$recovery_S1_limonene) < 0))
  expect_error(gceos_separator_scan(c(limonene = 0.02, linalool = 0.005, CO2 = 0.975), d$cps,
                                    stages = data.frame(P_bar = 80, T_C = 45), P1_bar = 70, target = "nope",
                                    model = d$diaz), "target")
})
