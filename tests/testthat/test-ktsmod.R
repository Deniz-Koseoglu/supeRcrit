test_that("Building two-site kinetic desorption models works...", {
  # swex$duba1 (Duba et al. 2015, FBP 94:29-38): 10 MPa, 2 mL/min, 2 g, C0 = 77 mg GAE/g, F = 0.24
  res <- ktsmod(oec = swex[["duba1"]][["data"]],
                oec_vars = c(x = "Time_min", y = "Yield_100C"),
                pars = c(pres = 100, temp = 100, flow = 2, c0 = 77, m_in = 2, f = 0.24),
                opt_est = "default",
                units = c(flow = "mL/min", resp = "permille"),
                plot_units = c(x = "q", y = "abs"), #"time" "q" "abs" "cc0"
                cumulative = TRUE,
                mass_flow = FALSE,
                flowpar = rep(NA,2),
                ro_h2o = NA,
                tmax = NA,
                qmax = NA,
                draw = FALSE,
                optmet = "nlopt")
  expect_named(res, c("tws", "plots", "data", "input", "units", "call"))
  # ktsmod() converts the mL/min flow to kg/s with the water density at the extraction conditions (no 'flowpar'),
  # so the app's residence time eps * V * rho / Q_mass equals eps * V / Q_vol: 0.4 x 100 mL / (2 mL/min) = 20 min
  # for the Duba example (100 mL extractor, thesis Sec. 6.2.2), whatever the pressure. The app itself (Load Example
  # sets 100 bar and 100 mL; tau = 20 min) is tested in test-units-modules-a.R.
  rho <- h2o_dens(temp = 100, pres = 100)                                 # kg/m3
  Q <- as.numeric(res$input[["flow"]])                                    # kg/s
  expect_equal(0.4 * 100e-6 * rho / Q / 60, 20, tolerance = 1e-6)
})

test_that("swex metadata match the source publications", {
  # Duba (2015) thesis Sec. 6.1 / 6.5.2 and Duba et al. (2015) FBP 94, abstract: 10 MPa
  for (nm in c("duba1", "duba2")) {
    expect_equal(unname(swex[[nm]]$ext_pars[c("F", "P")]), c(2, 100))
    expect_match(swex[[nm]]$citation, "10.1016/j.fbp.2015.01.001", fixed = TRUE)
  }
  expect_match(swex$duba2$proc_desc, "defatted", fixed = TRUE)
  # Abidin et al. (2024): Aquilaria malaccensis wood oil, batch reactor; C0 = maximum yield (normalises Fig. 8)
  ab <- swex$abidin
  expect_match(ab$citation, "Aquilaria Malacenssis Wood Employing Subcritical Conditions", fixed = TRUE)
  expect_match(ab$proc_desc, "Batch (static)", fixed = TRUE)
  expect_equal(ab$input_pars[["c0"]], max(ab$data[, -1]))
  expect_equal(unname(unlist(ab$data[ab$data$Time_min == 0, -1])), c(0, 0, 0))
  # Table 3 SSR at 182 / 250 C (0.00236 / 0.00136) is reproduced with this C0 (16.35 gave 0.0123 / 0.0086)
  t <- ab$data$Time_min; op <- ab$output_pars
  ssr <- vapply(2:3, function(j) sum((ab$data[[j + 1]] / ab$input_pars[["c0"]] - tws_eq(t, op$k1[j], op$k2[j], op$f[j]))^2), 1)
  expect_lt(ssr[1], 0.0035)
  expect_lt(ssr[2], 0.0020)
  # Response columns are named like output_pars$response in every set
  for (nm in names(swex)) {
    expect_true(all(swex[[nm]]$output_pars$response %in% names(swex[[nm]]$data)), label = nm)
  }
})
