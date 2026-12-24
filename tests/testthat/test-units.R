# Display-unit conversions (inst/shiny-app/utils/units.R)

units_env <- function() {
  env <- new.env()
  app <- if (exists("shiny_app_dir") && nzchar(shiny_app_dir)) shiny_app_dir else system.file("shiny-app", package = "supeRcrit")
  source(file.path(app, "utils/units.R"), local = env)
  env
}

test_that("default units (bar, degC) are an identity", {
  skip_if_not_installed("shiny")
  u <- units_env()
  expect_equal(u$u_out(c(100, 300), "P"), c(100, 300))
  expect_equal(u$u_out(40, "T"), 40)
  expect_equal(u$u_in(40, "T"), 40)
  expect_equal(u$u_out(313.15, "Tabs"), 40)
  expect_identical(u$u_lab("P"), "bar")
  expect_identical(u$u_relabel("Pressure (bar)"), "Pressure (bar)")
})

test_that("explicit units convert correctly and round-trip", {
  skip_if_not_installed("shiny")
  u <- units_env()
  expect_equal(u$u_out(300, "P", "MPa"), 30)
  expect_equal(u$u_out(1, "P", "psi"), 14.5037738, tolerance = 1e-7)
  expect_equal(u$u_out(1.01325, "P", "atm"), 1)
  expect_equal(u$u_out(40, "T", "F"), 104)
  expect_equal(u$u_out(40, "T", "K"), 313.15)
  expect_equal(u$u_out(373.15, "Tabs", "F"), 212)
  expect_equal(u$u_out(10, "dT", "F"), 18)
  for (un in c("bar", "MPa", "psi", "atm")) expect_equal(u$u_in(u$u_out(250, "P", un), "P", un), 250)
  for (un in c("C", "K", "F")) {
    expect_equal(u$u_in(u$u_out(55, "T", un), "T", un), 55)
    expect_equal(u$u_in(u$u_out(500, "Tabs", un), "Tabs", un), 500)
  }
})

test_that("a session preference drives labels and tables", {
  skip_if_not_installed("shiny")
  u <- units_env()
  sess <- shiny::MockShinySession$new()
  sess$userData$units <- function() list(P = "psi", T = "F")
  shiny::withReactiveDomain(sess, {
    expect_identical(u$u_lab("P"), "psi")
    expect_identical(u$u_relabel("Pressure (bar)"), "Pressure (psi)")
    df <- data.frame(`Pressure (bar)` = 100, `Temperature (°C)` = 50, `Tc (K)` = 600, check.names = FALSE)
    out <- u$u_table(df, cols_P = "Pressure (bar)", cols_T = "Temperature (°C)", cols_Tabs = "Tc (K)")
    expect_equal(names(out), c("Pressure (psi)", "Temperature (°F)", "Tc (°F)"))
    expect_equal(out[[1]], 100 / 0.0689475729, tolerance = 1e-9)
    expect_equal(out[[2]], 122)
    expect_equal(out[[3]], (600 - 273.15) * 9 / 5 + 32)
  })
})
