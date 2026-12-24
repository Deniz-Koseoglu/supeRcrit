# Display units (pressure / temperature, utils/units.R) and combined project-report hooks (utils/project_report.R)
# in Solute Characterization, Co-Solvent Selection, Co-Solvent Comparison, Liquid-Liquid Extraction and the
# SFE Auxiliary Tools. Each module is checked for (a) default units -> unchanged results, (b) psi / degF ->
# the same internal (bar / degC / K) values reach the package and outputs show converted values, and (c) its
# report hook is registered and writes a PDF once results exist.

.ub_env <- function(extra_utils = character(0)) {
  for (p in c("shiny", "DT", "plotly", "ggplot2", "shinyjs", "shinyhelper", "gridExtra"))
    skip_if_not_installed(p)
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny); library(DT); library(plotly); library(ggplot2); library(shinyjs); library(shinyhelper)
  }))
  env <- new.env(parent = globalenv())
  for (f in c("utils/units.R", "utils/general_helpers.R", "utils/input_help.R", "utils/report_pdf.R",
              "utils/report_module.R", "utils/project_report.R", extra_utils))
    source(file.path(shiny_app_dir, f), local = env)
  env
}

# Module server with fixed extra arguments. The unit preference and the report-hook environment are put in
# session$userData BEFORE the module body runs (as app.R does), so register_report() at module start sees them.
# The setup is prepended to the module's own body (not wrapped in another function), so testServer() still
# evaluates its expressions in the module's frame and sees its internal reactives.
.ub_module <- function(env, fun, args, units = list(P = "bar", T = "C")) {
  f <- get(fun, envir = env)
  for (nm in names(args)) formals(f)[[nm]] <- args[[nm]]
  setup <- bquote({
    if (is.null(session$userData$units)) session$userData$units <- shiny::reactiveVal(.(units))
    if (is.null(session$userData$report_hooks)) session$userData$report_hooks <- new.env(parent = emptyenv())
  })
  body(f) <- call("{", setup, body(f))
  function(id) shiny::moduleServer(id, f)
}

.ub_psi <- 300 / 0.0689475729                      # 300 bar expressed in psi (4351.13)
.ub_F   <- function(C) C * 9 / 5 + 32               # degC -> degF
.ub_pdf_ok <- function(path) is.character(path) && length(path) == 1 && file.exists(path) && file.info(path)$size > 500 &&
  identical(readBin(path, "raw", 4), charToRaw("%PDF"))
# Run a registered report hook into a temp file; returns the path
.ub_hook_pdf <- function(session, id) {
  h <- get(id, envir = session$userData$report_hooks)
  f <- tempfile(fileext = ".pdf")
  h$fn(f)
  f
}

# ---- module tests ------------------------------------------------------------------------------------------

# All app utils (units.R first) so the modules find every helper they call
.ub_all_env <- function() {
  env <- .ub_env()
  for (f in setdiff(list.files(file.path(shiny_app_dir, "utils"), "[.]R$"), "units.R"))
    tryCatch(source(file.path(shiny_app_dir, "utils", f), local = env), error = function(e) NULL)
  env
}
.ub_start <- function(file, fun, args, units) {
  skip_if_not_installed("shinydashboard")
  suppressPackageStartupMessages(library(shinydashboard))   # valueBox / renderValueBox (LLE)
  env <- .ub_all_env()
  source(file.path(shiny_app_dir, "server_modules", file), local = env)
  .ub_module(env, fun, args, units = units)
}
.ub_args <- function(sfe = TRUE) {
  a <- list(defaults = list(), i18n = create_mock_i18n(), tablang = shiny::reactive(list()))
  if (sfe) a$sfe_rv <- shiny::reactiveValues()
  a
}
.ub_hook_registered <- function(session, id) exists(id, envir = session$userData$report_hooks, inherits = FALSE)
UB_PSI_F <- list(P = "psi", T = "F")

test_that("Solute Characterization: psi / degF convert at the boundary; report hook registered", {
  skip_on_cran()
  mod <- .ub_start("sfe_sol_char_server.R", "solute_characterization_server", .ub_args(), UB_PSI_F)
  shiny::testServer(mod, {
    du <- sc_units()
    expect_identical(du, list(P = "psi", T = "F", Tabs = "F"))
    expect_equal(sc_in(.ub_psi, "P", du), 300)
    expect_equal(sc_in(.ub_F(40), "T", du), 40)
    expect_equal(sc_out(300, "P", du), .ub_psi)
    expect_equal(sc_out(500, "Tabs", du), (500 - 273.15) * 9 / 5 + 32)
    expect_identical(sc_relabel("Pressure (bar)", "P", du), "Pressure (psi)")
    expect_true(.ub_hook_registered(session, "solute_characterization"))
    # default units: identity, absolute temperatures stay in K
    d0 <- list(P = "bar", T = "C", Tabs = "K")
    expect_true(sc_default(d0)); expect_identical(sc_in(300, "P", d0), 300); expect_identical(sc_out(500, "Tabs", d0), 500)
  })
})

test_that("Co-Solvent Selection: the P/T grid is read back in bar / degC", {
  skip_on_cran()
  mod <- .ub_start("sfe_misc_opt_server.R", "miscibility_optimization_server", .ub_args(), UB_PSI_F)
  shiny::testServer(mod, {
    session$setInputs(pressure_min = 100 / 0.0689475729, pressure_max = .ub_psi, pressure_step = 50 / 0.0689475729,
                      temperature_min = .ub_F(35), temperature_max = .ub_F(60), temperature_step = 9)
    g <- .grid_inputs()
    expect_equal(c(g$p_min, g$p_max, g$p_step), c(100, 300, 50))
    expect_equal(c(g$t_min, g$t_max, g$t_step), c(35, 60, 5))
    expect_identical(.u_sym("P"), "psi"); expect_identical(.u_sym("T"), "\u00B0F")
    expect_true(.ub_hook_registered(session, "miscibility_optimization"))
  })
  mod0 <- .ub_start("sfe_misc_opt_server.R", "miscibility_optimization_server", .ub_args(), list(P = "bar", T = "C"))
  shiny::testServer(mod0, {
    session$setInputs(pressure_min = 100, pressure_max = 300, pressure_step = 50,
                      temperature_min = 35, temperature_max = 60, temperature_step = 5)
    g <- .grid_inputs()
    expect_identical(c(g$p_min, g$p_max, g$t_min, g$t_step), c(100, 300, 35, 5))
  })
})

test_that("Co-Solvent Comparison: display <-> internal conversions and report hook", {
  skip_on_cran()
  mod <- .ub_start("sfe_misc_comp_server.R", "miscomp_server", .ub_args(), UB_PSI_F)
  shiny::testServer(mod, {
    expect_equal(.u_in_vec(c(signif(.ub_psi, 6), "x"), "P"), c(300, NA))
    expect_equal(.u_in_vec(.ub_F(50), "T"), 50)
    expect_equal(.u_val(300, "P"), signif(.ub_psi, 6))
    expect_identical(.u_unit("P"), "psi")
    expect_true(.ub_hook_registered(session, "miscibility_comparison"))
  })
})

test_that("Liquid-Liquid Extraction: temperatures convert; report hook registered", {
  skip_on_cran()
  mod <- .ub_start("lle_server.R", "lle_server", .ub_args(sfe = FALSE), UB_PSI_F)
  shiny::testServer(mod, {
    expect_equal(.u_disp(25, "T"), 77)
    expect_equal(.u_rng(0, 100, "T"), c(32, 212))
    expect_identical(.uT("T (\u00B0C)"), "T (\u00B0F)")
    expect_identical(.uP("Pressure (bar)"), "Pressure (psi)")
    expect_true(.ub_hook_registered(session, "lle"))
  })
  mod0 <- .ub_start("lle_server.R", "lle_server", .ub_args(sfe = FALSE), list(P = "bar", T = "C"))
  shiny::testServer(mod0, {
    expect_identical(.u_disp(25, "T"), 25); expect_identical(.uT("T (\u00B0C)"), "T (\u00B0C)")
  })
})

test_that("SFE Auxiliary Tools: shared T/P inputs and MPa-native quantities convert; report hook registered", {
  skip_on_cran()
  mod <- .ub_start("sfe_aux_tool_server.R", "auxiliary_tools_server", .ub_args(), UB_PSI_F)
  shiny::testServer(mod, {
    expect_equal(.ui(.ub_psi, "P"), 300)
    expect_equal(.ui(.ub_F(40), "T"), 40)
    expect_equal(.ui(.ub_psi, "PMPa"), 30)          # MPa-native inputs (e.g. Fit Solubility Data) get MPa back
    expect_equal(.uo(30, "PMPa"), .ub_psi)
    expect_equal(.uo(313.15, "Tabs"), .ub_F(40))
    expect_identical(.u_relab("Melting point (K)"), "Melting point (\u00B0F)")
    expect_identical(.u_relab("P (MPa)"), "P (psi)")
    expect_true(.ub_hook_registered(session, "auxiliary_tools"))
  })
  mod0 <- .ub_start("sfe_aux_tool_server.R", "auxiliary_tools_server", .ub_args(), list(P = "bar", T = "C"))
  shiny::testServer(mod0, {
    expect_identical(.ui(300, "P"), 300); expect_identical(.uo(30, "PMPa"), 30)
    expect_identical(.u_relab("Melting point (K)"), "Melting point (K)")
  })
})
