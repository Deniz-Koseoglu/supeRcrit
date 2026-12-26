# Display units (pressure / temperature) and the combined-project-report hooks in the Cost Analysis and Kinetic
# Modeling modules (com_analysis, kinetic_tws, kinetic_bic, kinetic_aux_tool, kin_lib, kin_scaleup, swe_window,
# run_db). For each module: (a) the default units (bar, degC) give the same results as before, (b) with psi / degF
# the package functions receive the same internal (bar / degC) values and the outputs show converted values,
# (c) the report hook is registered and writes a PDF after a calculation.

for (p in c("shiny", "shinydashboard", "shinydashboardPlus", "DT", "plotly", "ggplot2", "rhandsontable", "shinyjs",
            "shinyhelper", "shinyWidgets", "jsonlite", "dplyr", "withr")) skip_if_not_installed(p)
skip_if(!nzchar(shiny_app_dir) || !dir.exists(file.path(shiny_app_dir, "server_modules")), "Shiny app directory not found")

suppressWarnings(suppressPackageStartupMessages({
  library(shiny); library(shinydashboard); library(shinydashboardPlus); library(DT); library(plotly); library(ggplot2)
  library(rhandsontable); library(shinyjs); library(shinyhelper); library(shinyWidgets); library(dplyr)
}))

# ---- Shared harness ---------------------------------------------------------------------------------------
um_files <- c("utils/units.R", "utils/general_helpers.R", "utils/input_help.R", "utils/settings_utils.R",
              "utils/report_pdf.R", "utils/report_module.R", "utils/project_report.R", "utils/project_file.R",
              "utils/kinetic_helpers.R", "utils/button_state_helpers.R",
              "utils/com_analysis_input_data.R", "utils/com_analysis_helpers.R", "utils/com_analysis_download.R")
um_env <- function(modules) {
  env <- new.env()
  withr::with_dir(shiny_app_dir, {
    for (f in um_files) if (file.exists(f)) source(f, local = env)
    for (m in modules) {
      ui <- file.path("ui_modules", paste0(m, "_ui.R"))   # some servers use helpers defined in their UI file
      if (file.exists(ui)) source(ui, local = env)
      source(file.path("server_modules", paste0(m, "_server.R")), local = env)
    }
  })
  env
}
um_defaults <- function() jsonlite::read_json(file.path(shiny_app_dir, "config/default-settings.json"), simplifyVector = TRUE)
um_i18n <- structure(list(t = function(x) x, get_translation_language = function() "en",
                          set_translation_language = function(l) invisible(NULL)), class = "Translator")
PSI_F <- list(P = "psi", T = "F")
BAR_C <- list(P = "bar", T = "C")

# A callModule-style module server wrapped for testServer(), with its function environment captured in
# env$.cap[[key]] (so tests can read internal state) and the session's display units / report hooks set up.
um_module <- function(env, fun_name, key, defaults, units = BAR_C, xfer_curve = NULL) {
  if (is.null(env$.cap)) env$.cap <- new.env()
  f <- get(fun_name, envir = env)
  body(f) <- as.call(c(as.name("{"), bquote(assign(.(key), environment(), envir = .cap)), as.list(body(f))[-1]))
  environment(f) <- env
  tablang <- shiny::reactive(list())
  function(id) shiny::moduleServer(id, function(input, output, session) {
    # record what update*Input() sends to the client (see um_sent())
    root <- session$rootScope()
    if (is.null(root$userData$.um_log)) {
      log <- new.env(); log$l <- list()
      unlockBinding("sendInputMessage", root)
      root$sendInputMessage <- function(inputId, message) log$l[[length(log$l) + 1L]] <- list(id = inputId, msg = message)
      root$userData$.um_log <- log
    }
    session$userData$units <- shiny::reactiveVal(units)
    session$userData$report_hooks <- new.env()
    session$userData$project_hooks <- new.env()
    session$userData$xfer <- shiny::reactiveValues(kinetic_curve = xfer_curve, doe_optimum = NULL, compound = NULL)
    session$userData$goto_tab <- function(tab) invisible(tab)
    f(input, output, session, defaults, um_i18n, tablang)
  })
}
# The report hook of a module writes a non-empty PDF
um_expect_report <- function(session, id) {
  hooks <- session$userData$report_hooks
  expect_true(exists(id, envir = hooks, inherits = FALSE))
  h <- get(id, envir = hooks)
  expect_true(isTRUE(shiny::isolate(h$available())))
  pf <- tempfile(fileext = ".pdf")
  shiny::isolate(h$fn(pf))
  expect_true(file.exists(pf))
  expect_gt(file.size(pf), 1000)
  expect_identical(readBin(pf, "raw", 4), charToRaw("%PDF"))
}
# Last value of `field` that update*Input() sent to the client for input `id` of the module (NULL if none).
# Numbers arrive as strings (formatNoSci); labels as HTML strings/tags.
um_sent <- function(session, id, field = "value") {
  log <- session$userData$.um_log$l
  if (!length(log)) return(NULL)
  ids <- vapply(log, function(s) s$id, character(1))
  k <- which(ids == session$ns(id) | ids == id)
  k <- k[vapply(log[k], function(s) !is.null(s$msg[[field]]), logical(1))]
  if (!length(k)) return(NULL)
  log[[max(k)]]$msg[[field]]
}
um_sent_num <- function(session, id) suppressWarnings(as.numeric(um_sent(session, id)))
um_sent_label <- function(session, id) {
  l <- um_sent(session, id, "label")
  paste(as.character(if (is.list(l) && !is.null(l$html)) l$html else l), collapse = " ")
}

# ---- Cost Analysis (com_analysis) ----------------------------------------------------------------------------
um_com_run <- function(units, set_inputs, check) {
  withr::local_dir(shiny_app_dir)
  env <- um_env("com_analysis")
  defs <- um_defaults()$com_analysis
  out <- NULL
  utils::capture.output(suppressWarnings(suppressMessages(
    shiny::testServer(um_module(env, "com_analysis_server", "com", defs, units = units), args = list(id = "com_analysis"), {
      e <- env$.cap$com
      set_inputs(session)
      out <<- check(session, e, output)
    }))))
  out
}
um_com_P <- function(bar) bar / 0.0689475729   # bar -> psi
um_com_T <- function(C) C * 9 / 5 + 32          # degC -> degF

test_that("Cost Analysis: default units give the calcom() result of the entered bar / degC values", {
  res <- um_com_run(BAR_C, function(session) {
    session$setInputs(input_type = "single", single_time = 120, single_yield = 5, comode = "sfe",
                      pres = 300, temp = 40, recp = 60, rect = 40, sept = 30,
                      flowpar_auto = FALSE, flowpar_pres = 60, flowpar_temp = 10)
    session$setInputs(calculate = 1)
  }, function(session, e, output) {
    a <- e$results$calc_args
    expect_false(is.null(e$results$com_result))
    expect_identical(unname(a$gen[c("pres", "temp")]), c(300, 40))
    expect_identical(unname(a$crm[c("recp", "rect", "sept")]), c(60, 40, 30))
    expect_identical(a$flowpar[[1]], c(60, 10))
    # the module's result is calcom() on these arguments
    r <- NULL; aa <- a; aa$draw <- FALSE
    utils::capture.output(r <- do.call(calcom, aa))
    expect_equal(e$results$com_result$simple_output$SC_per_kg, r$simple_output$SC_per_kg)
    # input table: bar / degC unchanged
    ip <- e$input_params_data()
    expect_identical(ip$Unit[ip$Description == "Extraction pressure"], "bar")
    expect_equal(as.numeric(gsub(",", "", ip$Value[ip$Description == "Extraction pressure"])), 300)
    # no unit conversion was sent to the static inputs with the default units
    expect_null(um_sent(session, "bio_pres", "label"))
    um_expect_report(session, "com_analysis")
    e$results$com_result$simple_output$SC_per_kg
  })
  expect_true(is.finite(res))
})

test_that("Cost Analysis: psi / degF inputs reach calcom() in bar / degC and outputs show psi / degF", {
  sc_bar <- um_com_run(BAR_C, function(session) {
    session$setInputs(input_type = "single", single_time = 120, single_yield = 5, comode = "sfe",
                      pres = 300, temp = 40, recp = 60, rect = 40, sept = 30,
                      flowpar_auto = FALSE, flowpar_pres = 60, flowpar_temp = 10)
    session$setInputs(calculate = 1)
  }, function(session, e, output) e$results$com_result$simple_output$SC_per_kg)

  um_com_run(PSI_F, function(session) {
    session$setInputs(input_type = "single", single_time = 120, single_yield = 5, comode = "sfe",
                      pres = um_com_P(300), temp = um_com_T(40), recp = um_com_P(60), rect = um_com_T(40),
                      sept = um_com_T(30), flowpar_auto = FALSE, flowpar_pres = um_com_P(60), flowpar_temp = um_com_T(10))
    session$setInputs(calculate = 1)
  }, function(session, e, output) {
    a <- e$results$calc_args
    expect_equal(unname(a$gen[c("pres", "temp")]), c(300, 40), tolerance = 1e-12)
    expect_equal(unname(a$crm[c("recp", "rect", "sept")]), c(60, 40, 30), tolerance = 1e-12)
    expect_equal(a$flowpar[[1]], c(60, 10), tolerance = 1e-12)
    expect_equal(e$results$com_result$simple_output$SC_per_kg, sc_bar, tolerance = 1e-9)
    # outputs: the input-parameter table (screen + PDF) and the CSV input table show psi / degF
    ip <- e$input_params_data()
    expect_identical(ip$Unit[ip$Description == "Extraction pressure"], "psi")
    expect_identical(ip$Unit[ip$Description == "Extraction temperature"], "°F")
    expect_equal(as.numeric(gsub(",", "", ip$Value[ip$Description == "Extraction temperature"])), 104)
    expect_equal(as.numeric(gsub(",", "", ip$Value[ip$Description == "Extraction pressure"])), 4351.13)
    expect_identical(ip$Unit[ip$Description == "Flow measurement pressure"], "psi")
    tin <- e$translate_com_results(e$results$com_result, um_i18n)$input
    expect_true("psi" %in% tin$Units && "°F" %in% tin$Units && !"bar" %in% tin$Units)
    # the renderUI inputs are shown in psi / degF (label + converted default)
    expect_match(paste(as.character(output$recp_input_ui$html), collapse = ""), "Recovery Pressure (psi)", fixed = TRUE)
    # static inputs are relabelled at start-up, the energy inputs are filled in psi / degF after Calculate
    expect_match(um_sent_label(session, "bio_pres"), "(psi)", fixed = TRUE)
    expect_match(um_sent_label(session, "en_ext_temp"), "(°F)", fixed = TRUE)
    expect_equal(um_sent_num(session, "en_ext_pres"), signif(um_com_P(300), 6))
    expect_equal(um_sent_num(session, "en_ext_temp"), 104)
    # the energy model receives bar / degC (the client echoes the filled value back)
    session$setInputs(en_ext_pres = um_sent_num(session, "en_ext_pres"), en_ext_temp = 104)
    expect_identical(e$num_in("en_ext_pres"), 300)
    expect_equal(e$num_in("en_ext_temp"), 40)
    # a pressure beyond 1000 bar is clamped and shown in psi
    session$setInputs(pres = 20000)
    expect_equal(um_sent_num(session, "pres"), signif(um_com_P(1000), 6))
    # a rounded psi value (4351.13 psi = 299.9999 bar) gives the same costs within the rounding
    session$setInputs(pres = 4351.13, calculate = 2)
    expect_equal(e$results$calc_args$gen[["pres"]], 300, tolerance = 1e-6)
    expect_equal(e$results$com_result$simple_output$SC_per_kg, sc_bar, tolerance = 1e-5)
    um_expect_report(session, "com_analysis")
    # the PDF (the same file as Export > PDF) shows the process conditions in degF / psi
    if (requireNamespace("pdftools", quietly = TRUE)) {
      pf <- tempfile(fileext = ".pdf")
      shiny::isolate(get("com_analysis", envir = session$userData$report_hooks)$fn(pf))
      txt <- paste(pdftools::pdf_text(pf), collapse = "\n")
      expect_match(txt, "104 °F / 4,351(\\.13)? psi")
      expect_match(txt, "Extraction pressure[^\n]*psi")
    }
  })
})

test_that("Cost Analysis: a unit change converts the shown values; the report hook needs results", {
  um_com_run(BAR_C, function(session) {
    session$setInputs(input_type = "single", single_time = 120, single_yield = 5, comode = "sfe", pres = 250,
                      bio_pres = 50, bio_temp = 160)
  }, function(session, e, output) {
    h <- get("com_analysis", envir = session$userData$report_hooks)
    expect_false(isTRUE(shiny::isolate(h$available())))
    session$userData$units(PSI_F); session$flushReact()
    expect_equal(um_sent_num(session, "bio_pres"), signif(um_com_P(50), 6))
    expect_equal(um_sent_num(session, "bio_temp"), 320)
    expect_match(um_sent_label(session, "bio_temp"), "Temperature (°F)", fixed = TRUE)
    session$setInputs(bio_temp = 320)   # the client echoes the converted value back
    expect_equal(e$num_in("bio_temp"), 160)
    # the renderUI pressure input re-renders in psi with the converted current value
    html <- paste(as.character(output$pres_input_ui$html), collapse = "")
    expect_match(html, "Pressure (psi)", fixed = TRUE)
    expect_match(html, sprintf('value="%s"', format(signif(um_com_P(250), 6))), fixed = TRUE)
    # untouched converted values read back exactly; back to bar restores the values
    session$setInputs(bio_pres = signif(um_com_P(50), 6))
    expect_identical(e$num_in("bio_pres"), 50)
    session$userData$units(BAR_C); session$flushReact()
    expect_equal(um_sent_num(session, "bio_pres"), 50)
    expect_match(um_sent_label(session, "bio_pres"), "Pressure (bar)", fixed = TRUE)
  })
})


# SWE example of the Cost Analysis module (Todd & Baroutian 2017, J. Clean. Prod. 158:349-358): the loader reads
# extdata/examples/com_swe_todd2017.json (found next to the app directory in the source tree and when installed)
um_swe_example <- function() file.path(dirname(shiny_app_dir), "extdata", "examples", "com_swe_todd2017.json")

test_that("Cost Analysis: Load SWE example sets the Todd & Baroutian (2017) case; Calculate gives NZ$89.6/kg", {
  skip_if_not(file.exists(um_swe_example()), "com_swe_todd2017.json not found")
  v <- jsonlite::read_json(um_swe_example(), simplifyVector = TRUE)$inputs
  um_com_run(BAR_C, function(session) {
    session$setInputs(input_type = "csv", comode = "sfe", pres = 300, temp = 40, flow = 3000, load = 9, volex = 30,
                      single_time = 180, single_yield = 7, recp = 60, rect = 10, sept = 55)
  }, function(session, e, output) {
    assign("swe_example_path", um_swe_example, envir = e)
    session$setInputs(load_example_swe = 1)
    expect_identical(um_sent(session, "comode"), "swe")
    expect_identical(um_sent(session, "input_type"), "single")
    expect_equal(um_sent_num(session, "pres"), 100); expect_equal(um_sent_num(session, "temp"), 125)
    expect_equal(um_sent_num(session, "flow"), 336700); expect_equal(um_sent_num(session, "pr_sale_single"), 100)
    expect_true(shiny::isolate(e$main_flow_mass()))
    expect_identical(um_sent(session, "currency"), "other"); expect_identical(um_sent(session, "currency_other"), "NZD")
    # the SWE energy panel is computed at once (pumps 80 %, natural gas, no heat recovery, no water removal)
    en <- shiny::isolate(e$fin_state$swe_energy)
    expect_false(is.null(en))
    q <- en$duties$thermal_kWh[en$duties$unit == "Water heater"] * 3.6 / en$inputs$extract_kg
    expect_equal(q, 348.36, tolerance = 1e-3)                                   # Table 5: 355.0 MJ/kg
    expect_identical(en$inputs$heat_source, "natural_gas"); expect_equal(en$inputs$hx_eff, 0)
    expect_equal(um_sent_num(session, "sw_hx_eff"), 0); expect_identical(um_sent(session, "sw_evap"), "none")
    # the client echoes the values back; Calculate in SWE mode
    session$setInputs(input_type = "single", comode = "swe", single_time = v$single_time, single_yield = v$single_yield,
                      response_unit_single = "percent", dilfac_single = 1, pr_sale_single = v$pr_sale,
                      volex = v$volex, load = v$load, pres = v$pres, temp = v$temp, flow = v$flow, extime = v$extime,
                      csol_flow = 0, bh = v$bh, id = v$id, pr_mat = v$pr_mat, pr_msol = v$pr_msol, pr_csol = 0,
                      pw_main = v$pw_main, pr_kwh = v$pr_kwh, pw_dry = 0, pw_com = 0, pw_evap = 0, cap_dry = 1,
                      cap_com = 1, cap_evap = 1, oper = v$oper, whr = v$whr, shifts = v$shifts, wage = v$wage,
                      wdays = v$wdays, capex = v$capex, maint = 0, other = 0, depr = v$depr, taxrate = v$taxrate,
                      use_coefs = TRUE, currency = "other", currency_other = "NZD")
    session$setInputs(calculate = 1)
    r <- e$results$com_result
    expect_false(is.null(r))
    expect_identical(e$results$calc_args$comode, "swe")
    expect_equal(r$simple_output$SC_per_kg, 89.6, tolerance = 1e-3)
    expect_equal(r$simple_output$monthly_cycles, 660)
    expect_equal(um_sent_num(session, "pres"), 100)                             # the SWE guard did not fire
    # after Calculate the SWE panel is filled from the process inputs (same plant)
    expect_equal(um_sent_num(session, "sw_flow"), 20202)
    expect_equal(um_sent_num(session, "sw_extract"), 12.6263, tolerance = 1e-4)
    expect_true(nchar(paste(as.character(output$sw_kpis$html), collapse = "")) > 100)
    # multiple-effect evaporator with TVR, steam below 100 degC
    session$setInputs(sw_temp = 125, sw_pres = 100, sw_inlet_temp = 20, sw_flow = 20202, sw_time = 30, sw_load = 505.05,
                      sw_extract = 12.626, sw_hx_eff = 70, sw_cool_temp = 40, sw_eff_pump = 80, sw_eff_motor = 92,
                      sw_heat = "natural_gas", sw_boiler_eff = 80, sw_ro = FALSE, sw_evap = "tvr", sw_effects = 3,
                      sw_economy = 0.85, sw_tvr_gain = 2, sw_steam_temp = 80, sw_evap_conc = 40, sw_dryer = "spray",
                      sw_moist = 5, sw_grid = "EU")
    session$setInputs(sw_run = 1)
    en2 <- shiny::isolate(e$fin_state$swe_energy)
    expect_true("Multiple-effect evaporator with TVR" %in% en2$duties$unit)
    expect_equal(en2$inputs$steam_economy, 5.1)
    expect_equal(en2$inputs$steam_temp, 80)
    um_expect_report(session, "com_analysis")
    # heat pump: COP = 50 % of the Carnot COP of each duty; a fixed COP above the Carnot limit is flagged
    session$setInputs(sw_heat = "heat_pump", sw_hp_eta = 50, sw_hp_src = 20, sw_hp_cop = NA, sw_spray_air = 200, sw_run = 2)
    en3 <- shiny::isolate(e$fin_state$swe_energy)
    expect_equal(en3$heat_pump$cop[en3$heat_pump$unit == "Water heater"], 0.5 * (125 + 273.15) / 105)
    expect_true(any(grepl("supply limit", en3$warnings)))                       # spray-dryer air at 200 degC
    expect_match(paste(as.character(output$sw_hp_note$html), collapse = ""), "Carnot COP 3.79", fixed = TRUE)
    session$setInputs(sw_hp_cop = 5, sw_run = 3)
    expect_match(paste(as.character(output$sw_hp_note$html), collapse = ""), "Carnot limit")
    expect_true(any(grepl("Carnot limit", shiny::isolate(e$fin_state$swe_energy)$warnings)))
    # global sensitivity: odd Morris levels are rounded up to even
    session$setInputs(gsa_levels = 5)
    expect_equal(um_sent_num(session, "gsa_levels"), 6)
    expect_equal(shiny::isolate(e$gsa_setup())$levels, 6L)
  })
})

test_that("Cost Analysis: switching to SWE above 220 bar sets the SWE pressure / temperature (bar and psi / degF)", {
  um_com_run(BAR_C, function(session) {
    session$setInputs(input_type = "single", comode = "sfe", pres = 300, temp = 40)
  }, function(session, e, output) {
    session$setInputs(comode = "swe")
    expect_equal(um_sent_num(session, "pres"), 50); expect_equal(um_sent_num(session, "temp"), 150)
  })
  um_com_run(BAR_C, function(session) {
    session$setInputs(input_type = "single", comode = "sfe", pres = 100, temp = 150)
  }, function(session, e, output) {
    session$setInputs(comode = "swe")
    expect_null(um_sent(session, "pres"))                                       # SWE-compatible: left as entered
  })
  um_com_run(PSI_F, function(session) {
    session$setInputs(input_type = "single", comode = "sfe", pres = um_com_P(300), temp = um_com_T(40))
  }, function(session, e, output) {
    session$setInputs(comode = "swe")
    expect_equal(um_sent_num(session, "pres"), signif(um_com_P(50), 6)); expect_equal(um_sent_num(session, "temp"), 302)
  })
})

test_that("Cost Analysis: Load SWE example with psi / degF shows converted inputs; internal values unchanged", {
  skip_if_not(file.exists(um_swe_example()), "com_swe_todd2017.json not found")
  um_com_run(PSI_F, function(session) {
    session$setInputs(input_type = "single", comode = "swe", pres = um_com_P(50), temp = 302)
  }, function(session, e, output) {
    assign("swe_example_path", um_swe_example, envir = e)
    session$setInputs(load_example_swe = 1)
    expect_equal(um_sent_num(session, "pres"), signif(um_com_P(100), 6))
    expect_equal(um_sent_num(session, "temp"), 257)
    expect_equal(um_sent_num(session, "sw_temp"), 257); expect_equal(um_sent_num(session, "sw_inlet_temp"), 68)
    en <- shiny::isolate(e$fin_state$swe_energy)
    expect_equal(en$inputs$ext_temp, 125); expect_equal(en$inputs$ext_pres, 100)
  })
})


# ---- Two-Site Desorption (kinetic_tws) -------------------------------------------------------------------------
# Defaults: 100 bar / 100 degC (subcritical water, Duba 2015 example); volumetric flow (mL/min), so ktsmod() uses P and T for the
# water density and a wrong pressure / temperature changes the fit.
tws_fit_inputs <- function(session, pres, temp) {
  session$setInputs(input_type = "csv", oec_x_var = "Time_min", oec_y_var = "Yield_100C", use_solvent = FALSE,
                    m_in = 2, c0 = 77, flow = 2, f = 0.24, cumulative = TRUE, optmet = "nlopt", k1_est = "0.1",
                    k2_est = "0.1", f_est = "0.5", flow_units = "mL/min", resp_units = "permille", plot_x_units = "q",
                    plot_y_units = "abs", nfits = 1, pres = pres, temp = temp)
  session$setInputs(load_example_data = 1)
}
tws_direct_fit <- function() {
  oec <- utils::read.csv(system.file("extdata", "examples", "gui-kinetic_tws_oec-1.csv", package = "supeRcrit"))
  supeRcrit::ktsmod(oec = oec, oec_vars = c(x = "Time_min", y = "Yield_100C"),
                    pars = c(pres = 15, temp = 100, m_in = 2, c0 = 77, flow = 2, f = 0.24),   # Load Example fixes F = 0.24 (Duba 2015)
                    units = c(flow = "mL/min", resp = "permille"), opt_est = c(k1 = 0.1, k2 = 0.1, f = 0.24),
                    plot_units = c(x = "q", y = "abs"), flowpar = c(NA, NA), ro_h2o = NULL, tmax = NA, qmax = NA,
                    cumulative = TRUE, mass_flow = FALSE, draw = FALSE, optmet = "nlopt", k1_0 = 0.1, k2_0 = 0.1, nfits = 1L)
}

test_that("kinetic_tws: default units give the same fit as before (and as a direct ktsmod() call)", {
  env <- um_env("kinetic_tws")
  defs <- um_defaults()$kinetic_tws
  ref <- suppressWarnings(tws_direct_fit())
  utils::capture.output(suppressWarnings(shiny::testServer(
    um_module(env, "kinetic_tws_server", "tws", defs, units = BAR_C), args = list(id = "kinetic_tws"), {
      e <- env$.cap$tws
      session$flushReact()
      h <- output$pres_ui$html
      expect_match(h, "Pressure (bar)", fixed = TRUE); expect_match(h, 'value="100"', fixed = TRUE)
      expect_match(output$temp_ui$html, "(°C)", fixed = TRUE)
      expect_match(output$flowpar_pres_ui$html, "(100 bar)", fixed = TRUE)
      expect_false(shiny::isolate(get("kinetic_tws", envir = session$userData$report_hooks)$available()))
      tws_fit_inputs(session, 15, 100)
      # Load Example (Duba 2015): 100 bar, bed volume 100 mL, porosity cleared (0.4 assumed)
      expect_equal(um_sent_num(session, "pres"), 100); expect_equal(um_sent_num(session, "bed_vol"), 100)
      expect_identical(um_sent(session, "bed_porosity"), "NA")
      session$setInputs(calculate = 1)
      fit <- e$full_model_result()
      expect_false(is.null(fit))
      expect_equal(unname(fit$input[["pres"]]), 15); expect_equal(unname(fit$input[["temp"]]), 100)
      expect_equal(fit$tws$mod_pars, ref$tws$mod_pars)
      session$setInputs(bed_vol = 100, bed_porosity = NA)
      expect_equal(e$tws_residence()$tau, 20, tolerance = 1e-9); expect_true(e$tws_residence()$eps_assumed)
      # the Model Validity text (Predictions tab) is unchanged
      e$prediction_results$description_text <- "x"; session$flushReact()
      h <- output$prediction_description$html
      expect_match(h, "Pressure of <strong>15 bar</strong>.", fixed = TRUE)
      expect_match(h, "Temperature of <strong>100 °C</strong>.", fixed = TRUE)
      expect_equal(e$.tws_params_df()[[2]], unname(fit$tws$mod_pars))
      um_expect_report(session, "kinetic_tws")
    })))
})

test_that("kinetic_tws: psi / degF inputs reach ktsmod() as bar / degC; outputs and report are converted", {
  env <- um_env("kinetic_tws")
  defs <- um_defaults()$kinetic_tws
  ref <- suppressWarnings(tws_direct_fit())
  p_psi <- 15 / 0.0689475729   # 217.5566 psi
  utils::capture.output(suppressWarnings(shiny::testServer(
    um_module(env, "kinetic_tws_server", "tws", defs, units = PSI_F), args = list(id = "kinetic_tws"), {
      e <- env$.cap$tws
      session$flushReact()
      # renderUI inputs: converted default values, relabelled
      h <- output$pres_ui$html
      expect_match(h, "Pressure (psi)", fixed = TRUE); expect_match(h, 'value="1450.38"', fixed = TRUE)
      h <- output$temp_ui$html
      expect_match(h, "Temperature (°F)", fixed = TRUE); expect_match(h, 'value="212"', fixed = TRUE)
      expect_match(output$flowpar_pres_ui$html, "Flow Meas. Pressure (psi)", fixed = TRUE)
      # exact pressure in psi
      tws_fit_inputs(session, p_psi, 212)
      expect_match(output$flowpar_pres_ui$html, "(217.6 psi)", fixed = TRUE)
      session$setInputs(calculate = 1)
      fit <- e$full_model_result()
      expect_equal(unname(fit$input[["pres"]]), 15, tolerance = 1e-12)
      expect_equal(unname(fit$input[["temp"]]), 100, tolerance = 1e-12)
      expect_equal(fit$tws$mod_pars[c("k1", "k2", "f")], ref$tws$mod_pars[c("k1", "k2", "f")], tolerance = 1e-8)
      # Load Example set the pressure of the Duba example, 100 bar, shown as 1450.38 psi: the untouched (rounded)
      # display value reads back as exactly 100 bar
      expect_equal(um_sent_num(session, "pres"), 1450.38)
      session$setInputs(pres = 1450.38, calculate = 2)
      expect_identical(unname(e$full_model_result()$input[["pres"]]), 100)
      # a typed 217.56 psi is 15.0002 bar
      session$setInputs(pres = 217.56, calculate = 3)
      expect_equal(unname(e$full_model_result()$input[["pres"]]), 15, tolerance = 1e-4)
      expect_equal(e$full_model_result()$tws$mod_pars[c("k1", "k2")], ref$tws$mod_pars[c("k1", "k2")], tolerance = 1e-3)
      # outputs in psi / degF
      e$prediction_results$description_text <- "x"; session$flushReact()
      h <- output$prediction_description$html
      expect_match(h, "Pressure of <strong>217.56 psi</strong>.", fixed = TRUE)
      expect_match(h, "Temperature of <strong>212 °F</strong>.", fixed = TRUE)
      # P / T would appear converted in the parameter tables too (ktsmod() does not list them there today)
      expect_equal(e$.tws_mp_disp(c(pres = 15, temp = 100, k1 = 0.1)), c(15 / 0.0689475729, 212, 0.1), tolerance = 1e-9)
      # the hand-off label to Cost Analysis uses display units; its meta stays in bar / degC
      session$setInputs(send_to_com = 1)
      kc <- session$userData$xfer$kinetic_curve
      expect_match(kc$label, "217.6 psi / 212 °F", fixed = TRUE)
      expect_equal(kc$meta$pres, 15, tolerance = 1e-4); expect_equal(kc$meta$temp, 100, tolerance = 1e-9)
      # report hook: the same PDF as Export > PDF
      um_expect_report(session, "kinetic_tws")
      # programmatic update with an internal value (Reset) is shown in psi
      session$setInputs(reset = 1)
      expect_equal(um_sent_num(session, "pres"), 1450.38)
      expect_equal(um_sent_num(session, "temp"), 212)
    })))
})

test_that("kinetic_tws: flow-measurement P / T typed in psi / degF are read in those units", {
  env <- um_env("kinetic_tws")
  defs <- um_defaults()$kinetic_tws
  utils::capture.output(suppressWarnings(shiny::testServer(
    um_module(env, "kinetic_tws_server", "tws", defs, units = PSI_F), args = list(id = "kinetic_tws"), {
      e <- env$.cap$tws
      session$flushReact()
      tws_fit_inputs(session, 1450.38, 212)   # Load Example: 100 bar = 1450.38 psi; 100 degC = 212 degF
      # Flow measured at 25 degC (77 degF) and 100 bar: the newly shown (empty) inputs read typed values in psi / degF
      session$setInputs(toggle_flowpar_temp = 1, toggle_flowpar_pres = 1)
      expect_match(output$flowpar_temp_ui$html, "Flow Meas. Temp. (\u00B0F)", fixed = TRUE)
      expect_match(output$flowpar_pres_ui$html, "Flow Meas. Pressure (psi)", fixed = TRUE)
      session$setInputs(flowpar_temp = 77, flowpar_pres = 1450.38, bed_vol = 100, bed_porosity = NA, calculate = 1)
      expect_equal(e$.tws_pt("flowpar_temp"), 25, tolerance = 1e-12)
      expect_equal(e$.tws_pt("flowpar_pres"), 100, tolerance = 1e-5)   # 1450.38 psi = 100.0002 bar
      # residence time of the help's example: 20 min x rho(100 degC) / rho(25 degC) = 19.2 min
      tau <- 20 * supeRcrit::h2o_dens(temp = 100, pres = 100) / supeRcrit::h2o_dens(temp = 25, pres = 100)
      expect_equal(e$tws_residence()$tau, tau, tolerance = 1e-5)
      expect_equal(round(e$tws_residence()$tau, 1), 19.2)
    })))
})

test_that("kinetic_tws: changing the unit preference converts the shown values and keeps the fit", {
  env <- um_env("kinetic_tws")
  defs <- um_defaults()$kinetic_tws
  utils::capture.output(suppressWarnings(shiny::testServer(
    um_module(env, "kinetic_tws_server", "tws", defs, units = BAR_C), args = list(id = "kinetic_tws"), {
      e <- env$.cap$tws
      session$flushReact()
      expect_match(output$pres_ui$html, 'value="100"', fixed = TRUE)
      tws_fit_inputs(session, 15, 100)
      session$setInputs(calculate = 1)
      k_bar <- e$full_model_result()$tws$mod_pars
      session$userData$units(list(P = "MPa", T = "K"))
      session$flushReact()
      h <- output$pres_ui$html
      expect_match(h, "Pressure (MPa)", fixed = TRUE); expect_match(h, 'value="1.5"', fixed = TRUE)
      expect_match(output$temp_ui$html, 'value="373.15"', fixed = TRUE)
      # the client echoes the converted values; the fit is unchanged
      session$setInputs(pres = 1.5, temp = 373.15, calculate = 2)
      expect_equal(unname(e$full_model_result()$input[c("pres", "temp")]), c(15, 100), tolerance = 1e-12)
      expect_equal(e$full_model_result()$tws$mod_pars[c("k1", "k2", "f")], k_bar[c("k1", "k2", "f")], tolerance = 1e-8)
      # Run Database hand-off (internal bar / degC) is shown in MPa / K
      session$userData$xfer$oec_curve <- list(target = "kinetic_tws", stamp = Sys.time(), time_min = c(0, 30, 60),
        yield_pct = c(0, 2, 3), meta = list(pres = 280, temp = 50, mass_in = 100, label = "x"))
      session$flushReact()
      expect_equal(um_sent_num(session, "pres"), 28)
      expect_equal(um_sent_num(session, "temp"), 323.15)
    })))
})


# ---- Broken-And-Intact Cells (kinetic_bic) ---------------------------------------------------------------
# A fast Simplified-model fit of the bundled example (volumetric CO2 flow, so the flow-meter P/T are used too).
bic_example <- function() utils::read.csv(system.file("extdata", "examples", "gui-kinetic_bic_oec.csv", package = "supeRcrit"))
bic_fit_inputs <- function(session, pres, temp, fp_pres, fp_temp) {
  session$setInputs(input_type = "csv", load_example_data = 1)
  session$setInputs(oec_x_var = "Time_min", oec_y_var = "Yield_g", use_solvent = FALSE, cumulative = FALSE,
                    modtype = "sim", aggreg = "aard", flow_units = "mL/min", resp_units = "g", flow = 10, eos = "bender")
  session$setInputs(pres = pres, temp = temp, flowpar_pres = fp_pres, flowpar_temp = fp_temp)
}
# The same fit called directly (what the module did before display units existed)
bic_direct <- function(defs) {
  num <- function(x) as.numeric(x)
  supeRcrit::bicmod(
    oec = bic_example(), oec_vars = c(x = "Time_min", y = "Yield_g"),
    pars = c(pres = 300, temp = 45, mass_in = defs$mass_in, moisture = defs$moisture, D = defs$D, L = defs$L,
             etoh = defs$etoh, dr = defs$dr, dp = defs$dp / 1000, n = defs$n, flow = 10, cu = defs$cu),
    opt_est = c(r = num(defs$r_est), ksas = num(defs$ksas_est)[1], qc = num(defs$qc_est), thetaf = num(defs$thetaf_est),
                ti = num(defs$ti_est), kf = num(defs$kf_est), c3 = num(defs$c3_est)),
    etoh_frac = defs$etoh_frac, flowpar = c(1.01, 25), eos = "bender", ro_co2 = NA, tmax = NA, qmax = NA,
    cumulative = FALSE, mass_flow = FALSE, draw = TRUE, aggreg = "aard", modtype = "sim",
    units = c(flow = "mL/min", resp = "g"), ksas0 = num(defs$ksas_est))
}

test_that("kinetic_bic: default units give the same fit as a direct bicmod() call; report hook writes a PDF", {
  env <- um_env("kinetic_bic"); defs <- um_defaults()$kinetic_bic
  ref <- NULL
  utils::capture.output(suppressWarnings(ref <- bic_direct(defs)))
  utils::capture.output(suppressWarnings(suppressMessages(
    testServer(um_module(env, "kinetic_bic_server", "bic", defs, units = BAR_C), args = list(id = "kinetic_bic"), {
      e <- env$.cap$bic
      expect_match(paste(as.character(output$pres_ui$html), collapse = ""), "Pressure (bar)", fixed = TRUE)
      bic_fit_inputs(session, 300, 45, 1.01, 25)
      session$setInputs(calculate = 1)
      fr <- e$kinetic_results$full_result
      expect_false(is.null(fr))
      expect_equal(fr$input[["pres"]], 300); expect_equal(fr$input[["temp"]], 45)
      expect_equal(fr$sim$mod_pars, ref$sim$mod_pars)
      expect_equal(fr$sim$resid, ref$sim$resid)
      expect_equal(e$kinetic_results$flowpar_snapshot, c(1.01, 25))
      expect_match(paste(as.character(output$flowpar_pres_ui$html), collapse = ""), "Flow Measurement Pressure (bar)", fixed = TRUE)
      # report hook
      expect_true(exists("kinetic_bic", envir = session$userData$report_hooks))
      expect_identical(get("kinetic_bic", envir = session$userData$report_hooks)$title, "Broken-And-Intact Cells")
      um_expect_report(session, "kinetic_bic")
    }))))
})

test_that("kinetic_bic: psi / degF inputs reach bicmod() in bar / degC; outputs and labels are converted", {
  env <- um_env("kinetic_bic"); defs <- um_defaults()$kinetic_bic
  ref <- NULL
  utils::capture.output(suppressWarnings(ref <- bic_direct(defs)))
  utils::capture.output(suppressWarnings(suppressMessages(
    testServer(um_module(env, "kinetic_bic_server", "bic", defs, units = PSI_F), args = list(id = "kinetic_bic"), {
      e <- env$.cap$bic
      # the rendered inputs show the defaults (300 bar / 45 degC / 1.01 bar / 25 degC) in psi / degF
      h <- paste(as.character(output$pres_ui$html), collapse = "")
      expect_match(h, "Pressure (psi)", fixed = TRUE); expect_match(h, "4351.13", fixed = TRUE)
      h <- paste(as.character(output$temp_ui$html), collapse = "")
      expect_match(h, "(°F)", fixed = TRUE); expect_match(h, "value=\"113\"", fixed = TRUE)
      session$setInputs(flow_units = "mL/min")
      h <- paste(as.character(output$flowpar_pres_ui$html), collapse = "")
      expect_match(h, "Flow Measurement Pressure (psi)", fixed = TRUE)
      expect_match(paste(as.character(output$flowpar_temp_ui$html), collapse = ""), "value=\"77\"", fixed = TRUE)
      # exact psi / degF values -> bicmod gets exactly 300 bar / 45 degC; same fit as the bar / degC call
      bic_fit_inputs(session, 300 / 0.0689475729, 113, 1.01 / 0.0689475729, 77)
      session$setInputs(calculate = 1)
      fr <- e$kinetic_results$full_result
      expect_false(is.null(fr))
      expect_equal(fr$input[["pres"]], 300, tolerance = 1e-12); expect_equal(fr$input[["temp"]], 45, tolerance = 1e-12)
      expect_equal(e$kinetic_results$flowpar_snapshot, c(1.01, 25), tolerance = 1e-12)
      expect_equal(fr$sim$mod_pars, ref$sim$mod_pars, tolerance = 1e-6)
      # the displayed (rounded) default 4351.13 psi reads back as exactly 300 bar; a typed 3625.94 psi ~ 250 bar
      session$setInputs(pres = 4351.13)
      expect_identical(e$.bic_pt("pres"), 300)
      session$setInputs(pres = 3625.94)
      expect_equal(e$.bic_pt("pres"), 250, tolerance = 1e-6)
      # hand-off label in display units, data contract (meta) in bar / degC
      session$setInputs(selected_model_detail = "sim", send_to_com = 1)
      kc <- session$userData$xfer$kinetic_curve
      expect_match(kc$label, "4351.*psi.*113.*°F")
      expect_equal(kc$meta$pres, 300, tolerance = 1e-12); expect_equal(kc$meta$temp, 45, tolerance = 1e-12)
      # parameter-units table relabelled
      ut <- output$units_table
      expect_match(ut, "psi", fixed = TRUE); expect_false(grepl("\"bar\"", ut, fixed = TRUE))
      um_expect_report(session, "kinetic_bic")
    }))))
})

test_that("kinetic_bic: a unit change while open re-renders the inputs with converted values", {
  env <- um_env("kinetic_bic"); defs <- um_defaults()$kinetic_bic
  testServer(um_module(env, "kinetic_bic_server", "bic", defs, units = BAR_C), args = list(id = "kinetic_bic"), {
    e <- env$.cap$bic
    invisible(output$pres_ui); invisible(output$temp_ui)
    session$setInputs(pres = 250, temp = 40)
    expect_equal(e$.bic_pt("pres"), 250)
    session$userData$units(list(P = "MPa", T = "K")); session$flushReact()
    expect_match(paste(as.character(output$pres_ui$html), collapse = ""), "value=\"25\"", fixed = TRUE)
    expect_match(paste(as.character(output$temp_ui$html), collapse = ""), "value=\"313.15\"", fixed = TRUE)
    session$setInputs(pres = 25, temp = 313.15)            # what the client sends back
    expect_equal(e$.bic_pt("pres"), 250); expect_equal(e$.bic_pt("temp"), 40)
    session$userData$units(PSI_F); session$flushReact()     # MPa -> psi without touching bar
    expect_match(paste(as.character(output$pres_ui$html), collapse = ""), "value=\"3625.94\"", fixed = TRUE)
    session$setInputs(pres = 3625.94)
    expect_equal(e$.bic_pt("pres"), 250)
    # reset puts the internal defaults back, shown in psi / degF
    session$setInputs(reset = 1)
    expect_equal(um_sent_num(session, "pres"), signif(300 / 0.0689475729, 6))
    expect_equal(um_sent_num(session, "temp"), 113)
  })
})


# ---- Model Library (kin_lib) -------------------------------------------------------------------------------
klib_run <- function(units, new_pres, new_temp) {
  env <- um_env("kin_lib")
  out <- NULL
  shiny::testServer(um_module(env, "kin_lib_server", "klib", um_defaults()$kin_lib, units = units),
                    args = list(id = "kin_lib"), {
    e <- env$.cap$klib
    session$setInputs(pres = 300, temp = 40, gc_pres = NA, gc_temp = NA, pt_new_pres = 300, pt_new_temp = 50,
                      x_type = "time", cumulative = TRUE, seed = 1, dp_mm = 1)   # static UI values (bar / degC)
    session$setInputs(gc_example = "kim", gc_load_example = 1)
    session$setInputs(pt_model = "zekovic", pt_fill = 1)
    session$setInputs(pt_surface = "quadratic", pt_transform = "log", pt_new_pres = new_pres, pt_new_temp = new_temp,
                      pt_xmax = NA, run_pt = 1)
    out <<- list(gcurves = e$rv$gcurves, pt_cur = e$rv$pt_cur, pt = e$rv$pt, gc_list = e$gc_list_df(),
                 pred = e$pt_pred_df(), plot = e$pt_plot(), sent_temp = um_sent_num(session, "pt_new_temp"),
                 gc_temp_sent = um_sent_num(session, "gc_temp"))
    expect_no_error(output$pt_runs_table)
    um_expect_report(session, "kin_lib")
  })
  out
}

test_that("kin_lib: default units unchanged, psi/degF converted at the boundary, report hook", {
  a <- klib_run(BAR_C, 50, 150)
  expect_equal(a$pt$predicted_pars[[1]], 50); expect_equal(a$pt$predicted_pars[[2]], 150)
  expect_equal(names(a$gcurves)[1], "120 °C")
  direct <- supeRcrit::kin_pt_model(pars = a$pt$runs_used[, c("pres", "temp", "e_lim", "k")], model = "zekovic",
                                    new_pres = 50, new_temp = 150, surface = "quadratic", transform = "log",
                                    x = a$pt$curves$x[1:200], const = list(time_unit = "min", dp = 0.001))
  expect_equal(a$pt$predicted_pars, direct$predicted_pars)

  # psi / degF: 50 bar = 725.189 psi, 150 degC = 302 degF; the package gets bar / degC
  b <- klib_run(PSI_F, 50 / 0.0689475729, 302)
  expect_equal(b$sent_temp, 122)                        # start-up conversion of the static 50 degC
  expect_equal(b$pt$predicted_pars, a$pt$predicted_pars)
  expect_equal(b$pt_cur[-1], a$pt_cur[-1])              # run table stays in bar / degC (run names = curve labels)
  expect_equal(names(b$gcurves)[1], "248 °F")      # example curve labels in the displayed unit
  expect_equal(b$gc_temp_sent, 248)
  expect_true("Temperature (°F)" %in% names(b$gc_list))
  expect_equal(b$gc_list[[3]], a$gc_list[[3]] * 9 / 5 + 32)
  expect_equal(b$pred[[1]], 50 / 0.0689475729); expect_equal(b$pred[[2]], 302)
  expect_match(as.character(unique(ggplot2::ggplot_build(b$plot)$plot$layers[[2]]$data$condition)), "psi")
})

test_that("kin_lib: the run table is shown in the displayed units and edits are read back in bar / degC", {
  env <- um_env("kin_lib")
  shiny::testServer(um_module(env, "kin_lib_server", "klib", um_defaults()$kin_lib, units = PSI_F),
                    args = list(id = "kin_lib"), {
    e <- env$.cap$klib
    e$rv$gcurves <- list(A = list(label = "A", dp = NA_real_, pres = 300, temp = 40, data = data.frame(x = 1:5, y = 1:5)))
    session$setInputs(pt_model = "zekovic")
    expect_equal(e$rv$pt_cur$pres, 300)
    w <- output$pt_runs_table
    expect_match(w, "pres (psi)", fixed = TRUE)
    # the client sends the table back unchanged (displayed units) -> internal values are kept exactly
    shown <- e$pt_conv(e$rv$pt_cur, env$u_out, PSI_F)
    session$setInputs(pt_runs_table = list(data = lapply(seq_len(nrow(shown)), function(i) unname(as.list(shown[i, ]))),
                                           changes = list(event = "afterChange", changes = NULL), params = list(
                                             rColHeaders = names(shown), rRowHeaders = "1",
                                             rColClasses = as.list(stats::setNames(c("character", "numeric", "numeric", "numeric", "numeric"), names(shown))))))
    expect_equal(e$rv$pt_cur$pres, 300); expect_equal(e$rv$pt_cur$temp, 40)
  })
})


# ---- Scale-up (kin_scaleup) --------------------------------------------------------------------------------
ksu_set <- function(session, pres = 350, temp = 70) {
  session$setInputs(lab_geom = "V", lab_V = 0.129, lab_D = 0.037, lab_mass = 0.13, lab_dp_mm = 1, lab_porosity = 0.5,
                    lab_flow = 0.4, lab_flow_unit = "kg/h", lab_time = 240, pres = pres, temp = temp, etoh_pct = 0,
                    tgt_geom = "V", tgt_V = 100, n_vessels = 2, pump_max = 600, criterion = "sf",
                    solute_formula = "C57H104O6", mt_method = "wakao_kaguei")
}
ksu_run <- function(units, pres_shown, temp_shown) {
  env <- um_env("kin_scaleup")
  out <- NULL
  shiny::testServer(um_module(env, "kin_scaleup_server", "ksu", um_defaults()$kin_scaleup, units = units),
                    args = list(id = "kin_scaleup"), {
    e <- env$.cap$ksu
    ksu_set(session)                                   # static UI values (bar / degC)
    session$setInputs(load_example = 1)
    ksu_set(session, pres = pres_shown, temp = temp_shown)   # as the client shows them after the conversion
    session$setInputs(calculate = 1)
    r <- e$rv$res
    session$setInputs(send_to_com = 1)
    out <<- list(args = r$args, su = r$su, D12 = r$D12, setup = e$setup_kv(r), sent_pres = um_sent_num(session, "pres"),
                 pres_label = um_sent_label(session, "pres"), payload = session$userData$xfer$kinetic_curve)
    expect_no_error(output$fluid_table)
    um_expect_report(session, "kin_scaleup")
  })
  out
}

test_that("kin_scaleup: default units unchanged, psi/degF converted at the boundary, report hook", {
  a <- ksu_run(BAR_C, 350, 70)
  expect_equal(a$args$pres, 350); expect_equal(a$args$temp, 70)
  expect_equal(a$sent_pres, 350)                 # the example sets 350 bar (unconverted at the default units)
  direct <- supeRcrit:::sfe_scaleup(a$args$lab, a$args$target, criterion = "sf", temp = 70, pres = 350, etoh_frac = 0,
                                    curve = a$args$curve, pump_max = 600, D12 = a$D12, mt_method = "wakao_kaguei")
  expect_equal(a$su$summary$flow_total_kg_h, direct$summary$flow_total_kg_h)
  expect_match(a$payload$label, "350 bar / 70 °C", fixed = TRUE)

  b <- ksu_run(PSI_F, signif(350 / 0.0689475729, 6), 158)
  expect_equal(b$sent_pres, signif(350 / 0.0689475729, 6))      # static input converted at start-up
  expect_match(b$pres_label, "Pressure (psi)", fixed = TRUE)
  expect_equal(b$args$pres, 350); expect_equal(b$args$temp, 70)  # the package gets bar / degC
  expect_equal(b$su$summary, a$su$summary)
  expect_equal(b$payload$meta$pres, 350); expect_equal(b$payload$meta$temp, 70)   # hand-off contract: internal
  expect_match(b$payload$label, "psi")
  lab <- vapply(b$setup, `[[`, "", "label"); val <- vapply(b$setup, function(k) as.character(k$value), "")
  expect_equal(val[lab == "Pressure (psi)"], "5076")
  expect_equal(val[lab == "Temperature (°F)"], "158")
})


# ---- SWE Temperature Window (swe_window) -------------------------------------------------------------------
sww_csv <- function() {
  tt <- c(2, 5, 10, 15, 20, 30, 45, 60, 90, 120)
  R <- 8.314462618; ar <- function(A, Ea, T) A * exp(-Ea / (R * (T + 273.15)))
  df <- data.frame(Time_min = tt)
  for (T in c(120, 150, 180))
    df[[paste0("Yield_", T, "C")]] <- supeRcrit:::tws_deg_eq(tt, ar(2e5, 50000, T), ar(5e4, 55000, T), 0.6, ar(1e9, 90000, T), c0 = 10)
  f <- tempfile(fileext = ".csv"); utils::write.csv(df, f, row.names = FALSE); f
}
# Static-UI values of the inputs (as the client holds them before any unit conversion: degC / bar)
sww_static <- function(session) {
  session$setInputs(input_type = "upload", temps = "120, 150, 180", c0 = 10, nstart = 8, mode = "parallel",
    kd_mode = "fit", kd_value = 0, f_mode = "fit", f_value = 0.5, k_source = "manual", f_win = 0.6, c0_win = 10,
    T_min = 100, T_max = 250, t_min = 0, t_max = 120, nT = 31, nt = 31, max_degraded = 100, bp_model = "zero",
    bp_name = "HMF", bp_limit = 0.01, bp_A = 1e10, bp_Ea = 110, bp_precursor = 1, bp_loss = FALSE,
    bp_loss_A = 1e8, bp_loss_Ea = 80, water_T = NA, water_P_mode = "custom", water_P = 50,
    k1_A = 2e5, k1_Ea = 50, k2_A = 5e4, k2_Ea = 55, kd_A = 1e9, kd_Ea = 90)
}
sww_run <- function(units, display) {
  env <- um_env("swe_window")
  csv <- sww_csv()
  out <- NULL
  shiny::testServer(um_module(env, "swe_window_server", "swe", um_defaults()$swe_window, units = units),
                    args = list(id = "swe_window"), {
    e <- env$.cap$swe
    sww_static(session)
    # what the client shows after the startup conversion
    session$setInputs(T_min = display$T_min, T_max = display$T_max, water_P = display$water_P, water_T = display$water_T)
    session$setInputs(upload = data.frame(name = "syn.csv", size = file.size(csv), type = "text/csv", datapath = csv))
    session$setInputs(run_fit = 1)
    session$setInputs(run_window = 1)
    out <<- list(names = names(e$curve_data()), fit = e$rv$fit_tab, win = e$rv$win, settings = e$rv$win_settings,
                 water = e$water_df(), fit_tab_out = e$fit_table_df(), best_out = e$best_df(), grid_out = e$grid_df(),
                 kpis = e$win_kpis(), temps_sent = um_sent(session, "temps"), Tmin_sent = um_sent_num(session, "T_min"),
                 Tmin_label = um_sent_label(session, "T_min"), waterP_label = um_sent_label(session, "water_P"),
                 hdr = NULL)
    um_expect_report(session, "swe_window")
    expect_s3_class(output$win_plot, "json")
    expect_gt(file.size(output$export_csv), 1000)
  })
  out
}

test_that("swe_window: default units unchanged, psi/degF converted at the boundary, report hook", {
  # (a) default units: same as calling the package functions directly
  a <- sww_run(BAR_C, list(T_min = 100, T_max = 250, water_P = 50, water_T = NA))
  expect_equal(a$names, c("t", "120", "150", "180"))
  expect_length(a$Tmin_sent, 0)                    # nothing is pushed to the static inputs at the default units
  direct <- supeRcrit:::swe_window(c(A = 2e5, Ea = 50000), c(A = 5e4, Ea = 55000), c(A = 1e9, Ea = 90000), f = 0.6, c0 = 10,
                                   T_range = c(100, 250), t_range = c(0, 120), nT = 31, nt = 31, mode = "parallel",
                                   byproduct = list(k = c(A = 1e10, Ea = 110000), order = 0, limit = 0.01, name = "HMF"),
                                   max_degraded = 1)
  expect_equal(a$win$best$T_C, direct$best$T_C)
  expect_equal(a$win$best$t, direct$best$t)
  expect_true("Temperature (°C)" %in% names(a$fit_tab_out))
  expect_equal(a$water[[2]][2], "50")           # custom pressure, bar

  # (b) psi / degF: the client shows 212-482 degF and 725.189 psi; the package still gets degC / bar
  b <- sww_run(PSI_F, list(T_min = 212, T_max = 482, water_P = signif(50 / 0.0689475729, 6), water_T = NA))
  expect_equal(b$Tmin_sent, 212)                # startup conversion of the static input
  expect_match(b$Tmin_label, "°F")
  expect_match(b$waterP_label, "psi")
  expect_equal(b$names, a$names)                # file names Yield_120C: unit suffix honoured
  expect_equal(b$fit, a$fit)
  expect_equal(b$settings$T_range, c(100, 250))
  expect_equal(b$win$best, a$win$best)
  expect_true("Temperature (°F)" %in% names(b$fit_tab_out))
  expect_equal(b$fit_tab_out[[1]], c(248, 302, 356))
  expect_equal(b$best_out[[1]], a$win$best$T_C * 9 / 5 + 32)
  expect_equal(range(b$grid_out[[1]]), c(212, 482))
  expect_match(b$kpis[[1]]$label, "°F")
  expect_equal(b$water[[1]][2], "Pressure (psi)")
  expect_equal(as.numeric(b$water[[2]][2]), 725.2, tolerance = 1e-3)
})

test_that("swe_window: a unit change while open converts the static inputs and the temperature list", {
  env <- um_env("swe_window")
  shiny::testServer(um_module(env, "swe_window_server", "swe", um_defaults()$swe_window, units = BAR_C),
                    args = list(id = "swe_window"), {
    e <- env$.cap$swe
    sww_static(session)
    session$setInputs(T_min = 110)
    session$userData$units(PSI_F); session$flushReact()
    expect_equal(um_sent_num(session, "T_min"), 230)
    expect_equal(um_sent(session, "temps"), "248, 302, 356")
    # the client now shows 230 degF, read back as exactly 110 degC; back to degC shows 110 again
    session$setInputs(T_min = 230, temps = "248, 302, 356")
    expect_equal(e$uin("T_min", "T"), 110)
    expect_equal(names(e$curve_data())[-1], c("120", "150", "180"))
    session$userData$units(BAR_C); session$flushReact()
    expect_equal(um_sent_num(session, "T_min"), 110)
    expect_equal(um_sent(session, "temps"), "120, 150, 180")
    # a typed degF list renames the columns in degC
    session$userData$units(PSI_F); session$flushReact()
    session$setInputs(temps = "212, 302")
    expect_equal(names(e$curve_data())[-1], c("100", "150"))
  })
})


# ---- Auxiliary Tools (kinetic_aux_tool) ----------------------------------------------------------------------
test_that("kinetic_aux_tool: densities and water properties get bar / degC; displays converted; report hook", {
  env <- um_env("kinetic_aux_tool")
  run <- function(units, pres, temp, tmin, tmax, step, wp_pres) {
    out <- NULL
    shiny::testServer(um_module(env, "kinetic_aux_tool_server", "kat", list(), units = units),
                      args = list(id = "kinetic_aux_tool"), {
      e <- env$.cap$kat
      session$setInputs(substance = "co2", units = "g/L", eos = "bender")
      pui <- output$pres_ui                                   # rendered in the preferred unit
      session$setInputs(pres = pres, temp = temp, calc = 1)
      res_html <- output$results$html
      session$setInputs(wp_pmode = "fixed")
      wui <- output$wp_inputs_ui
      session$setInputs(wp_tmin = tmin, wp_tmax = tmax, wp_tstep = step, wp_pres = wp_pres, wp_calc = 1)
      out <<- list(pui = pui$html, res = res_html, wui = wui$html, tab = e$wp_state$tab, P = e$wp_state$P,
                   df = e$.wp_df(FALSE), dfh = e$.wp_df(TRUE))
      um_expect_report(session, "kinetic_aux_tool")
    })
    out
  }
  a <- run(BAR_C, 300, 45, 25, 300, 25, 100)
  expect_match(a$pui, "Pressure (bar)", fixed = TRUE)
  expect_match(a$pui, 'value="300"', fixed = TRUE)
  rho <- unname(supeRcrit::co2dens(pres = 300, temp = 45, units = "g/L", eos = "bender")["rho"])
  expect_match(a$res, format(round(rho, 3), nsmall = 0), fixed = TRUE)
  expect_equal(a$tab$T_C, seq(25, 300, 25)); expect_equal(a$P, 100)
  expect_identical(names(a$df)[1:2], c("T_C", "P_bar"))

  # psi / degF: 300 bar = 4351.13 psi, 45 degC = 113 degF; 77-572 degF step 45 degF = 25-300 degC step 25 K
  b <- run(PSI_F, 300 / 0.0689475729, 113, 77, 572, 45, 100 / 0.0689475729)
  expect_match(b$pui, "Pressure (psi)", fixed = TRUE)
  expect_match(b$pui, 'value="4351.13"', fixed = TRUE)          # default 300 bar shown in psi
  expect_identical(b$res, a$res)                                 # same density
  expect_equal(b$tab$T_C, a$tab$T_C); expect_equal(b$P, 100)     # the package got degC / bar
  expect_match(b$wui, "T min (°F)", fixed = TRUE)
  expect_match(b$wui, 'value="77"', fixed = TRUE)
  expect_identical(names(b$df)[1:2], c("T_F", "P_psi"))
  expect_equal(b$df$T_F, seq(77, 572, 45))
  expect_match(names(b$dfh)[1], "°F", fixed = TRUE)
})



# ---- Run Database (run_db) -------------------------------------------------------------------------------------
test_that("run_db: the database stays in bar / degC; form, table, labels and report use the displayed units", {
  withr::local_envvar(R_USER_DATA_DIR = tempfile("rdb_units_"))
  env <- um_env("run_db")
  shiny::testServer(um_module(env, "run_db_server", "rdb", um_defaults()$run_db, units = PSI_F),
                    args = list(id = "run_db"), {
    e <- env$.cap$rdb
    expect_false(isTRUE(isolate(get("run_db", envir = session$userData$report_hooks)$available())))
    session$setInputs(add_run = 1)
    # the user types 4000 psi / 113 degF (the form starts at the default 300 bar shown as 4351.13 psi)
    session$setInputs(f_date = as.Date("2026-12-01"), f_raw_material = "Sage", f_process = "SFE", f_mass_loaded_g = 250,
                      f_pressure_bar = 4000, f_temperature_c = 113, f_total_yield_pct = 3,
                      f_curve_text = "time\tyield\n0\t0\n30\t2\n60\t3")
    session$setInputs(form_save = 1)
    expect_length(e$rv$form_errors, 0)
    expect_equal(e$rv$db$pressure_bar, 4000 * 0.0689475729)        # stored in bar
    expect_equal(e$rv$db$temperature_c, 45)
    d <- env$rdb_display_df(e$rv$db, identity)
    expect_true(all(c("Pressure (psi)", "Temperature (°F)") %in% names(d)))
    expect_equal(d[["Pressure (psi)"]], 4000); expect_equal(d[["Temperature (°F)"]], 113)
    expect_match(env$rdb_label(e$rv$db), "4000 psi / 113 °F", fixed = TRUE)
    # editing shows the stored run in psi / degF; an untouched value is saved back exactly
    session$setInputs(runs_table_rows_selected = 1, runs_table_rows_all = 1)
    session$setInputs(edit_run = 1)
    expect_equal(env$kin_u_read(e$ust, "f_pressure_bar", "P", 4000), e$rv$db$pressure_bar)
    session$setInputs(f_pressure_bar = 4000, f_total_yield_pct = 3.5, form_save = 2)
    expect_equal(e$rv$db$pressure_bar, 4000 * 0.0689475729); expect_equal(e$rv$db$total_yield_pct, 3.5)
    # the CSV / JSON database files keep bar / degC
    expect_equal(env$rdb_read_json(output$export_json)$pressure_bar, e$rv$db$pressure_bar)
    # the hand-off meta is internal
    session$setInputs(send_tws = 1)
    expect_equal(session$userData$xfer$oec_curve$meta$pres, e$rv$db$pressure_bar)
    um_expect_report(session, "run_db")
  })
})

test_that("run_db: default units give the unchanged labels and values", {
  withr::local_envvar(R_USER_DATA_DIR = tempfile("rdb_units_"))
  env <- um_env("run_db")
  shiny::testServer(um_module(env, "run_db_server", "rdb", um_defaults()$run_db, units = BAR_C),
                    args = list(id = "run_db"), {
    e <- env$.cap$rdb
    session$setInputs(add_run = 1)
    session$setInputs(f_date = as.Date("2026-12-01"), f_raw_material = "Sage", f_process = "SFE", f_mass_loaded_g = 250,
                      f_pressure_bar = 300, f_temperature_c = 45, f_total_yield_pct = 3)
    session$setInputs(form_save = 1)
    expect_equal(e$rv$db$pressure_bar, 300); expect_equal(e$rv$db$temperature_c, 45)
    d <- env$rdb_display_df(e$rv$db, identity)
    expect_equal(d[["Pressure (bar)"]], 300); expect_equal(d[["Temperature (°C)"]], 45)
    expect_identical(env$rdb_label(e$rv$db), "#1 Sage, 300 bar / 45 °C")
    um_expect_report(session, "run_db")
  })
})
