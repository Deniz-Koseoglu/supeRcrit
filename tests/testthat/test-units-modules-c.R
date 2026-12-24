# Display units (pressure / temperature) and the combined-project-report hooks in the Process Simulation modules
# Components & Parameters (eos_components) and Phase Behaviour (eos_phase). For each module: (a) psi / degF inputs
# equivalent to a known internal value give the same stored (internal-unit) results as bar / degC, (b) the default
# units (bar, degC) keep the module's original labels and values, (c) the report hook is registered and writes a
# PDF after a calculation. The DoE modules (DOE Design / Analysis / Desirability Function) at the end: report hooks
# (their user-named factors are not unit-converted).
#
# The harness at the top (umc_*) is self-contained so other modules' tests can be appended to this file:
#   env <- umc_env(c("<module>"), utils = c("utils/<extra>.R"))
#   mod <- umc_module(env, "<module>_server", args = list(defaults = ..., i18n = umc_i18n, tablang = ..., ...), units = UMC_PSI_F)
#   shiny::testServer(mod, { ... locals of the module server are visible here ...; umc_expect_report(session, "<id>") })

for (p in c("shiny", "shinydashboard", "shinydashboardPlus", "DT", "plotly", "ggplot2", "rhandsontable", "shinyjs",
            "shinyhelper", "shinyWidgets", "shinyFiles", "jsonlite", "dplyr", "withr")) skip_if_not_installed(p)
skip_if(!nzchar(shiny_app_dir) || !dir.exists(file.path(shiny_app_dir, "server_modules")), "Shiny app directory not found")

suppressWarnings(suppressPackageStartupMessages({
  library(shiny); library(shinydashboard); library(shinydashboardPlus); library(DT); library(plotly); library(ggplot2)
  library(rhandsontable); library(shinyjs); library(shinyhelper); library(shinyWidgets); library(dplyr)
}))

# ---- Shared harness (umc_) --------------------------------------------------------------------------------
# Utils every module needs; `utils` adds module-specific ones (paths relative to inst/shiny-app).
umc_base_utils <- c("utils/units.R", "utils/general_helpers.R", "utils/input_help.R", "utils/settings_utils.R",
                    "utils/report_pdf.R", "utils/report_module.R", "utils/project_report.R", "utils/project_file.R",
                    "utils/button_state_helpers.R")
umc_env <- function(modules, utils = character()) {
  env <- new.env()
  withr::with_dir(shiny_app_dir, {
    for (f in unique(c(umc_base_utils, utils))) if (file.exists(f)) source(f, local = env)
    for (m in modules) source(file.path("server_modules", paste0(m, "_server.R")), local = env)
  })
  env
}
umc_i18n <- structure(list(t = function(x) x, get_translation_language = function() "en",
                           set_translation_language = function(l) invisible(NULL)), class = "Translator")
UMC_PSI_F <- list(P = "psi", T = "F")
UMC_BAR_C <- list(P = "bar", T = "C")

# A callModule-style module server `fun_name(input, output, session, <args>)` turned into a moduleServer function
# for shiny::testServer(): its extra arguments are bound as defaults and a session set-up (display units, report /
# project hooks, cross-module hand-offs, a log of update*Input() messages - see umc_sent()) is prepended to its
# body. testServer() then evaluates the test expression in the server function's own frame, so its locals
# (reactive state, helper functions) are directly visible. Change units mid-test with session$userData$units(<list>); session$flushReact().
umc_module <- function(env, fun_name, args = list(), units = UMC_BAR_C) {
  f <- get(fun_name, envir = env)
  for (nm in names(args)) formals(f)[[nm]] <- args[[nm]]
  setup <- list(
    bquote({
      .umc_root <- session$rootScope()
      if (is.null(.umc_root$userData$.umc_log)) {
        .umc_lg <- new.env(); .umc_lg$l <- list()
        unlockBinding("sendInputMessage", .umc_root)
        .umc_root$sendInputMessage <- function(inputId, message)
          .umc_lg$l[[length(.umc_lg$l) + 1L]] <- list(id = inputId, msg = message)
        .umc_root$userData$.umc_log <- .umc_lg
      }
      session$userData$units <- shiny::reactiveVal(.(units))
      session$userData$report_hooks <- new.env()
      session$userData$project_hooks <- new.env()
      session$userData$xfer <- shiny::reactiveValues(kinetic_curve = NULL, doe_optimum = NULL, compound = NULL)
      session$userData$goto_tab <- function(tab) invisible(tab)
    }))
  body(f) <- as.call(c(as.name("{"), setup, as.list(body(f))[-1]))
  environment(f) <- env
  function(id) shiny::moduleServer(id, f)
}
# The report hook `id` is registered, available, and writes a non-empty PDF
umc_expect_report <- function(session, id) {
  hooks <- session$userData$report_hooks
  expect_true(exists(id, envir = hooks, inherits = FALSE))
  h <- get(id, envir = hooks)
  expect_true(isTRUE(shiny::isolate(h$available())))
  pf <- tempfile(fileext = ".pdf"); on.exit(unlink(pf), add = TRUE)
  shiny::isolate(h$fn(pf))
  expect_true(file.exists(pf))
  expect_gt(file.size(pf), 1000)
  expect_identical(readBin(pf, "raw", 4), charToRaw("%PDF"))
}
# Last value of `field` that update*Input() sent to the client for input `id` (NULL if none)
umc_sent <- function(session, id, field = "value") {
  log <- session$userData$.umc_log$l
  if (!length(log)) return(NULL)
  ids <- vapply(log, function(s) s$id, character(1))
  k <- which(ids == session$ns(id) | ids == id)
  k <- k[vapply(log[k], function(s) !is.null(s$msg[[field]]), logical(1))]
  if (!length(k)) return(NULL)
  log[[max(k)]]$msg[[field]]
}
# HTML text of a renderUI output
umc_html <- function(x) paste(as.character(if (is.list(x) && !is.null(x$html)) x$html else x), collapse = " ")
umc_K2F <- function(K) (K - 273.15) * 9 / 5 + 32
umc_C2F <- function(C) C * 9 / 5 + 32
umc_bar2psi <- function(b) b / 0.0689475729

# ---- Process Simulation: Components & Parameters ----------------------------------------------------------
umc_eos_env <- function(modules) umc_env(modules, utils = c("utils/exp_db_helpers.R", "utils/eos_seed_data_helpers.R",
                                                            "utils/eos_phase_export.R"))
umc_eos_args <- function(eos_rv) list(defaults = list(), i18n = umc_i18n, tablang = shiny::reactive(list()), eos_rv = eos_rv)

test_that("Components & Parameters: degF / psi inputs give the same component as K / atm; default labels unchanged; report hook", {
  skip_on_cran()
  env <- umc_eos_env("eos_components")
  Tc <- 660; Tb <- 449.65; tev <- c(350, 400, 450)               # limonene, K
  run <- function(units, tc, tb, teval) {
    out <- NULL
    eos_rv <- shiny::reactiveValues(saved_components = list(), seed_components = list())
    shiny::testServer(umc_module(env, "eos_components_server", umc_eos_args(eos_rv), units = units), {
      session$setInputs(model = "gceos", tc_method = "manual", tb_method = "manual", dc_method = "boiling",
                        cas = "", smiles_toggle = 1)
      session$setInputs(smiles = "CC1=CCC(CC1)C(=C)C", tc_manual = tc, tb_manual = tb, teval = as.character(teval))
      session$setInputs(analyze = 1)
      r <- eos_state$result
      out <<- list(r = r, side = umc_html(output$tc_side_ui), res = umc_html(output$results),
                   props = .comp_props_df(), psat = .comp_psat_df(), saved = eos_rv$saved_components)
      if (!is.null(r)) umc_expect_report(session, "eos_components")
    })
    out
  }
  a <- run(UMC_BAR_C, Tc, Tb, tev)
  skip_if(is.null(a$r) || !is.finite(a$r$dc), "component analysis unavailable (rcdk / Java)")
  b <- run(UMC_PSI_F, round(umc_K2F(Tc), 4), round(umc_K2F(Tb), 4), round(umc_K2F(tev), 4))

  # (a) same internal component
  expect_equal(b$r$Tc, Tc, tolerance = 1e-6)
  expect_equal(b$r$Tb, Tb, tolerance = 1e-6)
  expect_equal(b$r$psat_T, tev, tolerance = 1e-6)
  expect_equal(b$r$dc, a$r$dc, tolerance = 1e-6)
  expect_equal(b$r$psat_P, a$r$psat_P, tolerance = 1e-6)
  expect_equal(b$saved[[1]]$component$Tc, a$saved[[1]]$component$Tc, tolerance = 1e-6)

  # (b) default units: identical stored values and the original K / atm labels and values
  expect_identical(a$r$Tc, Tc); expect_identical(a$r$Tb, Tb); expect_identical(a$r$psat_T, tev)
  expect_match(a$side, "<i>T</i><sub>c</sub> (K)", fixed = TRUE)
  expect_match(a$side, "200–1200", fixed = TRUE)
  expect_match(a$side, "Critical temperature in Kelvin.", fixed = TRUE)
  expect_match(a$res, "660 K", fixed = TRUE)
  expect_match(a$res, "<i>P</i><sub>sat</sub> (atm)", fixed = TRUE)
  expect_identical(names(a$psat), c("T_K", "Psat_atm"))
  expect_identical(a$psat$T_K, tev)
  expect_identical(a$psat$Psat_atm, a$r$psat_P)
  expect_true(any(grepl("Tc (K)", a$props[[1]], fixed = TRUE)))
  expect_identical(a$props[[2]][1], signif(Tc, 5))

  # with degF / psi the outputs are converted
  expect_match(b$side, "(°F)", fixed = TRUE)
  expect_match(b$res, "728.33 °F", fixed = TRUE)                # Tc 660 K
  expect_match(b$res, "<i>P</i><sub>sat</sub> (psi)", fixed = TRUE)
  expect_identical(names(b$psat), c("T_F", "Psat_psi"))
  expect_equal(b$psat$T_F, umc_K2F(tev), tolerance = 1e-6)
  expect_equal(b$psat$Psat_psi, a$r$psat_P * 1.01325 / 0.0689475729, tolerance = 1e-6)
  expect_true(any(grepl("Tc (°F)", b$props[[1]], fixed = TRUE)))
  expect_equal(b$props[[2]][1], signif(umc_K2F(Tc), 5))
})

test_that("Components & Parameters: a unit switch keeps the physical value of the inputs; picker mode psat in psi", {
  skip_on_cran()
  env <- umc_eos_env("eos_components")
  ps <- tryCatch(gceos_params("diaz2005"), error = function(e) NULL)
  skip_if(is.null(ps) || is.null(ps$decomp), "diaz2005 parameter set unavailable")
  mol <- setdiff(rownames(ps$decomp), "CO2")[1]
  eos_rv <- shiny::reactiveValues(saved_components = list(), seed_components = list())
  shiny::testServer(umc_module(env, "eos_components_server", umc_eos_args(eos_rv), units = UMC_BAR_C), {
    session$setInputs(tc_method = "manual", dc_method = "vle")
    s0 <- umc_html(output$tc_side_ui)
    session$setInputs(tc_manual = 660, dc_vle_T = 313.15, dc_vle_P = 80)
    expect_match(umc_html(output$dc_vle_ui), "<i>P</i><sub>bub</sub> (bar)", fixed = TRUE)
    session$userData$units(UMC_PSI_F); session$flushReact()          # switch -> fields re-render converted
    s1 <- umc_html(output$tc_side_ui)
    expect_match(s1, 'value="728.33"', fixed = TRUE)
    v <- umc_html(output$dc_vle_ui)
    expect_match(v, sprintf('value="%s"', round(umc_K2F(313.15), 2)), fixed = TRUE)
    expect_match(v, sprintf('value="%s"', round(umc_bar2psi(80), 4)), fixed = TRUE)
    expect_match(v, "(psi)", fixed = TRUE)
    # picker mode: same psat (internal atm) at temperatures entered in degF
    session$setInputs(model = "diaz2005", picker_mol = mol, teval = as.character(round(umc_K2F(c(350, 400, 450)), 4)))
    session$setInputs(analyze = 1)
    r <- eos_state$result
    expect_false(is.null(r))
    expect_equal(r$psat_T, c(350, 400, 450), tolerance = 1e-6)
    comp <- list(groups = r$groups, Tc = r$Tc, dc = r$dc, n = 1)
    expect_equal(r$psat_P[1], suppressWarnings(gceos_psat(r$psat_T[1], comp, "diaz2005")), tolerance = 1e-8)
    session$userData$units(UMC_BAR_C); session$flushReact()
    expect_identical(.comp_psat_df()$Psat_atm, r$psat_P)               # back to the default: atm, as before
    umc_expect_report(session, "eos_components")
  })
})

# ---- Process Simulation: Phase Behaviour ------------------------------------------------------------------
test_that("Phase Behaviour: degF / psi conditions give the same flash / envelope as degC / bar; default labels; report hook", {
  skip_on_cran()
  env <- umc_eos_env("eos_phase")
  seeds <- env$eos_seed_components()
  lim <- Filter(function(s) identical(s$component$model, "gceos") && s$component$name == "Limonene", seeds)
  expect_length(lim, 1)
  run <- function(units, temp, pres, tmin, tmax) {
    out <- NULL
    eos_rv <- shiny::reactiveValues(saved_components = lim, seed_components = seeds)
    shiny::testServer(umc_module(env, "eos_phase_server", umc_eos_args(eos_rv), units = units), {
      session$setInputs(solutes = "1")
      session$setInputs(temp_c = temp, pres_bar = pres, z1 = 0.9, z2 = 0.1, mass_basis = FALSE,
                        locus_mode = "range", tmin_c = tmin, tmax_c = tmax, npts = 3)
      cond <- umc_html(output$conditions_ui)
      session$setInputs(run = 1)
      out <<- list(ctx = eos_state$ctx, fl = eos_state$flash$fl, pxy = eos_state$pxy, cond = cond,
                   flash = umc_html(output$flash_result), setup = .phase_setup(), pxy_df = .pxy_csv_df())
      umc_expect_report(session, "eos_phase")                        # also computes the critical locus
      out$locus_df <<- .locus_csv_df()
    })
    out
  }
  a <- run(UMC_BAR_C, 50, 100, 20, 90)
  b <- run(UMC_PSI_F, umc_C2F(50), round(umc_bar2psi(100), 6), umc_C2F(20), umc_C2F(90))

  # (a) same internal conditions and results
  expect_equal(b$ctx$T_K, a$ctx$T_K, tolerance = 1e-9)
  expect_equal(b$ctx$P_atm, a$ctx$P_atm, tolerance = 1e-6)
  expect_equal(b$ctx$Tvec, a$ctx$Tvec, tolerance = 1e-9)
  expect_equal(b$ctx$temp_c, 50, tolerance = 1e-9)
  expect_equal(b$ctx$pres_bar, 100, tolerance = 1e-6)
  expect_false(is.null(a$fl))
  expect_equal(b$fl$nphase, a$fl$nphase)
  if (isTRUE(a$fl$nphase == 2)) {
    expect_equal(b$fl$x, a$fl$x, tolerance = 1e-5); expect_equal(b$fl$y, a$fl$y, tolerance = 1e-5)
  }
  expect_equal(b$pxy$px$P, a$pxy$px$P, tolerance = 1e-5)

  # (b) default units: original values / labels
  expect_identical(a$ctx$temp_c, 50); expect_identical(a$ctx$pres_bar, 100)
  expect_identical(a$ctx$T_K, 50 + 273.15)
  expect_match(a$cond, "Temperature (°C)", fixed = TRUE)
  expect_match(a$cond, "Pressure (bar)", fixed = TRUE)
  expect_match(a$cond, "1–1000", fixed = TRUE)
  expect_match(a$flash, "<i>T</i> = 50 °C &nbsp;·&nbsp; <i>P</i> = 100 bar", fixed = TRUE)
  expect_identical(a$setup[[2]]$value, "50 °C"); expect_identical(a$setup[[3]]$value, "100 bar")
  expect_identical(names(a$pxy_df), c("x1", "y1", "P_bar"))
  expect_identical(a$pxy_df$P_bar, a$pxy$px$P * 1.01325)
  if (!is.null(a$locus_df)) expect_identical(names(a$locus_df), c("T_C", "x_c", "Pc_bar"))

  # with degF / psi the outputs are converted
  expect_match(b$cond, "Temperature (°F)", fixed = TRUE)
  expect_match(b$cond, "Pressure (psi)", fixed = TRUE)
  expect_match(b$flash, "<i>T</i> = 122 °F", fixed = TRUE)
  expect_match(b$flash, "1450.4 psi", fixed = TRUE)
  expect_identical(b$setup[[3]]$value, "1450.4 psi")
  expect_identical(names(b$pxy_df), c("x1", "y1", "P_psi"))
  expect_equal(b$pxy_df$P_psi, umc_bar2psi(a$pxy_df$P_bar), tolerance = 1e-5)
  if (!is.null(b$locus_df)) {
    expect_identical(names(b$locus_df), c("T_F", "x_c", "Pc_psi"))
    expect_equal(b$locus_df$T_F, umc_C2F(a$locus_df$T_C), tolerance = 1e-6)
  }
})

test_that("Phase Behaviour: separator stages / scan in psi + degF give the internal bar / degC train; unit switch", {
  skip_on_cran()
  env <- umc_eos_env("eos_phase")
  seeds <- env$eos_seed_components()
  diaz <- Filter(function(s) identical(s$component$model, "diaz2005"), seeds)
  eos_rv <- shiny::reactiveValues(saved_components = diaz, seed_components = seeds)
  shiny::testServer(umc_module(env, "eos_phase_server", umc_eos_args(eos_rv), units = UMC_PSI_F), {
    session$setInputs(solutes = c("1", "2"))
    session$setInputs(sep_z1 = 0.975, sep_z2 = 0.02, sep_z3 = 0.005, sep_mass = FALSE, sep_mw2 = 136.2, sep_mw3 = 154.4,
                      sep_model = "diaz2005", sep_flow = 100, sep_n = "2",
                      sep_P1 = umc_bar2psi(80), sep_T1 = umc_C2F(45), sep_P2 = umc_bar2psi(50), sep_T2 = umc_C2F(30))
    expect_match(umc_html(output$sep_stages_ui), "<i>P</i> (psi)", fixed = TRUE)
    session$setInputs(sep_run = 1)
    expect_equal(sep_state$ctx$stages$P_bar, c(80, 50), tolerance = 1e-9)
    expect_equal(sep_state$ctx$stages$T_C, c(45, 30), tolerance = 1e-9)
    ref <- gceos_separator_train(sep_state$ctx$z, sep_state$ctx$comps, data.frame(P_bar = c(80, 50), T_C = c(45, 30)),
                                 flow = 100, model = "diaz2005")
    expect_equal(sep_state$res$distribution$S1, ref$distribution$S1, tolerance = 1e-8)
    st <- .sep_stages_df()
    expect_true(all(c("P (psi)", "T (°F)") %in% names(st)))
    expect_equal(st[["P (psi)"]], umc_bar2psi(c(80, 50)), tolerance = 1e-6)
    expect_match(.sep_setup_kv()[[3]]$value, "psi", fixed = TRUE)
    # scan range entered in psi
    session$setInputs(sep_scan_from = umc_bar2psi(55), sep_scan_to = umc_bar2psi(85), sep_scan_n = 4,
                      sep_scan_target = "Linalool", sep_scan_run = 1)
    expect_equal(sep_state$scan$data$P1_bar, seq(55, 85, length.out = 4), tolerance = 1e-6)
    expect_identical(names(.sep_scan_df())[1], "P(S1) (psi)")
    # out-of-range stage pressure: message in the display unit
    session$setInputs(sep_P1 = 10000)
    msg <- .sep_ctx()
    expect_true(is.character(msg)); expect_match(msg, "psi", fixed = TRUE)
    # unit switch back to bar / degC: stage fields re-render with the same physical value; default headers
    session$setInputs(sep_P1 = umc_bar2psi(80))
    invisible(umc_html(output$sep_stages_ui))
    session$userData$units(UMC_BAR_C); session$flushReact()
    s <- umc_html(output$sep_stages_ui)
    expect_match(s, 'value="80"', fixed = TRUE); expect_match(s, 'value="45"', fixed = TRUE)
    expect_true(all(c("P (bar)", "T (°C)") %in% names(.sep_stages_df())))
    expect_identical(.sep_stages_df()[["P (bar)"]], sep_state$res$stages$P_bar)
    umc_expect_report(session, "eos_phase")
  })
})

# ---- DoE modules (DOE Design, DOE Analysis, Desirability Function): report hooks -------------------------------
# DoE factors are user-named and in the user's own units, so these modules convert nothing; with psi / degF set
# they behave as before. Each registers its report once at start; the hook writes the same PDF as Export > PDF.
umd_env <- function(modules) {
  for (p in c("shiny", "DT", "plotly", "ggplot2", "shinyjs", "shinyWidgets", "dplyr", "jsonlite", "rhandsontable", "withr")) skip_if_not_installed(p)
  skip_if(!nzchar(shiny_app_dir) || !dir.exists(file.path(shiny_app_dir, "server_modules")), "Shiny app directory not found")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny); library(DT); library(plotly); library(ggplot2); library(shinyjs); library(dplyr); library(rhandsontable)
    library(shinyWidgets)
  }))
  env <- new.env()
  for (f in c("utils/units.R", "utils/general_helpers.R", "utils/input_help.R", "utils/report_pdf.R", "utils/report_module.R",
              "utils/project_report.R", "utils/doe_design_export.R", "utils/settings_utils.R", "server_modules/doe_analysis_helpers.R")) {
    fp <- file.path(shiny_app_dir, f)
    if (file.exists(fp)) tryCatch(source(fp, local = env), error = function(e) NULL)
  }
  for (m in modules) source(file.path(shiny_app_dir, "server_modules", paste0(m, "_server.R")), local = env)
  env
}
umd_i18n <- structure(list(t = function(key) key, get_translation_language = function() "en",
                           set_translation_language = function(lang) invisible(NULL)), class = "Translator")
# Module server with its extra arguments baked in and the session's display units / report-hook registry set up
# BEFORE the module body runs (as app.R does); testServer() then evaluates the test code in the module's frame.
umd_bind <- function(fun, ..., units = list(P = "psi", T = "F")) {
  extra <- list(...)
  for (nm in names(extra)) formals(fun)[nm] <- list(extra[[nm]])
  formals(fun)[".units"] <- list(units)
  body(fun) <- as.call(c(as.name("{"),
                         quote(session$userData$units <- shiny::reactiveVal(.units)),
                         quote(session$userData$report_hooks <- new.env()),
                         as.list(body(fun))[-1]))
  fun
}
umd_quiet <- function(expr) { out <- NULL; utils::capture.output(out <- suppressWarnings(suppressMessages(expr))); out }
umd_hook_pdf <- function(hooks, id) {
  expect_true(exists(id, envir = hooks, inherits = FALSE))
  h <- get(id, envir = hooks)
  expect_true(isTRUE(h$available()))
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)
  h$fn(f)
  expect_true(file.exists(f) && file.size(f) > 3000)
  expect_identical(readBin(f, "raw", 4), charToRaw("%PDF"))
  invisible(h)
}

test_that("DOE Design registers its report hook; it writes the design PDF once a design exists", {
  env <- umd_env("doe_design")
  withr::local_dir(shiny_app_dir)
  doe_rv <- shiny::reactiveValues(saved_designs = list())
  srv <- umd_bind(env$doe_design_server, defaults = list(design_type = "bbd", factors = 3, cpts = 0, randomize = TRUE),
                  i18n = umd_i18n, tablang = function() list(), doe_rv = doe_rv)
  umd_quiet(shiny::testServer(srv, {
    hooks <- session$userData$report_hooks
    expect_true(exists("doe_design", envir = hooks, inherits = FALSE))
    expect_false(isTRUE(get("doe_design", envir = hooks)$available()))
    session$setInputs(design_type = "frfd", factors = 3, cpts = 0, frfd_p = 1, frfd_aliasing = "default", randomize = FALSE,
                      factor_name_1 = "P_bar", factor_name_2 = "T_degC", factor_name_3 = "F",
                      factor_min_1 = 100, factor_max_1 = 300, factor_min_2 = 35, factor_max_2 = 65,
                      factor_min_3 = 2, factor_max_3 = 4, htc_enable = FALSE)
    session$setInputs(calculate = 1)
    d <- design_results$design_data
    expect_equal(nrow(d), 4)
    # factor values are the user's own (no unit conversion with psi / degF preferences)
    expect_equal(sort(unique(d$A_P_bar)), c(100, 300))
    expect_equal(sort(unique(d$B_T_degC)), c(35, 65))
    expect_identical(get("doe_design", envir = hooks)$title, "DOE Design")
    umd_hook_pdf(hooks, "doe_design")
  }))
})

test_that("DOE Analysis registers its report hook for RSM and mixture results", {
  env <- umd_env("doe_analysis")
  withr::local_dir(shiny_app_dir)
  doe_rv <- shiny::reactiveValues(saved_designs = list(), saved_analyses = list())
  srv <- umd_bind(env$doe_analysis_server, defaults = list(mod_order = 2, trim_method = "none"),
                  i18n = umd_i18n, tablang = function() list(), doe_rv = doe_rv)
  d <- doex[["ccd3"]][["data"]]
  mix <- umd_quiet(doe_mixture(c("EtOH", "Water", "Acetone"), type = "simplex_centroid", augment = "axial", randomize = FALSE))
  dm <- mix$doe[[1]]
  dm$Yield <- 10 * dm$A_EtOH + 6 * dm$B_Water + 4 * dm$C_Acetone + 8 * dm$A_EtOH * dm$B_Water
  umd_quiet(shiny::testServer(srv, {
    hooks <- session$userData$report_hooks
    expect_true(exists("doe_analysis", envir = hooks, inherits = FALSE))
    expect_false(isTRUE(get("doe_analysis", envir = hooks)$available()))
    analysis_results$input_data <- d
    session$setInputs(analysis_mode = "rsm", response_var = "ExtYield", time_var = "Actual_Order", mod_order = "2", p_cutoff = 0.1,
                      trim_method = "none", ss_type = "I", boxcox = "off", block_col = "auto")
    session$setInputs(analyze = 1)
    expect_false(is.null(analysis_results$analysis_result))
    umd_hook_pdf(hooks, "doe_analysis")
    # Mixture mode: the hook reports the mixture analysis
    analysis_results$input_data <- dm
    session$setInputs(analysis_mode = "mixture", mix_components = c("A_EtOH", "B_Water", "C_Acetone"),
                      mix_response = "Yield", mix_model = "auto", mix_goal = "max")
    session$setInputs(analyze = 2)
    expect_false(is.null(doea_special$state$mix))
    umd_hook_pdf(hooks, "doe_analysis")
  }))
})

test_that("Desirability Function registers its report hook; it writes the report after a run", {
  env <- umd_env("doe_desir")
  withr::local_dir(shiny_app_dir)
  doe_rv <- shiny::reactiveValues(saved_designs = list(), saved_analyses = list())
  srv <- umd_bind(env$doe_desir_server, defaults = list(dtype = "uncoded", modbase = "final", optmet = "optim", kmed = "NA",
                                                        spts_random = 6, spts_data = 2, use_default_ranges = TRUE),
                  i18n = umd_i18n, tablang = function() list(), doe_rv = doe_rv)
  mods <- load_internal("doe_lst1")
  setups <- lapply(mods, function(a) {
    a$metadata <- list(parameters = list(response_var = a$results$final$Misc$Response), input_data = a$results$initial$Orig_Data)
    a
  })
  names(setups) <- vapply(mods, function(a) a$results$final$Misc$Response, character(1))
  lims <- list(c(0, 150), c(0, 65), c(1, 7))
  umd_quiet(shiny::testServer(srv, {
    hooks <- session$userData$report_hooks
    expect_true(exists("doe_desir", envir = hooks, inherits = FALSE))
    expect_false(isTRUE(get("doe_desir", envir = hooks)$available()))
    desir_data$loaded_setups_data <- setups
    for (i in 1:3) {
      args <- list(lims[[i]][1], lims[[i]][2], "max", 1, 1)
      names(args) <- paste0(c("lower_", "upper_", "obj_", "weight1_", "importance_"), i)
      do.call(session$setInputs, args)
    }
    session$setInputs(use_default_ranges = TRUE, kmed = "NA", spts_random = 6, spts_data = 2, optmet = "optim",
                      dtype = "uncoded", modbase = "final")
    session$setInputs(calculate = 1)
    expect_false(is.null(desir_data$desir_result))
    umd_hook_pdf(hooks, "doe_desir")
  }))
})
