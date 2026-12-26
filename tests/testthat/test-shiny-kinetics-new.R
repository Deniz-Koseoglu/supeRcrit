# Server-level tests (shiny::testServer) for the Kinetic Modeling modules Model Library (kin_lib),
# Scale-up (kin_scaleup) and SWE Temperature Window (swe_window). Fast checks only (< 30 s in total);
# the slow shrinking-core model is not exercised here.

for (p in c("shiny", "shinydashboard", "shinydashboardPlus", "DT", "plotly", "ggplot2", "rhandsontable",
            "shinyjs", "shinyhelper", "shiny.i18n", "jsonlite")) skip_if_not_installed(p)
skip_if(!nzchar(shiny_app_dir) || !dir.exists(file.path(shiny_app_dir, "server_modules")), "Shiny app directory not found")
skip_if(!file.exists(file.path(shiny_app_dir, "server_modules", "kin_lib_server.R")), "Kinetic modules not installed")

suppressPackageStartupMessages({
  library(shiny); library(shinydashboard); library(shinydashboardPlus); library(DT); library(plotly)
  library(ggplot2); library(rhandsontable); library(shinyjs); library(shinyhelper); library(shiny.i18n)
})

# ---- Shared harness ---------------------------------------------------------------------------------------
kt_env <- environment()
app_dir <- shiny_app_dir
for (f in c("utils/general_helpers.R", "utils/kinetic_helpers.R", "utils/input_help.R", "utils/report_pdf.R",
            "utils/report_module.R", "utils/project_file.R"))
  source(file.path(app_dir, f), local = kt_env)
default_settings <- jsonlite::read_json(file.path(app_dir, "config/default-settings.json"), simplifyVector = TRUE)
mock_i18n <- structure(list(t = function(x) x, get_translation_language = function() "en",
                            set_translation_language = function(l) invisible(NULL)), class = "Translator")
# JS-mode translator: static UI i18n$t() returns <span class="i18n"> tags, as in the running app.
real_i18n <- local({
  tr <- Translator$new(translation_json_path = file.path(app_dir, "www/i18n/translation.json"))
  tr$set_translation_language("en"); tr$use_js(); tr
})
load_module <- function(name) {
  source(file.path(app_dir, "ui_modules", paste0(name, "_ui.R")), local = kt_env)
  source(file.path(app_dir, "server_modules", paste0(name, "_server.R")), local = kt_env)
}
render_ui <- function(name, defaults = default_settings[[name]]) {
  ui <- get(paste0(name, "_ui"))(name, defaults, real_i18n)
  invisible(htmltools::renderTags(ui))
}
# testServer wrapper for the callModule-style servers. The server BODY is evaluated inside the moduleServer
# function so that testServer's expression can see the module's locals (rv, helper closures).
mod_app <- function(name, defaults = default_settings[[name]], xfer_curve = NULL) {
  srv <- get(paste0(name, "_server"))
  function(id) moduleServer(id, function(input, output, session) {
    session$userData$xfer <- reactiveValues(kinetic_curve = xfer_curve, doe_optimum = NULL, compound = NULL)
    session$userData$goto_tab <- function(tab) session$userData$last_goto <- tab
    session$userData$project_hooks <- new.env()
    i18n <- mock_i18n; tablang <- reactive(list())
    eval(body(srv))
  })
}

# ---- Model Library (kin_lib) ---------------------------------------------------------------------------------
test_that("kin_lib UI renders", {
  load_module("kin_lib")
  expect_no_error(render_ui("kin_lib"))
})

test_that("kin_lib compares models, estimates uncertainty, fits globally and predicts at new P/T", {
  load_module("kin_lib")
  testServer(mod_app("kin_lib"), {
    session$setInputs(example = "dimic", load_example_data = 1)
    expect_equal(nrow(rv$curve_cur), 9)
    session$setInputs(x_col = "time_min", y_col = "yield_percent", x_type = "time", cumulative = TRUE,
                      models = c("logistic", "esquivel", "zekovic", "pkm", "hot_ball"), rank_by = "aicc", dp_mm = 1,
                      nstart = 50, seed = 1, fix_yinf = FALSE)
    session$setInputs(calculate = 1)
    expect_false(is.null(rv$cmp))
    expect_setequal(rv$cmp$table$model, c("logistic", "esquivel", "zekovic", "pkm", "hot_ball"))
    expect_equal(sum(rv$cmp$table$weight), 1, tolerance = 1e-8)
    expect_equal(rv$cmp$best, "zekovic")
    expect_equal(nrow(ranking_df()), 5)
    expect_true(all(c("zekovic", "hot_ball") %in% names(kin_fits())))
    for (o in c("compare_plot", "ranking_table", "params_table", "best_badges")) expect_no_error(output[[o]])

    # Uncertainty: Hessian, then a small chunked bootstrap
    session$setInputs(unc_model = "zekovic", unc_method = "hessian", unc_level = 0.95, run_uncertainty = 1)
    expect_equal(rv$unc$method, "hessian")
    expect_equal(rv$unc$table$parameter, c("e_lim", "k"))
    expect_true(all(rv$unc$table$lower < rv$unc$table$estimate & rv$unc$table$upper > rv$unc$table$estimate))
    expect_equal(dim(rv$unc$corr), c(2, 2))
    session$setInputs(unc_method = "bootstrap", unc_n = 40, unc_seed = 1, run_uncertainty = 2)
    expect_equal(rv$unc$method, "bootstrap")
    expect_gte(rv$unc$n_success, 30)
    for (o in c("unc_table", "unc_flags", "corr_plot")) expect_no_error(output[[o]])

    # Global fit: three synthetic Zekovic curves sharing k
    set.seed(3); xs <- seq(0, 240, 20)
    syn <- lapply(c(A = 3, B = 5, C = 8), function(e)
      data.frame(x = xs, y = e * (1 - exp(-0.015 * xs)) + c(0, stats::rnorm(length(xs) - 1, 0, 0.02))))
    rv$gcurves <- stats::setNames(lapply(names(syn), function(n)
      list(label = n, dp = NA_real_, pres = c(A = 150, B = 250, C = 350)[[n]], temp = c(A = 40, B = 50, C = 60)[[n]],
           data = syn[[n]])), names(syn))
    session$setInputs(glob_model = "zekovic", glob_shared = "k", glob_scale = FALSE, run_global = 1)
    expect_false(is.null(rv$glob))
    expect_equal(rv$glob$shared[["k"]], 0.015, tolerance = 0.03)
    expect_equal(unname(rv$glob$pars$e_lim), c(3, 5, 8), tolerance = 0.03)
    expect_gt(rv$glob$sharing_test[["p_value"]], 0.01)
    expect_equal(nrow(glob_ftest_df()), 8)
    for (o in c("glob_plot", "glob_pars_table", "glob_ftest_verdict", "glob_ftest_table", "gc_list_table"))
      expect_no_error(output[[o]])

    # P/T model: multi-temperature SWE example, fill the run table by individual fits, predict at 150 degC
    session$setInputs(gc_example = "kim", gc_load_example = 1)
    expect_length(rv$gcurves, 4)
    session$setInputs(pt_model = "zekovic", pt_fill = 1)
    expect_equal(nrow(rv$pt_cur), 4)
    expect_true(all(is.finite(rv$pt_cur$k)))
    session$setInputs(pt_surface = "quadratic", pt_transform = "log", pt_new_pres = 50, pt_new_temp = 150,
                      pt_xmax = NA, run_pt = 1)
    expect_false(is.null(rv$pt))
    expect_equal(nrow(rv$pt$fit_stats), 2)
    expect_true(rv$pt$extrapolation$in_range)
    expect_equal(nrow(rv$pt$curves), 200)
    for (o in c("pt_plot", "pt_alerts", "pt_stats_table", "pt_pred_table")) expect_no_error(output[[o]])
    session$setInputs(pt_new_temp = 220, run_pt = 2)
    expect_false(rv$pt$extrapolation$in_range)
    expect_true(any(grepl("extrapolat", rv$pt_msgs)))

    # Exports
    f <- output$export_csv; expect_true(file.exists(f) && file.size(f) > 500)
    f <- output$export_pdf; expect_true(file.exists(f) && file.size(f) > 5000)

    # Project hook round-trip, then reset
    h <- session$userData$project_hooks$kin_lib
    x <- h$get()
    expect_equal(nrow(x$curve), 9); expect_length(x$gcurves, 4)
    session$setInputs(reset = 1)
    expect_null(rv$cmp); expect_length(rv$gcurves, 0)
    h$set(x)
    expect_equal(nrow(rv$curve_cur), 9); expect_length(rv$gcurves, 4)
  }, args = list(id = "kin_lib"))
})

test_that("kin_lib partition models: K_D validation example, S0 known, swex flows, regime examples, reset", {
  load_module("kin_lib")
  testServer(mod_app("kin_lib"), {
    # record the update*Input() messages of the module
    root <- session$rootScope(); msgs <- new.env(); msgs$l <- list()
    unlockBinding("sendInputMessage", root)
    root$sendInputMessage <- function(inputId, message) msgs$l[[length(msgs$l) + 1L]] <- list(id = inputId, msg = message)
    sent <- function(id, field = "value") {
      k <- which(vapply(msgs$l, function(s) s$id %in% c(id, session$ns(id)) && !is.null(s$msg[[field]]), TRUE))
      if (length(k)) msgs$l[[max(k)]]$msg[[field]] else NULL
    }
    session$setInputs(x_type = "time", cumulative = TRUE, seed = 1, nstart = 20, rank_by = "aicc", fix_yinf = FALSE,
                      part_gamma = 0, part_ys = NA, part_kd_form = "stepwise", part_fractions = "", part_s0 = NA)
    # kim120: K_D validation example (Kim and Lim 2020, Table 1: 62.2 +/- 2.6), S0 fixed at the measured content
    session$setInputs(example = "kim120", load_example_data = 1)
    expect_equal(names(rv$curve_cur), c("Time_min", "Yield_120C"))
    expect_equal(as.numeric(sent("part_s0")), 50027.4)
    session$setInputs(x_col = "Time_min", y_col = "Yield_120C", part_flow = as.numeric(sent("part_flow")), part_mass = 1,
                      part_s0 = 50027.4, models = c("kubatova", "zekovic"), calculate = 1)
    kd <- rv$cmp$fits$kubatova
    expect_equal(kd$pars[["K_D"]], 62.2, tolerance = 2.6 / 62.2)
    expect_equal(kd$fit_pars, "K_D")
    expect_true(any(grepl("S0 fixed at 50027.4", rv$cmp_msgs, fixed = TRUE)))
    # Clear empties the example's S0 known and fraction boundaries
    session$setInputs(clear_data = 1)
    expect_true(is.na(suppressWarnings(as.numeric(sent("part_s0")))))
    expect_equal(sent("part_fractions"), "")
    # swex kim in the Global Fit: per-curve mass flows (mL/min x water density) and masses; shared K_D with S0 known
    session$setInputs(gc_example = "kim", gc_load_example = 1)
    expect_equal(rv$reg_meta$flow[1], signif(1.5 * h2o_dens(temp = 120, pres = 50) / 1000, 5))
    expect_equal(rv$reg_meta$mass, rep(1, 4))
    session$setInputs(part_s0 = 50027.4, glob_model = "kubatova", glob_shared = "K_D", glob_scale = FALSE, run_global = 1)
    expect_length(rv$glob$estimates, 1)
    expect_true(all(rv$glob$pars$S0 == 50027.4))
    expect_true(any(grepl("S0 fixed at 50027.4", rv$glob_msgs, fixed = TRUE)))
    # Regime test: regenerated Jamaludin et al. (2021) curves are partition controlled; loading sets S0 known to the
    # published content (533.4 ug/g)
    session$setInputs(reg_example = "jamaludin2021", reg_load_example = 1)
    expect_length(rv$gcurves, 3)
    expect_equal(as.numeric(sent("part_s0")), 533.4)
    session$setInputs(part_s0 = NA, reg_model = "auto", reg_alpha = 0.05, reg_ratio_min = 2, reg_ratio_strong = 10,
                      reg_initial_frac = 0.4, reg_dead_volume = 0, run_regime = 1)
    expect_equal(rv$reg$verdict, "partition")
    # Reset restores the stepwise K_D form
    session$setInputs(reset = 1)
    expect_equal(sent("part_kd_form"), "stepwise")
    # P/T prediction from a pasted run table without stored curves or fraction boundaries: continuous form, with a note
    session$setInputs(pt_model = "kubatova", part_flow = 1.9, part_mass = 2, part_fractions = "", part_s0 = NA)
    rv$pt_cur <- data.frame(run = paste0("R", 1:4), pres = c(50, 50, 50, 100), temp = c(100, 120, 140, 120),
                            K_D = c(10, 20, 30, 25), S0 = 500)
    session$setInputs(pt_surface = "linear", pt_transform = "none", pt_new_pres = 50, pt_new_temp = 130, pt_xmax = 30, run_pt = 1)
    expect_true(any(grepl("uses the continuous form", rv$pt_msgs, fixed = TRUE)))
    expect_true(all(is.finite(rv$pt$curves$y)))
  }, args = list(id = "kin_lib"))
})

# ---- Scale-up (kin_scaleup) ---------------------------------------------------------------------------
# Needs (from the shared harness): load_module(), render_ui(), mod_app(), default_settings.
ksu_defaults <- default_settings[["kin_scaleup"]] %||% list(
  lab_geom = "V", lab_V = 0.129, lab_D = 0.037, lab_H = 0.12, lab_mass = 0.13, lab_bed_density = NULL,
  lab_dp_mm = 1, lab_porosity = 0.5, lab_particle_density = NULL, lab_solid_density = NULL, lab_flow = 0.4, lab_flow_unit = "kg/h",
  lab_time = 240, pres = 350, temp = 70, etoh_pct = 0, tgt_geom = "V", tgt_V = 100, tgt_HD = NULL,
  tgt_D = 0.4, tgt_H = 1.2, n_vessels = 2, tgt_mass = NULL, tgt_bed_density = NULL, pump_max = 600,
  target_time = NULL, criterion = "sf", solute_formula = "C57H104O6", D12 = NULL, mt_method = "wakao_kaguei",
  solubility = NULL)
ksu_inputs <- function(session, criterion = "sf", pump = 600) {
  session$setInputs(lab_geom = "V", lab_V = 0.129, lab_D = 0.037, lab_mass = 0.13, lab_dp_mm = 1, lab_porosity = 0.5,
                    lab_flow = 0.4, lab_flow_unit = "kg/h", lab_time = 240, pres = 350, temp = 70, etoh_pct = 0,
                    tgt_geom = "V", tgt_V = 100, n_vessels = 2, pump_max = pump, criterion = criterion,
                    solute_formula = "C57H104O6", mt_method = "wakao_kaguei")
}

test_that("kin_scaleup UI renders", {
  load_module("kin_scaleup")
  expect_no_error(render_ui("kin_scaleup", defaults = ksu_defaults))
})

test_that("kin_scaleup computes all criteria, pump warning, exports, COM hand-off and project hook", {
  load_module("kin_scaleup")
  testServer(mod_app("kin_scaleup", defaults = ksu_defaults), {
    session$setInputs(load_example = 1)            # loads the Dimic lab curve
    for (cr in c("sf", "residence", "velocity")) {
      ksu_inputs(session, criterion = cr)
      session$setInputs(calculate = match(cr, c("sf", "residence", "velocity")))
      r <- rv$res
      expect_false(is.null(r), info = cr)
      expect_equal(r$su$criterion, cr)
      expect_equal(nrow(r$su$summary), 4)
      expect_true(is.data.frame(r$mt) && nrow(r$mt) == 5)
      expect_equal(nrow(summary_df(r)), 30)  # 26 + 4 bed-hydraulics rows (downflow)
    }
    # S/F at 2 x 100 L needs ~620 kg/h > 600 kg/h pump -> pump warning
    ksu_inputs(session, criterion = "sf", pump = 600)
    session$setInputs(calculate = 10)
    r <- rv$res
    expect_true(any(grepl("pump capacity", r$su$warnings)))
    expect_true(pump_limited(r))
    expect_true("time_ind_pump_min" %in% names(r$su$curve))
    # Rendered outputs
    for (o in c("kpi_ui", "warnings_ui", "summary_table", "curve_info", "curve_plot", "fluid_table", "mt_table"))
      expect_no_error(output[[o]])
    # Send to Cost Analysis
    session$setInputs(send_to_com = 1)
    pl <- session$userData$xfer$kinetic_curve
    expect_equal(pl$source, "scaleup")
    expect_equal(session$userData$last_goto, "com_analysis")
    expect_true(all(pl$time_min > 0) && !is.unsorted(pl$time_min))
    expect_equal(pl$meta$mass_in, chosen_row(r)$mass_kg * 1000)
    expect_equal(pl$meta$flow, 600 / 2 * 1000 / 60)       # pump-limited per-vessel flow, g/min
    expect_equal(pl$meta$comode, "sfe")
    # Exports
    f <- output$export_csv; expect_true(file.exists(f) && file.size(f) > 200)
    f <- output$export_pdf; expect_true(file.exists(f) && file.size(f) > 1000)
    # Project hook round-trip
    h <- session$userData$project_hooks$kin_scaleup
    x <- h$get(); expect_equal(nrow(x$curve), 9)
    session$setInputs(clear_curve = 1); expect_null(rv$curve)
    h$set(x); expect_equal(nrow(rv$curve), 9)
  }, args = list(id = "kin_scaleup"))
})

test_that("kin_scaleup takes the curve from the Two-Site/BIC hand-off", {
  load_module("kin_scaleup")
  cv <- list(time_min = c(10, 20, 40, 80, 120), yield_pct = c(1, 2, 3.4, 4.6, 5), source = "tws", model = "tws",
             label = "Two-Site test", meta = list(pres = 300, temp = 45, mass_in = 200, flow = 10, comode = "sfe"),
             stamp = Sys.time())
  testServer(mod_app("kin_scaleup", defaults = ksu_defaults, xfer_curve = cv), {
    session$setInputs(use_xfer_curve = 1)
    session$setInputs(xfer_curve_all = 1)
    expect_equal(nrow(rv$curve), 6)                 # t = 0 anchor added
    expect_equal(rv$curve$yield[6], 5)
  }, args = list(id = "kin_scaleup"))
})

# ---- SWE Temperature Window (swe_window) ------------------------------------------------------------------
# Expects (from the shared harness / test setup): mod_app(), render_ui(), load_module(), default_settings.
sww_defaults <- function() {
  d <- default_settings[["swe_window"]]
  if (is.null(d)) d <- list(input_type = "manual", example_set = "duba1", temps = "120, 150, 180", c0 = NA, nstart = 40,
    mode = "parallel", kd_mode = "fit", kd_value = 0, f_mode = "fit", f_value = 0.5, k_source = "fit",
    k1_A = 2e5, k1_Ea = 50, k2_A = 5e4, k2_Ea = 55, kd_A = 1e9, kd_Ea = 90, f_win = 0.6, c0_win = 10,
    T_min = 100, T_max = 250, t_min = 0, t_max = 120, nT = 61, nt = 61, max_degraded = 100, bp_model = "zero",
    bp_name = "HMF", bp_limit = 0.01, bp_A = 1e10, bp_Ea = 110, bp_precursor = 1, bp_loss = FALSE,
    bp_loss_A = 1e8, bp_loss_Ea = 80, water_T = NA, water_P_mode = "sat", water_P = 50)
  d
}
sww_synthetic_csv <- function() {
  tt <- c(2, 5, 10, 15, 20, 30, 45, 60, 90, 120)
  R <- 8.314462618; ar <- function(A, Ea, T) A * exp(-Ea / (R * (T + 273.15)))
  df <- data.frame(Time_min = tt)
  for (T in c(120, 150, 180))
    df[[paste0("Yield_", T, "C")]] <- supeRcrit:::tws_deg_eq(tt, ar(2e5, 50000, T), ar(5e4, 55000, T), 0.6, ar(1e9, 90000, T), c0 = 10)
  f <- tempfile(fileext = ".csv"); utils::write.csv(df, f, row.names = FALSE); f
}

test_that("swe_window UI renders and the server fits, finds the window and exports", {
  load_module("swe_window")
  expect_no_error(render_ui("swe_window", defaults = sww_defaults()))
  csv <- sww_synthetic_csv()
  shiny::testServer(mod_app("swe_window", defaults = sww_defaults()), {
    st <- session$returned; curve_data <- st$curve_data; rv <- st$rv; water_df <- st$water_df
    session$setInputs(input_type = "upload", temps = "120, 150, 180", c0 = 10, nstart = 8, mode = "parallel",
      kd_mode = "fit", kd_value = 0, f_mode = "fit", f_value = 0.5, k_source = "fit", f_win = 0.6, c0_win = 10,
      T_min = 100, T_max = 250, t_min = 0, t_max = 120, nT = 31, nt = 31, max_degraded = 100, bp_model = "zero",
      bp_name = "HMF", bp_limit = 0.01, bp_A = 1e10, bp_Ea = 110, bp_precursor = 1, bp_loss = FALSE,
      bp_loss_A = 1e8, bp_loss_Ea = 80, water_T = NA, water_P_mode = "sat", water_P = 50,
      k1_A = 2e5, k1_Ea = 50, k2_A = 5e4, k2_Ea = 55, kd_A = 1e9, kd_Ea = 90)
    session$setInputs(upload = data.frame(name = "syn.csv", size = file.size(csv), type = "text/csv", datapath = csv))
    expect_equal(names(curve_data()), c("t", "120", "150", "180"))
    session$setInputs(run_fit = 1)
    expect_equal(nrow(rv$fit_tab), 3)
    expect_true(all(rv$fit_tab$r2 > 0.999))
    expect_equal(rv$arr$k1$Ea_kJ, 50, tolerance = 0.1)
    expect_true(!is.null(rv$arr$kd))
    session$setInputs(run_window = 1)
    b <- rv$win$best
    expect_false(is.null(b))
    expect_lte(b$byproduct, 0.01 + 1e-12)
    expect_false(is.null(rv$win))
    expect_s3_class(output$win_plot, "json")
    expect_s3_class(output$fit_plot, "json")
    expect_s3_class(output$arr_plot, "json")
    # manual Arrhenius constants reproduce the documented example optimum (135 degC / ~118 min)
    session$setInputs(k_source = "manual", nT = 61, nt = 61)
    session$setInputs(run_window = 2)
    expect_equal(rv$win$best$T_C, 135)
    wd <- water_df()
    expect_equal(nrow(wd), 11)
    expect_match(wd[[2]][nrow(wd)], "OK")
    f_csv <- output$export_csv; expect_gt(file.size(f_csv), 1000)
    f_pdf <- output$export_pdf; expect_gt(file.size(f_pdf), 5000)
    if (nzchar(Sys.getenv("SWW_KEEP_PDF"))) file.copy(f_pdf, Sys.getenv("SWW_KEEP_PDF"), overwrite = TRUE)
    # project hook round trip (curves restored, results cleared)
    hk <- session$userData$project_hooks$swe_window
    saved <- hk$get()
    expect_equal(ncol(saved$curves), 4)
    session$setInputs(clear_data = 1)
    expect_true(all(is.na(curve_data()[[2]])))
    hk$set(saved)
    expect_equal(curve_data(), saved$curves)
    expect_null(rv$fits)
  }, args = list(id = "swe_window"))
})

test_that("swe_window rejects fitting c0 and kd together in parallel mode and loads examples", {
  load_module("swe_window")
  shiny::testServer(mod_app("swe_window", defaults = sww_defaults()), {
    st <- session$returned; curve_data <- st$curve_data; rv <- st$rv
    session$setInputs(example_set = "duba1", temps = "120, 150, 180", mode = "parallel", kd_mode = "fit", f_mode = "fit",
                      c0 = NA, nstart = 10, input_type = "manual")
    session$setInputs(load_example = 1)
    expect_equal(names(curve_data())[-1], c("80", "100", "120"))
    session$setInputs(c0 = NA, run_fit = 1)       # c0 empty + kd fitted + parallel -> refused
    expect_null(rv$fits)
  }, args = list(id = "swe_window"))
})
