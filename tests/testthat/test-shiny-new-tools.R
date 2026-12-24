# testServer coverage for the app tools built on the newer package functions:
#   * SFE Auxiliary Tools -> "Fit Solubility Data"  (solub_corr_compare / solub_corr_predict / solub_calibrate)
#   * Kinetic Auxiliary Tools -> "Subcritical Water Properties"  (water_props / water_props_plot)
#   * Process Simulation -> Phase Behaviour -> "Separator Train"  (gceos_separator_train / gceos_separator_scan)
# Each server is sourced from inst/shiny-app with the helpers it needs and driven through shiny::testServer
# (the legacy (input, output, session, ...) modules are wrapped in moduleServer).

.nt_env <- function(extra_utils = character(0)) {
  for (p in c("shiny", "DT", "plotly", "ggplot2", "shinyjs", "shinyhelper", "gridExtra"))
    skip_if_not_installed(p)
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny); library(DT); library(plotly); library(ggplot2); library(shinyjs); library(shinyhelper)
  }))
  env <- new.env(parent = globalenv())
  for (f in c("utils/general_helpers.R", "utils/input_help.R", "utils/report_pdf.R", "utils/report_module.R",
              "utils/units.R", "utils/kinetic_helpers.R", "utils/project_report.R", extra_utils))
    source(file.path(shiny_app_dir, f), local = env)
  env
}
# Bind the module's extra arguments as defaults so moduleServer() calls the legacy server function itself:
# testServer() then evaluates the test expression in that function's frame (its locals are visible).
.nt_module <- function(env, fun, args) {
  f <- get(fun, envir = env)
  for (nm in names(args)) formals(f)[[nm]] <- args[[nm]]
  function(id) shiny::moduleServer(id, f)
}
.nt_file_ok <- function(path) is.character(path) && length(path) == 1 && file.exists(path) && file.info(path)$size > 200

test_that("Fit Solubility Data: pasted data, source-data compound, CSP calibration and exports", {
  skip_on_cran()
  env <- .nt_env()
  source(file.path(shiny_app_dir, "server_modules/sfe_aux_tool_server.R"), local = env)
  mod <- .nt_module(env, "auxiliary_tools_server",
                    list(defaults = list(), i18n = create_mock_i18n(), tablang = shiny::reactive(list())))

  # pasted data: caffeine (Johannsen & Brunner) as deg C / bar / g per kg CO2, tab-separated with a header
  d <- solubility_source_data()
  cf <- d[which(tolower(d$matched_name) == "caffeine" & is.na(d$cosolvent) & is.finite(d$y) & grepl("Johannsen", d$source)), ]
  skip_if(nrow(cf) < 10, "caffeine source data not available")
  mw <- 194.19
  gkg <- cf$y * mw / ((1 - cf$y) * 44.01) * 1000
  txt <- paste(c("T (°C)\tP (bar)\tS (g/kg)", sprintf("%.2f\t%.1f\t%.6g", cf$T_K - 273.15, cf$P_bar, gkg)), collapse = "\n")

  shiny::testServer(mod, {
    session$setInputs(sfit_T_unit = "C", sfit_S_unit = "gkg", sfit_mw = mw, sfit_compound_name = "Caffeine")
    session$setInputs(sfit_text = txt)
    dd <- sfit_data()
    expect_equal(nrow(dd), nrow(cf))
    expect_equal(dd$y, cf$y, tolerance = 1e-5)                       # g/kg -> mole fraction round trip
    expect_equal(dd$T_K, cf$T_K, tolerance = 1e-6)
    session$setInputs(sfit_models = c("chrastil", "del_valle_aguilera", "adachi_lu", "mst", "bartle", "kumar_johnston"))
    session$setInputs(sfit_run = 1)
    cmp <- sfit_state$cmp
    expect_false(is.null(cmp))
    expect_setequal(cmp$table$model, c("chrastil", "del_valle_aguilera", "adachi_lu", "mst", "bartle", "kumar_johnston"))
    expect_true(all(is.finite(cmp$table$aard)))
    # (DT outputs need a real session's data-object registry, so their data builders are checked instead)
    expect_true(nzchar(output$sfit_iso_plot))
    expect_true(nzchar(output$sfit_parity_plot))
    rk <- .sfit_rank_df(); expect_equal(nrow(rk), 6)
    co <- .sfit_coef_df("mst"); expect_true(all(is.finite(co[[3]])))      # standard errors
    # prediction with range flags
    session$setInputs(sfit_coef_model = "chrastil", sfit_pred_T = 60, sfit_pred_P = 250, sfit_pred_run = 1)
    p <- sfit_state$pred
    expect_true(is.finite(p$y) && p$y > 0 && p$y < 0.01)
    expect_true(is.finite(p$g_per_kg))
    session$setInputs(sfit_pred_T = 150, sfit_pred_run = 2)
    expect_false(sfit_state$pred$in_range)
    expect_match(sfit_state$pred$flag, "T")

    # the same compound from the bundled source data (all sources)
    session$setInputs(sfit_src_compound = "Caffeine", sfit_src_cosolv = FALSE, sfit_src_source = "__all__")
    session$setInputs(sfit_src_load = 1)
    expect_identical(sfit_raw()$basis, "source")
    dd2 <- sfit_data()
    expect_gt(sum(dd2$valid), 20)
    session$setInputs(sfit_run = 2)
    expect_gt(sfit_state$cmp$table$n[1], 20)
    expect_true(all(is.finite(sfit_state$cmp$table$aard)))

    # calibration of CSP (caffeine is in the CSP database) on one mid-range anchor row
    expect_true("CAFFEINE" %in% csp_compounds()$jcosmo)
    dv <- dd2[dd2$valid & dd2$x_cs == 0, ]
    z <- cbind(scale(dv$T_K), scale(dv$P_bar)); ia <- dv$row[which.min(rowSums(z^2))]
    session$setInputs(sfit_cal_engine = "csp", sfit_cal_compound = "CAFFEINE", sfit_cal_rows = as.character(ia))
    session$setInputs(sfit_cal_run = 1)
    cs <- sfit_state$cal
    expect_false(is.null(cs))
    expect_identical(cs$cal$method, "shift")
    expect_equal(cs$tab$y_cal[cs$tab$anchor], cs$tab$y[cs$tab$anchor], tolerance = 1e-8)
    expect_true(is.finite(cs$before) && is.finite(cs$after))
    expect_true(nzchar(output$sfit_cal_plot))

    # exports
    expect_true(.nt_file_ok(output$export_csv))
    csv <- readLines(output$export_csv, encoding = "UTF-8")
    expect_true(any(grepl("Model Ranking", csv)) && any(grepl("Calibration Results", csv)))
    expect_true(.nt_file_ok(output$export_pdf))
  })
})

test_that("Kinetic Auxiliary Tools: subcritical water table, plot and exports", {
  skip_on_cran()
  env <- .nt_env()
  source(file.path(shiny_app_dir, "server_modules/kinetic_aux_tool_server.R"), local = env)
  mod <- .nt_module(env, "kinetic_aux_tool_server",
                    list(defaults = list(), i18n = create_mock_i18n(), tablang = shiny::reactive(list())))
  shiny::testServer(mod, {
    # saturated liquid, 25-300 degC
    session$setInputs(wp_tmin = 25, wp_tmax = 300, wp_tstep = 25, wp_pmode = "sat", wp_pres = 100)
    session$setInputs(wp_calc = 1)
    w <- wp_state$tab
    expect_equal(nrow(w), 12)
    expect_true(all(w$valid))
    expect_equal(w$eps_r[1], 78.41, tolerance = 0.005)
    expect_equal(w$equiv_solvent[w$T_C == 250], "ethanol")
    expect_s3_class(wp_state$plot, "ggplot")
    df <- .wp_df(FALSE); expect_equal(ncol(df), 11); expect_true(all(df$state == "liquid"))
    g <- .wp_translate_plot(wp_state$plot, wp_state$P); expect_s3_class(g, "ggplot")
    expect_true(.nt_file_ok(output$wp_export_csv))
    expect_true(.nt_file_ok(output$wp_export_plot))
    # fixed 50 bar: states above ~264 degC are steam and are flagged, not an error
    session$setInputs(wp_pmode = "fixed", wp_pres = 50, wp_tmax = 350, wp_calc = 2)
    w2 <- wp_state$tab
    expect_true(any(!w2$valid) && any(w2$valid))
    expect_true(all(is.na(w2$rho_kgm3[!w2$valid])))
    expect_true(any(.wp_df(FALSE)$state == "steam (below saturation pressure)"))
    # invalid range -> no new result
    session$setInputs(wp_tmin = 300, wp_tmax = 100, wp_calc = 3)
    expect_identical(wp_state$tab, w2)
  })
})

test_that("Phase Behaviour: separator train + first-separator scan on the Diaz limonene/linalool example, exports", {
  skip_on_cran()
  env <- .nt_env(c("utils/eos_seed_data_helpers.R", "utils/eos_phase_export.R"))
  source(file.path(shiny_app_dir, "server_modules/eos_phase_server.R"), local = env)
  seeds <- env$eos_seed_components()
  diaz <- Filter(function(s) identical(s$component$model, "diaz2005"), seeds)
  expect_length(diaz, 2)
  eos_rv <- shiny::reactiveValues(saved_components = diaz, seed_components = seeds)
  mod <- .nt_module(env, "eos_phase_server",
                    list(defaults = list(), i18n = create_mock_i18n(), tablang = shiny::reactive(list()), eos_rv = eos_rv))
  shiny::testServer(mod, {
    session$setInputs(solutes = c("1", "2"))
    expect_identical(resolve_model()$model, "diaz2005")
    session$setInputs(sep_z1 = 0.975, sep_z2 = 0.02, sep_z3 = 0.005, sep_mass = FALSE, sep_mw2 = 136.2, sep_mw3 = 154.4,
                      sep_model = "diaz2005", sep_flow = 100, sep_n = "2",
                      sep_P1 = 80, sep_T1 = 45, sep_P2 = 50, sep_T2 = 30)
    session$setInputs(sep_run = 1)
    r <- sep_state$res
    expect_false(is.null(r))
    dist <- r$distribution
    expect_equal(unname(rowSums(dist[, c("S1", "S2", "recycle")])), rep(1, 3), tolerance = 1e-8)
    rec <- stats::setNames(dist$S1, dist$component)
    expect_gt(rec[["Linalool"]], rec[["Limonene"]])                  # less volatile linalool drops out first
    expect_gt(dist$recycle[dist$component == "CO2"], 0.85)
    expect_equal(sum(r$stages[1, c("Limonene_wt_pct", "Linalool_wt_pct")]), 100, tolerance = 1e-8)
    # same numbers as a direct package call with the same components
    ref <- gceos_separator_train(sep_state$ctx$z, sep_state$ctx$comps, data.frame(P_bar = c(80, 50), T_C = c(45, 30)),
                                 flow = 100, model = "diaz2005")
    expect_equal(r$distribution$S1, ref$distribution$S1, tolerance = 1e-10)
    st <- .sep_stages_df(); expect_equal(nrow(st), 2)
    expect_equal(nrow(.sep_dist_df()), 3)
    expect_s3_class(.sep_dist_gg(), "ggplot")
    expect_true(nzchar(output$sep_dist_plot))
    # mass-basis feed (needs the molar masses) gives a different mole feed
    session$setInputs(sep_mass = TRUE, sep_run = 2)
    expect_lt(sep_state$ctx$z[["Limonene"]], 0.02 * 0.99)
    session$setInputs(sep_mass = FALSE, sep_run = 3)
    # first-separator pressure scan
    session$setInputs(sep_scan_from = 55, sep_scan_to = 85, sep_scan_n = 4, sep_scan_target = "Linalool", sep_scan_run = 1)
    sc <- sep_state$scan
    expect_equal(nrow(sc$data), 4)
    expect_true(all(diff(sc$data$recovery_S1_Limonene) < 0))       # recovery in S1 falls as its pressure rises
    expect_s3_class(.sep_scan_gg(), "ggplot")
    expect_true(nzchar(output$sep_scan_plot))
    # invalid feed (does not sum to 1) is rejected without clearing the results
    session$setInputs(sep_z1 = 0.5, sep_run = 4)
    expect_false(is.null(sep_state$res))
    # exports (separator only - no flash was run)
    expect_true(.nt_file_ok(output$export_csv))
    csv <- readLines(output$export_csv, encoding = "UTF-8")
    expect_true(any(grepl("Separators", csv)) && any(grepl("First-separator pressure scan", csv)))
    expect_true(.nt_file_ok(output$export_pdf))
  })
})
