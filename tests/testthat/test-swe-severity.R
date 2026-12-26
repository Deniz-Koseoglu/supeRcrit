#Tests for the hydrothermal severity factor: swe_severity, swe_severity_profile, swe_temperature_profile, swe_isoseverity

test_that("swe_severity reproduces the published isothermal and two-stage log R0 values...", {
  #Lee, Jameel & Venditti (2010), BioResources 5(3):1496, eqs. 1-2 and Table 1:
  #150 degC/60 min -> 3.25; 160 degC/30 min -> 3.24; 170 degC/60 min -> 3.84; 150/60 + 170/60 -> 3.94
  s <- swe_severity(T_C = c(150, 160, 170), t = c(60, 30, 60))
  expect_equal(round(s$logR0, 2), c(3.25, 3.24, 3.84))
  expect_equal(s$R0, s$t*exp((s$T_C - 100)/14.75))
  two <- swe_severity_profile(data.frame(time = c(0, 60, 60, 120), T = c(150, 150, 170, 170)))
  expect_equal(round(two$logR0, 2), 3.94)
  expect_equal(two$R0, s$R0[1] + s$R0[3], tolerance = 1e-12)
  #At the reference temperature R0 equals the time, whatever omega
  expect_equal(swe_severity(100, 45, omega = 10)$R0, 45)
  expect_equal(swe_severity(100, 45)$t_equiv, 45)
})

test_that("swe_severity reproduces Alonso-Riano et al. (2023) and integrates their laboratory profile...", {
  #Alonso-Riano et al. (2023), Ind. Crops Prod. 191:115927, Sec. 3.2, eq. 4 (isothermal stage):
  #174 degC / 45 min -> 3.83 (laboratory), 171 degC / 22 min -> 3.43 (pilot)
  s <- swe_severity(c(174, 171), c(45, 22))
  expect_equal(round(s$logR0, 2), c(3.83, 3.43))
  expect_lt(max(abs(s$logR0 - c(3.832, 3.433))), 1e-3)
  #Eq. (5) inputs: 100 -> 174 degC in 9.04 min, 45 min hold, 174 -> 100 degC in 61.87 min (linear segments)
  p <- swe_severity_profile(c(0, 9.04, 54.04, 115.91), c(100, 174, 174, 100))
  expect_lt(abs(p$logR0 - 3.950), 1e-3)
  expect_equal(p$duration, 115.91)
  expect_lt(abs(p$t_equiv - 59.04), 0.01)
  r <- swe_severity(174, 45, t_heat = 9.04, t_cool = 61.87, T_start = 100, T_end = 100)
  expect_equal(p$R0, r$R0, tolerance = 1e-10)
  expect_equal(round(c(r$R0_heat, r$R0_hold, r$R0_cool)/r$R0, 2), c(0.03, 0.76, 0.21))
  #The paper's three-stage value of 7.47 is impossible: even 177 degC (174 + 3) for the whole 115.91 min gives 4.33
  expect_lt(swe_severity(177, 115.91)$logR0, 4.34)
})

test_that("combined severity is log R0 minus pH...", {
  s <- swe_severity(c(160, 180), 30, pH = c(4.2, 3.8))
  expect_equal(s$CS, s$logR0 - c(4.2, 3.8))
  expect_false("CS" %in% names(swe_severity(160, 30)))
  p <- swe_severity_profile(c(0, 30), c(160, 160), pH = 4)
  expect_equal(p$CS, p$logR0 - 4)
  expect_true(is.na(swe_severity_profile(c(0, 30), c(160, 160))$CS))
})

test_that("ramps are integrated exactly and match the profile integration...", {
  #Linear ramp: closed form vs numerical quadrature
  num <- stats::integrate(function(s) exp((25 + (160 - 25)*s/20 - 100)/14.75), 0, 20, rel.tol = 1e-12)$value
  s <- swe_severity(160, 30, t_heat = 20, t_cool = 10, T_start = 25, T_end = 40)
  expect_equal(s$R0_heat, num, tolerance = 1e-9)
  expect_equal(s$R0, s$R0_heat + s$R0_hold + s$R0_cool)
  expect_gt(s$t_equiv, 30)
  expect_equal(s$t_equiv*exp((160 - 100)/14.75), s$R0)
  #The same linear profile built explicitly gives the same severity (method "linear" is exact for it)
  prof <- swe_temperature_profile(160, 30, T_start = 25, T_end = 40, t_heat = 20, t_cool = 10, n = 5)
  expect_equal(swe_severity_profile(prof)$R0, s$R0, tolerance = 1e-10)
  expect_equal(range(prof$t), c(0, 60))
  expect_equal(unique(prof$phase), c("heat-up", "hold", "cool-down"))
  #The trapezoidal rule converges to the same value from above (convex integrand)
  fine <- swe_temperature_profile(160, 30, T_start = 25, T_end = 40, t_heat = 20, t_cool = 10, n = 400)
  tz <- swe_severity_profile(fine, method = "trapezoid")$R0
  expect_gt(tz, s$R0)
  expect_equal(tz, s$R0, tolerance = 1e-4)
  #First-order ramps: numerical integral vs a finely sampled profile; it ends within tol of the set-point
  f1 <- swe_severity(160, 30, t_heat = 20, t_cool = 10, ramp = "first_order", tol = 1)
  pf <- swe_temperature_profile(160, 30, t_heat = 20, t_cool = 10, ramp = "first_order", tol = 1, n = 2000)
  expect_equal(swe_severity_profile(pf)$R0, f1$R0, tolerance = 1e-5)
  expect_equal(pf$T_C[pf$phase == "heat-up"][2000], 159)
  #A first-order heat-up spends longer near the set-point than a linear one: more severity
  expect_gt(f1$R0_heat, swe_severity(160, 30, t_heat = 20)$R0_heat)
})

test_that("swe_severity_profile handles units, missing rows, the hold temperature and bad input...", {
  p_min <- swe_severity_profile(c(0, 10, 40, 50), c(25, 160, 160, 60))
  p_s <- swe_severity_profile(c(0, 10, 40, 50)*60, c(25, 160, 160, 60), time_unit = "s")
  expect_equal(p_s$R0, p_min$R0)
  expect_equal(p_min$T_hold, 160)
  expect_equal(p_min$duration, 50)
  expect_equal(nrow(p_min$profile), 4)
  expect_equal(p_min$profile$R0_cum[4], p_min$R0)
  expect_equal(swe_severity_profile(c(0, 10, 40, 50), c(25, 160, 160, 60), T_hold = 150)$t_equiv,
               p_min$R0/exp(50/14.75))
  expect_warning(p_na <- swe_severity_profile(data.frame(t = c(0, 10, NA, 40, 50), T = c(25, 160, 160, 160, 60))), "dropped")
  expect_equal(p_na$R0, p_min$R0)
  expect_error(swe_severity_profile(c(0, 20, 10), c(100, 150, 150)), "non-decreasing")
  expect_error(swe_severity_profile(0, 100), "two")
  expect_error(swe_severity_profile(c(0, 10), c(100, 150), omega = 0), "omega")
})

test_that("swe_severity validates its arguments...", {
  expect_error(swe_severity(150, -1), "non-negative")
  expect_error(swe_severity("150", 10), "T_C")
  expect_error(swe_severity(150, 10, omega = -14.75), "omega")
  expect_error(swe_severity(150, 10, t_heat = -5), "t_heat")
  expect_error(swe_severity(150, 10, pH = c(4, 5, 6)), "pH")
  expect_equal(swe_severity(150, 0)$logR0, -Inf)
  expect_equal(nrow(swe_severity(c(120, 140, 160), 30)), 3)
})

test_that("iso-severity times reproduce the target severity, with and without ramps...", {
  iso <- swe_isoseverity(c(3, 3.5), T_C = c(120, 160, 200))
  expect_equal(nrow(iso), 6)
  back <- swe_severity(iso$T_C, iso$t)
  expect_equal(back$logR0, iso$logR0, tolerance = 1e-12)
  #Higher temperature -> shorter time for the same severity
  expect_true(all(diff(iso$t[iso$logR0 == 3]) < 0))
  isr <- swe_isoseverity(3.5, T_C = c(150, 170), t_heat = 20, t_cool = 10)
  back_r <- swe_severity(isr$T_C, isr$t, t_heat = 20, t_cool = 10)
  expect_equal(back_r$logR0, c(3.5, 3.5), tolerance = 1e-12)
  #A target below the severity of the ramps alone is unreachable
  expect_true(is.na(swe_isoseverity(1, 250, t_heat = 30)$t))
  expect_error(swe_isoseverity(numeric(0), 150), "logR0")
})

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#App integration: SWE Temperature Window module (severity of the optimum, iso-severity lines, logged
#profiles, solubility vs temperature, fit, exports). Server-level only (shiny::testServer, no browser).
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
test_that("the SWE Temperature Window module reports severity and solubility vs temperature...", {
  for (p in c("shiny", "DT", "plotly", "ggplot2", "rhandsontable", "jsonlite")) skip_if_not_installed(p)
  app_dir <- if (exists("shiny_app_dir") && nzchar(shiny_app_dir)) shiny_app_dir else system.file("shiny-app", package = "supeRcrit")
  srv_file <- file.path(app_dir, "server_modules", "swe_window_server.R")
  skip_if(!file.exists(srv_file) || !any(grepl("sev_res", readLines(srv_file, warn = FALSE), fixed = TRUE)),
          "The installed app predates the severity / solubility tools")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny); library(DT); library(plotly); library(ggplot2); library(rhandsontable) }))
  env <- new.env()
  for (f in c("utils/general_helpers.R", "utils/kinetic_helpers.R", "utils/input_help.R", "utils/report_pdf.R",
              "utils/report_module.R"))
    source(file.path(app_dir, f), local = env)
  source(srv_file, local = env)
  srv <- get("swe_window_server", envir = env)
  #Record the input updates the module sends to the browser (examples set the fit options and solubility inputs)
  upd <- new.env()
  for (fn in c("updateRadioButtons", "updateNumericInput")) local({
    f0 <- get(fn, envir = asNamespace("shiny"))
    assign(fn, function(session, inputId, ...) { assign(inputId, list(...), envir = upd); invisible(f0(session, inputId, ...)) },
           envir = env)
  })
  has_examples <- exists(".sww_sev_example", envir = env)
  mock_i18n <- structure(list(t = function(x) x, get_translation_language = function() "en",
                              set_translation_language = function(l) invisible(NULL)), class = "Translator")
  app <- function(id) shiny::moduleServer(id, function(input, output, session) {
    session$userData$project_hooks <- new.env(); session$userData$report_hooks <- new.env()
    srv(input, output, session, defaults = list(), i18n = mock_i18n, tablang = shiny::reactive(list()))
  })
  prof_csv <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(time = c(0, 60, 60, 120), T = c(150, 150, 170, 170)), prof_csv, row.names = FALSE)
  shiny::testServer(app, args = list(id = "swe_window"), {
    st <- session$returned; rv <- st$rv
    #Operating window from manual Arrhenius constants (the documented example)
    session$setInputs(k_source = "manual", k1_A = 2e5, k1_Ea = 50, k2_A = 5e4, k2_Ea = 55, kd_A = 1e9, kd_Ea = 90,
                      f_win = 0.6, c0_win = 10, T_min = 100, T_max = 250, t_min = 0, t_max = 120, nT = 31, nt = 31,
                      max_degraded = 100, bp_model = "zero", bp_name = "HMF", bp_limit = 0.01, bp_A = 1e10, bp_Ea = 110,
                      mode = "parallel", water_P_mode = "sat", sev_iso_show = TRUE, sev_iso_levels = "")
    session$setInputs(run_window = 1)
    b <- rv$win$best
    expect_false(is.null(b))
    #Severity of the optimum (isothermal) and iso-severity lines through the window
    expect_equal(st$sev_opt()$logR0, swe_severity(b$T_C, b$t)$logR0)
    iso <- st$iso_df()
    expect_false(is.null(iso))
    ok <- is.finite(iso$t)
    expect_equal(swe_severity(iso$T_C[ok], iso$t[ok])$logR0, iso$logR0[ok], tolerance = 1e-10)
    expect_s3_class(output$win_plot, "json")
    #Ramps and pH: severity of the optimum includes heat-up / cool-down; combined severity
    session$setInputs(sev_ramps = TRUE, sev_ramp_shape = "linear", sev_t_heat = 20, sev_t_cool = 10, sev_T_start = 25,
                      sev_T_end = 40, sev_pH = 4, sev_T_ref = 100, sev_omega = 14.75)
    ref <- swe_severity(b$T_C, b$t, pH = 4, t_heat = 20, t_cool = 10, T_start = 25, T_end = 40)
    expect_equal(st$sev_opt()$logR0, ref$logR0)
    expect_equal(st$sev_opt()$CS, ref$logR0 - 4)
    s <- st$sev_res()
    expect_true(s$ok); expect_equal(s$source, "window"); expect_equal(s$t_equiv, ref$t_equiv)
    expect_gt(nrow(st$sev_table_df()), 8)
    expect_s3_class(output$sev_plot, "json")
    #A logged profile replaces the window optimum (two-stage example of Lee et al. 2010: log R0 = 3.94)
    session$setInputs(sev_time_unit = "min",
                      sev_upload = data.frame(name = "prof.csv", size = file.size(prof_csv), type = "text/csv", datapath = prof_csv))
    s <- st$sev_res()
    expect_equal(s$source, "profile"); expect_equal(round(s$logR0, 2), 3.94)
    session$setInputs(run_severity = 1)
    #Solubility vs temperature (chrysene, Miller) with the minimum water-to-feed ratio
    session$setInputs(sol_model = "miller", sol_class = "neutral", sol_S0 = 6.3e-10, sol_S0_unit = "x", sol_M = 228.29,
                      sol_T0 = 25, sol_C = 15, sol_loading = 5, sol_T_min = 25, sol_T_max = 225, sol_n = 41, sol_P_mode = "sat")
    session$setInputs(run_solubility = 1)
    tab <- rv$sol$tab
    expect_equal(nrow(tab), 41)
    direct <- swe_water_solubility(seq(25, 225, length.out = 41), x0 = 6.3e-10, M = 228.29, loading = 5, warn = FALSE)
    expect_equal(tab$x, direct$x); expect_equal(tab$SF_min, direct$SF_min)
    expect_equal(nrow(st$sol_table_df()), 41)
    expect_s3_class(output$sol_plot, "json")
    #Fit C to "measured" points generated with C = 12
    xx <- swe_water_solubility(c(100, 150, 200), x0 = 6.3e-10, C = 12, warn = FALSE)$x
    st$sol_points(data.frame(T_C = c(100, 150, 200), S = xx))
    session$setInputs(sol_fit_x0 = FALSE, sol_fit = 1)
    expect_equal(rv$sol_fit$C, 12, tolerance = 1e-8)
    expect_equal(rv$sol$args$C, 12, tolerance = 1e-8)
    #Applicability notes reach the module (ionisable acid with the Miller form)
    session$setInputs(sol_class = "acid", run_solubility = 2)
    expect_true("ionisable" %in% names(attr(rv$sol$tab, "applicability")))
    if (has_examples) {
      #Example log of Alonso-Riano et al. (2023), laboratory scale: log R0 = 3.95 (hold alone 3.83), source notice shown
      session$setInputs(sev_load_example = 1)
      expect_equal(st$sev_profile()$T_C, c(100, 174, 174, 100))
      s <- st$sev_res()
      expect_equal(s$source, "profile"); expect_lt(abs(s$logR0 - 3.950), 1e-3)
      expect_match(st$sev_note(), "Alonso-Ria", fixed = TRUE)
      expect_equal(upd$sev_time_unit$selected, "min")
      #Solubility examples load measured points (Srinivas et al. 2010, protocatechuic acid, g per kg water) and their source
      session$setInputs(sol_example = "protocatechuic", sol_load_example = 1)
      expect_equal(st$sol_points()$S, c(44.3, 95.3, 175, 305, 773, 1180))
      expect_equal(upd$sol_S0_unit$selected, "gkg"); expect_equal(upd$sol_S0$value, 29.4); expect_equal(upd$sol_C$value, 11)
      expect_match(st$sol_ex_src(), "Srinivas", fixed = TRUE)
      #(set the inputs as the browser would after the example's updates)
      session$setInputs(sol_model = "srinivas", sol_class = "phenolic", sol_state = "solid", sol_S0_unit = "gkg", sol_S0 = 29.4,
                        sol_M = 154.12, sol_T0 = 25.6, sol_C = 11, sol_T_min = 25.6, sol_T_max = 142.7, sol_fit_x0 = FALSE)
      #The published C = 11 carries the between-compound spread note; a fitted C does not
      session$setInputs(run_solubility = 3)
      expect_true("srinivas_spread" %in% names(attr(rv$sol$tab, "applicability")))
      session$setInputs(sol_fit = 2)
      expect_lt(abs(rv$sol_fit$C - 6.50), 0.02)
      expect_false("srinivas_spread" %in% names(attr(rv$sol$tab, "applicability")))
      expect_equal(rv$sol$args$unit, "gkg")
      #A liquid solute sets C = 0 and gets the liquid-solute note
      session$setInputs(sol_state = "liquid")
      expect_equal(upd$sol_C$value, 0)
      session$setInputs(sol_C = 0, run_solubility = 4)
      expect_true("liquid_solute" %in% names(attr(rv$sol$tab, "applicability")))
      #Chrysene has no measured table: no points (loading clears the old results; recalculate for the exports below)
      session$setInputs(sol_example = "chrysene", sol_load_example = 2)
      expect_true(all(is.na(st$sol_points()$S)))
      expect_null(rv$sol)
      session$setInputs(sol_model = "miller", sol_class = "neutral", sol_state = "solid", sol_S0_unit = "x", sol_S0 = 6.3e-10,
                        sol_M = 228.29, sol_T0 = 25, sol_C = 15, sol_T_min = 25, sol_T_max = 225, run_solubility = 5)
      expect_equal(nrow(st$sol_table_df()), 41)
      expect_match(st$sol_ex_src(), "Chrysene", fixed = TRUE)
      #Curve examples set the fit options of their source model: fitted f and kd for kim; f = 0.24 and kd = 0 for Duba (2015)
      session$setInputs(example_set = "kim", load_example = 1)
      expect_equal(upd$f_mode$selected, "fit"); expect_equal(upd$kd_mode$selected, "fit")
      session$setInputs(example_set = "duba1", load_example = 2)
      expect_equal(upd$f_mode$selected, "fixed"); expect_equal(upd$f_value$value, 0.24)
      expect_equal(upd$kd_mode$selected, "fixed"); expect_equal(upd$kd_value$value, 0)
      expect_equal(rv$ex_pub$tab$k1, c(0.0154, 0.0163, 0.0334))
      session$setInputs(c0 = 77, f_mode = "fixed", f_value = 0.24, kd_mode = "fixed", kd_value = 0, mode = "parallel", nstart = 10)
      session$setInputs(run_fit = 1)
      expect_equal(rv$fit_tab$f, rep(0.24, 3)); expect_equal(rv$fit_tab$kd, rep(0, 3))
      expect_equal(nrow(st$pub_table_df()), 3)
    }
    #Exports
    f_csv <- output$export_csv
    txt <- readLines(f_csv, warn = FALSE, encoding = "UTF-8")
    expect_true(any(grepl("Solubility vs Temperature", txt, fixed = TRUE)))
    expect_true(any(grepl("Severity Summary", txt, fixed = TRUE)))
    if (has_examples) expect_true(any(grepl("Published parameters of the example", txt, fixed = TRUE)))
    expect_gt(file.size(output$export_pdf), 5000)
    #Reset clears the new results and tables
    session$setInputs(reset = 1)
    expect_null(rv$sol); expect_null(rv$sol_fit)
    expect_true(all(is.na(st$sev_profile()$t)))
    if (has_examples) { expect_null(rv$ex_pub); expect_null(st$sol_ex_src()); expect_null(st$sev_ex_src()) }
  })
})
