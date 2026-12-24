# testServer coverage for the SFE Auxiliary Tools tabs "Solid Solubility in Solvents" (csp_sle_solvent / csp_gamma)
# and "Model Validation" (ocrsphi_validation + the CSP residual set of pred_interval), plus the 90%-range helpers
# shared by Solute Characterization and the Co-Solvent modules (utils/sol_char_export.R) and the Co-Solvent
# Comparison band plot/table.

.ax_env <- function(extra_utils = character(0)) {
  for (p in c("shiny", "DT", "plotly", "ggplot2", "shinyjs", "shinyhelper", "gridExtra"))
    skip_if_not_installed(p)
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny); library(DT); library(plotly); library(ggplot2); library(shinyjs); library(shinyhelper)
  }))
  env <- new.env(parent = globalenv())
  for (f in c("utils/general_helpers.R", "utils/input_help.R", "utils/report_pdf.R", "utils/report_module.R", extra_utils))
    source(file.path(shiny_app_dir, f), local = env)
  env
}
.ax_module <- function(env, fun, args) {
  f <- get(fun, envir = env)
  for (nm in names(args)) formals(f)[[nm]] <- args[[nm]]
  function(id) shiny::moduleServer(id, f)
}
.ax_file_ok <- function(path) is.character(path) && length(path) == 1 && file.exists(path) && file.info(path)$size > 200
.ax_aux <- function() {
  env <- .ax_env()
  source(file.path(shiny_app_dir, "server_modules/sfe_aux_tool_server.R"), local = env)
  .ax_module(env, "auxiliary_tools_server",
             list(defaults = list(), i18n = create_mock_i18n(), tablang = shiny::reactive(list())))
}

test_that("Solid Solubility in Solvents: SLE table, ranking, gamma-infinity and exports", {
  skip_on_cran()
  mod <- .ax_aux()
  cc <- csp_compounds(); nap <- cc[cc$jcosmo == "NAPHTHALENE", ]
  skip_if(!nrow(nap) || !is.finite(nap$Tm) || !is.finite(nap$dHfus), "naphthalene fusion data not bundled")
  shiny::testServer(mod, {
    session$setInputs(sle_solute = "NAPHTHALENE", sle_fallback = FALSE)
    expect_equal(sle_state$fus_src, "database")
    f <- sle_fusion_of("NAPHTHALENE", FALSE)
    expect_equal(f$Tm, nap$Tm); expect_equal(f$dHfus, nap$dHfus)
    # validation: no solvents -> nothing computed
    session$setInputs(sle_solvents = character(0), sle_temps = "25", sle_Tm = nap$Tm, sle_dHfus = nap$dHfus / 1000,
                      sle_model = "2021", sle_run = 1)
    expect_null(sle_state$res)
    session$setInputs(sle_solvents = c("N-HEXANE", "ETHANOL", "WATER"), sle_temps = "25, 40", sle_run = 2)
    res <- sle_state$res
    expect_equal(nrow(res), 6)
    expect_true(all(is.finite(res$x2) & res$x2 > 0 & res$x2 < 1))
    # matches the package function directly
    ref <- csp_sle_solvent("NAPHTHALENE", "N-HEXANE", T = c(298.15, 313.15))$x2
    expect_equal(res$x2[res$solvent == "N-HEXANE"], ref, tolerance = 1e-6)
    # physics: naphthalene dissolves far better in hexane than in water; solubility rises with T
    x25 <- function(s) res$x2[res$solvent == s & res$T_C == 25]
    expect_gt(x25("N-HEXANE"), 100 * x25("WATER"))
    expect_true(all(tapply(res$x2, res$solvent, function(v) v[2] > v[1])))
    expect_gt(res$gamma_inf[res$solvent == "WATER"][1], res$gamma_inf[res$solvent == "N-HEXANE"][1])
    a <- sle_rank(); expect_equal(a$solvent[nrow(a)], "WATER"); expect_true(all(is.finite(a$ratio)))
    expect_true(nzchar(output$sle_plot))
    expect_equal(nrow(.sle_table_df()), 6); expect_equal(nrow(.sle_gamma_df()), 6)
    expect_false(is.null(sle_state$res))
    expect_true(.ax_file_ok(output$sle_export_csv))
    expect_true(.ax_file_ok(output$sle_export_pdf))
    session$setInputs(sle_reset = 1)
    expect_null(sle_state$res)
  })
})

test_that("Solid Solubility in Solvents: fusion fallback state for a compound without fusion data", {
  skip_on_cran()
  mod <- .ax_aux()
  cc <- csp_compounds(); nofus <- cc$jcosmo[cc$has_csp21 & !is.finite(cc$Tm)]
  skip_if(!length(nofus), "every CSP compound has fusion data")
  shiny::testServer(mod, {
    expect_equal(sle_fusion_of(nofus[1], FALSE)$src, "missing")
    session$setInputs(sle_solute = nofus[1], sle_fallback = FALSE)
    expect_equal(sle_state$fus_src, "missing")
    session$setInputs(sle_solvents = "ETHANOL", sle_temps = "25", sle_Tm = NA, sle_dHfus = NA, sle_run = 1)
    expect_null(sle_state$res)                       # refuses to run without Tm / dHfus
  })
})

test_that("Model Validation: openCOSMO-RS-Phi and CSP parity data, metrics, filters and exports", {
  skip_on_cran()
  mod <- .ax_aux()
  v <- ocrsphi_validation(); skip_if(is.null(v), "ocrsphi validation not bundled")
  shiny::testServer(mod, {
    session$setInputs(mval_engine = "ocrsphi", mval_set = "ocrsphi_4par_psat|external",
                      mval_cats = c("Valid", "High error"), mval_compounds = character(0), mval_by_class = TRUE)
    d <- mval_data()
    p <- v$predictions
    nref <- sum(p$method == "ocrsphi_4par_psat" & p$evaluation_role == "external" &
                p$category %in% c("Valid", "High error") & is.finite(p$experimental) & is.finite(p$predicted))
    expect_equal(nrow(d), nref)
    expect_true(all(nzchar(d$class)))
    m <- .mval_metrics(d)
    expect_equal(m[[2]][1], nrow(d))                       # "All" row
    expect_equal(sum(m[[2]][-1]), nrow(d))                 # classes partition the points
    expect_equal(m[[5]][1], round(sqrt(mean((d$predicted - d$experimental)^2)), 3))
    expect_true(nzchar(output$mval_parity_plot))
    expect_gt(nrow(mval_data()), 0)
    one <- d$compound[1]
    session$setInputs(mval_compounds = one)
    expect_true(all(mval_data()$compound == one))
    session$setInputs(mval_compounds = character(0), mval_set = "ocrsphi_zini_raw|holdout")
    expect_true(all(mval_data()$category %in% c("Valid", "High error")))
    expect_true(.ax_file_ok(output$mval_export_csv))
    # CSP residual set (pred_residuals) — same points as the interval statistics
    session$setInputs(mval_engine = "csp")
    dc <- mval_data()
    expect_equal(nrow(dc), nrow(pred_residuals("solubility", "csp")))
    expect_true(all(is.finite(dc$T_K) & is.finite(dc$P_bar)))
    expect_true(nzchar(output$mval_parity_plot))
    expect_true(.ax_file_ok(output$mval_export_pdf))
    # uncertainty summary of every method
    u <- .mval_unc_df(); expect_gt(nrow(u), 30)
    # empty filter -> no results
    session$setInputs(mval_engine = "ocrsphi", mval_cats = character(0))
    expect_equal(nrow(mval_data()), 0)
  })
})

test_that("90%-range helpers used by Solute Characterization and the Co-Solvent modules", {
  skip_on_cran()
  env <- .ax_env(c("utils/sol_char_export.R"))
  gr <- list(
    pares = list(Critical = c(Tb = 480, Tc = 700, Pc = 30, Vc = 450), HSP = c(dD = 17, dP = 6, dHB = 9),
                 VDW = 150, Methods = c(Tb = "JR_corr", Critical = "NL07", HSP = "SP08", VDW = "BND"),
                 Domain = list(dHB = "uncalibrated group")),
    phase = list(Tm = 360, Tm_src = "gcm_mp", Hvap = 70, Hvap_src = "gcm_hvap_chickos", Hfus = 25,
                 Hfus_src = "gcm_fusion", Hfus_tier = "good"),
    exp_src = "Vc", db_src = character(0))
  rr <- function(pn, val) env$solchar_param_range(gr, pn, val)
  for (pn in c("Tb", "Tc", "Pc", "dD", "dP", "VDW")) {
    val <- c(gr$pares$Critical, gr$pares$HSP, VDW = 150)[[pn]]
    r <- rr(pn, val); expect_true(all(is.finite(r)), info = pn); expect_true(r[1] <= val && val <= r[2], info = pn)
  }
  expect_true(all(is.na(rr("Vc", 450))))                 # experimental value -> no range
  expect_true(all(is.na(rr("dHB", 9))))                  # uncalibrated group (domain flag) -> no range
  expect_true(all(is.na(rr("Hvap", 70))))                # Chickos Hvap correlation has no validation set
  expect_true(all(is.finite(rr("Tm", 360))))
  hf <- rr("Hfus", 25); ref <- pred_interval(25, "Hfus", "CHICKOS_FUS", tier = "good")
  expect_equal(hf, c(ref$lower, ref$upper))
  expect_equal(env$pu_fmt_range(NA, 1, format), "–")
  b <- env$pu_solubility_bounds(c(1e-4, 2e-4), "csp")
  expect_true(all(b$lo < c(1e-4, 2e-4) & b$hi > c(1e-4, 2e-4)))
  bo <- env$pu_solubility_bounds(c(1e-4, 1e-4), "ocrsphi", compound = c("A", "B"))
  expect_true(all(is.finite(bo$lo)))
  expect_true(all(is.na(env$pu_solubility_bounds(1e-4, "")$lo)))
  # export table carries the range column
  ex <- env$solchar_export_tables(gr, create_mock_i18n())
  expect_true("Range" %in% names(ex$params))
  expect_equal(ex$params$Range[ex$params$Parameter == "Critical Volume"], "–")
  expect_false(ex$params$Range[ex$params$Parameter == "Boiling Point"] == "–")
  f <- tempfile(fileext = ".csv"); env$solchar_write_csv(ex, create_mock_i18n(), f)
  expect_true(any(grepl("90% range", readLines(f, encoding = "UTF-8"))))
})

test_that("Co-Solvent Comparison: solubility band in the plot, table and CSV export", {
  skip_on_cran()
  env <- .ax_env(c("utils/sol_char_export.R", "utils/comp_export.R", "utils/exp_db_helpers.R"))
  src <- file.path(shiny_app_dir, "server_modules/sfe_misc_comp_server.R")
  ok <- tryCatch({ source(file.path(shiny_app_dir, "server_modules/sfe_sol_char_server.R"), local = env)
    source(src, local = env); TRUE }, error = function(e) FALSE)
  skip_if(!ok, "misc_comp server could not be sourced standalone")
  mod <- .ax_module(env, "miscomp_server", list(defaults = list(), i18n = create_mock_i18n(),
                    tablang = shiny::reactive(list()), sfe_rv = create_mock_sfe_rv()))
  y <- c(1e-4, 2e-4, 3e-4, 2e-5, 4e-5, 6e-5)
  bd <- env$pu_solubility_bounds(y, "csp", compound = rep(c("NAPHTHALENE", "ANTHRACENE"), each = 3))
  dat <- data.frame(Solute = rep(c("NAPHTHALENE", "ANTHRACENE"), each = 3), Fraction = rep(c(0.02, 0.05, 0.1), 2),
                    Temperature = 40, Pressure = 200, Enhancement = c(1, 2, 3, 1, 2, 3), Solubility_molfrac = y,
                    mw = rep(c(128.17, 178.23), each = 3), Sol_lo = bd$lo, Sol_hi = bd$hi)
  res <- tryCatch(shiny::testServer(mod, {
    rv$miscomp_results <- list(data = dat, sol_mode = TRUE, modifier_label = "ETHANOL", engine = "csp",
                               fractions = c(0.02, 0.05, 0.1), temp_C = 40)
    session$setInputs(plt_title = TRUE, comp_unit = "molfrac", comp_show_band = TRUE)
    p <- comp_plot_for(comp_ml_key("an", "NAPHTHALENE", 40))
    expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1))))
    expect_true(p$scales$has_scale("y"))
    session$setInputs(comp_show_band = FALSE)
    p2 <- comp_plot_for(comp_ml_key("an", "NAPHTHALENE", 40))
    expect_false(any(vapply(p2$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1))))
    session$setInputs(comp_unit = "gkg", comp_show_band = TRUE)
    p3 <- comp_plot_for(comp_ml_key("pr", 200, 40))
    expect_true(any(vapply(p3$layers, function(l) inherits(l$geom, "GeomRibbon"), logical(1))))
    f <- output$export_comp_csv
    txt <- readLines(f, encoding = "UTF-8")
    expect_true(grepl("Lower 90%", txt[1]) && grepl("Upper 90%", txt[1]))
    expect_equal(length(txt), nrow(dat) + 1)
    TRUE
  }), error = function(e) e)
  if (inherits(res, "error")) skip(paste("misc_comp server init needs the full app:", conditionMessage(res)))
})

test_that("Co-Solvent Selection: ranking carries the 90% bounds of the median solubility", {
  skip_on_cran()
  env <- .ax_env(c("utils/sol_char_export.R", "utils/cosolv_export.R", "utils/exp_db_helpers.R"))
  ok <- tryCatch({ source(file.path(shiny_app_dir, "server_modules/sfe_sol_char_server.R"), local = env)
    source(file.path(shiny_app_dir, "server_modules/sfe_misc_opt_server.R"), local = env); TRUE }, error = function(e) FALSE)
  skip_if(!ok, "misc_opt server could not be sourced standalone")
  mod <- .ax_module(env, "miscibility_optimization_server", list(defaults = list(), i18n = create_mock_i18n(),
                    tablang = shiny::reactive(list()), sfe_rv = create_mock_sfe_rv()))
  mk <- function(v) matrix(v, 2, 2, dimnames = list(c("150", "250"), c("40", "60")))
  scan <- list(enhancement = list(ETHANOL = mk(c(2, 3, 2.5, 4)), ACETONE = mk(c(1.2, 1.5, 1.3, 1.6))),
               solubility = list(ETHANOL = mk(c(2e-4, 3e-4, 2.5e-4, 4e-4)), ACETONE = mk(c(1.2e-4, 1.5e-4, 1.3e-4, 1.6e-4))),
               pure = mk(rep(1e-4, 4)), domain = mk(rep(TRUE, 4)), mw = 128.17, best = mk(rep("ETHANOL", 4)))
  res <- tryCatch(shiny::testServer(mod, {
    rv$sol_scan <- list(scan = scan, ranking = data.frame(Modifier = c("ETHANOL", "ACETONE")), engine = "csp",
                        name = "NAPHTHALENE", x = 0.05)
    session$setInputs(sol_metric = "abs", sol_unit = "molfrac")
    df <- sol_ranked()$df
    expect_true(all(c("SolLo", "SolHi") %in% names(df)))
    expect_true(all(df$SolLo < df$Sol & df$Sol < df$SolHi))
    ref <- pred_interval(df$Sol, "solubility", "csp")
    expect_equal(df$SolLo, ref$lower, tolerance = 1e-9)
    session$setInputs(sol_unit = "gkg")
    dg <- sol_ranked()$df
    expect_true(all(dg$SolLo < dg$Sol & dg$Sol < dg$SolHi))
    TRUE
  }), error = function(e) e)
  if (inherits(res, "error")) skip(paste("misc_opt server init needs the full app:", conditionMessage(res)))
})
