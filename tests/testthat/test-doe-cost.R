# Cost of manufacturing as a DoE / desirability objective: doe_cost_objective(), doe_desir(cost = ...),
# doe_desir_surface() with a cost term and the Desirability module's Cost objective panel.

.cost_args <- function(recovery = TRUE, ...) {
  a <- list(input = c(time = 120, yield = 5),
            gen = c(volex = 30, load = 9, pres = 300, temp = 40, flow = 3000, extime = 30, csol_flow = 300,
                    dilfac = 1, pr_sale = 90),
            crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, pr_csol = 2, recp = 60, rect = 10, sept = 55),
            cut = c(pw_main = 25, pr_kwh = 0.13, pw_dry = 2, pw_com = 1, pw_evap = 13.3,
                    cap_dry = 4.16, cap_com = 20, cap_evap = 60),
            col = c(oper = 1, whr = 8, shifts = 3, wage = 940, wdays = 24),
            fci = c(capex = 150000, maint = 250, other = 1210))
  if (!recovery) a$crm <- a$crm[!names(a$crm) %in% c("recp", "rect", "sept")]
  utils::modifyList(a, list(...))
}

.calcom_sc <- function(args, gen = NULL, time, yield) {
  a <- args
  if (length(gen)) a$gen[names(gen)] <- gen
  a$input <- c(time = time, yield = yield)
  a$draw <- FALSE
  r <- NULL
  utils::capture.output(r <- do.call(calcom, a))
  r$simple_output$SC_per_kg
}

# Synthetic 3-factor CCD: yield rises with pressure only (flat in EtOH), purity rises with temperature only
.cost_mods <- function() {
  d <- doex[["ccd3"]][["data"]]
  set.seed(3)
  d$Yield <- 3 + 0.01 * d$P_bar + stats::rnorm(nrow(d), 0, 0.02)
  d$Purity <- 50 + 0.2 * d$T_degC + stats::rnorm(nrow(d), 0, 0.1)
  fit <- function(r) {
    o <- NULL
    utils::capture.output(o <- suppressWarnings(doe_analyze(d, uc_facs = c("P_bar", "T_degC", "EtOH_gmin"), resp_var = r,
                                                            time_var = "Actual_Order", mod_order = 1, trim_method = "none",
                                                            verbose = FALSE)))
    o
  }
  list(fit("Yield"), fit("Purity"))
}

# Expensive co-solvent: the specific cost increases with the EtOH flow (g/min)
.cost_args_etoh <- function() .cost_args(crm = c(bh = 155, id = 15.5, pr_mat = 0.5, pr_msol = 0.8, pr_csol = 40, recp = 60, rect = 10, sept = 55),
                                         mass_flow = c(FALSE, TRUE), cosol_loss = 0.5)

test_that("doe_cost_objective equals calcom() SC_per_kg (light path and calcom path)", {
  fm <- c(P_bar = "gen.pres", T_degC = "gen.temp", Time_min = "input.time", Flow = "gen.flow", EtOH = "gen.csol_flow")
  pts <- data.frame(P_bar = c(250, 300, 150), T_degC = c(45, 40, 60), Time_min = c(90, 120, 200),
                    Flow = c(2000, 3000, 4000), EtOH = c(100, 300, 0))
  ys <- c(4, 5, 7)
  for (rec in c(TRUE, FALSE)) {
    args <- .cost_args(recovery = rec)
    cf <- doe_cost_objective(args, fm)
    expect_s3_class(cf, "doe_cost_fun")
    expect_identical(attr(cf, "method"), "light")
    ref <- vapply(seq_len(nrow(pts)), function(i)
      .calcom_sc(args, gen = c(pres = pts$P_bar[i], temp = pts$T_degC[i], flow = pts$Flow[i], csol_flow = pts$EtOH[i]),
                 time = pts$Time_min[i], yield = ys[i]), numeric(1))
    expect_equal(cf(pts, yield = ys), ref, tolerance = 1e-9)
    # single named vector, memoised repeat
    expect_equal(cf(unlist(pts[2, ]), yield = ys[2]), ref[2], tolerance = 1e-9)
    expect_equal(cf(unlist(pts[2, ]), yield = ys[2]), ref[2], tolerance = 1e-9)
    # the calcom() path gives the same numbers
    cc <- doe_cost_objective(args, fm, method = "calcom")
    expect_identical(attr(cc, "method"), "calcom")
    expect_equal(cc(pts, yield = ys), ref, tolerance = 1e-9)
  }
  # yield in grams with moisture, auxiliary material, Turton coefficients
  args <- .cost_args(response_unit = "percent", moisture_content = 10, auxpr = c(oil = 1.5), auxfr = c(oil = 1), use_coefs = TRUE)
  cf <- doe_cost_objective(args, c(Time_min = "input.time", P_bar = "gen.pres"), yield_unit = "g")
  a2 <- args; a2$response_unit <- "g"
  expect_equal(cf(data.frame(Time_min = c(60, 150), P_bar = c(200, 280)), yield = c(300, 450)),
               c(.calcom_sc(a2, gen = c(pres = 200), time = 60, yield = 300), .calcom_sc(a2, gen = c(pres = 280), time = 150, yield = 450)),
               tolerance = 1e-9)
  # fixed yield (from the calcom arguments) and a recovery line above the pressure -> NA (calcom rejects it)
  cf <- doe_cost_objective(.cost_args(), c(P_bar = "gen.pres"))
  expect_equal(cf(c(P_bar = 280)), .calcom_sc(.cost_args(), gen = c(pres = 280), time = 120, yield = 5), tolerance = 1e-9)
  expect_true(is.na(cf(c(P_bar = 50))))
  # bad maps are rejected
  expect_error(doe_cost_objective(.cost_args(), c(P_bar = "gen.nonsense")), "Unrecognised")
  expect_error(doe_cost_objective(.cost_args(), c(P_bar = "gen.pres", T = "gen.pres")), "one DoE factor")
})

test_that("doe_cost_objective predicts the yield with a doe_analyze model", {
  mods <- .cost_mods()
  args <- .cost_args_etoh()
  cf <- doe_cost_objective(args, c(P_bar = "gen.pres", T_degC = "gen.temp", EtOH_gmin = "gen.csol_flow"), yield_model = mods[[1]])
  expect_identical(attr(cf, "yield_response"), "Yield")
  x <- data.frame(P_bar = c(150, 250), T_degC = c(45, 55), EtOH_gmin = c(4, 8))
  yp <- NULL
  utils::capture.output(yp <- predict_doe(mods[[1]], newdata = x)$predictions$final)
  expect_equal(cf(x), cf(x, yield = unname(yp)), tolerance = 1e-9)
  expect_equal(cf(x)[1], .calcom_sc(args, gen = c(pres = 150, temp = 45, csol_flow = 4), time = 120, yield = unname(yp[1])), tolerance = 1e-9)
})

test_that("doe_desir with cost = NULL is unchanged", {
  doe_lst1 <- load_internal("doe_lst1")
  run <- function(...) {
    out <- NULL
    utils::capture.output(out <- suppressWarnings(doe_desir(doe_lst1, dsrng = list(CarnosicAcid_mgg = c(0, 150), Carnosol_mgg = c(0, 65), ExtYield = c(1, 7)),
                                                            obj = c("max", "max", "max"), spts = c(8, 3), optmet = "optim", silent = TRUE, seed = 7, ...)))
    out
  }
  a <- run()
  b <- run(cost = NULL)
  a$call <- b$call <- NULL
  expect_identical(a, b)
  expect_named(b, c("factor_lims", "response_lims", "mod_sums", "orig_data", "output_data", "unique_solutions"))
  expect_false(any(grepl("SC_per_kg", unlist(lapply(b[c("orig_data", "output_data", "unique_solutions")], names)))))
  dcols <- paste0("di_", b$response_lims$name)
  expect_equal(b$orig_data$DO, unname(apply(b$orig_data[, dcols], 1, function(v) prod(v)^(1 / length(v)))))
  # the objective function itself is unchanged without a cost term
  pp <- desir_prep(doe_lst1)
  ds <- list(CarnosicAcid_mgg = c(0, 150), Carnosol_mgg = c(0, 65), ExtYield = c(1, 7))
  p0 <- c(A = 0.2, B = -0.3, C = 0.5)
  expect_identical(desir_opt(p0, pp$eqs$coded, ds, list(1, 1, 1), rep("max", 3), opt = "none"),
                   desir_opt(p0, pp$eqs$coded, ds, list(1, 1, 1), rep("max", 3), opt = "none", cost = NULL))
})

test_that("a cost objective moves the optimum to cheaper settings", {
  mods <- .cost_mods()
  args <- .cost_args_etoh()
  cf <- doe_cost_objective(args, c(P_bar = "gen.pres", T_degC = "gen.temp", EtOH_gmin = "gen.csol_flow"), yield_model = mods[[1]])
  # cost rises with EtOH at fixed P and T
  ce <- cf(data.frame(P_bar = 200, T_degC = 50, EtOH_gmin = c(3, 6, 9)))
  expect_true(all(diff(ce) > 0))
  rng <- range(cf(expand.grid(P_bar = c(100, 300), T_degC = c(40, 60), EtOH_gmin = c(3, 9))))
  dsr <- list(Yield = c(3, 7), Purity = c(55, 70))
  run <- function(...) {
    out <- NULL
    utils::capture.output(out <- suppressWarnings(doe_desir(mods, dsr, obj = c("max", "max"), spts = c(12, 3), optmet = "optim",
                                                            silent = TRUE, seed = 11, ...)))
    out
  }
  r0 <- run()
  r1 <- run(cost = list(fun = cf, goal = "min", limits = rng, importance = 2))
  best0 <- r0$unique_solutions[1, ]
  best1 <- r1$unique_solutions[1, ]
  # without cost EtOH is free (flat responses); with cost it goes to the cheap end of its range
  expect_equal(best1$EtOH_gmin, 3, tolerance = 1e-3)
  expect_lte(best1$EtOH_gmin, best0$EtOH_gmin + 1e-6)
  expect_lt(best1$SC_per_kg, cf(c(P_bar = best1$P_bar, T_degC = best1$T_degC, EtOH_gmin = 9)))
  # yield / purity optimum is kept (P and T at their high ends)
  expect_equal(c(best1$P_bar, best1$T_degC), c(300, 60), tolerance = 1e-3)
  # outputs report the predicted cost at each solution, consistent with the cost function and the predicted yield
  expect_true(all(c("SC_per_kg", "di_SC_per_kg") %in% names(r1$unique_solutions)))
  expect_equal(best1$SC_per_kg, cf(c(P_bar = best1$P_bar, T_degC = best1$T_degC, EtOH_gmin = best1$EtOH_gmin), yield = best1$Yield),
               tolerance = 1e-8)
  w <- c(1, 1, 2)
  dv <- unlist(best1[c("di_Yield", "di_Purity", "di_SC_per_kg")])
  expect_equal(best1$DO, prod(dv^w)^(1 / sum(w)), tolerance = 1e-10)
  expect_equal(tail(r1$response_lims$name, 1), "SC_per_kg")
  expect_equal(tail(r1$response_lims$importance, 1), 2)
  expect_identical(r1$cost$name, "SC_per_kg")
  # design points: cost from the observed yields
  od <- r1$orig_data
  expect_equal(od$SC_per_kg[1:3], cf(od[1:3, c("P_bar", "T_degC", "EtOH_gmin")], yield = od$Yield[1:3]), tolerance = 1e-9)
  # export writes the cost settings
  td <- tempfile(); dir.create(td); on.exit(unlink(td, recursive = TRUE), add = TRUE)
  desir_export(r1, td, silent = TRUE)
  txt <- readLines(list.files(td, full.names = TRUE)[1])
  expect_true(any(grepl("COST OF MANUFACTURING OBJECTIVE", txt)))
  expect_true(grepl("FROM 2 MODELS", txt[1]))

  # doe_desir_surface includes the cost term
  ds <- doe_desir_surface(mods, r1, x = "P_bar", y = "EtOH_gmin", resolution = 7)
  g <- ds$grid
  expect_true(all(c("SC_per_kg", "di_SC_per_kg") %in% names(g)))
  expect_equal(g$SC_per_kg, cf(g[, c("P_bar", "T_degC", "EtOH_gmin")], yield = g$Yield), tolerance = 1e-9)
  expect_equal(g$DO, apply(g[, c("di_Yield", "di_Purity", "di_SC_per_kg")], 1, function(v) prod(v^w)^(1 / sum(w))))
  expect_s3_class(ds$cost_plot, "ggplot")
  # ...and is unchanged for a run without cost
  ds0 <- doe_desir_surface(mods, r0, x = "P_bar", y = "EtOH_gmin", resolution = 7)
  expect_false("SC_per_kg" %in% names(ds0$grid))
  expect_null(ds0$cost_plot)
})

test_that("Desirability module: Cost objective panel receives the Cost Analysis settings", {
  for (p in c("shiny", "DT", "plotly", "ggplot2", "shinyjs", "shinyWidgets", "dplyr", "jsonlite", "withr")) skip_if_not_installed(p)
  skip_if(shiny_app_dir == "" || !dir.exists(shiny_app_dir), "Shiny app directory not found")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny); library(DT); library(plotly); library(ggplot2); library(shinyjs); library(dplyr)
  }))
  env <- new.env()
  for (f in c("utils/general_helpers.R", "utils/input_help.R", "utils/report_pdf.R", "utils/report_module.R", "utils/settings_utils.R")) {
    fp <- file.path(shiny_app_dir, f)
    if (file.exists(fp)) tryCatch(source(fp, local = env), error = function(e) NULL)
  }
  source(file.path(shiny_app_dir, "server_modules/doe_desir_server.R"), local = env)
  withr::local_dir(shiny_app_dir)
  i18n <- structure(list(t = function(key) key, get_translation_language = function() "en",
                         set_translation_language = function(lang) invisible(NULL)), class = "Translator")
  doe_rv <- shiny::reactiveValues(saved_designs = list(), saved_analyses = list())
  xfer <- shiny::reactiveValues(kinetic_curve = NULL, doe_optimum = NULL,
                                com_settings = list(args = .cost_args_etoh(), label = "Test COM", stamp = 1))
  # Module server with its extra arguments baked in, and session$userData$xfer set before it starts (as app.R does)
  srv <- env$doe_desir_server
  formals(srv)[c("defaults", "i18n", "tablang", "doe_rv", ".xfer")] <-
    list(list(dtype = "uncoded", modbase = "final", optmet = "optim", kmed = "NA"), i18n, function() list(), doe_rv, xfer)
  body(srv) <- as.call(c(as.name("{"), quote(session$userData$xfer <- .xfer), as.list(body(srv))[-1]))

  mods <- .cost_mods()
  setups <- lapply(mods, function(a) {
    a$metadata <- list(parameters = list(response_var = a$results$final$Misc$Response), input_data = a$results$initial$Orig_Data)
    a
  })
  names(setups) <- c("Yield", "Purity")
  out <- NULL
  utils::capture.output(suppressWarnings(suppressMessages(shiny::testServer(srv, {
    # received on start-up (ignoreInit = FALSE: the module may start after the settings were sent)
    session$flushReact()
    expect_identical(desir_data$com_settings$label, "Test COM")
    # auto-guess of the COM input from the factor names
    expect_identical(cost_guess_target("P_bar"), "gen.pres")
    expect_identical(cost_guess_target("T_degC"), "gen.temp")
    expect_identical(cost_guess_target("EtOH_gmin"), "gen.csol_flow")
    expect_identical(cost_guess_target("Time_min"), "input.time")
    expect_identical(cost_guess_target("CO2_flow"), "gen.flow")

    desir_data$loaded_setups_data <- setups
    session$setInputs(cost_map_A = "gen.pres", cost_map_B = "gen.temp", cost_map_C = "gen.csol_flow",
                      cost_yield_resp = "Yield", cost_yield_unit = "percent", modbase = "final")
    # quick scan of the cost over the design region gives the default limits
    sc <- desir_data$cost_scan
    expect_true(is.numeric(sc$low) && is.numeric(sc$high) && sc$low < sc$high)
    expect_identical(sc$method, "light")

    # the same stamp is not re-applied; a new stamp is
    xfer$com_settings <- list(args = .cost_args_etoh(), label = "Changed label", stamp = 1)
    session$flushReact()
    expect_identical(desir_data$com_settings$label, "Test COM")
    xfer$com_settings <- list(args = .cost_args_etoh(), label = "Second send", stamp = 2)
    session$flushReact()
    expect_identical(desir_data$com_settings$label, "Second send")

    # run with the cost objective
    lims <- list(c(3, 7), c(55, 70))
    for (i in 1:2) {
      args <- list(lims[[i]][1], lims[[i]][2], "max", 1, 1)
      names(args) <- paste0(c("lower_", "upper_", "obj_", "weight1_", "importance_"), i)
      do.call(session$setInputs, args)
    }
    session$setInputs(use_default_ranges = TRUE, kmed = "NA", spts_random = 6, spts_data = 2, optmet = "optim", dtype = "uncoded",
                      cost_enable = TRUE, cost_low = sc$low, cost_high = sc$high, cost_importance = "2")
    session$setInputs(calculate = 1)
    dr <- desir_data$desir_result
    expect_false(is.null(dr))
    expect_identical(dr$cost$name, "SC_per_kg")
    expect_equal(dr$cost$limits, c(sc$low, sc$high))
    expect_true("SC_per_kg" %in% names(dr$unique_solutions))
    expect_equal(dr$unique_solutions$EtOH_gmin[1], 3, tolerance = 1e-3)
    expect_true("SC_per_kg" %in% get_desir_col_info()$resps)
    # the overlay limits leave the cost out (it is not a model response)
    expect_false("SC_per_kg" %in% names(ov_limits()))

    # panel, cost contour and report sections render
    expect_match(paste(output$cost_ui$html), "cost_map_A")
    expect_match(paste(output$cost_ui$html), "Test COM|Second send")
    session$setInputs(ov_x = "A", ov_y = "C")
    expect_true("SC_per_kg" %in% names(ov_desir_surface()$grid))
    expect_match(paste(output$ov_cost_ui$html), "ov_cost_plot")
    expect_false(is.null(output$ov_cost_plot))
    secs <- .desir_sections(plots = TRUE)
    rl <- secs[[which(vapply(secs, function(x) identical(x$title, "Response limits"), logical(1)))]]$table
    expect_true("Specific cost (per kg extract)" %in% rl[[1]])
    expect_gte(length(secs[[which(vapply(secs, function(x) identical(x$title, "Overlay / Sweet spot"), logical(1)))]]$plots), 2)

    # cost objective off -> a normal run
    session$setInputs(cost_enable = FALSE, calculate = 2)
    expect_null(desir_data$desir_result$cost)
  }))))
})

test_that("Cost Analysis module: 'Send settings to DoE Desirability' stores the calcom() arguments and opens the tab", {
  for (p in c("shiny", "DT", "plotly", "ggplot2", "shinyjs", "shinyWidgets", "shinydashboard", "dplyr", "jsonlite", "rhandsontable", "withr")) skip_if_not_installed(p)
  skip_if(shiny_app_dir == "" || !dir.exists(shiny_app_dir), "Shiny app directory not found")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny); library(DT); library(plotly); library(ggplot2); library(shinyjs); library(dplyr); library(rhandsontable)
    library(shinydashboard); library(shinyWidgets)
  }))
  withr::local_dir(shiny_app_dir)
  env <- new.env()
  for (f in c("utils/general_helpers.R", "utils/input_help.R", "utils/report_pdf.R", "utils/report_module.R", "utils/settings_utils.R",
              "utils/com_analysis_input_data.R", "utils/com_analysis_helpers.R", "utils/com_analysis_download.R")) {
    if (file.exists(f)) tryCatch(source(f, local = env), error = function(e) NULL)
  }
  source("server_modules/com_analysis_server.R", local = env)
  defs <- jsonlite::fromJSON("config/default-settings.json", simplifyVector = TRUE)$com_analysis
  i18n <- structure(list(t = function(key) key, get_translation_language = function() "en",
                         set_translation_language = function(lang) invisible(NULL)), class = "Translator")
  xfer <- shiny::reactiveValues(kinetic_curve = NULL, doe_optimum = NULL)
  tabs <- new.env()
  srv <- env$com_analysis_server
  formals(srv)[c("defaults", "i18n", "tablang", ".xfer", ".tabs")] <- list(defs, i18n, function() list(), xfer, tabs)
  body(srv) <- as.call(c(as.name("{"), quote(session$userData$xfer <- .xfer),
                         quote(session$userData$goto_tab <- function(tab) assign("tab", tab, envir = .tabs)),
                         as.list(body(srv))[-1]))
  utils::capture.output(suppressWarnings(suppressMessages(shiny::testServer(srv, {
    session$setInputs(input_type = "single", single_time = 120, single_yield = 5, comode = "sfe")
    session$setInputs(send_to_desir = 1)
    st <- xfer$com_settings
    expect_true(is.list(st) && is.numeric(st$stamp) && nzchar(st$label))
    expect_true(all(c("input", "gen", "crm", "cut", "col", "fci", "comode", "mass_flow") %in% names(st$args)))
    expect_equal(unname(st$args$input), c(120, 5))
    # plain data that calcom() accepts as-is, and the cost objective reproduces it
    a <- st$args; a$draw <- FALSE
    r <- NULL
    utils::capture.output(r <- do.call(calcom, a))
    cf <- doe_cost_objective(st$args, c(P = "gen.pres", Time = "input.time"))
    expect_equal(cf(c(P = st$args$gen[["pres"]], Time = 120)), r$simple_output$SC_per_kg, tolerance = 1e-9)
  }))))
  expect_identical(tabs$tab, "doe_desir")
})
