# Desirability optimisation with categorical factors (doe_desir enumerates the level combinations and conditions
# every model with doe_cat_condition), doe_desir_surface at a chosen level, the Desirability module (level columns,
# per-combination table, Overlay level selector) and saving mixture / Taguchi analyses in DoE Analysis.

cd_quiet <- function(expr) { out <- NULL; utils::capture.output(out <- suppressWarnings(suppressMessages(expr))); out }

# 3^2 factorial in P, T run at both levels of a categorical solvent factor. Yield is clearly better with Water
# (+3 per coded unit); Purity does not depend on the solvent.
cd_data <- function(levels = c("Ethanol", "Water"), seed = 3) {
  ff <- cd_quiet(doe_ffd(levels = 3, factors = 2, fnames = c("P", "T"), flims = list(c(100, 300), c(35, 65)), randomize = FALSE))$doe[[1]]
  k <- length(levels)
  d <- do.call(rbind, lapply(seq_len(k), function(j) cbind(ff, C = seq(-1, 1, length.out = k)[j], C_Solvent = levels[j], stringsAsFactors = FALSE)))
  d$Run <- seq_len(nrow(d))
  set.seed(seed)
  cv <- match(d$C_Solvent, levels) - 1  # 0 = first level
  d$Yield <- 10 + 2 * d$A - d$B - 1.2 * d$A^2 - 0.6 * d$B^2 + 3 * cv + rnorm(nrow(d), sd = 0.05)
  d$Purity <- 50 - 2 * d$A + d$B + rnorm(nrow(d), sd = 0.05)
  d
}
cd_mods <- function(d = cd_data()) {
  list(
    Yield = cd_quiet(doe_analyze(d, uc_facs = c("A_P", "B_T", "C_Solvent"), resp_var = "Yield", time_var = "Run",
                                 mod_order = 2, trim_method = "none", verbose = FALSE)),
    Purity = cd_quiet(doe_analyze(d, uc_facs = c("A_P", "B_T", "C_Solvent"), resp_var = "Purity", time_var = "Run",
                                  mod_order = 2, trim_method = "both", verbose = FALSE)))
}
cd_dsrng <- list(Yield = c(5, 15), Purity = c(45, 55))

test_that("numeric-only models give the same doe_desir results as before the categorical extension", {
  doe_lst1 <- load_internal("doe_lst1")
  expect_null(supeRcrit:::.desir_cat_factors(doe_lst1))
  args <- list(mods = doe_lst1, dsrng = list(CarnosicAcid_mgg = c(0, 150), Carnosol_mgg = c(0, 65), ExtYield = c(1, 7)),
               obj = c("max", "max", "max"), spts = c(8, 4), seed = 11, silent = TRUE)
  # Reference values recorded with the pre-extension doe_desir() (same arguments, same seed)
  r1 <- cd_quiet(do.call(doe_desir, c(args, optmet = "optim")))
  expect_named(r1, c("factor_lims", "response_lims", "mod_sums", "orig_data", "output_data", "unique_solutions", "call"))
  expect_equal(unname(unlist(r1$unique_solutions[1, c("A", "B", "C", "DO")])), c(0.703720637326, -1, 1, 0.839613132517), tolerance = 1e-6)
  r2 <- cd_quiet(do.call(doe_desir, c(args, optmet = "nlopt")))
  expect_equal(unname(unlist(r2$unique_solutions[1, c("A", "B", "C", "DO")])), c(0.70372067379, -1, 1, 0.839613132517), tolerance = 1e-6)
  expect_false(any(c("C_Solvent", "categorical", "combination_summary", "by_combination") %in% c(names(r1), names(r1$unique_solutions))))
  # Repeat runs with the same seed are identical
  r1b <- cd_quiet(do.call(doe_desir, c(args, optmet = "optim")))
  r1$call <- r1b$call <- NULL
  expect_identical(r1, r1b)
})

test_that("doe_desir enumerates the categorical levels and picks the better one", {
  mods <- cd_mods()
  cf <- supeRcrit:::.desir_cat_factors(mods)
  expect_equal(names(cf), "C_Solvent")
  expect_equal(cf$C_Solvent$levels, c("Ethanol", "Water"))
  res <- cd_quiet(doe_desir(mods, dsrng = cd_dsrng, obj = c("max", "max"), spts = c(12, 4), optmet = "optim", seed = 1, silent = TRUE))
  expect_true(all(c("categorical", "combination_summary", "by_combination") %in% names(res)))
  cs <- res$combination_summary
  expect_equal(nrow(cs), 2)
  expect_equal(cs$C_Solvent, c("Water", "Ethanol"))          # ranked by overall desirability
  expect_true(cs$DO[1] > cs$DO[2])
  expect_equal(cs$status, c("ok", "ok"))
  # Best overall solution at Water, with the level as an extra column next to the uncoded factors
  us <- res$unique_solutions
  expect_equal(us$C_Solvent[1], "Water")
  expect_equal(us$DO[1], cs$DO[1])
  expect_equal(which(names(us) == "C_Solvent"), which(names(us) == "B_T") + 1)
  expect_true(all(c("Ethanol", "Water") %in% res$output_data$C_Solvent))
  expect_true(all(diff(res$output_data$DO[!is.na(res$output_data$DO)]) <= 0))
  # Original runs, each once at its own level
  od <- res$orig_data
  expect_equal(nrow(od), 18)
  d <- cd_data()
  expect_equal(od$C_Solvent, d$C_Solvent)
  expect_equal(od$Yield, d$Yield)
  # Numeric factor limits only; model summaries of the original (categorical) models
  expect_equal(res$factor_lims$name, c("A_P", "B_T"))
  expect_true(any(grepl("C[Water]", res$mod_sums$model_equation, fixed = TRUE)))
  # Each combination equals a numeric run on the models conditioned at that level (same seed)
  cond <- lapply(mods, doe_cat_condition, levels = c(C_Solvent = "Water"))
  direct <- cd_quiet(doe_desir(cond, dsrng = cd_dsrng, obj = c("max", "max"), spts = c(12, 4), optmet = "optim", seed = 1, silent = TRUE))
  w <- res$by_combination[["C_Solvent=Water"]]
  expect_equal(unname(w$levels), "Water")
  w$call <- w$levels <- NULL; direct$call <- NULL
  expect_identical(w, direct)
  # Predicted Yield at the optimum agrees with predict_doe at that level
  p <- cd_quiet(predict_doe(mods$Yield, data.frame(A_P = us$A_P[1], B_T = us$B_T[1], C_Solvent = "Water")))
  expect_equal(p$summary$final$Yield, us$Yield[1], tolerance = 1e-6)
  # Export includes the categorical tables
  td <- withr::local_tempdir()
  cd_quiet(desir_export(res, td, silent = TRUE))
  txt <- readLines(list.files(td, full.names = TRUE)[1], warn = FALSE)
  expect_true(any(grepl("BEST SOLUTION OF EACH CATEGORICAL LEVEL COMBINATION", txt, fixed = TRUE)))
})

test_that("doe_desir handles a three-level categorical factor and clustering of the pooled solutions", {
  mods <- cd_mods(cd_data(levels = c("EtOH", "Water", "Acetone")))
  res <- cd_quiet(doe_desir(mods, dsrng = cd_dsrng, obj = c("max", "max"), spts = c(8, 3), optmet = "optim", seed = 2,
                            kmed = 2, silent = TRUE))
  expect_equal(sort(res$combination_summary$C_Solvent), sort(c("EtOH", "Water", "Acetone")))
  expect_equal(res$combination_summary$C_Solvent[1], "Acetone")   # highest level index -> largest yield term
  expect_true("Clustering" %in% names(res$output_data))
  expect_equal(nrow(res$output_data), 3 * (8 + 3))
})

test_that("doe_desir_surface evaluates a chosen level combination", {
  mods <- cd_mods()
  res <- cd_quiet(doe_desir(mods, dsrng = cd_dsrng, obj = c("max", "max"), spts = c(10, 3), optmet = "optim", seed = 4, silent = TRUE))
  s1 <- doe_desir_surface(unname(mods), res, resolution = 7)
  expect_equal(unname(s1$levels), "Water")
  expect_equal(s1$optimum$DO, res$combination_summary$DO[1])
  s2 <- doe_desir_surface(unname(mods), res, hold = list(C_Solvent = "Ethanol"), resolution = 7)
  expect_equal(unname(s2$levels), "Ethanol")
  expect_equal(s2$optimum$DO, res$combination_summary$DO[res$combination_summary$C_Solvent == "Ethanol"])
  expect_true(max(s2$grid$DO) < max(s1$grid$DO))
  # Letter accepted too, plus explicit numeric holds
  s3 <- doe_desir_surface(unname(mods), res, x = "A_P", y = "B_T", hold = list(C = "Ethanol"), resolution = 5)
  expect_equal(unname(s3$levels), "Ethanol")
  expect_error(doe_desir_surface(unname(mods), res, hold = list(C_Solvent = "Hexane"), resolution = 5), "No desirability result")
})

# ---- App modules ------------------------------------------------------------------------------------------
cd_module_env <- function(modules) {
  for (p in c("shiny", "DT", "plotly", "ggplot2", "shinyjs", "shinyWidgets", "dplyr", "jsonlite", "rhandsontable", "withr",
              "shinydashboard", "shinydashboardPlus")) skip_if_not_installed(p)
  skip_if(shiny_app_dir == "" || !dir.exists(shiny_app_dir), "Shiny app directory not found")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny); library(DT); library(plotly); library(ggplot2); library(shinyjs); library(dplyr); library(rhandsontable)
    library(shinydashboard); library(shinydashboardPlus); library(shinyWidgets)
  }))
  env <- new.env()
  for (f in c("utils/general_helpers.R", "utils/input_help.R", "utils/report_pdf.R", "utils/report_module.R",
              "utils/doe_design_export.R", "utils/settings_utils.R", "server_modules/doe_analysis_helpers.R")) {
    fp <- file.path(shiny_app_dir, f)
    if (file.exists(fp)) tryCatch(source(fp, local = env), error = function(e) NULL)
  }
  for (m in modules) source(file.path(shiny_app_dir, m), local = env)
  env
}
cd_i18n <- structure(list(t = function(key) key, get_translation_language = function() "en",
                          set_translation_language = function(lang) invisible(NULL)), class = "Translator")
cd_bind <- function(fun, ...) {
  extra <- list(...)
  for (nm in names(extra)) formals(fun)[nm] <- list(extra[[nm]])
  fun
}
# Recursively look for closures / environments / reactives (lm objects keep their formula environment, as in RSM saves)
cd_has_closures <- function(x) {
  if (is.function(x) || is.environment(x) || inherits(x, c("reactive", "reactiveVal", "reactivevalues"))) return(TRUE)
  if (is.list(x) && !inherits(x, "lm")) return(any(vapply(x, cd_has_closures, logical(1))))
  FALSE
}

test_that("DoE Analysis saves mixture and Taguchi analyses to the session with a type tag", {
  env <- cd_module_env("server_modules/doe_analysis_server.R")
  withr::local_dir(shiny_app_dir)
  doe_rv <- shiny::reactiveValues(saved_designs = list(), saved_analyses = list())
  srv <- cd_bind(env$doe_analysis_server, defaults = list(mod_order = 2, trim_method = "none"),
                 i18n = cd_i18n, tablang = function() list(), doe_rv = doe_rv)
  mix <- cd_quiet(doe_mixture(c("EtOH", "Water", "Acetone"), type = "simplex_centroid", augment = "axial", randomize = FALSE))
  dm <- mix$doe[[1]]
  dm$Actual_Order <- seq_len(nrow(dm))
  dm$Yield <- 10 * dm$A_EtOH + 6 * dm$B_Water + 4 * dm$C_Acetone + 8 * dm$A_EtOH * dm$B_Water
  tm <- cd_quiet(doe_tm(levels = 3, factors = 3, fnames = c("P", "T", "F"), flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE))
  dt <- tm$doe[[1]]
  dt$Actual_Order <- seq_len(nrow(dt))
  set.seed(5)
  for (k in 1:3) dt[[paste0("Y", k)]] <- 5 + dt$A - 0.5 * dt$B + rnorm(nrow(dt), sd = 0.1)
  cd_quiet(shiny::testServer(srv, {
    # Mixture
    analysis_results$input_data <- dm
    session$setInputs(analysis_mode = "mixture", mix_components = c("A_EtOH", "B_Water", "C_Acetone"),
                      mix_response = "Yield", mix_model = "auto", mix_goal = "max")
    session$setInputs(analyze = 1)
    expect_true(doea_special$has_results())
    session$setInputs(save_analysis = 1)
    session$setInputs(`save_modal-analysis_name` = "Mix blend", `save_modal-save_to_disk` = FALSE)
    session$setInputs(`save_modal-confirm_save_analysis` = 1)
    sa <- doe_rv$saved_analyses
    expect_length(sa, 1)
    expect_identical(sa[[1]]$type, "mixture")
    expect_identical(sa[[1]]$response_var, "Yield")
    ao <- sa[[1]]$analysis_obj
    expect_identical(ao$analysis_type, "mixture")
    expect_s3_class(ao$result, "doe_mixture_fit")
    expect_equal(ao$result$coefficients, doea_special$state$mix$coefficients)
    expect_equal(ao$params$components, c("EtOH", "Water", "Acetone"))
    expect_identical(ao$metadata$name, "Mix blend")
    expect_false(cd_has_closures(sa))

    # Taguchi
    analysis_results$input_data <- dt
    session$setInputs(analysis_mode = "taguchi", tag_factors = c("A_P", "B_T", "C_F"), tag_responses = c("Y1", "Y2", "Y3"),
                      tag_sn_type = "larger")
    session$setInputs(analyze = 2)
    session$setInputs(`save_modal-analysis_name` = "Tag SN")
    session$setInputs(`save_modal-confirm_save_analysis` = 2)
    sa <- doe_rv$saved_analyses
    expect_length(sa, 2)
    tg <- Filter(function(x) identical(x$type, "taguchi"), sa)[[1]]
    expect_identical(tg$analysis_obj$analysis_type, "taguchi")
    expect_equal(tg$analysis_obj$result$prediction, doea_special$state$tag$prediction)
    expect_null(tg$analysis_obj$result$plot)          # ggplots are dropped (rebuilt from the data)
    expect_equal(tg$analysis_obj$params$responses, c("Y1", "Y2", "Y3"))
    expect_false(cd_has_closures(sa))
    ids <- vapply(sa, function(x) as.numeric(x$id), numeric(1))
    expect_equal(sort(ids), c(1, 2))

    # Project-file round trip (app.R stores doe_rv$saved_analyses in data.rds)
    f <- tempfile(fileext = ".rds")
    saveRDS(list(doe_saved_analyses = sa), f)
    back <- readRDS(f)$doe_saved_analyses
    expect_equal(back[[1]]$analysis_obj$result$coefficients, sa[[1]]$analysis_obj$result$coefficients)
    expect_equal(back[[2]]$analysis_obj$result$sn, sa[[2]]$analysis_obj$result$sn)
    expect_true(file.size(f) < 2e6)
  }))
})

test_that("the Desirability module ignores saved mixture / Taguchi analyses and handles categorical factors", {
  env <- cd_module_env("server_modules/doe_desir_server.R")
  withr::local_dir(shiny_app_dir)
  mods <- cd_mods()
  setups <- lapply(mods, function(a) {
    a$metadata <- list(name = a$results$final$Misc$Response, timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                       parameters = list(response_var = a$results$final$Misc$Response), input_data = a$results$initial$Orig_Data)
    a
  })
  special <- list(
    list(id = 1, name = "mixture_one", timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), filepath = NULL, response_var = "Yield",
         type = "mixture", analysis_obj = list(analysis_type = "mixture", result = list(), metadata = list(timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S")))),
    list(id = 2, name = "taguchi_one", timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), filepath = NULL, response_var = "Y1",
         type = "taguchi", analysis_obj = list(analysis_type = "taguchi", result = list(), metadata = list(timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S")))),
    list(id = 3, name = "rsm_yield", timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), filepath = NULL, response_var = "Yield",
         type = "rsm", analysis_obj = setups$Yield))
  doe_rv <- shiny::reactiveValues(saved_designs = list(), saved_analyses = special)
  srv <- cd_bind(env$doe_desir_server, defaults = list(dtype = "uncoded", modbase = "final", optmet = "optim", kmed = "NA",
                                                       spts_random = 10, spts_data = 3, use_default_ranges = TRUE),
                 i18n = cd_i18n, tablang = function() list(), doe_rv = doe_rv)
  cd_quiet(shiny::testServer(srv, {
    session$flushReact()
    av <- desir_data$available_setups
    expect_true("session://3" %in% av)
    expect_false(any(c("session://1", "session://2") %in% av))
    expect_true(desir_data$n_special >= 2)
    expect_match(paste(output$analysis_selection_ui$html), "mixture / Taguchi analysis(es) not listed", fixed = TRUE)

    # Categorical analyses: no range input for the categorical factor, a note instead
    desir_data$loaded_setups_data <- setups
    session$setInputs(dtype = "uncoded", use_default_ranges = FALSE)
    html <- paste(output$factor_range_ui$html)
    expect_match(html, "fac_min_A", fixed = TRUE)
    expect_false(grepl("fac_min_C", html, fixed = TRUE))
    expect_match(html, "every level combination is optimised", fixed = TRUE)

    lims <- list(cd_dsrng$Yield, cd_dsrng$Purity)
    for (i in 1:2) {
      args <- list(lims[[i]][1], lims[[i]][2], "max", 1, 1)
      names(args) <- paste0(c("lower_", "upper_", "obj_", "weight1_", "importance_"), i)
      do.call(session$setInputs, args)
    }
    session$setInputs(use_default_ranges = TRUE, kmed = "NA", spts_random = 8, spts_data = 3, optmet = "optim", modbase = "final")
    session$setInputs(calculate = 1)
    dr <- desir_data$desir_result
    expect_false(is.null(dr))
    expect_equal(dr$combination_summary$C_Solvent[1], "Water")
    expect_equal(dr$unique_solutions$C_Solvent[1], "Water")
    expect_match(paste(output$cat_combos_ui$html), "Categorical Level Combinations", fixed = TRUE)
    expect_true(nzchar(paste(output$cat_combos_table)))
    expect_true(nzchar(paste(output$unique_solutions_table)))

    # Overlay: level selector, default = best level; switching the level re-evaluates the surfaces
    session$setInputs(ov_x = "A", ov_y = "B")
    expect_match(paste(output$ov_controls_ui$html), "ov_lvl_C", fixed = TRUE)
    ds <- ov_desir_surface()
    expect_equal(unname(ds$levels), "Water")
    expect_match(paste(output$ov_info_ui$html), "C_Solvent = Water", fixed = TRUE)
    session$setInputs(ov_lvl_C = "Ethanol")
    ds2 <- ov_desir_surface()
    expect_equal(unname(ds2$levels), "Ethanol")
    expect_true(max(ds2$grid$DO) < max(ds$grid$DO))
    sw <- ov_sweet()
    expect_true(is.numeric(sw$feasible_fraction))
    expect_false(is.null(output$ov_sweet_plot))
    # PDF report includes the per-combination table
    secs <- .desir_sections(plots = FALSE)
    expect_true("Categorical Level Combinations" %in% vapply(secs, function(s) s$title, character(1)))
  }))
})
