# Phase 6b DoE: categorical factors in doe_analyze()/predict_doe()/doe_surface(), mixture model selection / trace /
# optimum blend, Taguchi additive prediction, and the DoE Analysis (mixture + Taguchi modes) and DoE Design
# (categorical factors) module servers (shiny::testServer).

p6b_quiet <- function(expr) { out <- NULL; utils::capture.output(out <- suppressWarnings(suppressMessages(expr))); out }

# 3^2 factorial in P, T run at each level of a categorical solvent factor
p6b_cat_data <- function(levels = c("Ethanol", "Water"), sd = 0.05, seed = 2) {
  ff <- p6b_quiet(doe_ffd(levels = 3, factors = 2, fnames = c("P", "T"), flims = list(c(100, 300), c(35, 65)), randomize = FALSE))$doe[[1]]
  k <- length(levels)
  d <- do.call(rbind, lapply(seq_len(k), function(j) cbind(ff, C = seq(-1, 1, length.out = k)[j], C_Solvent = levels[j], stringsAsFactors = FALSE)))
  d$Run <- seq_len(nrow(d))
  set.seed(seed)
  d$noise <- rnorm(nrow(d), sd = sd)
  d
}

test_that("numeric-only designs give identical doe_analyze results with cat_facs = 'auto', 'none' and NULL", {
  d <- doex[["ccd3"]][["data"]]
  args <- list(doe = d, uc_facs = c("P_bar", "T_degC", "EtOH_gmin"), resp_var = "ExtYield", time_var = "Actual_Order",
               mod_order = 2, trim_method = "both", p_cutoff = 0.1, verbose = FALSE)
  r_auto <- p6b_quiet(do.call(doe_analyze, args))
  r_none <- p6b_quiet(do.call(doe_analyze, c(args, cat_facs = "none")))
  r_null <- p6b_quiet(do.call(doe_analyze, c(args, list(cat_facs = NULL))))
  expect_identical(r_auto$results, r_none$results)
  expect_identical(r_auto$results, r_null$results)
  expect_identical(r_auto$statements, r_none$statements)
  expect_null(r_auto$models$final$cat_info)
  expect_null(r_auto$results$final$Model_Metrics$Categorical)
  expect_false(is.null(r_auto$results$final$Model_Metrics$Canonical_Analysis))
  # Fixed reference values of this analysis (unchanged by the categorical-factor extension)
  expect_equal(unname(coef(r_auto$models$final)[1]), unname(coef(r_none$models$final)[1]))
  expect_equal(r_auto$results$final$Model_Results$Term, r_none$results$final$Model_Results$Term)
  # predict_doe / doe_surface unchanged for numeric models
  p1 <- p6b_quiet(predict_doe(r_auto, data.frame(P_bar = 250, T_degC = 50, EtOH_gmin = 5)))
  p2 <- p6b_quiet(predict_doe(r_none, data.frame(P_bar = 250, T_degC = 50, EtOH_gmin = 5)))
  expect_identical(p1, p2)
})

test_that("a two-level categorical factor is fitted with effect coding and its effects are recovered", {
  d <- p6b_cat_data()
  d$Yield <- 10 + 2 * d$A - d$B - 1.5 * d$A^2 - 0.8 * d$B^2 + 0.5 * d$A * d$B + 1.2 * d$C + 0.6 * d$A * d$C + d$noise
  res <- p6b_quiet(doe_analyze(d, uc_facs = c("A_P", "B_T", "C_Solvent"), resp_var = "Yield", time_var = "Run",
                               mod_order = 2, trim_method = "none", verbose = FALSE))
  ci <- res$models$final$cat_info
  expect_equal(names(ci), "C")
  expect_equal(ci$C$levels, c("Ethanol", "Water"))
  mr <- res$results$final$Model_Results
  # No squared term for the categorical factor; interactions with the numeric linear terms
  expect_false(any(grepl("^CC", mr$Term)))
  expect_true(all(c("C[Water]", "AC[Water]", "BC[Water]") %in% mr$Term))
  expect_equal(mr$Estimate[mr$Term == "C[Water]"], 1.2, tolerance = 0.03)
  expect_equal(mr$Estimate[mr$Term == "AC[Water]"], 0.6, tolerance = 0.03)
  expect_equal(mr$Estimate[mr$Term == "A"], 2, tolerance = 0.03)
  cat_m <- res$results$final$Model_Metrics$Categorical
  expect_equal(cat_m$effects$Effect, c(-1.2, 1.2), tolerance = 0.03)
  # Per-level canonical analysis: stationary points of the two conditional quadratic surfaces
  sb <- cat_m$stationary_by_level
  expect_equal(nrow(sb), 2)
  expect_true(all(sb$Nature == "Maximum"))
  for (lv in c("Ethanol", "Water")) {
    cc <- if (lv == "Water") 1 else -1
    b <- c(2 + 0.6 * cc, -1); B <- matrix(c(-1.5, 0.25, 0.25, -0.8), 2)
    xs <- -0.5 * solve(B, b)
    expect_equal(unname(unlist(sb[sb$Levels == paste0("C=", lv), c("A", "B")])), xs, tolerance = 0.03)
  }
  # Trad_Opt: overall maximum is at the better level; decoded level names
  to <- res$results$final$Model_Metrics$Trad_Opt
  expect_equal(to$decoded$C_Solvent[2], "Water")
  expect_equal(to$coded$C[2], 1)
  expect_equal(nrow(to$by_level), 2)
  expect_null(res$results$final$Model_Metrics$Canonical_Analysis)
  expect_true(any(grepl("Categorical", names(res$statements))))
  # Joint term tests and equations
  expect_true(all(c("C", "A:C") %in% cat_m$term_tests$Term))
  expect_match(res$results$final$Misc$Equation[["raw"]], "C\\[Water\\]")
  expect_match(res$results$final$Misc$Equation[["coded"]], "c\\[1\\]")
})

test_that("a three-level categorical factor uses two contrasts that are trimmed together", {
  d <- p6b_cat_data(levels = c("Hexane", "EtOH", "Water"), seed = 3)
  eff <- c(Hexane = -1, EtOH = 0.5, Water = 0.5)
  d$Yield <- 5 + d$A - 0.5 * d$B^2 + eff[d$C_Solvent] + 0.4 * d$A * (d$C_Solvent == "Water") + d$noise
  res <- p6b_quiet(doe_analyze(d, uc_facs = c("A_P", "B_T", "C_Solvent"), resp_var = "Yield", time_var = "Run",
                               mod_order = 2, trim_method = "both", verbose = FALSE))
  ci <- res$models$final$cat_info$C
  expect_equal(ci$levels, c("Hexane", "EtOH", "Water"))
  expect_length(ci$cols, 2)
  cat_m <- res$results$final$Model_Metrics$Categorical
  expect_equal(cat_m$effects$Effect, unname(eff), tolerance = 0.03)
  tt <- cat_m$term_tests
  expect_equal(tt$Df[tt$Term == "C"], 2)
  # Both contrasts of a term are kept or removed together
  terms <- res$results$final$Model_Results$Term
  expect_equal(sum(grepl("^C\\[", terms)), 2)
  expect_true(sum(grepl("^AC\\[", terms)) %in% c(0, 2))
  expect_true(sum(grepl("^BC\\[", terms)) %in% c(0, 2))
  # Explicit cat_facs on a numerically coded column gives the same model as the text column
  d2 <- d; d2$C_Solvent <- NULL
  r2 <- p6b_quiet(doe_analyze(d2, uc_facs = NA, resp_var = "Yield", time_var = "Run", mod_order = 2, trim_method = "none",
                              cat_facs = "C", verbose = FALSE))
  r1 <- p6b_quiet(doe_analyze(d, uc_facs = c("A_P", "B_T", "C_Solvent"), resp_var = "Yield", time_var = "Run",
                              mod_order = 2, trim_method = "none", verbose = FALSE))
  expect_equal(unname(fitted(r2$models$final)), unname(fitted(r1$models$final)))
  expect_equal(r2$models$final$cat_info$C$levels, c("-1", "0", "1"))
})

test_that("predict_doe, doe_surface and doe_cat_condition accept a fixed level of the categorical factor", {
  d <- p6b_cat_data()
  d$Yield <- 10 + 2 * d$A - d$B - 1.5 * d$A^2 - 0.8 * d$B^2 + 0.5 * d$A * d$B + 1.2 * d$C + 0.6 * d$A * d$C + d$noise
  res <- p6b_quiet(doe_analyze(d, uc_facs = c("A_P", "B_T", "C_Solvent"), resp_var = "Yield", time_var = "Run",
                               mod_order = 2, trim_method = "none", verbose = FALSE))
  b <- coef(res$models$final)
  manual <- function(a, bb, cc) unname(b["(Intercept)"] + b["A"] * a + b["B"] * bb + b["C"] * cc + b["I(A * B)"] * a * bb +
                                         b["I(A * C)"] * a * cc + b["I(B * C)"] * bb * cc + b["I(A^2)"] * a^2 + b["I(B^2)"] * bb^2)
  # Coded numeric factors + level name
  p1 <- p6b_quiet(predict_doe(res, data.frame(A = 0.5, B = -0.2, C = "Water"), coded = TRUE))
  expect_equal(p1$summary$final$Yield, manual(0.5, -0.2, 1))
  expect_equal(p1$summary$final$C_Solvent, "Water")
  # Uncoded factors + uncoded categorical name + intervals
  p2 <- p6b_quiet(predict_doe(res, data.frame(A_P = c(250, 100), B_T = c(50, 35), C_Solvent = c("Ethanol", "Water")), interval = "both"))
  expect_equal(p2$summary$final$Yield, c(manual(0.5, 0, -1), manual(-1, -1, 1)))
  expect_true(all(c("CI_lower", "PI_upper") %in% names(p2$summary$final)))
  # Coded value of the level is accepted too
  p3 <- p6b_quiet(predict_doe(res, data.frame(A = 0.5, B = -0.2, C = 1), coded = TRUE))
  expect_equal(p3$summary$final$Yield, p1$summary$final$Yield)
  expect_error(p6b_quiet(predict_doe(res, data.frame(A = 0, B = 0), coded = TRUE)), "categorical")
  # Response surface at a fixed level
  s <- doe_surface(res, x = "A_P", y = "B_T", hold = list(C_Solvent = "Water"), resolution = 11)
  expect_equal(unname(s$levels), "Water")
  g <- s$grid
  expect_equal(g$fit, manual(g$A, g$B, 1))
  expect_equal(s$stationary$nature, "Maximum")
  expect_equal(s$stationary$predicted, res$results$final$Model_Metrics$Categorical$stationary_by_level$Predicted[2])
  s0 <- doe_surface(res, resolution = 11)
  expect_equal(unname(s0$levels), "Ethanol")
  expect_equal(s0$grid$fit, manual(s0$grid$A, s0$grid$B, -1))
  expect_error(doe_surface(res, x = "C_Solvent", y = "A_P"), "not found")
  # Numeric-only model conditioned on the level
  fx <- doe_cat_condition(res, levels = c(Solvent = "Water"))
  expect_null(fx$models$final$cat_info)
  nd <- data.frame(A = c(0.3, -0.7), B = c(0.1, 0.9))
  expect_equal(unname(predict(fx$models$final, newdata = nd)), manual(nd$A, nd$B, 1))
  expect_equal(fx$models$final$realnames, c("A_P", "B_T"))
})

test_that("doe_set_categorical maps coded levels to names and splits 2-level centre points", {
  f <- p6b_quiet(doe_ffd(levels = 2, factors = 3, cpts = 2, fnames = c("P", "T", "Solvent"),
                         flims = list(c(100, 300), c(35, 65), c(0, 1)), randomize = FALSE))
  f2 <- doe_set_categorical(f, list(Solvent = c("Ethanol", "Water")))
  d <- f2$doe[[1]]
  expect_equal(sort(unique(d$C)), c(-1, 1))
  expect_equal(d$C_Solvent, ifelse(d$C < 0, "Ethanol", "Water"))
  expect_equal(sum(d$A == 0), 2)
  expect_equal(sort(d$C_Solvent[d$A == 0]), c("Ethanol", "Water"))
  expect_match(f2$description, "CATEGORICAL FACTOR C \\(Solvent\\) WITH LEVELS: Ethanol, Water")
  expect_error(doe_set_categorical(f, list(Solvent = c("a", "b", "c", "d"))), "distinct coded levels")
  f3 <- p6b_quiet(doe_ffd(levels = 3, factors = 2, fnames = c("P", "Origin"), flims = list(c(1, 2), c(0, 1)), randomize = FALSE))
  d3 <- doe_set_categorical(f3, list(B = c("TR", "BR", "IN")))$doe[[1]]
  expect_equal(d3$B_Origin, c("TR", "BR", "IN")[d3$B + 2])
})

test_that("mixture auto model selection, Cox trace and the optimum blend", {
  mix <- p6b_quiet(doe_mixture(c("EtOH", "Water", "Acetone"), type = "simplex_centroid", augment = "axial", randomize = FALSE))
  d <- mix$doe[[1]]
  d$Yield <- 10 * d$A_EtOH + 6 * d$B_Water + 4 * d$C_Acetone + 8 * d$A_EtOH * d$B_Water
  fit <- doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yield", model = "auto")
  expect_equal(fit$model_type, "quadratic")
  expect_equal(nrow(fit$model_comparison), 3)
  expect_true(fit$model_comparison$Selected[2])
  # Default model is unchanged
  expect_equal(doe_mixture_fit(d, c("EtOH", "Water", "Acetone"), "Yield")$model_type, "linear")
  # Cox trace through the centroid: ratios of the other components stay constant
  tr <- doe_mixture_trace(fit)
  expect_equal(unname(tr$reference$blend), rep(1 / 3, 3), tolerance = 1e-8)
  te <- tr$data[tr$data$Component == "EtOH", ]
  expect_equal(te$Water, te$Acetone)
  expect_equal(te$Predicted, 10 * te$EtOH + 6 * te$Water + 4 * te$Acetone + 8 * te$EtOH * te$Water, tolerance = 1e-8)
  expect_s3_class(tr$plot, "ggplot")
  # Optimum: maximise 10a + 6b + 4c + 8ab on the simplex -> c = 0, a = 0.75, y = 10.5
  op <- doe_mixture_optimum(fit, goal = "max")
  expect_equal(unname(op$blend), c(0.75, 0.25, 0), tolerance = 1e-4)
  expect_equal(op$predicted, 10.5, tolerance = 1e-6)
  op_min <- doe_mixture_optimum(fit, goal = "min")
  expect_equal(unname(op_min$blend), c(0, 0, 1), tolerance = 1e-4)
  # With at least 20% acetone: a + b = 0.8, maximise 10a + 6b + 0.8 + 8ab -> a = (8 * 0.8 + 4) / 16 = 0.65
  op_b <- doe_mixture_optimum(fit, goal = "max", lower = c(Acetone = 0.2))
  expect_equal(unname(op_b$blend), c(0.65, 0.15, 0.2), tolerance = 1e-4)
  expect_error(doe_mixture_optimum(fit, lower = c(EtOH = 0.6, Water = 0.6)), "no feasible")
})

test_that("Taguchi additive prediction and S/N ANOVA", {
  tm <- p6b_quiet(doe_tm(levels = 3, factors = 3, fnames = c("P", "T", "F"), flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE))
  d <- tm$doe[[1]]
  set.seed(1)
  d$Y1 <- 5 + d$A + rnorm(nrow(d), sd = 0.2)
  d$Y2 <- 5 + d$A + rnorm(nrow(d), sd = 0.2)
  sn <- doe_taguchi_sn(d, factors = c("A_P", "B_T", "C_F"), responses = c("Y1", "Y2"), type = "larger")
  g <- mean(sn$sn$SN)
  best <- sn$response_table$Best_Mean_SN
  expect_equal(sn$prediction$Predicted_SN, g + sum(best - g))
  expect_equal(sn$prediction$P, "300")
  expect_equal(sum(sn$anova$Sum_Sq[1:3]) + sn$anova$Sum_Sq[4], sn$anova$Sum_Sq[5])
  expect_equal(sn$anova$Contribution_pct[5], 100)
  expect_true(sn$anova$Contribution_pct[1] > 90)
  expect_s3_class(sn$plot_means, "ggplot")
})

# ------------------------------------------------------------------------------------------------------
# Module servers (shiny::testServer)
# ------------------------------------------------------------------------------------------------------
p6b_module_env <- function(modules) {
  for (p in c("shiny", "DT", "plotly", "ggplot2", "shinyjs", "shinyWidgets", "dplyr", "jsonlite", "rhandsontable", "withr",
              "shinydashboard", "shinydashboardPlus")) skip_if_not_installed(p)
  skip_if(shiny_app_dir == "" || !dir.exists(shiny_app_dir), "Shiny app directory not found")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny); library(DT); library(plotly); library(ggplot2); library(shinyjs); library(dplyr); library(rhandsontable)
    library(shinydashboard); library(shinydashboardPlus)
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
p6b_i18n <- function() {
  structure(list(t = function(key) key, get_translation_language = function() "en",
                 set_translation_language = function(lang) invisible(NULL)), class = "Translator")
}
p6b_bind <- function(fun, ...) {
  extra <- list(...)
  for (nm in names(extra)) formals(fun)[nm] <- list(extra[[nm]])
  fun
}

test_that("DoE Analysis UI builds with the analysis-mode panels and the mixture / Taguchi tabs", {
  env <- p6b_module_env("ui_modules/doe_analysis_ui.R")
  withr::local_dir(shiny_app_dir)
  ui <- p6b_quiet(env$doe_analysis_ui("doe_analysis", defaults = list(data_source = "csv"), i18n = p6b_i18n()))
  html <- as.character(ui)
  for (id in c("analysis_mode_ui", "special_vars_ui", "special_params_ui", "mix_tabs", "tag_tabs", "mix_ternary_plot",
               "mix_trace_plot", "mix_opt_table", "tag_sn_plot", "tag_pred_table", "cat_facs_ui", "has_any_results"))
    expect_match(html, id, fixed = TRUE)
})

test_that("DoE Analysis module: mixture mode fits, plots, optimises and exports", {
  env <- p6b_module_env("server_modules/doe_analysis_server.R")
  withr::local_dir(shiny_app_dir)
  i18n <- p6b_i18n()
  doe_rv <- shiny::reactiveValues(saved_designs = list(), saved_analyses = list())
  srv <- p6b_bind(env$doe_analysis_server, defaults = list(mod_order = 2, trim_method = "none"),
                  i18n = i18n, tablang = function() list(), doe_rv = doe_rv)
  mix <- p6b_quiet(doe_mixture(c("EtOH", "Water", "Acetone", "Hexane"), type = "simplex_centroid", randomize = FALSE))
  d <- mix$doe[[1]]
  d$Actual_Order <- seq_len(nrow(d))
  d$Yield <- 10 * d$A_EtOH + 6 * d$B_Water + 4 * d$C_Acetone + 3 * d$D_Hexane + 8 * d$A_EtOH * d$B_Water
  # Mode detection used when a design is loaded
  expect_equal(env$doea_detect_mode(d, "mixture"), "mixture")
  expect_equal(env$doea_detect_mode(d), "mixture")
  expect_equal(env$doea_detect_mode(doex[["ccd3"]][["data"]]), "rsm")
  expect_equal(env$doea_detect_mode(NULL, "tm"), "taguchi")
  p6b_quiet(shiny::testServer(srv, {
    analysis_results$input_data <- d
    session$setInputs(analysis_mode = "mixture", mix_components = c("A_EtOH", "B_Water", "C_Acetone", "D_Hexane"),
                      mix_response = "Yield", mix_model = "auto", mix_goal = "max")
    session$setInputs(analyze = 1)
    fit <- doea_special$state$mix
    expect_s3_class(fit, "doe_mixture_fit")
    expect_equal(fit$components, c("EtOH", "Water", "Acetone", "Hexane"))
    expect_equal(fit$model_type, "quadratic")
    expect_null(analysis_results$analysis_result)
    expect_true(doea_special$has_results())
    expect_match(paste(unlist(output$mix_fit_stats), collapse = " "), "auto-selected")
    expect_true(nzchar(paste(output$mix_coef_table)))
    expect_true(nzchar(paste(output$mix_anova_table)))
    # Ternary plot of 3 of the 4 components with Hexane held at 0.1
    session$setInputs(mix_tern_1 = "EtOH", mix_tern_2 = "Water", mix_tern_3 = "Acetone", mix_hold_Hexane = 0.1)
    tp <- doea_special$reactives$mix_ternary_plot()
    expect_s3_class(tp, "ggplot")
    expect_match(tp$labels$subtitle, "Hexane = 0.1")
    expect_false(is.null(output$mix_ternary_plot$src))
    expect_s3_class(doea_special$reactives$mix_trace_plot(), "ggplot")
    expect_false(is.null(output$mix_trace_plot$src))
    # Optimum blend: maximum of 10a + 6b + 8ab at a = 0.75, b = 0.25
    session$setInputs(mix_lo_EtOH = 0, mix_hi_EtOH = 1, mix_lo_Water = 0, mix_hi_Water = 1,
                      mix_lo_Acetone = 0, mix_hi_Acetone = 1, mix_lo_Hexane = 0, mix_hi_Hexane = 1)
    op <- doea_special$reactives$mix_opt()
    expect_equal(unname(op$blend), c(0.75, 0.25, 0, 0), tolerance = 1e-3)
    expect_equal(op$predicted, 10.5, tolerance = 1e-4)
    session$setInputs(mix_goal = "min")
    expect_equal(unname(doea_special$reactives$mix_opt()$blend), c(0, 0, 0, 1), tolerance = 1e-3)
    expect_match(paste(unlist(output$mix_opt_summary), collapse = " "), "Minimum")
    # Exports
    pdf_file <- output$export_pdf
    expect_true(file.exists(pdf_file) && file.size(pdf_file) > 5000)
    csv <- readLines(output$export_csv, encoding = "UTF-8", warn = FALSE)
    expect_true(any(grepl("Optimum Blend", csv)) && any(grepl("Model Coefficients", csv)) && any(grepl("Trace Plot", csv)))
  }))
})

test_that("DoE Analysis module: Taguchi mode computes S/N, best levels and exports", {
  env <- p6b_module_env("server_modules/doe_analysis_server.R")
  withr::local_dir(shiny_app_dir)
  i18n <- p6b_i18n()
  doe_rv <- shiny::reactiveValues(saved_designs = list(), saved_analyses = list())
  srv <- p6b_bind(env$doe_analysis_server, defaults = list(mod_order = 2, trim_method = "none"),
                  i18n = i18n, tablang = function() list(), doe_rv = doe_rv)
  tm <- p6b_quiet(doe_tm(levels = 3, factors = 3, fnames = c("P", "T", "F"), flims = list(c(100, 300), c(35, 65), c(2, 4)), randomize = FALSE))
  d <- tm$doe[[1]]
  d$Actual_Order <- seq_len(nrow(d))
  set.seed(5)
  d$Y1 <- 5 + d$A - 0.5 * d$B + rnorm(nrow(d), sd = 0.1)
  d$Y2 <- 5 + d$A - 0.5 * d$B + rnorm(nrow(d), sd = 0.1)
  d$Y3 <- 5 + d$A - 0.5 * d$B + rnorm(nrow(d), sd = 0.1)
  ref <- doe_taguchi_sn(d, factors = c("A_P", "B_T", "C_F"), responses = c("Y1", "Y2", "Y3"), type = "larger")
  p6b_quiet(shiny::testServer(srv, {
    analysis_results$input_data <- d
    session$setInputs(analysis_mode = "taguchi", tag_factors = c("A_P", "B_T", "C_F"), tag_responses = c("Y1", "Y2", "Y3"),
                      tag_sn_type = "larger")
    session$setInputs(analyze = 1)
    r <- doea_special$state$tag
    expect_false(is.null(r))
    expect_equal(r$prediction$Predicted_SN, ref$prediction$Predicted_SN)
    expect_equal(unname(r$best_levels), c("300", "35", ref$best_levels[["F"]]))
    expect_null(analysis_results$analysis_result)
    expect_match(paste(unlist(output$tag_pred_summary), collapse = " "), "dB")
    expect_true(nzchar(paste(output$tag_response_table)))
    expect_false(is.null(output$tag_sn_plot$src))
    expect_false(is.null(output$tag_means_plot$src))
    pdf_file <- output$export_pdf
    expect_true(file.exists(pdf_file) && file.size(pdf_file) > 5000)
    csv <- readLines(output$export_csv, encoding = "UTF-8", warn = FALSE)
    expect_true(any(grepl("Best Level Combination", csv)) && any(grepl("S/N ANOVA", csv)))
    # Nominal-the-best with one replicate column is rejected (no result change)
    session$setInputs(tag_sn_type = "nominal", tag_responses = "Y1")
    session$setInputs(analyze = 2)
    expect_equal(doea_special$state$tag$type, "larger")
  }))
})

test_that("DoE Analysis module: RSM mode fits a categorical factor and reports it", {
  env <- p6b_module_env("server_modules/doe_analysis_server.R")
  withr::local_dir(shiny_app_dir)
  i18n <- p6b_i18n()
  doe_rv <- shiny::reactiveValues(saved_designs = list(), saved_analyses = list())
  srv <- p6b_bind(env$doe_analysis_server, defaults = list(mod_order = 2, trim_method = "none"),
                  i18n = i18n, tablang = function() list(), doe_rv = doe_rv)
  d <- p6b_cat_data()
  d$Yield <- 10 + 2 * d$A - d$B - 1.5 * d$A^2 + 1.2 * d$C + d$noise
  d$noise <- NULL
  d$Standard_Order <- NULL
  expect_equal(env$doea_cat_facs(d), "C")
  expect_equal(env$doea_cat_facs(doex[["ccd3"]][["data"]]), "auto")
  p6b_quiet(shiny::testServer(srv, {
    analysis_results$input_data <- d
    session$setInputs(analysis_mode = "rsm", response_var = "Yield", time_var = "Run", mod_order = "2", p_cutoff = 0.1,
                      trim_method = "none", ss_type = "I", boxcox = "off", block_col = "auto")
    session$setInputs(analyze = 1)
    res <- analysis_results$analysis_result
    expect_false(is.null(res))
    expect_equal(names(res$models$final$cat_info), "C")
    expect_match(paste(unlist(output$final_model_summary), collapse = " "), "Categorical factors:")
    expect_true(nzchar(paste(output$minmax_comparison)))
    pdf_file <- output$export_pdf
    expect_true(file.exists(pdf_file) && file.size(pdf_file) > 5000)
    csv <- readLines(output$export_csv, encoding = "UTF-8", warn = FALSE)
    expect_true(any(grepl("Categorical factor levels", csv)))
  }))
})

test_that("DoE Design module: categorical factors in full factorial and D-optimal designs", {
  env <- p6b_module_env("server_modules/doe_design_server.R")
  withr::local_dir(shiny_app_dir)
  i18n <- p6b_i18n()
  doe_rv <- shiny::reactiveValues(saved_designs = list())
  srv <- p6b_bind(env$doe_design_server, defaults = list(design_type = "bbd", factors = 3, cpts = 0, randomize = TRUE),
                  i18n = i18n, tablang = function() list(), doe_rv = doe_rv)
  p6b_quiet(shiny::testServer(srv, {
    # 2-level full factorial with a categorical solvent factor and 2 centre points
    session$setInputs(design_type = "ffd", factors = 3, ffd_levels = 2, cpts = 2, randomize = FALSE,
                      factor_name_1 = "P", factor_name_2 = "T", factor_name_3 = "Solvent",
                      factor_min_1 = 100, factor_max_1 = 300, factor_min_2 = 35, factor_max_2 = 65,
                      factor_cat_3 = TRUE, factor_levels_3 = "Ethanol, Water")
    session$setInputs(calculate = 1)
    d <- design_results$design_data
    expect_equal(nrow(d), 10)
    expect_setequal(unique(d$C_Solvent), c("Ethanol", "Water"))
    expect_equal(sort(unique(d$C)), c(-1, 1))
    expect_match(translate_design_description(design_results$design_description, i18n), "categorical factor C \\(Solvent\\) with levels: Ethanol, Water")
    expect_match(paste(unlist(output$factor_inputs), collapse = " "), "factor_levels_3")
    # Wrong number of level names for a 2-level design -> no new design
    session$setInputs(factor_levels_3 = "Ethanol, Water, Acetone")
    session$setInputs(calculate = 2)
    expect_equal(nrow(design_results$design_data), 10)
    # D-optimal with a two-level categorical factor
    session$setInputs(design_type = "doptimal", factors = 3, dopt_model = "quadratic", dopt_runs = 14, dopt_use_con = FALSE,
                      factor_levels_3 = "Brazil, Turkey")
    session$setInputs(calculate = 3)
    d <- design_results$design_data
    expect_equal(nrow(d), 14)
    expect_setequal(unique(d$C_Solvent), c("Brazil", "Turkey"))
    expect_true(all(d$C %in% c(-1, 1)))
    # The design is analysable with the categorical factor detected from its text levels
    d$Actual_Order <- seq_len(nrow(d))
    set.seed(9)
    d$Y <- NULL
    d$Yield <- 3 + 0.01 * d$A_P - 0.02 * d$B_T + ifelse(d$C_Solvent == "Turkey", 0.5, 0) + rnorm(nrow(d), sd = 0.01)
    res <- p6b_quiet(doe_analyze(d, uc_facs = c("A_P", "B_T", "C_Solvent"), resp_var = "Yield", time_var = "Actual_Order",
                                 mod_order = 1, trim_method = "none", verbose = FALSE))
    expect_equal(res$results$final$Model_Metrics$Categorical$effects$Effect, c(-0.25, 0.25), tolerance = 0.02)
  }))
})
