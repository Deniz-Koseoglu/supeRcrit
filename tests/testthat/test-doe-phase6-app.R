# Phase 6 DoE app integration: exercise the DoE Design / Analysis / Desirability module servers with shiny::testServer
# (mixture + D-optimal generation, hard-to-change ordering, augmentation, design evaluation, SS type / Box-Cox /
# blocks in the analysis, response importance in the desirability module).

phase6_module_env <- function(modules) {
  for (p in c("shiny", "DT", "plotly", "ggplot2", "shinyjs", "shinyWidgets", "dplyr", "jsonlite", "rhandsontable", "withr")) skip_if_not_installed(p)
  skip_if(shiny_app_dir == "" || !dir.exists(shiny_app_dir), "Shiny app directory not found")
  suppressWarnings(suppressPackageStartupMessages({
    library(shiny); library(DT); library(plotly); library(ggplot2); library(shinyjs); library(dplyr); library(rhandsontable)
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

mock_i18n <- function() {
  structure(list(t = function(key) key, get_translation_language = function() "en",
                 set_translation_language = function(lang) invisible(NULL)), class = "Translator")
}

# A copy of a module server whose extra arguments are baked in as defaults, so that testServer() (which calls
# server functions as f(input, output, session)) evaluates the test expression inside the module's own frame
bind_module <- function(fun, ...) {
  extra <- list(...)
  for (nm in names(extra)) formals(fun)[nm] <- list(extra[[nm]])
  fun
}

# (warnings from unrelated packages - "built under R version", plotly geoms of the diagnostic plots - are muffled;
# every behaviour that matters is asserted explicitly)
quietly <- function(expr) { out <- NULL; utils::capture.output(out <- suppressWarnings(suppressMessages(expr))); out }

test_that("DoE Design module: mixture, D-optimal with constraint, HTC ordering, augmentation and evaluation", {
  env <- phase6_module_env("server_modules/doe_design_server.R")
  withr::local_dir(shiny_app_dir)
  i18n <- mock_i18n()
  doe_rv <- shiny::reactiveValues(saved_designs = list())
  srv <- bind_module(env$doe_design_server, defaults = list(design_type = "bbd", factors = 3, cpts = 0, randomize = TRUE),
                     i18n = i18n, tablang = function() list(), doe_rv = doe_rv)
  quietly(shiny::testServer(srv, {
    # --- Mixture (simplex-lattice {3,2}) ---
    session$setInputs(design_type = "mixture", factors = 3, randomize = FALSE,
                      factor_name_1 = "EtOH", factor_name_2 = "Water", factor_name_3 = "Acetone",
                      mix_lower_1 = 0, mix_lower_2 = 0, mix_lower_3 = 0, mix_upper_1 = 1, mix_upper_2 = 1, mix_upper_3 = 1,
                      mix_type = "simplex_lattice", mix_degree = 2)
    session$setInputs(calculate = 1)
    d <- design_results$design_data
    expect_equal(nrow(d), 6)
    expect_equal(unname(rowSums(d[, c("A_EtOH", "B_Water", "C_Acetone")])), rep(1, 6))
    expect_match(translate_design_description(design_results$design_description, i18n), "simplex-lattice \\{3,2\\}")
    expect_identical(eval_result()$error, "mixture")
    expect_true(nzchar(paste(output$design_table)))

    # --- D-optimal (quadratic, 9 runs) with a linear constraint P + 4 T <= 500 ---
    session$setInputs(design_type = "doptimal", factors = 2, factor_name_1 = "P", factor_name_2 = "T",
                      factor_min_1 = 100, factor_max_1 = 300, factor_min_2 = 35, factor_max_2 = 65,
                      dopt_model = "quadratic", dopt_runs = 9, dopt_use_con = TRUE,
                      dopt_con_a = 1, dopt_con_x = "1", dopt_con_b = 4, dopt_con_y = "2", dopt_con_op = "le", dopt_con_c = 500)
    session$setInputs(calculate = 2)
    d <- design_results$design_data
    expect_equal(nrow(d), 9)
    expect_true(all(d$A_P + 4 * d$B_T <= 500))
    expect_true(design_results$full_design_result$efficiency$D_efficiency > 0)
    expect_match(translate_design_description(design_results$design_description, i18n), "^D-optimal design for 2 factors")
    session$setInputs(eval_model = "quadratic", eval_region = "cube")
    ev <- eval_result()
    expect_null(ev$error)
    expect_equal(nrow(ev$vif), 5)

    # --- Fractional factorial + full fold-over -> 2^3 in two blocks; evaluation VIFs = 1 ---
    session$setInputs(design_type = "frfd", factors = 3, cpts = 0, frfd_p = 1, frfd_aliasing = "default", dopt_use_con = FALSE,
                      factor_name_1 = "P", factor_name_2 = "T", factor_name_3 = "F",
                      factor_min_3 = 2, factor_max_3 = 4, htc_enable = FALSE)
    session$setInputs(calculate = 3)
    expect_equal(nrow(design_results$design_data), 4)
    session$setInputs(aug_source = "current", aug_type = "foldover", aug_fold_factor = "all", aug_cpts = NA)
    session$setInputs(aug_run = 1)
    d <- design_results$design_data
    expect_equal(nrow(d), 8)
    expect_equal(sort(unique(d$Block)), c(1L, 2L))
    expect_equal(nrow(unique(d[, c("A", "B", "C")])), 8)
    expect_match(translate_design_description(design_results$design_description, i18n), "augmented by a full fold-over")
    session$setInputs(eval_model = "interaction")
    ev <- eval_result()
    expect_equal(ev$vif$VIF, rep(1, 6))
    expect_true(nzchar(paste(output$eval_vif_table)))

    # --- Axial augmentation of the 2^3 into a CCD ---
    session$setInputs(aug_type = "axial", aug_alpha = "rotatable", aug_cpts = 6)
    session$setInputs(aug_run = 2)
    d <- design_results$design_data
    expect_equal(nrow(d), 20)
    expect_equal(sum(abs(d$A) > 1.5), 2)
    # Exports (PDF with the evaluation section, CSV with efficiency/VIF blocks)
    session$setInputs(eval_model = "quadratic", eval_region = "sphere")
    pdf_file <- output$export_pdf
    expect_true(file.exists(pdf_file) && file.size(pdf_file) > 5000)
    csv_txt <- readLines(output$export_csv, encoding = "UTF-8", warn = FALSE)
    expect_true(any(grepl("Design Efficiency", csv_txt)) && any(grepl("Variance Inflation", csv_txt)))
    expect_true(any(grepl("Block", csv_txt)))

    # --- Hard-to-change ordering on a BBD ---
    session$setInputs(design_type = "bbd", factors = 3, cpts = 0, htc_enable = TRUE, htc_factors = "2", htc_max_wp = 0)
    session$setInputs(calculate = 4)
    d <- design_results$design_data
    expect_true(all(c("Whole_Plot", "Run_Order") %in% names(d)))
    expect_true(all(tapply(d$B_T, d$Whole_Plot, function(v) length(unique(v))) == 1))
    expect_false(is.null(design_results$htc_note))
  }))
})

test_that("DoE Analysis module: Type II SS, Box-Cox and blocks are passed to doe_analyze and reported", {
  env <- phase6_module_env("server_modules/doe_analysis_server.R")
  withr::local_dir(shiny_app_dir)
  i18n <- mock_i18n()
  doe_rv <- shiny::reactiveValues(saved_designs = list(), saved_analyses = list())
  srv <- bind_module(env$doe_analysis_server, defaults = list(mod_order = 2, trim_method = "none"),
                     i18n = i18n, tablang = function() list(), doe_rv = doe_rv)
  # Two-block CCD (factorial block + axial block) with a block shift and a log-normal response
  fl <- list(c(100, 300), c(35, 65), c(2, 4))
  ff <- quietly(doe_ffd(levels = 2, factors = 3, fnames = c("P", "T", "F"), flims = fl, randomize = FALSE))
  d <- quietly(doe_augment(ff, type = "axial", cpts = 6, randomize = FALSE))$doe[[1]]
  d$Actual_Order <- seq_len(nrow(d))
  set.seed(4)
  d$Yield <- exp(1.5 + 0.3 * d$A - 0.2 * d$B + 0.1 * d$C - 0.15 * d$A^2 + ifelse(d$Block == 2, 0.2, 0) + rnorm(nrow(d), sd = 0.03))
  d$Standard_Order <- NULL
  quietly(shiny::testServer(srv, {
    analysis_results$input_data <- d
    session$setInputs(response_var = "Yield", time_var = "Actual_Order", mod_order = "2", p_cutoff = 0.1,
                      trim_method = "none", ss_type = "II", boxcox = "auto", block_col = "auto")
    session$setInputs(analyze = 1)
    res <- analysis_results$analysis_result
    expect_false(is.null(res))
    mm <- res$results$final$Model_Metrics
    expect_equal(mm$SS_Type, "II")
    expect_false(is.null(mm$BoxCox))
    expect_false(is.null(mm$Blocks))
    expect_equal(mm$Blocks$df, 1L)
    expect_equal(analysis_results$run_params$ss_type, "II")
    expect_equal(analysis_results$run_params$boxcox, "auto")
    html <- paste(unlist(output$final_model_summary), collapse = " ")
    expect_match(html, "Type II \\(adjusted\\)")
    expect_match(html, "Box-Cox:")
    expect_match(html, "Blocks:")
    # Block-column selector offers the data columns besides auto/none
    expect_match(paste(unlist(output$block_col_ui), collapse = " "), "Block")
  }))
})

test_that("DoE Desirability module: response importance is passed to doe_desir", {
  env <- phase6_module_env("server_modules/doe_desir_server.R")
  withr::local_dir(shiny_app_dir)
  i18n <- mock_i18n()
  doe_rv <- shiny::reactiveValues(saved_designs = list(), saved_analyses = list())
  srv <- bind_module(env$doe_desir_server, defaults = list(dtype = "uncoded", modbase = "final", optmet = "optim", kmed = "NA"),
                     i18n = i18n, tablang = function() list(), doe_rv = doe_rv)
  mods <- load_internal("doe_lst1")
  resps <- vapply(mods, function(m) m$results$final$Misc$Response, character(1))
  setups <- lapply(seq_along(mods), function(i) {
    a <- mods[[i]]
    a$metadata <- list(parameters = list(response_var = resps[i]), input_data = a$results$initial$Orig_Data)
    a
  })
  names(setups) <- resps
  quietly(shiny::testServer(srv, {
    desir_data$loaded_setups_data <- setups
    lims <- list(c(0, 150), c(0, 65), c(1, 7))
    for (i in seq_along(resps)) {
      args <- list(lims[[i]][1], lims[[i]][2], "max", 1, if (i == 1) 3 else 1)
      names(args) <- paste0(c("lower_", "upper_", "obj_", "weight1_", "importance_"), i)
      do.call(session$setInputs, args)
    }
    session$setInputs(use_default_ranges = TRUE, kmed = "NA", spts_random = 5, spts_data = 2, modbase = "final",
                      optmet = "optim", dtype = "uncoded")
    session$setInputs(calculate = 1)
    dr <- desir_data$desir_result
    expect_false(is.null(dr))
    expect_equal(dr$response_lims$importance[match(resps[1], dr$response_lims$name)], 3)
    w <- dr$response_lims$importance
    dcols <- paste0("di_", dr$response_lims$name)
    expect_equal(dr$orig_data$DO, unname(apply(dr$orig_data[, dcols], 1, function(v) prod(v^w)^(1 / sum(w)))))
  }))
})
