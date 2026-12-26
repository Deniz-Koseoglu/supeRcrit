# Extraction-Kinetics Model Library Server Module
# Wraps kin_compare(), kin_uncertainty(), kin_global_fit(), kin_fit() and kin_pt_model() (R/kin_models.R,
# R/kin_uncertainty.R). Four result tabs: model comparison on one curve, parameter uncertainty of a chosen
# model, a global multi-curve fit with shared parameters, and predictive kinetics at a new pressure/temperature.

# ---- Module-level helpers (prefixed .klib_ : every app file is sourced into the global environment) -------

# Package function by name from the supeRcrit namespace: works whether or not the function is exported in the
# installed NAMESPACE (the kinetics toolbox functions are exported via roxygen; this also covers a stale build).
.klib_pkg <- function(f) get(f, envir = asNamespace("supeRcrit"), inherits = FALSE)

# Read an uploaded table (csv/txt/tsv with automatic separator, or the first sheet of an Excel file).
.klib_read_file <- function(path, name) {
  ext <- tolower(tools::file_ext(name %||% path))
  if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("Reading Excel files needs the 'readxl' package.")
    d <- as.data.frame(readxl::read_excel(path, sheet = 1))
  } else {
    first <- readLines(path, n = 1, warn = FALSE)
    sep <- if (grepl("\t", first)) "\t" else if (grepl(";", first)) ";" else ","
    d <- utils::read.table(path, header = TRUE, sep = sep, dec = if (sep == ";") "," else ".",
                           stringsAsFactors = FALSE, check.names = FALSE, comment.char = "", quote = "\"")
  }
  if (!ncol(d)) stop("The file contains no columns.")
  # Numeric columns only (text columns such as sample IDs are dropped)
  num <- lapply(d, function(v) suppressWarnings(as.numeric(if (is.character(v)) gsub(",", ".", v, fixed = TRUE) else v)))
  keep <- vapply(num, function(v) any(is.finite(v)), logical(1))
  if (sum(keep) < 2) stop("At least two numeric columns are needed.")
  out <- as.data.frame(num[keep], check.names = FALSE)
  names(out) <- make.unique(names(d)[keep])
  out
}

# Units of each model parameter: "Y" yield units, "X" abscissa units, "1/X", "Y/X" or a fixed unit.
.klib_par_units <- function(model) {
  switch(model,
    logistic = c(m0 = "Y", b = "1/X", tm = "X"),
    esquivel = c(e_lim = "Y", b = "X"),
    zekovic = c(e_lim = "Y", k = "1/X"),
    pkm = c(e_w = "Y", k_w = "1/X", e_d = "Y", k_d = "1/X"),
    spline = c(b0 = "Y", a1 = "Y/X", a2 = "Y/X", a3 = "Y/X", x1 = "X", x2 = "X"),
    hot_ball = c(De = "m²/s", y_inf = "Y"),
    shrinking_core = c(De = "m²/s", kf = "m/s", y_inf = "Y"),
    sovova_plug = c(x_u = "Y", G = "-", K = "kg/kg", k_i = "1/X"),
    sovova_mix = c(x_u = "Y", G = "-", K = "kg/kg", k_i = "1/X"),
    kubatova = c(K_D = "kg/kg", S0 = "Y"),
    character(0))
}
.klib_derived_units <- c(e_inf = "Y", x_half = "X", x_max_rate = "X", f_wash = "-", x_half_w = "X", x_half_d = "X",
                         x_cer = "X", x_fer = "X", y_cer = "Y", y_fer = "Y", rate_cer = "Y/X", rate_fer = "Y/X",
                         rate_dc = "Y/X", tau_end = "-", x95 = "X", Bi = "-", eps = "-", rho = "kg/m³",
                         Cs = "kg/m³", q0 = "kg/m³", us = "m/s",
                         t_i = "X", y0 = "Y/q", slope0 = "Y/X", q_front = "kg/kg", x_front = "X", x_t = "Y",
                         K_D_equiv = "kg/kg", q_half = "kg/kg", K_equiv = "kg/kg", K_2005 = "kg/kg", dq_mean = "kg/kg",
                         K_D_continuous = "kg/kg", K_D_stepwise = "kg/kg", S0_C0 = "-")
# Parameter held fixed by "Fix the asymptotic yield", per model (none for pkm / spline).
.klib_asym_par <- c(logistic = "m0", esquivel = "e_lim", zekovic = "e_lim", hot_ball = "y_inf", shrinking_core = "y_inf",
                    sovova_plug = "x_u", sovova_mix = "x_u", kubatova = "S0")
# Parameters shared by default in a global fit (the rate/diffusion parameters).
.klib_default_shared <- list(logistic = "b", esquivel = "b", zekovic = "k", pkm = c("k_w", "k_d"),
                             hot_ball = "De", shrinking_core = "De", sovova_plug = c("G", "k_i"),
                             sovova_mix = c("G", "k_i"), kubatova = "K_D")
.klib_model_pars <- function(model) {
  km <- .klib_pkg("kin_models")()
  trimws(strsplit(km$parameters[km$model == model], ",")[[1]])
}
# Water density (g/mL) at T (degC) and P (bar), for mass flows of subcritical water (NA if unavailable)
.klib_h2o_rho <- function(T, P) {
  v <- tryCatch(.klib_pkg("h2o_dens")(temp = T, pres = P) / 1000, error = function(e) NA_real_)
  if (length(v) == 1 && is.finite(v) && v > 0) v else NA_real_
}
# Numbers in a free-text field ("2.5, 5 7.5;10"). Separators: spaces, ';' and ', '. Inside a token a single comma is a
# decimal comma ("2,5 5 7,5" = 2.5, 5, 7.5); several commas, or a comma next to a decimal point, separate values ("2,5,7").
.klib_parse_num <- function(txt) {
  if (is.null(txt) || !length(txt) || !nzchar(trimws(txt[1]))) return(NULL)
  tok <- strsplit(trimws(gsub(",[[:space:]]+", " ", gsub(";", " ", txt[1], fixed = TRUE))), "[[:space:]]+")[[1]]
  tok <- unlist(lapply(tok, function(s) {
    nc <- nchar(gsub("[^,]", "", s))
    if (nc == 1 && !grepl(".", s, fixed = TRUE)) sub(",", ".", s, fixed = TRUE) else strsplit(s, ",", fixed = TRUE)[[1]]
  }))
  v <- suppressWarnings(as.numeric(tok))
  v <- v[is.finite(v) & v > 0]
  if (length(v)) sort(unique(v)) else NULL
}
# Bundled example file (installed package, or the source tree relative to the app folder)
.klib_example_file <- function(name) {
  f <- system.file("extdata", "examples", name, package = "supeRcrit")
  if (!nzchar(f) || !file.exists(f)) {
    f2 <- file.path("..", "extdata", "examples", name)
    if (file.exists(f2)) f <- f2
  }
  f
}
# Run conditions of the multi-temperature SWE examples (swex) for the partition models: volume flow F (mL/min), loaded
# mass m (g) and pressure P (bar) from the sources (Kim 2020 thesis Sec. 1.2 / Kim and Lim 2020: 1.5 mL/min, 1.0 g, 5 MPa;
# Jamaludin et al. 2021 Sec. 2.3: 2 mL/min, 2 g, 5 MPa; Duba et al. 2015: 2 mL/min, 2 g, 10 MPa). The mass flow is
# F x water density at each curve's T and P, so that K_D is on the mass basis of the literature. abidin is a batch
# (static) reactor (Abidin et al. 2024, Sec. 3.2): no flow.
.klib_swex_runs <- list(kim = c(F = 1.5, m = 1, P = 50), jamaludin1 = c(F = 2, m = 2, P = 50), jamaludin2 = c(F = 2, m = 2, P = 50),
                        duba1 = c(F = 2, m = 2, P = 100), duba2 = c(F = 2, m = 2, P = 100))
# Measured total content (swex c0) usable as a known S0 of the K_D model: only where c0 is the raw-material content
# (kim: 50027 ug/g, Kim 2020 thesis p.18; jamaludin2: 533.4 ug/g, Jamaludin et al. 2021 p.4). jamaludin1's c0 is a yield.
.klib_swex_s0_keys <- c("kim", "jamaludin2")
# Fractions collected every 2.5 min for 20 min (Jamaludin et al. 2021, Sec. 2.3); the 2.5-min point is not published.
.klib_swex_fractions <- list(jamaludin1 = "2.5, 5, 7.5, 10, 12.5, 15, 17.5, 20", jamaludin2 = "2.5, 5, 7.5, 10, 12.5, 15, 17.5, 20")
.klib_empty_curve <- function(n = 12) data.frame(Time_min = rep(NA_real_, n), q_kgkg = NA_real_, Yield = NA_real_)
.klib_empty_xy <- function(n = 10) data.frame(x = rep(NA_real_, n), y = NA_real_)
.klib_sig <- function(df, digits = 4) {
  df[] <- lapply(df, function(v) if (is.numeric(v)) signif(v, digits) else v)
  df
}

kin_lib_server <- function(input, output, session, defaults, i18n, tablang) {
  ns <- session$ns
  i18n_r <- reactive({ i18n })
  tr <- function(x) i18n_r()$t(x)
  defaults <- defaults %||% list()
  mi <- .klib_model_info()

  # Input value with a fallback to the module defaults (inputs rendered server-side may not exist yet).
  iv <- function(id, fb = NULL) { v <- input[[id]]; if (is.null(v)) defaults[[id]] %||% fb else v }
  nv <- function(id, fb = NA_real_) { v <- suppressWarnings(as.numeric(iv(id, fb))[1]); if (length(v)) v else NA_real_ }

  # ---- Display units (pressure / temperature) ---------------------------------------------------------------
  # The curves' P/T, the run table and the package calls stay in bar / degC; inputs, tables and plots show the
  # preferred units (utils/units.R; kin_u_* helpers in utils/kinetic_helpers.R).
  ust <- kin_u_tracker()
  uq <- c(pres = "P", temp = "T", gc_pres = "P", gc_temp = "T", pt_new_pres = "P", pt_new_temp = "T")
  # Internal value of a P/T input (nv() for the others)
  unv <- function(id, fb = NA_real_) { v <- kin_u_read(ust, id, uq[[id]], iv(id, fb)); v <- suppressWarnings(as.numeric(v)[1])
                                       if (length(v)) v else NA_real_ }
  kin_u_sync_inputs(input, session, ust, list(
    list(id = "pres", q = "P", key = "Pressure (bar)", min = 1,
         help = "Extraction pressure; the shrinking-core model computes the CO2 density from P and T."),
    list(id = "temp", q = "T", key = "Temperature (°C)", help = "Extraction temperature."),
    list(id = "gc_pres", q = "P", key = "Pressure (bar)", help = "Pressure of this run (needed for P/T predictions)."),
    list(id = "gc_temp", q = "T", key = "Temperature (°C)", help = "Temperature of this run (needed for P/T predictions)."),
    list(id = "pt_new_pres", q = "P", key = "New pressure (bar)", help = "Pressure at which to predict the extraction curve."),
    list(id = "pt_new_temp", q = "T", key = "New temperature (°C)", help = "Temperature at which to predict the extraction curve.")
  ), i18n)
  # Run table (rhandsontable): rv$pt_src / rv$pt_cur hold bar / degC; the table shows the displayed units. pt_shown
  # is the unit the table was last rendered in (its edits are read back in that unit).
  pt_shown <- new.env(parent = emptyenv()); pt_shown$u <- list(P = "bar", T = "C")
  pt_conv <- function(d, fun, u) {
    if (!is.data.frame(d)) return(d)
    if ("pres" %in% names(d)) d$pres <- fun(suppressWarnings(as.numeric(d$pres)), "P", unit = u$P)
    if ("temp" %in% names(d)) d$temp <- fun(suppressWarnings(as.numeric(d$temp)), "T", unit = u$T)
    d
  }
  # "300 bar, 50 C" condition labels of kin_pt_model() in the displayed units
  pt_condition <- function(cv) {
    if (kin_u_is_default() || !all(c("pres", "temp") %in% names(cv))) return(cv$condition)
    paste0(signif(u_out(cv$pres, "P"), 6), " ", u_lab("P"), ", ", signif(u_out(cv$temp, "T"), 6), " ", u_lab("T"))
  }
  mlabel <- function(m) if (m %in% names(mi)) tr(mi[[m]][["name"]]) else m
  mlabel_full <- function(m) if (m %in% names(mi)) paste0(tr(mi[[m]][["name"]]), " (", mi[[m]][["cite"]], ")") else m
  unit_str <- function(u, xu) {
    yu <- tr("yield units")
    switch(u, Y = yu, X = xu, "1/X" = paste0("1/", xu), "Y/X" = paste0(yu, "/", xu), "Y/q" = paste0(yu, "/(kg/kg)"),
           "-" = tr("dimensionless"), u)
  }
  x_unit <- function(x_type) if (identical(x_type, "q")) "kg/kg" else "min"
  x_label <- function(x_type) if (identical(x_type, "q")) tr("Specific solvent q (kg/kg)") else tr("Time (min)")
  dt_opts <- function(...) utils::modifyList(list(dom = "t", pageLength = 100, scrollX = TRUE, language = tablang()), list(...))
  alert_box <- function(msgs, cls = "alert-warning", icon_name = "triangle-exclamation", title = NULL) {
    msgs <- unique(msgs[nzchar(msgs)])
    if (!length(msgs)) return(NULL)
    div(class = paste("alert", cls), style = "padding: 8px 12px; margin-bottom: 10px; font-size: 13px;",
      if (!is.null(title)) tags$strong(icon(icon_name), " ", title),
      tags$ul(style = "margin: 4px 0 0 0; padding-left: 18px;", lapply(msgs, tags$li)))
  }
  kpi <- function(label, value, color = "#00a65a") {
    div(class = "col-sm-4", style = "padding: 4px;",
      div(style = paste0("background:", color, "; color:white; border-radius:4px; padding:8px 12px; min-height:72px;"),
        div(style = "font-size: 20px; font-weight: bold; line-height: 1.2;", value),
        div(style = "font-size: 12.5px; opacity: 0.95;", label)))
  }
  # Run code, collecting warnings and messages (muffled) for display.
  collect <- function(expr) {
    msgs <- character(0)
    val <- withCallingHandlers(expr,
      warning = function(w) { msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning") },
      message = function(m) { msgs <<- c(msgs, trimws(conditionMessage(m))); invokeRestart("muffleMessage") })
    list(value = val, msgs = unique(msgs))
  }

  rv <- reactiveValues(
    curve_src = .klib_empty_curve(), curve_cur = .klib_empty_curve(), curve_names = names(.klib_empty_curve()),
    x_def = "Time_min", y_def = "Yield",
    cmp = NULL, cmp_msgs = character(0), cmp_meta = NULL,
    unc = NULL, unc_model = NULL, unc_pending = NULL,
    gcurves = list(), gc_src = .klib_empty_xy(), gc_cur = .klib_empty_xy(),
    glob = NULL, glob_msgs = character(0),
    pt_src = NULL, pt_cur = NULL, pt = NULL, pt_msgs = character(0), pt_ver = 0,
    reg_meta = data.frame(curve = character(0), flow = numeric(0), mass = numeric(0), stringsAsFactors = FALSE),
    reg_src = NULL, reg = NULL, reg_msgs = character(0), gc_key = NULL
  )

  # ---- Help, status outputs ----------------------------------------------------------------------------
  output$kin_lib_HELP <- renderUI(create_help_modal(i18n_r, "kin_lib_help_en"))
  output$has_results <- reactive(!is.null(rv$cmp) || !is.null(rv$glob) || !is.null(rv$pt) || !is.null(rv$reg))
  output$has_compare <- reactive(!is.null(rv$cmp))
  output$has_uncertainty <- reactive(!is.null(rv$unc))
  output$has_global <- reactive(!is.null(rv$glob))
  output$has_pt <- reactive(!is.null(rv$pt))
  output$has_regime <- reactive(!is.null(rv$reg))
  for (o in c("has_results", "has_compare", "has_uncertainty", "has_global", "has_pt", "has_regime"))
    outputOptions(output, o, suspendWhenHidden = FALSE)

  # ---- Main curve: table, upload, example -------------------------------------------------------------
  output$curve_table <- rhandsontable::renderRHandsontable({
    d <- rv$curve_src
    rhandsontable::rhandsontable(d, stretchH = "all", height = 260, rowHeaders = NULL, useTypes = TRUE) |>
      rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE)
  })
  observeEvent(input$curve_table, {
    d <- tryCatch(rhandsontable::hot_to_r(input$curve_table), error = function(e) NULL)
    if (is.data.frame(d)) rv$curve_cur <- as.data.frame(d, check.names = FALSE)
  })
  set_curve <- function(d, x_def = NULL, y_def = NULL) {
    d <- as.data.frame(d, check.names = FALSE)
    rv$curve_src <- d; rv$curve_cur <- d
    nm <- names(d)
    rv$x_def <- if (!is.null(x_def) && x_def %in% nm) x_def else nm[1]
    rv$y_def <- if (!is.null(y_def) && y_def %in% nm) y_def else nm[min(2, length(nm))]
    updateSelectInput(session, "x_col", choices = nm, selected = rv$x_def)
    updateSelectInput(session, "y_col", choices = nm, selected = rv$y_def)
  }
  observe({ nm <- names(rv$curve_cur); if (!identical(nm, isolate(rv$curve_names))) rv$curve_names <- nm })
  output$x_col_ui <- renderUI({
    nm <- rv$curve_names
    sel <- isolate(input$x_col); if (is.null(sel) || !sel %in% nm) sel <- isolate(rv$x_def)
    selectInput(ns("x_col"), tags$span(tr("Abscissa column"),
      input_help(tr("Column holding the time (min) or the specific solvent amount q (kg/kg)."), title = tr("Abscissa column"))),
      choices = nm, selected = sel)
  })
  output$y_col_ui <- renderUI({
    nm <- rv$curve_names
    sel <- isolate(input$y_col); if (is.null(sel) || !sel %in% nm) sel <- isolate(rv$y_def)
    selectInput(ns("y_col"), tags$span(tr("Yield column"),
      input_help(tr("Column holding the cumulative yield (any consistent unit, e.g. % or g/100 g)."), title = tr("Yield column"))),
      choices = nm, selected = sel)
  })
  outputOptions(output, "x_col_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "y_col_ui", suspendWhenHidden = FALSE)

  observeEvent(input$file_upload, {
    f <- input$file_upload; req(f)
    d <- tryCatch(.klib_read_file(f$datapath, f$name), error = function(e) {
      showNotification(paste(tr("Error loading file:"), conditionMessage(e)), type = "error"); NULL })
    if (is.null(d)) return()
    set_curve(d)
    clear_part_example()   # S0 known / fraction boundaries of a previously loaded example do not apply to new data
    showNotification(tr("Data loaded. Check the abscissa and yield columns."), type = "message")
  })
  # Empty the example-specific K_D inputs ('S0 known', 'Fraction boundaries')
  clear_part_example <- function() {
    updateNumericInput(session, "part_s0", value = NA)
    updateTextInput(session, "part_fractions", value = "")
  }

  # Validation example of the K_D model with real data: hesperidin, 120 degC (swex$kim; Kim and Lim 2020, Table 1: 62.2)
  load_kd_validation <- function() {
    ex <- supeRcrit::swex[["kim"]]
    if (is.null(ex)) return(invisible(FALSE))
    set_curve(data.frame(Time_min = ex$data$Time_min, Yield_120C = ex$data$Yield_120C), "Time_min", "Yield_120C")
    updateCheckboxInput(session, "cumulative", value = TRUE)
    updateRadioButtons(session, "x_type", selected = "time")
    kin_u_update(session, ust, "pres", "P", 50); kin_u_update(session, ust, "temp", "T", 120)   # bar / degC
    rho <- .klib_h2o_rho(120, 50)
    updateNumericInput(session, "part_flow", value = if (is.finite(rho)) round(1.5 * rho, 4) else 1.5)
    updateNumericInput(session, "part_mass", value = 1)
    updateNumericInput(session, "part_s0", value = as.numeric(ex$input_pars[["c0"]]))
    updateNumericInput(session, "part_ys", value = NA)
    updateTextInput(session, "part_fractions", value = "")
    updateRadioButtons(session, "part_kd_form", selected = "stepwise")
    updateCheckboxInput(session, "fix_yinf", value = FALSE)
    updateCheckboxGroupInput(session, "models", selected = c("kubatova", "zekovic"))
    invisible(TRUE)
  }
  load_example <- function(key) {
    if (identical(key, "kim120")) return(load_kd_validation())
    ex <- supeRcrit::sfex[[key]]
    if (is.null(ex)) return(invisible(FALSE))
    d <- ex$data
    ip <- ex$input_pars; ep <- ex$ext_pars
    m_in <- suppressWarnings(as.numeric(ip[["mass_in"]]))
    if (key == "dimic") {
      d$q_kgkg <- d$solvent_kg / (m_in / 1000)
      set_curve(d, "time_min", "yield_percent")
    } else {
      set_curve(d, names(d)[1], names(d)[2])
    }
    cum <- isTRUE(ex$add_pars[["cumulative"]]) || key == "dimic"
    if (!key %in% c("dimic")) cum <- FALSE   # Rizza et al. report per-interval yields
    updateCheckboxInput(session, "cumulative", value = cum)
    updateRadioButtons(session, "x_type", selected = "time")
    dp <- suppressWarnings(as.numeric(ip[["dp"]]))
    if (isTRUE(is.finite(dp))) updateNumericInput(session, "dp_mm", value = dp * 1000)
    pres <- suppressWarnings(as.numeric(ep[[if ("pres" %in% names(ep)) "pres" else "P"]]))
    temp <- suppressWarnings(as.numeric(ep[[if ("temp" %in% names(ep)) "temp" else "T"]]))
    if (isTRUE(is.finite(pres))) kin_u_update(session, ust, "pres", "P", pres)   # example data: bar / degC
    if (isTRUE(is.finite(temp))) kin_u_update(session, ust, "temp", "T", temp)
    if (isTRUE(is.finite(m_in))) updateNumericInput(session, "sc_mass_in", value = m_in)
    for (k in c("L", "D")) {
      v <- suppressWarnings(as.numeric(ip[[k]]))
      if (isTRUE(is.finite(v))) updateNumericInput(session, paste0("sc_", k), value = v)
    }
    por <- suppressWarnings(as.numeric(ip[["porosity"]]))
    if (isTRUE(is.finite(por) && por > 0 && por < 1)) updateNumericInput(session, "sc_eps", value = por)
    if (key == "dimic") updateNumericInput(session, "sc_flow", value = round(as.numeric(ep[["flow"]]) * 1000 / 60, 3))
    # Partition models: run flow and mass; seed oil = solubility-limited (Sovova 2005, Type A): solubility limit from the
    # initial straight section e = q*ys (Eq. 55), in yield units per unit q (about 1.12 for cherry seed oil)
    updateNumericInput(session, "part_s0", value = NA)
    updateTextInput(session, "part_fractions", value = "")
    if (key == "dimic") {
      updateNumericInput(session, "part_flow", value = round(as.numeric(ep[["flow"]]) * 1000 / 60, 3))
      if (isTRUE(is.finite(m_in))) updateNumericInput(session, "part_mass", value = m_in)
      ys <- tryCatch(unname(stats::coef(stats::lm(yield_percent ~ 0 + q_kgkg, data = d[2:4, ]))), error = function(e) NA_real_)
      updateNumericInput(session, "part_ys", value = if (isTRUE(is.finite(ys) && ys > 0)) signif(ys, 3) else NA)
    } else {
      updateNumericInput(session, "part_ys", value = NA)
      if (any(.klib_partition_models %in% (input$models %||% character(0))))   # Rizza et al.: variable volumetric flow
        showNotification(tr("The partition models need a constant specific flow: enter the solvent flow and the loaded mass (Model Constants), or use the q abscissa."),
                         type = "warning", duration = 10)
    }
    invisible(TRUE)
  }
  output$example_desc <- renderUI({
    key <- input$example %||% "dimic"
    txt <- switch(key,
      dimic = tr("Cherry seed oil, SFE at 350 bar, 70 °C and 0.4 kg/h CO₂ (6.67 g/min), 130 g (Dimić et al. 2021). A seed oil is solubility limited (Sovová 2005, Type A): loading sets the solubility limit ys of the partition models from the initial slope (about 1.12 % per kg/kg)."),
      kim120 = tr("Validation of the K_D model with real data: hesperidin from citrus peel (Kim 2020; swex: kim), 120 °C, 50 bar, 1.5 mL/min water entered as a mass flow (1.5 × 0.9455 = 1.418 g/min), 1.0 g, stepwise form, S0 fixed at the measured content (50 027 µg/g). Expected K_D ≈ 62.6; published 62.2 ± 2.6 (Kim and Lim 2020, Sep. Purif. Technol. 250, 117259, Table 1)."),
      tr("Lipids from microalgae, SFE at 300 bar and 45 °C with CO₂ + ethanol at a variable volumetric flow, 0.5125 g (Rizza 2014); per-interval yields. The partition models need a constant specific flow: enter the solvent flow and the loaded mass under Model Constants, or use the q abscissa."))
    div(class = "text-muted", style = "font-size: 12.5px; margin: -6px 0 8px 0;", icon("circle-info"), " ", txt)
  })
  observeEvent(input$load_example_data, {
    ok <- load_example(input$example %||% "dimic")
    if (isTRUE(ok)) showNotification(tr("Example data loaded successfully!"), type = "message")
  })
  observeEvent(input$clear_data, {
    set_curve(.klib_empty_curve(), "Time_min", "Yield")
    clear_part_example()
    showNotification(tr("Data cleared."), type = "message")
  })

  # Current (x, y) of the main curve.
  main_xy <- function() {
    d <- rv$curve_cur
    xc <- input$x_col %||% rv$x_def; yc <- input$y_col %||% rv$y_def
    if (!is.data.frame(d) || !all(c(xc, yc) %in% names(d))) stop(tr("Please load data before calculating."))
    if (identical(xc, yc)) stop(tr("The abscissa and yield columns must be different."))
    x <- suppressWarnings(as.numeric(d[[xc]])); y <- suppressWarnings(as.numeric(d[[yc]]))
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 4) stop(tr("At least 4 complete data points are needed."))
    list(x = x[ok], y = y[ok], xcol = xc, ycol = yc)
  }

  # Constants for kin_fit()/kin_compare() from the Model Constants inputs (+ optional per-curve overrides).
  const_list <- function(models, dp_mm = NULL, pres = NULL, temp = NULL, qprime = NULL) {
    cst <- list(time_unit = "min")
    dp <- if (isTRUE(is.finite(dp_mm))) dp_mm else nv("dp_mm")
    if (isTRUE(is.finite(dp) && dp > 0)) cst$dp <- dp / 1000
    if ("shrinking_core" %in% models) {
      cst$L <- nv("sc_L"); cst$D <- nv("sc_D"); cst$mass_in <- nv("sc_mass_in"); cst$flow <- nv("sc_flow")
      cst$ys <- nv("sc_ys"); cst$x0 <- nv("sc_x0"); cst$eps <- nv("sc_eps")
      cst$pres <- if (isTRUE(is.finite(pres))) pres else unv("pres")
      cst$temp <- if (isTRUE(is.finite(temp))) temp else unv("temp")
      cst <- cst[!vapply(cst, function(v) is.numeric(v) && !is.finite(v), logical(1))]
    }
    if (any(.klib_partition_models %in% models)) {
      # Partition models: 'qprime' (not 'flow'/'ys', which belong to the shrinking-core model) avoids clashes
      cst$x_type <- iv("x_type", "time")
      qp <- if (isTRUE(is.finite(qprime) && qprime > 0)) qprime else nv("part_flow") / nv("part_mass")
      if (identical(cst$x_type, "time") && isTRUE(is.finite(qp) && qp > 0)) cst$qprime <- qp
      g <- nv("part_gamma", 0); if (isTRUE(is.finite(g) && g >= 0)) cst$gamma <- g
      ysp <- nv("part_ys"); if (isTRUE(is.finite(ysp) && ysp > 0)) cst$y_sat <- ysp
      cst$kd_form <- iv("part_kd_form", "stepwise")
      fr <- .klib_parse_num(iv("part_fractions", ""))
      if (!is.null(fr) && identical(cst$kd_form, "stepwise")) cst$fractions <- fr
    }
    cst
  }
  part_needs_flow <- function(models, cst) any(.klib_partition_models %in% models) && identical(cst$x_type, "time") && is.null(cst$qprime)
  fixed_list <- function(models) {
    v <- nv("yinf_value")
    out <- list()
    if (isTRUE(as.logical(iv("fix_yinf", FALSE))) && isTRUE(is.finite(v) && v > 0))
      for (m in intersect(models, names(.klib_asym_par))) out[[m]] <- stats::setNames(v, .klib_asym_par[[m]])
    # K_D model: published K_D values are fitted with S0 fixed at the measured content (Kubatova et al. 2002)
    s0 <- s0_known()
    if ("kubatova" %in% models && is.finite(s0)) out[["kubatova"]] <- c(S0 = s0)
    out
  }
  # 'S0 known' of the K_D model (NA when blank)
  s0_known <- function() { s0 <- nv("part_s0"); if (isTRUE(is.finite(s0) && s0 > 0)) s0 else NA_real_ }
  # Note when the K_D model was fitted with S0 free
  s0_note <- function(fitted) if (isTRUE(fitted)) tr("K_D model: S0 was fitted. Published K_D values are fitted with S0 fixed at the measured content of the analyte; enter 'S0 known' (Model Constants) to reproduce them.") else character(0)
  # Notes on the K_D model inputs in force (they may have been filled by a previously loaded example): S0 fixed by
  # 'S0 known', fraction boundaries from 'Fraction boundaries' instead of the data points
  s0_fixed_note <- function(s0) {
    if (isTRUE(is.finite(s0))) sprintf(tr("K_D model: S0 fixed at %s (S0 known)."), as.character(signif(s0, 6))) else character(0)
  }
  frac_note <- function() {
    fr <- if (identical(iv("part_kd_form", "stepwise"), "stepwise")) .klib_parse_num(iv("part_fractions", "")) else NULL
    if (is.null(fr)) return(character(0))
    sprintf(tr("K_D model: fraction boundaries from 'Fraction boundaries' (%s), not the data points."),
            paste(as.character(signif(fr, 6)), collapse = ", "))
  }
  kd_input_notes <- function(models) if ("kubatova" %in% models) c(s0_fixed_note(s0_known()), frac_note()) else character(0)

  # ---- Compare -----------------------------------------------------------------------------------------
  observeEvent(input$calculate, {
    models <- input$models
    if (!length(models)) { showNotification(tr("Select at least one model."), type = "warning"); return() }
    xy <- tryCatch(main_xy(), error = function(e) { showNotification(conditionMessage(e), type = "warning"); NULL })
    if (is.null(xy)) return()
    x_type <- iv("x_type", "time")
    if (identical(x_type, "q") && any(c("hot_ball", "shrinking_core") %in% models)) {
      models <- setdiff(models, c("hot_ball", "shrinking_core"))
      showNotification(tr("The physical models need a time abscissa and were skipped."), type = "warning")
      if (!length(models)) return()
    }
    cst <- const_list(models)
    if (any(c("hot_ball", "shrinking_core") %in% models) && is.null(cst$dp)) {
      showNotification(tr("Enter the particle diameter (Model Constants) for the physical models."), type = "warning"); return()
    }
    if (part_needs_flow(models, cst)) {
      showNotification(tr("Enter the solvent flow and the loaded mass (Model Constants) for the partition models with a time abscissa."), type = "warning"); return()
    }
    slow <- "shrinking_core" %in% models
    res <- withProgress(message = tr("Fitting models..."),
      detail = if (slow) tr("The shrinking-core model can take up to a minute.") else NULL, value = 0.15, {
        r <- tryCatch(collect(.klib_pkg("kin_compare")(xy$x, xy$y, models = models, x_type = x_type, const = cst,
              fixed = fixed_list(models), rank_by = iv("rank_by", "aicc"),
              cumulative = isTRUE(as.logical(iv("cumulative", TRUE))),
              seed = nv("seed", 1), nstart = max(5, round(nv("nstart", 50))))),
          error = function(e) { showNotification(paste(tr("Calculation failed:"), conditionMessage(e)), type = "error", duration = 8); NULL })
        setProgress(1)
        r
      })
    if (is.null(res)) return()
    rv$cmp <- res$value
    kdf <- res$value$fits$kubatova
    rv$cmp_msgs <- c(res$msgs, s0_note(inherits(kdf, "kin_fit") && "S0" %in% kdf$fit_pars), kd_input_notes(models))
    rv$cmp_meta <- list(models = models, x_type = x_type, const = cst, xcol = xy$xcol, ycol = xy$ycol,
                        n = length(xy$x), rank_by = iv("rank_by", "aicc"))
    rv$unc <- NULL; rv$unc_model <- NULL
    showNotification(sprintf(tr("Best model: %s"), mlabel(rv$cmp$best)), type = "message")
  })

  kin_fits <- reactive({
    req(rv$cmp)
    Filter(function(f) inherits(f, "kin_fit"), rv$cmp$fits)
  })

  ranking_df <- function() {
    req(rv$cmp)
    tb <- rv$cmp$table
    df <- data.frame(tr_col = vapply(tb$model, mlabel_full, ""), k = tb$k, n = tb$n, sse = tb$sse, aard = tb$aard,
                     rmse = tb$rmse, r2 = tb$r2, aic = tb$aic, aicc = tb$aicc, bic = tb$bic, delta = tb$delta,
                     weight = tb$weight, rank = tb$rank, stringsAsFactors = FALSE)
    names(df) <- c(tr("Model"), "k", "n", "SSE", "AARD (%)", "RMSE", "R²", "AIC", "AICc", "BIC",
                   paste0("Δ", toupper(if (rv$cmp_meta$rank_by %in% c("aic", "aicc", "bic")) rv$cmp_meta$rank_by else "aicc")),
                   tr("Akaike weight"), tr("Rank"))
    df
  }
  params_df <- function() {
    fits <- kin_fits(); xu <- x_unit(rv$cmp_meta$x_type)
    rows <- lapply(names(fits), function(m) {
      f <- fits[[m]]; un <- .klib_par_units(m)
      p <- data.frame(model = mlabel(m), parameter = names(f$pars), value = as.numeric(f$pars),
                      unit = vapply(names(f$pars), function(q) unit_str(un[[q]] %||% "-", xu), ""),
                      type = ifelse(names(f$pars) %in% f$fit_pars, tr("fitted"), tr("fixed")), stringsAsFactors = FALSE)
      d <- f$derived
      if (length(d)) p <- rbind(p, data.frame(model = mlabel(m), parameter = names(d), value = as.numeric(d),
        unit = vapply(names(d), function(q) unit_str(.klib_derived_units[[q]] %||% "-", xu), ""),
        type = tr("derived"), stringsAsFactors = FALSE))
      p
    })
    df <- do.call(rbind, rows)
    names(df) <- c(tr("Model"), tr("Parameter"), tr("Value"), tr("Unit"), tr("Type"))
    df
  }

  overlay_plot <- function() {
    req(rv$cmp)
    fits <- kin_fits(); meta <- rv$cmp_meta
    cv <- do.call(rbind, lapply(names(fits), function(m) data.frame(model = mlabel(m), x = fits[[m]]$curve$x, y = fits[[m]]$curve$y)))
    lev <- vapply(rv$cmp$table$model[rv$cmp$table$model %in% names(fits)], mlabel, "")
    cv$model <- factor(cv$model, levels = unique(lev))
    pts <- fits[[1]]$data
    ggplot2::ggplot() +
      ggplot2::geom_line(data = cv, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$model), linewidth = 0.9) +
      ggplot2::geom_point(data = pts, ggplot2::aes(x = .data$x, y = .data$y), size = 2.4) +
      ggplot2::labs(title = tr("Extraction kinetics model comparison"),
                    subtitle = sprintf(tr("Best model: %s"), mlabel(rv$cmp$best)),
                    x = x_label(meta$x_type), y = paste0(tr("Yield"), " (", meta$ycol, ")"), colour = tr("Model")) +
      ggplot2::theme_bw()
  }

  output$compare_plot <- renderPlotly({ req(rv$cmp); quiet_ggplotly(overlay_plot()) })
  output$compare_alerts <- renderUI({
    req(rv$cmp)
    alert_box(rv$cmp_msgs, title = tr("Messages from the fitting routines"))
  })
  output$best_badges <- renderUI({
    req(rv$cmp)
    tb <- rv$cmp$table; b <- tb[1, ]
    fluidRow(style = "margin: 0 0 8px 0;",
      kpi(tr("Best model"), mlabel(b$model), "#00a65a"),
      kpi(tr("Akaike weight"), sprintf("%.3f", b$weight), "#3c8dbc"),
      kpi(paste0("R² / AARD"), sprintf("%.4f / %.2f%%", b$r2, b$aard), "#605ca8"))
  })
  output$ranking_table <- DT::renderDataTable({
    df <- .klib_sig(ranking_df())
    DT::formatStyle(DT::datatable(df, rownames = FALSE, options = dt_opts()), tr("Rank"), target = "row",
                    backgroundColor = DT::styleEqual(1, "#d4edda"))
  })
  output$params_table <- DT::renderDataTable({
    DT::datatable(.klib_sig(params_df(), 5), rownames = FALSE, options = dt_opts(dom = "tp", pageLength = 25))
  })

  # ---- Uncertainty -------------------------------------------------------------------------------------
  output$unc_model_ui <- renderUI({
    fits <- kin_fits()
    ch <- stats::setNames(names(fits), vapply(names(fits), mlabel, ""))
    sel <- isolate(input$unc_model); if (is.null(sel) || !sel %in% ch) sel <- if (rv$cmp$best %in% ch) rv$cmp$best else ch[1]
    selectInput(ns("unc_model"), tags$span(tr("Model"),
      input_help(tr("Fitted model whose parameter uncertainty is estimated."), title = tr("Model"))), choices = ch, selected = sel)
  })
  outputOptions(output, "unc_model_ui", suspendWhenHidden = FALSE)

  # Residual bootstrap in chunks (one kin_uncertainty() call per chunk) so a progress bar can advance.
  boot_chunked <- function(fit, n, seed, level) {
    n <- max(20, round(n))
    nch <- if (n < 40) 1 else min(10, floor(n / 20))
    sizes <- rep(n %/% nch, nch); sizes[seq_len(n %% nch)] <- sizes[seq_len(n %% nch)] + 1
    boots <- list(); flags0 <- character(0)
    withProgress(message = tr("Bootstrap refits..."), value = 0, {
      for (i in seq_len(nch)) {
        r <- tryCatch(.klib_pkg("kin_uncertainty")(fit, method = "bootstrap", level = level, n = sizes[i],
                                                 seed = seed + i - 1, warn = FALSE), error = function(e) NULL)
        if (!is.null(r)) { boots[[length(boots) + 1]] <- r$boot; flags0 <- c(flags0, grep("search bound", r$flags, value = TRUE)) }
        incProgress(1 / nch, detail = sprintf("%d / %d", sum(sizes[seq_len(i)]), n))
      }
    })
    if (!length(boots)) stop(tr("Too few successful bootstrap refits."))
    bb <- do.call(rbind, boots)
    ok <- stats::complete.cases(bb)
    if (sum(ok) < 10) stop(tr("Too few successful bootstrap refits."))
    bo <- bb[ok, , drop = FALSE]
    pn <- colnames(bo); est <- fit$pars[pn]
    al <- 1 - level
    tab <- data.frame(parameter = pn, estimate = as.numeric(est), se = apply(bo, 2, stats::sd),
                      lower = apply(bo, 2, stats::quantile, probs = al / 2, names = FALSE),
                      upper = apply(bo, 2, stats::quantile, probs = 1 - al / 2, names = FALSE), stringsAsFactors = FALSE)
    tab$rse_pct <- 100 * tab$se / abs(tab$estimate)
    tab <- tab[, c("parameter", "estimate", "se", "rse_pct", "lower", "upper")]
    corr <- suppressWarnings(stats::cor(bo)); dimnames(corr) <- list(pn, pn)
    # Identifiability flags (same rules as kin_uncertainty()).
    flags <- unique(flags0)
    if (ncol(corr) > 1) {
      idx <- which(abs(corr) > 0.95 & upper.tri(corr), arr.ind = TRUE)
      for (r in seq_len(nrow(idx))) flags <- c(flags, sprintf("|corr(%s, %s)| = %.3f > 0.95", pn[idx[r, 1]], pn[idx[r, 2]], abs(corr[idx[r, 1], idx[r, 2]])))
    }
    trans <- fit$spec$trans[pn]
    for (i in seq_len(nrow(tab))) {
      if (!(identical(trans[[i]], "log") || isTRUE(tab$lower[i] > 0))) next
      if (isTRUE(tab$lower[i] > 0) && isTRUE(tab$upper[i] / tab$lower[i] >= 10))
        flags <- c(flags, sprintf("CI of '%s' spans an order of magnitude or more [%.3g, %.3g]", tab$parameter[i], tab$lower[i], tab$upper[i]))
    }
    list(method = "bootstrap", level = level, table = tab, corr = corr, flags = flags, n_success = sum(ok), n = n)
  }

  run_uncertainty <- function(model, method) {
    fit <- kin_fits()[[model]]; req(fit)
    level <- nv("unc_level", 0.95); if (!isTRUE(level > 0.5 && level < 1)) level <- 0.95
    u <- tryCatch({
      if (method == "hessian") {
        r <- withProgress(message = tr("Computing the Hessian..."), value = 0.5,
          .klib_pkg("kin_uncertainty")(fit, method = "hessian", level = level, warn = FALSE))
        list(method = "hessian", level = level, table = r$table, corr = r$corr, flags = r$flags, n_success = NA, n = NA)
      } else boot_chunked(fit, nv("unc_n", 200), nv("unc_seed", 1), level)
    }, error = function(e) { showNotification(paste(tr("Calculation failed:"), conditionMessage(e)), type = "error", duration = 8); NULL })
    if (is.null(u)) return()
    u$model <- model
    rv$unc <- u
  }
  observeEvent(input$run_uncertainty, {
    req(rv$cmp)
    model <- input$unc_model %||% rv$cmp$best
    if (!model %in% names(kin_fits())) { showNotification(tr("Select a fitted model."), type = "warning"); return() }
    method <- iv("unc_method", "hessian")
    n <- max(20, round(nv("unc_n", 200)))
    if (method == "bootstrap" && model == "shrinking_core") {
      rv$unc_pending <- list(model = model, method = method)
      showModal(modalDialog(
        title = tr("Slow bootstrap"),
        tags$p(sprintf(tr("Each shrinking-core refit takes several seconds: %d replicates may take about %s minutes."),
                       n, format(ceiling(n * 8 / 60)))),
        tags$p(tr("Consider the Hessian method or fewer replicates first.")),
        footer = tagList(modalButton(tr("Cancel")),
          actionButton(ns("unc_confirm"), tr("Run anyway"), class = "btn btn-warning", style = "color: white;"))))
      return()
    }
    run_uncertainty(model, method)
  })
  observeEvent(input$unc_confirm, {
    removeModal()
    p <- rv$unc_pending; req(p)
    rv$unc_pending <- NULL
    run_uncertainty(p$model, p$method)
  })

  unc_df <- function() {
    u <- rv$unc; req(u)
    t <- u$table
    df <- data.frame(t$parameter, t$estimate, t$se, t$rse_pct, t$lower, t$upper, stringsAsFactors = FALSE)
    lv <- paste0(format(100 * u$level), "%")
    names(df) <- c(tr("Parameter"), tr("Estimate"), tr("Std. error"), tr("RSE (%)"),
                   paste(tr("Lower"), lv), paste(tr("Upper"), lv))
    df
  }
  output$unc_flags <- renderUI({
    u <- rv$unc; req(u)
    info <- if (identical(u$method, "bootstrap"))
      div(class = "text-muted", style = "font-size: 12.5px; margin-bottom: 6px;",
          sprintf(tr("Bootstrap: %d of %d refits succeeded."), u$n_success, u$n))
    tagList(info,
      if (length(u$flags)) alert_box(u$flags, title = tr("Identifiability warnings")) else
        div(class = "alert alert-success", style = "padding: 8px 12px; font-size: 13px;", icon("check"), " ",
            tr("No identifiability problems detected.")))
  })
  output$unc_table <- DT::renderDataTable(DT::datatable(.klib_sig(unc_df()), rownames = FALSE, options = dt_opts()))
  output$corr_plot <- renderPlotly({
    u <- rv$unc; req(u, u$corr)
    cm <- u$corr; pn <- colnames(cm)
    z <- cm; z[!is.finite(z)] <- NA
    txt <- matrix(ifelse(is.finite(cm), sprintf("%.2f", cm), "NA"), nrow(cm))
    p <- plotly::plot_ly(x = pn, y = pn, z = z, type = "heatmap", zmin = -1, zmax = 1,
                         colorscale = list(c(0, "#2166ac"), c(0.5, "#f7f7f7"), c(1, "#b2182b")),
                         text = txt, hoverinfo = "x+y+text")
    ann <- list()
    for (i in seq_along(pn)) for (j in seq_along(pn))
      ann[[length(ann) + 1]] <- list(x = pn[j], y = pn[i], text = txt[i, j], showarrow = FALSE,
                                     font = list(color = if (isTRUE(abs(cm[i, j]) > 0.6)) "white" else "black"))
    plotly::layout(p, annotations = ann, title = list(text = paste(tr("Parameter correlation"), "-", mlabel(u$model)), font = list(size = 14)),
                   yaxis = list(autorange = "reversed"))
  })

  # ---- Global fit: curve editor -------------------------------------------------------------------------
  output$gc_table <- rhandsontable::renderRHandsontable({
    rhandsontable::rhandsontable(rv$gc_src, stretchH = "all", height = 200, rowHeaders = NULL, useTypes = TRUE) |>
      rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE)
  })
  observeEvent(input$gc_table, {
    d <- tryCatch(rhandsontable::hot_to_r(input$gc_table), error = function(e) NULL)
    if (is.data.frame(d)) rv$gc_cur <- as.data.frame(d)
  })
  set_gc_editor <- function(d, label = "", dp = NA, pres = NA, temp = NA) {
    d <- as.data.frame(d)[, 1:2, drop = FALSE]; names(d) <- c("x", "y")
    if (nrow(d) < 10) d <- rbind(d, .klib_empty_xy(10 - nrow(d)))
    rv$gc_src <- d; rv$gc_cur <- d
    updateTextInput(session, "gc_label", value = label)
    updateNumericInput(session, "gc_dp", value = dp)
    kin_u_update(session, ust, "gc_pres", "P", pres); kin_u_update(session, ust, "gc_temp", "T", temp)   # bar / degC
  }
  output$gc_sel_ui <- renderUI({
    lb <- names(rv$gcurves)
    sel <- isolate(input$gc_sel); if (is.null(sel) || !sel %in% lb) sel <- if (length(lb)) lb[length(lb)] else NULL
    selectInput(ns("gc_sel"), tags$span(tr("Stored curves"),
      input_help(tr("Curves of the global fit. Selecting one loads it into the editor below for changes."), title = tr("Stored curves"))),
      choices = lb, selected = sel)
  })
  outputOptions(output, "gc_sel_ui", suspendWhenHidden = FALSE)
  observeEvent(input$gc_sel, {
    g <- rv$gcurves[[input$gc_sel]]; req(g)
    set_gc_editor(g$data, g$label, g$dp, g$pres, g$temp)
  }, ignoreInit = TRUE)
  observeEvent(input$gc_file, {
    f <- input$gc_file; req(f)
    d <- tryCatch(.klib_read_file(f$datapath, f$name), error = function(e) {
      showNotification(paste(tr("Error loading file:"), conditionMessage(e)), type = "error"); NULL })
    if (is.null(d)) return()
    lab <- input$gc_label %||% ""
    if (!nzchar(lab)) lab <- tools::file_path_sans_ext(f$name)
    set_gc_editor(d, lab, input$gc_dp %||% NA, unv("gc_pres"), unv("gc_temp"))
  })
  editor_curve <- function() {
    d <- rv$gc_cur
    x <- suppressWarnings(as.numeric(d[[1]])); y <- suppressWarnings(as.numeric(d[[2]]))
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 4) stop(tr("At least 4 complete data points are needed."))
    lab <- trimws(input$gc_label %||% "")
    if (!nzchar(lab)) stop(tr("Enter a curve label."))
    num1 <- function(v) { v <- suppressWarnings(as.numeric(v)[1]); if (length(v) && is.finite(v)) v else NA_real_ }
    list(label = lab, dp = num1(input$gc_dp), pres = num1(unv("gc_pres")), temp = num1(unv("gc_temp")),
         data = data.frame(x = x[ok], y = y[ok]))
  }
  observeEvent(input$gc_add, {
    g <- tryCatch(editor_curve(), error = function(e) { showNotification(conditionMessage(e), type = "warning"); NULL })
    if (is.null(g)) return()
    if (g$label %in% names(rv$gcurves)) { showNotification(tr("A curve with this label already exists; use Update Curve."), type = "warning"); return() }
    gl <- rv$gcurves; gl[[g$label]] <- g; rv$gcurves <- gl
    updateSelectInput(session, "gc_sel", choices = names(gl), selected = g$label)
    showNotification(sprintf(tr("Curve '%s' added."), g$label), type = "message")
  })
  observeEvent(input$gc_update, {
    sel <- input$gc_sel
    if (is.null(sel) || !sel %in% names(rv$gcurves)) { showNotification(tr("Select a stored curve first."), type = "warning"); return() }
    g <- tryCatch(editor_curve(), error = function(e) { showNotification(conditionMessage(e), type = "warning"); NULL })
    if (is.null(g)) return()
    gl <- rv$gcurves
    nm <- names(gl); nm[nm == sel] <- g$label
    gl[[sel]] <- g; names(gl) <- nm
    rv$gcurves <- gl
    updateSelectInput(session, "gc_sel", choices = names(gl), selected = g$label)
  })
  observeEvent(input$gc_remove, {
    sel <- input$gc_sel
    if (is.null(sel) || !sel %in% names(rv$gcurves)) return()
    gl <- rv$gcurves; gl[[sel]] <- NULL; rv$gcurves <- gl
    updateSelectInput(session, "gc_sel", choices = names(gl), selected = if (length(gl)) names(gl)[1] else character(0))
  })
  observeEvent(input$gc_copy_main, {
    xy <- tryCatch(main_xy(), error = function(e) { showNotification(conditionMessage(e), type = "warning"); NULL })
    if (is.null(xy)) return()
    set_gc_editor(data.frame(x = xy$x, y = xy$y), paste(tr("Curve"), length(rv$gcurves) + 1), nv("dp_mm"), unv("pres"), unv("temp"))
  })
  load_gc_example <- function(key) {
    ex <- supeRcrit::swex[[key]]
    if (is.null(ex)) return(invisible(FALSE))
    d <- ex$data
    ycols <- names(d)[-1]
    run <- .klib_swex_runs[[key]]
    P <- suppressWarnings(as.numeric(ex$ext_pars[["P"]]))
    if (!is.finite(P) && !is.null(run)) P <- run[["P"]]   # duba: 10 MPa (Duba et al. 2015), missing in swex
    gl <- list()
    for (yc in ycols) {
      Tm <- suppressWarnings(as.numeric(sub(".*?([0-9.]+)C$", "\\1", yc)))
      lab <- if (is.finite(Tm)) paste0(format(if (kin_u_is_default()) Tm else signif(u_out(Tm, "T"), 6)), " ", u_lab("T")) else yc
      gl[[lab]] <- list(label = lab, dp = NA_real_, pres = if (is.finite(P)) P else NA_real_, temp = Tm,
                        data = data.frame(x = as.numeric(d[[1]]), y = as.numeric(d[[yc]])))
    }
    # Partition models: per-curve mass flow (volume flow x water density at the curve's T and P) and loaded mass, kept in
    # the Regime Test table (set before the curves so that the table keeps them); the known content as S0 of the K_D model
    flows <- if (!is.null(run)) vapply(gl, function(g) run[["F"]] * .klib_h2o_rho(g$temp, P), 1) else rep(NA_real_, length(gl))
    rv$reg_meta <- data.frame(curve = names(gl), flow = unname(signif(flows, 5)),
                              mass = if (!is.null(run)) run[["m"]] else NA_real_, stringsAsFactors = FALSE)
    rv$gc_key <- key
    if (!is.null(run)) {
      rho_mid <- .klib_h2o_rho(stats::median(vapply(gl, `[[`, 1, "temp")), P)
      if (is.finite(rho_mid)) updateNumericInput(session, "part_flow", value = round(run[["F"]] * rho_mid, 4))
      updateNumericInput(session, "part_mass", value = run[["m"]])
    }
    c0 <- suppressWarnings(as.numeric(ex$input_pars[["c0"]]))
    updateNumericInput(session, "part_s0", value = if (key %in% .klib_swex_s0_keys && isTRUE(is.finite(c0))) c0 else NA)
    updateTextInput(session, "part_fractions", value = .klib_swex_fractions[[key]] %||% "")
    if (identical(key, "abidin"))
      showNotification(tr("This example comes from a batch (static) reactor without solvent flow: the flow-through partition models (Sovová, K_D) do not apply to it."), type = "warning", duration = 10)
    rv$gcurves <- gl
    dm <- reg_sync(); rv$reg_meta <- dm; rv$reg_src <- dm   # also when the same example is loaded again
    updateSelectInput(session, "gc_sel", choices = names(gl), selected = names(gl)[1])
    g <- gl[[1]]; set_gc_editor(g$data, g$label, g$dp, g$pres, g$temp)
    invisible(TRUE)
  }
  observeEvent(input$gc_load_example, {
    if (isTRUE(load_gc_example(input$gc_example %||% "kim"))) {
      updateRadioButtons(session, "x_type", selected = "time")
      showNotification(tr("Example data loaded successfully!"), type = "message")
    }
  })
  gc_list_df <- function() {
    gl <- rv$gcurves
    if (!length(gl)) return(NULL)
    df <- data.frame(vapply(gl, `[[`, "", "label"), u_out(vapply(gl, function(g) g$pres, 1), "P"),
                     u_out(vapply(gl, function(g) g$temp, 1), "T"),
                     vapply(gl, function(g) g$dp, 1), vapply(gl, function(g) nrow(g$data), 1L),
                     vapply(gl, function(g) max(g$data$x), 1), vapply(gl, function(g) max(g$data$y), 1), stringsAsFactors = FALSE)
    names(df) <- c(tr("Curve"), kin_u_relabel(tr("Pressure (bar)")), kin_u_relabel(tr("Temperature (°C)")), tr("Particle diameter (mm)"),
                   tr("Points"), tr("Max. abscissa"), tr("Max. yield"))
    df
  }
  output$gc_list_table <- DT::renderDataTable({
    df <- gc_list_df(); req(df)
    DT::datatable(.klib_sig(df), rownames = FALSE, options = dt_opts())
  })

  # ---- Global fit: settings + run ---------------------------------------------------------------------------
  global_models <- c("logistic", "esquivel", "zekovic", "pkm", "hot_ball", "shrinking_core", .klib_partition_models)
  model_select <- function(id, label, help, default) {
    ch <- stats::setNames(global_models, vapply(global_models, mlabel, ""))
    sel <- isolate(input[[id]]) %||% defaults[[id]] %||% default
    selectInput(ns(id), tags$span(tr(label), input_help(tr(help), title = tr(label))), choices = ch, selected = sel)
  }
  output$glob_model_ui <- renderUI(model_select("glob_model", "Model",
    "Kinetic model fitted simultaneously to all curves (the three-line spline is not supported).", "zekovic"))
  output$pt_model_ui <- renderUI(model_select("pt_model", "Model",
    "Kinetic model whose parameters are described by response surfaces in P and T.", "zekovic"))
  output$glob_shared_ui <- renderUI({
    m <- input$glob_model %||% defaults$glob_model %||% "zekovic"
    pars <- .klib_model_pars(m)
    checkboxGroupInput(ns("glob_shared"), tags$span(tr("Shared parameters"),
      input_help(tr("Parameters common to all curves (e.g. a diffusivity or rate constant); the others are fitted per curve."), title = tr("Shared parameters"))),
      choices = pars, selected = intersect(.klib_default_shared[[m]], pars), inline = TRUE)
  })
  output$pt_surface_ui <- renderUI({
    selectInput(ns("pt_surface"), tags$span(tr("Response surface"),
      input_help(tr("Quadratic: b0 + b1 P + b2 T + b3 P² + b4 T² + b5 PT; terms that cannot be estimated from the runs are dropped."), title = tr("Response surface"))),
      choices = stats::setNames(c("quadratic", "interaction", "linear"), c(tr("Quadratic"), tr("Interaction"), tr("Linear"))),
      selected = isolate(input$pt_surface) %||% defaults$pt_surface %||% "quadratic")
  })
  output$pt_transform_ui <- renderUI({
    selectInput(ns("pt_transform"), tags$span(tr("Parameter transform"),
      input_help(tr("Log: model the logarithm of positive parameters (keeps predicted rate constants and diffusivities positive)."), title = tr("Parameter transform"))),
      choices = stats::setNames(c("none", "log"), c(tr("None"), tr("Logarithm"))),
      selected = isolate(input$pt_transform) %||% defaults$pt_transform %||% "none")
  })
  for (o in c("glob_model_ui", "pt_model_ui", "glob_shared_ui", "pt_surface_ui", "pt_transform_ui"))
    outputOptions(output, o, suspendWhenHidden = FALSE)

  # Per-curve constants; for the partition models the curve's flow and mass from the Regime Test table (if given)
  curve_const <- function(model, g) {
    qp <- NULL
    meta <- rv$reg_meta
    if (model %in% .klib_partition_models && is.data.frame(meta) && nrow(meta)) {
      i <- match(g$label, meta$curve)
      if (!is.na(i)) qp <- suppressWarnings(as.numeric(meta$flow[i]) / as.numeric(meta$mass[i]))
    }
    const_list(model, dp_mm = g$dp, pres = g$pres, temp = g$temp, qprime = qp)
  }

  observeEvent(input$run_global, {
    gl <- rv$gcurves
    if (length(gl) < 2) { showNotification(tr("Add at least two curves."), type = "warning"); return() }
    model <- input$glob_model %||% defaults$glob_model %||% "zekovic"
    x_type <- iv("x_type", "time")
    if (model %in% c("hot_ball", "shrinking_core") && identical(x_type, "q")) {
      showNotification(tr("The physical models need a time abscissa."), type = "warning"); return()
    }
    curves <- lapply(gl, `[[`, "data")
    consts <- lapply(gl, function(g) curve_const(model, g))
    if (model %in% c("hot_ball", "shrinking_core") && any(vapply(consts, function(cc) is.null(cc$dp), TRUE))) {
      showNotification(tr("Enter the particle diameter (Model Constants) for the physical models."), type = "warning"); return()
    }
    if (any(vapply(consts, function(cc) part_needs_flow(model, cc), TRUE))) {
      showNotification(tr("Enter the solvent flow and the loaded mass (Model Constants) for the partition models with a time abscissa."), type = "warning"); return()
    }
    if (model %in% .klib_partition_models && identical(rv$gc_key, "abidin"))
      showNotification(tr("This example comes from a batch (static) reactor without solvent flow: the flow-through partition models (Sovová, K_D) do not apply to it."), type = "warning", duration = 10)
    gfix <- fixed_list(model)[[model]]
    gfix <- if (identical(model, "kubatova")) gfix else NULL   # only the known S0 of the K_D model is passed
    shared <- setdiff(input$glob_shared %||% character(0), names(gfix))
    res <- withProgress(message = tr("Running global fit..."),
      detail = if (model == "shrinking_core") tr("The shrinking-core model can take several minutes.") else NULL, value = 0.15, {
        r <- tryCatch(collect(.klib_pkg("kin_global_fit")(curves, model = model, shared = shared, fixed = gfix,
              x_type = x_type, const = consts, scale_curves = isTRUE(input$glob_scale),
              cumulative = isTRUE(as.logical(iv("cumulative", TRUE))), seed = nv("seed", 1))),
          error = function(e) { showNotification(paste(tr("Calculation failed:"), conditionMessage(e)), type = "error", duration = 8); NULL })
        setProgress(1); r
      })
    if (is.null(res)) return()
    rv$glob <- res$value
    rv$glob_msgs <- c(res$msgs, s0_note(identical(model, "kubatova") && is.null(gfix)), kd_input_notes(model))
    rv$glob$x_type <- x_type
  })

  glob_plot <- function() {
    g <- rv$glob; req(g)
    ggplot2::ggplot() +
      ggplot2::geom_line(data = g$curve, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$curve), linewidth = 0.9) +
      ggplot2::geom_point(data = g$data, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$curve), size = 2.2) +
      ggplot2::labs(title = paste0(tr("Global fit"), ": ", mlabel(g$model)),
                    subtitle = if (length(g$shared)) paste0(tr("Shared parameters"), ": ", paste(names(g$shared), collapse = ", ")) else tr("No shared parameters"),
                    x = x_label(g$x_type), y = tr("Yield"), colour = tr("Curve")) +
      ggplot2::theme_bw()
  }
  glob_pars_df <- function() {
    g <- rv$glob; req(g)
    p <- g$pars
    cm <- g$curve_metrics
    df <- data.frame(curve = rownames(p), p, check.names = FALSE, stringsAsFactors = FALSE)
    df$r2 <- cm$r2[match(df$curve, cm$curve)]; df$aard <- cm$aard[match(df$curve, cm$curve)]; df$rmse <- cm$rmse[match(df$curve, cm$curve)]
    shared <- names(g$shared)
    names(df) <- c(tr("Curve"), ifelse(names(p) %in% shared, paste0(names(p), " *"), names(p)), "R²", "AARD (%)", "RMSE")
    df
  }
  glob_ftest_df <- function() {
    s <- rv$glob$sharing_test
    if (is.null(s)) return(NULL)
    data.frame(check.names = FALSE, stringsAsFactors = FALSE,
      a = c("F", "df1", "df2", tr("p-value"), tr("SSE (shared)"), tr("SSE (separate)"), tr("AICc (shared)"), tr("AICc (separate)")),
      b = as.numeric(s[c("F", "df1", "df2", "p_value", "sse_shared", "sse_separate", "aicc_shared", "aicc_separate")])) |>
      stats::setNames(c(tr("Statistic"), tr("Value")))
  }
  output$glob_plot <- renderPlotly({ req(rv$glob); quiet_ggplotly(glob_plot()) })
  output$glob_alerts <- renderUI({
    g <- rv$glob; req(g)
    msgs <- rv$glob_msgs
    if (length(g$convergence$at_bounds)) msgs <- c(msgs, paste0(tr("Estimate at a search bound:"), " ", paste(g$convergence$at_bounds, collapse = ", ")))
    tagList(
      div(class = "text-muted", style = "font-size: 12.5px; margin-bottom: 6px;",
        sprintf(tr("Overall: R² = %.4f, AARD = %.2f%%, %d points, %d parameters."), g$metrics[["r2"]], g$metrics[["aard"]],
                as.integer(g$metrics[["n"]]), as.integer(g$metrics[["k"]]))),
      alert_box(msgs, title = tr("Messages from the fitting routines")))
  })
  output$glob_pars_table <- DT::renderDataTable({
    DT::datatable(.klib_sig(glob_pars_df(), 5), rownames = FALSE, options = dt_opts(),
                  caption = tr("* shared parameter"))
  })
  output$glob_ftest_verdict <- renderUI({
    s <- rv$glob$sharing_test
    if (is.null(s)) return(div(class = "text-muted", tr("No shared parameters (or an individual fit failed): no F-test.")))
    pv <- s[["p_value"]]
    if (!is.finite(pv)) return(NULL)
    if (pv > 0.05) div(class = "alert alert-success", style = "padding: 8px 12px; font-size: 13px;", icon("check"), " ",
                       sprintf(tr("p = %.3g > 0.05: sharing the parameters does not significantly worsen the fit."), pv))
    else div(class = "alert alert-warning", style = "padding: 8px 12px; font-size: 13px;", icon("triangle-exclamation"), " ",
             sprintf(tr("p = %.3g < 0.05: the shared-parameter model fits significantly worse than separate fits."), pv))
  })
  output$glob_ftest_table <- DT::renderDataTable({
    df <- glob_ftest_df(); req(df)
    DT::datatable(.klib_sig(df, 5), rownames = FALSE, options = dt_opts())
  })

  # ---- Regime test (curves at two or more flow rates; kin_regime()) -------------------------------------------
  # Flow / mass table of the stored curves (values kept by curve label). rv$reg_meta holds the current values,
  # rv$reg_src the data last sent to the table.
  reg_sync <- function() {
    lb <- names(isolate(rv$gcurves))
    old <- isolate(rv$reg_meta)
    d <- data.frame(curve = as.character(lb), flow = rep(NA_real_, length(lb)), mass = rep(NA_real_, length(lb)),
                    stringsAsFactors = FALSE)
    if (length(lb) && is.data.frame(old) && nrow(old)) {
      i <- match(lb, old$curve); ok <- !is.na(i)
      d$flow[ok] <- suppressWarnings(as.numeric(old$flow[i[ok]]))
      d$mass[ok] <- suppressWarnings(as.numeric(old$mass[i[ok]]))
    }
    d
  }
  observeEvent(rv$gcurves, {
    d <- reg_sync(); rv$reg_meta <- d; rv$reg_src <- d
  }, ignoreNULL = FALSE)
  output$reg_table <- rhandsontable::renderRHandsontable({
    d <- rv$reg_src
    req(is.data.frame(d), nrow(d) > 0)
    rhandsontable::rhandsontable(d, colHeaders = c(tr("Curve"), tr("Flow rate"), tr("Loaded mass")), stretchH = "all",
                                 height = 60 + 26 * nrow(d), rowHeaders = NULL, useTypes = TRUE) |>
      rhandsontable::hot_col(1, readOnly = TRUE) |>
      rhandsontable::hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE)
  })
  observeEvent(input$reg_table, {
    d <- tryCatch(rhandsontable::hot_to_r(input$reg_table), error = function(e) NULL)
    if (is.data.frame(d) && ncol(d) >= 3)
      rv$reg_meta <- data.frame(curve = as.character(d[[1]]), flow = suppressWarnings(as.numeric(d[[2]])),
                                mass = suppressWarnings(as.numeric(d[[3]])), stringsAsFactors = FALSE)
  })
  # Multi-flow examples. vasquez: measured (Barrera Vazquez et al. 2015: 1 g of air-dried stems, p.171; 170 degC, 60 bar,
  # 3/5/7 mL/min). jamaludin2021: REGENERATED from the published two-site fit parameters of Jamaludin et al. (2021, Table
  # S1; scopoletin, 2 g, 140 degC, 5 MPa, 1/2/3 mL/min), not measured points (inst/extdata/examples). Flows are entered
  # as mass flows (mL/min x water density), so that the S/F abscissa and K_D are on a mass basis.
  reg_example_curves <- function(key) {
    if (identical(key, "jamaludin2021")) {
      f <- .klib_example_file("kin_regime_jamaludin2021_scopoletin.csv")
      if (!nzchar(f) || !file.exists(f)) stop(tr("Example file not found."))
      d <- utils::read.csv(f, comment.char = "#")
      fl <- c(Yield_1mL = 1, Yield_2mL = 2, Yield_3mL = 3); P <- 50; Tc <- 140; m <- 2
      labs <- paste0(fl, " mL/min (", tr("regenerated"), ")")
    } else {
      ex <- supeRcrit::swex[["vasquez"]]
      d <- ex$data
      fl <- c(Yield_3mL = 3, Yield_5mL = 5, Yield_7mL = 7)
      P <- suppressWarnings(as.numeric(ex$ext_pars[["P"]])); Tc <- suppressWarnings(as.numeric(ex$ext_pars[["T"]])); m <- 1
      labs <- paste(fl, "mL/min")
    }
    rho <- .klib_h2o_rho(Tc, P); if (!is.finite(rho)) rho <- 1
    gl <- list()
    for (i in seq_along(fl)) {
      yc <- names(fl)[i]
      ok <- is.finite(d[[yc]])
      gl[[labs[i]]] <- list(label = labs[i], dp = NA_real_, pres = P, temp = Tc,
                            data = data.frame(x = as.numeric(d$Time_min[ok]), y = as.numeric(d[[yc]][ok])))
    }
    list(curves = gl, meta = data.frame(curve = labs, flow = signif(unname(fl) * rho, 5), mass = m, stringsAsFactors = FALSE))
  }
  output$reg_example_desc <- renderUI({
    key <- input$reg_example %||% "vasquez"
    txt <- if (identical(key, "jamaludin2021"))
      tr("Regenerated from published fit parameters, not measured points: scopoletin from 2 g of noni fruit at 140 °C, 50 bar and 1, 2 and 3 mL/min, computed from the two-site parameters of Jamaludin et al. (2021, Foods 10, 2260, Table S1). The measured curves overlap against the water volume (Fig. 3b). Flows entered as mass flows (mL/min × 0.929 g/mL). Expected verdict: partition.")
    else tr("Measured curves: subcritical water extraction of anthraquinones from 1 g of Heterophyllaea pustulata stems (Barrera Vázquez et al. 2015, J. Supercrit. Fluids 101, 170-175; the 1 g charge is stated on p.171) at 170 °C, 60 bar and 3, 5 and 7 mL/min (swex: vasquez). Flows entered as mass flows (mL/min × 0.900 g/mL). Expected verdict: mixed (the curves do not overlap against the water volume, Fig. 5b).")
    div(class = if (identical(key, "jamaludin2021")) "text-warning" else "text-muted", style = "font-size: 12.5px; margin: -6px 0 8px 0;",
        icon(if (identical(key, "jamaludin2021")) "triangle-exclamation" else "circle-info"), " ", txt)
  })
  observeEvent(input$reg_load_example, {
    key <- input$reg_example %||% "vasquez"
    ex <- tryCatch(reg_example_curves(key), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(ex)) return()
    gl <- ex$curves
    rv$reg_meta <- ex$meta
    rv$gc_key <- key
    rv$gcurves <- gl
    dm <- reg_sync(); rv$reg_meta <- dm; rv$reg_src <- dm
    clear_part_example()   # the curves are replaced: S0 known / fraction boundaries of an earlier example do not apply
    # Known content of the example for the K_D model (Global Fit, shared K_D): Barrera Vazquez et al. (2015) m0 = 24 mg/g;
    # Jamaludin et al. (2021) scopoletin S0 = 533.4 ug/g
    updateNumericInput(session, "part_s0", value = if (identical(key, "jamaludin2021")) 533.4 else 24)
    updateSelectInput(session, "gc_sel", choices = names(gl), selected = names(gl)[1])
    g <- gl[[1]]; set_gc_editor(g$data, g$label, g$dp, g$pres, g$temp)
    updateRadioButtons(session, "x_type", selected = "time")
    updateCheckboxInput(session, "cumulative", value = TRUE)
    showNotification(if (identical(key, "jamaludin2021")) tr("Example loaded: curves regenerated from published fit parameters (not measured points).")
                     else tr("Example data loaded successfully!"), type = "message")
  })
  output$reg_model_ui <- renderUI({
    mods <- c("pkm", "logistic", "zekovic", "esquivel")
    ch <- stats::setNames(c("auto", mods), c(tr("Automatic"), vapply(mods, mlabel, "")))
    selectInput(ns("reg_model"), tags$span(tr("Common-curve model"),
      input_help(tr("Empirical model fitted to all runs together (common curve) and to each run separately, on each abscissa. Automatic: the parallel kinetic model with at least 7 points per curve, otherwise the single exponential."),
                 title = tr("Common-curve model"))),
      choices = ch, selected = isolate(input$reg_model) %||% defaults$reg_model %||% "auto")
  })
  outputOptions(output, "reg_model_ui", suspendWhenHidden = FALSE)

  observeEvent(input$run_regime, {
    gl <- rv$gcurves
    if (length(gl) < 2) { showNotification(tr("Add at least two curves."), type = "warning"); return() }
    meta <- rv$reg_meta
    i <- match(names(gl), meta$curve)
    flow <- suppressWarnings(as.numeric(meta$flow[i])); mass <- suppressWarnings(as.numeric(meta$mass[i]))
    if (any(!is.finite(flow) | flow <= 0 | !is.finite(mass) | mass <= 0)) {
      showNotification(tr("Enter a positive flow rate and loaded mass for every curve."), type = "warning"); return()
    }
    alpha <- nv("reg_alpha", 0.05); if (!isTRUE(alpha > 0 && alpha < 1)) alpha <- 0.05
    rmin <- nv("reg_ratio_min", 2); if (!isTRUE(rmin >= 1)) rmin <- 2
    rstr <- nv("reg_ratio_strong", 10); if (!isTRUE(rstr >= rmin)) rstr <- max(10, rmin)
    ifr <- nv("reg_initial_frac", 0.4); if (!isTRUE(ifr > 0 && ifr < 1)) ifr <- 0.4
    vd <- nv("reg_dead_volume", 0); if (!isTRUE(is.finite(vd) && vd >= 0)) vd <- 0
    x_type <- iv("x_type", "time")
    res <- withProgress(message = tr("Running the regime test..."), value = 0.3,
      tryCatch(collect(.klib_pkg("kin_regime")(lapply(gl, `[[`, "data"), flow = flow, mass = mass, x_type = x_type,
                 model = input$reg_model %||% defaults$reg_model %||% "auto", alpha = alpha, ratio_min = rmin,
                 ratio_strong = rstr, initial_frac = ifr, cumulative = isTRUE(as.logical(iv("cumulative", TRUE))),
                 seed = nv("seed", 1), dead_volume = vd)),
        error = function(e) { showNotification(paste(tr("Calculation failed:"), conditionMessage(e)), type = "error", duration = 8); NULL }))
    if (is.null(res)) return()
    rv$reg <- res$value
    rv$reg_msgs <- unique(c(res$value$messages, res$msgs))
  })

  reg_verdict_label <- function(v) switch(v,
    partition = tr("Partition / solubility controlled (S/F)"), kinetic = tr("Kinetically controlled (time)"),
    mixed = tr("Mixed regime"), inconclusive = tr("Inconclusive"), v)
  reg_scaleup_label <- function(s) if (identical(s, "S/F")) tr("Constant S/F") else if (identical(s, "time")) tr("Constant residence time") else "-"
  reg_explanation <- function(r) {
    base <- switch(r$verdict,
      partition = tr("The curves superimpose against the solvent-to-feed ratio but not against time: extraction is controlled by partition (thermodynamic elution) or by the solubility. Scale up at constant S/F (Scale-up module of the Kinetic Modeling menu, criterion 'Constant S/F'); a higher flow rate shortens the extraction proportionally."),
      kinetic = tr("The curves superimpose against time but not against the solvent-to-feed ratio: extraction is controlled by internal diffusion or desorption kinetics. Scale up at constant residence (extraction) time with the same particle size (Scale-up module of the Kinetic Modeling menu, criterion 'Constant residence time'); a higher flow rate mostly wastes solvent."),
      mixed = tr("The curves superimpose on neither abscissa: the regime is mixed (e.g. a solubility-limited first period followed by diffusion from intact cells). Neither scale-up criterion is exact: fit a partition model (Sovová) to the runs, or scale up on S/F for the fast period and on time for the slow period."),
      tr("The test cannot discriminate the regimes: the curves superimpose equally well on both abscissas, or the flow rates are too similar. Use flow rates differing by a factor of 2 or more and more points per curve."))
    lean <- if (identical(r$verdict, "mixed") && identical(r$leaning, "S/F")) tr("S/F superimposes better than time.")
            else if (identical(r$verdict, "mixed") && identical(r$leaning, "time")) tr("Time superimposes better than S/F.") else NULL
    paste(c(base, lean), collapse = " ")
  }
  reg_plot_obj <- function() {
    r <- rv$reg; req(r)
    lb <- c("S/F" = tr("Solvent-to-feed ratio S/F"), time = x_label("time"))
    pts <- rbind(data.frame(panel = lb[["S/F"]], curve = r$data$curve, x = r$data$sf, y = r$data$y, stringsAsFactors = FALSE),
                 data.frame(panel = lb[["time"]], curve = r$data$curve, x = r$data$time, y = r$data$y, stringsAsFactors = FALSE))
    fc <- r$fit_curves; fc$panel <- unname(lb[fc$panel])
    pts$panel <- factor(pts$panel, levels = unname(lb)); fc$panel <- factor(fc$panel, levels = unname(lb))
    fc$what <- tr("Common fit")
    ggplot2::ggplot() +
      ggplot2::geom_line(data = fc, ggplot2::aes(x = .data$x, y = .data$y, linetype = .data$what), colour = "grey40") +
      ggplot2::geom_line(data = pts, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$curve), linewidth = 0.6) +
      ggplot2::geom_point(data = pts, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$curve), size = 2.2) +
      ggplot2::scale_linetype_manual(values = "dashed", name = NULL) +
      ggplot2::facet_wrap(~panel, scales = "free_x") +
      ggplot2::labs(title = tr("Two-flow-rate regime test"), x = NULL, y = tr("Yield"), colour = tr("Curve")) +
      ggplot2::theme_bw()
  }
  reg_stats_df <- function() {
    s <- rv$reg$stats; req(s)
    df <- data.frame(c(tr("Solvent-to-feed ratio S/F"), tr("Time")), s$sse_common, s$sse_separate, s$F, s$df1, s$df2,
                     s$p_value, s$aicc_common, s$aicc_separate, s$r2_common, s$overlap_rms,
                     ifelse(s$superimposes, tr("yes"), tr("no")), stringsAsFactors = FALSE)
    names(df) <- c(tr("Abscissa"), tr("SSE (common)"), tr("SSE (separate)"), "F", "df1", "df2", tr("p-value"),
                   tr("AICc (common)"), tr("AICc (separate)"), tr("R² (common)"), tr("Overlap RMS (% of max. yield)"),
                   tr("Superimposes"))
    df
  }
  reg_init_df <- function() {
    d <- rv$reg$initial; req(d)
    df <- data.frame(d$curve, d$flow, d$mass, d$qprime, d$slope_sf, d$slope_time, d$n_points, stringsAsFactors = FALSE)
    names(df) <- c(tr("Curve"), tr("Flow rate"), tr("Loaded mass"), tr("Specific flow q'"), tr("Initial slope de/d(S/F)"),
                   tr("Initial slope de/dt"), tr("Points"))
    df
  }
  reg_summary_df <- function() {
    r <- rv$reg; req(r)
    stats::setNames(data.frame(
      c(tr("Verdict"), tr("Scale-up criterion"), "SSE(time)/SSE(S/F)", tr("Initial-slope exponent n"),
        tr("Solubility extrapolated to zero flow"), tr("Model")),
      c(reg_verdict_label(r$verdict), reg_scaleup_label(r$scaleup), format(signif(r$sse_ratio, 4)),
        format(signif(r$initial_exponent, 3)), if (is.finite(r$ys_extrapolated)) format(signif(r$ys_extrapolated, 4)) else "-",
        mlabel(r$model)), stringsAsFactors = FALSE), c(tr("Statistic"), tr("Value")))
  }
  output$reg_verdict <- renderUI({
    r <- rv$reg; req(r)
    cls <- switch(r$verdict, partition = "alert-success", kinetic = "alert-success", mixed = "alert-warning", "alert-info")
    tagList(
      fluidRow(style = "margin: 0 0 8px 0;",
        kpi(tr("Verdict"), reg_verdict_label(r$verdict), switch(r$verdict, partition = "#00a65a", kinetic = "#3c8dbc", mixed = "#f39c12", "#777")),
        kpi("SSE(time)/SSE(S/F)", format(signif(r$sse_ratio, 3)), "#605ca8"),
        kpi(tr("Scale-up criterion"), reg_scaleup_label(r$scaleup), "#00c0ef")),
      div(class = paste("alert", cls), style = "padding: 8px 12px; font-size: 13px;",
          icon(if (r$verdict %in% c("partition", "kinetic")) "check" else "triangle-exclamation"), " ", reg_explanation(r)),
      alert_box(rv$reg_msgs, title = tr("Messages from the fitting routines")))
  })
  output$reg_plot <- renderPlotly({ req(rv$reg); quiet_ggplotly(reg_plot_obj()) })
  output$reg_stats_table <- DT::renderDataTable(DT::datatable(.klib_sig(reg_stats_df(), 5), rownames = FALSE, options = dt_opts()))
  output$reg_init_table <- DT::renderDataTable(DT::datatable(.klib_sig(reg_init_df(), 5), rownames = FALSE, options = dt_opts()))
  output$reg_init_note <- renderUI({
    r <- rv$reg; req(r)
    n <- r$initial_exponent
    txt <- if (!is.finite(n)) tr("The initial slopes could not be compared.")
      else if (abs(n) < 0.25) sprintf(tr("The initial slopes de/d(S/F) are nearly equal (n = %.2f): the first extract leaves the bed saturated (equilibrium-limited first period) and the slope is the apparent solubility."), n)
      else if (n > 0.75) sprintf(tr("The initial slopes de/dt are nearly equal (n = %.2f): the first period is rate (time) controlled."), n)
      else sprintf(tr("Intermediate exponent (n = %.2f): the first period is partly limited by mass transfer."), n)
    ys <- r$ys_extrapolated
    div(class = "text-muted", style = "font-size: 12.5px; margin-bottom: 6px;", txt,
        if (is.finite(ys)) tagList(br(), sprintf(tr("Solubility extrapolated to zero flow (ideal mixing): %s yield units per unit of S/F."), format(signif(ys, 4)))))
  })
  reg_tables <- function() {
    r <- rv$reg
    if (is.null(r)) return(list())
    dd <- r$data
    dat <- data.frame(dd$curve, dd$flow, dd$mass, dd$time, dd$sf, dd$y, stringsAsFactors = FALSE)
    names(dat) <- c(tr("Curve"), tr("Flow rate"), tr("Loaded mass"), tr("Time (min)"), tr("Solvent-to-feed ratio S/F"), tr("Yield"))
    out <- list()
    out[[tr("Two-flow-rate regime test")]] <- reg_summary_df()
    out[[tr("Superposition Statistics")]] <- .klib_sig(reg_stats_df(), 6)
    out[[tr("Initial Slopes")]] <- .klib_sig(reg_init_df(), 6)
    out[[tr("Regime test data")]] <- .klib_sig(dat, 6)
    out
  }
  output$reg_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_kin_regime"), ".csv"),
    content = function(file) write_csv_blocks(file, reg_tables()), contentType = "text/csv")

  # ---- Predict at new P/T ---------------------------------------------------------------------------------
  pt_template <- function(model, keep = NULL) {
    pars <- .klib_model_pars(model)
    gl <- rv$gcurves
    base <- if (!is.null(keep) && nrow(keep)) keep[, intersect(c("run", "pres", "temp"), names(keep)), drop = FALSE]
            else if (length(gl)) data.frame(run = names(gl), pres = vapply(gl, function(g) g$pres, 1), temp = vapply(gl, function(g) g$temp, 1))
            else data.frame(run = paste("Run", 1:4), pres = NA_real_, temp = NA_real_)
    base$run <- as.character(base$run)
    for (p in pars) base[[p]] <- if (!is.null(keep) && p %in% names(keep)) as.numeric(keep[[p]]) else NA_real_
    rownames(base) <- NULL
    base
  }
  observeEvent(list(input$pt_model, rv$gcurves), {
    m <- input$pt_model %||% defaults$pt_model %||% "zekovic"
    cur <- isolate(rv$pt_cur)
    pars <- .klib_model_pars(m)
    if (is.null(cur) || !all(pars %in% names(cur)) || (all(is.na(cur$pres)) && length(rv$gcurves))) {
      keep <- if (!is.null(cur) && !all(is.na(cur$pres))) cur else NULL
      d <- pt_template(m, keep)
      rv$pt_src <- d; rv$pt_cur <- d
    }
  }, ignoreNULL = FALSE)
  output$pt_runs_table <- rhandsontable::renderRHandsontable({
    d <- rv$pt_src; req(d)
    rv$pt_ver
    u <- isolate(units_pref(session)); pt_shown$u <- u
    hdr <- colnames(d)   # = rhandsontable's default
    if (!(identical(u$P, "bar") && identical(u$T, "C"))) {
      d <- pt_conv(d, u_out, u)
      hdr <- names(d); hdr[hdr == "pres"] <- paste0("pres (", u_lab("P"), ")"); hdr[hdr == "temp"] <- paste0("temp (", u_lab("T"), ")")
    }
    rhandsontable::rhandsontable(d, colHeaders = hdr, stretchH = "all", height = 220, rowHeaders = NULL, useTypes = TRUE) |>
      rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE)
  })
  observeEvent(input$pt_runs_table, {
    d <- tryCatch(rhandsontable::hot_to_r(input$pt_runs_table), error = function(e) NULL)
    if (is.data.frame(d)) {
      d <- as.data.frame(d)
      if (!(identical(pt_shown$u$P, "bar") && identical(pt_shown$u$T, "C"))) {
        # back to bar / degC; unchanged cells keep their exact internal value (the shown values are converted)
        old <- rv$pt_cur; dd <- pt_conv(d, u_in, pt_shown$u)
        for (cc in intersect(c("pres", "temp"), names(dd))) if (!is.null(old[[cc]]) && length(old[[cc]]) == nrow(dd)) {
          shown <- pt_conv(old, u_out, pt_shown$u)[[cc]]
          same <- is.finite(shown) & is.finite(d[[cc]]) & abs(shown - d[[cc]]) <= 1e-9 * pmax(1, abs(shown))
          dd[[cc]][same] <- suppressWarnings(as.numeric(old[[cc]]))[same]
        }
        d <- dd
      }
      rv$pt_cur <- d
    }
  })
  # A unit change re-renders the run table (with the current edits) in the new units
  local({
    first <- TRUE
    observe({
      units_pref(session)
      if (first) { first <<- FALSE; return() }
      isolate({ rv$pt_src <- rv$pt_cur; rv$pt_ver <- (rv$pt_ver %||% 0) + 1 })
    })
  })
  observeEvent(input$pt_fill, {
    gl <- rv$gcurves
    if (!length(gl)) { showNotification(tr("Add curves in the Global Fit tab first."), type = "warning"); return() }
    m <- input$pt_model %||% defaults$pt_model %||% "zekovic"
    x_type <- iv("x_type", "time")
    pars <- .klib_model_pars(m)
    rows <- list(); msgs <- character(0)
    pfix <- if (identical(m, "kubatova")) fixed_list(m)[[m]] else NULL   # known S0 of the K_D model
    notes <- c(s0_note(identical(m, "kubatova") && is.null(pfix)), kd_input_notes(m))
    withProgress(message = tr("Fitting each curve..."), value = 0, {
      for (nm in names(gl)) {
        g <- gl[[nm]]
        f <- tryCatch(collect(.klib_pkg("kin_fit")(g$data$x, g$data$y, model = m, x_type = x_type, const = curve_const(m, g),
                                                 fixed = pfix, cumulative = isTRUE(as.logical(iv("cumulative", TRUE))), seed = nv("seed", 1))),
                      error = function(e) { msgs <<- c(msgs, paste0(nm, ": ", conditionMessage(e))); NULL })
        row <- data.frame(run = nm, pres = g$pres, temp = g$temp, stringsAsFactors = FALSE)
        for (p in pars) row[[p]] <- if (!is.null(f)) f$value$pars[[p]] else NA_real_
        rows[[nm]] <- row
        incProgress(1 / length(gl), detail = nm)
      }
    })
    d <- do.call(rbind, rows); rownames(d) <- NULL
    rv$pt_src <- d; rv$pt_cur <- d
    if (length(msgs)) showNotification(paste(c(msgs, notes), collapse = "\n"), type = "warning", duration = 10)
    else showNotification(paste(c(tr("Run table filled from the individual fits."), notes), collapse = "\n"),
                          type = "message", duration = if (length(notes)) 10 else 5)
  })

  observeEvent(input$run_pt, {
    m <- input$pt_model %||% defaults$pt_model %||% "zekovic"
    pars <- .klib_model_pars(m)
    d <- rv$pt_cur
    if (is.null(d) || !all(c("pres", "temp", pars) %in% names(d))) { showNotification(tr("Fill the run table first."), type = "warning"); return() }
    for (cc in c("pres", "temp", pars)) d[[cc]] <- suppressWarnings(as.numeric(d[[cc]]))
    d <- d[stats::complete.cases(d[, c("pres", "temp", pars)]), , drop = FALSE]
    if (nrow(d) < 3) { showNotification(tr("At least 3 complete runs (P, T and all parameters) are needed."), type = "warning"); return() }
    newP <- unv("pt_new_pres"); newT <- unv("pt_new_temp")   # displayed units -> bar / degC
    if (!all(is.finite(c(newP, newT)))) { showNotification(tr("Enter the new pressure and temperature."), type = "warning"); return() }
    xmax <- nv("pt_xmax")
    if (!isTRUE(is.finite(xmax) && xmax > 0)) {
      xs <- unlist(lapply(rv$gcurves, function(g) g$data$x))
      xmax <- if (length(xs)) 1.2 * max(xs) else 300
    }
    cst <- const_list(m, pres = newP, temp = newT)
    if (m %in% c("hot_ball", "shrinking_core") && is.null(cst$dp)) {
      showNotification(tr("Enter the particle diameter (Model Constants) for the physical models."), type = "warning"); return()
    }
    if (part_needs_flow(m, cst)) {
      showNotification(tr("Enter the solvent flow and the loaded mass (Model Constants) for the partition models with a time abscissa."), type = "warning"); return()
    }
    extra <- character(0)
    if (identical(m, "kubatova") && identical(cst$kd_form, "stepwise") && is.null(cst$fractions)) {
      # The predicted stepwise K_D curve uses the fraction boundaries of the fitted runs (their sampling points); the run
      # table's K_D values are then on the same (published, stepwise) basis
      xs <- lapply(rv$gcurves, function(g) sort(unique(g$data$x[is.finite(g$data$x) & g$data$x > 0])))
      xs <- Filter(length, xs)
      if (length(xs)) {
        cst$fractions <- xs[[1]]
        if (!all(vapply(xs, function(v) isTRUE(all.equal(v, xs[[1]])), TRUE)))
          extra <- c(extra, tr("The curves have different sampling points: the fraction boundaries of the first curve were used for the predicted K_D curve."))
      } else {   # no fraction scheme available (e.g. a run table pasted from the literature)
        cst$kd_form <- "continuous"
        extra <- c(extra, tr("No stored curves and no fraction boundaries: the predicted K_D curve uses the continuous form. Published (stepwise) K_D values then predict too fast an extraction; enter the fraction boundaries under Model Constants."))
      }
    }
    if (identical(m, "kubatova")) {
      # S0 of the runs (a common value = fixed at the known content by Fit Each Curve) and boundaries from the input
      s0r <- unique(signif(d$S0, 12))
      extra <- c(extra, if (length(s0r) == 1) s0_fixed_note(s0r), frac_note())
    }
    res <- withProgress(message = tr("Fitting response surfaces..."), value = 0.4,
      tryCatch(collect(.klib_pkg("kin_pt_model")(pars = d[, c("pres", "temp", pars)], model = m, new_pres = newP, new_temp = newT,
                surface = input$pt_surface %||% defaults$pt_surface %||% "quadratic",
                transform = input$pt_transform %||% defaults$pt_transform %||% "none",
                x = seq(0, xmax, length.out = 200), const = cst)),
        error = function(e) { showNotification(paste(tr("Calculation failed:"), conditionMessage(e)), type = "error", duration = 8); NULL }))
    if (is.null(res)) return()
    rv$pt <- res$value; rv$pt_msgs <- c(res$msgs, extra)
    rv$pt$runs_used <- d
    rv$pt$x_type <- iv("x_type", "time")
  })

  pt_plot <- function() {
    pt <- rv$pt; req(pt, pt$curves)
    cv <- pt$curves
    cv$condition <- pt_condition(cv)
    p <- ggplot2::ggplot()
    gl <- rv$gcurves
    if (length(gl)) {
      obs <- do.call(rbind, lapply(names(gl), function(nm) data.frame(run = nm, x = gl[[nm]]$data$x, y = gl[[nm]]$data$y)))
      p <- p + ggplot2::geom_point(data = obs, ggplot2::aes(x = .data$x, y = .data$y, shape = .data$run), colour = "grey55", size = 1.8)
    }
    p + ggplot2::geom_line(data = cv, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$condition), linewidth = 1.1) +
      ggplot2::labs(title = paste0(tr("Predicted extraction curve"), ": ", mlabel(pt$model)),
                    x = x_label(pt$x_type), y = tr("Yield"), colour = tr("Condition"), shape = tr("Runs (data)")) +
      ggplot2::theme_bw()
  }
  pt_stats_df <- function() {
    fs <- rv$pt$fit_stats; req(fs)
    df <- data.frame(fs$parameter, fs$transform, fs$r2, fs$adj_r2, fs$q2, fs$rmse, stringsAsFactors = FALSE)
    names(df) <- c(tr("Parameter"), tr("Transform"), "R²", tr("Adj. R²"), "Q² (LOO)", "RMSE")
    df
  }
  pt_pred_df <- function() {
    pt <- rv$pt; req(pt$predicted_pars)
    df <- pt$predicted_pars
    ex <- pt$extrapolation
    df$in_range <- ifelse(ex$in_range, tr("yes"), tr("no"))
    df$in_hull <- ifelse(is.na(ex$in_hull), "-", ifelse(ex$in_hull, tr("yes"), tr("no")))
    df[[1]] <- u_out(df[[1]], "P"); df[[2]] <- u_out(df[[2]], "T")
    names(df)[1:2] <- c(kin_u_relabel(tr("Pressure (bar)")), kin_u_relabel(tr("Temperature (°C)")))
    names(df)[(ncol(df) - 1):ncol(df)] <- c(tr("Within run range"), tr("Within convex hull"))
    df
  }
  output$pt_plot <- renderPlotly({ req(rv$pt); quiet_ggplotly(pt_plot()) })
  output$pt_alerts <- renderUI({
    pt <- rv$pt; req(pt)
    msgs <- rv$pt_msgs
    ex <- pt$extrapolation
    out <- !is.null(ex) && any(!ex$in_range | (!is.na(ex$in_hull) & !ex$in_hull))
    tagList(
      if (out) div(class = "alert alert-danger", style = "padding: 8px 12px; font-size: 13px;", icon("triangle-exclamation"), " ",
                   tr("The new conditions lie outside the range of the runs: the prediction is an extrapolation.")),
      alert_box(msgs, title = tr("Messages from the fitting routines")))
  })
  output$pt_formula <- renderUI({ req(rv$pt); tags$p(class = "text-muted", style = "font-size: 12.5px;", tags$code(rv$pt$formula)) })
  output$pt_stats_table <- DT::renderDataTable(DT::datatable(.klib_sig(pt_stats_df()), rownames = FALSE, options = dt_opts()))
  output$pt_pred_table <- DT::renderDataTable(DT::datatable(.klib_sig(pt_pred_df(), 5), rownames = FALSE, options = dt_opts()))

  # ---- Reset ----------------------------------------------------------------------------------------------------
  observeEvent(input$reset, {
    set_curve(.klib_empty_curve(), "Time_min", "Yield")
    rv$cmp <- NULL; rv$cmp_msgs <- character(0); rv$cmp_meta <- NULL; rv$unc <- NULL
    rv$gcurves <- list(); set_gc_editor(.klib_empty_xy())
    rv$glob <- NULL; rv$glob_msgs <- character(0)
    rv$pt <- NULL; rv$pt_msgs <- character(0)
    rv$reg <- NULL; rv$reg_msgs <- character(0)
    d <- pt_template(defaults$pt_model %||% "zekovic"); rv$pt_src <- d; rv$pt_cur <- d
    updateSelectInput(session, "gc_sel", choices = character(0))
    upd_num <- c("dp_mm", "pres", "temp", "sc_L", "sc_D", "sc_mass_in", "sc_flow", "sc_ys", "sc_x0", "sc_eps", "yinf_value",
                 "nstart", "seed", "unc_level", "unc_n", "unc_seed", "pt_new_pres", "pt_new_temp", "pt_xmax",
                 "part_flow", "part_mass", "part_gamma", "part_ys", "part_s0", "reg_alpha", "reg_ratio_min", "reg_ratio_strong",
                 "reg_initial_frac", "reg_dead_volume")
    for (k in upd_num) if (!is.null(defaults[[k]])) {
      if (k %in% names(uq)) kin_u_update(session, ust, k, uq[[k]], defaults[[k]])   # defaults: bar / degC
      else updateNumericInput(session, k, value = defaults[[k]])
    }
    updateCheckboxGroupInput(session, "models", selected = defaults$models %||% c("logistic", "esquivel", "zekovic", "pkm", "spline"))
    updateSelectInput(session, "rank_by", selected = defaults$rank_by %||% "aicc")
    updateRadioButtons(session, "x_type", selected = defaults$x_type %||% "time")
    updateCheckboxInput(session, "cumulative", value = defaults$cumulative %||% TRUE)
    updateCheckboxInput(session, "fix_yinf", value = defaults$fix_yinf %||% FALSE)
    updateRadioButtons(session, "unc_method", selected = defaults$unc_method %||% "hessian")
    updateSelectInput(session, "glob_model", selected = defaults$glob_model %||% "zekovic")
    updateSelectInput(session, "pt_model", selected = defaults$pt_model %||% "zekovic")
    updateRadioButtons(session, "part_kd_form", selected = defaults$part_kd_form %||% "stepwise")
    updateTextInput(session, "part_fractions", value = defaults$part_fractions %||% "")
    if (is.null(defaults$part_s0)) updateNumericInput(session, "part_s0", value = NA)
    if (is.null(defaults$part_ys)) updateNumericInput(session, "part_ys", value = NA)
    updateSelectInput(session, "reg_example", selected = defaults$reg_example %||% "vasquez")
    rv$gc_key <- NULL
    updateSelectInput(session, "reg_model", selected = defaults$reg_model %||% "auto")
    showNotification(tr("All inputs and results were reset."), type = "message")
  })

  # ---- Export (CSV + PDF) -----------------------------------------------------------------------------------------
  setup_kv <- function() {
    kv <- function(l, v) list(label = l, value = as.character(v))
    out <- list()
    if (!is.null(rv$cmp_meta)) {
      m <- rv$cmp_meta
      out <- c(out, list(kv(tr("Abscissa"), x_label(m$x_type)), kv(tr("Abscissa column"), m$xcol), kv(tr("Yield column"), m$ycol),
                         kv(tr("Data points"), m$n), kv(tr("Rank by"), toupper(m$rank_by)),
                         kv(tr("Models"), paste(vapply(m$models, mlabel, ""), collapse = ", "))))
      if (!is.null(m$const$dp)) out <- c(out, list(kv(tr("Particle diameter (mm)"), signif(m$const$dp * 1000, 4))))
    }
    out
  }
  export_tables <- function() {
    out <- list()
    if (!is.null(rv$cmp)) {
      out[[tr("Model Ranking")]] <- .klib_sig(ranking_df(), 6)
      out[[tr("Model Parameters")]] <- .klib_sig(params_df(), 6)
    }
    if (!is.null(rv$unc)) {
      out[[paste0(tr("Parameter Confidence Intervals"), " - ", mlabel(rv$unc$model))]] <- .klib_sig(unc_df(), 6)
      cm <- rv$unc$corr
      if (!is.null(cm)) out[[tr("Parameter Correlation Matrix")]] <- data.frame(check.names = FALSE, " " = rownames(cm), round(cm, 4))
    }
    if (!is.null(rv$glob)) {
      out[[tr("Parameters per Curve")]] <- .klib_sig(glob_pars_df(), 6)
      ft <- glob_ftest_df(); if (!is.null(ft)) out[[tr("Shared vs Separate Fits (F-test)")]] <- .klib_sig(ft, 6)
    }
    if (!is.null(rv$pt)) {
      out[[tr("Response Surfaces")]] <- .klib_sig(pt_stats_df(), 6)
      out[[tr("Predicted Parameters")]] <- .klib_sig(pt_pred_df(), 6)
      cv <- rv$pt$curves[, c("x", "y")]; names(cv) <- c(x_label(rv$pt$x_type), tr("Yield"))
      out[[tr("Predicted extraction curve")]] <- .klib_sig(cv, 6)
    }
    c(out, reg_tables())
  }
  # Titled CSV blocks (UTF-8 with BOM) for the module export and the regime-test export
  write_csv_blocks <- function(file, tabs) {
    con <- file(file, "wb"); on.exit(close(con), add = TRUE); writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
    wblock <- function(title, df) { if (is.null(df) || !nrow(df)) return(invisible())
      writeBin(charToRaw(enc2utf8(paste0('"', gsub('"', '""', title), '"\r\n'))), con)
      tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
      utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con); writeBin(charToRaw("\r\n"), con) }
    for (nm in names(tabs)) wblock(nm, tabs[[nm]])
  }
  output$export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_kin_lib_results"), ".csv"),
    content = function(file) write_csv_blocks(file, export_tables()), contentType = "text/csv")
  # The module's PDF report (Export > PDF and the combined project report)
  write_pdf_report <- function(file) {
    logo <- if (file.exists("www/altraflora-15-min.png")) "www/altraflora-15-min.png" else NULL
    ver  <- tryCatch(paste0("supeRcrit v", as.character(utils::packageVersion("supeRcrit"))), error = function(e) "supeRcrit")
    secs <- list()
    if (!is.null(rv$cmp)) {
      b <- rv$cmp$table[1, ]
      secs <- c(secs, list(
        list(title = tr("Model Comparison"),
             kpis = list(list(label = tr("Best model"), value = mlabel(b$model), color = "#00a65a"),
                         list(label = tr("Akaike weight"), value = sprintf("%.3f", b$weight), color = "#3c8dbc"),
                         list(label = "R²", value = sprintf("%.4f", b$r2), color = "#605ca8"),
                         list(label = "AARD (%)", value = sprintf("%.2f", b$aard), color = "#f39c12")),
             table = .klib_sig(ranking_df(), 4), table_title = tr("Model Ranking"), body_size = 8,
             paragraph = if (length(rv$cmp_msgs)) paste(rv$cmp_msgs, collapse = "\n") else NULL,
             plots = list(list(plot = overlay_plot(), title = NULL, height = 3.6))),
        list(title = tr("Model Parameters"), table = .klib_sig(params_df(), 5), body_size = 8.5)))
    }
    if (!is.null(rv$unc)) {
      u <- rv$unc
      cm <- u$corr
      secs <- c(secs, list(list(title = paste0(tr("Parameter Uncertainty"), " - ", mlabel(u$model)),
        context = list(list(label = tr("Method"), value = if (u$method == "hessian") tr("Hessian (asymptotic)") else sprintf("%s (%d/%d)", tr("Bootstrap"), u$n_success, u$n)),
                       list(label = tr("Confidence level"), value = format(u$level))),
        paragraph = if (length(u$flags)) paste0(tr("Identifiability warnings"), ":\n", paste0("- ", u$flags, collapse = "\n")) else tr("No identifiability problems detected."),
        paragraph_col = if (length(u$flags)) "#b45309" else NULL,
        table = .klib_sig(unc_df(), 4), table_title = tr("Parameter Confidence Intervals"))),
        if (!is.null(cm)) list(list(title = tr("Parameter Correlation Matrix"),
          table = data.frame(check.names = FALSE, " " = rownames(cm), round(cm, 3))))
      )
    }
    if (!is.null(rv$glob)) {
      g <- rv$glob
      secs <- c(secs, list(list(title = paste0(tr("Global fit"), ": ", mlabel(g$model)),
        context = list(list(label = tr("Shared parameters"), value = if (length(g$shared)) paste(names(g$shared), collapse = ", ") else "-"),
                       list(label = "R²", value = sprintf("%.4f", g$metrics[["r2"]]))),
        table = .klib_sig(glob_pars_df(), 4), table_title = tr("Parameters per Curve"),
        plots = list(list(plot = glob_plot(), title = NULL, height = 3.4)))))
      ft <- glob_ftest_df()
      if (!is.null(ft)) secs <- c(secs, list(list(title = tr("Shared vs Separate Fits (F-test)"), table = .klib_sig(ft, 4))))
    }
    if (!is.null(rv$pt)) {
      pt <- rv$pt
      secs <- c(secs, list(list(title = tr("Predict at New P/T"),
        context = list(list(label = tr("Model"), value = mlabel(pt$model)), list(label = tr("Response surface"), value = pt$formula)),
        paragraph = if (length(rv$pt_msgs)) paste(rv$pt_msgs, collapse = "\n") else NULL,
        table = .klib_sig(pt_stats_df(), 4), table_title = tr("Response Surfaces"),
        plots = list(list(plot = pt_plot(), title = NULL, height = 3.4))),
        list(title = tr("Predicted Parameters"), table = .klib_sig(pt_pred_df(), 4))))
    }
    if (!is.null(rv$reg)) {
      r <- rv$reg
      secs <- c(secs, list(list(title = tr("Two-flow-rate regime test"),
        kpis = list(list(label = tr("Verdict"), value = reg_verdict_label(r$verdict), color = "#00a65a"),
                    list(label = "SSE(time)/SSE(S/F)", value = format(signif(r$sse_ratio, 3)), color = "#3c8dbc"),
                    list(label = tr("Scale-up criterion"), value = reg_scaleup_label(r$scaleup), color = "#605ca8")),
        paragraph = paste(c(reg_explanation(r), rv$reg_msgs), collapse = "\n"),
        table = .klib_sig(reg_stats_df(), 4), table_title = tr("Superposition Statistics"), body_size = 8,
        plots = list(list(plot = reg_plot_obj(), title = NULL, height = 3.2))),
        list(title = tr("Initial Slopes"), table = .klib_sig(reg_init_df(), 4))))
    }
    export <- list(title = tr("Extraction Kinetics Model Library - Report"),
                   intro = tr("Comparison, uncertainty and global fits of extraction-kinetics models."),
                   setup = setup_kv(), sections = secs)
    build_module_pdf_report(export, i18n_r(), file, company = ver, logo = logo)
  }
  output$export_pdf <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_kin_lib_report"), ".pdf"),
    content = function(file) {
      pid <- showNotification(tr("Preparing export..."), type = "message", duration = NULL); on.exit(removeNotification(pid), add = TRUE)
      tryCatch(write_pdf_report(file),
               error = function(e) showNotification(paste(tr("Error exporting:"), conditionMessage(e)), type = "error", duration = 8))
    })
  if (exists("register_report"))
    register_report(session, id = "kin_lib", title = i18n$t("Model Library"),
                    fn = function(file) isolate(write_pdf_report(file)),
                    available = function() isolate(!is.null(rv$cmp) || !is.null(rv$unc) || !is.null(rv$glob) || !is.null(rv$pt) || !is.null(rv$reg)))

  # ---- Project file hook --------------------------------------------------------------------------------------------
  if (exists("register_project_hook")) {
    register_project_hook(session, "kin_lib",
      get = function() list(units = isolate(units_pref(session)), curve = isolate(rv$curve_cur), x_col = isolate(input$x_col %||% rv$x_def),
                            y_col = isolate(input$y_col %||% rv$y_def), gcurves = isolate(rv$gcurves),
                            pt_runs = isolate(rv$pt_cur), reg_meta = isolate(rv$reg_meta)),
      set = function(x) {
        if (is.data.frame(x$curve) && ncol(x$curve) >= 2) set_curve(x$curve, x$x_col, x$y_col)
        if (is.list(x$gcurves)) {
          rv$gcurves <- x$gcurves
          updateSelectInput(session, "gc_sel", choices = names(x$gcurves),
                            selected = if (length(x$gcurves)) names(x$gcurves)[1] else character(0))
        }
        if (is.data.frame(x$reg_meta)) {   # regime-test flows / masses of the restored curves
          rv$reg_meta <- x$reg_meta; d <- reg_sync(); rv$reg_meta <- d; rv$reg_src <- d
        }
        if (is.data.frame(x$pt_runs)) { rv$pt_src <- x$pt_runs; rv$pt_cur <- x$pt_runs }
      })
  }
}
