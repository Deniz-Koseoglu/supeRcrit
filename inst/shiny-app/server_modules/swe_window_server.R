# SWE Temperature Window Server Module
# (a) two-site desorption + degradation fits per temperature (swe_fit_deg) -> Arrhenius (swe_arrhenius) for k1, k2, kd;
# (b) temperature-time operating window under degradation / by-product limits (swe_window);
# (c) subcritical water properties at the chosen temperature (water_props);
# (d) severity factor log R0 / combined severity of the optimum or of a logged profile, iso-severity lines
#     (swe_severity, swe_severity_profile, swe_temperature_profile, swe_isoseverity);
# (e) solubility of the target compound in subcritical water vs temperature and the minimum water-to-feed ratio
#     (swe_water_solubility, swe_fit_water_solubility).

# ---- Module-level helpers (prefixed .sww_: every app file is sourced into the global environment) ----------
# Package function by name from the namespace (the SWE functions are not all exported in NAMESPACE yet).
.sww_pkg <- function(f) get(f, envir = asNamespace("supeRcrit"), inherits = FALSE)
.sww_num <- function(x) suppressWarnings(as.numeric(x)[1])
.sww_ok <- function(x) isTRUE(is.finite(.sww_num(x)))
.sww_fmt <- function(x, d = 4) {
  x <- suppressWarnings(as.numeric(x)[1])
  if (!isTRUE(is.finite(x))) return("\u2014")
  format(signif(x, d), trim = TRUE, scientific = abs(x) > 0 && (abs(x) < 1e-3 || abs(x) >= 1e6), drop0trailing = TRUE)
}
.sww_palette <- function(n) {
  base <- c("#1f77b4", "#d62728", "#2ca02c", "#ff7f0e", "#9467bd", "#8c564b", "#e377c2", "#17becf", "#7f7f7f", "#bcbd22")
  rep_len(base, n)
}
# Temperatures (internal degC) from column names: the last number in the name (Yield_120C -> 120,
# Yield_ppm_100C -> 100). A unit letter right after the number (C / F / K) gives its unit; a bare number is read in
# the displayed temperature unit.
.sww_temps_from_names <- function(nms) {
  vapply(nms, function(s) {
    m <- regmatches(s, gregexpr("-?[0-9]+(\\.[0-9]+)?\\s*°?[CFK]?", s))[[1]]
    if (!length(m)) return(NA_real_)
    m <- m[length(m)]
    x <- as.numeric(regmatches(m, regexpr("-?[0-9]+(\\.[0-9]+)?", m)))
    un <- if (grepl("[CFK]$", m)) substring(m, nchar(m)) else NULL
    u_in(x, "T", unit = un)
  }, numeric(1), USE.NAMES = FALSE)
}
# Temperatures for display (input text, headers, legends): internal degC -> displayed unit
.sww_tdisp <- function(x) signif(u_out(as.numeric(x), "T"), 6)
.sww_tlab <- function(x) paste0(vapply(.sww_tdisp(x), .sww_fmt, ""), " ", u_lab("T"))
# Full-precision temperature text (column names are kept as entered at the default units)
.sww_tstr <- function(x) if (kin_u_is_default()) as.character(x) else as.character(.sww_tdisp(x))
# Parse a "120, 150, 180" list (commas / semicolons / spaces)
.sww_parse_temps <- function(txt) {
  if (is.null(txt) || !nzchar(trimws(txt))) return(numeric(0))
  v <- suppressWarnings(as.numeric(strsplit(trimws(txt), "[,; ]+")[[1]]))
  v[is.finite(v)]
}
# Wide data (first column time, then one yield column per temperature) -> internal frame t | "<T1>" | "<T2>" ...
.sww_as_wide <- function(df, temps = NULL) {
  df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
  if (ncol(df) < 2) stop("The data need a time column and at least one yield column.")
  num <- function(v) { if (is.character(v) || is.factor(v)) v <- gsub(",", ".", as.character(v), fixed = TRUE); suppressWarnings(as.numeric(v)) }
  out <- data.frame(t = num(df[[1]]))
  if (is.null(temps)) temps <- .sww_temps_from_names(names(df)[-1])
  if (any(!is.finite(temps)) || anyDuplicated(temps))
    stop("Could not read a distinct temperature from every yield column name (e.g. Yield_120C).")
  for (i in seq_along(temps)) out[[as.character(temps[i])]] <- num(df[[i + 1]])
  out
}
.sww_empty <- function(temps, n = 10) {
  out <- data.frame(t = rep(NA_real_, n))
  for (tt in temps) out[[as.character(tt)]] <- rep(NA_real_, n)
  out
}
.sww_read_file <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("Reading Excel files needs the 'readxl' package.")
    return(as.data.frame(readxl::read_excel(path), check.names = FALSE))
  }
  df <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  if (ncol(df) < 2) df <- utils::read.csv(path, sep = ";", check.names = FALSE, stringsAsFactors = FALSE)
  if (ncol(df) < 2) df <- utils::read.delim(path, check.names = FALSE, stringsAsFactors = FALSE)
  df
}
# Matrix (rows = temperatures, cols = times) of one grid column of a swe_window() result
.sww_grid_mat <- function(grid, col) {
  Tg <- sort(unique(grid$T_C)); tg <- sort(unique(grid$t))
  m <- matrix(NA_real_, length(Tg), length(tg))
  m[cbind(match(grid$T_C, Tg), match(grid$t, tg))] <- as.numeric(grid[[col]])
  list(T = Tg, t = tg, z = m)
}
# ---- Severity factor / solubility-in-water helpers ----------------------------------------------------------
.sww_or <- function(x, fallback) { v <- .sww_num(x); if (is.finite(v)) v else fallback }
# Same numbers (NA pattern and values within a relative 1e-9): stops table <-> state round trips from looping
.sww_same <- function(a, b) length(a) == length(b) && identical(is.na(a), is.na(b)) &&
  all(abs(a - b) <= 1e-9 * pmax(1, abs(b)), na.rm = TRUE)
.sww_empty_pts <- function(n, a, b) { out <- data.frame(rep(NA_real_, n), rep(NA_real_, n)); names(out) <- c(a, b); out }
# "Nice" automatic iso-severity levels spanning [lo, hi] (at most 8 lines)
.sww_auto_levels <- function(lo, hi) {
  if (!is.finite(lo) || !is.finite(hi) || hi <= lo) return(numeric(0))
  for (st in c(0.25, 0.5, 1, 2)) {
    lv <- seq(ceiling(lo / st) * st, floor(hi / st) * st, by = st)
    if (length(lv) <= 8) return(lv[lv > lo & lv < hi])
  }
  pretty(c(lo, hi), n = 6)
}
# Published constants of the solubility correlations (crystalline solids); a solute that is liquid at T0 uses C = 0
# (the cubic term over-predicts liquids 25-100-fold at 200 degC: Miller & Hawthorne 2000; Mathis et al. 2004)
.sww_C_default <- c(miller = 15, srinivas = 11)
.sww_C_for <- function(model, state) if (identical(state, "liquid")) 0 else .sww_C_default[[if (identical(model, "srinivas")) "srinivas" else "miller"]]
.sww_Mw <- 18.015268
# Solubility examples: ambient value S0 at T0 in `unit` and MEASURED points (T_C, S in the same unit; NULL = none).
#  - chrysene: x0 from Miller et al. (1998) as tabulated by Yabalak et al. (2023, Table 1); no measured table available.
#  - anthracene: x0 as above; points = Karasek, Planeta & Roth (2006) J. Chem. Eng. Data 51:616 (NIST ThermoML
#    je050427r), mole fraction, 3.9-7.7 MPa.
#  - gallic / protocatechuic / catechin: Srinivas, King, Howard & Monrad (2010) J. Chem. Eng. Data 55:3101 (NIST ThermoML
#    je901097n), deposited as mass concentration (kg/m3) per volume of WATER (up to 2870 g/L), read as g per kg water
#    (gives the mole fractions tabulated by Yabalak et al. 2023, Table 3); T0 = 298.75 K.
# `src` is the (translated) source notice shown on loading and with the results.
.sww_srinivas_T <- c(41.5, 61.8, 82.1, 102.2, 122.5, 142.7)
.sww_sol_examples <- list(
  chrysene = list(S0 = 6.30e-10, unit = "x", T0 = 25, M = 228.29, model = "miller", class = "neutral",
                  T_range = c(25, 225), pts = NULL,
                  src = "Chrysene: ambient solubility x0 = 6.3e-10 at 25 °C (Miller et al. 1998, as tabulated by Yabalak et al. 2023, Table 1). No measured high-temperature table is available here, so no points are loaded."),
  anthracene = list(S0 = 8.10e-9, unit = "x", T0 = 25, M = 178.23, model = "miller", class = "neutral", T_range = c(25, 210),
                    pts = data.frame(T_C = c(40.05, 60.05, 80.05, 100.05, 120.05, 140.05, 160.05, 180.05, 200.05, 210.05),
                                     S = c(1.19e-8, 4.22e-8, 1.37e-7, 4.57e-7, 1.54e-6, 5.37e-6, 1.59e-5, 4.84e-5, 1.30e-4, 2.20e-4)),
                    src = "Anthracene: x0 = 8.1e-9 at 25 °C (Miller et al. 1998, as tabulated by Yabalak et al. 2023) and 10 mole fractions measured at 40–210 °C and 3.9–7.7 MPa (Karásek, Planeta & Roth 2006, J. Chem. Eng. Data 51, 616–622; NIST ThermoML record). Fit C gives about 14.4 (published 15)."),
  gallic = list(S0 = 13, unit = "gkg", T0 = 25.6, M = 170.12, model = "srinivas", class = "phenolic", T_range = c(25.6, 142.7),
                pts = data.frame(T_C = .sww_srinivas_T, S = c(25, 83.7, 211, 532, 1000, 2870)),
                src = "Gallic acid: solubilities measured at 25.6–142.7 °C by Srinivas, King, Howard & Monrad (2010), J. Chem. Eng. Data 55, 3101–3108 (NIST ThermoML record), loaded as g per kg water. Fit C gives about 11.1 (published 11)."),
  protocatechuic = list(S0 = 29.4, unit = "gkg", T0 = 25.6, M = 154.12, model = "srinivas", class = "phenolic", T_range = c(25.6, 142.7),
                        pts = data.frame(T_C = .sww_srinivas_T, S = c(44.3, 95.3, 175, 305, 773, 1180)),
                        src = "Protocatechuic acid: solubilities measured at 25.6–142.7 °C by Srinivas et al. (2010), J. Chem. Eng. Data 55, 3101–3108 (NIST ThermoML record), loaded as g per kg water. Fit C gives about 6.5: the published C = 11 over-predicts this compound up to 3-fold."),
  catechin = list(S0 = 2.26, unit = "gkg", T0 = 25.6, M = 290.27, model = "srinivas", class = "phenolic", T_range = c(25.6, 142.7),
                  pts = data.frame(T_C = .sww_srinivas_T, S = c(5.03, 44.4, 128, 263, 423, 576)),
                  src = "(+)-Catechin: solubilities measured at 25.6–142.7 °C by Srinivas et al. (2010), J. Chem. Eng. Data 55, 3101–3108 (NIST ThermoML record), loaded as g per kg water. Fit C gives about 12.9: the published C = 11 under-predicts this compound up to about 2.4-fold."))
# Logged temperature profile example (Severity Factor): Alonso-Riano et al. (2023) Ind. Crops Prod. 191:115927, Sec. 3.2,
# Eq. (5) inputs -- 100 -> 174 degC in 9.04 min, 45 min at 174 degC, 174 -> 100 degC in 61.87 min (linear segments built
# from the stated durations; Fig. 3 not digitised). log R0 = 3.95; the hold alone gives the reported 3.83.
.sww_sev_example <- data.frame(t = c(0, 9.04, 54.04, 115.91), T_C = c(100, 174, 174, 100))
.sww_sev_example_src <- "Example profile: laboratory-scale subcritical water treatment of brewer's spent grain, Alonso-Riaño et al. (2023), Ind. Crops Prod. 191, 115927 (Sec. 3.2, Eq. 5 inputs): 100 → 174 °C in 9.04 min, 45 min at 174 °C, 174 → 100 °C in 61.87 min, linear segments built from the stated durations (Fig. 3 not digitised). Expected log R0 = 3.95; the hold alone gives the reported 3.83. The paper's three-stage value of 7.47 is not reproducible. No liquor pH is reported, so CS is not shown."
# Fit settings of the source model of a curve example (swex): Duba (2015) fitted his Eq. 6.2 (= the two-site model with
# kd = 0) with F = 0.24 fixed for all conditions (thesis p.84, Eq. 6.5; Table 6.2). Other examples: f and kd fitted.
.sww_curve_ex_model <- list(
  duba1 = list(kd = 0, note = "Duba (2015, Table 6.2) fitted Eq. 6.2 with F = 0.24 fixed and no degradation term (kd = 0, both set here). On these digitised curves the published 80 and 120 °C sets fit poorly (AARD about 16% and 12%, against the reported 1.2%) and the fit returns roughly their k1 values swapped; at 100 °C k1 and k2 are poorly identified. Do not read this example as a validation of Table 6.2."),
  duba2 = list(kd = 0, note = "Duba (2015, Table 6.2) fitted Eq. 6.2 with F = 0.24 fixed and no degradation term (kd = 0, both set here). With these settings k2 agrees closely with the published values and k1 within about 20%."))
.sww_pub_note_default <- "Published two-site parameters of the example, for comparison; the site labelling, model and fitting conditions of the source may differ from this fit."

swe_window_server <- function(input, output, session, defaults, i18n, tablang) {
  ns <- session$ns
  i18n_r <- reactive({ i18n })
  tr <- function(x) i18n_r()$t(x)
  dflt <- function(key, fallback) { v <- defaults[[key]]; if (is.null(v) || (length(v) == 1 && is.na(v))) fallback else v }

  output$swe_window_HELP <- renderUI(create_help_modal(i18n_r, "swe_window_help_en"))

  # ---- Display units (pressure / temperature) ---------------------------------------------------------------
  # Curve temperatures (column names), fits and windows stay in degC and water pressures in bar; the inputs and
  # every output show the preferred units (utils/units.R, kin_u_* helpers in utils/kinetic_helpers.R).
  ust <- kin_u_tracker()
  uin <- function(id, q) kin_u_read(ust, id, q, input[[id]])
  kin_u_sync_inputs(input, session, ust, list(
    list(id = "T_min", q = "T", key = "Min. temperature (°C)", min = 1, max = 370),
    list(id = "T_max", q = "T", key = "Max. temperature (°C)", min = 1, max = 370),
    list(id = "water_T", q = "T", key = "Temperature (°C)", min = 1, max = 373,
         help = "Temperature for the water-properties table. Leave empty to use the optimum temperature of the window."),
    list(id = "water_P", q = "P", key = "Pressure (bar)", min = 1, max = 220),
    # severity factor (omega is a temperature DIFFERENCE) and solubility in water
    list(id = "sev_T_ref", q = "T", key = "Reference temperature (°C)", min = 1, max = 370,
         help = "Reference temperature of the severity factor: 100 °C by convention (Overend & Chornet 1987)."),
    list(id = "sev_omega", q = "dT", key = "ω (°C)",
         help = "Empirical temperature parameter of the severity factor, 14.75 by convention (calibrated on lignocellulose hydrolysis). It corresponds to an activation energy Ea ≈ R·Tref²/ω (about 78 kJ/mol), so another value can be used for reactions with a different Ea."),
    list(id = "sev_T_start", q = "T", key = "Start temperature (°C)", min = 1, max = 370),
    list(id = "sev_T_end", q = "T", key = "End temperature (°C)", min = 1, max = 370),
    list(id = "sol_T0", q = "T", key = "Reference temperature T0 (°C)", min = 1, max = 370),
    list(id = "sol_T_min", q = "T", key = "Min. temperature (°C)", min = 1, max = 370),
    list(id = "sol_T_max", q = "T", key = "Max. temperature (°C)", min = 1, max = 370),
    list(id = "sol_P", q = "P", key = "Pressure (bar)", min = 1, max = 220)
  ), i18n, on_change = function(old, new) {
    updateTextInput(session, "temps", label = kin_u_label(i18n, "Temperatures (°C), comma-separated",
      "One yield column per temperature. Editing this list renames, adds or removes the temperature columns of the table."),
      value = if (!identical(old$T, new$T)) paste(.sww_tstr(names(curve_data())[-1]), collapse = ", ") else NULL)
    updateRadioButtons(session, "water_P_mode", choiceNames = list(tr("Saturation"), kin_u_relabel(tr("Custom (bar)"))),
                       choiceValues = c("sat", "custom"), selected = input$water_P_mode %||% "sat", inline = TRUE)
    updateRadioButtons(session, "sol_P_mode", choiceNames = list(tr("Saturation"), kin_u_relabel(tr("Custom (bar)"))),
                       choiceValues = c("sat", "custom"), selected = input$sol_P_mode %||% "sat", inline = TRUE)
  })

  # ---- State ------------------------------------------------------------------------------------------
  curve_data <- reactiveVal(.sww_empty(.sww_parse_temps(dflt("temps", "120, 150, 180"))))
  rv <- reactiveValues(fits = NULL, fit_tab = NULL, fit_warn = character(0), arr = NULL, arr_tab = NULL,
                       fit_settings = NULL, win = NULL, win_warn = character(0), win_settings = NULL,
                       sol = NULL, sol_fit = NULL, ex_pub = NULL)
  # Logged temperature profile (time in the selected profile unit, temperature internal degC) and measured
  # solubilities (temperature internal degC, solubility in the unit of the ambient solubility)
  sev_profile <- reactiveVal(.sww_empty_pts(8, "t", "T_C"))
  sol_points <- reactiveVal(.sww_empty_pts(6, "T_C", "S"))
  # Source notices of loaded examples (English keys; cleared when the data are edited, replaced or cleared)
  sev_ex_src <- reactiveVal(NULL)
  sol_ex_src <- reactiveVal(NULL)

  output$has_fit <- reactive(!is.null(rv$fits))
  output$has_pub <- reactive(!is.null(rv$fits) && !is.null(rv$ex_pub))
  outputOptions(output, "has_pub", suspendWhenHidden = FALSE)
  output$has_arr <- reactive(!is.null(rv$arr_tab) && nrow(rv$arr_tab) > 0)
  output$has_win <- reactive(!is.null(rv$win))
  output$has_sev <- reactive(isTRUE(sev_res()$ok))
  output$has_sol <- reactive(!is.null(rv$sol))
  output$has_results <- reactive(!is.null(rv$fits) || !is.null(rv$win) || isTRUE(sev_res()$ok) || !is.null(rv$sol))
  for (o in c("has_fit", "has_arr", "has_win", "has_sev", "has_sol", "has_results")) outputOptions(output, o, suspendWhenHidden = FALSE)

  temps_now <- reactive(suppressWarnings(as.numeric(names(curve_data())[-1])))

  # ---- Data table ---------------------------------------------------------------------------------------
  output$curve_table <- rhandsontable::renderRHandsontable({
    df <- curve_data()
    hdr <- c(tr("Time (min)"), paste0(.sww_tstr(names(df)[-1]), " ", u_lab("T")))
    rhandsontable::rhandsontable(df, colHeaders = hdr, rowHeaders = NULL, stretchH = "all", height = 260) |>
      rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE)
  })
  observeEvent(input$curve_table, {
    new <- tryCatch(rhandsontable::hot_to_r(input$curve_table), error = function(e) NULL)
    cur <- curve_data()
    if (is.null(new) || ncol(new) != ncol(cur)) return()
    new <- as.data.frame(lapply(new, function(v) suppressWarnings(as.numeric(v))))
    names(new) <- names(cur)
    cur[] <- lapply(cur, as.numeric)
    if (!identical(new, cur)) curve_data(new)
  })

  # Set the data and keep the temperature list in step (the rename observer then sees no change)
  set_curves <- function(df) {
    curve_data(df)
    updateTextInput(session, "temps", value = paste(.sww_tstr(names(df)[-1]), collapse = ", "))
  }
  observeEvent(input$temps, {
    tv <- .sww_parse_temps(input$temps)
    if (!length(tv)) return()
    if (anyDuplicated(tv)) { showNotification(tr("Temperatures must be distinct."), type = "warning"); return() }
    cur <- curve_data()
    if (identical(as.character(tv), .sww_tstr(names(cur)[-1]))) return()   # the list as shown: nothing changed
    tv <- u_in(tv, "T")                                                    # displayed unit -> internal degC
    if (!kin_u_is_default()) {
      # keep the exact internal temperatures of unchanged entries (the displayed values are rounded)
      old <- suppressWarnings(as.numeric(names(cur)[-1]))
      for (i in seq_along(tv)) { j <- which(abs(old - tv[i]) < 1e-6 * max(1, abs(tv[i]))); if (length(j)) tv[i] <- old[j[1]] }
      if (identical(as.character(tv), names(cur)[-1])) return()
    }
    out <- data.frame(t = cur$t)
    for (i in seq_along(tv)) out[[as.character(tv[i])]] <- if (i + 1 <= ncol(cur)) cur[[i + 1]] else rep(NA_real_, nrow(cur))
    curve_data(out)
  }, ignoreInit = TRUE)

  observeEvent(input$upload, {
    req(input$upload)
    df <- tryCatch(.sww_as_wide(.sww_read_file(input$upload$datapath, input$upload$name)),
                   error = function(e) { showNotification(paste(tr("Error loading file:"), conditionMessage(e)), type = "error"); NULL })
    if (is.null(df)) return()
    set_curves(df)
    rv$ex_pub <- NULL
    showNotification(sprintf(tr("Loaded %d curve(s)."), ncol(df) - 1L), type = "message")
  })

  observeEvent(input$load_example, {
    nm <- input$example_set %||% "duba1"
    ex <- tryCatch(supeRcrit::swex[[nm]], error = function(e) NULL)
    if (is.null(ex)) { showNotification(tr("Example data file not found."), type = "error"); return() }
    df <- tryCatch(.sww_as_wide(ex$data), error = function(e) NULL)
    if (is.null(df)) { showNotification(tr("Example data file not found."), type = "error"); return() }
    set_curves(df)
    c0 <- .sww_num(ex$input_pars[["c0"]])
    if (is.finite(c0)) { updateNumericInput(session, "c0", value = c0); updateNumericInput(session, "c0_win", value = c0) }
    # Fit settings of the source model: a published fixed f is fixed here too (otherwise f is fitted, so that a previous
    # example does not leave it fixed); kd is fixed where the source used no degradation term (Duba 2015), else fitted
    fx <- if ("f" %in% names(ex$input_pars)) .sww_num(ex$input_pars[["f"]]) else NA_real_
    if (is.finite(fx)) updateNumericInput(session, "f_value", value = fx)
    updateRadioButtons(session, "f_mode", selected = if (is.finite(fx)) "fixed" else "fit")
    em <- .sww_curve_ex_model[[nm]]
    if (!is.null(em$kd)) updateNumericInput(session, "kd_value", value = em$kd)
    updateRadioButtons(session, "kd_mode", selected = if (!is.null(em$kd)) "fixed" else "fit")
    updateRadioButtons(session, "input_type", selected = "manual")
    # Published parameters (k1, k2, f per temperature) for comparison with the fit
    op <- ex$output_pars
    rv$ex_pub <- if (is.data.frame(op) && nrow(op) && all(c("k1", "k2") %in% names(op))) {
      fpub <- if ("f" %in% names(op)) suppressWarnings(as.numeric(op$f)) else rep(NA_real_, nrow(op))
      fpub[!is.finite(fpub) & is.finite(fx)] <- fx
      list(name = nm, citation = ex$citation %||% "", note = em$note %||% .sww_pub_note_default,
           tab = data.frame(T_C = .sww_temps_from_names(as.character(op$response %||% rep(NA_character_, nrow(op)))),
                            k1 = suppressWarnings(as.numeric(op$k1)), k2 = suppressWarnings(as.numeric(op$k2)), f = fpub))
    } else NULL
    showNotification(tr("Example data loaded successfully!"), type = "message")
  })

  observeEvent(input$clear_data, {
    tv <- temps_now(); if (!length(tv) || any(!is.finite(tv))) tv <- c(120, 150, 180)
    curve_data(.sww_empty(tv))
    rv$ex_pub <- NULL
    showNotification(tr("Data cleared."), type = "message")
  })

  # ---- Kinetic fit --------------------------------------------------------------------------------------
  valid_curves <- function() {
    df <- curve_data(); tv <- temps_now()
    out <- list()
    for (i in seq_along(tv)) {
      y <- df[[i + 1]]; ok <- is.finite(df$t) & is.finite(y)
      if (sum(ok) >= 3 && is.finite(tv[i])) out[[length(out) + 1]] <- list(T = tv[i], t = df$t[ok], y = y[ok])
    }
    out
  }

  run_fit <- function() {
    cvs <- valid_curves()
    if (!length(cvs)) { showNotification(tr("Please load data before calculating."), type = "warning"); return(FALSE) }
    mode <- input$mode %||% "parallel"
    c0 <- .sww_num(input$c0); c0 <- if (is.finite(c0) && c0 > 0) c0 else NULL
    kd <- if (identical(input$kd_mode, "fixed")) .sww_num(input$kd_value) else NULL
    fx <- if (identical(input$f_mode, "fixed")) .sww_num(input$f_value) else NULL
    if (!is.null(kd) && !(is.finite(kd) && kd >= 0)) { showNotification(tr("A fixed kd must be a non-negative number."), type = "error"); return(FALSE) }
    if (!is.null(fx) && !(is.finite(fx) && fx >= 0 && fx <= 1)) { showNotification(tr("A fixed f must be between 0 and 1."), type = "error"); return(FALSE) }
    if (is.null(c0) && is.null(kd) && mode == "parallel") {
      showNotification(tr("In the parallel scheme c0 is needed to fit kd: enter the total content c0 or fix kd."), type = "error", duration = 8)
      return(FALSE)
    }
    nst <- .sww_num(input$nstart); if (!is.finite(nst) || nst < 1) nst <- 40
    warns <- character(0); fits <- list()
    withProgress(message = tr("Fitting kinetic curves..."), value = 0, {
      for (cv in cvs) {
        incProgress(1 / length(cvs), detail = .sww_tlab(cv$T))
        f <- tryCatch(withCallingHandlers(
            .sww_pkg("swe_fit_deg")(cv$t, cv$y, c0 = c0, kd = kd, f = fx, mode = mode, nstart = round(nst)),
            warning = function(w) { warns <<- c(warns, paste0(.sww_tlab(cv$T), ": ", conditionMessage(w))); invokeRestart("muffleWarning") }),
          error = function(e) { warns <<- c(warns, paste0(.sww_tlab(cv$T), ": ", tr("Calculation failed:"), " ", conditionMessage(e))); NULL })
        if (!is.null(f)) { f$T <- cv$T; fits[[as.character(cv$T)]] <- f }
      }
    })
    if (!length(fits)) {
      rv$fit_warn <- warns
      showNotification(paste(tr("Calculation failed:"), paste(warns, collapse = "; ")), type = "error", duration = 8)
      return(FALSE)
    }
    tab <- do.call(rbind, lapply(fits, function(f) data.frame(
      T_C = f$T, k1 = f$pars[["k1"]], k2 = f$pars[["k2"]], f = f$pars[["f"]], kd = f$pars[["kd"]], c0 = f$pars[["c0"]],
      plateau = f$plateau, r2 = .sww_num(f$errors[["r2"]]), aard = .sww_num(f$errors[["aard"]]),
      n_at_best = f$optim$n_at_best, n_starts = f$optim$n_starts)))
    tab <- tab[order(tab$T_C), ]; rownames(tab) <- NULL
    # Arrhenius for k1, k2 and (when fitted and positive somewhere) kd
    arr <- list(); arr_rows <- list()
    if (length(unique(tab$T_C)) >= 2) {
      pars <- c("k1", "k2", if (is.null(kd) && any(tab$kd > 0)) "kd")
      for (p in pars) {
        a <- tryCatch(withCallingHandlers(.sww_pkg("swe_arrhenius")(tab$T_C, tab[[p]]),
            warning = function(w) { warns <<- c(warns, paste0(p, ": ", conditionMessage(w))); invokeRestart("muffleWarning") }),
          error = function(e) { warns <<- c(warns, paste0(p, ": ", conditionMessage(e))); NULL })
        if (!is.null(a)) {
          arr[[p]] <- a
          arr_rows[[p]] <- data.frame(parameter = p, A = a$A, Ea_kJ = a$Ea_kJ, r2 = a$r2, n = a$n)
        }
      }
    } else warns <- c(warns, tr("At least two temperatures are needed for the Arrhenius fit."))
    rv$fits <- fits; rv$fit_tab <- tab; rv$fit_warn <- unique(warns)
    rv$arr <- if (length(arr)) arr else NULL
    rv$arr_tab <- if (length(arr_rows)) do.call(rbind, arr_rows) else NULL
    rv$fit_settings <- list(mode = mode, c0 = c0, kd = kd, f = fx)
    # Window inputs follow the fit
    updateNumericInput(session, "f_win", value = round(mean(tab$f), 4))
    updateNumericInput(session, "c0_win", value = signif(stats::median(tab$c0), 6))
    sync_manual()
    TRUE
  }

  # Copy the Arrhenius results into the manual A / Ea inputs
  sync_manual <- function() {
    a <- rv$arr; if (is.null(a)) return(invisible(FALSE))
    for (p in names(a)) {
      updateNumericInput(session, paste0(p, "_A"), value = signif(a[[p]]$A, 5))
      updateNumericInput(session, paste0(p, "_Ea"), value = round(a[[p]]$Ea_kJ, 3))
    }
    invisible(TRUE)
  }
  observeEvent(input$use_fitted, {
    if (is.null(rv$arr)) { showNotification(tr("Fit the kinetic curves first."), type = "warning"); return() }
    sync_manual()
    if (!is.null(rv$fit_tab)) updateNumericInput(session, "f_win", value = round(mean(rv$fit_tab$f), 4))
    showNotification(tr("Fitted Arrhenius parameters copied."), type = "message")
  })

  observeEvent(input$run_fit, { if (isTRUE(run_fit())) updateTabsetPanel(session, "results_tabs", selected = "fit_tab") })

  # ---- Operating window ---------------------------------------------------------------------------------
  run_window <- function() {
    warns <- character(0)
    num <- function(id) .sww_num(input[[id]])
    manual_k <- function(p) {
      A <- num(paste0(p, "_A")); Ea <- num(paste0(p, "_Ea"))
      if (!is.finite(A) || A < 0 || !is.finite(Ea)) stop(sprintf(tr("Enter A and Ea for %s."), p))
      c(A = A, Ea = Ea * 1000)
    }
    res <- tryCatch({
      if (identical(input$k_source, "fit")) {
        if (is.null(rv$arr) || is.null(rv$arr$k1) || is.null(rv$arr$k2))
          stop(tr("No Arrhenius fit of k1 and k2: fit curves at two or more temperatures, or enter A and Ea manually."))
        k1 <- rv$arr$k1; k2 <- rv$arr$k2
        kd <- if (!is.null(rv$arr$kd)) rv$arr$kd else {
          kdc <- rv$fit_settings$kd %||% (if (!is.null(rv$fit_tab)) mean(rv$fit_tab$kd) else 0)
          warns <- c(warns, sprintf(tr("kd has no temperature dependence (fixed or zero): kd = %s used at all temperatures."), .sww_fmt(kdc)))
          kdc
        }
      } else {
        k1 <- manual_k("k1"); k2 <- manual_k("k2"); kd <- manual_k("kd")
      }
      fw <- num("f_win"); c0w <- num("c0_win")
      if (!is.finite(fw) || fw < 0 || fw > 1) stop(tr("The fast-site fraction f must be between 0 and 1."))
      if (!is.finite(c0w) || c0w <= 0) stop(tr("The total content c0 must be positive."))
      Tr <- c(uin("T_min", "T"), uin("T_max", "T")); trg <- c(num("t_min"), num("t_max"))
      if (any(!is.finite(c(Tr, trg))) || Tr[1] >= Tr[2] || trg[1] >= trg[2] || trg[1] < 0)
        stop(tr("Check the temperature and time ranges (min < max)."))
      if (Tr[2] >= 374) stop(tr("Temperatures must stay below the critical temperature of water (374 \u00B0C)."))
      nT <- max(5, min(301, round(num("nT")))); ntt <- max(5, min(301, round(num("nt"))))
      if (!is.finite(nT)) nT <- 61; if (!is.finite(ntt)) ntt <- 61
      md <- num("max_degraded"); md <- if (is.finite(md)) max(0, min(100, md)) / 100 else 1
      bp <- NULL
      if (!identical(input$bp_model %||% "none", "none")) {
        bpA <- num("bp_A"); bpE <- num("bp_Ea"); lim <- num("bp_limit")
        if (!is.finite(bpA) || !is.finite(bpE)) stop(tr("Enter A and Ea of the by-product formation."))
        bp <- list(k = c(A = bpA, Ea = bpE * 1000), order = if (identical(input$bp_model, "first")) 1 else 0,
                   limit = if (is.finite(lim)) lim else Inf,
                   name = if (nzchar(trimws(input$bp_name %||% ""))) trimws(input$bp_name) else "HMF")
        if (bp$order == 1) {
          s0 <- num("bp_precursor")
          if (!is.finite(s0) || s0 < 0) stop(tr("Enter the precursor amount S0."))
          bp$precursor <- s0
        }
        if (isTRUE(input$bp_loss)) {
          lA <- num("bp_loss_A"); lE <- num("bp_loss_Ea")
          if (is.finite(lA) && is.finite(lE)) bp$k_loss <- c(A = lA, Ea = lE * 1000)
        }
      }
      mode <- rv$fit_settings$mode %||% input$mode %||% "parallel"
      win <- withProgress(message = tr("Searching the operating window..."), value = 0.5,
        withCallingHandlers(
          .sww_pkg("swe_window")(k1, k2, kd, f = fw, c0 = c0w, T_range = Tr, t_range = trg, nT = nT, nt = ntt,
                                mode = mode, byproduct = bp, max_degraded = md),
          warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }))
      list(win = win, settings = list(mode = mode, f = fw, c0 = c0w, T_range = Tr, t_range = trg, nT = nT, nt = ntt,
                                      max_degraded = md, byproduct = bp[c("order", "limit", "name", "precursor")],
                                      k_source = input$k_source,
                                      k = list(k1 = .sww_kdesc(k1), k2 = .sww_kdesc(k2), kd = .sww_kdesc(kd)),
                                      bp_k = if (!is.null(bp)) .sww_kdesc(bp$k) else NULL))
    }, error = function(e) { showNotification(paste(tr("Calculation failed:"), conditionMessage(e)), type = "error", duration = 8); NULL })
    if (is.null(res)) return(FALSE)
    rv$win <- res$win; rv$win_settings <- res$settings
    if (is.null(res$win$best)) warns <- c(warns, tr("No temperature-time combination satisfies the limits: relax the by-product or degradation limit, or widen the ranges."))
    rv$win_warn <- unique(warns)
    TRUE
  }
  # A / Ea description of a rate-constant specification (for the report)
  .sww_kdesc <- function(k) {
    if (inherits(k, "swe_arrhenius")) return(c(A = k$A, Ea_kJ = k$Ea_kJ))
    if (is.numeric(k) && all(c("A", "Ea") %in% names(k))) return(c(A = k[["A"]], Ea_kJ = k[["Ea"]] / 1000))
    if (is.numeric(k) && length(k) == 1) return(c(const = k))
    NULL
  }

  observeEvent(input$run_window, { if (isTRUE(run_window())) updateTabsetPanel(session, "results_tabs", selected = "window_tab") })

  observeEvent(input$calculate, {
    fitted <- FALSE
    if (length(valid_curves())) fitted <- isTRUE(run_fit())
    can_win <- identical(input$k_source, "manual") || (!is.null(rv$arr) && !is.null(rv$arr$k1) && !is.null(rv$arr$k2))
    won <- if (can_win) isTRUE(run_window()) else FALSE
    if (!fitted && !can_win) showNotification(tr("Please load data before calculating."), type = "warning")
    if (won) updateTabsetPanel(session, "results_tabs", selected = "window_tab")
    else if (fitted) updateTabsetPanel(session, "results_tabs", selected = "fit_tab")
  })

  # ---- Reset --------------------------------------------------------------------------------------------
  observeEvent(input$reset, {
    rv$fits <- NULL; rv$fit_tab <- NULL; rv$fit_warn <- character(0); rv$arr <- NULL; rv$arr_tab <- NULL
    rv$fit_settings <- NULL; rv$win <- NULL; rv$win_warn <- character(0); rv$win_settings <- NULL; rv$ex_pub <- NULL
    tv <- .sww_parse_temps(dflt("temps", "120, 150, 180"))
    curve_data(.sww_empty(tv))
    updateTextInput(session, "temps", value = if (kin_u_is_default()) dflt("temps", "120, 150, 180")
                                              else paste(.sww_tstr(tv), collapse = ", "))
    updateTextInput(session, "bp_name", value = dflt("bp_name", "HMF"))
    updateRadioButtons(session, "input_type", selected = dflt("input_type", "manual"))
    for (k in c("mode", "kd_mode", "f_mode", "k_source", "bp_model", "water_P_mode"))
      updateRadioButtons(session, k, selected = dflt(k, switch(k, mode = "parallel", kd_mode = "fit", f_mode = "fit",
                                                               k_source = "fit", bp_model = "zero", water_P_mode = "sat")))
    nums <- list(c0 = NA, nstart = 40, kd_value = 0, f_value = 0.5, k1_A = 2e5, k1_Ea = 50, k2_A = 5e4, k2_Ea = 55,
                 kd_A = 1e9, kd_Ea = 90, f_win = 0.6, c0_win = 10, T_min = 100, T_max = 250, t_min = 0, t_max = 120,
                 nT = 61, nt = 61, max_degraded = 100, bp_A = 1e10, bp_Ea = 110, bp_precursor = 1, bp_limit = 0.01,
                 bp_loss_A = 1e8, bp_loss_Ea = 80, water_T = NA, water_P = 50)
    uq <- c(T_min = "T", T_max = "T", water_T = "T", water_P = "P")   # defaults are internal (degC / bar)
    for (k in names(nums)) {
      if (k %in% names(uq)) kin_u_update(session, ust, k, uq[[k]], dflt(k, nums[[k]]))
      else updateNumericInput(session, k, value = dflt(k, nums[[k]]))
    }
    updateCheckboxInput(session, "bp_loss", value = isTRUE(dflt("bp_loss", FALSE)))
    updateSelectInput(session, "example_set", selected = dflt("example_set", "duba1"))
    # Severity factor and solubility in water
    rv$sol <- NULL; rv$sol_fit <- NULL
    sev_profile(.sww_empty_pts(8, "t", "T_C")); sol_points(.sww_empty_pts(6, "T_C", "S"))
    sev_ex_src(NULL); sol_ex_src(NULL)
    sol_model_last <<- dflt("sol_model", "miller"); sol_state_last <<- dflt("sol_state", "solid")
    for (k in c("sev_ramp_shape", "sev_time_unit", "sol_example", "sol_class", "sol_state", "sol_S0_unit", "sol_model", "sol_P_mode"))
      updateRadioButtons(session, k, selected = dflt(k, switch(k, sev_ramp_shape = "linear", sev_time_unit = "min",
        sol_example = "chrysene", sol_class = "neutral", sol_state = "solid", sol_S0_unit = "x", sol_model = "miller",
        sol_P_mode = "sat")))
    updateCheckboxInput(session, "sev_ramps", value = isTRUE(dflt("sev_ramps", FALSE)))
    updateCheckboxInput(session, "sev_iso_show", value = !isFALSE(dflt("sev_iso_show", TRUE)))
    updateCheckboxInput(session, "sol_fit_x0", value = isTRUE(dflt("sol_fit_x0", FALSE)))
    updateTextInput(session, "sev_iso_levels", value = dflt("sev_iso_levels", ""))
    nums2 <- list(sev_T_ref = 100, sev_omega = 14.75, sev_pH = NA, sev_T_start = 25, sev_T_end = 40, sev_t_heat = 20,
                  sev_t_cool = 10, sol_S0 = 6.3e-10, sol_M = 228.29, sol_T0 = 25, sol_C = 15, sol_loading = 5,
                  sol_T_min = 25, sol_T_max = 250, sol_n = 46, sol_P = 50)
    uq2 <- c(sev_T_ref = "T", sev_omega = "dT", sev_T_start = "T", sev_T_end = "T", sol_T0 = "T", sol_T_min = "T",
             sol_T_max = "T", sol_P = "P")
    for (k in names(nums2)) {
      if (k %in% names(uq2)) kin_u_update(session, ust, k, uq2[[k]], dflt(k, nums2[[k]]))
      else updateNumericInput(session, k, value = dflt(k, nums2[[k]]))
    }
    showNotification(tr("Module reset."), type = "message")
  })

  # ---- Output tables / plots ------------------------------------------------------------------------------
  fit_table_df <- function() {
    tb <- rv$fit_tab; if (is.null(tb)) return(NULL)
    out <- data.frame(u_out(tb$T_C, "T"), tb$k1, tb$k2, tb$f, tb$kd, tb$c0, tb$plateau, tb$r2, tb$aard,
                      paste0(tb$n_at_best, "/", tb$n_starts), check.names = FALSE)
    names(out) <- c(kin_u_relabel(tr("Temperature (\u00B0C)")), "k1 (1/min)", "k2 (1/min)", "f", "kd (1/min)", "c0",
                    tr("Plateau"), "R\u00B2", "AARD (%)", tr("Starts at best"))
    out
  }
  arr_table_df <- function() {
    tb <- rv$arr_tab; if (is.null(tb)) return(NULL)
    out <- data.frame(tb$parameter, vapply(tb$A, .sww_fmt, ""), tb$Ea_kJ, tb$r2, tb$n, check.names = FALSE)
    names(out) <- c(tr("Parameter"), "A (1/min)", "Ea (kJ/mol)", "R\u00B2", "n")
    out
  }
  dt_num <- function(df, sig_cols) {
    w <- DT::datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 50, language = tablang(), scrollX = TRUE))
    if (length(sig_cols)) w <- DT::formatSignif(w, columns = sig_cols, digits = 4)
    w
  }

  output$fit_table <- DT::renderDataTable({
    df <- fit_table_df(); req(df)
    dt_num(df, 2:9)
  })
  output$arr_table <- DT::renderDataTable({
    df <- arr_table_df(); req(df)
    dt_num(df, 3:4)
  })
  # Published two-site parameters of a loaded curve example, next to the fitted ones at the same temperature
  pub_table_df <- function() {
    p <- rv$ex_pub; tb <- rv$fit_tab; if (is.null(p) || is.null(tb)) return(NULL)
    pt <- p$tab; j <- match(round(pt$T_C, 6), round(tb$T_C, 6))
    out <- data.frame(u_out(pt$T_C, "T"), pt$k1, tb$k1[j], pt$k2, tb$k2[j], pt$f, tb$f[j], check.names = FALSE)
    names(out) <- c(kin_u_relabel(tr("Temperature (°C)")), paste("k1", tr("published")), paste("k1", tr("fitted")),
                    paste("k2", tr("published")), paste("k2", tr("fitted")), paste("f", tr("published")), paste("f", tr("fitted")))
    out
  }
  output$pub_table <- DT::renderDataTable({
    df <- pub_table_df(); req(df)
    dt_num(df, 2:7)
  })
  output$pub_note_ui <- renderUI({
    p <- rv$ex_pub; req(p)
    tags$p(class = "text-muted", style = "margin-bottom: 6px;", tr(p$note), if (nzchar(p$citation)) tags$br(),
           if (nzchar(p$citation)) tags$em(p$citation))
  })

  warn_box <- function(w) {
    if (!length(w)) return(NULL)
    div(class = "alert alert-warning", style = "padding: 8px 12px; margin-bottom: 10px;",
      tags$strong(icon("triangle-exclamation"), " ", tr("Warnings")),
      tags$ul(style = "margin: 4px 0 0 0; padding-left: 18px;", lapply(w, tags$li)))
  }
  output$fit_warnings_ui <- renderUI(warn_box(rv$fit_warn))
  output$win_warnings_ui <- renderUI(warn_box(rv$win_warn))

  # Fitted curves (data points + recovered yield; degraded amount dashed)
  fit_long <- function() {
    fits <- rv$fits; if (is.null(fits)) return(NULL)
    list(pts = do.call(rbind, lapply(fits, function(f) data.frame(T = f$T, t = f$fitted$t, y = f$fitted$y))),
         crv = do.call(rbind, lapply(fits, function(f) data.frame(T = f$T, t = f$curve$t, yield = f$curve$yield,
                                                                  degraded = f$curve$degraded))))
  }
  output$fit_plot <- plotly::renderPlotly({
    fl <- fit_long(); req(fl)
    Ts <- sort(unique(fl$pts$T)); cols <- .sww_palette(length(Ts))
    p <- plotly::plot_ly()
    for (i in seq_along(Ts)) {
      lab <- .sww_tlab(Ts[i]); cc <- fl$crv[fl$crv$T == Ts[i], ]; pp <- fl$pts[fl$pts$T == Ts[i], ]
      p <- p |>
        plotly::add_trace(x = cc$t, y = cc$yield, type = "scatter", mode = "lines", name = lab, legendgroup = lab,
                          line = list(color = cols[i], width = 2)) |>
        plotly::add_trace(x = cc$t, y = cc$degraded, type = "scatter", mode = "lines", name = paste(lab, tr("degraded")),
                          legendgroup = lab, showlegend = FALSE, line = list(color = cols[i], width = 1.2, dash = "dash")) |>
        plotly::add_trace(x = pp$t, y = pp$y, type = "scatter", mode = "markers", name = lab, legendgroup = lab,
                          showlegend = FALSE, marker = list(color = cols[i], size = 8))
    }
    plotly::layout(p, title = list(text = tr("Two-site desorption with degradation"), font = list(size = 15)),
                   xaxis = list(title = tr("Time (min)")), yaxis = list(title = tr("Cumulative yield (solid) / degraded (dashed)")),
                   legend = list(orientation = "h", y = -0.18))
  })

  output$arr_plot <- plotly::renderPlotly({
    a <- rv$arr; req(a)
    cols <- c(k1 = "#1f77b4", k2 = "#2ca02c", kd = "#d62728")
    p <- plotly::plot_ly()
    for (nm in names(a)) {
      d <- a[[nm]]$data; d <- d[order(d$invT), ]
      p <- p |>
        plotly::add_trace(x = 1000 * d$invT, y = d$lnk, type = "scatter", mode = "markers", name = nm, legendgroup = nm,
                          marker = list(color = cols[[nm]], size = 9),
                          text = .sww_tlab(d$T_C), hoverinfo = "text+y") |>
        plotly::add_trace(x = 1000 * d$invT, y = log(d$k_fit), type = "scatter", mode = "lines", legendgroup = nm,
                          name = sprintf("%s: Ea = %s kJ/mol", nm, .sww_fmt(a[[nm]]$Ea_kJ)), line = list(color = cols[[nm]]))
    }
    plotly::layout(p, title = list(text = tr("Arrhenius plot"), font = list(size = 15)),
                   xaxis = list(title = "1000 / T (1/K)"), yaxis = list(title = "ln k"), legend = list(orientation = "h", y = -0.2))
  })

  output$win_plot <- plotly::renderPlotly({
    w <- rv$win; req(w)
    g <- w$grid
    g$T_C <- u_out(g$T_C, "T")   # displayed temperature unit (only the axis; the grid stays as computed)
    Y <- .sww_grid_mat(g, "yield")
    infe <- .sww_grid_mat(transform(g, inf = ifelse(feasible, NA_real_, 1)), "inf")
    p <- plotly::plot_ly() |>
      plotly::add_trace(x = Y$t, y = Y$T, z = Y$z, type = "contour", colorscale = "Viridis", name = tr("Yield"),
                        contours = list(showlabels = TRUE, labelfont = list(color = "white", size = 10)),
                        colorbar = list(title = tr("Yield")),
                        hovertemplate = paste0(tr("Time (min)"), ": %{x}<br>", kin_u_relabel(tr("Temperature (\u00B0C)")), ": %{y}<br>",
                                               tr("Yield"), ": %{z:.4g}<extra></extra>"))
    if (any(!g$feasible))
      p <- plotly::add_trace(p, x = infe$t, y = infe$T, z = infe$z, type = "heatmap", showscale = FALSE, opacity = 0.55,
                             colorscale = list(c(0, "rgb(40,40,40)"), c(1, "rgb(40,40,40)")), zmin = 0, zmax = 1, hoverinfo = "skip",
                             name = tr("Infeasible"))
    bp <- rv$win_settings$byproduct
    if (!is.null(bp) && is.finite(bp$limit %||% Inf) && any(is.finite(g$byproduct)) &&
        any(g$byproduct > bp$limit, na.rm = TRUE) && any(g$byproduct < bp$limit, na.rm = TRUE)) {
      B <- .sww_grid_mat(g, "byproduct")
      p <- plotly::add_trace(p, x = B$t, y = B$T, z = B$z, type = "contour", showscale = FALSE, hoverinfo = "skip",
                             contours = list(coloring = "none", start = bp$limit, end = bp$limit, size = 1,
                                             showlabels = FALSE),
                             line = list(color = "red", width = 3), name = paste(bp$name, tr("limit")))
    }
    md <- rv$win_settings$max_degraded %||% 1
    if (md < 1 && any(g$degraded_frac > md) && any(g$degraded_frac < md)) {
      D <- .sww_grid_mat(g, "degraded_frac")
      p <- plotly::add_trace(p, x = D$t, y = D$T, z = D$z, type = "contour", showscale = FALSE, hoverinfo = "skip",
                             contours = list(coloring = "none", start = md, end = md, size = 1, showlabels = FALSE),
                             line = list(color = "orange", width = 3, dash = "dash"), name = tr("Degradation limit"))
    }
    # Iso-severity lines (log R0), each labelled at its midpoint
    ann <- list()
    iso <- iso_df()
    if (!is.null(iso)) for (L in unique(iso$logR0)) {
      d <- iso[iso$logR0 == L, , drop = FALSE]
      lab <- paste0("log R0 = ", .sww_fmt(L, 3))
      p <- plotly::add_trace(p, x = d$t, y = u_out(d$T_C, "T"), type = "scatter", mode = "lines", connectgaps = FALSE,
                             line = list(color = "#80deea", width = 2, dash = "dot"), name = lab,
                             hovertemplate = paste0(lab, "<br>", tr("Time (min)"), ": %{x:.3g}<extra></extra>"))
      j <- which(is.finite(d$t)); j <- j[ceiling(length(j) / 2)]
      ann <- c(ann, list(list(x = d$t[j], y = u_out(d$T_C[j], "T"), text = lab, showarrow = FALSE, xanchor = "center",
                              font = list(color = "#006064", size = 10), bgcolor = "rgba(255,255,255,0.75)")))
    }
    if (!is.null(w$best))
      p <- plotly::add_trace(p, x = w$best$t, y = u_out(w$best$T_C, "T"), type = "scatter", mode = "markers", name = tr("Optimum"),
                             marker = list(color = "white", size = 14, symbol = "circle", line = list(color = "black", width = 2)),
                             hovertemplate = paste0(tr("Optimum"), ": %{y} ", u_lab("T"), ", %{x} min<extra></extra>"))
    plotly::layout(p, title = list(text = sprintf(tr("SWE operating window (%s degradation)"), tr(rv$win_settings$mode %||% "parallel")),
                                   font = list(size = 15)),
                   xaxis = list(title = tr("Time (min)")), yaxis = list(title = kin_u_relabel(tr("Temperature (\u00B0C)"))),
                   showlegend = FALSE, annotations = ann)
  })

  win_kpis <- function(sev = TRUE) {
    w <- rv$win; if (is.null(w) || is.null(w$best)) return(list())
    b <- w$best
    k <- list(
      list(label = kin_u_relabel(tr("Temperature (\u00B0C)")), value = .sww_fmt(u_out(b$T_C, "T"), 4), color = "#c62828"),
      list(label = tr("Time (min)"), value = .sww_fmt(b$t, 4), color = "#1565c0"),
      list(label = tr("Yield"), value = paste0(.sww_fmt(b$yield, 4), " (", .sww_fmt(100 * b$yield_frac, 3), "%)"), color = "#2e7d32"),
      list(label = tr("Degraded (% of c0)"), value = .sww_fmt(100 * b$degraded_frac, 3), color = "#f9a825"))
    if (is.finite(b$byproduct)) k <- c(k, list(list(label = rv$win_settings$byproduct$name %||% tr("By-product"),
                                                   value = .sww_fmt(b$byproduct, 4), color = "#6a1b9a")))
    # Severity of the optimum (hold + the heat-up / cool-down ramps when enabled); the PDF shows it in its own section
    so <- if (isTRUE(sev)) sev_opt() else NULL
    if (!is.null(so)) {
      k <- c(k, list(list(label = "log R0", value = .sww_fmt(so$logR0, 3), color = "#00838f")))
      if ("CS" %in% names(so) && is.finite(so$CS))
        k <- c(k, list(list(label = tr("Combined severity CS"), value = .sww_fmt(so$CS, 3), color = "#455a64")))
    }
    k
  }
  kpi_row <- function(ks) div(style = "display: flex; gap: 10px; flex-wrap: wrap; margin-bottom: 12px;",
    lapply(ks, function(k) div(
      style = paste0("flex: 1 1 120px; background:", k$color, "; color: white; border-radius: 4px; padding: 8px 10px;"),
      div(style = "font-size: 12px; opacity: 0.9;", k$label),
      div(style = "font-size: 18px; font-weight: bold;", k$value))))
  output$win_kpis_ui <- renderUI({
    w <- rv$win; req(w)
    if (is.null(w$best)) return(div(class = "alert alert-danger", tr("No temperature-time combination satisfies the limits: relax the by-product or degradation limit, or widen the ranges.")))
    kpi_row(win_kpis())
  })

  # ---- Water properties ------------------------------------------------------------------------------------
  water_T <- reactive({
    tw <- .sww_num(uin("water_T", "T"))
    if (is.finite(tw)) return(tw)
    if (!is.null(rv$win$best)) return(rv$win$best$T_C)
    Tr <- c(.sww_num(uin("T_min", "T")), .sww_num(uin("T_max", "T")))
    if (all(is.finite(Tr))) mean(Tr) else 150
  })
  water_res <- reactive({
    Tw <- water_T()
    P <- if (identical(input$water_P_mode, "custom")) .sww_num(uin("water_P", "P")) else "sat"
    if (!identical(P, "sat") && !is.finite(P)) P <- "sat"
    tryCatch(.sww_pkg("water_props")(Tw, P_bar = P), error = function(e) NULL)
  })
  water_df <- function() {
    w <- water_res(); if (is.null(w)) return(NULL)
    data.frame(
      a = c(kin_u_relabel(tr("Temperature (\u00B0C)")), kin_u_relabel(tr("Pressure (bar)")), tr("Density (kg/m\u00B3)"), tr("Dielectric constant (\u03B5r)"),
            "pKw", "\u03B4D (MPa\u00BD)", "\u03B4P (MPa\u00BD)", "\u03B4H (MPa\u00BD)", "\u03B4T (MPa\u00BD)",
            tr("Equivalent organic solvent"), tr("Status")),
      b = c(.sww_fmt(u_out(w$T_C, "T")), .sww_fmt(u_out(w$P_bar, "P")), .sww_fmt(w$rho_kgm3), .sww_fmt(w$eps_r), .sww_fmt(w$pKw),
            .sww_fmt(w$dD), .sww_fmt(w$dP), .sww_fmt(w$dH), .sww_fmt(w$dT),
            if (isTRUE(w$valid)) paste0(w$equiv_solvent," (\u03B5 = ", .sww_fmt(w$equiv_solvent_eps, 3), ")") else "\u2014",
            if (isTRUE(w$valid)) tr("OK") else w$flag),
      stringsAsFactors = FALSE) |> stats::setNames(c(tr("Property"), tr("Value")))
  }
  output$water_table <- DT::renderDataTable({
    df <- water_df(); req(df)
    DT::datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 50, ordering = FALSE, language = tablang(), scrollX = TRUE))
  })
  output$water_note_ui <- renderUI({
    w <- water_res()
    src <- if (.sww_ok(uin("water_T", "T"))) tr("entered temperature") else if (!is.null(rv$win$best)) tr("optimum temperature of the window") else tr("middle of the temperature range")
    tagList(
      tags$p(class = "text-muted", sprintf(sub("%s \u00B0C", paste("%s", u_lab("T")), tr("Liquid water at %s \u00B0C (%s)."), fixed = TRUE),
                                           .sww_fmt(u_out(water_T(), "T")), src)),
      if (!is.null(w) && !isTRUE(w$valid)) div(class = "alert alert-warning", w$flag))
  })

  # ---- Severity factor ----------------------------------------------------------------------------------------
  # Package call returning the result or the error condition (never stops the session)
  sev_call <- function(fun, ...) tryCatch(suppressWarnings(.sww_pkg(fun)(...)), error = function(e) e)
  ramp_lab <- function(r) if (identical(r, "first_order")) tr("First-order lag") else tr("Linear")
  # Severity settings in internal units (degC); ramps are zero unless enabled
  sev_par <- reactive({
    ramps <- isTRUE(input$sev_ramps)
    pH <- .sww_num(input$sev_pH)
    list(T_ref = .sww_or(uin("sev_T_ref", "T"), 100), omega = .sww_or(uin("sev_omega", "dT"), 14.75),
         pH = if (is.finite(pH)) pH else NULL, ramps = ramps,
         ramp = if (identical(input$sev_ramp_shape, "first_order")) "first_order" else "linear",
         t_heat = if (ramps) max(0, .sww_or(input$sev_t_heat, 0)) else 0,
         t_cool = if (ramps) max(0, .sww_or(input$sev_t_cool, 0)) else 0,
         T_start = .sww_or(uin("sev_T_start", "T"), 25), T_end = .sww_or(uin("sev_T_end", "T"), 40))
  })
  # Severity of the window optimum (hold + ramps)
  sev_opt <- reactive({
    b <- rv$win$best; if (is.null(b)) return(NULL)
    p <- sev_par()
    r <- sev_call("swe_severity", b$T_C, b$t, pH = p$pH, T_ref = p$T_ref, omega = p$omega, t_heat = p$t_heat,
                  t_cool = p$t_cool, T_start = p$T_start, T_end = p$T_end, ramp = p$ramp)
    if (inherits(r, "error")) NULL else r
  })
  sev_profile_valid <- reactive({
    pr <- sev_profile(); ok <- is.finite(pr$t) & is.finite(pr$T_C)
    if (sum(ok) < 2) NULL else pr[ok, , drop = FALSE]
  })
  # Severity shown in the Severity tab: the logged profile when one is entered, otherwise the window optimum + ramps
  sev_res <- reactive({
    p <- sev_par()
    prof <- sev_profile_valid()
    if (!is.null(prof)) {
      r <- sev_call("swe_severity_profile", prof$t, prof$T_C, pH = p$pH, T_ref = p$T_ref, omega = p$omega,
                    time_unit = input$sev_time_unit %||% "min")
      if (inherits(r, "error")) return(list(ok = FALSE, msg = conditionMessage(r)))
      return(list(ok = TRUE, source = "profile", logR0 = r$logR0, R0 = r$R0, CS = r$CS, t_equiv = r$t_equiv, T_hold = r$T_hold,
                  hold = NA_real_, duration = r$duration, shares = NULL, n = nrow(prof),
                  profile = data.frame(r$profile, phase = NA_character_), par = p))
    }
    b <- rv$win$best
    if (is.null(b)) return(NULL)
    s <- sev_call("swe_severity", b$T_C, b$t, pH = p$pH, T_ref = p$T_ref, omega = p$omega, t_heat = p$t_heat,
                  t_cool = p$t_cool, T_start = p$T_start, T_end = p$T_end, ramp = p$ramp)
    if (inherits(s, "error")) return(list(ok = FALSE, msg = conditionMessage(s)))
    pf <- sev_call("swe_temperature_profile", b$T_C, b$t, T_start = p$T_start, T_end = p$T_end, t_heat = p$t_heat,
                   t_cool = p$t_cool, ramp = p$ramp, n = 60)
    sp <- if (inherits(pf, "error")) pf else sev_call("swe_severity_profile", pf$t, pf$T_C, T_ref = p$T_ref, omega = p$omega)
    list(ok = TRUE, source = "window", logR0 = s$logR0, R0 = s$R0, CS = if ("CS" %in% names(s)) s$CS else NA_real_,
         t_equiv = s$t_equiv, T_hold = b$T_C, hold = b$t, duration = b$t + p$t_heat + p$t_cool,
         shares = c(heat = s$R0_heat, hold = s$R0_hold, cool = s$R0_cool) / s$R0, n = NA_integer_,
         profile = if (inherits(sp, "error")) NULL else data.frame(sp$profile, phase = pf$phase), par = p)
  })

  # Iso-severity lines over the window grid (NULL when hidden / no window)
  iso_df <- reactive({
    w <- rv$win; if (is.null(w) || isFALSE(input$sev_iso_show)) return(NULL)
    p <- sev_par()
    Tr <- range(w$grid$T_C); tg <- sort(unique(w$grid$t))
    lv <- .sww_parse_temps(input$sev_iso_levels %||% "")
    if (!length(lv)) {
      tlo <- if (any(tg > 0)) min(tg[tg > 0]) else 1
      cr <- sev_call("swe_severity", Tr, c(tlo, max(tg)), T_ref = p$T_ref, omega = p$omega, t_heat = p$t_heat,
                     t_cool = p$t_cool, T_start = p$T_start, T_end = p$T_end, ramp = p$ramp)
      if (inherits(cr, "error")) return(NULL)
      lv <- .sww_auto_levels(min(cr$logR0), max(cr$logR0))
    }
    if (!length(lv)) return(NULL)
    iso <- sev_call("swe_isoseverity", lv, seq(Tr[1], Tr[2], length.out = 81), T_ref = p$T_ref, omega = p$omega,
                    t_heat = p$t_heat, t_cool = p$t_cool, T_start = p$T_start, T_end = p$T_end, ramp = p$ramp)
    if (inherits(iso, "error")) return(NULL)
    iso$t[!is.finite(iso$t) | iso$t < min(tg) | iso$t > max(tg)] <- NA_real_
    keep <- vapply(split(iso$t, iso$logR0), function(v) sum(is.finite(v)) >= 2, logical(1))
    iso <- iso[iso$logR0 %in% as.numeric(names(keep)[keep]), , drop = FALSE]
    if (!nrow(iso)) NULL else iso
  })

  # Logged profile table (time in the selected unit; temperature shown in the display unit)
  time_hdr <- function() switch(input$sev_time_unit %||% "min", s = tr("Time (s)"), h = tr("Time (h)"), tr("Time (min)"))
  output$sev_profile_table <- rhandsontable::renderRHandsontable({
    pr <- sev_profile()
    df <- data.frame(t = pr$t, T = u_out(pr$T_C, "T"))
    rhandsontable::rhandsontable(df, colHeaders = c(time_hdr(), kin_u_relabel(tr("Temperature (°C)"))), rowHeaders = NULL,
                                 stretchH = "all", height = 220) |>
      rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE)
  })
  observeEvent(input$sev_profile_table, {
    new <- tryCatch(rhandsontable::hot_to_r(input$sev_profile_table), error = function(e) NULL)
    if (is.null(new) || ncol(new) < 2) return()
    nt <- suppressWarnings(as.numeric(new[[1]])); nT <- u_in(suppressWarnings(as.numeric(new[[2]])), "T")
    cur <- sev_profile()
    if (.sww_same(nt, cur$t) && .sww_same(nT, cur$T_C)) return()
    sev_profile(data.frame(t = nt, T_C = nT))
    sev_ex_src(NULL)   # edited: no longer the example as published
  })
  # Example log: Alonso-Riano et al. (2023), laboratory scale (time in min, temperature internal degC); no pH reported
  observeEvent(input$sev_load_example, {
    sev_profile(.sww_sev_example)
    updateRadioButtons(session, "sev_time_unit", selected = "min")
    updateNumericInput(session, "sev_pH", value = NA)
    sev_ex_src(.sww_sev_example_src)
    showNotification(tr(.sww_sev_example_src), type = "message", duration = 12)
  })
  observeEvent(input$sev_upload, {
    req(input$sev_upload)
    df <- tryCatch(.sww_read_file(input$sev_upload$datapath, input$sev_upload$name),
                   error = function(e) { showNotification(paste(tr("Error loading file:"), conditionMessage(e)), type = "error"); NULL })
    if (is.null(df)) return()
    num <- function(v) { if (is.character(v) || is.factor(v)) v <- gsub(",", ".", as.character(v), fixed = TRUE); suppressWarnings(as.numeric(v)) }
    pr <- if (ncol(df) >= 2) data.frame(t = num(df[[1]]), T_C = u_in(num(df[[2]]), "T")) else NULL
    if (is.null(pr) || sum(is.finite(pr$t) & is.finite(pr$T_C)) < 2) {
      showNotification(tr("The profile needs at least two rows of time and temperature."), type = "error"); return()
    }
    pr <- pr[is.finite(pr$t) | is.finite(pr$T_C), , drop = FALSE]; rownames(pr) <- NULL
    sev_profile(pr); sev_ex_src(NULL)
    showNotification(sprintf(tr("Loaded a temperature profile with %d points."), nrow(pr)), type = "message")
  })
  observeEvent(input$sev_clear, {
    sev_profile(.sww_empty_pts(8, "t", "T_C")); sev_ex_src(NULL)
    showNotification(tr("Data cleared."), type = "message")
  })
  observeEvent(input$run_severity, {
    s <- sev_res()
    if (is.null(s)) { showNotification(tr("Enter a logged temperature profile or find the operating window first."), type = "warning", duration = 6); return() }
    if (!isTRUE(s$ok)) { showNotification(paste(tr("Calculation failed:"), s$msg), type = "error", duration = 8); return() }
    updateTabsetPanel(session, "results_tabs", selected = "sev_tab")
  })

  sev_kpis <- function() {
    s <- sev_res(); if (!isTRUE(s$ok)) return(list())
    k <- list(list(label = "log R0", value = .sww_fmt(s$logR0, 4), color = "#00838f"),
              list(label = tr("R0 (min)"), value = .sww_fmt(s$R0, 4), color = "#1565c0"))
    if (is.finite(s$CS)) k <- c(k, list(list(label = tr("Combined severity CS"), value = .sww_fmt(s$CS, 4), color = "#455a64")))
    c(k, list(list(label = tr("Equivalent time (min)"), value = .sww_fmt(s$t_equiv, 4),
                   color = "#6a1b9a")))
  }
  sev_note <- function() {
    s <- sev_res(); if (!isTRUE(s$ok)) return(NULL)
    if (s$source == "profile") return(trimws(paste(sprintf(tr("Logged temperature profile: %d points over %s min."), s$n,
                                                           .sww_fmt(s$duration)),
                                                   if (!is.null(sev_ex_src())) tr(sev_ex_src()) else "")))
    p <- s$par
    paste(sprintf(tr("Window optimum: %s held for %s min."), .sww_tlab(s$T_hold), .sww_fmt(s$hold)),
          if (p$t_heat > 0 || p$t_cool > 0)
            sprintf(tr("Including a %s-min heat-up from %s and a %s-min cool-down to %s (%s)."), .sww_fmt(p$t_heat),
                    .sww_tlab(p$T_start), .sww_fmt(p$t_cool), .sww_tlab(p$T_end), ramp_lab(p$ramp))
          else tr("Isothermal hold (no heat-up or cool-down ramps)."))
  }
  output$sev_kpis_ui <- renderUI({ s <- sev_res(); req(isTRUE(s$ok)); kpi_row(sev_kpis()) })
  output$sev_note_ui <- renderUI({ txt <- sev_note(); req(txt); tags$p(class = "text-muted", txt) })
  sev_table_df <- function() {
    s <- sev_res(); if (!isTRUE(s$ok)) return(NULL)
    p <- s$par
    rows <- list(
      c(tr("Source"), if (s$source == "profile") tr("Logged temperature profile") else tr("Window optimum")),
      c(kin_u_relabel(tr("Reference temperature (°C)")), .sww_fmt(u_out(p$T_ref, "T"))),
      c(kin_u_relabel(tr("ω (°C)")), .sww_fmt(u_out(p$omega, "dT"))),
      c(kin_u_relabel(tr("Hold (set-point) temperature (°C)")), .sww_fmt(u_out(s$T_hold, "T"))),
      if (is.finite(s$hold)) c(tr("Hold time (min)"), .sww_fmt(s$hold)),
      c(tr("Total time (min)"), .sww_fmt(s$duration)),
      c(tr("R0 (min)"), .sww_fmt(s$R0)),
      c("log R0", .sww_fmt(s$logR0)),
      if (is.finite(s$CS)) c(tr("Liquor pH (optional)"), .sww_fmt(p$pH)),
      if (is.finite(s$CS)) c(tr("Combined severity CS"), .sww_fmt(s$CS)),
      c(tr("Equivalent isothermal time (min)"), .sww_fmt(s$t_equiv)))
    if (!is.null(s$shares) && (p$t_heat > 0 || p$t_cool > 0))
      rows <- c(rows, list(c(tr("Ramp shape"), ramp_lab(p$ramp)),
                           c(tr("Heat-up share of R0 (%)"), .sww_fmt(100 * s$shares[["heat"]], 3)),
                           c(tr("Cool-down share of R0 (%)"), .sww_fmt(100 * s$shares[["cool"]], 3))))
    rows <- Filter(Negate(is.null), rows)
    out <- data.frame(a = vapply(rows, `[`, "", 1), b = vapply(rows, `[`, "", 2), stringsAsFactors = FALSE)
    names(out) <- c(tr("Property"), tr("Value")); out
  }
  output$sev_table <- DT::renderDataTable({
    df <- sev_table_df(); req(df)
    DT::datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 50, ordering = FALSE, language = tablang(), scrollX = TRUE))
  })
  output$sev_error_ui <- renderUI({
    s <- sev_res(); if (is.null(s) || isTRUE(s$ok)) return(NULL)
    div(class = "alert alert-danger", paste(tr("Calculation failed:"), s$msg))
  })
  phase_lab <- function(ph) vapply(ph, function(x) if (is.na(x)) "" else switch(x, "heat-up" = tr("Heat-up"), hold = tr("Hold"),
                                                                              "cool-down" = tr("Cool-down"), ""), "", USE.NAMES = FALSE)
  output$sev_plot <- plotly::renderPlotly({
    s <- sev_res(); req(isTRUE(s$ok), !is.null(s$profile))
    pr <- s$profile; lr <- ifelse(pr$R0_cum > 0, log10(pr$R0_cum), NA_real_)
    Tlab <- kin_u_relabel(tr("Temperature (°C)"))
    p <- plotly::plot_ly() |>
      plotly::add_trace(x = pr$t, y = u_out(pr$T_C, "T"), type = "scatter", mode = "lines", name = Tlab,
                        line = list(color = "#c62828", width = 2.5),
                        hovertemplate = paste0(tr("Time (min)"), ": %{x:.4g}<br>", Tlab, ": %{y:.4g}<extra></extra>")) |>
      plotly::add_trace(x = pr$t, y = lr, type = "scatter", mode = "lines", name = tr("Cumulative log R0"), yaxis = "y2",
                        line = list(color = "#00838f", width = 2, dash = "dash"),
                        hovertemplate = paste0(tr("Time (min)"), ": %{x:.4g}<br>log R0: %{y:.3f}<extra></extra>"))
    plotly::layout(p, title = list(text = tr("Temperature profile and cumulative severity"), font = list(size = 15)),
                   xaxis = list(title = tr("Time (min)")), yaxis = list(title = Tlab),
                   yaxis2 = list(title = tr("Cumulative log R0"), overlaying = "y", side = "right", showgrid = FALSE),
                   shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = u_out(s$par$T_ref, "T"),
                                      y1 = u_out(s$par$T_ref, "T"), line = list(color = "grey", dash = "dot", width = 1))),
                   legend = list(orientation = "h", y = -0.2), margin = list(r = 70))
  })
  sev_profile_df <- function() {
    s <- sev_res(); if (!isTRUE(s$ok) || is.null(s$profile)) return(NULL)
    pr <- s$profile
    out <- data.frame(pr$t, u_out(pr$T_C, "T"), pr$R0_cum, ifelse(pr$R0_cum > 0, log10(pr$R0_cum), NA_real_), phase_lab(pr$phase))
    names(out) <- c(tr("Time (min)"), kin_u_relabel(tr("Temperature (°C)")), tr("R0 (min)"), "log R0", tr("Phase")); out
  }
  sev_ggplot <- function() {
    s <- sev_res(); if (!isTRUE(s$ok) || is.null(s$profile)) return(NULL)
    pr <- s$profile
    lT <- kin_u_relabel(tr("Temperature (°C)")); lR <- tr("Cumulative log R0")
    d <- rbind(data.frame(t = pr$t, v = u_out(pr$T_C, "T"), what = lT),
               data.frame(t = pr$t, v = ifelse(pr$R0_cum > 0, log10(pr$R0_cum), NA_real_), what = lR))
    d$what <- factor(d$what, levels = c(lT, lR))
    ggplot2::ggplot(d[is.finite(d$v), ], ggplot2::aes(x = .data[["t"]], y = .data[["v"]], colour = .data[["what"]])) +
      ggplot2::geom_line(linewidth = 0.9) +
      ggplot2::facet_wrap(~ what, ncol = 1, scales = "free_y") +
      ggplot2::scale_colour_manual(values = stats::setNames(c("#c62828", "#00838f"), c(lT, lR)), guide = "none") +
      ggplot2::labs(x = tr("Time (min)"), y = NULL, title = tr("Temperature profile and cumulative severity"),
                    subtitle = sprintf("log R0 = %s%s", .sww_fmt(s$logR0, 4),
                                       if (is.finite(s$CS)) paste0(";  CS = ", .sww_fmt(s$CS, 4)) else "")) +
      ggplot2::theme_bw() + ggplot2::theme(strip.background = ggplot2::element_rect(fill = "grey92"))
  }

  # ---- Solubility in subcritical water ---------------------------------------------------------------------
  # The constant C follows the correlation and the solute state (published value for crystalline solids, 0 for liquids)
  sol_model_last <- dflt("sol_model", "miller")
  sol_state_last <- dflt("sol_state", "solid")
  observeEvent(input$sol_model, {
    m <- input$sol_model
    if (!identical(m, sol_model_last) && m %in% names(.sww_C_default))
      updateNumericInput(session, "sol_C", value = .sww_C_for(m, input$sol_state %||% "solid"))
    sol_model_last <<- m
  })
  observeEvent(input$sol_state, {
    s <- input$sol_state
    if (!identical(s, sol_state_last) && s %in% c("solid", "liquid"))
      updateNumericInput(session, "sol_C", value = .sww_C_for(input$sol_model %||% "miller", s))
    sol_state_last <<- s
  })
  # Examples: ambient value, measured points (same unit), correlation and a temperature range bracketing the data
  observeEvent(input$sol_load_example, {
    ex <- .sww_sol_examples[[input$sol_example %||% "chrysene"]]
    if (is.null(ex)) { showNotification(tr("Example data file not found."), type = "error"); return() }
    updateRadioButtons(session, "sol_model", selected = ex$model)
    updateRadioButtons(session, "sol_class", selected = ex$class)
    updateRadioButtons(session, "sol_state", selected = "solid")
    updateRadioButtons(session, "sol_S0_unit", selected = ex$unit)
    updateNumericInput(session, "sol_S0", value = ex$S0)
    updateNumericInput(session, "sol_M", value = ex$M)
    updateNumericInput(session, "sol_C", value = .sww_C_default[[ex$model]])
    sol_model_last <<- ex$model; sol_state_last <<- "solid"
    kin_u_update(session, ust, "sol_T0", "T", ex$T0)
    kin_u_update(session, ust, "sol_T_min", "T", ex$T_range[1])
    kin_u_update(session, ust, "sol_T_max", "T", ex$T_range[2])
    sol_points(if (is.null(ex$pts)) .sww_empty_pts(6, "T_C", "S") else ex$pts)
    rv$sol <- NULL; rv$sol_fit <- NULL
    sol_ex_src(ex$src)
    showNotification(tr(ex$src), type = "message", duration = 12)
  })
  output$sol_ex_src_ui <- renderUI({
    s <- sol_ex_src(); req(s)
    tags$small(class = "text-muted", style = "display:block; margin: 4px 0 8px 0;", icon("book"), " ", tr(s))
  })
  sol_unit_hdr <- function(u) switch(u %||% "x", gL = tr("Solubility (g/L)"), mgL = tr("Solubility (mg/L)"),
                                     gkg = tr("Solubility (g/kg water)"), tr("Solubility (mole fraction)"))
  output$sol_points_table <- rhandsontable::renderRHandsontable({
    pts <- sol_points()
    df <- data.frame(T = u_out(pts$T_C, "T"), S = pts$S)
    rhandsontable::rhandsontable(df, colHeaders = c(kin_u_relabel(tr("Temperature (°C)")), sol_unit_hdr(input$sol_S0_unit)),
                                 rowHeaders = NULL, stretchH = "all", height = 180) |>
      rhandsontable::hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE)
  })
  observeEvent(input$sol_points_table, {
    new <- tryCatch(rhandsontable::hot_to_r(input$sol_points_table), error = function(e) NULL)
    if (is.null(new) || ncol(new) < 2) return()
    nT <- u_in(suppressWarnings(as.numeric(new[[1]])), "T"); nS <- suppressWarnings(as.numeric(new[[2]]))
    cur <- sol_points()
    if (.sww_same(nT, cur$T_C) && .sww_same(nS, cur$S)) return()
    sol_points(data.frame(T_C = nT, S = nS))
    sol_ex_src(NULL)   # edited: no longer the published data set
  })
  observeEvent(input$sol_clear, {
    sol_points(.sww_empty_pts(6, "T_C", "S")); rv$sol_fit <- NULL; sol_ex_src(NULL)
    showNotification(tr("Data cleared."), type = "message")
  })

  # Inputs of the solubility tool (internal units). need_amb = FALSE when the ambient solubility is being fitted.
  sol_args <- function(x0 = NULL, need_amb = TRUE) {
    model <- if (identical(input$sol_model, "srinivas")) "srinivas" else "miller"
    cls <- input$sol_class %||% "neutral"
    if (!cls %in% c("neutral", "phenolic", "acid", "base", "glycoside", "sugar")) cls <- "neutral"
    state <- if (identical(input$sol_state, "liquid")) "liquid" else "solid"
    unit <- input$sol_S0_unit %||% "x"
    if (!unit %in% c("x", "gL", "mgL", "gkg")) unit <- "x"
    M <- .sww_num(input$sol_M); M <- if (is.finite(M) && M > 0) M else NULL
    Cv <- .sww_num(input$sol_C); if (!is.finite(Cv)) Cv <- .sww_C_for(model, state)
    ld <- .sww_num(input$sol_loading); ld <- if (is.finite(ld) && ld >= 0) ld else NULL
    P <- if (identical(input$sol_P_mode, "custom")) .sww_num(uin("sol_P", "P")) else "sat"
    if (!identical(P, "sat") && !is.finite(P)) P <- "sat"
    if (unit != "x" && is.null(M)) stop(tr("Solubilities in g/L, mg/L or g/kg water need the molar mass."))
    amb <- NULL
    if (!is.null(x0)) amb <- list(x0 = x0) else if (need_amb) {
      S0 <- .sww_num(input$sol_S0)
      if (!is.finite(S0) || S0 <= 0) stop(tr("Enter a positive ambient solubility."))
      if (unit == "x" && S0 >= 1) stop(tr("A mole fraction must be below 1."))
      amb <- switch(unit, x = list(x0 = S0), gkg = list(S0_gkg = S0), list(S0_gL = if (unit == "mgL") S0 / 1000 else S0))
    }
    list(model = model, cls = cls, state = state, unit = unit, M = M, T0 = .sww_or(uin("sol_T0", "T"), 25), C = Cv,
         loading = ld, P = P, amb = amb)
  }
  sol_eval <- function(a, T_C) do.call(.sww_pkg("swe_water_solubility"),
    c(list(T_C = T_C, M = a$M, T0_C = a$T0, model = a$model, C = a$C, loading = a$loading, P_bar = a$P,
           solute_class = a$cls, warn = FALSE, solute_state = a$state %||% "solid"), a$amb))
  run_solubility <- function(C = NULL, x0 = NULL) {
    res <- tryCatch({
      a <- sol_args(x0 = x0)
      if (!is.null(C)) a$C <- C
      Tr <- c(.sww_or(uin("sol_T_min", "T"), NA_real_), .sww_or(uin("sol_T_max", "T"), NA_real_))
      if (any(!is.finite(Tr)) || Tr[1] >= Tr[2]) stop(tr("Check the temperature range (min < max)."))
      if (Tr[2] >= 374) stop(tr("Temperatures must stay below the critical temperature of water (374 °C)."))
      n <- max(3, min(501, round(.sww_or(input$sol_n, 46))))
      list(tab = sol_eval(a, seq(Tr[1], Tr[2], length.out = n)), args = a, T_range = Tr)
    }, error = function(e) { showNotification(paste(tr("Calculation failed:"), conditionMessage(e)), type = "error", duration = 8); NULL })
    if (is.null(res)) return(FALSE)
    rv$sol <- res
    TRUE
  }
  observeEvent(input$run_solubility, { if (isTRUE(run_solubility())) updateTabsetPanel(session, "results_tabs", selected = "sol_tab") })
  observeEvent(input$sol_fit, {
    pts <- sol_points(); ok <- is.finite(pts$T_C) & is.finite(pts$S) & pts$S > 0
    if (!any(ok)) { showNotification(tr("Enter measured solubilities (temperature and solubility) first."), type = "warning"); return() }
    fx0 <- isTRUE(input$sol_fit_x0)
    fit <- tryCatch({
      a <- sol_args(need_amb = !fx0)
      args <- list(T_C = pts$T_C[ok], M = a$M, T0_C = a$T0, model = a$model, fit_x0 = fx0, P_bar = a$P)
      if (a$unit == "x") args$x <- pts$S[ok] else if (a$unit == "gkg") args$S_gkg <- pts$S[ok] else
        args$S_gL <- pts$S[ok] / (if (a$unit == "mgL") 1000 else 1)
      if (!fx0) args <- c(args, a$amb)
      withCallingHandlers(do.call(.sww_pkg("swe_fit_water_solubility"), args),
        warning = function(w) { showNotification(conditionMessage(w), type = "warning", duration = 6); invokeRestart("muffleWarning") })
    }, error = function(e) { showNotification(paste(tr("Calculation failed:"), conditionMessage(e)), type = "error", duration = 8); NULL })
    if (is.null(fit)) return()
    rv$sol_fit <- fit
    updateNumericInput(session, "sol_C", value = signif(fit$C, 6))
    if (isTRUE(fit$fit_x0)) {
      u <- input$sol_S0_unit %||% "x"
      S0 <- if (u == "x") fit$x0 else {
        M <- .sww_num(input$sol_M)
        rho0 <- if (u == "gkg") 1000 else tryCatch(.sww_pkg("water_props")(fit$T0_C)$rho_kgm3, error = function(e) NA_real_)
        1000 * (M / .sww_Mw) * fit$x0 / (1 - fit$x0) * rho0 / 1000 * (if (u == "mgL") 1000 else 1)
      }
      if (is.finite(S0)) updateNumericInput(session, "sol_S0", value = signif(S0, 6))
    }
    showNotification(sprintf(tr("Fitted C = %s (%d points)."), .sww_fmt(fit$C, 5), fit$n), type = "message")
    if (isTRUE(run_solubility(C = fit$C, x0 = if (isTRUE(fit$fit_x0)) fit$x0 else NULL)))
      updateTabsetPanel(session, "results_tabs", selected = "sol_tab")
  })

  # Solubility at the optimum temperature of the window (same settings as the table)
  sol_opt <- reactive({
    s <- rv$sol; b <- rv$win$best
    if (is.null(s) || is.null(b) || !is.finite(b$T_C) || b$T_C >= 374) return(NULL)
    tryCatch(sol_eval(s$args, b$T_C), error = function(e) NULL)
  })
  # Measured points as mole fractions (and g/kg water) for the plot / export
  sol_obs <- function() {
    s <- rv$sol; pts <- sol_points(); if (is.null(s)) return(NULL)
    ok <- is.finite(pts$T_C) & is.finite(pts$S) & pts$S > 0
    if (!any(ok)) return(NULL)
    a <- s$args; Tm <- pts$T_C[ok]; S <- pts$S[ok]
    x <- if (a$unit == "x") S else if (a$unit == "gkg") (S / a$M) / (S / a$M + 1000 / .sww_Mw) else {
      rho <- tryCatch(.sww_pkg("water_props")(Tm, P_bar = a$P)$rho_kgm3, error = function(e) rep(NA_real_, length(Tm)))
      w <- 1000 * (S / (if (a$unit == "mgL") 1000 else 1)) / rho
      (w / a$M) / (w / a$M + 1000 / .sww_Mw)
    }
    gkg <- if (is.null(a$M)) rep(NA_real_, length(x)) else 1000 * (a$M / .sww_Mw) * x / (1 - x)
    data.frame(T_C = Tm, S = S, x = x, g_per_kg = gkg)
  }
  sol_note_lab <- function(flag) vapply(flag, function(f) if (identical(f, "ok")) tr("OK") else
    paste(vapply(strsplit(f, "; ", fixed = TRUE)[[1]], tr, ""), collapse = "; "), "", USE.NAMES = FALSE)
  sol_table_df <- function() {
    s <- rv$sol; if (is.null(s)) return(NULL)
    tb <- s$tab
    out <- data.frame(u_out(tb$T_C, "T"), u_out(tb$P_bar, "P"), tb$x, tb$g_per_kg, tb$g_per_L, tb$enhancement, tb$SF_min,
                      sol_note_lab(tb$flag), check.names = FALSE)
    names(out) <- c(kin_u_relabel(tr("Temperature (°C)")), kin_u_relabel(tr("Pressure (bar)")), tr("Mole fraction"),
                    tr("g/kg water"), tr("g/L"), "x/x0", tr("Min. S/F (kg water/kg feed)"), tr("Note"))
    out
  }
  sol_obs_df <- function() {
    o <- sol_obs(); if (is.null(o)) return(NULL)
    out <- data.frame(u_out(o$T_C, "T"), o$S, o$x, o$g_per_kg)
    names(out) <- c(kin_u_relabel(tr("Temperature (°C)")), sol_unit_hdr(rv$sol$args$unit), tr("Mole fraction"), tr("g/kg water"))
    out
  }
  sol_fit_df <- function() {
    f <- rv$sol_fit; if (is.null(f)) return(NULL)
    data.frame(a = c(tr("Correlation"), tr("Constant C"), tr("Ambient solubility (mole fraction)"), tr("Measured points"),
                     tr("Largest deviation factor")),
               b = c(if (f$model == "srinivas") "Srinivas (2010)" else "Miller (1998)",
                     paste0(.sww_fmt(f$C, 5), if (is.finite(f$se[["C"]])) paste0(" ± ", .sww_fmt(f$se[["C"]], 3)) else ""),
                     paste0(.sww_fmt(f$x0, 4), if (isTRUE(f$fit_x0)) paste0(" (", tr("Fitted"), ")") else ""),
                     as.character(f$n), .sww_fmt(f$max_fold, 3)), stringsAsFactors = FALSE) |>
      stats::setNames(c(tr("Property"), tr("Value")))
  }
  sol_notes <- function() {
    s <- rv$sol; if (is.null(s)) return(character(0))
    n <- attr(s$tab, "applicability"); if (!length(n)) return(character(0))
    vapply(unname(n), tr, "")
  }
  output$sol_warnings_ui <- renderUI({
    s <- rv$sol; req(s)
    fit <- rv$sol_fit
    src <- sol_ex_src()
    tagList(warn_box(sol_notes()),
      if (!is.null(src)) tags$p(class = "text-muted", style = "margin-bottom: 8px;", icon("book"), " ", tr(src)),
      if (!is.null(fit)) div(class = "alert alert-info", style = "padding: 8px 12px; margin-bottom: 10px;",
        sprintf(tr("Fitted to %d measured point(s): C = %s; largest deviation factor %s."), fit$n, .sww_fmt(fit$C, 5),
                .sww_fmt(fit$max_fold, 3))))
  })
  sol_kpis <- function() {
    s <- rv$sol; if (is.null(s)) return(list())
    o <- sol_opt(); r <- if (!is.null(o)) o else s$tab[nrow(s$tab), , drop = FALSE]
    k <- list(list(label = kin_u_relabel(tr("Temperature (°C)")), value = .sww_fmt(u_out(r$T_C, "T"), 4), color = "#c62828"),
              list(label = tr("Mole fraction"), value = .sww_fmt(r$x, 3), color = "#1565c0"))
    if (is.finite(r$g_per_kg)) k <- c(k, list(list(label = tr("g/kg water"), value = .sww_fmt(r$g_per_kg, 3), color = "#2e7d32")))
    k <- c(k, list(list(label = "x/x0", value = .sww_fmt(r$enhancement, 3), color = "#6a1b9a")))
    if (is.finite(r$SF_min)) k <- c(k, list(list(label = tr("Min. S/F (kg/kg)"), value = .sww_fmt(r$SF_min, 3), color = "#e65100")))
    k
  }
  output$sol_kpis_ui <- renderUI({
    s <- rv$sol; req(s)
    tagList(tags$p(class = "text-muted", style = "margin-bottom: 6px;",
                   if (!is.null(sol_opt())) tr("Values at the optimum temperature of the operating window.")
                   else tr("Values at the highest temperature of the range.")),
            kpi_row(sol_kpis()))
  })
  sol_yq <- function() {
    s <- rv$sol; useM <- !is.null(s$args$M)
    list(useM = useM, lab = if (useM) tr("Solubility (g/kg water)") else tr("Solubility (mole fraction)"),
         y = if (useM) s$tab$g_per_kg else s$tab$x)
  }
  output$sol_plot <- plotly::renderPlotly({
    s <- rv$sol; req(s)
    tb <- s$tab; yq <- sol_yq(); Tlab <- kin_u_relabel(tr("Temperature (°C)"))
    p <- plotly::plot_ly() |>
      plotly::add_trace(x = u_out(tb$T_C, "T"), y = yq$y, type = "scatter", mode = "lines", name = tr("Solubility"),
                        line = list(color = "#1565c0", width = 2.5),
                        hovertemplate = paste0(Tlab, ": %{x:.4g}<br>", yq$lab, ": %{y:.4g}<extra></extra>"))
    has_sf <- any(is.finite(tb$SF_min))
    if (has_sf)
      p <- plotly::add_trace(p, x = u_out(tb$T_C, "T"), y = tb$SF_min, type = "scatter", mode = "lines", yaxis = "y2",
                             name = tr("Min. S/F (kg water/kg feed)"), line = list(color = "#e65100", width = 2, dash = "dash"),
                             hovertemplate = paste0(Tlab, ": %{x:.4g}<br>S/F: %{y:.4g}<extra></extra>"))
    o <- sol_obs()
    if (!is.null(o))
      p <- plotly::add_trace(p, x = u_out(o$T_C, "T"), y = if (yq$useM) o$g_per_kg else o$x, type = "scatter", mode = "markers",
                             name = tr("Measured"), marker = list(color = "#212121", size = 9, symbol = "diamond"))
    shp <- list()
    b <- rv$win$best
    if (!is.null(b) && b$T_C >= min(tb$T_C) && b$T_C <= max(tb$T_C))
      shp <- list(list(type = "line", yref = "paper", y0 = 0, y1 = 1, x0 = u_out(b$T_C, "T"), x1 = u_out(b$T_C, "T"),
                       line = list(color = "grey40", dash = "dot", width = 1.5)))
    plotly::layout(p, title = list(text = tr("Solubility in subcritical water"), font = list(size = 15)),
                   xaxis = list(title = Tlab), yaxis = list(title = yq$lab, type = "log", exponentformat = "power"),
                   yaxis2 = if (has_sf) list(title = tr("Min. S/F (kg water/kg feed)"), type = "log", overlaying = "y", side = "right",
                                             showgrid = FALSE, exponentformat = "power") else NULL,
                   shapes = shp, legend = list(orientation = "h", y = -0.2), margin = list(r = 70))
  })
  output$sol_table <- DT::renderDataTable({
    df <- sol_table_df(); req(df)
    DT::datatable(df, rownames = FALSE, options = list(dom = "tp", pageLength = 15, ordering = FALSE, language = tablang(), scrollX = TRUE)) |>
      DT::formatSignif(columns = 1:7, digits = 4)
  })
  sol_ggplot <- function() {
    s <- rv$sol; if (is.null(s)) return(NULL)
    tb <- s$tab; yq <- sol_yq(); lS <- yq$lab; lF <- tr("Min. S/F (kg water/kg feed)")
    d <- data.frame(T = u_out(tb$T_C, "T"), v = yq$y, what = lS)
    if (any(is.finite(tb$SF_min))) d <- rbind(d, data.frame(T = u_out(tb$T_C, "T"), v = tb$SF_min, what = lF))
    d <- d[is.finite(d$v) & d$v > 0, ]; d$what <- factor(d$what, levels = c(lS, lF))
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[["T"]], y = .data[["v"]], colour = .data[["what"]])) +
      ggplot2::geom_line(linewidth = 0.9) +
      ggplot2::facet_wrap(~ what, ncol = 1, scales = "free_y") +
      ggplot2::scale_y_log10() +
      ggplot2::scale_colour_manual(values = stats::setNames(c("#1565c0", "#e65100"), c(lS, lF)), guide = "none") +
      ggplot2::labs(x = kin_u_relabel(tr("Temperature (°C)")), y = NULL, title = tr("Solubility in subcritical water"),
                    subtitle = sprintf("%s, C = %s", if (s$args$model == "srinivas") "Srinivas (2010)" else "Miller (1998)",
                                       .sww_fmt(s$args$C, 4))) +
      ggplot2::theme_bw() + ggplot2::theme(strip.background = ggplot2::element_rect(fill = "grey92"))
    o <- sol_obs()
    if (!is.null(o)) {
      od <- data.frame(T = u_out(o$T_C, "T"), v = if (yq$useM) o$g_per_kg else o$x, what = factor(lS, levels = levels(d$what)))
      p <- p + ggplot2::geom_point(data = od[is.finite(od$v) & od$v > 0, ], colour = "#212121", shape = 18, size = 3)
    }
    b <- rv$win$best
    if (!is.null(b) && b$T_C >= min(tb$T_C) && b$T_C <= max(tb$T_C))
      p <- p + ggplot2::geom_vline(xintercept = u_out(b$T_C, "T"), linetype = "dotted", colour = "grey40")
    p
  }

  # ---- Export (CSV + PDF) ------------------------------------------------------------------------------------
  curves_long_df <- function() {
    df <- curve_data(); tv <- names(df)[-1]
    rows <- lapply(seq_along(tv), function(i) { ok <- is.finite(df$t) & is.finite(df[[i + 1]])
      if (!any(ok)) NULL else data.frame(a = .sww_tstr(tv[i]), b = df$t[ok], c = df[[i + 1]][ok]) })
    out <- do.call(rbind, rows); if (is.null(out)) return(NULL)
    names(out) <- c(kin_u_relabel(tr("Temperature (\u00B0C)")), tr("Time (min)"), tr("Yield")); out
  }
  best_df <- function() {
    b <- rv$win$best; if (is.null(b)) return(NULL)
    out <- data.frame(u_out(b$T_C, "T"), b$t, b$yield, 100 * b$yield_frac, b$degraded, 100 * b$degraded_frac, b$byproduct)
    names(out) <- c(kin_u_relabel(tr("Temperature (\u00B0C)")), tr("Time (min)"), tr("Yield"), tr("Yield (% of c0)"), tr("Degraded"),
                    tr("Degraded (% of c0)"), rv$win_settings$byproduct$name %||% tr("By-product"))
    out
  }
  win_setup_df <- function() {
    s <- rv$win_settings; if (is.null(s)) return(NULL)
    kr <- lapply(c("k1", "k2", "kd"), function(p) { v <- s$k[[p]]
      data.frame(a = p, b = if ("A" %in% names(v)) v[["A"]] else NA_real_, c = if ("Ea_kJ" %in% names(v)) v[["Ea_kJ"]] else NA_real_,
                 d = if ("const" %in% names(v)) v[["const"]] else NA_real_) })
    if (!is.null(s$bp_k)) kr <- c(kr, list(data.frame(a = s$byproduct$name %||% "by-product", b = s$bp_k[["A"]],
                                                      c = s$bp_k[["Ea_kJ"]], d = NA_real_)))
    out <- do.call(rbind, kr); out$b <- vapply(out$b, .sww_fmt, "")
    names(out) <- c(tr("Parameter"), "A (1/min)", "Ea (kJ/mol)", tr("Constant (1/min)")); out
  }
  grid_df <- function() {
    g <- rv$win$grid; if (is.null(g)) return(NULL)
    out <- data.frame(u_out(g$T_C, "T"), g$t, g$yield, g$degraded, g$byproduct, ifelse(g$feasible, tr("Yes"), tr("No")))
    names(out) <- c(kin_u_relabel(tr("Temperature (\u00B0C)")), tr("Time (min)"), tr("Yield"), tr("Degraded"), tr("By-product"), tr("Feasible"))
    out
  }

  fit_ggplot <- function() {
    fl <- fit_long(); if (is.null(fl)) return(NULL)
    ul <- paste0(" ", u_lab("T"))
    fl$pts$Tl <- factor(paste0(.sww_tstr(fl$pts$T), ul), levels = paste0(.sww_tstr(sort(unique(fl$pts$T))), ul))
    fl$crv$Tl <- factor(paste0(.sww_tstr(fl$crv$T), ul), levels = levels(fl$pts$Tl))
    ggplot2::ggplot() +
      ggplot2::geom_line(data = fl$crv, ggplot2::aes(x = .data[["t"]], y = .data[["yield"]], colour = .data[["Tl"]]), linewidth = 0.9) +
      ggplot2::geom_line(data = fl$crv, ggplot2::aes(x = .data[["t"]], y = .data[["degraded"]], colour = .data[["Tl"]]),
                         linewidth = 0.6, linetype = "dashed") +
      ggplot2::geom_point(data = fl$pts, ggplot2::aes(x = .data[["t"]], y = .data[["y"]], colour = .data[["Tl"]]), size = 2.2) +
      ggplot2::scale_colour_manual(values = .sww_palette(nlevels(fl$pts$Tl))) +
      ggplot2::labs(title = tr("Two-site desorption with degradation"), x = tr("Time (min)"),
                    y = tr("Cumulative yield (solid) / degraded (dashed)"), colour = NULL) +
      ggplot2::theme_bw() + ggplot2::theme(legend.position = "bottom")
  }
  arr_ggplot <- function() {
    a <- rv$arr; if (is.null(a)) return(NULL)
    d <- do.call(rbind, lapply(names(a), function(nm) data.frame(par = nm, x = 1000 * a[[nm]]$data$invT,
                                                               lnk = a[[nm]]$data$lnk, fit = log(a[[nm]]$data$k_fit))))
    ggplot2::ggplot(d, ggplot2::aes(x = .data[["x"]], colour = .data[["par"]])) +
      ggplot2::geom_point(ggplot2::aes(y = .data[["lnk"]]), size = 2.5) +
      ggplot2::geom_line(ggplot2::aes(y = .data[["fit"]])) +
      ggplot2::labs(title = tr("Arrhenius plot"), x = "1000 / T (1/K)", y = "ln k", colour = NULL) +
      ggplot2::theme_bw() + ggplot2::theme(legend.position = "bottom")
  }
  win_ggplot <- function() {
    w <- rv$win; if (is.null(w)) return(NULL)
    b <- w$best
    sub <- if (!is.null(b)) sprintf(sub("%s \u00B0C", paste("%s", u_lab("T")), tr("Optimum: %s \u00B0C, %s min, yield %s"), fixed = TRUE),
                                    .sww_fmt(u_out(b$T_C, "T")), .sww_fmt(b$t), .sww_fmt(b$yield))
           else tr("No feasible point")
    # Own raster map (the package plot's semi-transparent geom_tile overlay leaves seams in cairo PDF output)
    g <- w$grid
    g$T_C <- u_out(g$T_C, "T")   # displayed temperature unit
    if (!is.null(b)) { b <- as.data.frame(b); b$T_C <- u_out(b$T_C, "T") }
    g$infeasible <- ifelse(g$feasible, NA_real_, 1)
    p <- ggplot2::ggplot(g, ggplot2::aes(x = .data[["t"]], y = .data[["T_C"]])) +
      ggplot2::geom_raster(ggplot2::aes(fill = .data[["yield"]]), interpolate = TRUE) +
      ggplot2::geom_contour(ggplot2::aes(z = .data[["yield"]]), colour = "white", alpha = 0.6, bins = 10) +
      ggplot2::scale_fill_viridis_c(name = tr("Yield")) +
      ggplot2::geom_raster(data = g[!g$feasible, , drop = FALSE], fill = "grey15", alpha = 0.5) +
      ggplot2::labs(x = tr("Time (min)"), y = kin_u_relabel(tr("Temperature (\u00B0C)")),
                    title = sprintf(tr("SWE operating window (%s degradation)"), tr(rv$win_settings$mode %||% "parallel")),
                    subtitle = paste(sub, tr("Shaded: infeasible."))) +
      ggplot2::theme_bw()
    bp <- rv$win_settings$byproduct
    if (!is.null(bp) && is.finite(bp$limit %||% Inf) && any(g$byproduct > bp$limit, na.rm = TRUE) &&
        any(g$byproduct < bp$limit, na.rm = TRUE))
      p <- p + ggplot2::geom_contour(ggplot2::aes(z = .data[["byproduct"]]), breaks = bp$limit, colour = "red", linewidth = 1)
    md <- rv$win_settings$max_degraded %||% 1
    if (md < 1 && any(g$degraded_frac > md) && any(g$degraded_frac < md))
      p <- p + ggplot2::geom_contour(ggplot2::aes(z = .data[["degraded_frac"]]), breaks = md, colour = "orange",
                                     linewidth = 1, linetype = "dashed")
    iso <- iso_df()
    if (!is.null(iso)) {
      iso$T_C <- u_out(iso$T_C, "T")
      iso$lab <- paste0("log R0 = ", vapply(iso$logR0, .sww_fmt, "", d = 3))
      labs_df <- do.call(rbind, lapply(split(iso, iso$logR0), function(d) {
        j <- which(is.finite(d$t)); d[j[ceiling(length(j) / 2)], , drop = FALSE] }))
      p <- p + ggplot2::geom_path(data = iso[is.finite(iso$t), ], ggplot2::aes(x = .data[["t"]], y = .data[["T_C"]], group = .data[["logR0"]]),
                                  colour = "#80deea", linewidth = 0.8, linetype = "dotted", inherit.aes = FALSE) +
        ggplot2::geom_label(data = labs_df, ggplot2::aes(x = .data[["t"]], y = .data[["T_C"]], label = .data[["lab"]]),
                            size = 2.5, colour = "#006064", fill = "white", alpha = 0.8, inherit.aes = FALSE)
    }
    if (!is.null(b)) p <- p + ggplot2::geom_point(data = b, shape = 21, size = 4, fill = "white", colour = "black", stroke = 1.2)
    p
  }

  setup_kv <- function() {
    s <- rv$fit_settings; out <- list()
    if (!is.null(s)) {
      out <- c(out, list(
        list(label = tr("Degradation scheme"), value = tr(s$mode)),
        list(label = tr("Total content c0"), value = if (is.null(s$c0)) tr("Fitted") else .sww_fmt(s$c0)),
        list(label = tr("Degradation constant kd"), value = if (is.null(s$kd)) tr("Fitted") else paste(.sww_fmt(s$kd), "1/min")),
        list(label = tr("Fast-site fraction f"), value = if (is.null(s$f)) tr("Fitted") else .sww_fmt(s$f))))
    }
    w <- rv$win_settings
    if (!is.null(w)) {
      out <- c(out, list(
        list(label = kin_u_relabel(tr("Temperature range (\u00B0C)")),
             value = paste(.sww_fmt(u_out(w$T_range[1], "T")), "\u2013", .sww_fmt(u_out(w$T_range[2], "T")))),
        list(label = tr("Time range (min)"), value = paste(.sww_fmt(w$t_range[1]), "\u2013", .sww_fmt(w$t_range[2]))),
        list(label = tr("Max. degraded (% of c0)"), value = .sww_fmt(100 * w$max_degraded)),
        list(label = tr("By-product limit"), value = if (is.null(w$byproduct)) tr("None") else
          paste0(w$byproduct$name, " \u2264 ", .sww_fmt(w$byproduct$limit), " (", if (isTRUE(w$byproduct$order == 1)) tr("First order from precursor") else tr("Zero order"), ")"))))
    }
    out
  }

  # The module's PDF report (Export > PDF and the combined project report)
  write_pdf_report <- function(file) {
    logo <- if (file.exists("www/altraflora-15-min.png")) "www/altraflora-15-min.png" else NULL
    ver  <- tryCatch(paste0("supeRcrit v", as.character(utils::packageVersion("supeRcrit"))), error = function(e) "supeRcrit")
    secs <- list()
    if (!is.null(rv$fit_tab))
      secs <- c(secs, list(list(title = tr("Kinetic fit"), table = fit_table_df(), table_title = tr("Fitted Parameters per Temperature"),
        digits = 4, body_size = 9, paragraph = if (length(rv$fit_warn)) paste(rv$fit_warn, collapse = "\n") else NULL,
        plots = list(list(plot = fit_ggplot(), title = NULL, height = 3.4)))))
    pdf_pub <- pub_table_df()
    if (!is.null(pdf_pub))
      secs <- c(secs, list(list(title = tr("Published parameters of the example"), table = pdf_pub, digits = 4, body_size = 9,
        paragraph = paste(c(tr(rv$ex_pub$note), rv$ex_pub$citation), collapse = "\n"))))
    if (!is.null(rv$arr_tab))
      secs <- c(secs, list(list(title = tr("Arrhenius"), table = arr_table_df(), table_title = tr("Arrhenius Parameters"),
        digits = 4, plots = list(list(plot = arr_ggplot(), title = NULL, height = 3.0)))))
    if (!is.null(rv$win))
      secs <- c(secs, list(list(title = tr("Operating Window"), kpis = win_kpis(sev = FALSE), table = win_setup_df(),
        table_title = tr("Rate constants used"), digits = 4,
        paragraph = if (length(rv$win_warn)) paste(rv$win_warn, collapse = "\n") else NULL,
        plots = list(list(plot = win_ggplot(), title = NULL, height = 4.0)))))
    if (isTRUE(sev_res()$ok))
      secs <- c(secs, list(list(title = tr("Severity Factor"), kpis = sev_kpis(), paragraph = sev_note(),
        table = sev_table_df(), table_title = tr("Severity Summary"),
        plots = list(list(plot = sev_ggplot(), title = NULL, height = 3.6)))))
    if (!is.null(rv$sol)) {
      # Row notes are summarised by temperature range (a per-row note column does not fit the page)
      tb <- rv$sol$tab
      parts <- unlist(strsplit(tb$flag, "; ", fixed = TRUE)); parts <- unique(parts[parts != "ok"])
      rn <- vapply(parts, function(f) {
        Tf <- tb$T_C[vapply(strsplit(tb$flag, "; ", fixed = TRUE), function(z) f %in% z, TRUE)]
        paste0(tr(f), ": ", .sww_fmt(u_out(min(Tf), "T")), "–", .sww_fmt(u_out(max(Tf), "T")), " ", u_lab("T"))
      }, "", USE.NAMES = FALSE)
      st_pdf <- sol_table_df(); st_pdf <- st_pdf[, -ncol(st_pdf), drop = FALSE]
      secs <- c(secs, list(list(title = tr("Solubility vs Temperature"), kpis = sol_kpis(),
        paragraph = paste(c(if (!is.null(sol_opt())) tr("Values at the optimum temperature of the operating window.")
                              else tr("Values at the highest temperature of the range."), sol_notes(), rn,
                            if (!is.null(sol_ex_src())) tr(sol_ex_src())), collapse = "\n"),
        table = st_pdf, table_title = tr("Solubility Table"), digits = 4, body_size = 8,
        plots = list(list(plot = sol_ggplot(), title = NULL, height = 3.8)))))
      fd <- sol_fit_df()
      if (!is.null(fd)) secs <- c(secs, list(list(title = tr("Solubility fit"), table = fd)))
    }
    wd <- water_df()
    if (!is.null(wd)) secs <- c(secs, list(list(title = tr("Water Properties"), table = wd)))
    export <- list(title = tr("SWE Temperature Window \u2014 Report"),
      intro = tr("Subcritical water extraction kinetics with degradation, Arrhenius temperature dependence and the optimal temperature-time window."),
      setup = setup_kv(), sections = secs)
    build_module_pdf_report(export, i18n_r(), file, company = ver, logo = logo)
  }
  output$export_pdf <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_swe_window_report"), ".pdf"),
    content = function(file) {
      pid <- showNotification(tr("Preparing export..."), type = "message", duration = NULL); on.exit(removeNotification(pid), add = TRUE)
      tryCatch(write_pdf_report(file),
               error = function(e) showNotification(paste(tr("Error exporting plots:"), conditionMessage(e)), type = "error", duration = 8))
    })
  if (exists("register_report"))
    register_report(session, id = "swe_window", title = i18n$t("SWE Temperature Window"),
                    fn = function(file) isolate(write_pdf_report(file)),
                    available = function() isolate(!is.null(rv$fits) || !is.null(rv$win) || isTRUE(sev_res()$ok) || !is.null(rv$sol)))
  output$export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_swe_window_results"), ".csv"),
    content = function(file) {
      con <- file(file, "wb"); on.exit(close(con), add = TRUE); writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
      wblock <- function(title, df) { if (is.null(df) || !nrow(df)) return(invisible())
        writeBin(charToRaw(enc2utf8(paste0('"', gsub('"', '""', title), '"\r\n'))), con)
        tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
        utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
        writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con); writeBin(charToRaw("\r\n"), con) }
      wblock(tr("Extraction Curves"), curves_long_df())
      wblock(tr("Fitted Parameters per Temperature"), fit_table_df())
      wblock(tr("Published parameters of the example"), pub_table_df())
      wblock(tr("Arrhenius Parameters"), arr_table_df())
      wblock(tr("Rate constants used"), win_setup_df())
      wblock(tr("Optimum"), best_df())
      wblock(tr("Severity Summary"), sev_table_df())
      wblock(tr("Temperature profile and cumulative severity"), sev_profile_df())
      wblock(tr("Solubility vs Temperature"), sol_table_df())
      wblock(tr("Measured solubilities"), sol_obs_df())
      wblock(tr("Solubility fit"), sol_fit_df())
      wblock(tr("Water Properties"), water_df())
      wblock(tr("Operating window grid"), grid_df())
    }, contentType = "text/csv")

  # ---- Project file hook -------------------------------------------------------------------------------------
  if (exists("register_project_hook")) {
    register_project_hook(session, "swe_window",
      get = function() list(units = isolate(units_pref(session)), curves = isolate(curve_data()), fit_table = isolate(rv$fit_tab), arr_table = isolate(rv$arr_tab),
                            fit_settings = isolate(rv$fit_settings), sev_profile = isolate(sev_profile()),
                            sol_points = isolate(sol_points())),
      set = function(x) {
        if (is.data.frame(x$curves) && ncol(x$curves) >= 2 && names(x$curves)[1] == "t") {
          set_curves(x$curves)
          # Results are not stored (they contain closures/plots): the user re-runs Calculate after opening.
          rv$fits <- NULL; rv$fit_tab <- NULL; rv$arr <- NULL; rv$arr_tab <- NULL; rv$win <- NULL
          rv$fit_warn <- character(0); rv$win_warn <- character(0); rv$ex_pub <- NULL
        }
        # Logged temperature profile and measured solubilities (older project files have neither)
        if (is.data.frame(x$sev_profile) && identical(names(x$sev_profile), c("t", "T_C"))) { sev_profile(x$sev_profile); sev_ex_src(NULL) }
        if (is.data.frame(x$sol_points) && identical(names(x$sol_points), c("T_C", "S"))) {
          sol_points(x$sol_points); rv$sol <- NULL; rv$sol_fit <- NULL; sol_ex_src(NULL)
        }
      })
  }

  # Module state (used by shiny::testServer via session$returned; ignored by callModule in the app)
  invisible(list(curve_data = curve_data, rv = rv, water_df = water_df, sev_res = sev_res, sev_opt = sev_opt, iso_df = iso_df,
                 sev_profile = sev_profile, sol_points = sol_points, sev_table_df = sev_table_df, sol_table_df = sol_table_df,
                 sev_note = sev_note, sev_ex_src = sev_ex_src, sol_ex_src = sol_ex_src, pub_table_df = pub_table_df))
}
