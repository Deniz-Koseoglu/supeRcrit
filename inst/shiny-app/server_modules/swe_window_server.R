# SWE Temperature Window Server Module
# (a) two-site desorption + degradation fits per temperature (swe_fit_deg) -> Arrhenius (swe_arrhenius) for k1, k2, kd;
# (b) temperature-time operating window under degradation / by-product limits (swe_window);
# (c) subcritical water properties at the chosen temperature (water_props).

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
    list(id = "water_P", q = "P", key = "Pressure (bar)", min = 1, max = 220)
  ), i18n, on_change = function(old, new) {
    updateTextInput(session, "temps", label = kin_u_label(i18n, "Temperatures (°C), comma-separated",
      "One yield column per temperature. Editing this list renames, adds or removes the temperature columns of the table."),
      value = if (!identical(old$T, new$T)) paste(.sww_tstr(names(curve_data())[-1]), collapse = ", ") else NULL)
    updateRadioButtons(session, "water_P_mode", choiceNames = list(tr("Saturation"), kin_u_relabel(tr("Custom (bar)"))),
                       choiceValues = c("sat", "custom"), selected = input$water_P_mode %||% "sat", inline = TRUE)
  })

  # ---- State ------------------------------------------------------------------------------------------
  curve_data <- reactiveVal(.sww_empty(.sww_parse_temps(dflt("temps", "120, 150, 180"))))
  rv <- reactiveValues(fits = NULL, fit_tab = NULL, fit_warn = character(0), arr = NULL, arr_tab = NULL,
                       fit_settings = NULL, win = NULL, win_warn = character(0), win_settings = NULL)

  output$has_fit <- reactive(!is.null(rv$fits))
  output$has_arr <- reactive(!is.null(rv$arr_tab) && nrow(rv$arr_tab) > 0)
  output$has_win <- reactive(!is.null(rv$win))
  output$has_results <- reactive(!is.null(rv$fits) || !is.null(rv$win))
  for (o in c("has_fit", "has_arr", "has_win", "has_results")) outputOptions(output, o, suspendWhenHidden = FALSE)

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
    fx <- if ("f" %in% names(ex$input_pars)) .sww_num(ex$input_pars[["f"]]) else NA_real_
    if (is.finite(fx)) updateNumericInput(session, "f_value", value = fx)
    updateRadioButtons(session, "input_type", selected = "manual")
    showNotification(tr("Example data loaded successfully!"), type = "message")
  })

  observeEvent(input$clear_data, {
    tv <- temps_now(); if (!length(tv) || any(!is.finite(tv))) tv <- c(120, 150, 180)
    curve_data(.sww_empty(tv))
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
    rv$fit_settings <- NULL; rv$win <- NULL; rv$win_warn <- character(0); rv$win_settings <- NULL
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
    if (!is.null(w$best))
      p <- plotly::add_trace(p, x = w$best$t, y = u_out(w$best$T_C, "T"), type = "scatter", mode = "markers", name = tr("Optimum"),
                             marker = list(color = "white", size = 14, symbol = "circle", line = list(color = "black", width = 2)),
                             hovertemplate = paste0(tr("Optimum"), ": %{y} ", u_lab("T"), ", %{x} min<extra></extra>"))
    plotly::layout(p, title = list(text = sprintf(tr("SWE operating window (%s degradation)"), tr(rv$win_settings$mode %||% "parallel")),
                                   font = list(size = 15)),
                   xaxis = list(title = tr("Time (min)")), yaxis = list(title = kin_u_relabel(tr("Temperature (\u00B0C)"))), showlegend = FALSE)
  })

  win_kpis <- function() {
    w <- rv$win; if (is.null(w) || is.null(w$best)) return(list())
    b <- w$best
    k <- list(
      list(label = kin_u_relabel(tr("Temperature (\u00B0C)")), value = .sww_fmt(u_out(b$T_C, "T"), 4), color = "#c62828"),
      list(label = tr("Time (min)"), value = .sww_fmt(b$t, 4), color = "#1565c0"),
      list(label = tr("Yield"), value = paste0(.sww_fmt(b$yield, 4), " (", .sww_fmt(100 * b$yield_frac, 3), "%)"), color = "#2e7d32"),
      list(label = tr("Degraded (% of c0)"), value = .sww_fmt(100 * b$degraded_frac, 3), color = "#f9a825"))
    if (is.finite(b$byproduct)) k <- c(k, list(list(label = rv$win_settings$byproduct$name %||% tr("By-product"),
                                                   value = .sww_fmt(b$byproduct, 4), color = "#6a1b9a")))
    k
  }
  output$win_kpis_ui <- renderUI({
    w <- rv$win; req(w)
    if (is.null(w$best)) return(div(class = "alert alert-danger", tr("No temperature-time combination satisfies the limits: relax the by-product or degradation limit, or widen the ranges.")))
    div(style = "display: flex; gap: 10px; flex-wrap: wrap; margin-bottom: 12px;",
      lapply(win_kpis(), function(k) div(
        style = paste0("flex: 1 1 120px; background:", k$color, "; color: white; border-radius: 4px; padding: 8px 10px;"),
        div(style = "font-size: 12px; opacity: 0.9;", k$label),
        div(style = "font-size: 18px; font-weight: bold;", k$value))))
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
    if (!is.null(rv$arr_tab))
      secs <- c(secs, list(list(title = tr("Arrhenius"), table = arr_table_df(), table_title = tr("Arrhenius Parameters"),
        digits = 4, plots = list(list(plot = arr_ggplot(), title = NULL, height = 3.0)))))
    if (!is.null(rv$win))
      secs <- c(secs, list(list(title = tr("Operating Window"), kpis = win_kpis(), table = win_setup_df(),
        table_title = tr("Rate constants used"), digits = 4,
        paragraph = if (length(rv$win_warn)) paste(rv$win_warn, collapse = "\n") else NULL,
        plots = list(list(plot = win_ggplot(), title = NULL, height = 4.0)))))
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
                    available = function() isolate(!is.null(rv$fits) || !is.null(rv$win)))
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
      wblock(tr("Arrhenius Parameters"), arr_table_df())
      wblock(tr("Rate constants used"), win_setup_df())
      wblock(tr("Optimum"), best_df())
      wblock(tr("Water Properties"), water_df())
      wblock(tr("Operating window grid"), grid_df())
    }, contentType = "text/csv")

  # ---- Project file hook -------------------------------------------------------------------------------------
  if (exists("register_project_hook")) {
    register_project_hook(session, "swe_window",
      get = function() list(units = isolate(units_pref(session)), curves = isolate(curve_data()), fit_table = isolate(rv$fit_tab), arr_table = isolate(rv$arr_tab),
                            fit_settings = isolate(rv$fit_settings)),
      set = function(x) {
        if (is.data.frame(x$curves) && ncol(x$curves) >= 2 && names(x$curves)[1] == "t") {
          set_curves(x$curves)
          # Results are not stored (they contain closures/plots): the user re-runs Calculate after opening.
          rv$fits <- NULL; rv$fit_tab <- NULL; rv$arr <- NULL; rv$arr_tab <- NULL; rv$win <- NULL
          rv$fit_warn <- character(0); rv$win_warn <- character(0)
        }
      })
  }

  # Module state (used by shiny::testServer via session$returned; ignored by callModule in the app)
  invisible(list(curve_data = curve_data, rv = rv, water_df = water_df))
}
