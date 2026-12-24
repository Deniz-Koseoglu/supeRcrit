# Kinetic Modeling Helper Functions

# ---- Kinetic model -> Cost Analysis hand-off ----------------------------------------------------------
# The Two-Site (ktsmod) and BIC (bicmod) modules send a dense model-predicted extraction curve to the Cost
# Analysis module through session$userData$xfer$kinetic_curve. Data contract (one list):
#   time_min  numeric, extraction time in minutes (ascending, > 0, whole-number grid)
#   yield_pct numeric, cumulative yield as PERCENT OF THE RAW MATERIAL AS LOADED (calcom response_unit
#             "percent"; i.e. extract mass / loaded mass x 100, wet basis, because calcom multiplies the
#             loaded raw-material mass by this percentage)
#   source    "tws" | "bic"
#   model     model key ("tws", "sim", "ct", "cmp2", "cmp3")
#   label     human-readable description, e.g. "Broken-And-Intact Cells: Complete, 300 bar / 45 °C"
#   meta      list(pres [bar], temp [°C], mass_in [g], flow [g/min] or NA, moisture [%] or NA,
#                  comode "swe"|"sfe", tmax [min], n_points, basis)
#   stamp     Sys.time() of the send (makes every send a new value, so re-sending re-triggers)

# Time grid for the curve: whole-minute "nice" steps so the Cost Analysis time slider (step = GCD of the
# time differences, minimum 1) lands on every point. t = 0 is excluded: zero extract makes every cost per kg
# infinite. Gives ~25-60 points (fewer only for very short runs, where the step cannot go below 1 min).
kin_curve_time_grid <- function(tmax, n_max = 60) {
  tmax <- suppressWarnings(as.numeric(tmax)[1])
  if (!isTRUE(is.finite(tmax) && tmax > 0)) stop("The model time range is not available.")
  steps <- c(1, 2, 3, 4, 5, 6, 8, 10, 12, 15, 20, 25, 30, 40, 45, 50, 60, 75, 90, 100, 120, 150, 180,
             200, 240, 300, 360, 480, 600, 720, 900, 1200, 1440)
  ok <- which(ceiling(tmax / steps - 1e-9) <= n_max)
  step <- if (length(ok)) steps[ok[1]] else ceiling(tmax / n_max)
  seq(step, ceiling(tmax / step - 1e-9) * step, by = step)
}

# Two-site desorption (ktsmod) fit -> curve data frame (time_min, yield_pct). predict_kts() with
# get_yields = TRUE and no moisture returns yield_percent relative to the loaded mass (wet basis).
kin_curve_from_tws <- function(fit, tmax = NULL, n_max = 60) {
  if (is.null(fit) || is.null(fit$tws)) stop("No two-site model result.")
  if (is.null(tmax) || !isTRUE(is.finite(tmax) && tmax > 0)) tmax <- max(fit$tws$mdt$x, na.rm = TRUE)
  tt <- kin_curve_time_grid(tmax, n_max)
  pr <- NULL
  utils::capture.output(pr <- supeRcrit::predict_kts(input = fit, newdata = tt, get_yields = TRUE, moisture = NA))
  y <- as.numeric(pr$predictions$yield_percent)
  if (length(y) != length(tt) || !any(is.finite(y))) stop("The model returned no yield predictions.")
  data.frame(time_min = tt, yield_pct = y)
}

# BIC (bicmod) fit -> curve data frame for one model. `model` is the module's selector key ("sim", "ct",
# "cmp"); for "cmp" `cmp_variant` picks the 2- or 3-period form ("cmp2" | "cmp3"; default: cmp2 if present).
# predict_bic()'s yield_percent is on a DRY basis; Cost Analysis needs % of the loaded (wet) raw material, so
# the curve is rebuilt from yield_mass [g] / mass_in [g] x 100.
kin_curve_from_bic <- function(fit, model = "sim", cmp_variant = NULL, tmax = NULL, n_max = 60) {
  if (is.null(fit) || is.null(fit[[model]])) stop("The selected BIC model has no result.")
  mdt <- fit[[model]]$mdt
  tcol <- if (model == "ct") "x" else "t"
  if (is.null(tmax) || !isTRUE(is.finite(tmax) && tmax > 0)) {
    if (is.null(mdt) || !tcol %in% names(mdt)) stop("no time data")
    tmax <- max(mdt[[tcol]], na.rm = TRUE)
  }
  tt <- kin_curve_time_grid(tmax, n_max)
  pr <- NULL
  utils::capture.output(pr <- supeRcrit::predict_bic(input = fit, newdata = tt, units = "time", get_yields = TRUE))
  key <- if (model == "cmp") {
    if (!is.null(cmp_variant) && cmp_variant %in% names(pr$predictions)) cmp_variant
    else if ("cmp2" %in% names(pr$predictions)) "cmp2" else "cmp3"
  } else model
  df <- pr$predictions[[key]]
  if (is.null(df) || !nrow(df)) stop("no time data")
  mass_in <- as.numeric(fit$input[["mass_in"]])
  y <- as.numeric(df$yield_mass) / mass_in * 100
  if (length(y) != length(tt) || !any(is.finite(y))) stop("The model returned no yield predictions.")
  structure(data.frame(time_min = tt, yield_pct = y), model_key = key)
}

# Assemble the hand-off list (see the data contract above).
kin_curve_payload <- function(curve, source, model, label, meta = list()) {
  meta$tmax <- max(curve$time_min)
  meta$n_points <- nrow(curve)
  meta$basis <- "percent of raw material as loaded"
  list(time_min = curve$time_min, yield_pct = curve$yield_pct, source = source, model = model,
       label = label, meta = meta, stamp = Sys.time())
}

# Plain number formatting for curve labels (300 -> "300", 45.5 -> "45.5").
kin_fmt_num <- function(x) {
  x <- suppressWarnings(as.numeric(x)[1])
  if (!isTRUE(is.finite(x))) return("?")
  format(signif(x, 4), trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
}

# Mass flow in g/min from a model's internal flow (kg/s); NA when unknown.
kin_flow_g_min <- function(flow_kg_s) {
  f <- suppressWarnings(as.numeric(flow_kg_s)[1])
  if (isTRUE(is.finite(f) && f > 0)) f * 1000 * 60 else NA_real_
}

# ---- Display units (pressure / temperature) at the module boundary -----------------------------------------
# Used by the Cost Analysis and Kinetic Modeling modules (needs utils/units.R: units_pref, u_out, u_in, u_lab).
# Package functions keep their internal units (bar, degC; K for q = "Tabs"); inputs and outputs show the user's
# preferred unit. A tracker (kin_u_tracker(), one per module) remembers for every converted input the unit it is
# currently shown in and the exact internal value behind the (rounded) display value, so an untouched converted
# value (e.g. 4351.13 psi) reads back as exactly 300 bar and bar -> psi -> bar round trips are exact.
# With the default units (bar, degC) every helper is the identity: inputs, labels and outputs are unchanged.

# Directory of the file being source()d (NULL when not called from source())
.kin_this_dir <- function() {
  for (i in rev(seq_len(sys.nframe()))) {
    of <- tryCatch(get0("ofile", envir = sys.frame(i), inherits = FALSE), error = function(e) NULL)
    if (is.character(of) && length(of) == 1) return(dirname(of))
  }
  NULL
}
# The app sources utils/units.R itself (after this file); a script or test that sources only this file gets it here.
if (!exists("units_pref", mode = "function")) {
  .kin_units_file <- file.path(.kin_this_dir() %||% "utils", "units.R")
  if (file.exists(.kin_units_file)) source(.kin_units_file, local = environment())
  rm(.kin_units_file)
}

.kin_u_q    <- function(q) if (identical(q, "P")) "P" else "T"
.kin_u_base <- function(q) switch(q, P = "bar", Tabs = "K", "C")
kin_u_tracker <- function() new.env(parent = emptyenv())

# TRUE when the preference is the default (bar, degC)
kin_u_is_default <- function(session = shiny::getDefaultReactiveDomain()) {
  pr <- units_pref(session)
  identical(pr$P, "bar") && identical(pr$T, "C")
}

# Rewrite the unit inside a (translated) label or column header: "(bar)" / "(<ru>bar)" -> "(psi)", "(degC)" -> "(degF)".
# A bare trailing unit word is not touched; build such text with u_lab().
kin_u_relabel <- function(x, q = c("P", "T")) {
  if (is.null(x) || !length(x)) return(x)
  pr <- units_pref()
  if ("P" %in% q && pr$P != "bar") x <- gsub("\\((bar|\u0431\u0430\u0440)\\)", paste0("(", u_lab("P"), ")"), x)
  if ("T" %in% q && pr$T != "C") x <- gsub("\\((\u00B0C|degC|\u00B0\u0421)\\)", paste0("(", u_lab("T"), ")"), x)
  x
}

# Internal value of input `id` whose displayed value is v (NULL stays NULL; NA stays NA)
kin_u_read <- function(st, id, q, v) {
  if (is.null(v)) return(NULL)
  x <- suppressWarnings(as.numeric(v))
  rec <- if (!is.null(st)) st[[id]] else NULL
  if (is.null(rec)) return(u_in(x, q, unit = .kin_u_base(q)))   # never converted: shown in the internal unit
  if (length(x) == 1 && isTRUE(is.finite(x)) && isTRUE(is.finite(rec$shown)) &&
      abs(x - rec$shown) <= 1e-9 * max(1, abs(rec$shown))) return(rec$internal)
  u_in(x, q, unit = rec$u)
}

# Display value for an internal value, in the current preference; records it in the tracker under `id`
kin_u_record <- function(st, id, q, internal) {
  u <- units_pref()[[.kin_u_q(q)]]
  if (is.null(internal)) return(NULL)
  internal <- suppressWarnings(as.numeric(internal))
  shown <- if (identical(u, .kin_u_base(q))) internal else signif(u_out(internal, q, unit = u), 6)
  if (!is.null(st) && length(internal) == 1) assign(id, list(u = u, shown = shown, internal = internal), envir = st)
  shown
}

# Value for an input that is being (re)rendered: its current value (as shown; NULL before the first render) or,
# when there is none, the internal default -- converted to the current preference.
kin_u_show <- function(st, id, q, cur = NULL, default = NULL) {
  internal <- if (!is.null(cur) && length(cur)) kin_u_read(st, id, q, cur) else default
  kin_u_record(st, id, q, internal)
}

# Set an input from an internal value (hand-offs, examples, resets)
kin_u_update <- function(session, st, id, q, internal) {
  shown <- kin_u_record(st, id, q, internal)
  if (!is.null(shown)) updateNumericInput(session, id, value = shown)
  invisible(shown)
}

# Label for a converted input: the translated English key with its unit rewritten, plus an optional help icon
kin_u_label <- function(i18n, key, help = NULL, title = NULL, q = c("P", "T")) {
  lab <- kin_u_relabel(as.character(i18n$t(key)), q)
  if (is.null(help)) return(lab)
  tags$span(lab, input_help(as.character(i18n$t(help)), title = kin_u_relabel(as.character(i18n$t(title %||% key)), q),
                            buttonLabel = as.character(i18n$t("OK"))))
}

# Keep STATIC numeric inputs (built by the UI function in the internal units) in step with the unit preference:
# when it changes, their values are converted (old unit -> internal -> new unit) and their labels relabelled.
# specs: list of list(id =, q = "P" | "T" | "Tabs", key = English label key containing "(bar)" / "(degC)" or NULL,
# help = English help text or NULL, title = help title key or NULL, min / max = internal limits or NULL). Nothing
# is sent while the preference is the default and has never changed, so the default units give exactly the static
# UI. While non-default, labels are plain text, so they are re-sent on a language switch (root input
# selected_language; low priority, so this runs after app.R has switched the server translator).
# on_change(old_units, new_units), optional, runs in the same pass for module-specific inputs (text inputs, radio
# labels); old_units == new_units means "relabel only" (language switch).
kin_u_sync_inputs <- function(input, session, st, specs, i18n, on_change = NULL) {
  last <- new.env(parent = emptyenv())
  last$u <- list(P = "bar", T = "C"); last$lang <- NULL; last$touched <- FALSE
  root <- tryCatch(session$rootScope(), error = function(e) NULL)
  observe({
    pr <- units_pref(session)
    lang <- tryCatch(if (!is.null(root)) root$input$selected_language else NULL, error = function(e) NULL)
    unit_changed <- !identical(pr, last$u)
    lang_changed <- !identical(lang, last$lang)
    last$lang <- lang
    if (!unit_changed && !(lang_changed && last$touched)) return(invisible())
    isolate(for (s in specs) {
      val <- NULL
      if (unit_changed) {
        v <- input[[s$id]]
        if (!is.null(v)) val <- kin_u_record(st, s$id, s$q, kin_u_read(st, s$id, s$q, v))
      }
      if (!is.null(val) && !isTRUE(is.finite(val))) val <- NULL
      lab <- if (!is.null(s$key)) kin_u_label(i18n, s$key, s$help, s$title) else NULL
      lim <- function(x) if (is.null(x) || !unit_changed) NULL else signif(u_out(x, s$q), 6)
      mn <- lim(s$min); mx <- lim(s$max)
      if (!is.null(val) || !is.null(lab) || !is.null(mn) || !is.null(mx))
        updateNumericInput(session, s$id, label = lab, value = val, min = mn, max = mx)
    })
    if (is.function(on_change)) isolate(on_change(last$u, pr))
    last$u <- pr; last$touched <- TRUE
  }, priority = -10)
  invisible(NULL)
}
