# Display units (app-wide preference) ------------------------------------------------------------------
# All calculations stay in the package's internal units: pressure in bar, temperature in degrees C
# (K where a module works in K, e.g. critical properties). Modules convert ONLY at the user boundary:
#   value shown in an input / table / plot  = u_out(internal value, "P")
#   internal value read from an input        = u_in(input value, "P")
#   label / column header unit               = u_lab("P")
# The preference lives in session$userData$units (a reactiveVal set in app.R from preferences.json and
# changed in Settings). Outside a session (tests) the defaults (bar, degC) apply, so conversions are identity.

UNIT_CHOICES <- list(
  P = c("bar", "MPa", "psi", "atm"),
  T = c("C", "K", "F")
)
UNIT_LABELS <- list(
  P = c(bar = "bar", MPa = "MPa", psi = "psi", atm = "atm"),
  T = c(C = "\u00B0C", K = "K", F = "\u00B0F")
)
# Internal (package) units for each quantity: pressure bar, temperature degC; "Tabs" = absolute temperature in K
UNIT_INTERNAL <- c(P = "bar", T = "C", Tabs = "K")

# Current preference (list(P =, T =)); defaults when no session / not set
units_pref <- function(session = shiny::getDefaultReactiveDomain()) {
  u <- tryCatch(if (!is.null(session) && is.function(session$userData$units)) session$userData$units() else NULL,
                error = function(e) NULL)
  list(P = if (!is.null(u$P) && u$P %in% UNIT_CHOICES$P) u$P else "bar",
       T = if (!is.null(u$T) && u$T %in% UNIT_CHOICES$T) u$T else "C")
}

.p_to_bar   <- c(bar = 1, MPa = 10, psi = 0.0689475729, atm = 1.01325)
.t_from_c   <- list(C = function(x) x, K = function(x) x + 273.15, F = function(x) x * 9 / 5 + 32)
.t_to_c     <- list(C = function(x) x, K = function(x) x - 273.15, F = function(x) (x - 32) * 5 / 9)

# Convert an internal value to the display unit.
#   q = "P"    : pressure, internal bar
#   q = "T"    : temperature, internal degC
#   q = "Tabs" : temperature, internal K (shown in the preferred temperature unit)
#   q = "dT"   : temperature DIFFERENCE, internal K or degC (no offset)
u_out <- function(x, q, unit = NULL) {
  if (is.null(x)) return(x)
  x <- suppressWarnings(as.numeric(x))
  switch(q,
    P    = x / .p_to_bar[[unit %||% units_pref()$P]],
    T    = .t_from_c[[unit %||% units_pref()$T]](x),
    Tabs = .t_from_c[[unit %||% units_pref()$T]](x - 273.15),
    dT   = if ((unit %||% units_pref()$T) == "F") x * 9 / 5 else x,
    stop("Unknown quantity '", q, "'"))
}

# Convert a displayed (user-entered) value back to the internal unit (inverse of u_out)
u_in <- function(x, q, unit = NULL) {
  if (is.null(x)) return(x)
  x <- suppressWarnings(as.numeric(x))
  switch(q,
    P    = x * .p_to_bar[[unit %||% units_pref()$P]],
    T    = .t_to_c[[unit %||% units_pref()$T]](x),
    Tabs = .t_to_c[[unit %||% units_pref()$T]](x) + 273.15,
    dT   = if ((unit %||% units_pref()$T) == "F") x * 5 / 9 else x,
    stop("Unknown quantity '", q, "'"))
}

# Unit label for headers / input labels, e.g. paste0("Pressure (", u_lab("P"), ")")
u_lab <- function(q, unit = NULL) {
  qq <- if (q %in% c("Tabs", "dT")) "T" else q
  un <- unit %||% units_pref()[[qq]]
  lab <- UNIT_LABELS[[qq]][[un]]
  if (q == "dT" && un == "C") "K" else lab
}

# Replace a bare unit inside an English label, e.g. u_relabel("Pressure (bar)") -> "Pressure (psi)"
u_relabel <- function(label, q = c("P", "T")) {
  if (is.null(label)) return(label)
  pr <- units_pref()
  if ("P" %in% q && pr$P != "bar") label <- gsub("\\(bar\\)", paste0("(", u_lab("P"), ")"), label)
  if ("T" %in% q && pr$T != "C") label <- gsub("\\(\u00B0C\\)|\\(degC\\)", paste0("(", u_lab("T"), ")"), label)
  label
}

# Convert the bar / degC columns of a results table for display (column names are matched by regex and their
# unit text is rewritten). cols_P / cols_T: column names holding internal bar / degC values.
u_table <- function(df, cols_P = character(), cols_T = character(), cols_Tabs = character()) {
  if (!is.data.frame(df)) return(df)
  for (cn in intersect(cols_P, names(df)))    df[[cn]] <- u_out(df[[cn]], "P")
  for (cn in intersect(cols_T, names(df)))    df[[cn]] <- u_out(df[[cn]], "T")
  tabs <- intersect(cols_Tabs, names(df))
  for (cn in tabs) df[[cn]] <- u_out(df[[cn]], "Tabs")
  nm <- u_relabel(names(df))
  if (length(tabs) && units_pref()$T != "K") {
    i <- match(tabs, names(df))
    nm[i] <- gsub("\\(K\\)", paste0("(", u_lab("Tabs"), ")"), nm[i])
  }
  names(df) <- nm
  df
}
