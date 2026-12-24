# Run Database Server Module
# =====================================================================================================
# Users record their extraction runs (traceability now, training data later), browse / filter them, export
# them (CSV, JSON, PDF), and send a run's extraction curve to the Two-Site Desorption or Broken-and-Intact
# Cells module.
#
# The file has two parts:
#   1. Pure helpers (rdb_*) at file scope: schema, validation, curve parsing, CSV / JSON <-> runs conversion,
#      merge, persistence, payloads, plots. They need no Shiny session, so tests/testthat/test-run-db.R just
#      sources this file. (app.R sources only this file, so the helpers live here rather than in utils/.)
#   2. run_db_server(): the module.
#
# Storage: one RDS in supercrit_user_dir("run_db") holding a data.frame with one row per run and a list
# column `curve` (NULL or data.frame(time_min, yield_pct[, solvent_kg])). Written atomically with a .bak
# (supeRcrit:::.write_atomic when the installed package has it, else a local tmp + rename fallback).
# Yields (total and curve) are percent of the raw material AS LOADED (wet basis) - the same basis the kinetic
# modules use for the "percent" response unit.
# =====================================================================================================

# ---- 1. Schema ---------------------------------------------------------------------------------------
# Column names are also the exact CSV column names (import template / export).
RDB_COLS <- c("run_id", "uid", "date", "operator", "raw_material", "lot", "part_used", "particle_size_mm",
              "moisture_pct", "pretreatment", "process", "mass_loaded_g", "pressure_bar", "temperature_c",
              "flow", "flow_unit", "cosolvent", "cosolvent_pct", "extraction_time_min", "total_yield_pct",
              "separator_conditions", "extract_appearance", "analytical_results", "notes", "created", "modified")
RDB_NUM_COLS <- c("run_id", "particle_size_mm", "moisture_pct", "mass_loaded_g", "pressure_bar", "temperature_c",
                  "flow", "cosolvent_pct", "extraction_time_min", "total_yield_pct")
RDB_REQUIRED <- c("date", "raw_material", "process", "mass_loaded_g", "pressure_bar", "temperature_c")
# Valid ranges (inclusive) of the numeric fields. mass_loaded_g must also be > 0.
RDB_RANGES <- list(
  particle_size_mm = c(0, 100), moisture_pct = c(0, 100), mass_loaded_g = c(0, 1e7),
  pressure_bar = c(1, 1000), temperature_c = c(0, 400), flow = c(0, 1e6), cosolvent_pct = c(0, 100),
  extraction_time_min = c(0, 1e5), total_yield_pct = c(0, 100))
RDB_PROCESSES <- c("SFE", "SWE", "Other")
RDB_FLOW_UNITS <- c("kg/h", "g/min", "mL/min", "L/h")   # same unit keys as the kinetic modules' Flow Units
# English labels (translation keys) of every field.
RDB_LABELS <- c(
  run_id = "Run ID", uid = "Unique ID", date = "Date", operator = "Operator", raw_material = "Raw Material",
  lot = "Lot / Batch", part_used = "Part Used", particle_size_mm = "Particle Size (mm)",
  moisture_pct = "Moisture (%)", pretreatment = "Pretreatment", process = "Process",
  mass_loaded_g = "Mass Loaded (g)", pressure_bar = "Pressure (bar)", temperature_c = "Temperature (°C)",
  flow = "Solvent Flow", flow_unit = "Flow Unit", cosolvent = "Co-solvent", cosolvent_pct = "Co-solvent (%)",
  extraction_time_min = "Extraction Time (min)", total_yield_pct = "Total Yield (%)",
  separator_conditions = "Separator Conditions", extract_appearance = "Extract Appearance",
  analytical_results = "Analytical Results", notes = "Notes", created = "Created", modified = "Modified",
  curve = "Curve", sf_ratio = "S/F (kg/kg)")

rdb_file <- function() file.path(supercrit_user_dir("run_db"), "run_db.rds")

# Number parsing that accepts a decimal comma ("12,5") as typed in TR / RU Excel.
rdb_num <- function(v) {
  if (is.numeric(v)) return(as.numeric(v))
  if (is.logical(v)) return(as.numeric(ifelse(is.na(v), NA, v)))
  v <- trimws(as.character(v))
  v <- gsub("\\s+", "", v)
  v <- ifelse(grepl("^[-+]?[0-9]*,[0-9]+$", v), sub(",", ".", v, fixed = TRUE), v)
  suppressWarnings(as.numeric(v))
}
rdb_chr <- function(v) {
  v <- trimws(as.character(v))
  v[!is.na(v) & !nzchar(v)] <- NA_character_
  v
}

# Dates: ISO first; also the day-first forms Excel writes in TR / RU locales. Returns Date (NA if invalid).
rdb_parse_date <- function(x) {
  x <- trimws(as.character(x))
  out <- rep(as.Date(NA), length(x))
  for (fmt in c("%Y-%m-%d", "%d.%m.%Y", "%d/%m/%Y", "%Y/%m/%d", "%d-%m-%Y")) {
    todo <- is.na(out) & !is.na(x) & nzchar(x)
    if (!any(todo)) break
    out[todo] <- as.Date(x[todo], format = fmt, optional = TRUE)
  }
  out
}

rdb_new_uid <- function(n = 1L) {
  vapply(seq_len(n), function(i) paste0(format(Sys.time(), "%Y%m%d%H%M%S"), "-",
         paste(sample(c(0:9, letters[1:6]), 10, replace = TRUE), collapse = "")), character(1))
}
rdb_now <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")

# Zero-row run table with every column (curve = list column).
rdb_empty <- function() {
  cols <- lapply(RDB_COLS, function(cc) if (cc %in% RDB_NUM_COLS) numeric(0) else character(0))
  df <- as.data.frame(stats::setNames(cols, RDB_COLS), stringsAsFactors = FALSE)
  df$curve <- list()
  df
}

# ---- Curves ------------------------------------------------------------------------------------------
# A curve is data.frame(time_min, yield_pct[, solvent_kg]), sorted by time. NULL = no curve.
rdb_norm_curve <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.character(x)) return(if (length(x) == 1 && !is.na(x) && nzchar(trimws(x))) rdb_string_to_curve(x) else NULL)
  if (is.list(x) && !is.data.frame(x)) {
    if (!length(x$time_min)) return(NULL)
    x <- list(time_min = unlist(x$time_min), yield_pct = unlist(x$yield_pct),
              solvent_kg = if (length(x$solvent_kg)) unlist(x$solvent_kg) else NULL)
    x <- x[!vapply(x, is.null, logical(1))]
    x <- as.data.frame(x)
  }
  if (!is.data.frame(x) || nrow(x) == 0 || !all(c("time_min", "yield_pct") %in% names(x))) return(NULL)
  out <- data.frame(time_min = rdb_num(x$time_min), yield_pct = rdb_num(x$yield_pct))
  if ("solvent_kg" %in% names(x)) {
    s <- rdb_num(x$solvent_kg)
    if (any(is.finite(s))) out$solvent_kg <- s
  }
  out <- out[is.finite(out$time_min) & is.finite(out$yield_pct), , drop = FALSE]
  if (!nrow(out)) return(NULL)
  out <- out[order(out$time_min), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Problems with a curve (character(0) = fine). `tr` translates the message templates.
rdb_curve_check <- function(curve, tr = function(x) x) {
  if (is.null(curve)) return(character(0))
  e <- character(0)
  if (nrow(curve) < 2) e <- c(e, tr("The extraction curve needs at least 2 points."))
  if (any(curve$time_min < 0)) e <- c(e, tr("Curve times must not be negative."))
  if (anyDuplicated(curve$time_min)) e <- c(e, tr("Curve times must be unique."))
  if (any(curve$yield_pct < 0 | curve$yield_pct > 100)) e <- c(e, tr("Curve yields must be between 0 and 100 %."))
  if (!is.null(curve$solvent_kg) && any(curve$solvent_kg < 0, na.rm = TRUE))
    e <- c(e, tr("Curve solvent amounts must not be negative."))
  e
}

# Pasted text (Excel copy = tab separated; also ';', spaces or ',' separated, optional header line) or the
# compact "t:y[:s];t:y[:s]" form -> curve. Columns: time (min), yield (%), optional cumulative solvent (kg).
# A tab / semicolon / space separated line may use decimal commas. Stops with a message on bad input.
rdb_parse_curve_text <- function(txt) {
  if (is.null(txt) || !length(txt)) return(NULL)
  txt <- paste(txt, collapse = "\n")
  txt <- sub("^﻿", "", txt)
  if (!nzchar(trimws(txt))) return(NULL)
  one <- trimws(txt)
  if (!grepl("\n", one) && grepl(":", one, fixed = TRUE)) return(rdb_string_to_curve(one))
  lines <- trimws(strsplit(txt, "\r?\n")[[1]])
  lines <- lines[nzchar(lines)]
  rows <- list(); started <- FALSE
  for (i in seq_along(lines)) {
    l <- lines[i]
    parts <- if (grepl("\t", l)) strsplit(l, "\t", fixed = TRUE)[[1]]
             else if (grepl(";", l, fixed = TRUE)) strsplit(l, ";", fixed = TRUE)[[1]]
             else if (grepl("\\s", l)) strsplit(l, "\\s+")[[1]]
             else strsplit(l, ",", fixed = TRUE)[[1]]
    parts <- trimws(parts)
    vals <- rdb_num(parts)
    if (length(vals) < 2 || !is.finite(vals[1]) || !is.finite(vals[2])) {
      if (!started) next          # header line(s)
      stop(sprintf("Line %d of the curve is not numeric: '%s'", i, l), call. = FALSE)
    }
    started <- TRUE
    rows[[length(rows) + 1L]] <- vals[1:min(3L, length(vals))]
  }
  if (!length(rows)) stop("No numeric curve data found.", call. = FALSE)
  tt <- vapply(rows, `[`, numeric(1), 1)
  yy <- vapply(rows, `[`, numeric(1), 2)
  ss <- vapply(rows, function(r) if (length(r) >= 3) r[3] else NA_real_, numeric(1))
  df <- data.frame(time_min = tt, yield_pct = yy)
  if (all(is.finite(ss))) df$solvent_kg <- ss
  rdb_norm_curve(df)
}

# Uploaded curve file (CSV / TXT with 2-3 columns, optional header).
rdb_read_curve_file <- function(path) {
  txt <- readLines(path, warn = FALSE, encoding = "UTF-8")
  rdb_parse_curve_text(txt)
}

# Compact single-cell form used in the CSV "curve" column: "0:0;10:1.25;20:2.1" (or t:y:solvent_kg).
rdb_curve_to_string <- function(curve) {
  curve <- rdb_norm_curve(curve)
  if (is.null(curve)) return(NA_character_)
  f <- function(v) format(signif(v, 8), trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
  pts <- if (!is.null(curve$solvent_kg)) paste(f(curve$time_min), f(curve$yield_pct), f(curve$solvent_kg), sep = ":")
         else paste(f(curve$time_min), f(curve$yield_pct), sep = ":")
  paste(pts, collapse = ";")
}
rdb_string_to_curve <- function(s) {
  if (is.null(s) || is.na(s) || !nzchar(trimws(s))) return(NULL)
  pts <- strsplit(strsplit(trimws(s), ";", fixed = TRUE)[[1]], ":", fixed = TRUE)
  pts <- pts[vapply(pts, length, integer(1)) >= 2]
  if (!length(pts)) stop("The curve text could not be read (expected time:yield;time:yield...).", call. = FALSE)
  tt <- rdb_num(vapply(pts, `[`, character(1), 1))
  yy <- rdb_num(vapply(pts, `[`, character(1), 2))
  ss <- rdb_num(vapply(pts, function(p) if (length(p) >= 3) p[3] else NA_character_, character(1)))
  if (any(!is.finite(tt) | !is.finite(yy))) stop("The curve text contains values that are not numbers.", call. = FALSE)
  df <- data.frame(time_min = tt, yield_pct = yy)
  if (all(is.finite(ss))) df$solvent_kg <- ss
  rdb_norm_curve(df)
}

# Tab-separated text for the form's paste box (header line is skipped when parsed back).
rdb_curve_to_text <- function(curve) {
  curve <- rdb_norm_curve(curve)
  if (is.null(curve)) return("")
  f <- function(v) format(signif(v, 8), trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
  hdr <- if (!is.null(curve$solvent_kg)) "time_min\tyield_pct\tsolvent_kg" else "time_min\tyield_pct"
  body <- if (!is.null(curve$solvent_kg)) paste(f(curve$time_min), f(curve$yield_pct), f(curve$solvent_kg), sep = "\t")
          else paste(f(curve$time_min), f(curve$yield_pct), sep = "\t")
  paste(c(hdr, body), collapse = "\n")
}

# ---- Table normalisation -----------------------------------------------------------------------------
# Any run-like input (data.frame from RDS / project / CSV, or a list of run lists from JSON) -> run table
# with every column in the right type. Unknown columns are dropped.
rdb_coerce <- function(df) {
  if (is.null(df)) return(rdb_empty())
  if (!is.data.frame(df)) {
    if (is.list(df) && !is.null(df$runs)) df <- df$runs
    if (is.list(df) && length(df) && all(vapply(df, is.list, logical(1)))) df <- rdb_from_run_list(df)
    else if (is.list(df) && !length(df)) return(rdb_empty())
    else stop("The data is not a run table.", call. = FALSE)
  }
  n <- nrow(df)
  if (!n) return(rdb_empty())
  out <- vector("list", length(RDB_COLS)); names(out) <- RDB_COLS
  for (cc in RDB_COLS) {
    v <- if (cc %in% names(df)) df[[cc]] else rep(NA, n)
    if (is.list(v)) v <- vapply(v, function(z) if (length(z)) as.character(z[[1]]) else NA_character_, character(1))
    out[[cc]] <- if (cc %in% RDB_NUM_COLS) rdb_num(v) else rdb_chr(v)
  }
  out <- as.data.frame(out, stringsAsFactors = FALSE)
  d <- rdb_parse_date(out$date)
  out$date <- ifelse(is.na(d), out$date, format(d, "%Y-%m-%d"))
  pm <- match(toupper(out$process), toupper(RDB_PROCESSES))
  out$process <- ifelse(is.na(pm), out$process, RDB_PROCESSES[pm])
  fu <- match(tolower(out$flow_unit), tolower(RDB_FLOW_UNITS))
  out$flow_unit <- ifelse(is.na(fu), out$flow_unit, RDB_FLOW_UNITS[fu])
  cv <- if ("curve" %in% names(df)) df$curve else vector("list", n)
  if (!is.list(cv)) cv <- as.list(cv)
  out$curve <- lapply(cv, function(z) tryCatch(rdb_norm_curve(z), error = function(e) NULL))
  out
}

# JSON-style list of runs -> data.frame (curve kept as a list column).
rdb_from_run_list <- function(lst) {
  if (!length(lst)) return(rdb_empty())
  rows <- lapply(lst, function(r) {
    vals <- lapply(RDB_COLS, function(cc) { v <- r[[cc]]; if (is.null(v) || !length(v)) NA else v[[1]] })
    as.data.frame(stats::setNames(vals, RDB_COLS), stringsAsFactors = FALSE)
  })
  df <- do.call(rbind, rows)
  df$curve <- lapply(lst, function(r) r$curve)
  df
}

# Row-bind two run tables (base rbind does not handle the list column reliably).
rdb_bind <- function(a, b) {
  a <- rdb_coerce(a); b <- rdb_coerce(b)
  if (!nrow(a)) return(b)
  if (!nrow(b)) return(a)
  cv <- c(a$curve, b$curve)
  a$curve <- NULL; b$curve <- NULL
  out <- rbind(a, b)
  out$curve <- cv
  rownames(out) <- NULL
  out
}

# ---- Validation --------------------------------------------------------------------------------------
# One run (one-row run table or named list) -> character vector of problems (empty = valid).
rdb_validate <- function(run, tr = function(x) x) {
  if (is.data.frame(run)) run <- as.list(run[1, , drop = FALSE])
  g <- function(k) { v <- run[[k]]; if (is.list(v)) v <- unlist(v); if (!length(v)) NA else v[[1]] }
  lab <- function(k) tr(RDB_LABELS[[k]])
  e <- character(0)
  dt <- g("date")
  if (is.na(dt) || !nzchar(trimws(as.character(dt)))) e <- c(e, sprintf(tr("%s is required."), lab("date")))
  else if (is.na(rdb_parse_date(dt))) e <- c(e, sprintf(tr("%s must be a valid date (YYYY-MM-DD)."), lab("date")))
  rm <- rdb_chr(g("raw_material"))
  if (is.na(rm)) e <- c(e, sprintf(tr("%s is required."), lab("raw_material")))
  pr <- rdb_chr(g("process"))
  if (is.na(pr)) e <- c(e, sprintf(tr("%s is required."), lab("process")))
  else if (!toupper(pr) %in% toupper(RDB_PROCESSES))
    e <- c(e, sprintf(tr("%s must be one of: %s."), lab("process"), paste(RDB_PROCESSES, collapse = ", ")))
  fmt <- function(x) format(x, scientific = FALSE, big.mark = "", trim = TRUE)
  for (k in names(RDB_RANGES)) {
    raw <- g(k)
    v <- rdb_num(raw)
    empty <- is.na(raw) || !nzchar(trimws(as.character(raw)))
    if (empty) {
      if (k %in% RDB_REQUIRED) e <- c(e, sprintf(tr("%s is required."), lab(k)))
      next
    }
    rg <- RDB_RANGES[[k]]
    if (!is.finite(v) || v < rg[1] || v > rg[2])
      e <- c(e, sprintf(tr("%s must be a number between %s and %s."), lab(k), fmt(rg[1]), fmt(rg[2])))
    else if (k == "mass_loaded_g" && v <= 0) e <- c(e, sprintf(tr("%s must be greater than 0."), lab(k)))
  }
  fu <- rdb_chr(g("flow_unit"))
  if (!is.na(fu) && !tolower(fu) %in% tolower(RDB_FLOW_UNITS))
    e <- c(e, sprintf(tr("%s must be one of: %s."), lab("flow_unit"), paste(RDB_FLOW_UNITS, collapse = ", ")))
  if (is.finite(rdb_num(g("flow"))) && is.na(fu))
    e <- c(e, sprintf(tr("%s is required when a flow is given."), lab("flow_unit")))
  cvv <- run$curve
  if (is.list(cvv) && !is.data.frame(cvv) && length(cvv) == 1 && (is.data.frame(cvv[[1]]) || is.null(cvv[[1]]))) cvv <- cvv[[1]]
  cv <- tryCatch(rdb_norm_curve(cvv), error = function(err) structure(conditionMessage(err), class = "rdb_err"))
  if (inherits(cv, "rdb_err")) e <- c(e, tr(unclass(cv))) else e <- c(e, rdb_curve_check(cv, tr))
  e
}

# ---- Derived quantities ------------------------------------------------------------------------------
# Total solvent per run (kg): last cumulative solvent value of the curve, else flow x time. Volumetric flows
# are converted only for SWE (water, 1 kg/L); for SFE / Other a volumetric flow gives NA (density unknown).
rdb_flow_kg_min <- function(flow, unit, process) {
  f <- rdb_num(flow); u <- as.character(unit); p <- toupper(as.character(process))
  out <- rep(NA_real_, length(f))
  out[u %in% "kg/h"] <- f[u %in% "kg/h"] / 60
  out[u %in% "g/min"] <- f[u %in% "g/min"] / 1000
  vol_ok <- p %in% "SWE"
  out[u %in% "mL/min" & vol_ok] <- f[u %in% "mL/min" & vol_ok] / 1000
  out[u %in% "L/h" & vol_ok] <- f[u %in% "L/h" & vol_ok] / 60
  out
}
rdb_solvent_kg <- function(db) {
  db <- rdb_coerce(db)
  if (!nrow(db)) return(numeric(0))
  from_curve <- vapply(db$curve, function(cv) if (!is.null(cv$solvent_kg)) max(cv$solvent_kg, na.rm = TRUE) else NA_real_, numeric(1))
  from_flow <- rdb_flow_kg_min(db$flow, db$flow_unit, db$process) * db$extraction_time_min
  ifelse(is.finite(from_curve), from_curve, from_flow)
}
rdb_sf_ratio <- function(db) {
  db <- rdb_coerce(db)
  if (!nrow(db)) return(numeric(0))
  sf <- rdb_solvent_kg(db) / (db$mass_loaded_g / 1000)
  ifelse(is.finite(sf), sf, NA_real_)
}
# S/F along one run's curve (NULL when unknown).
rdb_curve_sf <- function(run) {
  cv <- run$curve[[1]]; m <- run$mass_loaded_g[1] / 1000
  if (is.null(cv) || !isTRUE(m > 0)) return(NULL)
  if (!is.null(cv$solvent_kg)) return(cv$solvent_kg / m)
  r <- rdb_flow_kg_min(run$flow[1], run$flow_unit[1], run$process[1])
  if (!isTRUE(is.finite(r))) return(NULL)
  cv$time_min * r / m
}

# ---- Display units -----------------------------------------------------------------------------------
# The database (and its CSV / JSON files) always hold pressure_bar / temperature_c in bar / degC. The module
# shows them in the preferred units (utils/units.R, kin_u_* in utils/kinetic_helpers.R; identity when those are
# not loaded, e.g. in the pure-helper tests).
.rdb_PT <- c(pressure_bar = "P", temperature_c = "T")
.rdb_uo <- function(x, q) if (exists("u_out", mode = "function")) u_out(x, q) else x
.rdb_ul <- function(q) if (exists("u_lab", mode = "function")) u_lab(q) else c(P = "bar", T = "°C")[[q]]
.rdb_relab <- function(x) if (exists("kin_u_relabel", mode = "function")) kin_u_relabel(x) else x
# Field label with the displayed unit for pressure / temperature
rdb_lab <- function(k, tr = function(x) x) { l <- tr(RDB_LABELS[[k]]); if (k %in% names(.rdb_PT)) .rdb_relab(l) else l }
# Pressure / temperature columns of a run table in the displayed units
rdb_units_df <- function(db) {
  for (k in intersect(names(.rdb_PT), names(db))) db[[k]] <- .rdb_uo(db[[k]], .rdb_PT[[k]])
  db
}

rdb_label <- function(run) {
  f <- function(x) if (isTRUE(is.finite(x))) format(signif(x, 4), trim = TRUE, drop0trailing = TRUE) else "?"
  sprintf("#%s %s, %s %s / %s %s", f(run$run_id[1]), rdb_na_or(run$raw_material[1], "?"),
          f(.rdb_uo(run$pressure_bar[1], "P")), .rdb_ul("P"), f(.rdb_uo(run$temperature_c[1], "T")), .rdb_ul("T"))
}
rdb_na_or <- function(a, b) if (is.null(a) || !length(a) || is.na(a[1])) b else a

# ---- Edits -------------------------------------------------------------------------------------------
rdb_next_id <- function(db) {
  ids <- suppressWarnings(as.numeric(db$run_id))
  if (!length(ids) || all(!is.finite(ids))) 1 else max(ids, na.rm = TRUE) + 1
}

# Insert or update one run (matched on uid). New runs get a run_id (their own when free), uid and created.
rdb_upsert <- function(db, run) {
  db <- rdb_coerce(db); run <- rdb_coerce(run)[1, , drop = FALSE]
  now <- rdb_now()
  hit <- if (!is.na(run$uid)) match(run$uid, db$uid) else NA_integer_
  if (!is.na(hit)) {
    run$run_id <- db$run_id[hit]
    run$created <- rdb_na_or(db$created[hit], now)
    run$modified <- now
    cv <- run$curve
    db[hit, setdiff(names(db), "curve")] <- run[1, setdiff(names(run), "curve")]
    db$curve[hit] <- cv
    return(list(db = db, uid = run$uid, action = "updated"))
  }
  if (is.na(run$uid)) run$uid <- rdb_new_uid()
  if (!is.finite(run$run_id) || run$run_id %in% db$run_id) run$run_id <- rdb_next_id(db)
  if (is.na(run$created)) run$created <- now
  run$modified <- now
  list(db = rdb_bind(db, run), uid = run$uid, action = "added")
}

# Merge imported runs: same uid -> update, otherwise add. Rows failing validation are skipped and reported
# (`rows` = the source row numbers of `new` for those messages, e.g. after unreadable CSV rows were dropped).
rdb_merge <- function(db, new, tr = function(x) x, rows = NULL) {
  db <- rdb_coerce(db); new <- rdb_coerce(new)
  if (length(rows) != nrow(new)) rows <- seq_len(nrow(new))
  added <- 0L; updated <- 0L; errors <- character(0)
  for (i in seq_len(nrow(new))) {
    r <- new[i, , drop = FALSE]
    e <- rdb_validate(r, tr)
    if (length(e)) { errors <- c(errors, sprintf(tr("Row %d: %s"), rows[i], paste(e, collapse = " "))); next }
    res <- rdb_upsert(db, r)
    db <- res$db
    if (res$action == "added") added <- added + 1L else updated <- updated + 1L
  }
  list(db = db, added = added, updated = updated, errors = errors)
}

rdb_delete <- function(db, uids) {
  db <- rdb_coerce(db)
  keep <- !(db$uid %in% uids)
  out <- db[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Copy of a run as a new, unsaved run (new uid / run_id assigned on save; dated today).
rdb_duplicate <- function(run) {
  run <- rdb_coerce(run)[1, , drop = FALSE]
  run$uid <- NA_character_; run$run_id <- NA_real_; run$created <- NA_character_; run$modified <- NA_character_
  run$date <- format(Sys.Date(), "%Y-%m-%d")
  run
}

# ---- CSV / JSON --------------------------------------------------------------------------------------
# Flat table with the exact CSV column names; the curve becomes the compact "t:y[:s];..." string.
rdb_to_csv_df <- function(db) {
  db <- rdb_coerce(db)
  out <- db[, RDB_COLS, drop = FALSE]
  out$curve <- vapply(db$curve, rdb_curve_to_string, character(1))
  out
}

# Import template: the exact columns + one example row (replace it with your own runs).
rdb_template_df <- function() {
  ex <- data.frame(
    run_id = NA, uid = NA, date = format(Sys.Date(), "%Y-%m-%d"), operator = "A. Operator",
    raw_material = "Rosemary leaves", lot = "RM-2026-001", part_used = "leaves", particle_size_mm = 0.5,
    moisture_pct = 8.5, pretreatment = "dried, milled", process = "SFE", mass_loaded_g = 500,
    pressure_bar = 300, temperature_c = 45, flow = 1.2, flow_unit = "kg/h", cosolvent = "ethanol",
    cosolvent_pct = 5, extraction_time_min = 120, total_yield_pct = 6.2,
    separator_conditions = "S1: 60 bar / 40 C; S2: 45 bar / 25 C", extract_appearance = "dark green paste",
    analytical_results = "carnosic acid=12.3 %; carnosol=2.1 %", notes = "", created = NA, modified = NA,
    curve = "0:0;15:2.1;30:3.6;60:5.0;90:5.8;120:6.2", stringsAsFactors = FALSE)
  ex[, c(RDB_COLS, "curve")]
}

rdb_write_csv <- function(df, file) {
  con <- file(file, "wb"); on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)   # UTF-8 BOM so Excel shows non-ASCII text correctly
  tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
  utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con)
  invisible(file)
}

# CSV -> list(df = raw character table, unknown = unrecognised column names). Comma or semicolon separated
# (Excel in TR / RU locales writes ';' with decimal commas); a UTF-8 BOM is ignored.
rdb_read_csv <- function(path) {
  first <- readLines(path, n = 1L, warn = FALSE, encoding = "UTF-8")
  first <- sub("^﻿", "", first)
  sep <- if (length(first) && lengths(regmatches(first, gregexpr(";", first))) > lengths(regmatches(first, gregexpr(",", first)))) ";" else ","
  df <- utils::read.csv(path, sep = sep, colClasses = "character", check.names = FALSE, na.strings = c("", "NA"),
                        fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  nm <- tolower(trimws(names(df)))
  nm <- sub("^﻿", "", nm)
  names(df) <- nm
  known <- c(RDB_COLS, "curve")
  if (!any(c("raw_material", "pressure_bar") %in% nm))
    stop("This CSV does not have the Run Database columns. Download the template to see them.", call. = FALSE)
  list(df = df[, intersect(names(df), known), drop = FALSE], unknown = setdiff(nm, known))
}

# Raw character CSV table -> run table + per-row parse problems (non-numbers in numeric columns, bad curves).
rdb_from_csv_df <- function(df, tr = function(x) x) {
  errors <- character(0); bad <- logical(nrow(df))
  for (cc in intersect(RDB_NUM_COLS, names(df))) {
    raw <- trimws(df[[cc]]); v <- rdb_num(raw)
    nn <- which(!is.na(raw) & nzchar(raw) & !is.finite(v))
    for (i in nn) {
      errors <- c(errors, sprintf(tr("Row %d: %s"), i, sprintf(tr("'%s' in column %s is not a number."), raw[i], cc)))
      bad[i] <- TRUE
    }
  }
  curves <- vector("list", nrow(df))
  if ("curve" %in% names(df)) {
    for (i in seq_len(nrow(df))) {
      cv <- tryCatch(rdb_string_to_curve(df$curve[i]), error = function(e) structure(conditionMessage(e), class = "rdb_err"))
      if (inherits(cv, "rdb_err")) { errors <- c(errors, sprintf(tr("Row %d: %s"), i, tr(unclass(cv)))); bad[i] <- TRUE }
      else curves[i] <- list(cv)
    }
  }
  df$curve <- NULL
  runs <- rdb_coerce(df)
  if (nrow(runs)) runs$curve <- curves
  list(runs = runs[!bad, , drop = FALSE], errors = errors, rows = which(!bad), n_bad = sum(bad))
}

rdb_to_json <- function(db) {
  db <- rdb_coerce(db)
  runs <- lapply(seq_len(nrow(db)), function(i) {
    r <- lapply(RDB_COLS, function(cc) { v <- db[[cc]][i]; if (is.na(v)) NULL else v })
    names(r) <- RDB_COLS
    r <- r[!vapply(r, is.null, logical(1))]
    cv <- db$curve[[i]]
    if (!is.null(cv)) r$curve <- as.list(cv)
    r
  })
  jsonlite::toJSON(list(app = "supeRcrit", content = "run_db", format = 1L, exported = rdb_now(), runs = runs),
                   auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null", na = "null")
}
rdb_read_json <- function(path) {
  x <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  runs <- if (!is.null(x$runs)) x$runs else x
  if (!is.list(runs)) stop("This JSON file does not contain runs.", call. = FALSE)
  rdb_coerce(rdb_from_run_list(runs))
}

# ---- Persistence -------------------------------------------------------------------------------------
.rdb_pkg_fun <- function(name) {
  ns <- tryCatch(asNamespace("supeRcrit"), error = function(e) NULL)
  if (is.null(ns)) NULL else get0(name, envir = ns, inherits = FALSE)
}
rdb_write_atomic <- function(path, writer, backup = TRUE) {
  wa <- .rdb_pkg_fun(".write_atomic")
  if (is.function(wa)) return(wa(path, writer, backup = backup))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = paste0(".", basename(path), ".tmp"), tmpdir = dirname(path))
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  writer(tmp)
  if (isTRUE(backup) && file.exists(path)) file.copy(path, paste0(path, ".bak"), overwrite = TRUE)
  if (!isTRUE(suppressWarnings(file.rename(tmp, path))))
    stop(sprintf("Could not save %s: the file is in use by another program.", basename(path)), call. = FALSE)
  invisible(path)
}
# list(ok, db, from_backup, error). A missing file is an empty database; an unreadable one is ok = FALSE
# (falls back to the .bak first) so the caller never overwrites it with an empty table.
rdb_load <- function(path = rdb_file()) {
  ru <- .rdb_pkg_fun(".read_user_file")
  r <- if (is.function(ru)) ru(path, readRDS) else {
    if (!file.exists(path)) list(ok = TRUE, value = NULL, from_backup = FALSE)
    else tryCatch(list(ok = TRUE, value = readRDS(path), from_backup = FALSE), error = function(e) {
      bak <- paste0(path, ".bak")
      if (file.exists(bak)) tryCatch(list(ok = TRUE, value = readRDS(bak), from_backup = TRUE),
                                     error = function(e2) list(ok = FALSE, value = NULL, from_backup = FALSE, error = conditionMessage(e)))
      else list(ok = FALSE, value = NULL, from_backup = FALSE, error = conditionMessage(e))
    })
  }
  if (!isTRUE(r$ok)) return(list(ok = FALSE, db = rdb_empty(), from_backup = FALSE, error = r$error %||% "unreadable"))
  db <- tryCatch(rdb_coerce(r$value), error = function(e) e)
  if (inherits(db, "error")) return(list(ok = FALSE, db = rdb_empty(), from_backup = FALSE, error = conditionMessage(db)))
  list(ok = TRUE, db = db, from_backup = isTRUE(r$from_backup), error = NULL)
}
rdb_save <- function(db, path = rdb_file(), backup = TRUE) {
  db <- rdb_coerce(db)
  rdb_write_atomic(path, function(tmp) saveRDS(db, tmp), backup = backup)
  invisible(path)
}

# ---- Hand-off to the kinetic modules -----------------------------------------------------------------
# Contract read by kinetic_tws_server.R / kinetic_bic_server.R (session$userData$xfer$oec_curve).
rdb_payload <- function(run, target) {
  run <- rdb_coerce(run)[1, , drop = FALSE]
  cv <- run$curve[[1]]
  if (is.null(cv)) stop("This run has no extraction curve.", call. = FALSE)
  list(
    time_min = cv$time_min, yield_pct = cv$yield_pct,
    solvent_kg = if (!is.null(cv$solvent_kg)) cv$solvent_kg else NULL,
    meta = list(pres = run$pressure_bar, temp = run$temperature_c, mass_in = run$mass_loaded_g,
                moisture = run$moisture_pct, flow = run$flow, flow_unit = run$flow_unit,
                cosolvent = run$cosolvent, cosolvent_pct = run$cosolvent_pct,
                particle_mm = run$particle_size_mm, process = run$process, label = rdb_label(run)),
    target = target, source = "run_db", run_uid = run$uid, stamp = Sys.time())
}

# ---- Display + plots ---------------------------------------------------------------------------------
# Table shown in the module (same row order as db, so DT row indices index db directly).
rdb_display_df <- function(db, tr = function(x) x) {
  db <- rdb_coerce(db)
  shown <- c("run_id", "date", "operator", "raw_material", "lot", "part_used", "particle_size_mm", "moisture_pct",
             "pretreatment", "process", "mass_loaded_g", "pressure_bar", "temperature_c", "flow", "flow_unit",
             "cosolvent", "cosolvent_pct", "extraction_time_min", "total_yield_pct")
  out <- db[, shown, drop = FALSE]
  out$sf_ratio <- signif(rdb_sf_ratio(db), 4)
  out$curve <- vapply(db$curve, function(cv) if (is.null(cv)) "" else sprintf(tr("%d pts"), nrow(cv)), character(1))
  out <- cbind(out, db[, c("separator_conditions", "extract_appearance", "analytical_results", "notes"), drop = FALSE])
  out$process <- factor(out$process, levels = unique(c(RDB_PROCESSES, stats::na.omit(out$process))))
  out$raw_material <- factor(out$raw_material)
  out$run_id <- as.integer(out$run_id)
  out <- rdb_units_df(out)
  names(out) <- vapply(names(out), function(k) rdb_lab(k, tr), character(1))
  out
}

# ggplot versions for the PDF report.
rdb_curves_ggplot <- function(db, tr = function(x) x, max_runs = 12L) {
  db <- rdb_coerce(db)
  has <- which(!vapply(db$curve, is.null, logical(1)))
  if (!length(has)) return(NULL)
  has <- utils::head(has, max_runs)
  d <- do.call(rbind, lapply(has, function(i) data.frame(time = db$curve[[i]]$time_min, yield = db$curve[[i]]$yield_pct,
                                                         run = rdb_label(db[i, , drop = FALSE]))))
  ggplot2::ggplot(d, ggplot2::aes(x = .data$time, y = .data$yield, colour = .data$run)) +
    ggplot2::geom_line() + ggplot2::geom_point(size = 1.4) +
    ggplot2::labs(x = tr("Time (min)"), y = tr("Yield (%)"), colour = NULL, title = tr("Extraction curves")) +
    ggplot2::theme_bw(base_size = 9) + ggplot2::theme(legend.position = "bottom") +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 2))
}
rdb_scatter_ggplot <- function(db, x = "pressure_bar", tr = function(x) x) {
  db <- rdb_coerce(db)
  xv <- if (x == "sf_ratio") rdb_sf_ratio(db) else rdb_units_df(db)[[x]]
  d <- data.frame(x = xv, y = db$total_yield_pct, grp = db$raw_material)
  d$grp[is.na(d$grp)] <- "?"
  d <- d[is.finite(d$x) & is.finite(d$y), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  ggplot2::ggplot(d, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$grp)) +
    ggplot2::geom_point(size = 2) +
    ggplot2::labs(x = rdb_lab(x, tr), y = tr("Total Yield (%)"), colour = tr("Raw Material"),
                  title = sprintf(tr("Yield vs %s"), rdb_lab(x, tr))) +
    ggplot2::theme_bw(base_size = 9) + ggplot2::theme(legend.position = "bottom")
}

# Text for the empty plotly placeholders.
rdb_plotly_msg <- function(msg) {
  p <- plotly::plotly_empty(type = "scatter", mode = "markers")
  p <- plotly::layout(p, annotations = list(list(text = msg, showarrow = FALSE, xref = "paper", yref = "paper",
                                                 x = 0.5, y = 0.5, font = list(color = "#888", size = 13))))
  plotly::config(p, displaylogo = FALSE)
}


# ---- 2. Module server --------------------------------------------------------------------------------
run_db_server <- function(input, output, session, defaults, i18n, tablang) {

  ns <- session$ns
  i18n_r <- reactive({
    i18n
  })
  tr <- function(x) i18n_r()$t(x)
  defaults <- defaults %||% list()
  # Display units: the form's pressure / temperature are shown in the preferred units and read back to bar / degC
  ust <- kin_u_tracker()

  # ---- State -------------------------------------------------------------------------------------
  # mode "disk": the user's database (edits are saved to disk at once).
  # mode "project": runs restored from an opened project file; kept in memory until the user saves them
  #                 into the database or goes back to it (the on-disk file is never overwritten meanwhile).
  db_path <- rdb_file()
  ld <- rdb_load(db_path)
  rv <- reactiveValues(db = ld$db, mode = "disk", from_backup = ld$from_backup,
                       load_error = if (isTRUE(ld$ok)) NULL else ld$error,
                       keep_uids = character(0), form_mode = "add", form_uid = NA_character_,
                       form_errors = character(0), form_curve_text = "")
  if (!isTRUE(ld$ok)) {
    showNotification(paste(tr("Your run database could not be read, so changes will not be saved:"), ld$error),
                     type = "error", duration = NULL)
  } else if (isTRUE(ld$from_backup)) {
    showNotification(tr("The run database file was damaged; the runs were recovered from its backup."),
                     type = "warning", duration = 10)
  }

  # Replace the database (and persist it in disk mode). keep = uids to keep selected after the re-render.
  commit <- function(newdb, keep = character(0)) {
    newdb <- rdb_coerce(newdb)
    rv$keep_uids <- keep
    if (identical(isolate(rv$mode), "disk")) {
      if (!is.null(isolate(rv$load_error))) {
        showNotification(tr("The change is shown but was not saved, because the run database file could not be read."),
                         type = "warning", duration = 8)
      } else {
        ok <- tryCatch({ rdb_save(newdb, db_path, backup = !isTRUE(isolate(rv$from_backup))); TRUE },
                       error = function(e) { showNotification(paste(tr("Could not save the run database:"), conditionMessage(e)),
                                                              type = "error", duration = 10); FALSE })
        if (ok) rv$from_backup <- FALSE
      }
    }
    rv$db <- newdb
    invisible(newdb)
  }

  # ---- Selection / scope ------------------------------------------------------------------------
  n_runs <- reactive(nrow(rv$db))
  sel_idx <- reactive({
    s <- input$runs_table_rows_selected
    s <- s[!is.na(s) & s >= 1 & s <= n_runs()]
    as.integer(s)
  })
  filt_idx <- reactive({
    a <- input$runs_table_rows_all
    if (is.null(a)) return(seq_len(n_runs()))
    a <- a[!is.na(a) & a >= 1 & a <= n_runs()]
    as.integer(a)
  })
  single_run <- reactive({
    s <- sel_idx()
    if (length(s) != 1) return(NULL)
    rv$db[s, , drop = FALSE]
  })
  scope_idx <- function() {
    sc <- isolate(input$export_scope) %||% defaults$export_scope %||% "filtered"
    idx <- switch(sc, selected = isolate(sel_idx()), all = seq_len(isolate(n_runs())), isolate(filt_idx()))
    if (sc == "selected" && !length(idx)) idx <- isolate(filt_idx())
    idx
  }

  output$has_runs <- reactive(n_runs() > 0)
  outputOptions(output, "has_runs", suspendWhenHidden = FALSE)

  output$db_status <- renderText({
    sprintf(tr("%d runs, %d shown, %d selected"), n_runs(), length(filt_idx()), length(sel_idx()))
  })

  output$run_db_HELP <- renderUI({
    create_help_modal(i18n_r, "run_db_help_en")
  })

  # ---- Selectors (server-rendered so choice names are translated strings) ----------------------
  output$export_scope_ui <- renderUI({
    radioButtons(ns("export_scope"),
      tags$span(i18n_r()$t("Export / report scope"),
        input_help(i18n_r()$t("Which runs the CSV, JSON and PDF exports contain: the selected rows, the rows that pass the table filters, or the whole database."),
                   title = i18n_r()$t("Export / report scope"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(c("selected", "filtered", "all"),
                         c(i18n_r()$t("Selected runs"), i18n_r()$t("Filtered runs"), i18n_r()$t("All runs"))),
      selected = isolate(input$export_scope) %||% defaults$export_scope %||% "filtered", inline = TRUE)
  })
  outputOptions(output, "export_scope_ui", suspendWhenHidden = FALSE)

  output$sum_x_ui <- renderUI({
    selectInput(ns("sum_x"), i18n_r()$t("Yield plotted against"),
      choices = setNames(c("pressure_bar", "temperature_c", "sf_ratio"),
                         c(kin_u_relabel(i18n_r()$t("Pressure (bar)")), kin_u_relabel(i18n_r()$t("Temperature (°C)")),
                           i18n_r()$t("S/F (kg/kg)"))),
      selected = isolate(input$sum_x) %||% defaults$sum_x %||% "pressure_bar")
  })
  outputOptions(output, "sum_x_ui", suspendWhenHidden = FALSE)
  output$sum_color_ui <- renderUI({
    selectInput(ns("sum_color"), i18n_r()$t("Colour by"),
      choices = setNames(c("raw_material", "process", "operator", "lot"),
                         c(i18n_r()$t("Raw Material"), i18n_r()$t("Process"), i18n_r()$t("Operator"), i18n_r()$t("Lot / Batch"))),
      selected = isolate(input$sum_color) %||% defaults$sum_color %||% "raw_material")
  })
  outputOptions(output, "sum_color_ui", suspendWhenHidden = FALSE)
  output$curve_x_ui <- renderUI({
    selectInput(ns("curve_x"),
      tags$span(i18n_r()$t("Curve x-axis"),
        input_help(i18n_r()$t("S/F (kg solvent per kg raw material) needs either a cumulative solvent column in the curve or a mass flow (kg/h, g/min); volumetric flows are converted only for SWE (water, 1 kg/L)."),
                   title = i18n_r()$t("Curve x-axis"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(c("time", "sf"), c(i18n_r()$t("Time (min)"), i18n_r()$t("S/F (kg/kg)"))),
      selected = isolate(input$curve_x) %||% defaults$curve_x %||% "time")
  })
  outputOptions(output, "curve_x_ui", suspendWhenHidden = FALSE)

  # ---- Run table --------------------------------------------------------------------------------
  output$runs_table <- DT::renderDT({
    db <- rv$db
    d <- rdb_display_df(db, tr)
    keep <- isolate(rv$keep_uids)
    sel <- which(db$uid %in% keep)
    text_cols <- which(names(d) %in% vapply(c("separator_conditions", "extract_appearance", "analytical_results", "notes", "pretreatment"),
                                            function(k) tr(RDB_LABELS[[k]]), character(1))) - 1L
    DT::datatable(d, rownames = FALSE, filter = "top", selection = list(mode = "multiple", selected = sel),
      class = "display compact nowrap",
      options = list(pageLength = 10, lengthMenu = c(10, 25, 50, 100), scrollX = TRUE, dom = "lfrtip",
                     order = list(list(0L, "desc")), language = tablang(),
                     columnDefs = list(list(targets = as.integer(text_cols), className = "rdb-ellip"))))
  }, server = TRUE)

  # Buttons that need a selection.
  observe({
    s <- sel_idx(); one <- length(s) == 1
    has_curve <- one && !is.null(rv$db$curve[[s]])
    for (b in c("edit_run", "dup_run")) if (one) shinyjs::enable(b) else shinyjs::disable(b)
    if (length(s)) shinyjs::enable("delete_run") else shinyjs::disable("delete_run")
    for (b in c("send_tws", "send_bic")) if (has_curve) shinyjs::enable(b) else shinyjs::disable(b)
  })

  # ---- Selected-run detail + curve -------------------------------------------------------------
  output$run_detail <- renderUI({
    s <- sel_idx()
    if (!length(s))
      return(div(style = "color: #888; padding: 10px 0;", icon("info-circle"), " ",
                 i18n_r()$t("Select a run in the table to see its details and curve.")))
    if (length(s) > 1)
      return(div(style = "color: #888; padding: 10px 0;", icon("info-circle"), " ",
                 sprintf(i18n_r()$t("%d runs selected. Select a single run to edit it or send its curve."), length(s))))
    run <- rv$db[s, , drop = FALSE]
    f <- function(k) {
      v <- if (k == "sf_ratio") signif(rdb_sf_ratio(run), 4) else run[[k]][1]
      if (is.null(v) || is.na(v) || (is.character(v) && !nzchar(v))) return(NULL)
      if (k == "flow" && !is.na(run$flow_unit[1])) v <- paste(v, run$flow_unit[1])
      if (k %in% names(.rdb_PT) && !kin_u_is_default()) v <- signif(u_out(v, .rdb_PT[[k]]), 6)   # displayed units
      list(tags$dt(rdb_lab(k, i18n_r()$t)), tags$dd(as.character(v)))
    }
    keys <- c("date", "operator", "raw_material", "lot", "part_used", "particle_size_mm", "moisture_pct", "pretreatment",
              "process", "mass_loaded_g", "pressure_bar", "temperature_c", "flow", "cosolvent", "cosolvent_pct",
              "extraction_time_min", "total_yield_pct", "sf_ratio", "separator_conditions", "extract_appearance",
              "analytical_results", "notes", "created", "modified")
    tagList(
      tags$h4(style = "margin-top: 0;", rdb_label(run)),
      tags$dl(class = "dl-horizontal rdb-detail", style = "font-size: 12px; margin-bottom: 0;",
              do.call(tagList, unlist(lapply(keys, f), recursive = FALSE)))
    )
  })

  output$run_curve_plot <- plotly::renderPlotly({
    run <- single_run()
    if (is.null(run) || is.null(run$curve[[1]])) return(rdb_plotly_msg(i18n_r()$t("No extraction curve for the selection.")))
    cv <- run$curve[[1]]
    p <- plotly::plot_ly(cv, x = ~time_min, y = ~yield_pct, type = "scatter", mode = "lines+markers",
                         name = i18n_r()$t("Yield (%)"))
    p <- plotly::layout(p, title = list(text = rdb_label(run), font = list(size = 13)),
                        xaxis = list(title = i18n_r()$t("Time (min)")), yaxis = list(title = i18n_r()$t("Yield (%)")),
                        showlegend = FALSE)
    plotly::config(p, displaylogo = FALSE)
  })

  # ---- Summary plots ----------------------------------------------------------------------------
  output$yield_scatter <- plotly::renderPlotly({
    db <- rv$db[filt_idx(), , drop = FALSE]
    xk <- input$sum_x %||% "pressure_bar"; ck <- input$sum_color %||% "raw_material"
    xv <- if (xk == "sf_ratio") rdb_sf_ratio(db) else rdb_units_df(db)[[xk]]
    grp <- as.character(db[[ck]]); grp[is.na(grp)] <- "?"
    d <- data.frame(x = xv, y = db$total_yield_pct, grp = grp,
                    txt = sprintf("%s<br>%s: %s<br>%s: %s", vapply(seq_len(nrow(db)), function(i) rdb_label(db[i, , drop = FALSE]), character(1)),
                                  i18n_r()$t("Lot / Batch"), ifelse(is.na(db$lot), "", db$lot), i18n_r()$t("Date"), db$date),
                    stringsAsFactors = FALSE)
    d <- d[is.finite(d$x) & is.finite(d$y), , drop = FALSE]
    if (!nrow(d)) return(rdb_plotly_msg(i18n_r()$t("No runs with a total yield and this variable.")))
    p <- plotly::plot_ly(d, x = ~x, y = ~y, color = ~grp, type = "scatter", mode = "markers", text = ~txt,
                         hoverinfo = "text", marker = list(size = 10, opacity = 0.85))
    p <- plotly::layout(p, xaxis = list(title = rdb_lab(xk, i18n_r()$t)), yaxis = list(title = i18n_r()$t("Total Yield (%)")),
                        legend = list(orientation = "h", y = -0.2))
    plotly::config(p, displaylogo = FALSE)
  })

  output$curve_overlay <- plotly::renderPlotly({
    s <- sel_idx()
    db <- rv$db
    s <- s[!vapply(db$curve[s], is.null, logical(1))]
    if (!length(s)) return(rdb_plotly_msg(i18n_r()$t("Select runs with curves in the Run Table to overlay them.")))
    use_sf <- identical(input$curve_x %||% "time", "sf")
    p <- plotly::plot_ly()
    skipped <- 0L
    for (i in s) {
      run <- db[i, , drop = FALSE]; cv <- run$curve[[1]]
      x <- if (use_sf) rdb_curve_sf(run) else cv$time_min
      if (is.null(x)) { skipped <- skipped + 1L; next }
      p <- plotly::add_trace(p, x = x, y = cv$yield_pct, type = "scatter", mode = "lines+markers", name = rdb_label(run))
    }
    if (skipped == length(s)) return(rdb_plotly_msg(i18n_r()$t("S/F is not available for the selected runs.")))
    p <- plotly::layout(p, xaxis = list(title = if (use_sf) i18n_r()$t("S/F (kg/kg)") else i18n_r()$t("Time (min)")),
                        yaxis = list(title = i18n_r()$t("Yield (%)")), legend = list(orientation = "h", y = -0.2))
    plotly::config(p, displaylogo = FALSE)
  })

  # ---- Add / Edit / Duplicate form --------------------------------------------------------------
  num_or_na <- function(v) { v <- suppressWarnings(as.numeric(v)); if (length(v) && is.finite(v[1])) v[1] else NA }
  chr_or_empty <- function(v) if (is.null(v) || !length(v) || is.na(v[1])) "" else as.character(v[1])

  show_form <- function(run, mode, title) {
    rv$form_mode <- mode
    rv$form_uid <- if (mode == "edit") run$uid[1] else NA_character_
    rv$form_errors <- character(0)
    rv$form_curve_text <- rdb_curve_to_text(run$curve[[1]])
    lbl <- function(k, req = FALSE) paste0(rdb_lab(k, i18n_r()$t), if (req) " *" else "")
    txt <- function(k, req = FALSE) textInput(ns(paste0("f_", k)), lbl(k, req), value = chr_or_empty(run[[k]]))
    num <- function(k, req = FALSE, step = "any") {
      rg <- RDB_RANGES[[k]]; val <- num_or_na(run[[k]])
      if (k %in% names(.rdb_PT)) {   # pressure / temperature in the displayed units (read back in save_form)
        q <- .rdb_PT[[k]]
        val <- kin_u_record(ust, paste0("f_", k), q, val)
        if (!kin_u_is_default()) rg <- signif(u_out(rg, q), 6)
      }
      numericInput(ns(paste0("f_", k)), lbl(k, req), value = val, min = rg[1], max = rg[2], step = step)
    }
    dval <- rdb_parse_date(run$date[1]); if (is.na(dval)) dval <- Sys.Date()
    proc <- rdb_na_or(run$process[1], defaults$form_process %||% "SFE")
    fu <- rdb_na_or(run$flow_unit[1], defaults$form_flow_unit %||% "kg/h")
    showModal(modalDialog(
      title = title, size = "l", easyClose = FALSE,
      tags$p(class = "text-muted", style = "font-size: 12px; margin-top: -5px;",
             i18n_r()$t("Fields marked * are required. Yields are percent of the raw material as loaded.")),
      fluidRow(
        column(3, dateInput(ns("f_date"), lbl("date", TRUE), value = dval, format = "yyyy-mm-dd")),
        column(3, txt("operator")),
        column(3, txt("raw_material", TRUE)),
        column(3, txt("lot"))
      ),
      fluidRow(
        column(3, txt("part_used")),
        column(3, num("particle_size_mm")),
        column(3, num("moisture_pct")),
        column(3, txt("pretreatment"))
      ),
      fluidRow(
        column(3, selectInput(ns("f_process"), lbl("process", TRUE),
                              choices = setNames(RDB_PROCESSES, c(i18n_r()$t("SFE (supercritical CO2)"), i18n_r()$t("SWE (subcritical water)"), i18n_r()$t("Other"))),
                              selected = proc)),
        column(3, num("mass_loaded_g", TRUE)),
        column(3, num("pressure_bar", TRUE)),
        column(3, num("temperature_c", TRUE))
      ),
      fluidRow(
        column(3, num("flow")),
        column(3, selectInput(ns("f_flow_unit"), lbl("flow_unit"), choices = setNames(RDB_FLOW_UNITS, vapply(RDB_FLOW_UNITS, tr, character(1))),
                              selected = fu)),
        column(3, txt("cosolvent")),
        column(3, num("cosolvent_pct"))
      ),
      fluidRow(
        column(3, num("extraction_time_min")),
        column(3, num("total_yield_pct")),
        column(3, txt("separator_conditions")),
        column(3, txt("extract_appearance"))
      ),
      fluidRow(
        column(6, textAreaInput(ns("f_analytical_results"),
          tags$span(lbl("analytical_results"),
            input_help(i18n_r()$t("Free text, one result per line or separated by ';', e.g. carnosic acid=12.3 %"),
                       title = i18n_r()$t("Analytical Results"), buttonLabel = i18n_r()$t("OK"))),
          value = chr_or_empty(run$analytical_results), rows = 3, width = "100%")),
        column(6, textAreaInput(ns("f_notes"), lbl("notes"), value = chr_or_empty(run$notes), rows = 3, width = "100%"))
      ),
      tags$hr(style = "margin: 6px 0 10px 0;"),
      fluidRow(
        column(6,
          textAreaInput(ns("f_curve_text"),
            tags$span(i18n_r()$t("Extraction curve (optional)"),
              input_help(i18n_r()$t("Paste two or three columns from Excel: time (min), cumulative yield (% of raw material as loaded) and optionally cumulative solvent (kg). A header line is ignored. Or upload a CSV file with the same columns."),
                         title = i18n_r()$t("Extraction curve"), buttonLabel = i18n_r()$t("OK"))),
            value = isolate(rv$form_curve_text), rows = 7, width = "100%",
            placeholder = "time_min\tyield_pct\tsolvent_kg"),
          fileInput(ns("f_curve_file"), NULL, accept = c(".csv", ".txt", "text/csv", "text/plain"),
                    buttonLabel = i18n_r()$t("Browse"), placeholder = i18n_r()$t("Curve CSV file")),
          uiOutput(ns("f_curve_status"))
        ),
        column(6, plotly::plotlyOutput(ns("f_curve_preview"), height = "230px"))
      ),
      uiOutput(ns("form_errors_ui")),
      footer = tagList(
        modalButton(i18n_r()$t("Cancel")),
        actionButton(ns("form_save"), i18n_r()$t("Save Run"), icon = icon("save"), class = "btn btn-primary", style = "color: white;")
      )
    ))
  }

  observeEvent(input$add_run, {
    run <- rdb_coerce(data.frame(date = format(Sys.Date(), "%Y-%m-%d"), process = defaults$form_process %||% "SFE",
                                 flow_unit = defaults$form_flow_unit %||% "kg/h",
                                 pressure_bar = defaults$form_pressure_bar %||% NA, temperature_c = defaults$form_temperature_c %||% NA,
                                 mass_loaded_g = defaults$form_mass_loaded_g %||% NA, stringsAsFactors = FALSE))
    show_form(run, "add", i18n_r()$t("Add Run"))
  })
  observeEvent(input$edit_run, {
    run <- single_run()
    if (is.null(run)) { showNotification(i18n_r()$t("Select a single run first."), type = "warning"); return() }
    show_form(run, "edit", sprintf(i18n_r()$t("Edit Run #%s"), run$run_id))
  })
  observeEvent(input$dup_run, {
    run <- single_run()
    if (is.null(run)) { showNotification(i18n_r()$t("Select a single run first."), type = "warning"); return() }
    show_form(rdb_duplicate(run), "add", sprintf(i18n_r()$t("Duplicate of Run #%s"), run$run_id))
  })

  # Curve typed / pasted in the form (or loaded from a file into the same box).
  form_curve <- reactive({
    txt <- input$f_curve_text %||% rv$form_curve_text
    res <- tryCatch(list(curve = rdb_parse_curve_text(txt), error = character(0)),
                    error = function(e) list(curve = NULL, error = tr(conditionMessage(e))))
    if (!length(res$error)) res$error <- rdb_curve_check(res$curve, tr)
    res
  })
  observeEvent(input$f_curve_file, {
    f <- input$f_curve_file; req(f$datapath)
    cv <- tryCatch(rdb_read_curve_file(f$datapath), error = function(e) e)
    if (inherits(cv, "error") || is.null(cv)) {
      showNotification(paste(i18n_r()$t("The curve file could not be read:"), if (inherits(cv, "error")) conditionMessage(cv) else ""),
                       type = "error")
      return()
    }
    rv$form_curve_text <- rdb_curve_to_text(cv)
    updateTextAreaInput(session, "f_curve_text", value = rv$form_curve_text)
  })
  output$f_curve_status <- renderUI({
    fc <- form_curve()
    if (length(fc$error)) return(div(style = "color: #c62828; font-size: 12px;", icon("exclamation-triangle"), " ", paste(fc$error, collapse = " ")))
    if (is.null(fc$curve)) return(div(style = "color: #888; font-size: 12px;", i18n_r()$t("No curve entered.")))
    div(style = "color: #2e7d32; font-size: 12px;", icon("check"), " ",
        sprintf(i18n_r()$t("%d points up to %s min, final yield %s %%"), nrow(fc$curve),
                format(max(fc$curve$time_min), drop0trailing = TRUE), format(signif(utils::tail(fc$curve$yield_pct, 1), 4))),
        if (!is.null(fc$curve$solvent_kg)) tagList(tags$br(), i18n_r()$t("with cumulative solvent (kg)")))
  })
  output$f_curve_preview <- plotly::renderPlotly({
    fc <- form_curve()
    if (is.null(fc$curve)) return(rdb_plotly_msg(i18n_r()$t("Curve preview")))
    p <- plotly::plot_ly(fc$curve, x = ~time_min, y = ~yield_pct, type = "scatter", mode = "lines+markers")
    p <- plotly::layout(p, xaxis = list(title = i18n_r()$t("Time (min)")), yaxis = list(title = i18n_r()$t("Yield (%)")),
                        margin = list(t = 10), showlegend = FALSE)
    plotly::config(p, displayModeBar = FALSE)
  })
  output$form_errors_ui <- renderUI({
    e <- rv$form_errors
    if (!length(e)) return(NULL)
    div(class = "alert alert-danger", style = "margin: 10px 0 0 0; padding: 8px 12px; font-size: 12px;",
        tags$strong(i18n_r()$t("Please correct:")), tags$ul(style = "margin-bottom: 0;", lapply(e, tags$li)))
  })

  collect_form <- function() {
    g <- function(k) input[[paste0("f_", k)]]
    vals <- list()
    for (k in setdiff(RDB_COLS, c("run_id", "uid", "created", "modified"))) {
      v <- g(k)
      if (k %in% names(.rdb_PT) && !is.null(v) && length(v)) v <- kin_u_read(ust, paste0("f_", k), .rdb_PT[[k]], v)   # -> bar / degC
      vals[[k]] <- if (is.null(v) || !length(v)) NA else if (inherits(v, "Date")) format(v, "%Y-%m-%d") else v[[1]]
    }
    # Unit only matters with a flow; keep it, validation complains only if a flow has none.
    run <- rdb_coerce(as.data.frame(vals, stringsAsFactors = FALSE))
    run$uid <- if (identical(rv$form_mode, "edit")) rv$form_uid else NA_character_
    run
  }

  observeEvent(input$form_save, {
    run <- collect_form()
    fc <- form_curve()
    run$curve <- list(fc$curve)
    errs <- unique(c(rdb_validate(run, tr), fc$error))
    if (length(errs)) { rv$form_errors <- errs; return() }
    rv$form_errors <- character(0)
    res <- rdb_upsert(rv$db, run)
    commit(res$db, keep = res$uid)
    removeModal()
    newrun <- res$db[res$db$uid == res$uid, , drop = FALSE]
    showNotification(sprintf(if (res$action == "added") i18n_r()$t("Run %s added.") else i18n_r()$t("Run %s updated."),
                             rdb_label(newrun)), type = "message")
  })

  # ---- Delete -----------------------------------------------------------------------------------
  observeEvent(input$delete_run, {
    s <- sel_idx()
    if (!length(s)) { showNotification(i18n_r()$t("Select the runs to delete first."), type = "warning"); return() }
    runs <- rv$db[s, , drop = FALSE]
    showModal(modalDialog(
      title = i18n_r()$t("Delete runs"), easyClose = TRUE,
      tags$p(sprintf(i18n_r()$t("Delete %d run(s)? This cannot be undone (the previous file is kept as run_db.rds.bak)."), length(s))),
      tags$ul(lapply(seq_len(nrow(runs)), function(i) tags$li(rdb_label(runs[i, , drop = FALSE])))),
      footer = tagList(modalButton(i18n_r()$t("Cancel")),
                       actionButton(ns("delete_confirm"), i18n_r()$t("Delete"), class = "btn btn-danger", style = "color: white;"))
    ))
  })
  observeEvent(input$delete_confirm, {
    s <- sel_idx()
    removeModal()
    if (!length(s)) return()
    uids <- rv$db$uid[s]
    commit(rdb_delete(rv$db, uids))
    showNotification(sprintf(i18n_r()$t("%d run(s) deleted."), length(uids)), type = "message")
  })

  # ---- Import -----------------------------------------------------------------------------------
  observeEvent(input$import_open, {
    showModal(modalDialog(
      title = i18n_r()$t("Import runs"), easyClose = TRUE,
      tags$p(i18n_r()$t("Import a CSV file with the template columns, or a JSON file exported from this module. Runs whose unique ID (uid) is already in the database are updated; all others are added. Rows that fail validation are skipped and listed.")),
      tags$p(class = "text-muted", style = "font-size: 12px;",
             i18n_r()$t("The curve column holds time:yield pairs separated by ';' (optionally time:yield:solvent_kg). Comma or semicolon separated files and decimal commas are accepted. Replace the example row of the template with your own runs.")),
      downloadButton(ns("download_template"), i18n_r()$t("Download CSV Template"), class = "btn btn-default btn-sm"),
      br(), br(),
      fileInput(ns("import_file"), NULL, accept = c(".csv", ".json", "text/csv", "application/json"),
                buttonLabel = i18n_r()$t("Browse"), placeholder = i18n_r()$t("CSV or JSON file")),
      footer = modalButton(i18n_r()$t("Close"))
    ))
  })
  output$download_template <- downloadHandler(
    filename = function() "supercrit_run_db_template.csv",
    content = function(file) rdb_write_csv(rdb_template_df(), file),
    contentType = "text/csv")

  import_file <- function(path, name) {
    is_json <- grepl("\\.json$", name %||% path, ignore.case = TRUE)
    parsed <- tryCatch({
      if (is_json) list(runs = rdb_read_json(path), errors = character(0), unknown = character(0), rows = NULL, n_bad = 0L)
      else { rc <- rdb_read_csv(path); r <- rdb_from_csv_df(rc$df, tr); r$unknown <- rc$unknown; r }
    }, error = function(e) e)
    if (inherits(parsed, "error")) {
      showNotification(paste(i18n_r()$t("The file could not be imported:"), tr(conditionMessage(parsed))), type = "error", duration = 10)
      return(invisible(NULL))
    }
    m <- rdb_merge(rv$db, parsed$runs, tr, rows = parsed$rows)
    errs <- c(parsed$errors, m$errors)
    if (m$added + m$updated > 0) commit(m$db)
    removeModal()
    n_skipped <- as.integer(parsed$n_bad %||% 0L) + length(m$errors)
    msg <- sprintf(i18n_r()$t("Import finished: %d added, %d updated, %d skipped."), m$added, m$updated, n_skipped)
    if (length(errs) || length(parsed$unknown)) {
      showModal(modalDialog(title = i18n_r()$t("Import report"), easyClose = TRUE,
        tags$p(msg),
        if (length(parsed$unknown)) tags$p(class = "text-muted", paste(i18n_r()$t("Ignored columns:"), paste(parsed$unknown, collapse = ", "))),
        if (length(errs)) tags$ul(style = "max-height: 300px; overflow-y: auto; font-size: 12px;", lapply(errs, tags$li)),
        footer = modalButton(i18n_r()$t("Close"))))
    } else {
      showNotification(msg, type = "message", duration = 6)
    }
    invisible(m)
  }
  observeEvent(input$import_file, {
    f <- input$import_file; req(f$datapath)
    import_file(f$datapath, f$name)
  })

  # ---- Export -----------------------------------------------------------------------------------
  scope_db <- function() rv$db[scope_idx(), , drop = FALSE]
  scope_name <- function() {
    sc <- isolate(input$export_scope) %||% "filtered"
    switch(sc, selected = tr("Selected runs"), all = tr("All runs"), tr("Filtered runs"))
  }
  output$export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_run_db"), ".csv"),
    content = function(file) rdb_write_csv(rdb_to_csv_df(isolate(scope_db())), file),
    contentType = "text/csv")
  output$export_json <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_run_db"), ".json"),
    content = function(file) writeLines(enc2utf8(as.character(rdb_to_json(isolate(scope_db())))), file, useBytes = TRUE),
    contentType = "application/json")

  # PDF report: overview table, details table, curves overlay and yield vs pressure.
  rdb_report_export <- function(db) {
    f <- function(x) ifelse(is.na(x), "", as.character(x))
    hdr <- function(keys) vapply(keys, function(k) rdb_lab(k, tr), character(1), USE.NAMES = FALSE)
    du <- rdb_units_df(db[, c("pressure_bar", "temperature_c"), drop = FALSE])   # displayed units
    ov <- data.frame(db$run_id, f(db$date), f(db$raw_material), f(db$lot), f(db$process), du$pressure_bar, du$temperature_c,
                     db$extraction_time_min, db$total_yield_pct, signif(rdb_sf_ratio(db), 4), stringsAsFactors = FALSE)
    names(ov) <- hdr(c("run_id", "date", "raw_material", "lot", "process", "pressure_bar", "temperature_c",
                       "extraction_time_min", "total_yield_pct", "sf_ratio"))
    det <- data.frame(db$run_id, f(db$operator), f(db$part_used), f(db$particle_size_mm), f(db$moisture_pct), f(db$pretreatment),
                      db$mass_loaded_g, ifelse(is.na(db$flow), "", paste(db$flow, f(db$flow_unit))),
                      ifelse(is.na(db$cosolvent), "", paste0(db$cosolvent, ifelse(is.na(db$cosolvent_pct), "", paste0(" ", db$cosolvent_pct, " %")))),
                      stringsAsFactors = FALSE)
    names(det) <- hdr(c("run_id", "operator", "part_used", "particle_size_mm", "moisture_pct", "pretreatment",
                        "mass_loaded_g", "flow", "cosolvent"))
    prod <- data.frame(db$run_id, f(db$separator_conditions), f(db$extract_appearance), f(db$analytical_results), f(db$notes),
                       stringsAsFactors = FALSE)
    names(prod) <- hdr(c("run_id", "separator_conditions", "extract_appearance", "analytical_results", "notes"))
    has_prod <- any(nzchar(unlist(prod[, -1, drop = FALSE])))
    n_curves <- sum(!vapply(db$curve, is.null, logical(1)))
    plots <- Filter(Negate(is.null), list(
      { g <- rdb_curves_ggplot(db, tr); if (is.null(g)) NULL else list(plot = g, title = NULL, height = 3.8) },
      { g <- rdb_scatter_ggplot(db, "pressure_bar", tr); if (is.null(g)) NULL else list(plot = g, title = NULL, height = 3.2) }))
    list(
      title = tr("Run Database — Report"),
      intro = sprintf(tr("%d extraction runs (%s)."), nrow(db), scope_name()),
      setup = list(list(label = tr("Runs"), value = as.character(nrow(db))),
                   list(label = tr("Runs with a curve"), value = as.character(n_curves)),
                   list(label = tr("Raw materials"), value = paste(sort(unique(stats::na.omit(db$raw_material))), collapse = ", "))),
      sections = c(
        list(list(title = tr("Run overview"), table = ov, digits = 4, body_size = 8.5),
             list(title = tr("Raw material and conditions"), table = det, digits = 4, body_size = 8.5)),
        if (has_prod) list(list(title = tr("Products and notes"), table = prod, digits = 4, body_size = 8.5)),
        if (length(plots)) list(list(title = tr("Plots"), plots = plots,
             paragraph = if (n_curves > 12) tr("Only the first 12 curves are drawn.") else NULL))))
  }
  # The module's PDF report (Export > PDF and the combined project report): the runs of the export scope
  write_pdf_report <- function(file) {
    logo <- if (file.exists("www/altraflora-15-min.png")) "www/altraflora-15-min.png" else NULL
    ver  <- tryCatch(paste0("supeRcrit v", as.character(utils::packageVersion("supeRcrit"))), error = function(e) "supeRcrit")
    build_module_pdf_report(rdb_report_export(isolate(scope_db())), i18n_r(), file, company = ver, logo = logo)
  }
  output$export_pdf <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_run_db_report"), ".pdf"),
    content = function(file) {
      pid <- showNotification(tr("Preparing export..."), type = "message", duration = NULL); on.exit(removeNotification(pid), add = TRUE)
      tryCatch(write_pdf_report(file),
               error = function(e) showNotification(paste(tr("Error exporting the report:"), e$message), type = "error", duration = 8))
    })
  if (exists("register_report"))
    register_report(session, id = "run_db", title = i18n$t("Run Database"),
                    fn = function(file) isolate(write_pdf_report(file)),
                    available = function() isolate(nrow(scope_db()) > 0))

  # ---- Hand-offs to the kinetic modules ---------------------------------------------------------
  send_curve <- function(target, target_label) {
    run <- single_run()
    if (is.null(run) || is.null(run$curve[[1]])) {
      showNotification(i18n_r()$t("Select a single run that has an extraction curve."), type = "warning"); return(invisible(NULL))
    }
    xfer <- session$userData$xfer
    if (is.null(xfer)) return(invisible(NULL))   # running outside the full app (no hand-off store)
    xfer$oec_curve <- rdb_payload(run, target)
    goto <- session$userData$goto_tab
    if (is.function(goto)) goto(target)
    showNotification(sprintf(i18n_r()$t("Curve of run %s sent to %s."), rdb_label(run), target_label), type = "message")
    invisible(TRUE)
  }
  observeEvent(input$send_tws, send_curve("kinetic_tws", i18n_r()$t("Two-Site Desorption")))
  observeEvent(input$send_bic, send_curve("kinetic_bic", i18n_r()$t("Broken-and-Intact Cells")))

  # ---- Project files ----------------------------------------------------------------------------
  output$project_banner <- renderUI({
    if (!identical(rv$mode, "project")) return(NULL)
    div(class = "alert alert-warning", style = "padding: 8px 12px; display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",
        icon("folder-open"),
        tags$span(style = "flex: 1;", i18n_r()$t("Showing the runs of the opened project file. Changes are kept with the project and are not saved to your run database.")),
        actionButton(ns("project_merge"), i18n_r()$t("Save into my database"), class = "btn btn-primary btn-sm", style = "color: white;"),
        actionButton(ns("project_back"), i18n_r()$t("Back to my database"), class = "btn btn-default btn-sm"))
  })
  observeEvent(input$project_merge, {
    ld <- rdb_load(db_path)
    if (!isTRUE(ld$ok)) {
      showNotification(paste(tr("Your run database could not be read, so nothing was changed:"), ld$error), type = "error", duration = 10)
      return()
    }
    m <- rdb_merge(ld$db, rv$db, tr)
    rv$mode <- "disk"; rv$load_error <- NULL; rv$from_backup <- ld$from_backup
    commit(m$db)
    showNotification(sprintf(i18n_r()$t("Import finished: %d added, %d updated, %d skipped."), m$added, m$updated, length(m$errors)),
                     type = "message", duration = 6)
  })
  observeEvent(input$project_back, {
    ld <- rdb_load(db_path)
    rv$mode <- "disk"; rv$from_backup <- ld$from_backup
    rv$load_error <- if (isTRUE(ld$ok)) NULL else ld$error
    rv$keep_uids <- character(0)
    rv$db <- ld$db
  })
  if (exists("register_project_hook")) {
    register_project_hook(session, "run_db",
      get = function() { db <- isolate(rv$db); if (nrow(db)) db else NULL },
      set = function(x) {
        db <- rdb_coerce(x)          # stops on data that is not a run table -> reported as not restored
        rv$keep_uids <- character(0)
        rv$mode <- "project"         # in memory only: the on-disk database is left untouched
        rv$db <- db
      })
  }

  invisible(NULL)
}
