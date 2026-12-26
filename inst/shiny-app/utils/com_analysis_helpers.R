# com_analysis_helpers.R

# Display-unit helpers (kin_u_*, in utils/kinetic_helpers.R, which also brings utils/units.R). The app sources
# both itself; a script or test that sources only the Cost Analysis utils gets them here.
if (!exists("kin_u_tracker", mode = "function")) {
  .com_kh_file <- local({
    d <- NULL
    for (i in rev(seq_len(sys.nframe()))) {
      of <- tryCatch(get0("ofile", envir = sys.frame(i), inherits = FALSE), error = function(e) NULL)
      if (is.character(of) && length(of) == 1) { d <- dirname(of); break }
    }
    file.path(d %||% "utils", "kinetic_helpers.R")
  })
  if (file.exists(.com_kh_file)) source(.com_kh_file, local = environment())
  rm(.com_kh_file)
}

render_roi_plot <- function(selected_simple_data, capex, results,i18n) {
  if (!is.null(selected_simple_data)) {
    num_months <- 5 * 12 # Total months for the plot

    # monthly_profit is after tax when a tax rate is set, so the gross (pre-tax) line is taken from
    # revenue minus cost of manufacturing
    monthly_profit_val <- selected_simple_data$monthly_profit
    monthly_gross_val <- selected_simple_data$sales_volume - selected_simple_data$COM
    if (!isTRUE(is.finite(monthly_gross_val))) monthly_gross_val <- monthly_profit_val

    # Create plot data for months
    plot_data <- data.frame(
      month = 0:num_months, # Start from month 0 (initial investment)
      cumulative_profit = cumsum(c(0, rep(monthly_gross_val, num_months))), # Profit line starts at 0
      cumulative_net_profit = cumsum(c(-capex, rep(monthly_profit_val, num_months))) # Net profit starts with initial investment
    )

    p <- plot_ly(plot_data) %>%
      add_trace( # Gross Profit Line
        x = ~month,
        y = ~cumulative_profit,
        type = "scatter",
        mode = "lines",
        name = i18n$t("Cumulative Gross Profit"),
        line = list(color = "rgb(22, 96, 167)", width = 3)
      ) %>%
      add_trace( # Net Profit Line
        x = ~month,
        y = ~cumulative_net_profit,
        type = "scatter",
        mode = "lines",
        name = i18n$t("Cumulative Net Profit"),
        line = list(color = "rgb(205, 12, 24)", width = 3) # A different color for net profit
      ) %>%
      layout(
        title = paste0(i18n$t('Cumulative Profit Over 5 Years ('), num_months, i18n$t(' Months)')),
        xaxis = list(
          title = "",
          # Custom tick text for years
          tickvals = seq(0, num_months, by = 12),
          ticktext = c(i18n$t("Start"), paste0(1:(num_months / 12), i18n$t(" Year"))) # Label 0 as "Start", then years
        ),
        yaxis = list(title = i18n$t("Cumulative Profit (USD)")),
        showlegend = TRUE # Show legend to distinguish lines
      )

    return(p)
  } else {
    plotly_empty(type = "scatter", mode = "markers")
  }
}


prepare_roi_monthly_data <- function(detailed_data, is_multi_value, time_slider, capex, results, tax_rate_param,i18n) {
  req(detailed_data)

  # Determine the column name based on input type and slider value
  if (is_multi_value) {
    req(time_slider)
    time_cols <- names(detailed_data)[grepl("_min$", names(detailed_data))]
    numeric_times <- as.numeric(gsub("_min$", "", time_cols))

    if (length(numeric_times) == 0 || all(is.na(numeric_times))) {
      selected_col_name <- "60_min" # Fallback to default
    } else {
      closest_time_idx <- which.min(abs(numeric_times - time_slider))
      selected_col_name <- time_cols[closest_time_idx]
    }
  } else { # Single value case
    # Find the single _min column in detailed_data
    single_value_cols <- names(detailed_data)[grepl("_min$", names(detailed_data))]
    if (length(single_value_cols) == 1) {
      selected_col_name <- single_value_cols[1]
    } else {
      # Fallback if no single _min column found (should not happen with valid calcom output)
      selected_col_name <- "60_min" # Keep as a last resort fallback
    }
  }

  # Ensure the selected column exists, fallback to a safe default if not
  if (!selected_col_name %in% names(detailed_data)) {
    # Try to find any _min column if the selected one is missing
    available_min_cols <- names(detailed_data)[grepl("_min$", names(detailed_data))]
    if (length(available_min_cols) > 0) {
      selected_col_name <- available_min_cols[1] # Use the first available _min column
    } else {
      selected_col_name <- "60_min" # Absolute last resort fallback
    }
  }

  # Helper function to get value by parameter name from the selected column
  get_value <- function(data, param_name, col_name) {
    row_index <- which(data$parameter == param_name)
    if (length(row_index) > 0) {
      return(data[row_index, col_name])
    } else {
      return(0) # Return 0 or appropriate default if not found
    }
  }

  cumulative_profit <- 0
  cumulative_net_profit <- 0 - capex

  current_tax_rate <- 0 # Initialize with 0 or NA

  if (!is.null(tax_rate_param)) {
    current_tax_rate <- tax_rate_param
  } 
 
  
 
  # 60 ay için verileri oluştur
  display_data_list <- lapply(1:60, function(i) {
    mgp_usd <- get_value(detailed_data, "mgp", selected_col_name) # USD/month
    svol_usd <- get_value(detailed_data, "svol", selected_col_name) # USD/month
    crm_usd <- get_value(detailed_data, "crm", selected_col_name) # USD/month
    cut_usd <- get_value(detailed_data, "cut", selected_col_name) # USD/month
    com_usd <- get_value(detailed_data, "com", selected_col_name) # USD/month
    fci_usd <- if (!is.null(results) && !is.null(results$extra)) results$extra[["fci"]] else 0 # USD/month
    col_usd <- if (!is.null(results) && !is.null(results$extra)) results$extra[["col"]] else 0 # USD/month

 
    cumulative_profit <<- cumulative_profit + mgp_usd
  
    mnp_usd <- get_value(detailed_data, "mnp", selected_col_name) # USD/month
    if (mnp_usd != 0) {
      cumulative_net_profit <<- cumulative_net_profit + mnp_usd
    } else {
      cumulative_net_profit <<- cumulative_net_profit + mgp_usd
    }
  
    base_df <- data.frame(
      "Month" = i,
      "Cumulative Gross Profit (USD)" = round(cumulative_profit),
      "Cumulative Net Profit (USD)" = round(cumulative_net_profit),
      "Sales Volume (USD/month)" = round(svol_usd),
      "Cost of Manufacturing (USD/month)" = round(com_usd),
      "Cost of Raw Materials (USD/month)" = round(crm_usd),
      "Cost of Utilities (USD/month)" = round(cut_usd),
      "Fixed Cost (USD/month)" = round(fci_usd),
      "Cost of Labour (USD/month)" = round(col_usd),
      "Tax Rate (%)" = round(current_tax_rate, 2),
      check.names = FALSE
    )
    names(base_df) <- c(
      i18n$t("Month"),
      i18n$t("Cumulative Gross Profit (USD)"),
      i18n$t("Cumulative Net Profit (USD)"),
      i18n$t("Sales Volume (USD/month)"),
      i18n$t("Cost of Manufacturing (USD/month)"),
      i18n$t("Cost of Raw Materials (USD/month)"),
      i18n$t("Cost of Utilities (USD/month)"),
      i18n$t("Fixed Cost (USD/month)"),
      i18n$t("Cost of Labour (USD/month)"),
      i18n$t("Tax Rate (%)")
    )

    return(base_df)
  })

  do.call(rbind, display_data_list)
}


render_roi_monthly_table <- function(detailed_data, is_multi_value, time_slider, capex, results, tax_rate_param, i18n,tablang) {
  display_data <- prepare_roi_monthly_data(detailed_data, is_multi_value, time_slider, capex, results, tax_rate_param, i18n)
  
  DT::datatable(
    display_data,
    extensions = 'Buttons',
    rownames = FALSE,   # top-level DT::datatable() arg; inside options=list() it is inert (row numbers show)
    options = list(
      scrollX = TRUE,
      scrollY = "400px", # Add vertical scroll for all data
      pageLength = -1, # Display all entries
      language=tablang(),
      dom = 'Bfrtip',  # visible buttons
      buttons = list(
        list(
          extend = "copy",
          text = i18n$t("Copy"),
          titleAttr = i18n$t("Copy"),
          action = copy_button_no_popup(
            copy_label = i18n$t("Copy"),
            copied_label = i18n$t("Copied!")
          )
        ),
        list(extend = 'csv', filename = generate_filename_with_timestamp('supercrit_cost_analysis_roi_monthly_data')),
        list(extend = 'excel', filename = generate_filename_with_timestamp('supercrit_cost_analysis_roi_monthly_data')),
        list(extend = 'pdf', filename = generate_filename_with_timestamp('supercrit_cost_analysis_roi_monthly_data'))
      )
    )
  )
}

# =====================================================================================================
# Currency labels, investment appraisal, risk, energy and biorefinery helpers for the Cost Analysis module
# (wrapping com_cashflow / com_sensitivity / com_montecarlo / capex_estimate / vessel_schedule /
# sfe_energy / sfe_energy_to_cut / biorefinery_com). Pure functions: no reactivity, so the PDF builder,
# the CSV export and the on-screen outputs all use the same tables and plots.
# `tr` is a translator function (English key -> localised string); `cur` is a 3-letter currency code.
# =====================================================================================================

# ---- Currency ---------------------------------------------------------------------------------------
# The selected currency only changes LABELS: every amount is taken to be in that currency (no conversion).
com_currency_codes <- c("USD", "EUR", "TRY", "RUB", "GBP", "CNY")

# Selected code from the selector + the free "Other" code (3 letters); anything invalid falls back to USD.
com_resolve_currency <- function(sel, other = NULL) {
  sel <- if (is.null(sel) || !length(sel) || is.na(sel[1])) "USD" else as.character(sel[1])
  if (identical(sel, "other")) {
    oc <- toupper(trimws(as.character(other %||% "")[1]))
    return(if (isTRUE(grepl("^[A-Z]{3}$", oc))) oc else "USD")
  }
  if (sel %in% com_currency_codes) sel else "USD"
}

# Symbol used in front of formatted amounts; codes without a common symbol are written as "XYZ ".
com_cur_symbol <- function(cur = "USD") {
  sy <- c(USD = "$", EUR = "\u20ac", GBP = "\u00a3", CNY = "\u00a5", TRY = "\u20ba", RUB = "\u20bd")
  if (!is.null(cur) && cur %in% names(sy)) sy[[cur]] else paste0(cur %||% "USD", " ")
}

# THE currency-label helper: rewrites the unit word "USD" and the "($" / "($/kg)" unit forms in any label,
# column name or translated string. Non-character input (tags, numbers) is returned unchanged.
com_cur_lab <- function(x, cur = "USD") {
  if (is.null(x) || !length(x) || is.null(cur) || identical(cur, "USD") || !is.character(x)) return(x)
  y <- gsub("\\bUSD\\b", cur, x, perl = TRUE)
  gsub("($", paste0("(", cur), y, fixed = TRUE)
}

# Applies com_cur_lab to a data.frame's column names and character/factor columns.
com_cur_df <- function(df, cur = "USD") {
  if (!is.data.frame(df) || identical(cur, "USD")) return(df)
  names(df) <- com_cur_lab(names(df), cur)
  for (j in seq_along(df)) {
    if (is.character(df[[j]])) df[[j]] <- com_cur_lab(df[[j]], cur)
    else if (is.factor(df[[j]])) levels(df[[j]]) <- com_cur_lab(levels(df[[j]]), cur)
  }
  df
}

# Recursive version for result lists (export tables), leaving plots and calls untouched.
com_cur_deep <- function(x, cur = "USD") {
  if (identical(cur, "USD")) return(x)
  if (is.data.frame(x)) return(com_cur_df(x, cur))
  if (inherits(x, c("ggplot", "gg", "call", "formula", "function"))) return(x)
  if (is.character(x)) return(com_cur_lab(x, cur))
  if (is.list(x)) {
    if (!is.null(names(x))) names(x) <- com_cur_lab(names(x), cur)
    for (i in seq_along(x)) if (!is.null(x[[i]])) x[[i]] <- com_cur_deep(x[[i]], cur)
  }
  x
}

# "$12,345" / "-€1,200.50": amount with the currency symbol (NA-safe, vectorised).
com_money <- function(v, cur = "USD", digits = 0) {
  v <- suppressWarnings(as.numeric(v)); sy <- com_cur_symbol(cur)
  vapply(v, function(z) {
    if (!is.finite(z)) return("\u2014")
    s <- formatC(abs(z), format = "f", digits = digits, big.mark = ",")
    paste0(if (z < 0) "-" else "", sy, s)
  }, character(1))
}

# Short form for chart labels: $1.2M / $12.3K / $950.
com_money_abbr <- function(v, cur = "USD") {
  v <- suppressWarnings(as.numeric(v)); sy <- com_cur_symbol(cur)
  vapply(v, function(z) {
    if (!is.finite(z)) return("")
    a <- abs(z)
    s <- if (a >= 1e6) paste0(round(a / 1e6, 1), "M") else if (a >= 1e3) paste0(round(a / 1e3, 1), "K") else as.character(round(a))
    paste0(if (z < 0) "-" else "", sy, s)
  }, character(1))
}

# ---- calcom arguments -------------------------------------------------------------------------------
# One operating point of the stored calcom() arguments: the curve row nearest `time` (additional responses
# given as columns become single values, as calcom needs for a single point). Sensitivity, Monte Carlo and
# the biorefinery run on this point, which is ~10x faster than re-running the whole curve each time.
com_point_args <- function(args, time = NULL) {
  inp <- args$input
  if (is.data.frame(inp)) {
    i <- if (is.null(time) || !nrow(inp)) 1L else which.min(abs(as.numeric(inp$time) - as.numeric(time)))
    row <- inp[i, , drop = FALSE]
    args$input <- c(time = as.numeric(row$time), yield = as.numeric(row$yield))
    if (!is.null(args$additional_responses))
      args$additional_responses <- lapply(args$additional_responses, function(r) {
        if (!is.null(r$column)) { r$value <- as.numeric(row[[r$column]]); r$column <- NULL }
        r
      })
  }
  args$draw <- FALSE
  args$export <- "none"
  args
}

# A calcom() result whose call carries the literal COM coefficients, so com_cashflow() can rebuild the cash
# costs (the stored call refers to `params$coefs`, which does not exist where com_cashflow evaluates it).
com_result_for_finance <- function(res, coefs = NULL) {
  if (!is.null(res$call) && is.call(res$call) && !is.null(coefs)) res$call$coefs <- coefs
  res
}

# ---- Investment inputs ------------------------------------------------------------------------------
# "60, 85" (percent utilisation of the first years) -> c(0.6, 0.85); blank -> 1.
com_parse_ramp <- function(txt) {
  if (is.null(txt) || !nzchar(trimws(paste(txt, collapse = "")))) return(1)
  v <- suppressWarnings(as.numeric(strsplit(gsub(";", ",", paste(txt, collapse = ",")), "[, ]+")[[1]]))
  v <- v[is.finite(v)]
  if (!length(v)) return(1)
  pmax(v, 0) / 100
}

# Variables that can be varied in the tornado / Monte Carlo, with their English labels (translation keys).
com_fin_var_keys <- c(
  "gen.pr_sale" = "Sales price", "yield" = "Extraction yield", "crm.pr_mat" = "Raw material price",
  "crm.pr_msol" = "Main solvent price", "crm.pr_csol" = "Co-solvent price", "cut.pr_kwh" = "Energy price",
  "cut.pw_main" = "Main power", "col.wage" = "Monthly wage", "fci.capex" = "Capital investment (CAPEX)",
  "fci.maint" = "Maintenance cost", "fci.other" = "Other fixed costs", "fin.rate" = "Discount rate",
  "fin.tax" = "Corporate tax rate")

com_fin_var_label <- function(v, tr = identity) {
  vapply(v, function(x) {
    if (x %in% names(com_fin_var_keys)) tr(com_fin_var_keys[[x]])
    else if (startsWith(x, "auxpr.")) paste0(tr("Auxiliary material price"), ": ", sub("^auxpr\\.", "", x))
    else x
  }, character(1), USE.NAMES = FALSE)
}

# Base value of a variable in the calcom arguments (yield = multiplier 1; fin.* from cf_args).
com_fin_var_base <- function(args, v, cf_args = list()) {
  if (v == "yield") return(1)
  sp <- strsplit(v, ".", fixed = TRUE)[[1]]
  if (length(sp) < 2) return(NA_real_)
  grp <- sp[1]; nm <- paste(sp[-1], collapse = ".")
  if (grp == "fin") return(suppressWarnings(as.numeric(cf_args[[nm]] %||% NA_real_))[1])
  g <- args[[grp]]
  if (is.null(g) || !nm %in% names(g)) return(NA_real_)
  suppressWarnings(as.numeric(g[[nm]]))
}

# Named choice vector (label -> variable) of the inputs present in `args` with a finite, non-zero value.
com_fin_var_choices <- function(args, cf_args = list(), tr = identity, include_fin = TRUE) {
  cand <- names(com_fin_var_keys)
  if (!include_fin) cand <- cand[!startsWith(cand, "fin.")]
  if (!any(is.na(args$auxpr)) && length(args$auxpr)) cand <- c(cand, paste0("auxpr.", names(args$auxpr)))
  ok <- vapply(cand, function(v) { b <- com_fin_var_base(args, v, cf_args); isTRUE(is.finite(b) && b != 0) }, logical(1))
  cand <- cand[ok]
  stats::setNames(cand, com_fin_var_label(cand, tr))
}

# ---- Investment outputs -----------------------------------------------------------------------------
# Annual cash-flow table with translated headers. `full = FALSE` keeps the key columns (PDF width).
com_cashflow_display <- function(cf, tr = identity, full = TRUE) {
  tab <- cf$cashflow
  if (is.null(tab)) return(NULL)
  cols <- c(year = "Year", utilisation = "Utilisation (%)", revenue = "Revenue", variable_cost = "Variable cost",
            fixed_cost = "Fixed cash cost", ebitda = "EBITDA", depreciation = "Depreciation", tax = "Tax",
            working_capital_change = "Working capital", capex_salvage = "Capital / salvage",
            cash_flow = "Cash flow", discounted_cf = "Discounted cash flow", cumulative_dcf = "Cumulative discounted cash flow")
  if (!full) cols <- cols[c("year", "revenue", "ebitda", "tax", "cash_flow", "discounted_cf", "cumulative_dcf")]
  out <- tab[, names(cols), drop = FALSE]
  if ("utilisation" %in% names(out)) out$utilisation <- out$utilisation * 100
  for (j in setdiff(names(out), c("year", "utilisation"))) out[[j]] <- round(out[[j]], 0)
  names(out) <- vapply(cols, tr, character(1))
  out
}

# KPI list from com_cashflow(): npv, irr, payback, disc_payback, pi.
com_cashflow_kpis <- function(cf) {
  m <- cf$metrics
  list(npv = m$npv, irr = m$irr, irr_note = m$irr_note, payback = m$payback, disc_payback = m$disc_payback, pi = m$pi)
}

# Bars: annual cash flow; lines: cumulative cash flow and cumulative discounted cash flow.
com_plot_cum_dcf <- function(cf, tr = identity, cur = "USD") {
  tab <- cf$cashflow
  bars <- data.frame(year = tab$year, value = tab$cash_flow, sign = ifelse(tab$cash_flow >= 0, "pos", "neg"))
  lines <- rbind(data.frame(year = tab$year, value = tab$cumulative_cf, series = tr("Cumulative cash flow")),
                 data.frame(year = tab$year, value = tab$cumulative_dcf, series = tr("Cumulative discounted cash flow")))
  lines$series <- factor(lines$series, levels = unique(lines$series))
  dp <- suppressWarnings(as.numeric(cf$metrics$disc_payback))
  p <- ggplot2::ggplot() +
    ggplot2::geom_col(data = bars, ggplot2::aes(x = .data[["year"]], y = .data[["value"]], fill = .data[["sign"]]),
                      width = 0.65, alpha = 0.75, show.legend = FALSE) +
    ggplot2::scale_fill_manual(values = c(pos = "#7fb3d5", neg = "#e6a09a")) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey45", linewidth = 0.4) +
    ggplot2::geom_line(data = lines, ggplot2::aes(x = .data[["year"]], y = .data[["value"]], colour = .data[["series"]],
                                                  linetype = .data[["series"]]), linewidth = 0.9) +
    ggplot2::geom_point(data = lines, ggplot2::aes(x = .data[["year"]], y = .data[["value"]], colour = .data[["series"]]), size = 1.6) +
    ggplot2::scale_colour_manual(values = c("#7f8c8d", "#1e8449")) +
    ggplot2::scale_linetype_manual(values = c("dashed", "solid")) +
    ggplot2::scale_y_continuous(labels = function(v) com_money_abbr(v, cur)) +
    ggplot2::scale_x_continuous(breaks = tab$year) +
    ggplot2::labs(x = tr("Year"), y = paste0(tr("Cash flow"), " (", cur, ")"), colour = NULL, linetype = NULL) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank())
  if (isTRUE(is.finite(dp))) p <- p + ggplot2::geom_vline(xintercept = dp, linetype = "dotted", colour = "#1e8449")
  p
}

# NPV (and the selected time) along the extraction curve.
com_plot_npv_time <- function(by_time, sel_time = NULL, tr = identity, cur = "USD") {
  d <- by_time[is.finite(by_time$npv), , drop = FALSE]
  best <- d[which.max(d$npv), , drop = FALSE]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[["time"]], y = .data[["npv"]])) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey45", linewidth = 0.4) +
    ggplot2::geom_line(colour = "#2471a3", linewidth = 0.9) + ggplot2::geom_point(colour = "#2471a3", size = 1.6) +
    ggplot2::geom_point(data = best, colour = "#1e8449", size = 3) +
    ggplot2::scale_y_continuous(labels = function(v) com_money_abbr(v, cur)) +
    ggplot2::labs(x = tr("Time (min)"), y = paste0(tr("NPV"), " (", cur, ")")) +
    ggplot2::theme_minimal(base_size = 10) + ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
  if (!is.null(sel_time) && isTRUE(is.finite(as.numeric(sel_time))))
    p <- p + ggplot2::geom_vline(xintercept = as.numeric(sel_time), linetype = "dotted", colour = "#3c8dbc", linewidth = 0.7)
  p
}

# ---- Sensitivity (tornado) --------------------------------------------------------------------------
com_metric_label <- function(metric, tr = identity, cur = "USD") {
  switch(metric,
    NPV = paste0(tr("NPV"), " (", cur, ")"),
    SC_per_kg = paste0(tr("Specific cost"), " (", cur, "/kg)"),
    monthly_profit = paste0(tr("Monthly profit"), " (", cur, ")"),
    metric)
}

com_plot_tornado <- function(sens, metric = "NPV", tr = identity, cur = "USD") {
  dat <- sens$data[sens$data$metric == metric, , drop = FALSE]
  if (!nrow(dat)) return(NULL)
  dat$label <- com_fin_var_label(dat$variable, tr)
  dat <- dat[order(dat$swing), , drop = FALSE]
  dat$pos <- seq_len(nrow(dat))
  bl <- unname(sens$base[[metric]])
  low_lab <- tr("Low input value"); high_lab <- tr("High input value")
  lng <- rbind(data.frame(pos = dat$pos, case = low_lab, ymin = pmin(bl, dat$low), ymax = pmax(bl, dat$low)),
               data.frame(pos = dat$pos, case = high_lab, ymin = pmin(bl, dat$high), ymax = pmax(bl, dat$high)))
  lng$case <- factor(lng$case, levels = c(low_lab, high_lab))
  ggplot2::ggplot(lng) +
    ggplot2::geom_rect(ggplot2::aes(xmin = .data[["ymin"]], xmax = .data[["ymax"]], ymin = .data[["pos"]] - 0.38,
                                    ymax = .data[["pos"]] + 0.38, fill = .data[["case"]]), alpha = 0.9) +
    ggplot2::geom_vline(xintercept = bl, linewidth = 0.6) +
    ggplot2::scale_y_continuous(breaks = dat$pos, labels = dat$label) +
    ggplot2::scale_x_continuous(labels = function(v) if (metric == "SC_per_kg") com_money(v, cur, 1) else com_money_abbr(v, cur)) +
    ggplot2::scale_fill_manual(values = stats::setNames(c("#D95F0E", "#2C7FB8"), c(low_lab, high_lab))) +
    ggplot2::labs(x = com_metric_label(metric, tr, cur), y = NULL, fill = NULL) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank())
}

com_sens_table <- function(sens, metric = "NPV", tr = identity) {
  dat <- sens$data[sens$data$metric == metric, , drop = FALSE]
  if (!nrow(dat)) return(NULL)
  dat <- dat[order(-dat$swing), , drop = FALSE]
  out <- data.frame(com_fin_var_label(dat$variable, tr), signif(dat$base_value, 4), signif(dat$low_value, 4),
                    signif(dat$high_value, 4), round(dat$low, 2), round(dat$high, 2), round(dat$swing, 2),
                    stringsAsFactors = FALSE, check.names = FALSE)
  names(out) <- c(tr("Input"), tr("Base value"), tr("Low value"), tr("High value"),
                  tr("Result at low value"), tr("Result at high value"), tr("Swing"))
  out
}

# ---- Monte Carlo ------------------------------------------------------------------------------------
# One distribution spec from the UI. pct = TRUE: p1/p2 are percent deviations (relative to the base value);
# otherwise absolute values (uniform/triangular: min, max with the base as the mode; normal: sd around base).
com_mc_spec <- function(v, dist, pct, p1, p2, base) {
  p1 <- suppressWarnings(as.numeric(p1)); p2 <- suppressWarnings(as.numeric(p2))
  if (v == "yield" || startsWith(v, "fin.")) pct <- TRUE
  if (pct) {
    lo <- 1 - abs(p1) / 100; hi <- 1 + abs(if (is.finite(p2)) p2 else p1) / 100
    switch(dist,
      uniform = list(dist = "uniform", min = lo, max = hi, relative = TRUE),
      triangular = list(dist = "triangular", min = lo, mode = 1, max = hi, relative = TRUE),
      normal = list(dist = "normal", mean = 1, sd = abs(p1) / 100, relative = TRUE))
  } else {
    switch(dist,
      uniform = list(dist = "uniform", min = min(p1, p2), max = max(p1, p2)),
      triangular = list(dist = "triangular", min = min(p1, p2, base), mode = base, max = max(p1, p2, base)),
      normal = list(dist = "normal", mean = base, sd = abs(p1)))
  }
}

# Summary (mean, sd, percentiles) and P(NPV > 0) of Monte Carlo outputs (same definitions as com_montecarlo).
com_mc_summarise <- function(out) {
  qs <- c(0.05, 0.10, 0.50, 0.90, 0.95)
  summ <- do.call(rbind, lapply(c("SC_per_kg", "monthly_profit", "NPV"), function(m) {
    v <- out[[m]]
    data.frame(output = m, mean = mean(v), sd = stats::sd(v),
               t(stats::setNames(stats::quantile(v, qs, names = FALSE), paste0("p", qs * 100))))
  }))
  list(summary = summ, p_npv_positive = mean(out$NPV > 0))
}

# Runs com_montecarlo(): one vectorised call when all inputs allow the fast path, otherwise full calcom
# re-runs in chunks (seed, seed + 1, ...) so a progress callback can report between chunks.
com_run_montecarlo <- function(args, dists, n = 1000, seed = NULL, cf_args = list(), progress = NULL, chunk = 25) {
  res <- tryCatch(com_montecarlo(args, dists, n = n, seed = seed, cf_args = cf_args, method = "fast"),
                  error = function(e) if (grepl("method = 'full'", conditionMessage(e), fixed = TRUE)) NULL else stop(e))
  if (!is.null(res)) {
    if (is.function(progress)) progress(1)
    return(list(draws = res$draws, summary = res$summary, p_npv_positive = res$p_npv_positive,
                method = res$method, n = n, seed = seed))
  }
  sizes <- rep(chunk, n %/% chunk); if (n %% chunk) sizes <- c(sizes, n %% chunk)
  if (length(sizes) > 1 && utils::tail(sizes, 1) < 2) { sizes[length(sizes) - 1] <- sizes[length(sizes) - 1] + 1; sizes <- sizes[-length(sizes)] }
  parts <- vector("list", length(sizes))
  for (k in seq_along(sizes)) {
    sd_k <- if (is.null(seed)) NULL else seed + k - 1
    parts[[k]] <- com_montecarlo(args, dists, n = sizes[k], seed = sd_k, cf_args = cf_args, method = "full")$draws
    if (is.function(progress)) progress(k / length(sizes))
  }
  draws <- do.call(rbind, parts); rownames(draws) <- NULL
  s <- com_mc_summarise(draws)
  list(draws = draws, summary = s$summary, p_npv_positive = s$p_npv_positive, method = "full", n = n, seed = seed)
}

com_mc_long <- function(draws, tr = identity, cur = "USD") {
  lv <- c(paste0(tr("Specific cost"), " (", cur, "/kg)"), paste0(tr("NPV"), " (", cur, ")"))
  d <- rbind(data.frame(output = lv[1], value = draws$SC_per_kg), data.frame(output = lv[2], value = draws$NPV))
  d$output <- factor(d$output, levels = lv)
  d
}

com_plot_mc_hist <- function(draws, tr = identity, cur = "USD") {
  d <- com_mc_long(draws, tr, cur)
  ggplot2::ggplot(d, ggplot2::aes(x = .data[["value"]])) +
    ggplot2::geom_histogram(bins = 40, fill = "#2C7FB8", colour = "white", linewidth = 0.2) +
    ggplot2::facet_wrap(~ output, scales = "free") +
    ggplot2::scale_x_continuous(labels = function(v) com_money_abbr(v, cur)) +
    ggplot2::labs(x = NULL, y = tr("Count")) +
    ggplot2::theme_minimal(base_size = 10) + ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}

com_plot_mc_cdf <- function(draws, tr = identity, cur = "USD") {
  d <- com_mc_long(draws, tr, cur)
  zero <- data.frame(output = factor(levels(d$output)[2], levels = levels(d$output)), x = 0)
  ggplot2::ggplot(d, ggplot2::aes(x = .data[["value"]])) +
    ggplot2::stat_ecdf(geom = "step", colour = "#2C7FB8", linewidth = 0.8) +
    ggplot2::geom_vline(data = zero, ggplot2::aes(xintercept = .data[["x"]]), linetype = 2, colour = "grey40") +
    ggplot2::facet_wrap(~ output, scales = "free_x") +
    ggplot2::scale_x_continuous(labels = function(v) com_money_abbr(v, cur)) +
    ggplot2::labs(x = NULL, y = tr("Cumulative probability")) +
    ggplot2::theme_minimal(base_size = 10) + ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}

com_mc_table <- function(summary, tr = identity, cur = "USD") {
  if (is.null(summary) || !nrow(summary)) return(NULL)
  lab <- c(SC_per_kg = paste0(tr("Specific cost"), " (", cur, "/kg)"),
           monthly_profit = paste0(tr("Monthly profit"), " (", cur, ")"), NPV = paste0(tr("NPV"), " (", cur, ")"))
  out <- data.frame(lab[as.character(summary$output)], round(summary$mean, 2), round(summary$sd, 2),
                    round(summary$p5, 2), round(summary$p10, 2), round(summary$p50, 2), round(summary$p90, 2),
                    round(summary$p95, 2), stringsAsFactors = FALSE, check.names = FALSE)
  names(out) <- c(tr("Output"), tr("Mean"), tr("Std. deviation"), "P5", "P10", "P50", "P90", "P95")
  out
}

# Input distributions as a table (for the report / CSV).
com_mc_inputs_table <- function(dists, tr = identity) {
  if (!length(dists)) return(NULL)
  dl <- c(uniform = "Uniform", triangular = "Triangular", normal = "Normal")
  rows <- lapply(names(dists), function(v) {
    s <- dists[[v]]; rel <- isTRUE(s$relative) || v == "yield"
    fm <- function(z) if (is.null(z)) "" else if (rel) sprintf("%+.1f%%", (z - 1) * 100) else format(signif(z, 4), big.mark = ",")
    par <- switch(s$dist,
      uniform = paste(fm(s$min), "\u2026", fm(s$max)),
      triangular = paste(fm(s$min), "/", fm(s$mode), "/", fm(s$max)),
      normal = if (rel) sprintf("\u03c3 = %.1f%%", s$sd * 100) else paste0("\u03c3 = ", format(signif(s$sd, 4), big.mark = ",")))
    data.frame(a = com_fin_var_label(v, tr), b = tr(dl[[s$dist]]), c = par, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  names(out) <- c(tr("Input"), tr("Distribution"), tr("Parameters"))
  out
}

# ---- Energy and carbon ------------------------------------------------------------------------------
# Translated unit-operation names of sfe_energy() ("Separator 2" -> "<Separator> 2").
com_energy_unit_label <- function(u, tr = identity) {
  vapply(u, function(x) {
    m <- regmatches(x, regexec("^(Separator|Intercooler) ([0-9]+)$", x))[[1]]
    if (length(m) == 3) paste(tr(m[2]), m[3]) else tr(x)
  }, character(1), USE.NAMES = FALSE)
}

com_energy_table <- function(en, tr = identity) {
  d <- en$duties
  out <- data.frame(com_energy_unit_label(d$unit, tr), round(d$thermal_kWh, 2), round(d$electric_kWh, 2),
                    round(d$fuel_kWh, 2), round(d$final_kWh, 2), round(d$co2e_kg, 2),
                    stringsAsFactors = FALSE, check.names = FALSE)
  names(out) <- c(tr("Unit operation"), tr("Thermal duty (kWh)"), tr("Electricity (kWh)"), tr("Fuel (kWh)"),
                  tr("Final energy (kWh)"), tr("Emissions (kg CO2e)"))
  out
}

com_plot_energy <- function(en, tr = identity) {
  d <- en$duties
  lab <- com_energy_unit_label(d$unit, tr)
  m1 <- tr("Final energy (kWh/batch)"); m2 <- tr("Emissions (kg CO2e/batch)")
  el <- tr("Electricity"); fu <- tr("Fuel"); mk <- tr("CO2 make-up")
  pd <- rbind(data.frame(unit = lab, metric = m1, carrier = ifelse(d$fuel_kWh > 0, fu, el), value = d$final_kWh),
              data.frame(unit = lab, metric = m2, carrier = ifelse(d$unit == "CO2 make-up", mk, ifelse(d$fuel_kWh > 0, fu, el)),
                         value = d$co2e_kg))
  pd <- pd[is.finite(pd$value) & pd$value > 0, , drop = FALSE]
  pd$metric <- factor(pd$metric, levels = c(m1, m2))
  pd$unit <- factor(pd$unit, levels = rev(unique(lab)))
  ggplot2::ggplot(pd, ggplot2::aes(x = .data[["value"]], y = .data[["unit"]], fill = .data[["carrier"]])) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::facet_wrap(~ metric, scales = "free_x") +
    ggplot2::scale_fill_manual(values = stats::setNames(c("#2C7FB8", "#D95F0E", "#7A7A7A"), c(el, fu, mk))) +
    ggplot2::labs(x = NULL, y = NULL, fill = NULL) +
    ggplot2::theme_minimal(base_size = 10) + ggplot2::theme(legend.position = "bottom")
}

com_energy_kpis <- function(en) {
  tt <- en$totals; pk <- en$per_kg
  list(final_kwh = tt[["final_kWh"]], co2e = tt[["co2e_kg"]],
       kwh_per_kg = if (!is.null(pk)) pk[["final_kWh"]] else NA_real_,
       co2e_per_kg = if (!is.null(pk)) pk[["co2e_kg"]] else NA_real_)
}

# Solvent residence time in the bed (min): tau = porosity x V x rho / Q (V in L, rho in kg/m3, Q in kg/h).
# Informational; NA when an input is missing.
com_residence_time <- function(volex_L, flow_kgh, rho, porosity = 0.4) {
  v <- suppressWarnings(as.numeric(c(volex_L, flow_kgh, rho, porosity)))
  if (length(v) != 4 || !all(is.finite(v)) || any(v[1:3] <= 0) || v[4] <= 0 || v[4] > 1) return(NA_real_)
  v[4] * v[1] / 1000 * v[3] / v[2] * 60
}

# ---- SWE energy (swe_energy / swe_energy_to_cut) ---------------------------------------------------------
# The duties table and the breakdown plot are com_energy_table() / com_plot_energy() (same columns as
# sfe_energy()); these add the KPIs and the water-removal mass balance.
com_swe_energy_kpis <- function(en) {
  k <- com_energy_kpis(en); tt <- en$totals
  c(k, list(water_kg = en$water[["water_kg"]], water_per_kg = en$water[["water_per_kg_extract"]],
            heat_recovered = tt[["heat_recovered_kWh"]], removal_kwh = tt[["water_removal_final_kWh"]],
            removal_share = if (isTRUE(tt[["final_kWh"]] > 0)) tt[["water_removal_final_kWh"]] / tt[["final_kWh"]] else NA_real_))
}

com_swe_mass_table <- function(en, tr = identity) {
  m <- en$mass
  if (is.null(m) || !nrow(m)) return(NULL)
  out <- data.frame(vapply(m$stream, tr, character(1), USE.NAMES = FALSE), round(m$mass_kg, 3), round(m$solids_pct, 2),
                    stringsAsFactors = FALSE, check.names = FALSE)
  names(out) <- c(tr("Stream"), tr("Mass (kg/batch)"), tr("Solids (%)"))
  out
}

# ---- Global sensitivity (com_gsa: Morris / Sobol) ----------------------------------------------------------
# Model evaluations of a run: Sobol N (k + 2), Morris r (k + 1).
com_gsa_n_eval <- function(method, k, n = 512, r = 20) if (identical(method, "morris")) r * (k + 1) else n * (k + 2)

# TRUE when com_gsa() can use its fast vectorised engine: every input offered by com_fin_var_choices() is a fast
# input, but several products and CC-SFE need full calcom() re-runs.
com_gsa_fast <- function(args) is.null(args$additional_responses) && !identical(args$comode, "cc_sfe")

.com_ci_txt <- function(lo, hi, d = 3) ifelse(is.finite(lo) & is.finite(hi),
  paste0(formatC(lo, format = "f", digits = d), " – ", formatC(hi, format = "f", digits = d)), "—")

# Indices of one output, sorted by importance (ST or mu*), with translated headers.
com_gsa_table <- function(g, metric = "NPV", tr = identity, cur = "USD") {
  d <- g$indices[g$indices$output == metric, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  lab <- com_fin_var_label(d$variable, tr)
  if (identical(g$method, "morris")) {
    o <- order(-d$mu_star); d <- d[o, , drop = FALSE]; lab <- lab[o]
    dg <- if (metric == "SC_per_kg") 2 else 0
    out <- data.frame(lab, round(d$mu_star, dg), .com_ci_txt(d$mu_star_low, d$mu_star_high, dg), round(d$mu, dg),
                      round(d$sigma, dg), round(d$mu_star_rel, 3), stringsAsFactors = FALSE, check.names = FALSE)
    u <- com_metric_label(metric, tr, cur)
    names(out) <- c(tr("Input"), paste0("μ* – ", u), sprintf(tr("%s%% interval"), format(100 * g$conf)),
                    paste0("μ – ", u), paste0("σ – ", u), tr("Relative μ*"))
  } else {
    o <- order(-d$ST, na.last = TRUE); d <- d[o, , drop = FALSE]; lab <- lab[o]
    ci <- sprintf(tr("%s%% interval"), format(100 * g$conf))
    out <- data.frame(lab, round(d$S1, 3), .com_ci_txt(d$S1_low, d$S1_high), round(d$ST, 3), .com_ci_txt(d$ST_low, d$ST_high),
                      round(pmax(d$ST - d$S1, 0), 3), stringsAsFactors = FALSE, check.names = FALSE)
    names(out) <- c(tr("Input"), tr("First-order index S1"), paste0("S1: ", ci), tr("Total-effect index ST"), paste0("ST: ", ci),
                    tr("Interactions (ST − S1)"))
  }
  out
}

# All outputs in one long table (CSV export).
com_gsa_table_all <- function(g, tr = identity, cur = "USD") {
  d <- g$indices
  if (is.null(d) || !nrow(d)) return(NULL)
  out <- d
  out$output <- vapply(d$output, function(m) com_metric_label(m, tr, cur), character(1), USE.NAMES = FALSE)
  out$variable <- com_fin_var_label(d$variable, tr)
  keep <- setdiff(names(out), c("mean", "variance"))
  out <- out[, keep, drop = FALSE]
  names(out)[1:2] <- c(tr("Output"), tr("Input"))
  num <- vapply(out, is.numeric, logical(1))
  out[num] <- lapply(out[num], function(v) signif(v, 5))
  out
}

# Input ranges / distributions used by the run.
com_gsa_inputs_table <- function(g, tr = identity) {
  ip <- g$inputs
  if (is.null(ip) || !nrow(ip)) return(NULL)
  dl <- c(uniform = "Uniform", triangular = "Triangular", normal = "Normal")
  fm <- function(v, x) if (v == "yield") sprintf("×%.3f", x) else if (startsWith(v, "fin.")) paste0(formatC(100 * x, format = "f", digits = 2), "%")
                       else format(signif(x, 4), big.mark = ",", scientific = FALSE)
  out <- data.frame(com_fin_var_label(ip$variable, tr), vapply(ip$dist, function(d) tr(dl[[d]] %||% d), character(1), USE.NAMES = FALSE),
                    mapply(fm, ip$variable, ip$base), mapply(fm, ip$variable, ip$p5), mapply(fm, ip$variable, ip$p95),
                    stringsAsFactors = FALSE, check.names = FALSE)
  names(out) <- c(tr("Input"), tr("Distribution"), tr("Base value"), "P5", "P95")
  rownames(out) <- NULL
  out
}

# S1 / ST bars with bootstrap intervals (Sobol), or the mu*-sigma plane (Morris). `labels = TRUE` writes the
# input names next to the Morris points (static/PDF); the on-screen plotly version uses a colour legend.
com_plot_gsa <- function(g, metric = "NPV", tr = identity, cur = "USD", labels = FALSE) {
  d <- g$indices[g$indices$output == metric, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d$label <- com_fin_var_label(d$variable, tr)
  if (identical(g$method, "morris")) {
    u <- com_metric_label(metric, tr, cur)
    fmt <- function(v) if (metric == "SC_per_kg") com_money(v, cur, 2) else com_money_abbr(v, cur)
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[["mu_star"]], y = .data[["sigma"]])) +
      ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dotted", colour = "grey60") +
      ggplot2::scale_x_continuous(labels = function(v) fmt(v), expand = ggplot2::expansion(mult = c(0.05, 0.15))) +
      ggplot2::scale_y_continuous(labels = function(v) fmt(v), expand = ggplot2::expansion(mult = c(0.05, 0.15))) +
      ggplot2::labs(x = paste0("μ* – ", u), y = paste0("σ – ", u), colour = NULL) +
      ggplot2::theme_minimal(base_size = 10) +
      ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank())
    if (labels) {
      p <- p + ggplot2::geom_point(colour = "#2C7FB8", size = 2.6) +
        ggrepel::geom_text_repel(ggplot2::aes(label = .data[["label"]]), size = 3, min.segment.length = 0,
                                 segment.colour = "grey60", seed = 1)
    } else {
      p <- p + ggplot2::geom_point(ggplot2::aes(colour = .data[["label"]]), size = 3)
    }
    return(p)
  }
  s1 <- tr("First-order (S1)"); st <- tr("Total effect (ST)")
  lv <- d$label[order(d$ST, na.last = FALSE)]
  lng <- rbind(data.frame(label = d$label, index = s1, value = d$S1, low = d$S1_low, high = d$S1_high),
               data.frame(label = d$label, index = st, value = d$ST, low = d$ST_low, high = d$ST_high))
  lng$label <- factor(lng$label, levels = unique(lv))
  lng$index <- factor(lng$index, levels = c(s1, st))
  pd <- ggplot2::position_dodge(width = 0.75)
  ggplot2::ggplot(lng, ggplot2::aes(x = .data[["label"]], y = .data[["value"]], fill = .data[["index"]])) +
    ggplot2::geom_col(position = pd, width = 0.7) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = .data[["low"]], ymax = .data[["high"]]), position = pd, width = 0.25,
                           na.rm = TRUE, colour = "grey25") +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.3) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = stats::setNames(c("#2C7FB8", "#D95F0E"), c(s1, st))) +
    ggplot2::labs(x = NULL, y = paste0(tr("Sobol index"), " – ", com_metric_label(metric, tr, cur)), fill = NULL) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank())
}

# ---- CAPEX estimate and plant schedule ----------------------------------------------------------------
com_capex_items <- c(extractors = "Extractors", separators = "Separators", co2_pump_recycle = "CO2 pump & recycle",
                     heat_exchangers_chiller = "Heat exchangers & chiller", co2_storage_makeup = "CO2 storage & make-up",
                     piping_valves = "Piping & valves", instrumentation_control = "Instrumentation & control",
                     engineering_installation = "Engineering & installation",
                     installation_lang_extra = "Installation (Lang factor)")

com_capex_table <- function(ce, tr = identity, cur = "USD") {
  bd <- ce$breakdown
  it <- vapply(bd$item, function(x) if (x %in% names(com_capex_items)) tr(com_capex_items[[x]]) else x, character(1))
  out <- data.frame(c(it, tr("Total")), c(ifelse(is.na(bd$share), NA, round(bd$share * 100, 1)), NA),
                    c(round(bd$cost), round(ce$total)), stringsAsFactors = FALSE, check.names = FALSE)
  names(out) <- c(tr("Item"), tr("Share (%)"), paste0(tr("Cost"), " (", cur, ")"))
  out
}

com_schedule_table <- function(s1, sn, n, tr = identity) {
  rows <- c(batch_interval_min = "Batch interval (min)", batches_per_day = "Batches per day",
            batches_per_month = "Batches per month", pump_hours_per_month = "Pump hours per month",
            pump_utilisation = "Pump utilisation (%)", annual_capacity_kg = "Annual raw-material capacity (kg)")
  f <- function(s, k) { v <- s[[k]]; if (k == "pump_utilisation") round(v * 100, 1) else round(v, 1) }
  out <- data.frame(vapply(rows, tr, character(1)), vapply(names(rows), function(k) f(s1, k), numeric(1)),
                    vapply(names(rows), function(k) f(sn, k), numeric(1)), stringsAsFactors = FALSE, check.names = FALSE)
  names(out) <- c(tr("Quantity"), tr("1 extractor (cost model)"), paste0(n, " ", tr("extractors")))
  rownames(out) <- NULL
  out
}

# ---- Biorefinery (second stage on the residue) ------------------------------------------------------
com_bio_table <- function(bio, tr = identity) {
  s <- bio$summary
  st <- ifelse(s$stage == "Combined", tr("Combined"), s$stage)
  out <- data.frame(st, toupper(s$comode), round(s$load_kg, 2), round(s$yield_pct, 2), round(s$monthly_cycles, 0),
                    round(s$CRM), round(s$CUT), round(s$other_costs), round(s$COM), round(s$revenue), round(s$profit),
                    round(s$extract_kg, 2), round(s$SC_per_kg, 2), round(s$margin_pct, 1),
                    stringsAsFactors = FALSE, check.names = FALSE)
  names(out) <- c(tr("Stage"), tr("Process"), tr("Load (kg)"), tr("Yield (%)"), tr("Cycles per month"),
                  "CRM", "CUT", tr("Labour + fixed"), "COM", tr("Revenue"), tr("Profit"),
                  tr("Extract (kg/month)"), tr("Specific cost (USD/kg)"), tr("Margin (%)"))
  out
}

com_plot_bio <- function(bio, tr = identity, cur = "USD") {
  s <- bio$summary
  st <- ifelse(s$stage == "Combined", tr("Combined"), s$stage)
  comp_lab <- c(tr("Raw materials & solvents (CRM)"), tr("Utilities (CUT)"), tr("Labour + fixed"))
  comp <- do.call(rbind, lapply(seq_len(nrow(s)), function(i)
    data.frame(stage = st[i], component = comp_lab, value = unlist(s[i, c("CRM", "CUT", "other_costs")]))))
  comp$stage <- factor(comp$stage, levels = st); comp$component <- factor(comp$component, levels = comp_lab)
  rv <- data.frame(stage = factor(st, levels = st), revenue = s$revenue,
                   lab = paste0(tr("Profit"), " ", com_money(s$profit, cur)))
  ggplot2::ggplot(comp, ggplot2::aes(x = .data[["stage"]], y = .data[["value"]], fill = .data[["component"]])) +
    ggplot2::geom_col(width = 0.6) +
    ggplot2::geom_point(data = rv, ggplot2::aes(x = .data[["stage"]], y = .data[["revenue"]]), inherit.aes = FALSE,
                        shape = 23, size = 3.5, fill = "gold", colour = "black") +
    ggplot2::geom_text(data = rv, ggplot2::aes(x = .data[["stage"]], y = .data[["revenue"]], label = .data[["lab"]]),
                       inherit.aes = FALSE, vjust = -1.1, size = 3) +
    ggplot2::scale_fill_manual(values = stats::setNames(c("#1f5f8b", "#5fa8d3", "#b0b7bf"), comp_lab)) +
    ggplot2::scale_y_continuous(labels = function(v) com_money_abbr(v, cur), expand = ggplot2::expansion(mult = c(0, 0.15))) +
    ggplot2::labs(x = NULL, y = paste0(cur, "/", tr("month")), fill = NULL) +
    ggplot2::theme_minimal(base_size = 10) + ggplot2::theme(legend.position = "bottom")
}

# ---- Display units -------------------------------------------------------------------------------------
# Parameter tables (calcom()'s input table, the Input Parameters tab, the PDF/CSV exports) carry a value column
# and a unit column; the pressure ("bar") and temperature ("°C" / "degC") rows are converted to the display units
# (utils/units.R) and their unit cell rewritten. Identity with the default units (bar, °C).
COM_UNIT_P <- "bar"
COM_UNIT_T <- c("°C", "degC", "deg C")
com_u_rows <- function(df, value_col, unit_col) {
  if (!is.data.frame(df) || !nrow(df) || !all(c(value_col, unit_col) %in% names(df))) return(df)
  if (!exists("units_pref", mode = "function")) return(df)
  pr <- units_pref()
  u <- as.character(df[[unit_col]])
  for (q in c("P", "T")) {
    rows <- if (q == "P") which(u %in% COM_UNIT_P & pr$P != "bar") else which(u %in% COM_UNIT_T & pr$T != "C")
    if (!length(rows)) next
    v <- df[[value_col]]
    num <- suppressWarnings(as.numeric(v[rows]))
    ok <- is.finite(num)
    conv <- signif(u_out(num[ok], q), 6)
    if (is.numeric(v)) v[rows[ok]] <- conv
    else v[rows[ok]] <- vapply(conv, function(z) format(z, scientific = FALSE, drop0trailing = TRUE), character(1))
    df[[value_col]] <- v
    uc <- as.character(df[[unit_col]]); uc[rows] <- u_lab(q); df[[unit_col]] <- uc
  }
  df
}
# TRUE for a unit label of utils/units.R (psi, MPa, °F, ...): shown as is, never looked up as a translation key
com_is_unit_label <- function(u) exists("UNIT_LABELS") && u %in% unlist(UNIT_LABELS, use.names = FALSE)
