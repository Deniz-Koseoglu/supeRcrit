auxiliary_tools_server <- function(input, output, session, defaults, i18n, tablang, sfe_rv) {



  ns <- session$ns
  i18n_r <- reactive({
    i18n
  })

  # ---- Display units (utils/units.R) -----------------------------------------------------------------------
  # Calculations stay in the package units; only values shown to / typed by the user are converted. Each quantity
  # keeps its legacy display unit while the preference is the default (bar, degC), so the default view is
  # unchanged: "P" internal bar, "T" internal degC, "Tabs" internal K (shown in K under the default degC
  # preference), "PMPa" internal MPa (shown in MPa under the default bar preference).
  if (!exists("u_out", mode = "function")) source(system.file("shiny-app", "utils", "units.R", package = "supeRcrit"), local = TRUE)
  .u_native <- c(P = "bar", T = "C", Tabs = "K", PMPa = "MPa")
  .u_disp <- function(q) {
    u <- units_pref()
    switch(q, P = u$P, T = u$T, Tabs = if (u$T == "C") "K" else u$T, PMPa = if (u$P == "bar") "MPa" else u$P)
  }
  .u_default <- function() { u <- units_pref(); u$P == "bar" && u$T == "C" }
  # internal -> display
  .uo <- function(x, q, unit = .u_disp(q)) {
    if (is.null(x) || identical(unit, .u_native[[q]])) return(x)
    if (q == "PMPa") u_out(as.numeric(x) * 10, "P", unit = unit) else u_out(x, q, unit = unit)
  }
  # display -> internal
  .ui <- function(x, q, unit = .u_disp(q)) {
    if (is.null(x) || identical(unit, .u_native[[q]])) return(x)
    if (q == "PMPa") u_in(x, "P", unit = unit) / 10 else u_in(x, q, unit = unit)
  }
  # unit label
  .ul <- function(q, unit = .u_disp(q)) if (q %in% c("P", "PMPa")) UNIT_LABELS$P[[unit]] else UNIT_LABELS$T[[unit]]
  # rewrite the unit inside an (already translated) label: (bar)/(бар) -> pressure unit, °C -> temperature unit,
  # (K)/(К) -> absolute-temperature unit, (MPa)/(МПа) -> MPa-native pressure unit. Identity under the defaults.
  .u_relab <- function(s) {
    if (is.null(s)) return(s)
    if (.u_disp("P") != "bar") s <- gsub("\\((bar|\u0431\u0430\u0440)\\)", paste0("(", .ul("P"), ")"), s)
    if (.u_disp("T") != "C") s <- gsub("\u00B0C", .ul("T"), s, fixed = TRUE)
    if (.u_disp("Tabs") != "K") s <- gsub("\\((K|\u041A)\\)", paste0("(", .ul("Tabs"), ")"), s)
    if (.u_disp("PMPa") != "MPa") s <- gsub("\\((MPa|\u041C\u041F\u0430)\\)", paste0("(", .ul("PMPa"), ")"), s)
    s
  }
  .u_num <- function(x, d = 2) as.character(round(x, d))
  # Unit each P/T input was last shown in (inputs are rendered server-side; a value typed by the user is in the
  # unit the input was rendered with, which can lag the preference until the browser echoes the new value).
  .u_shown <- new.env(parent = emptyenv())
  .u_mark <- function(id, q) assign(id, .u_disp(q), envir = .u_shown)
  .u_inp <- function(id, q, x = input[[id]]) .ui(x, q, unit = .u_shown[[id]] %||% .u_disp(q))
  # value to (re)display in input `id`: its current value converted from the unit it was shown in to the current
  # unit (or the internal default when empty); records the new unit. Call inside isolate()-free render code.
  .u_redisplay <- function(id, q, default_internal) {
    new <- .u_disp(q); old <- .u_shown[[id]] %||% new
    v <- isolate(input[[id]])
    assign(id, new, envir = .u_shown)
    if (is.null(v) || !length(v) || all(is.na(v))) return(.uo(default_internal, q, new))
    if (identical(old, new)) return(v)
    round(.uo(.ui(v, q, old), q, new), 3)
  }
  # CSV column name for a converted quantity: legacy name under the default units, else e.g. T_degF / P_psi
  .u_csv <- function(legacy, q) {
    un <- .u_disp(q); if (identical(un, .u_native[[q]])) return(legacy)
    paste0(if (q %in% c("P", "PMPa")) "P" else "T", "_", switch(un, C = "degC", F = "degF", un))
  }

  # Solvent values (programmatic names) and display keys (human-readable for translation)
  solvent_values <- c("Acetone", "Benzene", "CarbonDioxide", "Cyclohexane", "DiethylEther",
    "Ethanol", "Heptane", "Hexane", "Hydrogen", "Methanol", "MethylOleate",
    "Toluene", "PXylene", "OXylene", "Water")
  solvent_display_keys <- c("Acetone", "Benzene", "Carbon Dioxide", "Cyclohexane", "Diethyl Ether",
    "Ethanol", "Heptane", "Hexane", "Hydrogen", "Methanol", "Methyl Oleate",
    "Toluene", "p-Xylene", "o-Xylene", "Water")

  # Helper: translate solvent name
  translate_solvent <- function(name, i18n_fn) {
    key_map <- setNames(solvent_display_keys, solvent_values)
    if (name %in% names(key_map)) return(i18n_fn$t(key_map[[name]]))
    return(name)
  }

  # GCM method code to readable name mapping
  gcm_method_codes <- c("JR_corr", "JR", "SB_corr", "SB", "NL07_robust", "NL07", "NL04",
    "HKR_STW", "HKR_SIM", "SP08", "SP12", "SP_ENK", "ZHAO", "BND", "SLON")
  gcm_method_display_keys <- c(
    "Joback-Reid corrected", "Joback-Reid",
    "Stein-Brown corrected", "Stein-Brown",
    "Nannoolal 2007 robust", "Nannoolal 2007", "Nannoolal 2004",
    "Hukkerikar-Stepwise", "Hukkerikar-Simultaneous",
    "Stefanis-Panayiotou 2008", "Stefanis-Panayiotou 2012", "Enekvist 2021",
    "Zhao 2003", "Bondi 1964", "Slonimskii 1970"
  )

  # Helper: translate GCM method code
  translate_gcm_method <- function(code, i18n_fn) {
    key_map <- setNames(gcm_method_display_keys, gcm_method_codes)
    if (code %in% names(key_map)) return(i18n_fn$t(key_map[[code]]))
    return(code)
  }

  # iscrit_gen method code to readable name mapping (from source documentation)
  iscrit_method_codes <- c("KAY", "LI", "FECP", "HECP", "TANG1", "TANG2", "TANG3", "TANG4")
  iscrit_method_display_keys <- c(
    "Kay (1938)", "Li (1971)", "First Ext. Chueh-Prausnitz (FECP)",
    "He et al. (2017)", "Tang et al. v1 (2025)", "Tang et al. v2 (2025)",
    "Tang et al. v3 (2025)", "Tang et al. v4 (2025)"
  )

  # Helper: translate iscrit method code
  translate_iscrit_method <- function(code, i18n_fn) {
    key_map <- setNames(iscrit_method_display_keys, iscrit_method_codes)
    if (code %in% names(key_map)) return(i18n_fn$t(key_map[[code]]))
    return(code)
  }

  # Statement in the preferred display units (non-default units only): Pc / Tc (+- SD) and the conditions.
  .u_stmt <- function(lead, pc, tc, cond, supercrit, i18n_fn, sep = ", ") {
    num <- function(v) suppressWarnings(as.numeric(v))
    sd_out <- function(x, q) if (q == "Tabs") x * (if (.u_disp("T") == "F") 9 / 5 else 1) else .uo(x, q)   # a spread has no offset
    pm <- function(v, q) paste0(.u_num(.uo(num(v[1]), q)),
      if (length(v) > 1 && is.finite(num(v[2]))) paste0(" ± ", .u_num(sd_out(num(v[2]), q))) else "",
      " ", .ul(q))
    state <- if (isTRUE(supercrit)) i18n_fn$t("supercritical") else i18n_fn$t("NOT supercritical")
    paste0(lead, sep, "<i>P</i><sub>c</sub> = <strong>", pm(pc, "PMPa"), "</strong> ", i18n_fn$t("and"), " <i>T</i><sub>c</sub> = <strong>",
      pm(tc, "Tabs"), "</strong>. ", i18n_fn$t("At"), " <strong>", .u_num(.uo(cond[1], "P")), " ", .ul("P"), "</strong> ",
      i18n_fn$t("and"), " <strong>", .u_num(.uo(cond[2], "T")), " ", .ul("T"), "</strong>, ",
      i18n_fn$t("the mixture physical state is"), " <strong>", state, "</strong>.")
  }

  # Helper: translate iscrit_etoh statement
  # `cond` = c(P_bar, T_C) of the calculation: used to state the conditions in the preferred display units.
  translate_etoh_statement <- function(statement, i18n_fn, cond = NULL) {
    if (is.null(statement) || length(statement) == 0) return("")
    
    # Handle no reference provided case (check first element if vector)
    if (any(grepl("no reference pressure", statement, fixed = TRUE))) {
      return(i18n_fn$t("The physical state of the system was not determined since no reference pressure and temperature were provided."))
    }
    
    # Translate each statement in the vector
    translated <- sapply(statement, function(s) {
      # Skip empty strings or newlines
      s <- trimws(s)
      if (s == "" || s == "\n") return("")
      
      # Extract values using regex
      method_match <- regmatches(s, regexpr("Based on the (Chueh-Prausnitz|Redlich-Kister) method", s))
      if (length(method_match) == 0 || method_match == "") return(s)
      
      method_name <- gsub("Based on the | method", "", method_match)
      
      # Extract Pc, Tc values
      pc_val <- regmatches(s, regexpr("Pc = [0-9.]+", s))
      tc_val <- regmatches(s, regexpr("Tc = [0-9.]+", s))
      if (length(pc_val) == 0 || length(tc_val) == 0) return(s)
      pc_num <- gsub("Pc = ", "", pc_val)
      tc_num <- gsub("Tc = ", "", tc_val)
      
      # Extract conditions
      mpa_val <- regmatches(s, regexpr("At [0-9.]+ MPa", s))
      k_val <- regmatches(s, regexpr("and [0-9.]+ K", s))
      if (length(mpa_val) == 0 || length(k_val) == 0) return(s)
      mpa_num <- gsub("At | MPa", "", mpa_val)
      k_num <- gsub("and | K", "", k_val)
      is_supercrit <- grepl("is supercritical\\.", s)
      if (!.u_default() && length(cond) == 2) return(.u_stmt(gsub("\\{method\\}", method_name, i18n_fn$t("Based on the {method} method")),
        c(pc_num, NA), c(tc_num, NA), cond, is_supercrit, i18n_fn))
      
      bar_val <- regmatches(s, regexpr("[0-9.]+ bar", s))
      c_val <- regmatches(s, regexpr("and [0-9.-]+ C\\)", s))
      if (length(bar_val) == 0 || length(c_val) == 0) return(s)
      bar_num <- gsub(" bar", "", bar_val)
      c_num <- gsub("and | C\\)", "", c_val)
      
      # Determine state
      is_supercrit <- grepl("is supercritical\\.", s)
      state_text <- if (is_supercrit) i18n_fn$t("supercritical") else i18n_fn$t("NOT supercritical")
      
      # Build translated statement using template with placeholder
      # "Based on the {method} method" -> use gsub to replace {method}
      method_phrase <- gsub("\\{method\\}", method_name, i18n_fn$t("Based on the {method} method"))
      
      # Helper for Pc/Tc with subscript
      pc_html <- "<i>P</i><sub>c</sub>"
      tc_html <- "<i>T</i><sub>c</sub>"
      
      # State text: bold
      state_html <- if (is_supercrit) {
        paste0(i18n_fn$t("the mixture physical state is"), " <strong>", i18n_fn$t("supercritical"), "</strong>.")
      } else {
        paste0(i18n_fn$t("the mixture physical state is"), " <strong>", i18n_fn$t("NOT supercritical"), "</strong>.")
      }
      
      paste0(
        method_phrase, ", ", pc_html, " = <strong>", pc_num,
        " MPa</strong> ", i18n_fn$t("and"), " ", tc_html, " = <strong>", tc_num, " K</strong>. ",
        i18n_fn$t("At"), " <strong>", mpa_num, " MPa</strong> ", i18n_fn$t("and"), " <strong>", k_num, " K</strong> (<strong>",
        bar_num, " bar</strong> ", i18n_fn$t("and"), " <strong>", c_num, " \u00B0C</strong>), ",
        state_html
      )
    }, USE.NAMES = FALSE)
    
    # Filter out empty strings and join
    translated <- translated[translated != ""]
    paste(translated, collapse = "\n")
  }

  # Helper: translate iscrit_gen statement
  translate_gen_statement <- function(statement, i18n_fn, cond = NULL) {
    if (is.null(statement) || length(statement) == 0 || statement == "") return("")
    
    # Handle no reference provided case
    if (any(grepl("no reference pressure", statement, fixed = TRUE))) {
      return(i18n_fn$t("The physical state of the system was not determined since no reference pressure and temperature were provided."))
    }
    
    # Extract values from "Global averages: Pc = X ± Y MPa, Tc = Z ± W K. At ..."
    # Pc values
    pc_match <- regmatches(statement, regexpr("Pc = [0-9.]+ \u00b1 [0-9.]+", statement))
    if (length(pc_match) == 0 || pc_match == "") return(statement)
    pc_parts <- strsplit(gsub("Pc = ", "", pc_match), " \u00b1 ")[[1]]
    
    # Tc values  
    tc_match <- regmatches(statement, regexpr("Tc = [0-9.]+ \u00b1 [0-9.]+", statement))
    if (length(tc_match) == 0 || tc_match == "") return(statement)
    tc_parts <- strsplit(gsub("Tc = ", "", tc_match), " \u00b1 ")[[1]]
    
    # Conditions
    mpa_val <- regmatches(statement, regexpr("At [0-9.]+ MPa", statement))
    k_val <- regmatches(statement, regexpr("and [0-9.]+ K", statement))
    if (length(mpa_val) == 0 || length(k_val) == 0) return(statement)
    mpa_num <- gsub("At | MPa", "", mpa_val)
    k_num <- gsub("and | K", "", k_val)
    if (!.u_default() && length(cond) == 2) return(.u_stmt(i18n_fn$t("Global averages"), pc_parts, tc_parts, cond,
      grepl("is supercritical\\.", statement)[1], i18n_fn, sep = ": "))
    
    bar_val <- regmatches(statement, regexpr("[0-9.]+ bar", statement))
    c_val <- regmatches(statement, regexpr("and [0-9.-]+ C\\)", statement))
    if (length(bar_val) == 0 || length(c_val) == 0) return(statement)
    bar_num <- gsub(" bar", "", bar_val)
    c_num <- gsub("and | C\\)", "", c_val)
    
    # Helper for Pc/Tc with subscript
    pc_html <- "<i>P</i><sub>c</sub>"
    tc_html <- "<i>T</i><sub>c</sub>"
    
    # Determine state
    is_supercrit <- grepl("is supercritical\\.", statement)
    state_html <- if (is_supercrit[1]) {
      paste0(i18n_fn$t("the mixture physical state is"), " <strong>", i18n_fn$t("supercritical"), "</strong>.")
    } else {
      paste0(i18n_fn$t("the mixture physical state is"), " <strong>", i18n_fn$t("NOT supercritical"), "</strong>.")
    }
    
    # Build translated statement with HTML formatting
    paste0(
      i18n_fn$t("Global averages"), ": ", pc_html, " = <strong>", pc_parts[1], " \u00B1 ", pc_parts[2],
      " MPa</strong>, ", tc_html, " = <strong>", tc_parts[1], " \u00B1 ", tc_parts[2], " K</strong>. ",
      i18n_fn$t("At"), " <strong>", mpa_num, " MPa</strong> ", i18n_fn$t("and"), " <strong>", k_num, " K</strong> (<strong>",
      bar_num, " bar</strong> ", i18n_fn$t("and"), " <strong>", c_num, " \u00B0C</strong>), ",
      state_html
    )
  }

  # Helper: create numericInput with inline range badge (for narrow inputs)
  # This is a specialized variant that keeps badge inline with label text
  range_badge_input_inline <- function(input_id, label_text, value, min_val, max_val,
                                       step = NA, range_text = NULL, tooltip = NULL) {
    badge_text <- if (!is.null(range_text)) range_text else paste0(min_val, "\u2013", max_val)
    badge_title <- if (!is.null(tooltip)) tooltip else paste0(min_val, " \u2013 ", max_val)
    badge_color <- "#6c757d"
    if (!is.null(value) && !is.na(value) && (value < min_val || value > max_val)) {
      badge_color <- "#dc3545"
    }
    args <- list(inputId = ns(input_id), label = NULL, value = value)
    if (!is.na(step)) args$step <- step
    tags$div(
      tags$label(
        class = "control-label",
        tags$span(label_text),
        tags$span(
          badge_text,
          style = paste0("font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: ",
            badge_color, "; color: white; margin-left: 6px; font-weight: normal;"),
          title = badge_title
        )
      ),
      do.call(numericInput, args)
    )
  }

  # Local wrapper for range_badge_input that uses module's ns and i18n_r
  # Calls the global version from utils/general_helpers.R
  local_range_badge_input <- function(input_id, label_text, value, min_val, max_val,
                                      step = NA, range_text = NULL, tooltip = NULL) {
    range_badge_input(ns, i18n_r, input_id, label_text, value, min_val, max_val,
                      step = step, range_text = range_text, tooltip = tooltip,
                      help_content = NULL, help_title = NULL,
                      include_minmax = FALSE)
  }

  # Track whether results exist for conditional panels
  rv_has_crit_results <- reactiveVal(FALSE)

  output$has_crit_results <- reactive({ rv_has_crit_results() })
  outputOptions(output, "has_crit_results", suspendWhenHidden = FALSE)

  # Reactive values for general solvent mixture (iscrit_gen)
  rv_gen_solvents <- reactiveVal(list("CarbonDioxide", "Ethanol")) # Start with 2 solvents
  rv_gen_fractions <- reactiveVal(c(0.5, 0.5)) # Corresponding fractions
  # The solvent block re-renders from the two reactiveVals above, so the handlers that change them first
  # copy in what the user currently has in the widgets (otherwise a re-render discards it).
  sync_gen_state <- function() {
    solvents <- rv_gen_solvents(); fractions <- rv_gen_fractions()
    for (i in seq_along(solvents)) {
      sv <- input[[paste0("gen_solv_", i)]]; if (!is.null(sv) && nzchar(sv)) solvents[[i]] <- sv
      fv <- input[[paste0("gen_frac_", i)]]; if (!is.null(fv) && !is.na(fv)) fractions[i] <- fv
    }
    rv_gen_solvents(solvents); rv_gen_fractions(fractions)
  }

  # Display available solvents data
  output$show_solv_table <- DT::renderDataTable({
    suppressWarnings(solvents_data <- show_solv())

    # Translate solvent names
    solvents_data$Solvent <- sapply(solvents_data$Solvent, function(s) translate_solvent(s, i18n_r()))

    # Remove Abbreviation column (redundant) and SMILES (used internally by the solubility model, not for display)
    solvents_data <- solvents_data[, !names(solvents_data) %in% c("Abbreviation", "SMILES")]

    # Short column names (for display) - with proper HTML formatting
    # Using italics for variables, subscripts where needed, translated units
    cols_prettynames_short <- c(
      i18n_r()$t("Solvent"),
      i18n_r()$t("CAS"),
      paste0("<i>M</i><sub>W</sub> (", i18n_r()$t("g/mol"), ")"),
      paste0("<i>M</i><sub>V</sub> (", i18n_r()$t("mL/mol"), ")"),
      paste0("<i>\u03C1</i> (", i18n_r()$t("g/mL"), ")"),
      paste0("<i>\u03B4</i><sub>D</sub> (", i18n_r()$t("MPa"), "<sup>\u00BD</sup>)"),
      paste0("<i>\u03B4</i><sub>P</sub> (", i18n_r()$t("MPa"), "<sup>\u00BD</sup>)"),
      paste0("<i>\u03B4</i><sub>H</sub> (", i18n_r()$t("MPa"), "<sup>\u00BD</sup>)"),
      paste0("<i>T</i><sub>b</sub> (K)"),
      paste0("<i>T</i><sub>tp</sub> (K)"),
      paste0("<i>T</i><sub>c</sub> (K)"),
      paste0("<i>P</i><sub>c</sub> (", i18n_r()$t("MPa"), ")"),
      paste0("<i>V</i><sub>c</sub> (", i18n_r()$t("L/mol"), ")"),
      paste0("<i>\u03C1</i><sub>c</sub> (", i18n_r()$t("mol/L"), ")"),
      "<i>\u03C9</i>"
    )

    # Full column names (for tooltips)
    cols_prettynames_full <- c(
      i18n_r()$t("Solvent Name"),
      i18n_r()$t("CAS Number"),
      i18n_r()$t("Molecular Weight"),
      i18n_r()$t("Molar Volume"),
      i18n_r()$t("Density"),
      i18n_r()$t("Hansen Parameter: Dispersion"),
      i18n_r()$t("Hansen Parameter: Polar"),
      i18n_r()$t("Hansen Parameter: Hydrogen Bonding"),
      i18n_r()$t("Boiling Point"),
      i18n_r()$t("Triple Point"),
      i18n_r()$t("Critical Temperature"),
      i18n_r()$t("Critical Pressure"),
      i18n_r()$t("Critical Volume"),
      i18n_r()$t("Critical Density"),
      i18n_r()$t("Acentric Factor")
    )

    # Create HTML tooltips
    add_prettynames <- sprintf(
      "<span title='%s'>%s</span>",
      cols_prettynames_full, cols_prettynames_short
    )

    DT::datatable(
      solvents_data,
      extensions = "Buttons",
      colnames = add_prettynames,
      options = list(
        scrollX = TRUE,
        paging = FALSE,
        dom = "Bfrtip",
        language = tablang(),
        buttons = create_dt_export_buttons(i18n_r, "solvents_database")
      ),
      escape = FALSE
    )
  })

  # Display GCM method selection chart
  output$show_gcm_table <- DT::renderDataTable({
    suppressWarnings(gcm_data <- show_gcm())
    # Replace "Y" with heavy checkmark
    gcm_data[gcm_data == "Y"] <- "\u2714"

    # Translate method names in the Method column
    gcm_data[[1]] <- sapply(gcm_data[[1]], function(m) translate_gcm_method(m, i18n_r()))

    # Short column names (for display) - with proper HTML formatting and translated units
    cols_prettynames_short <- c(
      i18n_r()$t("Method"),
      i18n_r()$t("Order"),
      "<i>T</i><sub>b</sub> (K)",
      "<i>T</i><sub>c</sub> (K)",
      paste0("<i>P</i><sub>c</sub> (", i18n_r()$t("MPa"), ")"),
      paste0("<i>V</i><sub>c</sub> (", i18n_r()$t("L/mol"), ")"),
      paste0("<i>\u03B4</i><sub>D</sub> (", i18n_r()$t("MPa"), "<sup>\u00BD</sup>)"),
      paste0("<i>\u03B4</i><sub>P</sub> (", i18n_r()$t("MPa"), "<sup>\u00BD</sup>)"),
      paste0("<i>\u03B4</i><sub>H</sub> (", i18n_r()$t("MPa"), "<sup>\u00BD</sup>)"),
      "<i>\u03B4</i><sub>P</sub> (low)",
      "<i>\u03B4</i><sub>H</sub> (low)",
      paste0("<i>V</i><sub>DW</sub> (", i18n_r()$t("cm³/mol"), ")"),
      paste0("<i>A</i><sub>VDW</sub> (", i18n_r()$t("cm²/mol"), ")"),
      "<i>\u03C9</i>",
      paste0("<i>V</i><sub>m</sub> (", i18n_r()$t("mL/mol"), ")")
    )

    # Full column names (for tooltips)
    cols_prettynames_full <- c(
      i18n_r()$t("Group Contribution Method"),
      i18n_r()$t("Method Order"),
      i18n_r()$t("Boiling Point"),
      i18n_r()$t("Critical Temperature"),
      i18n_r()$t("Critical Pressure"),
      i18n_r()$t("Critical Volume"),
      i18n_r()$t("Dispersion Parameter"),
      i18n_r()$t("Polar Parameter"),
      i18n_r()$t("H-Bonding Parameter"),
      i18n_r()$t("Low Polar Parameter"),
      i18n_r()$t("Low H-Bonding Parameter"),
      i18n_r()$t("Van der Waals Volume"),
      i18n_r()$t("Van der Waals Area"),
      i18n_r()$t("Acentric Factor"),
      i18n_r()$t("Molar Volume")
    )

    # Create HTML tooltips
    add_prettynames <- sprintf(
      "<span title='%s'>%s</span>",
      cols_prettynames_full, cols_prettynames_short
    )

    DT::datatable(
      gcm_data,
      extensions = "Buttons",
      colnames = add_prettynames,
      options = list(
        scrollX = TRUE,
        paging = FALSE,
        dom = "Bfrtip",
        language = tablang(),
        buttons = create_dt_export_buttons(i18n_r, "gcm_method_selection")
      ),
      escape = FALSE
    )
  })

  # Get all available solvents for dynamic dropdowns
  all_solvents <- reactive({
    suppressWarnings(show_solv()$Solvent)
  })

  # Dynamic UI for CO2 molar fraction with inline range badge
  output$etoh_co2_frac_ui <- renderUI({
    cur <- isolate(if (is.null(input$etoh_co2_frac)) defaults$etoh_co2_frac else input$etoh_co2_frac)
    sliderInput(ns("etoh_co2_frac"),
      tags$span(i18n_r()$t("CO\u2082 Molar Fraction"),
        input_help(i18n_r()$t("Molar fraction of CO2 in the binary CO2-Ethanol mixture (0 to 1). A value of 0 is pure ethanol, 1 is pure CO2."),
                   title = i18n_r()$t("CO2 Molar Fraction"), buttonLabel = i18n_r()$t("OK"))),
      min = 0, max = 1, value = cur, step = 0.01
    )
  })
  outputOptions(output, "etoh_co2_frac_ui", suspendWhenHidden = FALSE)

  # Dynamic UI for etoh temperature
  output$etoh_temp_ui <- renderUI({
    cur <- if (is.null(input$etoh_temp)) defaults$etoh_temp else input$etoh_temp
    numericInput(ns("etoh_temp"), paste0(i18n_r()$t("Temperature"), " (\u00B0C)"), value = cur)
  })
  outputOptions(output, "etoh_temp_ui", suspendWhenHidden = FALSE)

  # Dynamic UI for gen temperature
  output$gen_temp_ui <- renderUI({
    cur <- if (is.null(input$gen_temp)) defaults$gen_temp else input$gen_temp
    numericInput(ns("gen_temp"), paste0(i18n_r()$t("Temperature"), " (\u00B0C)"), value = cur)
  })
  outputOptions(output, "gen_temp_ui", suspendWhenHidden = FALSE)

  # Shared temperature / pressure UI with range badge and auto-correction. Shown in the preferred display units
  # (valid range -20..200 degC and 1..1000 bar, converted); re-rendered with the converted value when the unit changes.
  .crit_range <- list(shared_temp = c(-20, 200), shared_pres = c(1, 1000))
  .crit_rng_disp <- function(id, q, unit = .u_shown[[id]] %||% .u_disp(q)) .uo(.crit_range[[id]], q, unit)
  output$shared_temp_ui <- renderUI({
    # isolate (in .u_redisplay): reading its own input reactively would rebuild the box on every keystroke
    cur <- .u_redisplay("shared_temp", "T", defaults$etoh_temp)
    rg <- .crit_rng_disp("shared_temp", "T")
    if (!is.null(cur) && !is.na(cur) && (cur < rg[1] || cur > rg[2])) cur <- max(rg[1], min(rg[2], cur))
    tags$div(
      tags$label(
        paste0(i18n_r()$t("Temperature"), " (", .ul("T"), ")"),
        input_help(i18n_r()$t("Temperature at which to evaluate the mixture critical parameters (-20 to 200 \u00B0C)."),
                   title = i18n_r()$t("Temperature"), buttonLabel = i18n_r()$t("OK")),
        class = "control-label",
        style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
        tags$span(paste0(.u_num(rg[1], 1), "\u2013", .u_num(rg[2], 1)),
          style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;",
          title = paste0(i18n_r()$t("Valid range:"), " ", .u_num(rg[1], 1), " \u2013 ", .u_num(rg[2], 1), " ", .ul("T"))
        )
      ),
      numericInput(ns("shared_temp"), label = NULL, value = cur)
    )
  })
  outputOptions(output, "shared_temp_ui", suspendWhenHidden = FALSE)
  observeEvent(input$shared_temp, {
    v <- input$shared_temp; rg <- .crit_rng_disp("shared_temp", "T")
    if (!is.na(v) && (v < rg[1] || v > rg[2])) {
      showNotification(if (.u_disp("T") == "C") i18n$t("Temperature was adjusted to the valid range (-20 to 200 °C).")
                       else paste0(i18n$t("Temperature was adjusted to the valid range"), " (", .u_num(rg[1], 1), " \u2013 ",
                                   .u_num(rg[2], 1), " ", .ul("T"), ")."), type = "warning")
      updateNumericInput(session, "shared_temp", value = max(rg[1], min(rg[2], v)))
    }
  }, ignoreInit = TRUE)

  output$shared_pres_ui <- renderUI({
    cur <- .u_redisplay("shared_pres", "P", defaults$etoh_pres)
    rg <- .crit_rng_disp("shared_pres", "P")
    if (!is.null(cur) && !is.na(cur) && (cur < rg[1] || cur > rg[2])) cur <- max(rg[1], min(rg[2], cur))
    tags$div(
      tags$label(
        paste0(i18n_r()$t("Pressure"), " (", .ul("P"), ")"),
        input_help(i18n_r()$t("Pressure at which to evaluate the mixture critical parameters (1-1000 bar)."),
                   title = i18n_r()$t("Pressure"), buttonLabel = i18n_r()$t("OK")),
        class = "control-label",
        style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
        tags$span(paste0(.u_num(rg[1], 1), "\u2013", .u_num(rg[2], 1)),
          style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;",
          title = paste0(i18n_r()$t("Valid range:"), " ", .u_num(rg[1], 1), " \u2013 ", .u_num(rg[2], 1), " ", .ul("P"))
        )
      ),
      numericInput(ns("shared_pres"), label = NULL, value = cur)
    )
  })
  outputOptions(output, "shared_pres_ui", suspendWhenHidden = FALSE)
  observeEvent(input$shared_pres, {
    v <- input$shared_pres; rg <- .crit_rng_disp("shared_pres", "P")
    if (!is.na(v) && (v < rg[1] || v > rg[2])) {
      showNotification(if (.u_disp("P") == "bar") i18n$t("Pressure was adjusted to the valid range (1 to 1000 bar).")
                       else paste0(i18n$t("Pressure was adjusted to the valid range"), " (", .u_num(rg[1], 1), " \u2013 ",
                                   .u_num(rg[2], 1), " ", .ul("P"), ")."), type = "warning")
      updateNumericInput(session, "shared_pres", value = max(rg[1], min(rg[2], v)))
    }
  }, ignoreInit = TRUE)

  # Dynamic UI for etoh method radioButtons with translated labels
  output$etoh_method_ui <- renderUI({
    selectInput(ns("etoh_method"),
      tags$span(i18n_r()$t("Method"),
        input_help(i18n_r()$t("Method for estimating critical parameters of the CO2-Ethanol mixture. Chueh-Prausnitz is valid across the full range but overestimates at high CO2 fractions. Redlich-Kister corrects this overestimation. Both runs both methods for comparison."),
                   title = i18n_r()$t("Method"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(
        c("both", "chueh", "redlich"),
        c(i18n_r()$t("Both"), "Chueh-Prausnitz", "Redlich-Kister")
      ),
      selected = isolate(if (!is.null(input$etoh_method)) input$etoh_method else defaults$etoh_method)
    )
  })
  outputOptions(output, "etoh_method_ui", suspendWhenHidden = FALSE)

  # Dynamic UI for gen_tc_method selectInput with readable method names
  output$gen_tc_method_ui <- renderUI({
    tc_values <- c("all", "KAY", "LI", "FECP", "HECP", "TANG1", "TANG2", "TANG3", "TANG4")
    tc_names <- c(
      i18n_r()$t("All"),
      i18n_r()$t("Kay (1938)"),
      i18n_r()$t("Li (1971)"),
      i18n_r()$t("First Ext. Chueh-Prausnitz (FECP)"),
      i18n_r()$t("He et al. (2017)"),
      i18n_r()$t("Tang et al. v1 (2025)"),
      i18n_r()$t("Tang et al. v2 (2025)"),
      i18n_r()$t("Tang et al. v3 (2025)"),
      i18n_r()$t("Tang et al. v4 (2025)")
    )
    selectInput(ns("gen_tc_method"),
      tags$span(i18n_r()$t("Critical Temperature Method"),
        input_help(i18n_r()$t("Method for estimating the critical temperature of the mixture. Kay (1938) uses molar averaging. Li (1971) accounts for molecular size differences. He et al. (2017) and Tang et al. (2025) are newer empirical correlations."),
                   title = i18n_r()$t("Critical Temperature Method"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(tc_values, tc_names),
      selected = "all"
    )
  })
  outputOptions(output, "gen_tc_method_ui", suspendWhenHidden = FALSE)

  # Dynamic UI for gen_pc_method selectInput with readable method names
  output$gen_pc_method_ui <- renderUI({
    pc_values <- c("all", "KAY", "LI", "HECP", "TANG1", "TANG2", "TANG3", "TANG4")
    pc_names <- c(
      i18n_r()$t("All"),
      i18n_r()$t("Kay (1938)"),
      i18n_r()$t("Li (1971)"),
      i18n_r()$t("He et al. (2017)"),
      i18n_r()$t("Tang et al. v1 (2025)"),
      i18n_r()$t("Tang et al. v2 (2025)"),
      i18n_r()$t("Tang et al. v3 (2025)"),
      i18n_r()$t("Tang et al. v4 (2025)")
    )
    selectInput(ns("gen_pc_method"),
      tags$span(i18n_r()$t("Critical Pressure Method"),
        input_help(i18n_r()$t("Method for estimating the critical pressure of the mixture. Same approaches as for critical temperature, except the First Extended Chueh-Prausnitz method is not available for pressure."),
                   title = i18n_r()$t("Critical Pressure Method"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(pc_values, pc_names),
      selected = "all"
    )
  })
  outputOptions(output, "gen_pc_method_ui", suspendWhenHidden = FALSE)

  # Dynamic UI for general solvent inputs
  output$gen_solvent_inputs <- renderUI({
    solvents <- rv_gen_solvents()
    fractions <- rv_gen_fractions()
    num_solvents <- length(solvents)

    input_elements <- lapply(seq_len(num_solvents), function(i) {
      current_solvent <- solvents[[i]]
      current_fraction <- fractions[[i]]

      # Filter choices for dropdown: exclude already selected solvents
      available_choices <- setdiff(all_solvents(), solvents[-i])
      translated_choices <- sapply(available_choices, function(s) translate_solvent(s, i18n_r()))

      # Badge color for fraction
      badge_color <- "#6c757d"
      if (!is.null(current_fraction) && !is.na(current_fraction) && (current_fraction < 0 || current_fraction > 1)) {
        badge_color <- "#dc3545"
      }

      div(
        style = "display: flex; align-items: flex-end; gap: 6px; margin-bottom: 5px;",
        div(
          style = "flex: 1;",
          selectInput(ns(paste0("gen_solv_", i)), i18n_r()$t(paste("Solvent", i)),
            choices = setNames(available_choices, translated_choices),
            selected = current_solvent,
            width = "100%"
          )
        ),
        div(
          style = "width: 100px;",
          tags$div(
            tags$label(
              i18n_r()$t("Fraction"),
              class = "control-label",
              style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
              tags$span("0\u20131",
                style = paste0("font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: ",
                  badge_color, "; color: white; margin-left: auto; font-weight: normal;")
              )
            ),
            numericInput(ns(paste0("gen_frac_", i)), label = NULL,
              value = current_fraction, step = 0.01, width = "100%"
            )
          )
        ),
        if (i == 3) {
          div(
            style = "margin-bottom: 15px;",
            actionButton(ns(paste0("remove_solv_", i)), label = NULL,
              icon = icon("times"),
              class = "btn btn-danger btn-sm", style = "color: white;"
            )
          )
        }
      )
    })

    # Add button for 3rd solvent if less than 3 solvents are selected
    if (num_solvents < 3) {
      input_elements <- c(input_elements, list(
        actionButton(ns("add_solvent"), i18n_r()$t("Add Solvent"), class = "btn btn-primary", style = "color: white;")
      ))
    }

    # Total fraction display
    input_elements <- c(input_elements, list(
      uiOutput(ns("gen_total_fraction_display"))
    ))

    tagList(input_elements)
  })

  # Reactive display of total fraction, equalize button, and fraction units toggle
  output$gen_total_fraction_display <- renderUI({
    solvents <- rv_gen_solvents()

    # Get current values from inputs
    actual_fractions <- as.numeric(lapply(seq_along(solvents), function(i) {
      val <- input[[paste0("gen_frac_", i)]]
      if (is.null(val)) 0 else val
    }))

    total_fraction <- sum(actual_fractions)
    total_bg <- if (abs(total_fraction - 1) < 0.001) "#28a745" else "#dc3545"
    
    cur_units <- input$gen_units %||% "mol"

    div(
      style = "display: flex; align-items: center; gap: 8px; margin-top: 5px;",
      p(
        style = "margin-bottom: 0;",
        strong(i18n$t("Total:")), " ",
        span(
          sprintf("%.2f", total_fraction),
          style = paste0(
            "background-color:", total_bg, "; color: white; font-weight: bold; ",
            "padding: 2px 8px; border-radius: 4px;"
          )
        )
      ),
      actionButton(ns("equalize_fractions"), i18n$t("Equalize"),
        class = "btn btn-success", style = "color: white;"
      ),
      span(style = "border-left: 1px solid #dee2e6; height: 28px;"),
      div(
        style = "display: flex; align-items: center; gap: 4px; margin-bottom: 0;",
        tags$span(style = "font-weight: bold; margin-right: 2px;", i18n$t("Fraction units:")),
        tags$label(
          class = "btn btn-default", style = paste0("margin-bottom: 0; padding: 4px 10px; cursor: pointer;",
            if (cur_units == "mol") " background-color: #337ab7; color: white; border-color: #337ab7;" else ""),
          `for` = ns("gen_units_mol"),
          i18n$t("Mole")
        ),
        tags$input(type = "radio", name = ns("gen_units"), id = ns("gen_units_mol"),
          value = "mol", checked = if (cur_units == "mol") "checked" else NULL,
          style = "display: none;",
          onchange = paste0("Shiny.setInputValue('", ns("gen_units"), "', 'mol')")
        ),
        tags$label(
          class = "btn btn-default", style = paste0("margin-bottom: 0; padding: 4px 10px; cursor: pointer;",
            if (cur_units == "mass") " background-color: #337ab7; color: white; border-color: #337ab7;" else ""),
          `for` = ns("gen_units_mass"),
          i18n$t("Mass")
        ),
        tags$input(type = "radio", name = ns("gen_units"), id = ns("gen_units_mass"),
          value = "mass", checked = if (cur_units == "mass") "checked" else NULL,
          style = "display: none;",
          onchange = paste0("Shiny.setInputValue('", ns("gen_units"), "', 'mass')")
        )
      )
    )
  })

  # Add solvent button logic
  observeEvent(input$add_solvent, {
    sync_gen_state()
    solvents <- rv_gen_solvents()
    fractions <- rv_gen_fractions()
    if (length(solvents) < 3) {
      # Find a solvent not already in the list
      available_solvents <- setdiff(all_solvents(), solvents)
      new_solvent <- if (length(available_solvents) > 0) available_solvents[1] else ""

      rv_gen_solvents(c(solvents, new_solvent))
      rv_gen_fractions(c(fractions, 0)) # Add with default fraction 0
    }
  })

  # Equalize fractions
  observeEvent(input$equalize_fractions, {
    sync_gen_state()
    solvents <- rv_gen_solvents()
    n <- length(solvents)
    req(n >= 2)
    equal_frac <- round(1 / n, 4)
    rv_gen_fractions(rep(equal_frac, n))
    for (i in seq_len(n)) {
      updateNumericInput(session, paste0("gen_frac_", i), value = equal_frac)
    }
  })

  # Remove solvent button logic (for the 3rd solvent)
  observeEvent(input$remove_solv_3, {
    sync_gen_state()
    solvents <- rv_gen_solvents()
    fractions <- rv_gen_fractions()
    if (length(solvents) == 3) {
      rv_gen_solvents(solvents[-3])
      rv_gen_fractions(fractions[-3])
    }
  })

  # Handle CO₂-Ethanol Critical Parameters calculation
  observeEvent(input$calc_etoh_crit, {
    req(input$etoh_co2_frac, input$etoh_pres, input$etoh_temp, input$etoh_method)

    withProgress(message = i18n$t("Calculating CO₂-Ethanol Critical Parameters..."), {
      results <- tryCatch(
        {
          iscrit_etoh(
            fracs = input$etoh_co2_frac,
            pres = input$etoh_pres,
            temp = input$etoh_temp,
            units = "mol", # iscrit_etoh uses mol fraction
            method = input$etoh_method
          )
        },
        error = function(e) {
          showNotification(paste(i18n$t("Error calculating CO₂-Ethanol critical params:"), e$message), type = "error")
          return(NULL)
        }
      )

      if (!is.null(results)) {
        output$iscrit_etoh_results <- renderUI({
          # Translate statement
          statement_text <- translate_etoh_statement(results$statement, i18n_r())

          # Extract results - results$results is a list with method names as keys
          method_results <- results$results

          output_elements <- list(
            h5(strong(i18n_r()$t("Result:"))),
            p(style = "white-space: pre-wrap; line-height: 1.8;", HTML(statement_text))
          )

          # Add results for each method
          for (method_name in names(method_results)) {
            method_data <- method_results[[method_name]]
            # Translate method name (CHUEH -> Chueh-Prausnitz, REDLICH -> Redlich-Kister)
            display_name <- switch(method_name,
              "CHUEH" = "Chueh-Prausnitz",
              "REDLICH" = "Redlich-Kister",
              method_name
            )
            # Use template with placeholder for proper word order: "{method} Method Results"
            method_results_text <- gsub("\\{method\\}", display_name, i18n_r()$t("{method} Method Results"))
            output_elements <- c(output_elements, list(
              hr(),
              h5(method_results_text),
              p(HTML(paste0("<strong>", i18n_r()$t("Critical Temperature (K)"), "</strong> ")), sprintf("%.2f", method_data["Tc"])),
              p(HTML(paste0("<strong>", i18n_r()$t("Critical Pressure (MPa)"), "</strong> ")), sprintf("%.2f", method_data["Pc"]))
            ))
          }

          do.call(tagList, output_elements)
        })
      }
    })
  })

  # Handle General Solvent Mixtures Critical Parameters calculation
  observeEvent(input$calc_gen_crit, {
    solvents <- rv_gen_solvents()
    fractions <- rv_gen_fractions()

    # Actual values from inputs at calculation time
    actual_solvents <- lapply(seq_along(solvents), function(i) {
      input[[paste0("gen_solv_", i)]]
    })

    actual_fractions <- as.numeric(lapply(seq_along(fractions), function(i) {
      val <- input[[paste0("gen_frac_", i)]]
      if (is.null(val)) 0 else val
    }))

    req(length(actual_solvents) >= 2, length(actual_solvents) <= 3) # Ensure 2 or 3 solvents
    req(all(!is.na(actual_solvents)), all(actual_solvents != "")) # Ensure solvents are selected
    req(all(!is.na(actual_fractions)), all(actual_fractions >= 0)) # Ensure fractions are valid numbers

    # Ensure fractions sum to 1 (or close to 1 due to floating point)
    if (abs(sum(actual_fractions) - 1) > 0.001) {
      showNotification(i18n$t("Fractions must sum to 1."), type = "error")
      return(NULL)
    }

    # Check for duplicate solvents
    if (length(unique(actual_solvents)) != length(actual_solvents)) {
      showNotification(i18n$t("Duplicate solvents are not allowed."), type = "error")
      return(NULL)
    }

    withProgress(message = i18n$t("Calculating General Critical Parameters..."), {
      results <- tryCatch(
        {
          iscrit_gen(
            solv = unlist(actual_solvents),
            fracs = unlist(actual_fractions),
            pres = input$gen_pres,
            temp = input$gen_temp,
            units = input$gen_units %||% "mol",
            tc = input$gen_tc_method,
            pc = input$gen_pc_method
          )
        },
        error = function(e) {
          showNotification(paste(i18n$t("Error calculating general critical params:"), e$message), type = "error")
          return(NULL)
        }
      )

      if (!is.null(results)) {
        output$iscrit_gen_results <- renderUI({
          # Translate statement
          statement_text <- translate_gen_statement(results$statement, i18n_r())

          tagList(
            h5(strong(i18n_r()$t("Result:"))),
            p(style = "white-space: pre-wrap; line-height: 1.8;", HTML(statement_text)),
            DT::renderDataTable({
              req(!is.null(results$results_df))

              # Translate method names in results_df
              results_df <- results$results_df
              results_df$Method <- sapply(results_df$Method, function(m) translate_iscrit_method(m, i18n_r()))

              # Column names translation
              add_prettynames <- c(
                i18n_r()$t("Method"),
                i18n_r()$t("Critical Temperature (K)"),
                i18n_r()$t("Critical Pressure (MPa)")
              )

              dt <- DT::datatable(
                results_df,
                extensions = "Buttons",
                colnames = add_prettynames,
                options = list(
                  dom = "Bfrtip",
                  scrollX = TRUE,
                  language = tablang(),
                  buttons = create_dt_export_buttons(i18n_r, "general_critical_parameters")
                ),
                rownames = FALSE
              )
              numeric_columns <- names(results_df)[sapply(results_df, is.numeric)]
              if (length(numeric_columns) > 0) {
                dt <- dt %>% DT::formatRound(columns = numeric_columns, digits = 2)
              }
              dt
            })
          )
        })
      }
    })
  })

  # Reset Critical Parameters
  observeEvent(input$reset_crit, {
    rv_has_crit_results(FALSE)
    # Reset inputs to defaults
    updateSliderInput(session, "etoh_co2_frac", value = defaults$etoh_co2_frac)
    showNotification(i18n$t("Results cleared."), type = "message")
  })

  # Unified Calculate Critical Parameters handler
  observeEvent(input$calc_crit, {
    active_tab <- input$mixture_type_tabs
    req(active_tab)
    
    if (active_tab == "co2_etoh") {
      # CO2-Ethanol mode
      req(input$etoh_co2_frac, input$shared_pres, input$shared_temp, input$etoh_method)
      cond <- c(.u_inp("shared_pres", "P"), .u_inp("shared_temp", "T"))   # bar, degC
      
      withProgress(message = i18n$t("Calculating CO₂-EtOH Critical Parameters..."), {
        results <- tryCatch({
          iscrit_etoh(
            fracs = input$etoh_co2_frac,
            pres = cond[1],
            temp = cond[2],
            units = "mol",
            method = input$etoh_method
          )
        }, error = function(e) {
          showNotification(paste(i18n$t("Error calculating critical params:"), e$message), type = "error")
          NULL
        })
        
        if (!is.null(results)) {
          rv_has_crit_results(TRUE)
          
          # Capture values at computation time
          co2_frac_val <- input$etoh_co2_frac
          
          output$crit_results <- renderUI({
            # Build mixture description inside renderUI for translation reactivity
            etoh_frac_val <- round(1 - co2_frac_val, 2)
            mixture_desc <- paste0(
              translate_solvent("CarbonDioxide", i18n_r()), " : ",
              translate_solvent("Ethanol", i18n_r()), " = ",
              co2_frac_val, " : ", etoh_frac_val,
              " (", i18n_r()$t("mole fraction"), ")"
            )
            
            statement_text <- translate_etoh_statement(results$statement, i18n_r(), cond)
            
            method_names <- names(results$results)
            
            # Build method result cards
            method_cards <- lapply(method_names, function(method_name) {
              method_data <- results$results[[method_name]]
              display_name <- switch(method_name,
                "CHUEH" = "Chueh-Prausnitz",
                "REDLICH" = "Redlich-Kister",
                method_name
              )
              method_results_text <- gsub("\\{method\\}", display_name, i18n_r()$t("{method} Method Results"))
              div(
                style = "padding: 8px; background-color: #f8f9fa; border-radius: 4px;",
                tags$h5(method_results_text, style = "margin-top: 0;"),
                tags$p(style = "margin-bottom: 4px;", HTML(paste0("<strong>", .u_relab(i18n_r()$t("Critical Temperature (K)")), "</strong> ")), sprintf("%.2f", .uo(method_data["Tc"], "Tabs"))),
                tags$p(style = "margin-bottom: 0;", HTML(paste0("<strong>", .u_relab(i18n_r()$t("Critical Pressure (MPa)")), "</strong> ")), sprintf("%.2f", .uo(method_data["Pc"], "PMPa")))
              )
            })
            
            # Side-by-side if multiple methods, single column otherwise
            if (length(method_cards) > 1) {
              results_row <- fluidRow(
                lapply(seq_along(method_cards), function(idx) {
                  card_style <- if (idx < length(method_cards)) "border-right: 1px solid #dee2e6; padding-right: 15px;" else ""
                  column(width = floor(12 / length(method_cards)), div(style = card_style, method_cards[[idx]]))
                })
              )
            } else {
              results_row <- method_cards[[1]]
            }
            
            tagList(
              p(strong(i18n_r()$t("Mixture:")), mixture_desc),
              h5(strong(i18n_r()$t("Result:"))),
              p(style = "white-space: pre-wrap; line-height: 1.8;", HTML(statement_text)),
              hr(),
              results_row
            )
          })
        }
      })
      
    } else if (active_tab == "gen_mixture") {
      # General mixture mode
      solvents <- rv_gen_solvents()
      fractions <- rv_gen_fractions()
      
      actual_solvents <- lapply(seq_along(solvents), function(i) input[[paste0("gen_solv_", i)]])
      actual_fractions <- as.numeric(lapply(seq_along(fractions), function(i) {
        val <- input[[paste0("gen_frac_", i)]]
        if (is.null(val)) 0 else val
      }))
      
      req(length(actual_solvents) >= 2, length(actual_solvents) <= 3)
      req(all(!is.na(actual_solvents)), all(actual_solvents != ""))
      req(all(!is.na(actual_fractions)), all(actual_fractions >= 0))
      
      if (abs(sum(actual_fractions) - 1) > 0.001) {
        showNotification(i18n$t("Fractions must sum to 1."), type = "error")
        return(NULL)
      }
      
      if (length(unique(actual_solvents)) != length(actual_solvents)) {
        showNotification(i18n$t("Duplicate solvents are not allowed."), type = "error")
        return(NULL)
      }
      
      cond <- c(.u_inp("shared_pres", "P"), .u_inp("shared_temp", "T"))   # bar, degC
      withProgress(message = i18n$t("Calculating Critical Parameters..."), {
        results <- tryCatch({
          iscrit_gen(
            solv = unlist(actual_solvents),
            fracs = unlist(actual_fractions),
            pres = cond[1],
            temp = cond[2],
            units = input$gen_units %||% "mol",
            tc = input$gen_tc_method,
            pc = input$gen_pc_method
          )
        }, error = function(e) {
          showNotification(paste(i18n$t("Error calculating critical params:"), e$message), type = "error")
          NULL
        })
        
        if (!is.null(results)) {
          rv_has_crit_results(TRUE)
          
          # Capture values at computation time
          comp_solvents <- unlist(actual_solvents)
          comp_fractions <- unlist(actual_fractions)
          comp_units <- input$gen_units %||% "mol"
          
          output$crit_results <- renderUI({
            # Build mixture description inside renderUI for translation reactivity
            units_label <- if (comp_units == "mol") i18n_r()$t("mole fraction") else i18n_r()$t("mass fraction")
            translated_solvents <- sapply(comp_solvents, function(s) translate_solvent(s, i18n_r()))
            mixture_desc <- paste0(
              paste(translated_solvents, collapse = " : "), " = ",
              paste(round(comp_fractions, 4), collapse = " : "),
              " (", units_label, ")"
            )
            
            statement_text <- translate_gen_statement(results$statement, i18n_r(), cond)
            
            tagList(
              p(strong(i18n_r()$t("Mixture:")), mixture_desc),
              h5(strong(i18n_r()$t("Result:"))),
              p(style = "white-space: pre-wrap; line-height: 1.8;", HTML(statement_text)),
              DT::renderDataTable({
                req(!is.null(results$results_df))
                results_df <- results$results_df
                results_df$Method <- sapply(results_df$Method, function(m) translate_iscrit_method(m, i18n_r()))
                if (ncol(results_df) >= 3) {                                  # Tc (K), Pc (MPa) -> display units
                  results_df[[2]] <- .uo(results_df[[2]], "Tabs"); results_df[[3]] <- .uo(results_df[[3]], "PMPa") }
                add_prettynames <- c(
                  i18n_r()$t("Method"),
                  .u_relab(i18n_r()$t("Critical Temperature (K)")),
                  .u_relab(i18n_r()$t("Critical Pressure (MPa)"))
                )
                dt <- DT::datatable(
                  results_df,
                  extensions = "Buttons",
                  colnames = add_prettynames,
                  options = list(
                    dom = "Bfrtip",
                    scrollX = TRUE,
                    language = tablang(),
                    buttons = create_dt_export_buttons(i18n_r, "critical_parameters")
                  ),
                  rownames = FALSE
                )
                numeric_columns <- names(results_df)[sapply(results_df, is.numeric)]
                if (length(numeric_columns) > 0) dt <- dt %>% DT::formatRound(columns = numeric_columns, digits = 2)
                dt
              })
            )
          })
        }
      })
    }
  })

  # CO₂-Ethanol "model vs experimental" demo. Computed LAZILY the first time the (collapsed) accordion box is
  # opened — the plot/table outputs suspend while the box is hidden, so expanding it triggers iscrit_demo().
  # No separate "Display and plot data" button is needed.
  demo_results_r <- reactive({
    withProgress(message = i18n$t("Running CO₂-Ethanol Demo..."),
      tryCatch(iscrit_demo(), error = function(e) {
        showNotification(paste(i18n$t("Error running demo:"), e$message), type = "error"); NULL }))
  })
  .demo_method_labels <- function() c("Chueh-Prausnitz" = "Chueh-Prausnitz",
    "Experimental" = i18n_r()$t("Experimental"), "Redlich-Kister" = "Redlich-Kister")
  # demo plot in the display units: Tc (K) / Pc (MPa) data and y-axis label converted (identity under the defaults)
  .demo_plot_u <- function(g, col, q) {
    if (!identical(.u_disp(q), .u_native[[q]]) && !is.null(g$data[[col]])) g$data[[col]] <- .uo(g$data[[col]], q)
    g
  }
  output$iscrit_etoh_demo_tc_plot <- renderPlot({
    demo_results <- demo_results_r(); req(!is.null(demo_results))
    translate_plot_labels(.demo_plot_u(demo_results$plots$Tc, "Tc", "Tabs"), i18n_r(), x = "CO₂ mole fraction",
      y = "Critical Temperature (K)", colour = "Method: ", linetype = "Method: ") +
      ggplot2::labs(y = .u_relab(i18n_r()$t("Critical Temperature (K)"))) +
      ggplot2::scale_colour_manual(values = c("darkred", "darkorange", "darkorange"), labels = .demo_method_labels()) +
      ggplot2::scale_linetype_manual(values = c(4, 1, 1), labels = .demo_method_labels())
  })
  output$iscrit_etoh_demo_pc_plot <- renderPlot({
    demo_results <- demo_results_r(); req(!is.null(demo_results))
    translate_plot_labels(.demo_plot_u(demo_results$plots$Pc, "Pc", "PMPa"), i18n_r(), x = "CO₂ mole fraction",
      y = "Critical Pressure (MPa)", colour = "Method: ", linetype = "Method: ") +
      ggplot2::labs(y = .u_relab(i18n_r()$t("Critical Pressure (MPa)"))) +
      ggplot2::scale_colour_manual(values = c("darkred", "darkorange", "darkorange"), labels = .demo_method_labels()) +
      ggplot2::scale_linetype_manual(values = c(4, 1, 1), labels = .demo_method_labels())
  })
  output$iscrit_etoh_demo_table <- DT::renderDataTable({
    demo_results <- demo_results_r(); req(!is.null(demo_results))
    add_prettynames <- c(i18n_r()$t("Method"), i18n_r()$t("Fraction"), paste0("<i>T</i><sub>c</sub> (", .ul("Tabs"), ")"),
                         paste0("<i>P</i><sub>c</sub> (", if (.u_disp("PMPa") == "MPa") i18n_r()$t("MPa") else .ul("PMPa"), ")"))
    dt_data <- demo_results$data
    if (!is.null(dt_data$Tc)) dt_data$Tc <- .uo(dt_data$Tc, "Tabs")
    if (!is.null(dt_data$Pc)) dt_data$Pc <- .uo(dt_data$Pc, "PMPa")
    dt_data$Method <- my_mapvalues(dt_data$Method, "Experimental", i18n_r()$t("Experimental"), warn_missing = FALSE)
    dt <- DT::datatable(dt_data, extensions = "Buttons", colnames = add_prettynames, escape = FALSE,
      options = list(scrollX = TRUE, paging = TRUE, pageLength = 20,
        lengthMenu = list(c(10, 20, 50, 100, -1), c("10", "20", "50", "100", i18n_r()$t("All"))),
        dom = "Blfrtip", language = tablang(), buttons = create_dt_export_buttons(i18n_r, "co2_ethanol_demo")),
      rownames = FALSE)
    numeric_columns <- names(dt_data)[sapply(dt_data, is.numeric)]
    if (length(numeric_columns) > 0) dt <- dt %>% DT::formatRound(columns = numeric_columns, digits = 2)
    dt
  })

  # Helper renderUI outputs
  output$sfe_aux_tool_crit_params_HELP <- renderUI({
    create_help_modal(i18n_r, "sfe_aux_tool_crit_params_help_en")
  })

  output$sfe_aux_tool_etoh_crit_params_HELP <- renderUI({
    create_help_modal(i18n_r, "sfe_aux_tool_etoh_crit_params_help_en")
  })

  output$sfe_aux_tool_gen_crit_params_HELP <- renderUI({
    create_help_modal(i18n_r, "sfe_aux_tool_gen_crit_params_help_en")
  })

  output$sfe_aux_tool_solvents_db_HELP <- renderUI({
    create_help_modal(i18n_r, "sfe_aux_tool_solvents_db_help_en")
  })

  output$sfe_aux_tool_gcm_chart_HELP <- renderUI({
    create_help_modal(i18n_r, "sfe_aux_tool_gcm_chart_help_en")
  })

  # suspendWhenHidden for renderUI outputs (auto-added)
  outputOptions(output, "gen_solvent_inputs", suspendWhenHidden = FALSE)
  outputOptions(output, "gen_total_fraction_display", suspendWhenHidden = FALSE)
  outputOptions(output, "sfe_aux_tool_crit_params_HELP", suspendWhenHidden = FALSE)
  outputOptions(output, "sfe_aux_tool_etoh_crit_params_HELP", suspendWhenHidden = FALSE)
  outputOptions(output, "sfe_aux_tool_gcm_chart_HELP", suspendWhenHidden = FALSE)
  outputOptions(output, "sfe_aux_tool_gen_crit_params_HELP", suspendWhenHidden = FALSE)
  outputOptions(output, "sfe_aux_tool_solvents_db_HELP", suspendWhenHidden = FALSE)

  # ================= Solubility Source Data viewer =================
  # Bundled raw scCO2 solubility measurements (solubility_source_data()): browse per-compound isotherms with a
  # switchable unit (mole fraction / g-per-kg-CO2 / g-per-L / mass fraction). g/L & g/kg use Span-Wagner density.
  # Persistent DOI per source citation (bundled lookup) + proper citations for internally-tagged sources.
  .ssrc_doi <- reactive(tryCatch(readRDS(system.file("extdata", "solubility", "solubility_source_doi.rds", package = "supeRcrit")), error = function(e) character(0)))
  .ssrc_src_display <- c("Makarov2020_curated" = "Makarov, D. M.; Kalikin, N. N.; Budkov, Y. A.; Gurikov, P.; Kruchinin, S. E.; Jouyban, A.; Kiselev, M. G. Improved Solubility Predictions in scCO₂ Using Thermodynamics-Informed Machine Learning Models. J. Chem. Inf. Model. 65 (2025) 4043-4056.")
  .ssrc_src_label <- function(src) ifelse(src %in% names(.ssrc_src_display), unname(.ssrc_src_display[src]), src)
  # Grammatically-consistent compound display: capitalise the leading word (the Makarov dataset stores many names
  # lowercase), while KEEPING lowercase chemical locant / stereo prefixes (n-, o-, p-, cis-, tert-, ...) and
  # converting ASCII-mangled Greek ("a -"/"b -"/"alpha-"/"beta-") to proper symbols. Idempotent on Title-case names.
  .pretty_compound <- function(x) {
    greek <- c(alpha = "α", beta = "β", gamma = "γ", delta = "δ", omega = "ω",
               a = "α", b = "β", g = "γ")
    locant <- c("n","o","m","p","sec","tert","iso","neo","cis","trans","syn","anti","ortho","meta","para","d","l","dl","r","s","e","z")
    cap1 <- function(z) if (nchar(z)) paste0(toupper(substr(z, 1, 1)), substr(z, 2, nchar(z))) else z
    vapply(unname(x), function(s) {
      if (is.na(s) || !nzchar(s)) return(s)
      m <- regmatches(s, regexec("^([0-9][0-9,'’ .-]*-)([a-z].*)$", s))[[1]]          # "2,4-dichlorophenol"
      if (length(m) == 3) return(paste0(m[2], cap1(m[3])))
      m <- regmatches(s, regexec("^([a-z]) ?-(.*)$", s))[[1]]                              # "a -Cyclodextrin" / "p -Cresol"
      if (length(m) == 3) {
        if (!is.na(greek[m[2]])) return(paste0(greek[[m[2]]], "-", cap1(m[3])))            # mangled Greek -> symbol
        if (m[2] %in% locant)   return(paste0(m[2], "-", cap1(m[3])))                      # single-letter locant (keep lowercase, drop stray space)
      }
      m <- regmatches(s, regexec("^([a-z]+)-(.*)$", s))[[1]]                               # "alpha-tocopherol" / "cis-stilbene"
      if (length(m) == 3) {
        if (!is.na(greek[m[2]])) return(paste0(greek[[m[2]]], "-", cap1(m[3])))
        if (m[2] %in% locant)   return(paste0(m[2], "-", cap1(m[3])))
      }
      if (grepl("^[A-ZΑ-Ωα-ω]", s) || grepl("^[0-9(\\[]", s)) return(s)                    # already capital / Greek symbol / digit / bracket (idempotent)
      cap1(s)                                                                               # plain lowercase name
    }, character(1), USE.NAMES = FALSE)
  }
  ssrc_data <- reactive({
    d <- tryCatch(solubility_source_data(), error = function(e) NULL)
    if (is.null(d) || !nrow(d)) return(NULL)
    d$display <- ifelse(!is.na(d$matched_name) & nzchar(d$matched_name), d$matched_name, d$solute)
    # Merge near-duplicate compound names (case / punctuation variants of the SAME compound): canonical display
    # = the most frequent variant within each normalised group, then capitalise for grammatical consistency, so
    # the picker + filter use ONE properly-capitalised name per compound.
    key <- gsub("[^a-z0-9]", "", tolower(d$display))
    canon <- tapply(d$display, key, function(v) names(sort(table(v), decreasing = TRUE))[1])
    canon[] <- .pretty_compound(canon)
    d$display <- unname(canon[key]); d
  })
  output$ssrc_compound_ui <- renderUI({
    d <- ssrc_data()
    if (is.null(d)) return(div(class = "alert alert-warning", i18n_r()$t("Solubility source dataset not found — reinstall the package.")))
    # Server-side selectize: the (large) compound list is pushed from the server via updateSelectizeInput
    # below rather than embedded in the page, so the client only fetches matching options as the user types.
    selectizeInput(ns("ssrc_compound"), i18n_r()$t("Compound"), choices = NULL, width = "100%")
  })
  # Populate the compound selectize server-side (avoids the "large number of options" client-side warning).
  observeEvent(ssrc_data(), {
    d <- ssrc_data(); req(d)
    comps <- sort(unique(d$display))
    updateSelectizeInput(session, "ssrc_compound", choices = comps,
      selected = if ("Naphthalene" %in% comps) "Naphthalene" else comps[1], server = TRUE)
  }, ignoreNULL = TRUE)
  output$ssrc_units_ui <- renderUI({
    w <- ns("ssrc_units_wrap")
    tags$div(id = w,
      tags$style(HTML(paste0(
        "#", w, " .shiny-options-group{display:grid;grid-template-columns:1fr 1fr;grid-gap:6px 16px;margin-top:6px;align-items:start;}",
        "#", w, " .shiny-options-group .radio{margin:0;min-height:0;}",                 # drop Bootstrap radio margins so the grid aligns
        "#", w, " .shiny-options-group .radio label{font-weight:normal;}"))),
      radioButtons(ns("ssrc_units"), i18n_r()$t("Solubility unit"),
        choiceValues = c("y", "gkg", "gL", "wfrac"),
        choiceNames = list(
          HTML(paste0(i18n_r()$t("Mole fraction"), " (<i>y</i><sub>2</sub>)")),
          HTML(paste0(i18n_r()$t("g solute / kg"), " CO<sub>2</sub>")),
          HTML("g / L"),
          HTML(i18n_r()$t("Mass fraction"))),
        selected = "y"))
  })
  outputOptions(output, "ssrc_compound_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "ssrc_units_ui", suspendWhenHidden = FALSE)

  ssrc_sel <- reactive({
    d <- ssrc_data(); req(d, input$ssrc_compound)
    s <- d[d$display == input$ssrc_compound, , drop = FALSE]
    if (!isTRUE(input$ssrc_cosolv)) s <- s[is.na(s$cosolvent), , drop = FALSE]
    s[is.finite(s$y) & s$y > 0 & is.finite(s$P_bar) & is.finite(s$T_K), , drop = FALSE]
  })
  output$ssrc_has <- reactive({ s <- tryCatch(ssrc_sel(), error = function(e) NULL); !is.null(s) && nrow(s) > 0 })
  outputOptions(output, "ssrc_has", suspendWhenHidden = FALSE)

  # convert mole fraction y -> selected unit (MW from the dataset, NA-safe; CO2 density from Span-Wagner)
  .ssrc_conv <- function(s, unit) {
    y <- s$y; mw <- suppressWarnings(as.numeric(s$mw)); if (unit == "y") return(y)
    rho <- mapply(function(P, T) tryCatch(unname(co2dens(P, T - 273.15, "g/L", "spanwagner")[["rho"]]), error = function(e) NA_real_),
                  s$P_bar, s$T_K)                                                   # g/L
    switch(unit, gkg = y * mw / ((1 - y) * 44.01) * 1000, gL = y * (mw / 44.01) * rho,
           wfrac = y * mw / (y * mw + (1 - y) * 44.01))
  }
  .ssrc_ylab <- function(unit) switch(unit, y = "<i>y</i><sub>2</sub> (mole fraction)", gkg = "g / kg CO<sub>2</sub>",
                                      gL = "solubility (g / L)", wfrac = "mass fraction", "<i>y</i><sub>2</sub>")

  # isotherm label: "313 K" under the default units, else the absolute temperature in the preferred unit
  .ssrc_tlab <- function(T_K) { un <- .u_disp("Tabs")
    if (un == "K") sprintf("%.0f K", T_K) else paste0(sprintf("%.0f", .uo(T_K, "Tabs", un)), " ", .ul("Tabs", un)) }
  output$ssrc_plot <- plotly::renderPlotly({
    s <- ssrc_sel(); req(nrow(s) > 0); unit <- input$ssrc_units %||% "y"
    s$val <- .ssrc_conv(s, unit); s <- s[is.finite(s$val) & s$val > 0, , drop = FALSE]; req(nrow(s) > 0)
    # Colour + legend by isotherm (temperature), but draw ONE line per (isotherm, SOURCE) so different studies
    # measured at the same nominal temperature are NOT connected into a single zig-zagging curve (the apparent
    # "inconsistency" — it is really inter-study scatter). Hover shows the proper source citation.
    s$tgrp  <- paste0(.ssrc_tlab(s$T_K), ifelse(is.na(s$cosolvent), "", paste0(" +", s$cosolvent)))
    s$trace <- paste0(s$tgrp, "||", s$source)
    s <- s[order(s$T_K, s$source, s$P_bar), ]
    temps <- unique(s$tgrp[order(s$T_K)])
    pal <- stats::setNames(grDevices::hcl.colors(max(length(temps), 2L), "Spectral"), temps)
    p <- plotly::plot_ly(); seen <- character(0)
    for (tr in unique(s$trace)) {
      sg <- s[s$trace == tr, , drop = FALSE]; tg <- sg$tgrp[1]
      show <- !(tg %in% seen); seen <- c(seen, tg)
      p <- plotly::add_trace(p, x = .uo(sg$P_bar, "P"), y = sg$val, name = tg, legendgroup = tg, showlegend = show,
        type = "scatter", mode = "markers+lines",
        line = list(color = pal[[tg]]), marker = list(color = pal[[tg]], size = 5),
        text = .ssrc_src_label(sg$source), hoverinfo = "x+y+name+text")
    }
    plotly::layout(p, xaxis = list(title = paste0("<i>P</i> (", .ul("P"), ")")),
      yaxis = list(title = .ssrc_ylab(unit), type = if (isTRUE(input$ssrc_logy)) "log" else "linear"),
      legend = list(title = list(text = i18n_r()$t("Isotherm / system"))), title = input$ssrc_compound)
  })
  outputOptions(output, "ssrc_plot", suspendWhenHidden = FALSE)

  output$ssrc_info <- renderUI({
    d <- ssrc_data(); req(d, input$ssrc_compound); s <- ssrc_sel()
    all_s <- d[d$display == input$ssrc_compound, ]; mw <- suppressWarnings(as.numeric(all_s$mw[1]))
    if (!nrow(s)) return(HTML(paste0("<i>", i18n_r()$t("No pure-CO₂ points (enable co-solvent systems)."), "</i>")))
    HTML(paste0(
      "<b>", i18n_r()$t("Points"), ":</b> ", nrow(s), " &nbsp; <b>", i18n_r()$t("Sources"), ":</b> ", length(unique(all_s$source)),
      "<br><b><i>T</i>:</b> ", sprintf("%.0f–%.0f %s", .uo(min(s$T_K), "Tabs"), .uo(max(s$T_K), "Tabs"), .ul("Tabs")),
      " &nbsp; <b><i>P</i>:</b> ", sprintf("%.0f–%.0f %s", .uo(min(s$P_bar), "P"), .uo(max(s$P_bar), "P"), .ul("P")),
      "<br><b><i>M</i><sub>W</sub>:</b> ", if (is.finite(mw)) sprintf("%.2f g/mol", mw) else i18n_r()$t("unknown (mole fraction only)")))
  })
  outputOptions(output, "ssrc_info", suspendWhenHidden = FALSE)

  output$ssrc_table <- DT::renderDataTable({
    s <- ssrc_sel(); req(nrow(s) > 0)
    doi_map <- .ssrc_doi(); lab <- .ssrc_src_label(s$source)            # proper citation (override tagged sources)
    doi <- unname(doi_map[s$source])
    src_cell <- ifelse(!is.na(doi) & nzchar(doi),                       # persistent DOI link when known
      sprintf('<a href="https://doi.org/%s" target="_blank" rel="noopener">%s</a>', doi, htmltools::htmlEscape(lab)),
      htmltools::htmlEscape(lab))
    tab <- data.frame(Source = src_cell, T = round(.uo(s$T_K, "Tabs"), 1), P = round(.uo(s$P_bar, "P"), 1),
      y2 = signif(s$y, 4), gkg = signif(.ssrc_conv(s, "gkg"), 4),
      Cosolvent = ifelse(is.na(s$cosolvent), "", s$cosolvent), Phase = ifelse(is.na(s$phase), "", s$phase),
      check.names = FALSE, stringsAsFactors = FALSE)
    DT::datatable(tab, rownames = FALSE, escape = FALSE, extensions = "Buttons",
      colnames = c(i18n_r()$t("Source"), paste0("<i>T</i> (", .ul("Tabs"), ")"), paste0("<i>P</i> (", .ul("P"), ")"), "<i>y</i><sub>2</sub>",
                   "g / kg CO<sub>2</sub>", i18n_r()$t("Cosolvent"), i18n_r()$t("Phase")),
      options = list(pageLength = 10, scrollX = TRUE, dom = "Bfrtip", language = tablang(),
        buttons = create_dt_export_buttons(i18n_r, "solubility_source_data"),   # Copy / CSV / Excel / PDF (strips the link HTML)
        columnDefs = list(list(targets = 0, width = "340px"))))                 # widen Source for the full citation
  })

  # ggplot twin of the isotherm plot, for the "Export plot (PDF)" download (plotly has no server-side PDF).
  # Same source-separated isotherms as the on-screen plotly; matches the LLE per-plot ggsave approach.
  .ssrc_ylab_plain <- function(unit) switch(unit, y = "y2 (mole fraction)", gkg = "g / kg CO2",
                                            gL = "solubility (g / L)", wfrac = "mass fraction", "y2")
  ssrc_gg <- reactive({
    s <- ssrc_sel(); req(nrow(s) > 0); unit <- input$ssrc_units %||% "y"
    s$val <- .ssrc_conv(s, unit); s <- s[is.finite(s$val) & s$val > 0, , drop = FALSE]; req(nrow(s) > 0)
    s$tgrp <- paste0(.ssrc_tlab(s$T_K), ifelse(is.na(s$cosolvent), "", paste0(" +", s$cosolvent)))
    s$trace <- paste0(s$tgrp, "||", s$source)
    s <- s[order(s$T_K, s$source, s$P_bar), ]
    s$tgrp <- factor(s$tgrp, levels = unique(s$tgrp))
    s$P_disp <- .uo(s$P_bar, "P")
    g <- ggplot2::ggplot(s, ggplot2::aes(x = P_disp, y = val, colour = tgrp, group = trace)) +
      ggplot2::geom_line(linewidth = 0.5) + ggplot2::geom_point(size = 1.3) +
      ggplot2::labs(x = paste0("P (", .ul("P"), ")"), y = .ssrc_ylab_plain(unit), colour = i18n_r()$t("Isotherm / system"),
                    title = input$ssrc_compound) +
      ggplot2::theme_minimal(base_size = 12)
    if (isTRUE(input$ssrc_logy)) g <- g + ggplot2::scale_y_log10()
    g
  })
  output$ssrc_plot_export <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp(paste0("solubility_plot_", gsub("[^A-Za-z0-9]", "_", input$ssrc_compound %||% "data"))), ".pdf"),
    content = function(file) { g <- tryCatch(ssrc_gg(), error = function(e) NULL); req(!is.null(g))
      ggplot2::ggsave(file, plot = g, device = cairo_pdf, width = 10, height = 7, units = "in") },
    contentType = "application/pdf")

  # Full-data CSV export: proper source citation (NOT the "Makarov2020_curated" tag), DOI, prettified compound
  # name, all unit conversions, and a UTF-8 BOM so Excel renders the symbols / citations correctly.
  output$ssrc_export <- downloadHandler(
    filename = function() paste0("solubility_", gsub("[^A-Za-z0-9]", "_", input$ssrc_compound %||% "data"), ".csv"),
    content = function(file) { s <- ssrc_sel(); doi_map <- .ssrc_doi()
      out <- data.frame(
        Compound = s$display, Source = .ssrc_src_label(s$source), DOI = unname(doi_map[s$source]),
        Cosolvent = s$cosolvent, T_K = .uo(s$T_K, "Tabs"), P_bar = .uo(s$P_bar, "P"), y2_mole_fraction = s$y,
        g_per_kg_CO2 = .ssrc_conv(s, "gkg"), g_per_L = .ssrc_conv(s, "gL"),
        mass_fraction = .ssrc_conv(s, "wfrac"), phase = s$phase,
        check.names = FALSE, stringsAsFactors = FALSE)
      names(out)[names(out) == "T_K"] <- .u_csv("T_K", "Tabs"); names(out)[names(out) == "P_bar"] <- .u_csv("P_bar", "P")
      con <- file(file, "wb"); on.exit(close(con), add = TRUE)
      writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
      tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
      utils::write.csv(out, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con) },
    contentType = "text/csv")

  # ================= Fit Solubility Data =================
  # Fits the semi-empirical density-based correlations (solub_corr_compare(); mole-fraction basis, Span-Wagner
  # CO2 density) to the user's measured data or to a compound from the bundled source data, ranks them, predicts
  # with extrapolation flags, and anchors a predictive engine (CSP / openCOSMO-RS-Phi / Makarov ML) to chosen
  # measured rows (solub_calibrate()). The solub_* functions are reached through ::: so the app also works before
  # the package NAMESPACE is regenerated (they are @export-tagged in R/solub_correlations.R).
  .sc_compare   <- function(...) supeRcrit:::solub_corr_compare(...)
  .sc_predict   <- function(...) supeRcrit:::solub_corr_predict(...)
  .sc_calibrate <- function(...) supeRcrit:::solub_calibrate(...)
  .sc_models_df <- function() supeRcrit:::solub_corr_models()
  MW_CO2 <- 44.01

  sfit_model_label <- function(m) {
    lab <- c(chrastil = "Chrastil (1982)",
             chrastil_cs = paste0("Chrastil + ", i18n_r()$t("co-solvent"), " (González et al. 2001)"),
             del_valle_aguilera = "del Valle–Aguilera (1988)", adachi_lu = "Adachi–Lu (1983)",
             mst = "Méndez-Santiago–Teja (1999)", bartle = "Bartle et al. (1991)",
             kumar_johnston = "Kumar–Johnston (1988)")[m]
    unname(ifelse(is.na(lab), m, lab))
  }
  sfit_fmt <- function(x, d = 4) ifelse(is.finite(x), formatC(signif(x, d), format = "g", digits = d), "—")

  # raw table (T, P, S, x_cs) + how it was obtained; `basis = "source"` = already K + mole fraction
  sfit_raw <- reactiveVal(NULL)
  sfit_last_text <- reactiveVal("")
  sfit_state <- reactiveValues(cmp = NULL, data = NULL, warn = character(0), pred = NULL, cal = NULL,
                               compound = "", units = NULL)

  # ---- parsing ----
  .sfit_parse_text <- function(txt) {
    if (is.null(txt) || !nzchar(trimws(txt))) return(NULL)
    lines <- trimws(strsplit(txt, "\r?\n")[[1]])
    lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
    if (!length(lines)) return(NULL)
    sep <- if (any(grepl("\t", lines))) "\t" else if (any(grepl(";", lines))) ";" else if (any(grepl(",", lines))) "," else ""
    dec <- if (sep != "," && any(grepl("[0-9],[0-9]", lines))) "," else "."
    first <- strsplit(lines[1], if (sep == "") "[[:space:]]+" else sep, perl = TRUE)[[1]]
    has_header <- any(grepl("[A-Za-z]", gsub("(?<=[0-9.])[eE][-+]?[0-9]+", "", first, perl = TRUE)))
    df <- tryCatch(utils::read.table(text = lines, sep = sep, dec = dec, header = has_header, stringsAsFactors = FALSE,
                                     strip.white = TRUE, check.names = FALSE, comment.char = "", quote = "\"'",
                                     fill = TRUE, colClasses = "character"),
                   error = function(e) NULL)
    if (is.null(df) || ncol(df) < 3) return(NULL)
    num <- function(v) suppressWarnings(as.numeric(gsub(",", ".", trimws(v), fixed = TRUE)))
    nm <- tolower(names(df)); idx <- c(T = 1L, P = 2L, S = 3L, X = if (ncol(df) >= 4) 4L else NA_integer_)
    if (has_header) {
      g <- function(pat, excl = integer(0)) { h <- setdiff(grep(pat, nm, perl = TRUE), excl); if (length(h)) h[1] else NA_integer_ }
      iX <- g("x_?cs|^x$|cosol|co-sol|entrain|modifier|ethanol|etoh")
      iT <- g("^t\\b|^t[ _(\\[]|^t$|temp", iX); iP <- g("^p\\b|^p[ _(\\[]|^p$|pres", c(iX, iT))
      iS <- g("solub|^s\\b|^s[ _(\\[]|^s$|^y|^x2|frac|conc|g/", c(iX, iT, iP))
      if (all(is.finite(c(iT, iP, iS)))) idx <- c(T = iT, P = iP, S = iS, X = iX)
    }
    out <- data.frame(T = num(df[[idx[["T"]]]]), P = num(df[[idx[["P"]]]]), S = num(df[[idx[["S"]]]]),
                      x_cs = if (is.finite(idx[["X"]])) num(df[[idx[["X"]]]]) else NA_real_)
    out <- out[!(is.na(out$T) & is.na(out$P) & is.na(out$S)), , drop = FALSE]
    if (!nrow(out)) NULL else out
  }
  .sfit_rho <- function(T_K, P_bar) mapply(function(P, T) tryCatch(suppressWarnings(
    unname(co2dens(P, T - 273.15, "g/L", "spanwagner")[["rho"]])), error = function(e) NA_real_), P_bar, T_K)
  .sfit_to_y <- function(S, unit, mw, T_K, P_bar) {
    switch(unit,
      y = S,
      gkg = { n <- S / 1000 / mw; n / (n + 1 / MW_CO2) },                           # g solute per kg CO2
      gL  = { n <- S / mw; n / (n + .sfit_rho(T_K, P_bar) / MW_CO2) },              # g solute per L of CO2
      S)
  }
  .sfit_gkg <- function(y, mw) if (is.finite(mw) && mw > 0) y * mw / ((1 - y) * MW_CO2) * 1000 else rep(NA_real_, length(y))
  .sfit_table_text <- function(df) {
    has_x <- any(is.finite(df$x_cs) & df$x_cs > 0)
    hdr <- if (has_x) "T\tP\tS\tx_cs" else "T\tP\tS"
    rows <- vapply(seq_len(nrow(df)), function(i) paste(c(signif(df$T[i], 6), signif(df$P[i], 6), signif(df$S[i], 6),
      if (has_x) signif(df$x_cs[i], 4)), collapse = "\t"), character(1))
    paste(c(hdr, rows), collapse = "\n")
  }

  # ---- inputs: text / file / example / source data ----
  observeEvent(input$sfit_text, {
    txt <- input$sfit_text %||% ""
    if (identical(txt, sfit_last_text())) return()                    # our own programmatic update echoing back
    sfit_last_text(txt)
    df <- .sfit_parse_text(txt)
    sfit_raw(if (is.null(df)) NULL else list(df = df, basis = "user", compound = isolate(input$sfit_compound_name) %||% "",
                                             P_unit = isolate(.u_disp("P"))))
  }, ignoreInit = TRUE)
  .sfit_set_text <- function(txt) { sfit_last_text(txt); updateTextAreaInput(session, "sfit_text", value = txt) }
  observeEvent(input$sfit_file, {
    f <- input$sfit_file; req(f)
    txt <- tryCatch(paste(readLines(f$datapath[1], warn = FALSE, encoding = "UTF-8"), collapse = "\n"), error = function(e) NULL)
    df <- .sfit_parse_text(txt)
    if (is.null(df)) { showNotification(i18n_r()$t("Could not read the file: need at least three numeric columns (T, P, solubility)."), type = "error"); return() }
    .sfit_set_text(txt); sfit_raw(list(df = df, basis = "user", compound = tools::file_path_sans_ext(f$name[1]), P_unit = .u_disp("P")))
    showNotification(sprintf(i18n_r()$t("Loaded %d data rows."), nrow(df)), type = "message", duration = 3)
  })
  # Example: caffeine in pure CO2 (Johannsen & Brunner), loaded from the bundled source data in deg C + g/kg CO2
  # so the unit conversion is exercised.
  observeEvent(input$sfit_example, {
    d <- ssrc_data(); req(d)
    s <- d[which(tolower(d$display) == "caffeine" & is.na(d$cosolvent) & is.finite(d$y) & grepl("Johannsen", d$source)), , drop = FALSE]
    if (!nrow(s)) s <- d[which(tolower(d$display) == "caffeine" & is.na(d$cosolvent) & is.finite(d$y)), , drop = FALSE]
    req(nrow(s) > 0)
    mw <- suppressWarnings(as.numeric(s$mw[1])); if (!is.finite(mw)) mw <- 194.19
    df <- data.frame(T = round(s$T_K - 273.15, 2), P = .uo(s$P_bar, "P"), S = signif(.sfit_gkg(s$y, mw), 5), x_cs = NA_real_)
    updateRadioButtons(session, "sfit_T_unit", selected = "C"); updateRadioButtons(session, "sfit_S_unit", selected = "gkg")
    updateNumericInput(session, "sfit_mw", value = mw); updateTextInput(session, "sfit_compound_name", value = "Caffeine")
    .sfit_set_text(.sfit_table_text(df))
    sfit_raw(list(df = df, basis = "example", compound = "Caffeine", mw = mw, P_unit = .u_disp("P")))
  })

  output$sfit_src_compound_ui <- renderUI({
    selectizeInput(ns("sfit_src_compound"), i18n_r()$t("Compound"), choices = NULL, width = "100%")
  })
  outputOptions(output, "sfit_src_compound_ui", suspendWhenHidden = FALSE)
  observeEvent(ssrc_data(), {
    d <- ssrc_data(); req(d)
    comps <- sort(unique(d$display[is.finite(d$y) & d$y > 0]))
    updateSelectizeInput(session, "sfit_src_compound", choices = comps,
      selected = if ("Caffeine" %in% comps) "Caffeine" else comps[1], server = TRUE)
  }, ignoreNULL = TRUE)
  sfit_src_rows <- reactive({
    d <- ssrc_data(); req(d, input$sfit_src_compound)
    s <- d[d$display == input$sfit_src_compound & is.finite(d$y) & d$y > 0 & is.finite(d$T_K) & is.finite(d$P_bar), , drop = FALSE]
    if (!isTRUE(input$sfit_src_cosolv)) s <- s[is.na(s$cosolvent), , drop = FALSE]
    s
  })
  output$sfit_src_source_ui <- renderUI({
    s <- tryCatch(sfit_src_rows(), error = function(e) NULL)
    if (is.null(s) || !nrow(s)) return(div(class = "text-muted", style = "margin-bottom:8px;", i18n_r()$t("No measured points for this selection.")))
    tb <- sort(table(s$source), decreasing = TRUE)
    lab <- .ssrc_src_label(names(tb)); lab <- ifelse(nchar(lab) > 70, paste0(substr(lab, 1, 67), "..."), lab)
    choices <- c(stats::setNames("__all__", sprintf("%s (%d)", i18n_r()$t("All sources"), nrow(s))),
                 stats::setNames(names(tb), sprintf("%s (%d)", lab, as.integer(tb))))
    sel <- isolate(input$sfit_src_source); if (is.null(sel) || !sel %in% choices) sel <- names(tb)[1]
    selectInput(ns("sfit_src_source"), i18n_r()$t("Source"), choices = choices, selected = sel, width = "100%")
  })
  outputOptions(output, "sfit_src_source_ui", suspendWhenHidden = FALSE)

  # Parse "x mol %" co-solvent fractions (mole basis only) -> mole fraction; anything else -> NA
  .sfit_parse_xcs <- function(v) {
    x <- suppressWarnings(as.numeric(sub("^\\s*([0-9.]+)\\s*mol\\s*%.*$", "\\1", v)))
    x[!grepl("mol\\s*%", v %||% "")] <- NA_real_
    x / 100
  }
  .sfit_load_source <- function(s, compound) {
    if (is.null(s) || !nrow(s)) { showNotification(i18n_r()$t("No measured points for this selection."), type = "warning"); return(FALSE) }
    xcs <- ifelse(is.na(s$cosolvent), 0, .sfit_parse_xcs(s$cosolvent_fraction))
    drop <- !is.finite(xcs)
    if (any(drop)) showNotification(sprintf(i18n_r()$t("%d co-solvent point(s) without a mol %% fraction were skipped."), sum(drop)),
                                    type = "warning", duration = 5)
    s <- s[!drop, , drop = FALSE]; xcs <- xcs[!drop]
    if (!nrow(s)) return(FALSE)
    if (length(unique(stats::na.omit(s$cosolvent))) > 1)
      showNotification(i18n_r()$t("The selection mixes different co-solvents; consider fitting one source at a time."), type = "warning", duration = 6)
    keep <- !duplicated(data.frame(s$T_K, s$P_bar, s$y, xcs)); s <- s[keep, , drop = FALSE]; xcs <- xcs[keep]
    df <- data.frame(T = s$T_K, P = .uo(s$P_bar, "P"), S = s$y, x_cs = if (any(xcs > 0)) xcs else NA_real_)
    mw <- suppressWarnings(as.numeric(s$mw[1]))
    updateRadioButtons(session, "sfit_T_unit", selected = "K"); updateRadioButtons(session, "sfit_S_unit", selected = "y")
    if (is.finite(mw)) updateNumericInput(session, "sfit_mw", value = round(mw, 3))
    updateTextInput(session, "sfit_compound_name", value = compound)
    .sfit_set_text(.sfit_table_text(df))
    sfit_raw(list(df = df, basis = "source", compound = compound, mw = mw, P_unit = .u_disp("P")))
    TRUE
  }
  observeEvent(input$sfit_src_load, {
    s <- tryCatch(sfit_src_rows(), error = function(e) NULL)
    src <- input$sfit_src_source %||% "__all__"
    if (!is.null(s) && src != "__all__") s <- s[s$source == src, , drop = FALSE]
    if (.sfit_load_source(s, input$sfit_src_compound %||% ""))
      showNotification(sprintf(i18n_r()$t("Loaded %d data rows."), nrow(sfit_raw()$df)), type = "message", duration = 3)
  })
  # "Fit correlations" button in the source-data viewer: take the plotted points (largest source) over here
  observeEvent(input$ssrc_to_fit, {
    s <- tryCatch(ssrc_sel(), error = function(e) NULL); req(!is.null(s), nrow(s) > 0)
    top <- names(sort(table(s$source), decreasing = TRUE))[1]
    if (.sfit_load_source(s[s$source == top, , drop = FALSE], input$ssrc_compound %||% "")) {
      updateSelectizeInput(session, "sfit_src_compound", choices = sort(unique(ssrc_data()$display)), selected = input$ssrc_compound, server = TRUE)
      updateTabsetPanel(session, "aux_tools_tabset", selected = "solub_fit")
      showNotification(sprintf(i18n_r()$t("Loaded %d points from: %s"), nrow(sfit_raw()$df), .ssrc_src_label(top)), type = "message", duration = 5)
    }
  })
  # the user re-interprets the table's units -> treat it as user data from now on
  observeEvent(list(input$sfit_T_unit, input$sfit_S_unit), {
    r <- sfit_raw(); if (is.null(r) || r$basis == "user") return()
    want <- if (r$basis == "source") c("K", "y") else c("C", "gkg")
    if (!identical(c(input$sfit_T_unit, input$sfit_S_unit), want)) { r$basis <- "user"; sfit_raw(r) }
  }, ignoreInit = TRUE)

  # temperature-unit choices of the measured table: degF offered when it is the preference (or already chosen)
  .sfit_T_choices <- function() {
    ch <- c("°C" = "C", "K" = "K")
    if (units_pref()$T == "F" || identical(isolate(input$sfit_T_unit), "F")) ch <- c(ch, "°F" = "F")
    ch
  }
  # pressures of the measured table are in the preferred unit: convert the loaded table when the preference changes
  observeEvent(units_pref()$P, {
    r <- sfit_raw(); new <- units_pref()$P
    if (is.null(r) || is.null(r$df) || identical(r$P_unit %||% "bar", new)) return()
    r$df$P <- .uo(.ui(r$df$P, "P", r$P_unit %||% "bar"), "P", new); r$P_unit <- new
    .sfit_set_text(.sfit_table_text(r$df)); sfit_raw(r)
  }, ignoreInit = TRUE)
  output$sfit_units_ui <- renderUI({
    tagList(
      fluidRow(
        column(5, radioButtons(ns("sfit_T_unit"), i18n_r()$t("Temperature unit"), inline = TRUE,
          choices = .sfit_T_choices(), selected = isolate(input$sfit_T_unit) %||% units_pref()$T)),
        column(7, textInput(ns("sfit_compound_name"), i18n_r()$t("Compound name (optional)"),
          value = isolate(input$sfit_compound_name) %||% ""))),
      radioButtons(ns("sfit_S_unit"), i18n_r()$t("Solubility unit"), inline = TRUE,
        choiceValues = c("y", "gkg", "gL"),
        choiceNames = list(HTML(paste0(i18n_r()$t("Mole fraction"), " (<i>y</i><sub>2</sub>)")),
                           HTML(paste0(i18n_r()$t("g solute / kg"), " CO<sub>2</sub>")), HTML("g / L")),
        selected = isolate(input$sfit_S_unit) %||% "y"),
      conditionalPanel(sprintf("input['%s'] != 'y'", ns("sfit_S_unit")),
        numericInput(ns("sfit_mw"), HTML(paste0(i18n_r()$t("Solute molar mass"), " (g/mol)")),
          value = isolate(input$sfit_mw) %||% NA, min = 1, step = 0.01)),
      tags$small(class = "text-muted",
        .u_relab(i18n_r()$t("Columns: temperature, pressure (bar), solubility and optionally the co-solvent mole fraction x_cs (0-1). g/kg and g/L are converted to mole fraction with the Span-Wagner CO2 density.")))
    )
  })
  outputOptions(output, "sfit_units_ui", suspendWhenHidden = FALSE)

  # ---- the working data set (one row per input row, in K / bar / mole fraction) ----
  sfit_data <- reactive({
    r <- sfit_raw(); if (is.null(r) || is.null(r$df) || !nrow(r$df)) return(NULL)
    raw <- r$df
    if (r$basis == "source") { tu <- "K"; su <- "y" }
    else if (r$basis == "example") { tu <- "C"; su <- "gkg" }
    else { tu <- input$sfit_T_unit %||% "C"; su <- input$sfit_S_unit %||% "y" }
    mw <- suppressWarnings(as.numeric(if (r$basis == "user") input$sfit_mw else (r$mw %||% input$sfit_mw)))
    if (length(mw) != 1 || !is.finite(mw)) mw <- NA_real_
    T_K <- if (tu == "C") raw$T + 273.15 else if (tu == "F") (raw$T - 32) * 5 / 9 + 273.15 else raw$T
    P_bar <- .ui(raw$P, "P", r$P_unit %||% "bar")                       # table pressures are in the display unit
    y <- if (su != "y" && !is.finite(mw)) rep(NA_real_, nrow(raw)) else .sfit_to_y(raw$S, su, mw, T_K, P_bar)
    x <- ifelse(is.finite(raw$x_cs), raw$x_cs, 0)
    d <- data.frame(row = seq_len(nrow(raw)), T_K = T_K, P_bar = P_bar, S = raw$S, y = y, x_cs = x)
    d$valid <- is.finite(d$T_K) & d$T_K > 0 & is.finite(d$P_bar) & d$P_bar > 0 & is.finite(d$y) & d$y > 0 & d$y < 1 & d$x_cs >= 0 & d$x_cs < 1
    attr(d, "units") <- list(T = tu, S = su, mw = mw, needs_mw = su != "y" && !is.finite(mw))
    d
  })

  output$sfit_data_info <- renderUI({
    d <- sfit_data()
    if (is.null(d)) return(div(class = "text-muted", style = "padding:6px 0;",
      i18n_r()$t("Paste data, upload a file or load a compound from the source data.")))
    u <- attr(d, "units"); nv <- sum(d$valid)
    tagList(
      if (isTRUE(u$needs_mw)) div(class = "alert alert-warning", style = "padding:6px 10px;",
        i18n_r()$t("Enter the solute molar mass to convert g/kg or g/L to mole fraction.")),
      tags$p(style = "margin-bottom:4px;", HTML(sprintf("<b>%s:</b> %d &nbsp; <b>%s:</b> %d%s",
        i18n_r()$t("Rows"), nrow(d), i18n_r()$t("Valid points"), nv,
        if (nv) sprintf(" &nbsp; <b><i>T</i>:</b> %.1f–%.1f %s &nbsp; <b><i>P</i>:</b> %.0f–%.0f %s",
          .uo(min(d$T_K[d$valid]), "Tabs"), .uo(max(d$T_K[d$valid]), "Tabs"), .ul("Tabs"),
          .uo(min(d$P_bar[d$valid]), "P"), .uo(max(d$P_bar[d$valid]), "P"), .ul("P")) else ""))))
  })
  output$sfit_data_table <- DT::renderDataTable({
    d <- sfit_data(); req(d)
    u <- attr(d, "units")
    sh <- switch(u$S, y = "<i>y</i><sub>2</sub>", gkg = "g / kg CO<sub>2</sub>", gL = "g / L", "S")
    tab <- data.frame(row = d$row, T = round(.uo(d$T_K, "Tabs"), 2), P = signif(.uo(d$P_bar, "P"), 5), S = signif(d$S, 5), y = signif(d$y, 4),
                      x = signif(d$x_cs, 4), ok = ifelse(d$valid, "✓", "✗"), stringsAsFactors = FALSE)
    DT::datatable(tab, rownames = FALSE, escape = FALSE, selection = "none",
      colnames = c("#", paste0("<i>T</i> (", .ul("Tabs"), ")"), paste0("<i>P</i> (", .ul("P"), ")"), paste0(i18n_r()$t("Input"), " (", sh, ")"),
                   "<i>y</i><sub>2</sub> (mol/mol)", "<i>x</i><sub>cs</sub>", i18n_r()$t("Valid")),
      options = list(pageLength = 8, scrollX = TRUE, dom = "tip", language = tablang(),
                     columnDefs = list(list(className = "dt-center", targets = "_all"))))
  })

  sfit_has_cs <- reactive({ d <- sfit_data(); !is.null(d) && any(d$valid) && all(d$x_cs[d$valid] > 0) })
  output$sfit_models_ui <- renderUI({
    md <- .sc_models_df()
    keys <- md$model; if (!sfit_has_cs()) keys <- setdiff(keys, md$model[md$needs_cosolvent])
    prev <- isolate(input$sfit_models); sel <- if (is.null(prev)) keys else intersect(prev, keys)
    if (sfit_has_cs() && !"chrastil_cs" %in% (prev %||% character(0))) sel <- union(sel, "chrastil_cs")
    d <- sfit_data(); any_cs <- !is.null(d) && any(d$x_cs[d$valid] > 0)
    tagList(
      checkboxGroupInput(ns("sfit_models"), i18n_r()$t("Correlations to fit"),
        choices = stats::setNames(keys, vapply(keys, sfit_model_label, character(1))), selected = sel),
      if (any_cs) tags$small(class = "text-muted", i18n_r()$t("Co-solvent data: the Mendez-Santiago-Teja model adds a D x_cs term; Chrastil + co-solvent needs x_cs > 0 at every point.")))
  })
  outputOptions(output, "sfit_models_ui", suspendWhenHidden = FALSE)

  # ---- fit ----
  observeEvent(input$sfit_run, {
    d <- sfit_data()
    if (is.null(d)) { showNotification(i18n_r()$t("Paste data, upload a file or load a compound from the source data."), type = "error"); return() }
    if (isTRUE(attr(d, "units")$needs_mw)) { showNotification(i18n_r()$t("Enter the solute molar mass to convert g/kg or g/L to mole fraction."), type = "error"); return() }
    dv <- d[d$valid, , drop = FALSE]
    if (nrow(dv) < 4) { showNotification(i18n_r()$t("At least 4 valid data points are needed."), type = "error"); return() }
    models <- input$sfit_models %||% character(0)
    if (!all(dv$x_cs > 0)) models <- setdiff(models, "chrastil_cs")
    if (!length(models)) { showNotification(i18n_r()$t("Select at least one correlation."), type = "error"); return() }
    warns <- character(0)
    cmp <- withProgress(message = i18n_r()$t("Fitting correlations..."), value = 0.4, {
      tryCatch(withCallingHandlers(
        suppressMessages(.sc_compare(data.frame(T = dv$T_K, P = dv$P_bar, y = dv$y, x_cs = dv$x_cs), models = models)),
        warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }),
        error = function(e) e)
    })
    if (inherits(cmp, "error")) {
      showNotification(paste(i18n_r()$t("Fit failed:"), conditionMessage(cmp)), type = "error", duration = 8); return() }
    if (length(cmp$errors)) warns <- c(warns, paste0(names(cmp$errors), ": ", cmp$errors))
    sfit_state$cmp <- cmp; sfit_state$data <- dv; sfit_state$warn <- unique(warns)
    sfit_state$pred <- NULL; sfit_state$cal <- NULL
    sfit_state$compound <- input$sfit_compound_name %||% (sfit_raw()$compound %||% "")
    sfit_state$units <- attr(d, "units")
  })

  output$sfit_has_results <- reactive({ !is.null(sfit_state$cmp) })
  outputOptions(output, "sfit_has_results", suspendWhenHidden = FALSE)
  output$sfit_has_cal <- reactive({ !is.null(sfit_state$cal) })
  outputOptions(output, "sfit_has_cal", suspendWhenHidden = FALSE)

  output$sfit_warn_ui <- renderUI({
    w <- sfit_state$warn; if (!length(w)) return(NULL)
    div(class = "alert alert-warning", style = "padding:6px 10px; font-size:12px;",
      tags$b(i18n_r()$t("Notes")), tags$ul(style = "margin:4px 0 0 0; padding-left:18px;", lapply(w, tags$li)))
  })

  # ranking table (localised headers, plain values) - also used for the PDF / CSV
  .sfit_rank_df <- function() {
    cmp <- sfit_state$cmp; if (is.null(cmp)) return(NULL)
    tb <- cmp$table
    out <- data.frame(tb$rank_aic, vapply(tb$model, sfit_model_label, character(1)), tb$n, tb$n_par,
                      round(tb$aard, 2), round(tb$r2, 4), round(tb$aic, 2), round(tb$delta_aic, 2),
                      ifelse(is.na(tb$note), "", tb$note), check.names = FALSE, stringsAsFactors = FALSE)
    names(out) <- c(i18n_r()$t("Rank"), i18n_r()$t("Model"), "n", i18n_r()$t("Parameters"), "AARD (%)",
                    "R² (ln y)", "AIC", "ΔAIC", i18n_r()$t("Notes"))
    out
  }
  output$sfit_rank_table <- DT::renderDataTable({
    df <- .sfit_rank_df(); req(df)
    best <- which.min(sfit_state$cmp$table$aic)
    DT::datatable(df, rownames = FALSE, selection = "none", extensions = "Buttons",
      options = list(dom = "Bt", paging = FALSE, ordering = FALSE, scrollX = TRUE, language = tablang(),
                     buttons = create_dt_export_buttons(i18n_r, "solubility_correlation_ranking"),
                     columnDefs = list(list(className = "dt-center", targets = 0:7)))) %>%
      DT::formatStyle(columns = 1, valueColumns = 1, target = "row",
                      backgroundColor = DT::styleEqual(df[[1]][best], "#d4edda"))
  })

  sfit_sel_model <- reactive({
    cmp <- sfit_state$cmp; req(cmp)
    m <- input$sfit_coef_model
    if (is.null(m) || !m %in% names(cmp$fits)) cmp$table$model[1] else m
  })
  output$sfit_coef_head <- renderUI({
    cmp <- sfit_state$cmp; req(cmp)
    keys <- cmp$table$model
    m <- sfit_sel_model(); f <- cmp$fits[[m]]
    rg <- f$range
    tagList(
      selectInput(ns("sfit_coef_model"), i18n_r()$t("Model"), width = "100%",
        choices = stats::setNames(keys, vapply(keys, sfit_model_label, character(1))), selected = m),
      tags$p(tags$code(f$equation)),
      tags$p(style = "font-size:12px; color:#555;", HTML(sprintf(
        "<b>AARD</b> = %.2f %% &nbsp; <b>R²</b>(ln <i>y</i>) = %.4f &nbsp; <b>AIC</b> = %.2f &nbsp; <b>n</b> = %d<br><b>%s:</b> <i>T</i> %.1f–%.1f %s, <i>P</i> %.0f–%.0f %s, &rho; %.0f–%.0f g/L%s",
        f$aard, f$r2, f$aic, f$n, i18n_r()$t("Fitted range"), .uo(rg$T[1], "Tabs"), .uo(rg$T[2], "Tabs"), .ul("Tabs"),
        .uo(rg$P[1], "P"), .uo(rg$P[2], "P"), .ul("P"), rg$rho[1], rg$rho[2],
        if (any(rg$x_cs > 0)) sprintf(", <i>x</i><sub>cs</sub> %.4g–%.4g", rg$x_cs[1], rg$x_cs[2]) else ""))),
      tags$p(style = "font-size:11px; color:#888;", f$reference))
  })
  .sfit_coef_df <- function(m) {
    cmp <- sfit_state$cmp; if (is.null(cmp) || is.null(cmp$fits[[m]])) return(NULL)
    f <- cmp$fits[[m]]
    out <- data.frame(names(f$coefficients), signif(unname(f$coefficients), 6), signif(unname(f$se), 4),
                      ifelse(f$coefficients != 0, round(100 * abs(unname(f$se) / unname(f$coefficients)), 1), NA_real_),
                      check.names = FALSE, stringsAsFactors = FALSE)
    names(out) <- c(i18n_r()$t("Parameter"), i18n_r()$t("Fitted value"), i18n_r()$t("Std. error"), i18n_r()$t("Rel. error (%)"))
    out
  }
  output$sfit_coef_table <- DT::renderDataTable({
    df <- .sfit_coef_df(sfit_sel_model()); req(df)
    DT::datatable(df, rownames = FALSE, selection = "none", extensions = "Buttons",
      options = list(dom = "Bt", paging = FALSE, ordering = FALSE, language = tablang(),
                     buttons = create_dt_export_buttons(i18n_r, "solubility_correlation_coefficients"),
                     columnDefs = list(list(className = "dt-center", targets = "_all"))))
  })

  # plots (ggplot -> plotly; the same ggplots go into the PDF)
  .sfit_parity_gg <- function() {
    cmp <- sfit_state$cmp; if (is.null(cmp)) return(NULL)
    pd <- do.call(rbind, lapply(names(cmp$fits), function(m)
      data.frame(model = sfit_model_label(m), measured = cmp$fits[[m]]$data$y, predicted = cmp$fits[[m]]$data$y_fit)))
    pd$model <- factor(pd$model, levels = vapply(cmp$table$model, sfit_model_label, character(1)))
    lims <- range(c(pd$measured, pd$predicted))
    ggplot2::ggplot(pd, ggplot2::aes(x = measured, y = predicted, colour = model)) +
      ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40") +
      ggplot2::geom_point(alpha = 0.75, size = 1.8) +
      ggplot2::scale_x_log10(limits = lims) + ggplot2::scale_y_log10(limits = lims) +
      ggplot2::labs(x = i18n_r()$t("Measured y (mol/mol)"), y = i18n_r()$t("Correlated y (mol/mol)"), colour = i18n_r()$t("Model")) +
      ggplot2::theme_bw()
  }
  # isotherm label from a temperature in K: "40.0 °C" under the default units, else the preferred unit
  .sfit_iso_lab <- function(T_K) sprintf("%.1f %s", .uo(T_K - 273.15, "T"), .ul("T"))
  .sfit_iso_gg <- function(m) {
    cmp <- sfit_state$cmp; if (is.null(cmp) || is.null(cmp$fits[[m]])) return(NULL)
    f <- cmp$fits[[m]]; d <- f$data
    grp <- function(T, x) paste0(.sfit_iso_lab(T), ifelse(x > 0, paste0(", x_cs = ", signif(x, 3)), ""))
    d$group <- grp(d$T, d$x_cs)
    g <- unique(d[, c("T", "x_cs", "group")])
    grid <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
      pr <- range(d$P[d$group == g$group[i]])
      data.frame(T = g$T[i], x_cs = g$x_cs[i], group = g$group[i], P = seq(pr[1], pr[2], length.out = 40)) }))
    grid$y <- tryCatch(suppressWarnings(f$predict(grid$T, grid$P, grid$x_cs)), error = function(e) NA_real_)
    lev <- g$group[order(g$T, g$x_cs)]; d$group <- factor(d$group, levels = lev); grid$group <- factor(grid$group, levels = lev)
    d$P <- .uo(d$P, "P"); grid$P <- .uo(grid$P, "P")                                # display pressure unit
    ggplot2::ggplot() +
      ggplot2::geom_line(data = grid[is.finite(grid$y), ], ggplot2::aes(x = P, y = y, colour = group, group = group)) +
      ggplot2::geom_point(data = d, ggplot2::aes(x = P, y = y, colour = group), size = 1.8) +
      ggplot2::scale_y_log10() +
      ggplot2::labs(x = paste0("P (", .ul("P"), ")"), y = "y (mol/mol)", colour = i18n_r()$t("Isotherm"),
                    title = paste0(sfit_model_label(m), if (nzchar(sfit_state$compound %||% "")) paste0(" — ", sfit_state$compound) else "")) +
      ggplot2::theme_bw()
  }
  output$sfit_parity_plot <- plotly::renderPlotly({ g <- .sfit_parity_gg(); req(g); quiet_ggplotly(g) })
  output$sfit_iso_plot <- plotly::renderPlotly({ g <- .sfit_iso_gg(sfit_sel_model()); req(g); quiet_ggplotly(g) })

  # ---- prediction ----
  output$sfit_pred_ui <- renderUI({
    cmp <- sfit_state$cmp
    if (is.null(cmp)) return(div(class = "text-muted", i18n_r()$t("Fit the models first; the prediction uses the model selected under Coefficients.")))
    f <- cmp$fits[[sfit_sel_model()]]; has_x <- any(f$range$x_cs > 0)
    tagList(
      tags$p(style = "font-size:12px; color:#555;", HTML(paste0(i18n_r()$t("Model"), ": <b>", sfit_model_label(f$model), "</b>"))),
      fluidRow(
        column(if (has_x) 4 else 6, numericInput(ns("sfit_pred_T"), HTML(paste0("<i>T</i> (", .ul("T"), ")")),
          value = .u_redisplay("sfit_pred_T", "T", round(mean(f$range$T) - 273.15)), step = 1)),
        column(if (has_x) 4 else 6, numericInput(ns("sfit_pred_P"), HTML(paste0("<i>P</i> (", .ul("P"), ")")),
          value = .u_redisplay("sfit_pred_P", "P", round(mean(f$range$P))), min = round(.uo(1, "P"), 3), step = 5)),
        if (has_x) column(4, numericInput(ns("sfit_pred_x"), HTML("<i>x</i><sub>cs</sub>"),
          value = isolate(input$sfit_pred_x) %||% signif(mean(f$range$x_cs), 3), min = 0, max = 0.99, step = 0.005))),
      actionButton(ns("sfit_pred_run"), i18n_r()$t("Predict"), icon = icon("calculator"), class = "btn btn-primary btn-sm", style = "color:white;"))
  })
  observeEvent(input$sfit_pred_run, {
    cmp <- sfit_state$cmp; req(cmp)
    m <- sfit_sel_model(); f <- cmp$fits[[m]]
    Tc <- suppressWarnings(as.numeric(.u_inp("sfit_pred_T", "T"))); P <- suppressWarnings(as.numeric(.u_inp("sfit_pred_P", "P")))
    x <- if (any(f$range$x_cs > 0)) suppressWarnings(as.numeric(input$sfit_pred_x %||% 0)) else 0
    if (!length(Tc) || !length(P) || !is.finite(Tc) || !is.finite(P) || P <= 0 || !is.finite(x)) {
      showNotification(i18n_r()$t("Enter a valid temperature and pressure."), type = "error"); return() }
    p <- tryCatch(suppressWarnings(.sc_predict(f, T = Tc, P = P, x_cs = x, T_unit = "C")), error = function(e) e)
    if (inherits(p, "error")) { showNotification(paste(i18n_r()$t("Prediction failed:"), conditionMessage(p)), type = "error"); return() }
    p$model <- m; p$g_per_kg <- .sfit_gkg(p$y, sfit_state$units$mw %||% NA_real_)
    sfit_state$pred <- p
  })
  output$sfit_pred_result <- renderUI({
    p <- sfit_state$pred; if (is.null(p)) return(NULL)
    vars <- if (nzchar(p$flag[1])) strsplit(sub("^outside fitted ", "", p$flag[1]), ",")[[1]] else character(0)
    vars <- c(T = "T", P = "P", rho = "ρ", x_cs = "x_cs")[vars]
    badge <- if (isTRUE(p$in_range[1]))
      span(style = "background:#28a745; color:white; padding:2px 8px; border-radius:4px;", i18n_r()$t("within the fitted range"))
    else span(style = "background:#dc3545; color:white; padding:2px 8px; border-radius:4px;",
              paste0(i18n_r()$t("extrapolation"), ": ", paste(vars, collapse = ", ")))
    div(style = "margin-top:10px; padding:8px; background:#f7f9fb; border-radius:4px;",
      tags$p(style = "margin:0 0 4px 0;", HTML(sprintf("<b><i>y</i><sub>2</sub></b> = %s mol/mol", sfit_fmt(p$y[1])))),
      if (is.finite(p$g_per_kg[1])) tags$p(style = "margin:0 0 4px 0;", HTML(sprintf("<b>%s</b> CO<sub>2</sub>", paste(sfit_fmt(p$g_per_kg[1]), i18n_r()$t("g solute / kg"))))),
      tags$p(style = "margin:0 0 6px 0;", HTML(sprintf("&rho;<sub>CO2</sub> = %.1f g/L", p$rho[1]))),
      badge)
  })

  # ---- calibration of a predictive engine ----
  .sfit_csp_names <- reactive(tryCatch(sort(unique(csp_compounds()$jcosmo)), error = function(e) character(0)))
  .sfit_ocr_meta  <- reactive(tryCatch(ocrsphi_data()$meta, error = function(e) NULL))
  .sfit_match_compound <- function(name, engine) {
    if (is.null(name) || !nzchar(name)) return(NULL)
    norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))
    if (engine == "csp") {
      cc <- tryCatch(csp_compounds(), error = function(e) NULL); if (is.null(cc)) return(NULL)
      h <- which(norm(cc$jcosmo) == norm(name) | norm(cc$s2) == norm(name)); if (length(h)) cc$jcosmo[h[1]] else NULL
    } else if (engine == "ocrsphi") {
      m <- .sfit_ocr_meta(); if (is.null(m)) return(NULL)
      h <- which(norm(m$compound) == norm(name)); if (length(h)) m$compound[h[1]] else NULL
    } else {
      m <- .sfit_ocr_meta(); if (is.null(m)) return(NULL)
      h <- which(norm(m$compound) == norm(name) & !is.na(m$smiles) & nzchar(m$smiles)); if (length(h)) m$smiles[h[1]] else NULL
    }
  }
  output$sfit_cal_ui <- renderUI({
    tagList(
      radioButtons(ns("sfit_cal_engine"), i18n_r()$t("Engine"), inline = TRUE,
        choices = stats::setNames(c("csp", "ocrsphi", "makarov"), c("CSP", "openCOSMO-RS-Phi", i18n_r()$t("Makarov ML"))),
        selected = isolate(input$sfit_cal_engine) %||% "csp"),
      conditionalPanel(sprintf("input['%s'] != 'makarov'", ns("sfit_cal_engine")),
        selectizeInput(ns("sfit_cal_compound"), i18n_r()$t("Compound in the engine database"), choices = NULL, width = "100%")),
      conditionalPanel(sprintf("input['%s'] == 'makarov'", ns("sfit_cal_engine")),
        textInput(ns("sfit_cal_smiles"), "SMILES", value = isolate(input$sfit_cal_smiles) %||% "", width = "100%")))
  })
  outputOptions(output, "sfit_cal_ui", suspendWhenHidden = FALSE)
  # refill the engine compound list / SMILES when the engine or the data compound changes
  observeEvent(list(input$sfit_cal_engine, sfit_raw(), input$sfit_compound_name), {
    eng <- input$sfit_cal_engine %||% "csp"
    nm <- input$sfit_compound_name %||% ""; if (!nzchar(nm)) nm <- sfit_raw()$compound %||% ""
    hit <- .sfit_match_compound(nm, eng)
    if (eng == "makarov") { if (!is.null(hit)) updateTextInput(session, "sfit_cal_smiles", value = hit); return() }
    ch <- if (eng == "csp") .sfit_csp_names() else { m <- .sfit_ocr_meta(); if (is.null(m)) character(0) else sort(unique(m$compound)) }
    cur <- isolate(input$sfit_cal_compound)
    sel <- hit %||% (if (!is.null(cur) && cur %in% ch) cur else character(0))
    updateSelectizeInput(session, "sfit_cal_compound", choices = ch, selected = sel, server = TRUE)
  }, ignoreNULL = FALSE)

  output$sfit_cal_rows_ui <- renderUI({
    d <- sfit_data()
    dv <- if (is.null(d)) NULL else d[d$valid & d$x_cs == 0, , drop = FALSE]
    if (is.null(dv) || !nrow(dv)) return(div(class = "text-muted", style = "margin-bottom:8px;",
      i18n_r()$t("Anchor points are picked from the pure-CO2 rows of the data table.")))
    ch <- stats::setNames(as.character(dv$row), sprintf("#%d: %.1f %s, %.0f %s, y = %s", dv$row, .uo(dv$T_K, "Tabs"), .ul("Tabs"),
                                                        .uo(dv$P_bar, "P"), .ul("P"), sfit_fmt(dv$y, 3)))
    z <- cbind(scale(dv$T_K), scale(dv$P_bar)); z[is.na(z)] <- 0
    def <- as.character(dv$row[which.min(rowSums(z^2))])                      # mid-range point by default
    prev <- isolate(input$sfit_cal_rows); sel <- if (length(prev) && all(prev %in% ch)) prev else def
    tagList(
      selectizeInput(ns("sfit_cal_rows"), i18n_r()$t("Anchor row(s) from the data table"), choices = ch, selected = sel,
        multiple = TRUE, width = "100%"),
      tags$small(class = "text-muted", style = "display:block; margin:-6px 0 8px 0;",
        i18n_r()$t("One anchor: constant log-shift. Three or more: ln-linear correction. The remaining rows test the calibration.")))
  })

  observeEvent(input$sfit_cal_run, {
    d <- sfit_data()
    dv <- if (is.null(d)) NULL else d[d$valid & d$x_cs == 0, , drop = FALSE]
    if (is.null(dv) || !nrow(dv)) { showNotification(i18n_r()$t("Anchor points are picked from the pure-CO2 rows of the data table."), type = "error"); return() }
    rows <- suppressWarnings(as.integer(input$sfit_cal_rows %||% character(0))); rows <- rows[rows %in% dv$row]
    if (!length(rows)) { showNotification(i18n_r()$t("Pick at least one anchor row."), type = "error"); return() }
    eng <- input$sfit_cal_engine %||% "csp"
    sol <- if (eng == "makarov") trimws(input$sfit_cal_smiles %||% "") else (input$sfit_cal_compound %||% "")
    if (!nzchar(sol)) { showNotification(i18n_r()$t("Choose the compound (or enter a SMILES for Makarov ML)."), type = "error"); return() }
    anc <- dv[dv$row %in% rows, , drop = FALSE]
    warns <- character(0)
    res <- withProgress(message = i18n_r()$t("Calibrating the engine..."), value = 0.3, {
      tryCatch(withCallingHandlers({
        cal <- .sc_calibrate(eng, sol, T_ref = anc$T_K, P_ref = anc$P_bar, y_ref = anc$y)
        incProgress(0.3)
        pr <- cal$predict(dv$T_K, dv$P_bar)
        list(cal = cal, pr = pr)
      }, warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }),
      error = function(e) e)
    })
    if (inherits(res, "error")) { showNotification(paste(i18n_r()$t("Calibration failed:"), conditionMessage(res)), type = "error", duration = 8); return() }
    tab <- data.frame(row = dv$row, T_K = dv$T_K, P_bar = dv$P_bar, y = dv$y, y_engine = res$pr$y_engine, y_cal = res$pr$y,
                      anchor = dv$row %in% rows)
    rest <- tab[!tab$anchor & is.finite(tab$y_engine) & tab$y_engine > 0 & is.finite(tab$y_cal), , drop = FALSE]
    aard <- function(p, o) if (length(o)) 100 * mean(abs(p - o) / o) else NA_real_
    sfit_state$cal <- list(cal = res$cal, tab = tab, engine = eng, solute = sol, warn = unique(warns), n_rest = nrow(rest),
                           before = aard(rest$y_engine, rest$y), after = aard(rest$y_cal, rest$y))
  })

  .sfit_engine_label <- function(e) switch(e, csp = "CSP (COSMO-SAC-Phi)", ocrsphi = "openCOSMO-RS-Phi", makarov = i18n_r()$t("Makarov ML"), e)
  output$sfit_cal_summary <- renderUI({
    cs <- sfit_state$cal; req(cs)
    kpi <- function(lbl, val, col) div(style = sprintf("flex:1; text-align:center; padding:8px; border-radius:4px; background:%s; color:white;", col),
      div(style = "font-size:11px;", lbl), div(style = "font-size:20px; font-weight:bold;", val))
    tagList(
      tags$p(HTML(sprintf("<b>%s</b> — %s &nbsp; (%s: %s; ln <i>y</i> = %.4g + %.4g ln <i>y</i><sub>engine</sub>)",
        .sfit_engine_label(cs$engine), htmltools::htmlEscape(cs$solute), i18n_r()$t("correction"),
        if (cs$cal$method == "shift") i18n_r()$t("constant log-shift") else i18n_r()$t("ln-linear"),
        cs$cal$correction[["a"]], cs$cal$correction[["b"]]))),
      div(style = "display:flex; gap:10px; margin-bottom:10px;",
        kpi(i18n_r()$t("Anchor points"), nrow(cs$cal$anchors), "#6c757d"),
        kpi(paste0(i18n_r()$t("AARD before"), " (", cs$n_rest, " ", i18n_r()$t("other points"), ")"),
            if (is.finite(cs$before)) sprintf("%.1f %%", cs$before) else "—", "#c0392b"),
        kpi(paste0(i18n_r()$t("AARD after"), " (", cs$n_rest, " ", i18n_r()$t("other points"), ")"),
            if (is.finite(cs$after)) sprintf("%.1f %%", cs$after) else "—", "#2e7d32")),
      if (length(cs$warn)) div(class = "alert alert-warning", style = "padding:6px 10px; font-size:12px;", paste(cs$warn, collapse = " ")))
  })
  .sfit_cal_gg <- function() {
    cs <- sfit_state$cal; if (is.null(cs)) return(NULL)
    tb <- cs$tab; tb$iso <- factor(.sfit_iso_lab(tb$T_K)); tb <- tb[order(tb$T_K, tb$P_bar), ]
    tb$P_bar <- .uo(tb$P_bar, "P")                                                      # display pressure unit
    long <- rbind(data.frame(P = tb$P_bar, y = tb$y_engine, iso = tb$iso, series = i18n_r()$t("engine (uncalibrated)")),
                  data.frame(P = tb$P_bar, y = tb$y_cal, iso = tb$iso, series = i18n_r()$t("calibrated")))
    long <- long[is.finite(long$y) & long$y > 0, ]
    ggplot2::ggplot() +
      ggplot2::geom_line(data = long, ggplot2::aes(x = P, y = y, colour = iso, linetype = series, group = interaction(iso, series))) +
      ggplot2::geom_point(data = tb, ggplot2::aes(x = P_bar, y = y, colour = iso), size = 1.8) +
      ggplot2::geom_point(data = tb[tb$anchor, ], ggplot2::aes(x = P_bar, y = y), shape = 21, size = 4, colour = "black", stroke = 1.1) +
      ggplot2::scale_y_log10() +
      ggplot2::scale_linetype_manual(values = stats::setNames(c("dashed", "solid"),
        c(i18n_r()$t("engine (uncalibrated)"), i18n_r()$t("calibrated")))) +
      ggplot2::labs(x = paste0("P (", .ul("P"), ")"), y = "y (mol/mol)", colour = i18n_r()$t("Isotherm"), linetype = NULL,
                    title = paste0(.sfit_engine_label(cs$engine), ": ", i18n_r()$t("measured (points), anchors circled"))) +
      ggplot2::theme_bw()
  }
  output$sfit_cal_plot <- plotly::renderPlotly({ g <- .sfit_cal_gg(); req(g); quiet_ggplotly(g) })
  .sfit_cal_df <- function() {
    cs <- sfit_state$cal; if (is.null(cs)) return(NULL)
    tb <- cs$tab
    out <- data.frame(tb$row, round(.uo(tb$T_K, "Tabs"), 2), signif(.uo(tb$P_bar, "P"), 5), signif(tb$y, 4), signif(tb$y_engine, 4), signif(tb$y_cal, 4),
                      round(100 * (tb$y_engine - tb$y) / tb$y, 1), round(100 * (tb$y_cal - tb$y) / tb$y, 1),
                      ifelse(tb$anchor, i18n_r()$t("anchor"), ""), check.names = FALSE, stringsAsFactors = FALSE)
    names(out) <- c("#", paste0("T (", .ul("Tabs"), ")"), paste0("P (", .ul("P"), ")"), i18n_r()$t("Measured y"), i18n_r()$t("Engine y"), i18n_r()$t("Calibrated y"),
                    i18n_r()$t("Engine dev. (%)"), i18n_r()$t("Calibrated dev. (%)"), i18n_r()$t("Role"))
    out
  }
  output$sfit_cal_table <- DT::renderDataTable({
    df <- .sfit_cal_df(); req(df)
    DT::datatable(df, rownames = FALSE, selection = "none", extensions = "Buttons",
      options = list(dom = "Btip", pageLength = 10, scrollX = TRUE, language = tablang(),
                     buttons = create_dt_export_buttons(i18n_r, "solubility_calibration"),
                     columnDefs = list(list(className = "dt-center", targets = "_all"))))
  })

  # ---- reset ----
  observeEvent(input$sfit_reset, {
    sfit_raw(NULL); .sfit_set_text("")
    sfit_state$cmp <- NULL; sfit_state$data <- NULL; sfit_state$warn <- character(0)
    sfit_state$pred <- NULL; sfit_state$cal <- NULL
    updateTextInput(session, "sfit_compound_name", value = "")
    showNotification(i18n_r()$t("Results cleared."), type = "message", duration = 2)
  })

  output$sfe_aux_tool_solub_fit_HELP <- renderUI({ create_help_modal(i18n_r, "sfe_aux_tool_solub_fit_help_en") })
  outputOptions(output, "sfe_aux_tool_solub_fit_HELP", suspendWhenHidden = FALSE)

  # ---- export (CSV + PDF) ----
  .sfit_all_coefs <- function() {
    cmp <- sfit_state$cmp; if (is.null(cmp)) return(NULL)
    out <- do.call(rbind, lapply(cmp$table$model, function(m) { f <- cmp$fits[[m]]
      data.frame(model = m, model_name = sfit_model_label(m), parameter = names(f$coefficients),
                 estimate = unname(f$coefficients), std_error = unname(f$se), stringsAsFactors = FALSE) }))
    out
  }
  # CSV table with T_K / P_bar columns in the display units (column names follow; unchanged under the defaults)
  .u_csv_df <- function(df) {
    if (!is.null(df$T_K))   df$T_K   <- .uo(df$T_K, "Tabs")
    if (!is.null(df$P_bar)) df$P_bar <- .uo(df$P_bar, "P")
    names(df)[names(df) == "T_K"] <- .u_csv("T_K", "Tabs"); names(df)[names(df) == "P_bar"] <- .u_csv("P_bar", "P")
    df
  }
  .sfit_fitted_df <- function(m) {
    cmp <- sfit_state$cmp; if (is.null(cmp) || is.null(cmp$fits[[m]])) return(NULL)
    d <- cmp$fits[[m]]$data
    .u_csv_df(data.frame(T_K = d$T, P_bar = d$P, x_cs = d$x_cs, rho_CO2_g_L = d$rho, y_measured = d$y, y_fitted = d$y_fit,
               rel_dev_pct = 100 * d$rel_dev, g_per_kg_measured = .sfit_gkg(d$y, sfit_state$units$mw %||% NA_real_)))
  }
  output$export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp(paste0("solubility_fit_",
      gsub("[^A-Za-z0-9]", "_", if (nzchar(sfit_state$compound %||% "")) sfit_state$compound else "data"))), ".csv"),
    content = function(file) {
      con <- file(file, "wb"); on.exit(close(con), add = TRUE)
      writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
      wblock <- function(title, df) { if (is.null(df) || !nrow(df)) return(invisible())
        writeBin(charToRaw(enc2utf8(paste0('"', gsub('"', '""', title), '"\r\n'))), con)
        tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
        utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
        writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con); writeBin(charToRaw("\r\n"), con) }
      cmp <- sfit_state$cmp
      if (!is.null(cmp)) {
        tb <- cmp$table; tb$model_name <- vapply(tb$model, sfit_model_label, character(1))
        wblock(i18n_r()$t("Model Ranking"), tb[, c("rank_aic", "model", "model_name", "n", "n_par", "aard", "r2", "aic", "delta_aic", "rank_aard", "equation", "note")])
        wblock(i18n_r()$t("Coefficients"), .sfit_all_coefs())
        m <- sfit_sel_model()
        wblock(paste0(i18n_r()$t("Measured and correlated data"), " (", m, ")"), .sfit_fitted_df(m))
      }
      p <- sfit_state$pred
      if (!is.null(p)) wblock(i18n_r()$t("Prediction"), .u_csv_df(data.frame(model = p$model, T_K = p$T, P_bar = p$P, x_cs = p$x_cs,
        rho_CO2_g_L = p$rho, y = p$y, g_per_kg_CO2 = p$g_per_kg, in_range = p$in_range, flag = p$flag)))
      cs <- sfit_state$cal
      if (!is.null(cs)) {
        wblock(i18n_r()$t("Calibration Results"), data.frame(engine = cs$engine, compound = cs$solute, method = cs$cal$method,
          a = cs$cal$correction[["a"]], b = cs$cal$correction[["b"]], n_anchors = nrow(cs$cal$anchors), n_test = cs$n_rest,
          aard_before_pct = cs$before, aard_after_pct = cs$after))
        wblock(i18n_r()$t("Calibration points"), .u_csv_df(cs$tab))
      }
    },
    contentType = "text/csv")

  # PDF report of the fit tab (Export > PDF and the combined project report). Reactive reads are isolated so
  # the writer also runs outside a reactive context.
  .sfit_write_pdf <- function(file) isolate({
      cmp <- sfit_state$cmp; req(cmp)
      logo <- if (file.exists("www/altraflora-15-min.png")) "www/altraflora-15-min.png" else NULL
      ver  <- tryCatch(paste0("supeRcrit v", as.character(utils::packageVersion("supeRcrit"))), error = function(e) "supeRcrit")
      m <- sfit_sel_model(); f <- cmp$fits[[m]]; d <- sfit_state$data
      cmpd <- if (nzchar(sfit_state$compound %||% "")) sfit_state$compound else "—"
      u <- sfit_state$units %||% list()
      setup <- list(
        list(label = i18n_r()$t("Compound"), value = cmpd),
        list(label = i18n_r()$t("Valid points"), value = as.character(nrow(d))),
        list(label = i18n_r()$t("Temperature range"), value = sprintf("%.1f–%.1f %s", .uo(min(d$T_K), "Tabs"), .uo(max(d$T_K), "Tabs"), .ul("Tabs"))),
        list(label = i18n_r()$t("Pressure range"), value = sprintf("%.0f–%.0f %s", .uo(min(d$P_bar), "P"), .uo(max(d$P_bar), "P"), .ul("P"))),
        list(label = i18n_r()$t("Solubility unit"), value = switch(u$S %||% "y", y = "y2 (mol/mol)", gkg = "g / kg CO2", gL = "g / L", "y2")),
        list(label = i18n_r()$t("CO2 density"), value = "Span-Wagner (co2dens)"))
      if (is.finite(u$mw %||% NA_real_)) setup <- c(setup, list(list(label = i18n_r()$t("Solute molar mass"), value = sprintf("%.2f g/mol", u$mw))))
      rank <- .sfit_rank_df(); rank[[ncol(rank)]] <- NULL                         # notes go in a paragraph instead
      sections <- list(
        list(title = i18n_r()$t("Model Ranking"), table = rank, digits = 4,
             paragraph = if (length(sfit_state$warn)) paste(sfit_state$warn, collapse = "\n") else NULL),
        list(title = paste0(i18n_r()$t("Coefficients"), ": ", sfit_model_label(m)),
             context = list(list(label = i18n_r()$t("Equation"), value = f$equation),
                            list(label = "AARD / R² / AIC", value = sprintf("%.2f %% / %.4f / %.2f", f$aard, f$r2, f$aic)),
                            list(label = i18n_r()$t("Reference"), value = f$reference)),
             table = .sfit_coef_df(m), digits = 5),
        list(title = i18n_r()$t("Plots"),
             plots = list(list(plot = tryCatch(.sfit_iso_gg(m), error = function(e) NULL), height = 3.6),
                          list(plot = tryCatch(.sfit_parity_gg(), error = function(e) NULL), height = 3.6))))
      p <- sfit_state$pred
      if (!is.null(p)) sections <- c(sections, list(list(title = i18n_r()$t("Prediction"),
        context = list(list(label = i18n_r()$t("Model"), value = sfit_model_label(p$model)),
                       list(label = i18n_r()$t("Conditions"), value = sprintf("%.1f %s, %.1f %s%s", .uo(p$T - 273.15, "T"), .ul("T"), .uo(p$P, "P"), .ul("P"), if (p$x_cs > 0) sprintf(", x_cs = %.4g", p$x_cs) else "")),
                       list(label = "y2", value = paste(sfit_fmt(p$y), "mol/mol")),
                       list(label = "g / kg CO2", value = sfit_fmt(p$g_per_kg)),
                       list(label = i18n_r()$t("Range check"), value = if (p$in_range) i18n_r()$t("within the fitted range") else paste0(i18n_r()$t("extrapolation"), ": ", sub("^outside fitted ", "", p$flag)))))))
      cs <- sfit_state$cal
      if (!is.null(cs)) sections <- c(sections, list(list(title = i18n_r()$t("Calibration Results"),
        context = list(list(label = i18n_r()$t("Engine"), value = .sfit_engine_label(cs$engine)),
                       list(label = i18n_r()$t("Compound"), value = cs$solute),
                       list(label = i18n_r()$t("Correction"), value = sprintf("%s: ln y = %.4g + %.4g ln y_engine", cs$cal$method, cs$cal$correction[["a"]], cs$cal$correction[["b"]]))),
        kpis = list(list(label = i18n_r()$t("Anchor points"), value = as.character(nrow(cs$cal$anchors)), color = "#6c757d"),
                    list(label = i18n_r()$t("AARD before"), value = if (is.finite(cs$before)) sprintf("%.1f %%", cs$before) else "—", color = "#c0392b"),
                    list(label = i18n_r()$t("AARD after"), value = if (is.finite(cs$after)) sprintf("%.1f %%", cs$after) else "—", color = "#2e7d32")),
        table = .sfit_cal_df(), digits = 4,
        plots = list(list(plot = tryCatch(.sfit_cal_gg(), error = function(e) NULL), height = 3.4)))))
      export <- list(title = i18n_r()$t("Solubility Correlation Fit — Report"),
                     intro = paste0(i18n_r()$t("Semi-empirical solubility correlations fitted to measured data"), if (cmpd != "—") paste0(": ", cmpd) else ""),
                     setup = setup, sections = sections)
      build_module_pdf_report(export, i18n_r(), file, company = ver, logo = logo)
  })
  output$export_pdf <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_solubility_fit_report"), ".pdf"),
    content = function(file) {
      req(sfit_state$cmp)
      pid <- showNotification(i18n_r()$t("Preparing export..."), type = "message", duration = NULL); on.exit(removeNotification(pid), add = TRUE)
      tryCatch(.sfit_write_pdf(file),
        error = function(e) showNotification(paste(i18n_r()$t("Error exporting plots:"), e$message), type = "error", duration = 8))
    },
    contentType = "application/pdf")

  # Shared helpers for the two tabs below: package internals resolved from the namespace (works whether or not
  # the NAMESPACE exports have been regenerated), a UTF-8 (BOM) multi-block CSV writer, and the report header.
  .aux_ns <- function(nm) tryCatch(utils::getFromNamespace(nm, "supeRcrit"), error = function(e) NULL)
  .aux_write_blocks <- function(file, blocks) {
    con <- file(file, "wb"); on.exit(close(con), add = TRUE)
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
    for (nm in names(blocks)) {
      df <- blocks[[nm]]; if (is.null(df) || !nrow(df)) next
      writeBin(charToRaw(enc2utf8(paste0('"', gsub('"', '""', nm), '"\r\n'))), con)
      tmp <- tempfile(fileext = ".csv")
      utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con); writeBin(charToRaw("\r\n"), con); unlink(tmp)
    }
  }
  .aux_report_meta <- function() list(
    logo = if (file.exists("www/altraflora-15-min.png")) "www/altraflora-15-min.png" else NULL,
    ver = tryCatch(paste0("supeRcrit v", as.character(utils::packageVersion("supeRcrit"))), error = function(e) "supeRcrit"))
  .aux_fmt <- function(x, d = 3) ifelse(is.finite(x), formatC(signif(x, d), format = "g", digits = d), "–")
  # Compound class from the experimental property DB (name -> CAS -> SMILES match); "Other" when unmatched.
  .aux_class_env <- new.env(parent = emptyenv())
  .aux_class_of <- function(name, cas = NULL, smiles = NULL) {
    if (is.null(.aux_class_env$db)) {
      db <- tryCatch(exp_prop_db(), error = function(e) NULL)
      .aux_class_env$db <- if (is.null(db)) data.frame(name = character(0), cas = character(0), smiles = character(0), category = character(0)) else db
    }
    db <- .aux_class_env$db; norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))
    cls <- db$category[match(norm(name), norm(db$name))]
    if (!is.null(cas)) { miss <- is.na(cls); cd <- gsub("[^0-9]", "", db$cas)
      cls[miss] <- db$category[match(gsub("[^0-9]", "", cas[miss]), cd)] }
    if (!is.null(smiles)) { miss <- is.na(cls); cls[miss] <- db$category[match(smiles[miss], db$smiles)] }
    cls[is.na(cls) | !nzchar(cls)] <- "Other"
    cls
  }

  # ================= Solid solubility in liquid solvents (COSMO-SAC-Phi SLE) =================
  # csp_sle_solvent(): x2*gamma2 = exp(fusion term) with gamma2 from the CSP EoS, for a solute of the CSP database
  # in each selected liquid solvent at each temperature; plus csp_gamma() infinite-dilution activity coefficients.
  # Used to choose a crystallisation / recrystallisation solvent (high and strongly T-dependent solubility) or
  # an antisolvent (very low solubility).
  sle_default_solvents <- c("ETHANOL", "METHANOL", "ISOPROPANOL", "ACETONE", "ETHYL ACETATE", "N-HEXANE",
                            "N-HEPTANE", "TOLUENE", "ACETONITRILE", "WATER")
  sle_state <- reactiveValues(res = NULL, meta = NULL, fus_src = NULL)
  sle_comp <- reactive({
    cc <- tryCatch(csp_compounds(), error = function(e) NULL)
    if (is.null(cc)) return(NULL)
    cc[cc$has_csp21 | cc$has_csp19, , drop = FALSE]
  })
  sle_choices <- function(cc) {
    lab <- ifelse(!is.na(cc$s2) & nzchar(cc$s2) & toupper(cc$s2) != toupper(cc$jcosmo),
                  paste0(cc$jcosmo, " (", cc$s2, ")"), cc$jcosmo)
    stats::setNames(cc$jcosmo, lab)
  }
  .sle_smiles_cache <- new.env(parent = emptyenv())
  sle_smiles_of <- function(key) {
    if (!is.null(.sle_smiles_cache[[key]])) return(.sle_smiles_cache[[key]])
    smi <- tryCatch({ f <- .aux_ns(".csp_smiles_of"); ds <- .aux_ns("csp_dataset")
      if (is.null(f) || is.null(ds)) NULL else f(key, ds()) }, error = function(e) NULL)
    norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))
    if (is.null(smi)) {
      cc <- sle_comp(); s2 <- cc$s2[match(key, cc$jcosmo)]
      db <- tryCatch(exp_prop_db(), error = function(e) NULL)
      if (!is.null(db)) { i <- match(norm(c(key, s2)), norm(db$name)); i <- i[!is.na(i)]
        if (length(i)) smi <- db$smiles[i[1]] }
      if (is.null(smi)) { od <- tryCatch(ocrsphi_data(), error = function(e) NULL)
        if (!is.null(od)) { i <- match(norm(c(key, s2)), norm(od$meta$compound)); i <- i[!is.na(i)]
          if (length(i)) smi <- od$meta$smiles[i[1]] } }
    }
    smi <- if (is.null(smi) || is.na(smi) || !nzchar(smi)) NA_character_ else smi
    .sle_smiles_cache[[key]] <- smi; smi
  }
  sle_mw_of <- function(key) { smi <- sle_smiles_of(key); if (is.na(smi)) return(NA_real_)
    f <- .aux_ns(".mw_from_smiles"); if (is.null(f)) NA_real_ else suppressWarnings(tryCatch(as.numeric(f(smi))[1], error = function(e) NA_real_)) }
  # Fusion data of the solute: the bundled experimental values, else (optionally) a structure-based estimate.
  sle_fusion_of <- function(key, fallback) {
    cc <- sle_comp(); fr <- cc[cc$jcosmo == key, , drop = FALSE]
    if (!nrow(fr)) return(list(Tm = NA_real_, dHfus = NA_real_, src = "none"))
    if (isTRUE(is.finite(fr$Tm)) && isTRUE(is.finite(fr$dHfus))) return(list(Tm = fr$Tm, dHfus = fr$dHfus, src = "database"))
    if (isTRUE(fallback)) {
      smi <- sle_smiles_of(key); est <- .aux_ns(".csp_fusion_estimate")
      if (!is.na(smi) && !is.null(est)) {
        e <- tryCatch(est(list(Tm = fr$Tm, dHfus = fr$dHfus, vs = fr$vs), smi), error = function(e) NULL)
        if (!is.null(e) && isTRUE(is.finite(e$Tm)) && isTRUE(is.finite(e$dHfus)))
          return(list(Tm = e$Tm, dHfus = e$dHfus, src = "estimated"))
      }
    }
    list(Tm = fr$Tm, dHfus = fr$dHfus, src = "missing")
  }

  # Temperatures are shown in the preferred unit (the melting point as an absolute temperature: K under the
  # default units). The block is NOT re-rendered on a unit change (that would drop the server-side selectize
  # choices); the observer below relabels and converts the two inputs instead.
  .sle_temps_text <- function(v_C, unit = .u_disp("T")) paste(.u_num(.uo(v_C, "T", unit)), collapse = ", ")
  .sle_Tm_rng <- function(unit = .u_disp("Tabs")) round(.uo(c(50, 900), "Tabs", unit), 2)
  output$sle_inputs_ui <- renderUI({
    u0 <- isolate(list(T = .u_disp("T"), Tabs = .u_disp("Tabs")))
    temps0 <- isolate(if (!is.null(input$sle_temps)) .sle_temps_text(.sle_parse_temps(input$sle_temps, "sle_temps"), u0$T)
                      else .sle_temps_text(c(5, 25, 50), u0$T))
    assign("sle_temps", u0$T, envir = .u_shown); assign("sle_Tm", u0$Tabs, envir = .u_shown)
    tm_rng <- .sle_Tm_rng(u0$Tabs)
    tagList(
      selectizeInput(ns("sle_solute"), i18n_r()$t("Solute (CSP database)"), choices = NULL, width = "100%"),
      selectizeInput(ns("sle_solvents"), i18n_r()$t("Solvents"), choices = NULL, multiple = TRUE, width = "100%",
        options = list(plugins = list("remove_button"))),
      textInput(ns("sle_temps"), isolate(.u_relab(i18n_r()$t("Temperatures (°C, comma-separated)"))), value = temps0),
      fluidRow(
        column(6, numericInput(ns("sle_Tm"), isolate(.u_relab(i18n_r()$t("Melting point (K)"))), value = NA, min = tm_rng[1], max = tm_rng[2], step = 0.1)),
        column(6, numericInput(ns("sle_dHfus"), i18n_r()$t("ΔHfus (kJ/mol)"), value = NA, min = 0, max = 300, step = 0.01))),
      div(class = "ck-flush", checkboxInput(ns("sle_fallback"), i18n_r()$t("Estimate missing fusion data from structure"), value = FALSE)),
      radioButtons(ns("sle_model"), i18n_r()$t("CSP model"), inline = TRUE,
        choices = c("CSP-2021" = "2021", "CSP-2019" = "2019"), selected = isolate(input$sle_model) %||% "2021"))
  })
  outputOptions(output, "sle_inputs_ui", suspendWhenHidden = FALSE)
  observeEvent(list(units_pref()$T), {
    newT <- .u_disp("T"); newA <- .u_disp("Tabs")
    oldT <- .u_shown$sle_temps %||% newT; oldA <- .u_shown$sle_Tm %||% newA
    if (!identical(oldT, newT)) {
      v <- .sle_parse_temps(input$sle_temps, "sle_temps")                  # degC, from the unit it was shown in
      assign("sle_temps", newT, envir = .u_shown)
      updateTextInput(session, "sle_temps", label = .u_relab(i18n_r()$t("Temperatures (°C, comma-separated)")),
                      value = .sle_temps_text(v, newT))
    }
    if (!identical(oldA, newA)) {
      tm <- .u_inp("sle_Tm", "Tabs"); assign("sle_Tm", newA, envir = .u_shown)
      rg <- .sle_Tm_rng(newA)
      updateNumericInput(session, "sle_Tm", label = .u_relab(i18n_r()$t("Melting point (K)")), min = rg[1], max = rg[2],
                         value = if (isTRUE(is.finite(tm))) round(.uo(tm, "Tabs", newA), 2) else NA)
    }
  }, ignoreInit = TRUE)
  observeEvent(sle_comp(), {
    cc <- sle_comp(); req(cc); ch <- sle_choices(cc)
    sel <- if ("NAPHTHALENE" %in% cc$jcosmo) "NAPHTHALENE" else cc$jcosmo[1]
    updateSelectizeInput(session, "sle_solute", choices = ch, selected = sel, server = TRUE)
    updateSelectizeInput(session, "sle_solvents", choices = ch, selected = intersect(sle_default_solvents, cc$jcosmo), server = TRUE)
  })
  # Prefill Tm / dHfus from the database (or the estimate) whenever the solute or the fallback toggle changes.
  observeEvent(list(input$sle_solute, input$sle_fallback), {
    key <- input$sle_solute; req(!is.null(key), nzchar(key))
    f <- sle_fusion_of(key, isTRUE(input$sle_fallback))
    .u_mark("sle_Tm", "Tabs")
    updateNumericInput(session, "sle_Tm", value = if (isTRUE(is.finite(f$Tm))) round(.uo(f$Tm, "Tabs"), 2) else NA)
    updateNumericInput(session, "sle_dHfus", value = if (isTRUE(is.finite(f$dHfus))) round(f$dHfus / 1000, 3) else NA)
    sle_state$fus_src <- f$src
  }, ignoreInit = FALSE)
  output$sle_fusion_info <- renderUI({
    src <- sle_state$fus_src; req(src)
    msg <- switch(src,
      database = i18n_r()$t("Fusion data: experimental values from the CSP database (edit to override)."),
      estimated = i18n_r()$t("Fusion data: estimated from structure (ML melting point + Chickos-Acree ΔHfus); treat the solubilities as rough."),
      missing = i18n_r()$t("This solute has no fusion data in the CSP database. Enter the melting point and ΔHfus, or tick the structure-based estimate."),
      "")
    cls <- if (src == "database") "text-muted" else "alert alert-warning"
    div(class = cls, style = "padding:6px 10px; font-size:12px; margin-top:6px;", msg)
  })
  outputOptions(output, "sle_fusion_info", suspendWhenHidden = FALSE)

  # temperatures typed in the unit the input is shown in (id given) -> degC
  .sle_parse_temps <- function(txt, id = NULL) {
    v <- suppressWarnings(as.numeric(trimws(strsplit(txt %||% "", "[,;[:space:]]+")[[1]])))
    if (!is.null(id)) v <- .u_inp(id, "T", v)
    sort(unique(v[is.finite(v) & v > -100 & v < 500]))
  }

  observeEvent(input$sle_run, {
    key <- input$sle_solute %||% ""; solv <- setdiff(input$sle_solvents %||% character(0), key)
    temps <- .sle_parse_temps(input$sle_temps, "sle_temps")
    Tm <- suppressWarnings(as.numeric(.u_inp("sle_Tm", "Tabs"))); dH <- suppressWarnings(as.numeric(input$sle_dHfus)) * 1000
    if (!nzchar(key)) { showNotification(i18n_r()$t("Select a solute."), type = "error"); return() }
    if (!length(solv)) { showNotification(i18n_r()$t("Select at least one solvent."), type = "error"); return() }
    if (!length(temps)) { showNotification(i18n_r()$t("Enter at least one valid temperature."), type = "error"); return() }
    if (!isTRUE(is.finite(Tm)) || !isTRUE(is.finite(dH)) || Tm <= 0 || dH <= 0) {
      showNotification(i18n_r()$t("The melting point and ΔHfus are required (enter them, or tick the structure-based estimate)."), type = "error"); return() }
    model <- input$sle_model %||% "2021"
    cc <- sle_comp(); dCp <- cc$fusCp[match(key, cc$jcosmo)]
    if (!isTRUE(is.finite(dCp))) dCp <- NA_real_
    TK <- temps + 273.15
    mw_s <- sle_mw_of(key)
    rows <- list(); n <- length(solv); failed <- character(0)
    withProgress(message = i18n_r()$t("Computing solid-liquid equilibria..."), value = 0, {
      for (j in seq_along(solv)) {
        s <- solv[j]
        x2 <- tryCatch(suppressWarnings(csp_sle_solvent(key, s, T = TK, model = model, dHfus = dH, Tm = Tm,
                                                        fusCp = if (is.finite(dCp)) dCp else NA_real_)$x2),
                       error = function(e) rep(NA_real_, length(TK)))
        g <- tryCatch(suppressWarnings(csp_gamma(key, s, T = TK, model = model)), error = function(e) rep(NA_real_, length(TK)))
        if (all(!is.finite(x2))) failed <- c(failed, s)
        mw_v <- sle_mw_of(s)
        rows[[j]] <- data.frame(solvent = s, T_C = temps, T_K = TK, x2 = x2, gamma_inf = g,
                                mw_solvent = mw_v, stringsAsFactors = FALSE)
        incProgress(1 / n, detail = s)
      }
    })
    res <- do.call(rbind, rows)
    R <- 8.314462
    lnK <- (dH / (R * Tm)) * (1 - Tm / res$T_K)
    if (is.finite(dCp)) lnK <- lnK - (dCp / R) * (log(Tm / res$T_K) - Tm / res$T_K + 1)
    res$x_ideal <- pmin(exp(lnK), 1)
    res$gamma_sat <- ifelse(is.finite(res$x2) & res$x2 > 0, res$x_ideal / res$x2, NA_real_)
    res$molten <- res$T_K >= Tm
    res$g_per_100g <- ifelse(is.finite(mw_s) & is.finite(res$mw_solvent) & is.finite(res$x2) & res$x2 < 1,
                             100 * res$x2 * mw_s / ((1 - res$x2) * res$mw_solvent), NA_real_)
    if (!any(is.finite(res$x2))) {
      showNotification(i18n_r()$t("No solubility could be computed for these solvents."), type = "error"); return() }
    if (length(failed))
      showNotification(sprintf(i18n_r()$t("No result for: %s"), paste(failed, collapse = ", ")), type = "warning", duration = 6)
    if (any(res$molten))
      showNotification(i18n_r()$t("At or above the melting point the solute is molten (x2 = 1); those rows are flagged."), type = "warning", duration = 6)
    sle_state$res <- res
    sle_state$meta <- list(solute = key, Tm = Tm, dHfus = dH, dCp = dCp, model = model, src = sle_state$fus_src %||% "database",
                           mw = mw_s)
  })
  observeEvent(input$sle_reset, {
    sle_state$res <- NULL; sle_state$meta <- NULL
    cc <- sle_comp()
    if (!is.null(cc)) updateSelectizeInput(session, "sle_solvents", choices = sle_choices(cc),
                                           selected = intersect(sle_default_solvents, cc$jcosmo), server = TRUE)
    .u_mark("sle_temps", "T")
    updateTextInput(session, "sle_temps", value = .sle_temps_text(c(5, 25, 50)))
    showNotification(i18n_r()$t("Results cleared."), type = "message", duration = 2)
  })
  output$sle_has_results <- reactive({ !is.null(sle_state$res) })
  outputOptions(output, "sle_has_results", suspendWhenHidden = FALSE)

  # Ranking summary: highest solubility (dissolution / crystallisation solvent), lowest (antisolvent) and the
  # strongest temperature dependence (cooling crystallisation) when >1 temperature was evaluated.
  sle_rank <- reactive({
    res <- sle_state$res; req(res)
    ok <- res[is.finite(res$x2), , drop = FALSE]
    agg <- do.call(rbind, lapply(split(ok, ok$solvent), function(g) {
      g <- g[order(g$T_K), ]
      data.frame(solvent = g$solvent[1], x_hi = g$x2[nrow(g)], x_lo = g$x2[1],
                 ratio = if (nrow(g) > 1 && g$x2[1] > 0) g$x2[nrow(g)] / g$x2[1] else NA_real_, stringsAsFactors = FALSE) }))
    agg[order(-agg$x_hi), , drop = FALSE]
  })
  output$sle_summary_ui <- renderUI({
    a <- sle_rank(); req(nrow(a) > 0); m <- sle_state$meta
    best <- a$solvent[1]; worst <- a$solvent[nrow(a)]
    cool <- if (any(is.finite(a$ratio))) a$solvent[which.max(a$ratio)] else NA_character_
    item <- function(lbl, val, col) tags$span(style = sprintf("display:inline-block; margin:0 14px 6px 0; padding:4px 10px; border-radius:4px; background:%s; color:white;", col),
      tags$b(paste0(lbl, ": ")), val)
    tagList(
      div(item(i18n_r()$t("Highest solubility"), best, "#2e7d32"),
          item(i18n_r()$t("Lowest solubility (antisolvent candidate)"), worst, "#c0392b"),
          if (!is.na(cool)) item(i18n_r()$t("Strongest temperature dependence (cooling crystallisation)"),
                                 sprintf("%s (×%.1f)", cool, max(a$ratio, na.rm = TRUE)), "#1f78b4")),
      tags$small(class = "text-muted", sprintf("%s: %s  |  Tm = %.1f %s, ΔHfus = %.2f kJ/mol  |  CSP-%s",
        i18n_r()$t("Solute"), m$solute, .uo(m$Tm, "Tabs"), .ul("Tabs"), m$dHfus / 1000, m$model)))
  })
  sle_gg <- function() {
    res <- sle_state$res; req(res); a <- sle_rank()
    d <- res[is.finite(res$x2) & res$x2 > 0, , drop = FALSE]
    d$solvent <- factor(d$solvent, levels = a$solvent)
    d$T_C <- .uo(d$T_C, "T")                                                          # display temperature unit
    if (length(unique(d$T_C)) == 1) {
      ggplot2::ggplot(d, ggplot2::aes(x = solvent, y = x2)) +
        ggplot2::geom_col(fill = "#3c8dbc") + ggplot2::scale_y_log10() +
        ggplot2::labs(x = NULL, y = "x2 (mole fraction)", title = sprintf("%s, %g %s", sle_state$meta$solute, d$T_C[1], .ul("T"))) +
        ggplot2::theme_minimal(base_size = 11) + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 40, hjust = 1))
    } else {
      ggplot2::ggplot(d, ggplot2::aes(x = T_C, y = x2, colour = solvent)) +
        ggplot2::geom_line() + ggplot2::geom_point(size = 1.8) + ggplot2::scale_y_log10() +
        ggplot2::labs(x = paste0("T (", .ul("T"), ")"), y = "x2 (mole fraction)", colour = i18n_r()$t("Solvent"), title = sle_state$meta$solute) +
        ggplot2::theme_minimal(base_size = 11)
    }
  }
  output$sle_plot <- plotly::renderPlotly({
    res <- sle_state$res
    shiny::validate(shiny::need(!is.null(res) && any(is.finite(res$x2)), i18n_r()$t("No results yet.")))
    quiet_ggplotly(sle_gg())
  })
  .sle_table_df <- function(tr = i18n_r()) {
    res <- sle_state$res; if (is.null(res)) return(NULL); a <- sle_rank()
    res <- res[order(match(res$solvent, a$solvent), res$T_K), , drop = FALSE]
    out <- data.frame(res$solvent, .uo(res$T_C, "T"), signif(res$x2, 4), round(log10(res$x2), 3), signif(res$g_per_100g, 4),
                      signif(res$x_ideal, 4), signif(res$gamma_sat, 4),
                      ifelse(res$molten, tr$t("molten (T ≥ Tm)"), ""), stringsAsFactors = FALSE, check.names = FALSE)
    names(out) <- c(tr$t("Solvent"), paste0("T (", .ul("T"), ")"), "x2 (mol/mol)", "log10 x2", tr$t("g solute / 100 g solvent"),
                    tr$t("Ideal x2"), tr$t("Activity coefficient at saturation"), tr$t("Note"))
    out
  }
  .sle_gamma_df <- function(tr = i18n_r()) {
    res <- sle_state$res; if (is.null(res)) return(NULL)
    res <- res[order(res$gamma_inf, res$T_K), , drop = FALSE]
    out <- data.frame(res$solvent, .uo(res$T_C, "T"), signif(res$gamma_inf, 4), round(log(res$gamma_inf), 3), stringsAsFactors = FALSE, check.names = FALSE)
    names(out) <- c(tr$t("Solvent"), paste0("T (", .ul("T"), ")"), "γ∞", "ln γ∞")
    out
  }
  output$sle_table <- DT::renderDataTable({
    df <- .sle_table_df(); shiny::validate(shiny::need(!is.null(df), i18n_r()$t("No results yet.")))
    DT::datatable(df, rownames = FALSE, selection = "none",
      caption = htmltools::tags$caption(style = "caption-side: bottom; font-size:0.82em; color:#777;",
        i18n_r()$t("x2 from the COSMO-SAC-Phi (CSP) solid-liquid equilibrium x2·γ2 = exp(fusion term). Ideal x2 ignores solute-solvent interactions; an activity coefficient above 1 means the solvent dissolves the solute worse than ideal. Mass solubility needs both molar masses and is blank when a structure is unavailable.")),
      options = list(pageLength = 15, scrollX = TRUE, dom = "tip", language = tablang()))
  })
  output$sle_gamma_table <- DT::renderDataTable({
    df <- .sle_gamma_df(); shiny::validate(shiny::need(!is.null(df), i18n_r()$t("No results yet.")))
    DT::datatable(df, rownames = FALSE, selection = "none",
      caption = htmltools::tags$caption(style = "caption-side: bottom; font-size:0.82em; color:#777;",
        i18n_r()$t("Infinite-dilution activity coefficient of the solute in each solvent (csp_gamma). Lower γ∞ = stronger solute-solvent affinity; the ratio of two γ∞ values is the liquid-liquid distribution coefficient between those solvents.")),
      options = list(pageLength = 15, scrollX = TRUE, dom = "tip", language = tablang()))
  })
  output$sfe_aux_tool_sle_HELP <- renderUI({ create_help_modal(i18n_r, "sfe_aux_tool_sle_help_en") })
  outputOptions(output, "sfe_aux_tool_sle_HELP", suspendWhenHidden = FALSE)

  output$sle_export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp(paste0("solid_solubility_",
      gsub("[^A-Za-z0-9]", "_", sle_state$meta$solute %||% "solute"))), ".csv"),
    content = function(file) {
      m <- sle_state$meta %||% list()
      setup <- data.frame(item = c(i18n_r()$t("Solute"), .u_relab(i18n_r()$t("Melting point (K)")), i18n_r()$t("ΔHfus (kJ/mol)"), i18n_r()$t("CSP model")),
                          value = c(m$solute %||% "", .aux_fmt(.uo(m$Tm %||% NA, "Tabs"), 5), .aux_fmt((m$dHfus %||% NA) / 1000, 4), m$model %||% ""))
      .aux_write_blocks(file, stats::setNames(list(setup, .sle_table_df(), .sle_gamma_df()),
        c(i18n_r()$t("Setup"), i18n_r()$t("Solubility in Liquid Solvents"), i18n_r()$t("Infinite-Dilution Activity Coefficients"))))
    }, contentType = "text/csv")
  .sle_write_pdf <- function(file) isolate({
      req(sle_state$res); m <- sle_state$meta; rm <- .aux_report_meta()
      src <- switch(m$src %||% "database", database = i18n_r()$t("CSP database (experimental)"), estimated = i18n_r()$t("estimated from structure"), i18n_r()$t("user value"))
      a <- sle_rank()
      export <- list(
        title = i18n_r()$t("Solid Solubility in Solvents — Report"),
        intro = paste0(i18n_r()$t("Solid-liquid equilibrium solubility of the solute in liquid solvents (COSMO-SAC-Phi)"), ": ", m$solute),
        setup = list(list(label = i18n_r()$t("Solute"), value = m$solute),
                     list(label = .u_relab(i18n_r()$t("Melting point (K)")), value = sprintf("%.2f", .uo(m$Tm, "Tabs"))),
                     list(label = i18n_r()$t("ΔHfus (kJ/mol)"), value = sprintf("%.3f (%s)", m$dHfus / 1000, src)),
                     list(label = i18n_r()$t("CSP model"), value = paste0("CSP-", m$model)),
                     list(label = i18n_r()$t("Highest solubility"), value = a$solvent[1]),
                     list(label = i18n_r()$t("Lowest solubility (antisolvent candidate)"), value = a$solvent[nrow(a)])),
        sections = list(
          list(title = i18n_r()$t("Solubility in Liquid Solvents"), table = .sle_table_df(), digits = 4,
               plots = list(list(plot = tryCatch(sle_gg(), error = function(e) NULL), height = 3.6))),
          list(title = i18n_r()$t("Infinite-Dilution Activity Coefficients"), table = .sle_gamma_df(), digits = 4,
               paragraph = i18n_r()$t("Infinite-dilution activity coefficient of the solute in each solvent (csp_gamma). Lower γ∞ = stronger solute-solvent affinity; the ratio of two γ∞ values is the liquid-liquid distribution coefficient between those solvents."))))
      build_module_pdf_report(export, i18n_r(), file, company = rm$ver, logo = rm$logo)
  })
  output$sle_export_pdf <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_solid_solubility_report"), ".pdf"),
    content = function(file) {
      req(sle_state$res)
      pid <- showNotification(i18n_r()$t("Preparing export..."), type = "message", duration = NULL); on.exit(removeNotification(pid), add = TRUE)
      tryCatch(.sle_write_pdf(file),
        error = function(e) showNotification(paste(i18n_r()$t("Error exporting plots:"), e$message), type = "error", duration = 8))
    }, contentType = "application/pdf")

  # ================= Model validation viewer (openCOSMO-RS-Phi + CSP-2021) =================
  # openCOSMO-RS-Phi: the bundled global validation (ocrsphi_validation()); CSP-2021: the residual set behind
  # pred_interval() (solubility_source_data() measurements vs csp_solubility()). Parity plot by compound class,
  # per-class metrics (log10 units) and the prediction-uncertainty summary of every method.
  mval_sets <- c("ocrsphi_4par_psat|external", "ocrsphi_zini_psat|external", "ocrsphi_zini_raw|holdout", "ocrsphi_zini_raw|training")
  mval_set_labels <- function() stats::setNames(mval_sets, c(
    i18n_r()$t("Vapour-pressure route, external (4-parameter)"), i18n_r()$t("Vapour-pressure route, external (Zini)"),
    i18n_r()$t("Raw-solubility route, held-out points"), i18n_r()$t("Raw-solubility route, training points")))
  mval_cat_choices <- function() stats::setNames(c("Valid", "High error", "Fusion unknown"),
    c(i18n_r()$t("Valid"), i18n_r()$t("High error"), i18n_r()$t("Fusion unknown")))
  output$mval_inputs_ui <- renderUI({
    tagList(
      radioButtons(ns("mval_engine"), i18n_r()$t("Engine"), inline = TRUE,
        choices = c("openCOSMO-RS-Phi" = "ocrsphi", "CSP-2021" = "csp"), selected = isolate(input$mval_engine) %||% "ocrsphi"),
      conditionalPanel(sprintf("input['%s'] == 'ocrsphi'", ns("mval_engine")),
        selectInput(ns("mval_set"), i18n_r()$t("Evaluation set"), choices = mval_set_labels(),
                    selected = isolate(input$mval_set) %||% mval_sets[1], width = "100%"),
        checkboxGroupInput(ns("mval_cats"), i18n_r()$t("Point categories"), choices = mval_cat_choices(),
                           selected = isolate(input$mval_cats) %||% c("Valid", "High error"))),
      selectizeInput(ns("mval_compounds"), i18n_r()$t("Filter by compound (empty = all)"), choices = NULL, multiple = TRUE,
                     width = "100%", options = list(plugins = list("remove_button"))),
      div(class = "ck-flush", checkboxInput(ns("mval_by_class"), i18n_r()$t("Colour by compound class"),
                                           value = isolate(input$mval_by_class) %||% TRUE)))
  })
  outputOptions(output, "mval_inputs_ui", suspendWhenHidden = FALSE)

  mval_base <- reactive({
    eng <- input$mval_engine %||% "ocrsphi"
    if (eng == "csp") {
      f <- .aux_ns("pred_residuals"); x <- if (is.null(f)) NULL else tryCatch(f("solubility", "csp"), error = function(e) NULL)
      if (is.null(x) || !nrow(x)) return(NULL)
      d <- data.frame(compound = x$compound, experimental = x$experimental, predicted = x$predicted,
                      T_K = x$T_K %||% NA_real_, P_bar = x$P_bar %||% NA_real_, source = x$source %||% "",
                      category = "", stringsAsFactors = FALSE)
      d$class <- .aux_class_of(d$compound)
      return(d)
    }
    v <- tryCatch(ocrsphi_validation(), error = function(e) NULL); if (is.null(v)) return(NULL)
    sel <- strsplit(input$mval_set %||% mval_sets[1], "|", fixed = TRUE)[[1]]
    p <- v$predictions[v$predictions$method == sel[1] & v$predictions$evaluation_role == sel[2], , drop = FALSE]
    p <- p[is.finite(p$experimental) & is.finite(p$predicted), , drop = FALSE]
    if (!nrow(p)) return(NULL)
    d <- data.frame(compound = p$name, experimental = p$experimental, predicted = p$predicted, T_K = p$T_K, P_bar = p$P_bar,
                    source = p$source, category = p$category, stringsAsFactors = FALSE)
    d$class <- .aux_class_of(p$name, p$cas, p$smiles)
    d
  })
  observeEvent(mval_base(), {
    d <- mval_base(); comps <- if (is.null(d)) character(0) else sort(unique(d$compound))
    updateSelectizeInput(session, "mval_compounds", choices = comps,
                         selected = intersect(isolate(input$mval_compounds) %||% character(0), comps), server = TRUE)
  }, ignoreNULL = FALSE)
  mval_data <- reactive({
    d <- mval_base(); if (is.null(d)) return(NULL)
    if ((input$mval_engine %||% "ocrsphi") == "ocrsphi") d <- d[d$category %in% (input$mval_cats %||% character(0)), , drop = FALSE]
    cs <- input$mval_compounds; if (length(cs)) d <- d[d$compound %in% cs, , drop = FALSE]
    d$resid <- d$predicted - d$experimental
    d
  })
  output$mval_has_results <- reactive({ d <- tryCatch(mval_data(), error = function(e) NULL); !is.null(d) && nrow(d) > 0 })
  outputOptions(output, "mval_has_results", suspendWhenHidden = FALSE)

  .mval_metrics <- function(d, tr = i18n_r()) {
    one <- function(g, lab) data.frame(class = lab, n = nrow(g), n_compounds = length(unique(g$compound)),
      bias = mean(g$resid), rmse = sqrt(mean(g$resid^2)), median_ald = stats::median(abs(g$resid)),
      within2x = 100 * mean(abs(g$resid) <= log10(2)), within10x = 100 * mean(abs(g$resid) <= 1), stringsAsFactors = FALSE)
    rows <- c(list(one(d, tr$t("All"))), lapply(sort(unique(d$class)), function(k) one(d[d$class == k, , drop = FALSE], tr$t(k))))
    out <- do.call(rbind, rows)
    out[, 4:8] <- lapply(out[, 4:8], function(x) round(x, 3))
    names(out) <- c(tr$t("Compound class"), tr$t("Points"), tr$t("Compounds"), tr$t("Bias (log10)"), "RMSE (log10)",
                    tr$t("Median |error| (log10)"), tr$t("Within 2× (%)"), tr$t("Within 10× (%)"))
    out
  }
  output$mval_info <- renderUI({
    d <- mval_data(); shiny::validate(shiny::need(!is.null(d) && nrow(d) > 0, i18n_r()$t("No validation points match the current filters.")))
    eng <- input$mval_engine %||% "ocrsphi"
    note <- if (eng == "csp") i18n_r()$t("CSP-2021: every pure-CO2 solid-solubility measurement in the bundled source data for CSP compounds with experimental fusion data. CSP parameters were fitted to vapour pressure, so these points are an independent test.")
            else i18n_r()$t("openCOSMO-RS-Phi global validation: external = compounds fitted to vapour pressure only (independent test); held-out = solubility points withheld from the fit; training = points used in the fit.")
    tagList(
      tags$p(HTML(sprintf("<b>%s:</b> %d &nbsp; <b>%s:</b> %d &nbsp; <b>RMSE:</b> %.2f log10 &nbsp; <b>%s:</b> %+.2f",
        i18n_r()$t("Points"), nrow(d), i18n_r()$t("Compounds"), length(unique(d$compound)), sqrt(mean(d$resid^2)),
        i18n_r()$t("Bias"), mean(d$resid)))),
      tags$small(class = "text-muted", note))
  })
  mval_gg <- function() {
    d <- mval_data(); req(!is.null(d), nrow(d) > 0)
    lim <- range(c(d$experimental, d$predicted)); lim <- lim + c(-0.3, 0.3)
    col_by <- isTRUE(input$mval_by_class)
    g <- ggplot2::ggplot(d, ggplot2::aes(x = experimental, y = predicted)) +
      ggplot2::geom_abline(slope = 1, intercept = 0, colour = "#333") +
      ggplot2::geom_abline(slope = 1, intercept = c(-1, 1), colour = "#999", linetype = "dashed") +
      ggplot2::coord_equal(xlim = lim, ylim = lim) +
      ggplot2::labs(x = "log10 y2 (measured)", y = "log10 y2 (predicted)", colour = i18n_r()$t("Compound class"),
                    title = if ((input$mval_engine %||% "ocrsphi") == "csp") "CSP-2021" else "openCOSMO-RS-Phi") +
      ggplot2::theme_minimal(base_size = 11)
    if (col_by) g + ggplot2::geom_point(ggplot2::aes(colour = class), alpha = 0.6, size = 1.6)
    else g + ggplot2::geom_point(colour = "#3c8dbc", alpha = 0.6, size = 1.6)
  }
  output$mval_parity_plot <- plotly::renderPlotly({
    d <- mval_data(); shiny::validate(shiny::need(!is.null(d) && nrow(d) > 0, i18n_r()$t("No validation points match the current filters.")))
    col_by <- isTRUE(input$mval_by_class)
    txt <- sprintf("%s<br>T = %.1f %s, P = %.0f %s<br>%s", d$compound, .uo(d$T_K, "Tabs"), .ul("Tabs"), .uo(d$P_bar, "P"), .ul("P"),
                   substr(d$source, 1, 60))
    lim <- range(c(d$experimental, d$predicted)) + c(-0.3, 0.3)
    p <- plotly::plot_ly()
    p <- plotly::add_trace(p, x = lim, y = lim, type = "scatter", mode = "lines", line = list(color = "#333"),
                           name = "1:1", hoverinfo = "skip")
    p <- plotly::add_trace(p, x = lim, y = lim + 1, type = "scatter", mode = "lines", line = list(color = "#999", dash = "dash"),
                           name = "×10", hoverinfo = "skip")
    p <- plotly::add_trace(p, x = lim, y = lim - 1, type = "scatter", mode = "lines", line = list(color = "#999", dash = "dash"),
                           name = "÷10", hoverinfo = "skip", showlegend = FALSE)
    if (col_by) {
      for (k in sort(unique(d$class))) { s <- d$class == k
        p <- plotly::add_trace(p, x = d$experimental[s], y = d$predicted[s], type = "scatter", mode = "markers",
          name = i18n_r()$t(k), text = txt[s], hoverinfo = "text+x+y", marker = list(size = 6, opacity = 0.65)) }
    } else {
      p <- plotly::add_trace(p, x = d$experimental, y = d$predicted, type = "scatter", mode = "markers", name = i18n_r()$t("Points"),
        text = txt, hoverinfo = "text+x+y", marker = list(size = 6, opacity = 0.65, color = "#3c8dbc"))
    }
    plotly::layout(p, xaxis = list(title = "log<sub>10</sub> y<sub>2</sub> (measured)", range = lim),
                   yaxis = list(title = "log<sub>10</sub> y<sub>2</sub> (predicted)", range = lim, scaleanchor = "x"),
                   legend = list(title = list(text = i18n_r()$t("Compound class"))))
  })
  output$mval_metrics_table <- DT::renderDataTable({
    d <- mval_data(); shiny::validate(shiny::need(!is.null(d) && nrow(d) > 0, i18n_r()$t("No validation points match the current filters.")))
    DT::datatable(.mval_metrics(d), rownames = FALSE, selection = "none",
      options = list(pageLength = 25, scrollX = TRUE, dom = "tip", language = tablang()))
  })
  mval_unc <- reactive({
    f <- .aux_ns("pred_uncertainty_table"); if (is.null(f)) return(NULL)
    withProgress(message = i18n_r()$t("Computing uncertainty statistics..."), value = 0.5,
                 tryCatch(f(level = 0.9), error = function(e) NULL))
  })
  .mval_unc_df <- function(tr = i18n_r()) {
    u <- mval_unc(); if (is.null(u)) return(NULL)
    out <- data.frame(u$property, u$method, u$stratum, u$scale, u$unit, u$n, u$n_compounds,
                      round(u$bias, 3), round(u$rmse, 3), round(u$lower_offset, 3), round(u$upper_offset, 3),
                      round(100 * u$cv_coverage, 1), stringsAsFactors = FALSE, check.names = FALSE)
    names(out) <- c(tr$t("Property"), tr$t("Method"), tr$t("Reliability tier"), tr$t("Error scale"), tr$t("Unit"),
                    tr$t("Points"), tr$t("Compounds"), tr$t("Bias"), "RMSE", tr$t("Lower offset (5%)"),
                    tr$t("Upper offset (95%)"), tr$t("Cross-validated coverage (%)"))
    out
  }
  output$mval_unc_note <- renderUI(tags$small(class = "text-muted",
    i18n_r()$t("90% ranges used across the app: the 5% and 95% quantiles of the signed residuals (measured minus predicted) of each method on its validation set, compound-weighted. Cross-validated coverage = share of held-out compounds whose value fell inside the range when it was rebuilt without them (5-fold); values well below 90% mean the range is optimistic for new compounds.")))
  output$mval_unc_table <- DT::renderDataTable({
    df <- .mval_unc_df(); shiny::validate(shiny::need(!is.null(df), i18n_r()$t("No results yet.")))
    DT::datatable(df, rownames = FALSE, selection = "none", filter = "top",
      options = list(pageLength = 15, scrollX = TRUE, dom = "tip", language = tablang()))
  })
  observeEvent(input$mval_reset, {
    updateRadioButtons(session, "mval_engine", selected = "ocrsphi")
    updateSelectInput(session, "mval_set", selected = mval_sets[1])
    updateCheckboxGroupInput(session, "mval_cats", selected = c("Valid", "High error"))
    updateSelectizeInput(session, "mval_compounds", selected = character(0))
    updateCheckboxInput(session, "mval_by_class", value = TRUE)
  })
  output$sfe_aux_tool_mval_HELP <- renderUI({ create_help_modal(i18n_r, "sfe_aux_tool_mval_help_en") })
  outputOptions(output, "sfe_aux_tool_mval_HELP", suspendWhenHidden = FALSE)
  .mval_setup <- function() {
    eng <- input$mval_engine %||% "ocrsphi"
    s <- list(list(label = i18n_r()$t("Engine"), value = if (eng == "csp") "CSP-2021" else "openCOSMO-RS-Phi"))
    if (eng == "ocrsphi") s <- c(s, list(
      list(label = i18n_r()$t("Evaluation set"), value = names(mval_set_labels())[match(input$mval_set %||% mval_sets[1], mval_sets)]),
      list(label = i18n_r()$t("Point categories"), value = paste(vapply(input$mval_cats %||% character(0), function(k) i18n_r()$t(k), character(1)), collapse = ", "))))
    cs <- input$mval_compounds
    s <- c(s, list(list(label = i18n_r()$t("Compounds"), value = if (length(cs)) paste(cs, collapse = ", ") else i18n_r()$t("All"))))
    s
  }
  output$mval_export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp(paste0("model_validation_", input$mval_engine %||% "ocrsphi")), ".csv"),
    content = function(file) {
      d <- mval_data(); req(!is.null(d))
      setup <- do.call(rbind, lapply(.mval_setup(), function(k) data.frame(item = k$label, value = k$value, stringsAsFactors = FALSE)))
      pts <- .u_csv_df(data.frame(compound = d$compound, class = d$class, category = d$category, T_K = d$T_K, P_bar = d$P_bar,
                        log10_y_measured = d$experimental, log10_y_predicted = d$predicted, error_log10 = d$resid,
                        source = d$source, stringsAsFactors = FALSE))
      .aux_write_blocks(file, stats::setNames(list(setup, .mval_metrics(d), pts),
        c(i18n_r()$t("Setup"), i18n_r()$t("Accuracy by Compound Class"), i18n_r()$t("Validation points"))))
    }, contentType = "text/csv")
  .mval_write_pdf <- function(file) isolate({
      d <- mval_data(); req(!is.null(d), nrow(d) > 0); rm <- .aux_report_meta()
      export <- list(
        title = i18n_r()$t("Model Validation — Report"),
        intro = i18n_r()$t("Predicted vs measured scCO2 solubility (log10 mole fraction) for the selected engine and validation set."),
        setup = .mval_setup(),
        sections = list(
          list(title = i18n_r()$t("Parity Plot"), plots = list(list(plot = tryCatch(mval_gg(), error = function(e) NULL), height = 4.2))),
          list(title = i18n_r()$t("Accuracy by Compound Class"), table = .mval_metrics(d), digits = 3)))
      build_module_pdf_report(export, i18n_r(), file, company = rm$ver, logo = rm$logo)
  })
  output$mval_export_pdf <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_model_validation_report"), ".pdf"),
    content = function(file) {
      d <- mval_data(); req(!is.null(d), nrow(d) > 0)
      pid <- showNotification(i18n_r()$t("Preparing export..."), type = "message", duration = NULL); on.exit(removeNotification(pid), add = TRUE)
      tryCatch(.mval_write_pdf(file),
        error = function(e) showNotification(paste(i18n_r()$t("Error exporting plots:"), e$message), type = "error", duration = 8))
    }, contentType = "application/pdf")

  # ================= Combined project report (utils/project_report.R) =================
  # One PDF of the tabs with results: Fit Solubility Data, Solid Solubility in Solvents, and Model Validation once
  # the user has opened that tab (it shows bundled data, so it would otherwise always count as "results").
  mval_visited <- reactiveVal(FALSE)
  observeEvent(input$aux_tools_tabset, { if (identical(input$aux_tools_tabset, "model_val")) mval_visited(TRUE) })
  .aux_report_parts <- function() isolate({
    parts <- list()
    if (!is.null(sfit_state$cmp)) parts$fit <- .sfit_write_pdf
    if (!is.null(sle_state$res)) parts$sle <- .sle_write_pdf
    if (mval_visited()) { d <- tryCatch(mval_data(), error = function(e) NULL)
      if (!is.null(d) && nrow(d) > 0) parts$mval <- .mval_write_pdf }
    parts
  })
  .aux_write_report <- function(file) {
    parts <- .aux_report_parts(); if (!length(parts)) stop("No results in the Auxiliary Tools yet.")
    if (length(parts) == 1) return(invisible(parts[[1]](file)))
    tmp <- vapply(names(parts), function(nm) tempfile(paste0("aux_", nm, "_"), fileext = ".pdf"), character(1))
    on.exit(unlink(tmp), add = TRUE)
    for (k in seq_along(parts)) parts[[k]](tmp[[k]])
    ok <- file.exists(tmp) & file.info(tmp)$size > 0
    if (!any(ok)) stop("The Auxiliary Tools report could not be generated.")
    qpdf::pdf_combine(unname(tmp[ok]), output = file)
    invisible(file)
  }
  if (exists("register_report")) register_report(session, id = "auxiliary_tools", title = i18n$t("Auxiliary Tools"),
    fn = .aux_write_report, available = function() length(.aux_report_parts()) > 0)

}
