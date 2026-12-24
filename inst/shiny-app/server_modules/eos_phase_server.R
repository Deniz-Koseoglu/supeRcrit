# Process Simulation - Phase Behaviour Server Module
# CO2 + solute(s) phase behaviour with the GC(A)-EOS. Solutes come from the
# session store (eos_rv$saved_components, empty until Load Examples / Load from
# Disk); CO2 is the implicit light component. Three calculations are shown as
# tabs and computed lazily on first view (flash / P-x,y / critical locus).
eos_phase_server <- function(input, output, session, defaults, i18n, tablang, eos_rv) {

  ns <- session$ns
  i18n_r <- reactive({ i18n })

  # ---- Display units (utils/units.R) ------------------------------------
  # The module's user-facing quantities are internally degC (temperatures: flash / P-x,y T, locus sweep, separator
  # stages) and bar (flash P, separator stages, scan, P-x,y + critical-locus pressures; the EOS itself works in K /
  # atm and is converted right at the package calls). Display = the preferred unit via u_out / u_in with q = "T" /
  # "P"; with the default preference (bar, degC) these are identities, so the module shows exactly what it always
  # did. Stored results (eos_state / sep_state) stay internal; tables / plots / exports convert at render time.
  if (!exists("u_out", mode = "function")) source(system.file("shiny-app", "utils", "units.R", package = "supeRcrit"), local = TRUE)
  t_def <- function() identical(units_pref()$T, "C")
  p_def <- function() identical(units_pref()$P, "bar")
  # Rewrite the unit inside an (already translated) label: "°C" -> preferred T unit, "(bar)" -> preferred P unit
  .uT <- function(s) if (t_def()) s else gsub("°C", u_lab("T"), s, fixed = TRUE)
  .uP <- function(s) if (p_def()) s else gsub("\\((bar|\u0431\u0430\u0440)\\)", paste0("(", u_lab("P"), ")"), s)
  # Display value of a server-rendered T / P input: its current value, converted when the unit it was last shown
  # in differs from the current preference (a unit switch keeps the physical value); else the internal default.
  .u_shown <- new.env(parent = emptyenv())
  .u_val <- function(id, q, default, digits = 4) {
    now <- units_pref()[[q]]; old <- .u_shown[[id]] %||% now
    cur <- isolate(input[[id]]); .u_shown[[id]] <- now
    if (is.null(cur)) return(if (is.null(default) || identical(now, UNIT_INTERNAL[[q]])) default
                             else round(u_out(suppressWarnings(as.numeric(default)), q), digits))
    if (identical(old, now)) cur else round(u_out(u_in(suppressWarnings(as.numeric(cur)), q, unit = old), q, unit = now), digits)
  }
  .u_rng <- function(r, q) if (identical(units_pref()[[q]], UNIT_INTERNAL[[q]])) r else round(u_out(r, q), 2)
  .num_in <- function(x, q) if (is.null(x)) NULL else u_in(suppressWarnings(as.numeric(x)), q)   # display -> internal (identity by default)
  p_dig <- function() if (identical(units_pref()$P, "MPa")) 3 else 1   # decimals of a displayed pressure (1 in bar, as before)

  bar2atm <- function(b) b * 0.986923
  atm2bar <- function(a) a * 1.01325
  model_pretty <- function(m) switch(m %||% "gceos",
    gcaeos = "GCA-EOS", `gceos-fae` = "GC-EOS (esters)", `gceos-hmw` = "GC-EOS (high-MW)",
    diaz2005 = "GC-EOS (Diaz terpenes)", ganan2011 = "GC-EOS (Ganan terpenes)", "GC-EOS")
  co2_html <- "CO<sub>2</sub>"
  disp_name <- function(nm) ifelse(nm == "CO2", co2_html, nm)   # subscript CO2 for display
  # checkbox label for a session component: name | model | acquired-time
  solute_label <- function(c) {
    ts <- c$timestamp %||% ""
    tdisp <- if (ts %in% c("seed", "")) i18n_r()$t("example") else ts
    sprintf("%s | %s | %s", c$name, model_pretty(c$model), tdisp)
  }
  fmt_num <- function(x, digits = 4) {
    if (is.null(x) || length(x) == 0 || is.na(x)) return("—")
    s <- formatC(round(x, digits), format = "f", digits = digits)
    if (grepl(".", s, fixed = TRUE)) s <- sub("\\.?0+$", "", s)   # strip trailing zeros only past the decimal (else "100" -> "1")
    s
  }
  CO2_DC <- 3.1289; CO2_TC <- 304.2; CO2_MW <- 44.01
  T_RANGE <- c(0, 300); P_RANGE <- c(1, 1000)
  PR_ATM  <- c(5, 400)   # pressure search bracket for the envelope / critical (atm)

  eos_state <- reactiveValues(ctx = NULL, flash = NULL, pxy = NULL, locus = NULL)

  # ---- solute registry (session components) ----------------------------
  solute_registry <- reactive({
    sc <- eos_rv$saved_components; reg <- list()
    for (i in seq_along(sc)) {
      cc <- sc[[i]]$component
      if (is.null(cc) || is.null(cc$groups)) next
      smi <- cc$smiles %||% ""
      mw <- cc$MW %||% (if (nzchar(smi)) tryCatch(rcdk::get.natural.mass(rcdk::parse.smiles(smi)[[1]]), error = function(e) NA_real_) else NA_real_)
      reg[[as.character(i)]] <- list(idx = i, name = cc$name %||% paste("Component", i),
        groups = unlist(cc$groups), dc = cc$dc, Tc = cc$Tc, model = cc$model %||% "gceos", smiles = smi, mw = mw,
        timestamp = sc[[i]]$timestamp %||% "")
    }
    reg
  })

  # ---- range-badge helper (label_node may be HTML / i18n tag) ----------
  # `value` is in the display unit; `lo` / `hi` are the internal bounds of quantity q ("T" degC | "P" bar).
  badge_num <- function(id_in, badge_id, label_node, helptxt, value, lo, hi, step, q = "T") {
    vi <- .num_in(value, q)
    bad <- is.null(vi) || is.na(vi) || vi < lo || vi > hi
    rd <- .u_rng(c(lo, hi), q)
    tags$div(
      tags$label(class = "control-label", style = "display:flex; align-items:center; justify-content:space-between; width:100%;",
        tags$span(label_node, input_help(i18n_r()$t(helptxt), buttonLabel = i18n_r()$t("OK"))),
        tags$span(paste0(round(rd[1]), "–", round(rd[2])), id = ns(badge_id),
          style = sprintf("font-size:10px; padding:1px 5px; border-radius:3px; background-color:%s; color:white; font-weight:normal;",
                          if (bad) "#dc3545" else "#6c757d"))),
      numericInput(ns(id_in), label = NULL, value = value, min = rd[1], max = rd[2], step = step))
  }
  recolor <- function(badge_id, value, lo, hi) {
    bad <- is.null(value) || length(value) == 0 || any(is.na(value)) || any(value < lo) || any(value > hi)
    shinyjs::runjs(sprintf("$('#%s').css('background-color','%s');", ns(badge_id), if (bad) "#dc3545" else "#6c757d"))
  }
  # badges / range checks compare INTERNAL values (inputs converted from the display unit) with the internal ranges
  observeEvent(input$temp_c, recolor("temp_badge", .num_in(input$temp_c, "T"), T_RANGE[1], T_RANGE[2]), ignoreInit = TRUE)
  observeEvent(input$pres_bar, recolor("pres_badge", .num_in(input$pres_bar, "P"), P_RANGE[1], P_RANGE[2]), ignoreInit = TRUE)
  observeEvent(input$tmin_c, recolor("tmin_badge", .num_in(input$tmin_c, "T"), T_RANGE[1], T_RANGE[2]), ignoreInit = TRUE)
  observeEvent(input$tmax_c, recolor("tmax_badge", .num_in(input$tmax_c, "T"), T_RANGE[1], T_RANGE[2]), ignoreInit = TRUE)
  observeEvent(input$locus_tvals, recolor("ltv_badge", .num_in(input$locus_tvals, "T"), T_RANGE[1], T_RANGE[2]),
               ignoreInit = TRUE, ignoreNULL = FALSE)

  validate_ranges <- function() {
    bad <- c()
    chk <- function(v, lo, hi, lbl) if (is.null(v) || is.na(v) || v < lo || v > hi) bad <<- c(bad, lbl)
    chk(.num_in(input$temp_c, "T"), T_RANGE[1], T_RANGE[2], .uT(i18n$t("Temperature (°C)")))
    chk(.num_in(input$pres_bar, "P"), P_RANGE[1], P_RANGE[2], .uP(i18n$t("Pressure (bar)")))
    if ((input$locus_mode %||% "range") == "tags") {
      v <- .num_in(input$locus_tvals, "T")
      if (length(v) > 0 && (any(is.na(v)) || any(v < T_RANGE[1]) || any(v > T_RANGE[2]))) bad <- c(bad, i18n$t("Temperatures"))
    } else {
      chk(.num_in(input$tmin_c, "T"), T_RANGE[1], T_RANGE[2], .uT(i18n$t("T min (°C)")))
      chk(.num_in(input$tmax_c, "T"), T_RANGE[1], T_RANGE[2], .uT(i18n$t("T max (°C)")))
    }
    if (length(bad) == 0) return(NULL)
    paste(i18n$t("Out of range:"), paste(unique(bad), collapse = ", "))
  }

  # ---- solute selection (checkbox, max 2) + load / remove --------------
  # The registry keys are list positions, which shift when a component is removed or re-analysed (here or in
  # another EOS tool), so the selection is also remembered by identity (name + model) and restored through it.
  sel_track <- list(keys = character(0), ids = character(0))
  solute_id <- function(c) paste(c$name, c$model, sep = "|")
  observeEvent(input$solutes, {
    reg <- solute_registry(); k <- input$solutes %||% character(0); k <- k[k %in% names(reg)]
    sel_track <<- list(keys = k, ids = vapply(reg[k], solute_id, character(1), USE.NAMES = FALSE))
  }, ignoreNULL = FALSE, priority = 10)
  output$components_ui <- renderUI({
    reg <- solute_registry()
    if (length(reg) == 0)
      return(tagList(
        p(style = "margin-bottom: 2px;", i18n_r()$t("No components in the session.")),
        p(style = "font-size: 0.9em; color: #888; margin-top: 0;",
          i18n_r()$t("Load the examples, load from disk, or build one in Components & Parameters."))))
    choices <- stats::setNames(names(reg), vapply(reg, solute_label, character(1)))
    ids <- vapply(reg, solute_id, character(1))
    sel <- unlist(lapply(seq_along(sel_track$keys), function(j) {
      k <- sel_track$keys[j]; id <- sel_track$ids[j]
      if (k %in% names(reg) && identical(ids[[k]], id)) k else names(reg)[match(id, ids)] }))
    sel <- unique(sel[!is.na(sel)])
    del <- actionButton(ns("remove_solutes"), i18n_r()$t("Remove Selected from Session"),
      icon = icon("trash-alt"), class = "btn-xs btn-danger", style = "color:white;")
    save_btn <- actionButton(ns("save_selected_solutes"), i18n_r()$t("Save Selected to Disk"),
      icon = icon("save"), class = "btn-xs btn-primary", style = "color:white;")
    if (length(sel) == 0) { del <- shinyjs::disabled(del); save_btn <- shinyjs::disabled(save_btn) }
    tagList(
      div(style = if (length(reg) > 6) "max-height:200px; overflow-y:auto; margin-bottom:6px;" else "margin-bottom:6px;",
        checkboxGroupInput(ns("solutes"), label = i18n_r()$t("Select 1-2 solutes"), choices = choices, selected = sel)),
      div(style = "margin-top:-4px; display:flex; gap:6px; flex-wrap:wrap;", del, save_btn)
    )
  })
  outputOptions(output, "components_ui", suspendWhenHidden = FALSE)

  # keep the Remove button enabled state in sync with the live checkbox selection
  # (components_ui only re-renders when the registry changes, not on each tick).
  observeEvent(input$solutes, {
    shinyjs::toggleState("remove_solutes", condition = length(input$solutes) > 0)
    shinyjs::toggleState("save_selected_solutes", condition = length(input$solutes) > 0)
  }, ignoreNULL = FALSE)

  # cap selection at two AND disable the rest once two are chosen
  observeEvent(input$solutes, {
    n <- length(input$solutes)
    if (n > 2) { updateCheckboxGroupInput(session, "solutes", selected = input$solutes[1:2])
      showNotification(i18n$t("At most two solutes can be selected."), type = "warning", duration = 2); return() }
    shinyjs::runjs(sprintf(
      "var g=$('#%s'); if(%d>=2){g.find('input:checkbox:not(:checked)').prop('disabled',true);} else {g.find('input:checkbox').prop('disabled',false);}",
      ns("solutes"), n))
  }, ignoreNULL = FALSE)

  observeEvent(input$load_examples, {
    seeds <- eos_rv$seed_components
    if (length(seeds) == 0) { showNotification(i18n$t("No example components available."), type = "warning"); return() }
    existing <- vapply(eos_rv$saved_components, function(x) x$display_name %||% "", character(1))
    added <- 0
    for (s in seeds) if (!(s$display_name %in% existing)) {
      eos_rv$saved_components[[length(eos_rv$saved_components) + 1]] <- s; added <- added + 1 }
    showNotification(if (added == 0) i18n$t("Example components already loaded.")
                     else sprintf(i18n$t("Loaded %d example component(s)."), added), type = "message")
  })

  # Load from Disk: read component JSON(s) saved by Components & Parameters
  observeEvent(input$load_from_disk, {
    showModal(modalDialog(title = i18n$t("Load Components from Disk"), size = "m",
      fileInput(ns("load_file_input"), i18n$t("Select JSON file(s)"), multiple = TRUE,
        accept = c(".json", "application/json"), buttonLabel = i18n$t("Browse..."), placeholder = i18n$t("No file selected")),
      tags$small(class = "text-muted", i18n$t("Select one or more .json files exported from Components & Parameters.")),
      footer = tagList(modalButton(i18n$t("Cancel")),
        actionButton(ns("confirm_load_disk"), i18n$t("Load"), class = "btn btn-primary", style = "color:white;"))))
  })
  observeEvent(input$confirm_load_disk, {
    req(input$load_file_input); removeModal()
    files <- input$load_file_input; loaded <- 0
    existing <- vapply(eos_rv$saved_components, function(x) x$component$name %||% "", character(1))
    for (i in seq_len(nrow(files))) {
      d <- tryCatch(jsonlite::fromJSON(files$datapath[i], simplifyVector = TRUE), error = function(e) NULL)
      if (is.null(d) || is.null(d$groups) || is.null(d$dc) || is.null(d$Tc)) {
        showNotification(sprintf(i18n$t("Invalid component file: %s"), files$name[i]), type = "warning"); next }
      nm <- d$name %||% tools::file_path_sans_ext(files$name[i])
      if (nm %in% existing) { showNotification(sprintf(i18n$t("Component '%s' already loaded."), nm), type = "warning"); next }
      comp <- list(name = nm, model = d$model %||% "gceos", smiles = d$smiles %||% "", cas = d$cas %||% "",
        groups = as.list(d$groups), Tc = d$Tc, Tb = d$Tb %||% NA, dc = d$dc)
      eos_rv$saved_components[[length(eos_rv$saved_components) + 1]] <- list(
        display_name = sprintf("%s | %s | dc=%s", nm, model_pretty(comp$model), fmt_num(d$dc, 3)),
        timestamp = d$timestamp %||% format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        source_module = "Loaded from Disk", component = comp)
      loaded <- loaded + 1
    }
    if (loaded > 0) showNotification(sprintf(i18n$t("Loaded %d component(s) from disk."), loaded), type = "message")
  })

  observeEvent(input$remove_solutes, {
    req(length(input$solutes) > 0)
    reg <- solute_registry(); names_sel <- vapply(input$solutes, function(k) reg[[k]]$name, character(1))
    showModal(modalDialog(title = i18n$t("Confirm Removal"),
      p(i18n$t("Remove the selected component(s) from the session?")),
      tags$ul(lapply(names_sel, function(n) tags$li(tags$strong(n)))),
      footer = tagList(modalButton(i18n$t("Cancel")),
        actionButton(ns("confirm_remove"), i18n$t("Remove"), class = "btn-danger", style = "color:white;"))))
  })
  observeEvent(input$confirm_remove, {
    removeModal(); req(length(input$solutes) > 0)
    idx <- sort(as.integer(input$solutes), decreasing = TRUE)
    for (i in idx) if (i <= length(eos_rv$saved_components)) eos_rv$saved_components[[i]] <- NULL
    eos_rv$saved_components <- Filter(Negate(is.null), eos_rv$saved_components)
    showNotification(i18n$t("Removed selected component(s)."), type = "warning", duration = 3)
  })

  # Save the selected components to disk (one JSON each; round-trips via "Load from Disk").
  setup_save_selected_to_disk(input, session, i18n_r, list(
    trigger = "save_selected_solutes", confirm = "save_sel_confirm", dir_input = "save_sel_dir", browse = "save_sel_browse",
    default_dir = function() supercrit_user_dir(file.path("user-settings", "eos_components")),
    collect = function() {
      reg <- solute_registry(); sel <- input$solutes %||% character(0); sel <- sel[sel %in% names(reg)]
      if (!length(sel)) return(NULL)
      lapply(sel, function(k) {
        cc <- eos_rv$saved_components[[reg[[k]]$idx]]$component
        list(name = cc$name %||% "component",
             data = list(name = cc$name, model = cc$model %||% "gceos", smiles = cc$smiles %||% "",
                         cas = cc$cas %||% "", groups = as.list(cc$groups), Tc = cc$Tc, Tb = cc$Tb %||% NA, dc = cc$dc,
                         metadata = list(created_date = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), app_version = as.character(utils::packageVersion("supeRcrit")))))
      })
    }))

  resolve_model <- reactive({
    reg <- solute_registry(); sel <- input$solutes %||% character(0); sel <- sel[sel %in% names(reg)]
    if (length(sel) == 0) return(list(model = NA, conflict = FALSE, n = 0))
    models <- unique(vapply(reg[sel], function(c) c$model, character(1)))
    list(model = if (length(models)) models[1] else "gceos", conflict = length(models) > 1, n = length(sel))
  })
  output$model_note_ui <- renderUI({
    rm <- resolve_model()
    if (rm$n > 1 && rm$conflict)
      div(class = "alert alert-danger", style = "padding:6px 10px; margin:6px 0; font-size:12px;",
        i18n_r()$t("The selected components were built with different EOS models. Pick components of the same model."))
    else NULL
  })
  outputOptions(output, "model_note_ui", suspendWhenHidden = FALSE)

  # ---- conditions / composition / locus range --------------------------
  output$conditions_ui <- renderUI({
    units_pref()                                             # re-render (converted values + unit labels) on a unit change
    fluidRow(
      column(6, badge_num("temp_c", "temp_badge", .uT(i18n_r()$t("Temperature (°C)")), "Temperature for the flash and the P-x,y diagram.",
        .u_val("temp_c", "T", defaults$temp_c %||% 50), T_RANGE[1], T_RANGE[2], 1, q = "T")),
      column(6, badge_num("pres_bar", "pres_badge", .uP(i18n_r()$t("Pressure (bar)")), "Pressure for the flash.",
        .u_val("pres_bar", "P", defaults$pres_bar %||% 100), P_RANGE[1], P_RANGE[2], 1, q = "P"))
    )
  })
  outputOptions(output, "conditions_ui", suspendWhenHidden = FALSE)

  output$composition_ui <- renderUI({
    reg <- solute_registry(); sel <- (input$solutes %||% character(0)); sel <- sel[sel %in% names(reg)]
    sol_nm <- vapply(reg[sel], function(c) c$name, character(1))
    n <- length(sel)
    # Unit suffix on each composition label, switching with the Mass fractions checkbox (reactive read, so a
    # toggle re-renders these labels; the z-values + checkbox state are preserved via isolate() below).
    unit <- if (isTRUE(input$mass_basis)) i18n_r()$t("g·g⁻¹") else i18n_r()$t("mol·mol⁻¹")
    with_unit <- function(base) tagList(base, tags$span(style = "color:#888; font-weight:normal;", sprintf(" (%s)", unit)))
    labs <- list(with_unit(HTML(co2_html)),
      with_unit(if (n >= 1) sol_nm[1] else i18n_r()$t("Component 2")),
      with_unit(if (n >= 2) sol_nm[2] else i18n_r()$t("Component 3")))
    zdef <- if (n >= 2) c(0.85, 0.1, 0.05) else c(0.9, 0.1, 0)
    enabled <- c(TRUE, n >= 1, n >= 2)
    fld <- function(i) {
      ni <- numericInput(ns(paste0("z", i)), labs[[i]], value = isolate(input[[paste0("z", i)]]) %||% zdef[i], min = 0, max = 1, step = 0.01)
      if (!enabled[i]) shinyjs::disabled(ni) else ni
    }
    tagList(
      tags$label(class = "control-label", style = "margin-top:6px;", i18n_r()$t("Feed composition (Flash)")),
      fluidRow(column(4, fld(1)), column(4, fld(2)), column(4, fld(3))),
      # badge (reactive to the fraction inputs) + mass toggle (stable per selection)
      div(style = "display:flex; align-items:center; gap:16px; margin-top:4px;",
        uiOutput(ns("total_badge"), inline = TRUE),
        div(class = "eos-mass-toggle",
          checkboxInput(ns("mass_basis"), i18n_r()$t("Mass fractions"), value = isolate(input$mass_basis) %||% FALSE)))
    )
  })
  outputOptions(output, "composition_ui", suspendWhenHidden = FALSE)

  comp_total <- reactive({
    reg <- solute_registry(); sel <- (input$solutes %||% character(0)); sel <- sel[sel %in% names(reg)]
    n <- length(sel); ncomp <- 1 + n
    sum(vapply(seq_len(ncomp), function(i) { v <- input[[paste0("z", i)]]; if (is.null(v) || is.na(v)) 0 else as.numeric(v) }, numeric(1)))
  })
  output$total_badge <- renderUI({
    tot <- comp_total(); ok <- abs(tot - 1) < 1e-6
    tags$span(strong(i18n_r()$t("Total fraction:")), " ",
      span(fmt_num(tot, 4), style = sprintf("background-color:%s; color:white; font-weight:bold; padding:2px 8px; border-radius:4px;",
        if (ok) "#28a745" else "#dc3545")))
  })

  output$locus_mode_ui <- renderUI({
    radioButtons(ns("locus_mode"), label = NULL, inline = TRUE,
      choices = stats::setNames(c("range", "tags"), c(i18n_r()$t("Temperature range"), i18n_r()$t("Specific values"))),
      selected = isolate(input$locus_mode) %||% "range")
  })
  outputOptions(output, "locus_mode_ui", suspendWhenHidden = FALSE)

  output$locus_range_ui <- renderUI({
    units_pref()                                             # re-render (converted values + unit labels) on a unit change
    if ((input$locus_mode %||% "range") == "tags") {
      cur <- .u_val("locus_tvals", "T", c("30", "50", "70"), digits = 2)
      cur <- if (is.numeric(cur)) as.character(cur) else cur
      trd <- .u_rng(T_RANGE, "T")                            # chip-colouring bounds in the display unit
      chip_render <- I(sprintf("{ item: function(item, escape) {
          var v = parseFloat(item.value); var oor = isNaN(v) || v < %s || v > %s;
          var s = oor ? 'background-color:#dc3545; border-color:#dc3545; color:white;' : '';
          return '<div class=\"item\" style=\"' + s + '\">' + escape(item.value) + '</div>'; } }",
          if (t_def()) sprintf("%d", T_RANGE[1]) else sprintf("%.2f", trd[1]), if (t_def()) sprintf("%d", T_RANGE[2]) else sprintf("%.2f", trd[2])))
      bad0 <- { v <- .num_in(cur, "T"); length(v) == 0 || any(is.na(v)) || any(v < T_RANGE[1]) || any(v > T_RANGE[2]) }
      tags$div(
        tags$label(class = "control-label", style = "display:flex; align-items:center; justify-content:space-between; width:100%;",
          tags$span(HTML(paste0(i18n_r()$t("Temperatures"), " (", u_lab("T"), ")"))),
          tags$span(paste0(round(trd[1]), "–", round(trd[2])), id = ns("ltv_badge"),
            style = sprintf("font-size:10px; padding:1px 5px; border-radius:3px; background-color:%s; color:white; font-weight:normal;",
                            if (bad0) "#dc3545" else "#6c757d"))),
        selectizeInput(ns("locus_tvals"), label = NULL, choices = as.character(cur), selected = as.character(cur),
          multiple = TRUE, width = "100%",
          options = list(create = TRUE, persist = FALSE, maxItems = 12, render = chip_render,
            placeholder = i18n_r()$t("Type a temperature and press Enter"))))
    } else {
      fluidRow(
        column(4, badge_num("tmin_c", "tmin_badge", HTML(paste0("<i>T</i><sub>min</sub> (", u_lab("T"), ")")), "Lowest temperature of the sweep.",
          .u_val("tmin_c", "T", defaults$tmin_c %||% 20), T_RANGE[1], T_RANGE[2], 1, q = "T")),
        column(4, badge_num("tmax_c", "tmax_badge", HTML(paste0("<i>T</i><sub>max</sub> (", u_lab("T"), ")")), "Highest temperature of the sweep.",
          .u_val("tmax_c", "T", defaults$tmax_c %||% 90), T_RANGE[1], T_RANGE[2], 1, q = "T")),
        column(4, numericInput(ns("npts"), i18n_r()$t("Points"), value = isolate(input$npts) %||% (defaults$npts %||% 6), min = 3, max = 16, step = 1))
      )
    }
  })
  outputOptions(output, "locus_range_ui", suspendWhenHidden = FALSE)

  # ---- run --------------------------------------------------------------
  observeEvent(input$run, {
    reg <- solute_registry(); sel <- (input$solutes %||% character(0)); sel <- sel[sel %in% names(reg)]
    if (length(sel) < 1) { showNotification(i18n$t("Select at least one solute."), type = "error"); return() }
    rng_err <- validate_ranges(); if (!is.null(rng_err)) { showNotification(rng_err, type = "error"); return() }
    if (abs(comp_total() - 1) >= 1e-6) { showNotification(i18n$t("Feed fractions must sum to exactly 1."), type = "error"); return() }
    rm <- resolve_model(); if (rm$conflict) {
      showNotification(i18n$t("The selected components were built with different EOS models. Pick components of the same model."), type = "error"); return() }
    model <- rm$model; selc <- reg[sel]
    nms <- make.unique(c("CO2", vapply(selc, function(c) c$name, character(1))))
    comps <- stats::setNames(c(list(list(groups = c(CO2 = 1), dc = CO2_DC, Tc = CO2_TC, n = 1)),
      lapply(selc, function(c) list(groups = c$groups, dc = c$dc, Tc = c$Tc, n = 1))), nms)
    ncomp <- length(nms)
    zin <- vapply(seq_len(ncomp), function(i) as.numeric(input[[paste0("z", i)]] %||% 0), numeric(1))
    if (isTRUE(input$mass_basis)) {
      mws <- c(CO2_MW, vapply(selc, function(c) c$mw, numeric(1)))
      if (!any(is.na(mws)) && all(mws > 0)) zin <- zin / mws
      else showNotification(i18n$t("Molecular weight unavailable; using the values as mole fractions."), type = "warning", duration = 4)
    }
    z <- zin / sum(zin)

    # A cleared Points field is NA (not NULL), which seq() rejects.
    npts <- suppressWarnings(as.numeric(input$npts)); if (length(npts) != 1 || !is.finite(npts)) npts <- 6
    # inputs are in the display units -> internal degC / bar (identity in the default units)
    temp_c <- .num_in(input$temp_c, "T"); pres_bar <- .num_in(input$pres_bar, "P")
    Tvec <- if ((input$locus_mode %||% "range") == "tags") {
      tv <- sort(unique(.num_in(input$locus_tvals, "T"))); tv[is.finite(tv)] + 273.15
    } else seq((.num_in(input$tmin_c, "T") %||% 20) + 273.15, (.num_in(input$tmax_c, "T") %||% 90) + 273.15, length.out = max(3, min(16, round(npts))))

    eos_state$ctx <- list(comps = comps, model = model, nms = nms,
      T_K = (temp_c %||% 50) + 273.15, P_atm = bar2atm(pres_bar %||% 100), z = z,
      Tvec = Tvec, is_binary = (length(sel) == 1), temp_c = temp_c, pres_bar = pres_bar, mass = isTRUE(input$mass_basis))
    eos_state$flash <- NULL; eos_state$pxy <- NULL; eos_state$locus <- NULL
    updateTabsetPanel(session, "result_tabs", selected = "flash")
    compute_flash()
    # Generate the P-x,y envelope RIGHT AWAY (binary only) so it is ready to view and always exported — not
    # deferred to the first tab click. (The slower critical locus stays lazy for display, but is force-computed
    # at export time so it is never silently missing from the report.)
    compute_pxy()
  })

  compute_flash <- function() {
    ctx <- eos_state$ctx; if (is.null(ctx)) return()
    withProgress(message = i18n$t("Computing flash..."), {
      eos_state$flash <- list(fl = tryCatch(gceos_flash3_solve(ctx$T_K, ctx$P_atm, ctx$z, ctx$comps, ctx$model), error = function(e) NULL))
    })
  }
  compute_pxy <- function() {
    ctx <- eos_state$ctx; if (is.null(ctx) || !ctx$is_binary) return()
    withProgress(message = i18n$t("Computing P-x,y envelope..."), {
      px <- tryCatch(gceos_pxy(ctx$T_K, ctx$comps, ctx$model, x1 = seq(0.02, 0.98, by = 0.03), Prange = PR_ATM), error = function(e) NULL)
      crit <- NULL
      if (!is.null(px)) { d <- px[is.finite(px$P), , drop = FALSE]
        if (nrow(d) > 0) { i <- which.max(d$P); crit <- list(x_c = d$x1[i], P_c = d$P[i]) } }   # apex of the envelope
      eos_state$pxy <- list(px = px, crit = crit)
    })
  }
  compute_locus <- function() {
    ctx <- eos_state$ctx; if (is.null(ctx) || !ctx$is_binary) return()
    if (length(ctx$Tvec) < 1) { eos_state$locus <- list(loc = NULL); return() }
    withProgress(message = i18n$t("Computing critical locus..."), {
      eos_state$locus <- list(loc = tryCatch(gceos_critical_locus(ctx$comps, ctx$model, Tvec = ctx$Tvec, Prange = PR_ATM), error = function(e) NULL))
    })
  }
  observeEvent(input$result_tabs, {
    if (is.null(eos_state$ctx)) return()
    if (input$result_tabs == "pxy" && eos_state$ctx$is_binary && is.null(eos_state$pxy)) compute_pxy()
    if (input$result_tabs == "locus" && eos_state$ctx$is_binary && is.null(eos_state$locus)) compute_locus()
  }, ignoreInit = TRUE)

  # ---- result renderers -------------------------------------------------
  placeholder <- function(icn, msg) div(style = "text-align:center; padding:45px; color:#888;",
    icon(icn, style = "font-size:42px; margin-bottom:12px;"), h4(msg))
  binary_note <- function() div(class = "alert alert-info", style = "margin-top:10px;",
    icon("info-circle"), " ", i18n_r()$t("Select a single solute (binary CO2 + solute) for this diagram."))
  result_title <- function(ctx) h5(style = "margin:0;",
    tags$strong(HTML(paste(disp_name(ctx$nms), collapse = " + "))),
    tags$small(style = "color:#6c757d;", paste0("  (", model_pretty(ctx$model), ")")))
  result_header <- function(ctx) tagList(result_title(ctx), tags$hr())
  plot_toolbar <- function(plot_id, data_id) div(style = "display:flex; gap:8px; flex-wrap:wrap;",
    actionButton(ns(paste0(plot_id, "_img")), i18n_r()$t("Export Plot"), icon = icon("image"),
      class = "btn btn-success btn-sm", style = "color:white;"),
    downloadButton(ns(data_id), i18n_r()$t("Export Data"), class = "btn btn-success btn-sm", style = "color:white;"))
  # Plot title on the LEFT with the Export Plot / Export Data buttons inline on the RIGHT, then a rule — instead
  # of a separate button strip below the title (which wasted vertical space).
  plot_header_row <- function(title_tag, plot_id, data_id) tagList(
    div(style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:10px;",
      div(style = "flex:1 1 auto; min-width:0;", title_tag),
      div(style = "flex:0 0 auto;", plot_toolbar(plot_id, data_id))),
    tags$hr())

  output$flash_result <- renderUI({
    ctx <- eos_state$ctx
    if (is.null(ctx)) return(placeholder("chart-area", i18n_r()$t("Pick solutes and conditions, then Calculate.")))
    fr <- eos_state$flash; if (is.null(fr)) return(placeholder("spinner", i18n_r()$t("Computing...")))
    fl <- fr$fl
    cond <- tags$p(style = "font-size:14px; color:#555;",
      HTML(sprintf("<i>T</i> = %s %s &nbsp;·&nbsp; <i>P</i> = %s %s%s", fmt_num(u_out(ctx$temp_c, "T"), 2), u_lab("T"),
        fmt_num(u_out(ctx$pres_bar, "P"), p_dig()), u_lab("P"),
        if (ctx$mass) paste0(" &nbsp;·&nbsp; ", i18n_r()$t("mass basis")) else "")))
    body <- if (is.null(fl) || is.na(fl$nphase) || fl$status < 1)
      div(class = "alert alert-warning", i18n_r()$t("The flash did not converge for these conditions."))
    else if (fl$nphase == 1)
      div(class = "alert alert-info", icon("info-circle"), " ", i18n_r()$t("Single homogeneous phase at these conditions (no split)."))
    else if (fl$nphase == 2) {
      av <- if (length(ctx$nms) >= 3) { K <- fl$y / fl$x; tags$p(HTML(sprintf("%s (%s / %s) = <strong>%s</strong>",
        i18n_r()$t("Relative volatility"), ctx$nms[2], ctx$nms[3], fmt_num(K[2] / K[3], 3)))) } else NULL
      tagList(tags$p(HTML(sprintf("<strong>%s</strong> &nbsp; (β<sub>V</sub> = %s)",
        i18n_r()$t("Two phases (vapour-liquid)"), fmt_num(fl$beta, 3)))),
        DT::dataTableOutput(ns("flash_table")), av)
    } else
      tagList(tags$p(HTML(sprintf("<strong>%s</strong> &nbsp; (β<sub>V</sub>=%s, β<sub>L1</sub>=%s, β<sub>L2</sub>=%s)",
        i18n_r()$t("Three phases (vapour-liquid-liquid)"), fmt_num(fl$beta_V, 3), fmt_num(fl$beta_L1, 3), fmt_num(fl$beta_L2, 3)))),
        DT::dataTableOutput(ns("flash_table")))
    tagList(result_header(ctx), cond, body)
  })

  output$flash_table <- DT::renderDataTable({
    ctx <- eos_state$ctx; fr <- eos_state$flash; req(ctx, fr, fr$fl, fr$fl$nphase %in% c(2, 3))
    fl <- fr$fl
    if (fl$nphase == 2) {
      K <- fl$y / fl$x
      df <- data.frame(Component = disp_name(ctx$nms), x = vapply(fl$x, fmt_num, character(1)),
        y = vapply(fl$y, fmt_num, character(1)), K = vapply(K, fmt_num, character(1)), check.names = FALSE)
      hdr <- list(c(i18n_r()$t("Component"), i18n_r()$t("Component")),
        c("<i>x</i>", i18n_r()$t("Liquid-phase mole fraction")),
        c("<i>y</i>", i18n_r()$t("Vapour-phase mole fraction")),
        c("<i>K</i> = <i>y</i>/<i>x</i>", i18n_r()$t("Distribution coefficient K = y/x")))
    } else {
      df <- data.frame(Component = disp_name(ctx$nms), y = vapply(fl$y, fmt_num, character(1)),
        x1 = vapply(fl$x1, fmt_num, character(1)), x2 = vapply(fl$x2, fmt_num, character(1)), check.names = FALSE)
      hdr <- list(c(i18n_r()$t("Component"), i18n_r()$t("Component")),
        c("<i>y</i>", i18n_r()$t("Vapour-phase mole fraction")),
        c("<i>x</i><sub>1</sub>", i18n_r()$t("Liquid-1 mole fraction")),
        c("<i>x</i><sub>2</sub>", i18n_r()$t("Liquid-2 mole fraction")))
    }
    sketch <- htmltools::withTags(table(class = "display",
      thead(tags$tr(lapply(hdr, function(h) tags$th(HTML(h[1]), title = h[2], style = "cursor:help;"))))))
    DT::datatable(df, container = sketch, rownames = FALSE, escape = FALSE, extensions = "Buttons",
      options = list(dom = "Bt", paging = FALSE, ordering = FALSE, language = tablang(),
        columnDefs = list(list(className = "dt-center", targets = "_all")),
        buttons = create_dt_export_buttons(i18n_r, "supercrit_phase_flash")))
  }, server = FALSE)

  output$pxy_result <- renderUI({
    ctx <- eos_state$ctx
    if (is.null(ctx)) return(placeholder("chart-area", i18n_r()$t("Pick solutes and conditions, then Calculate.")))
    if (!ctx$is_binary) return(tagList(result_header(ctx), binary_note()))
    pr <- eos_state$pxy; if (is.null(pr)) return(placeholder("spinner", i18n_r()$t("Computing...")))
    if (is.null(pr$px) || all(!is.finite(pr$px$P)))
      return(tagList(result_header(ctx), div(class = "alert alert-warning", i18n_r()$t("No two-phase envelope found in the pressure range."))))
    pxy_title <- h5(style = "margin:0;",
      tags$strong(HTML(paste(disp_name(ctx$nms), collapse = " + "))),
      HTML(sprintf(" %s %s %s", i18n_r()$t("at"), fmt_num(u_out(ctx$temp_c, "T"), 2), u_lab("T"))),
      tags$small(style = "color:#6c757d;", paste0("  (", model_pretty(ctx$model), ")")))
    tagList(plot_header_row(pxy_title, "pxy_plot", "pxy_data"),
      plotly::plotlyOutput(ns("pxy_plot"), height = "430px"),
      div(class = "alert alert-info", style = "margin-top:10px;", icon("info-circle"), " ",
        i18n_r()$t("Bubble curve: liquid x of CO2. Dew curve: vapour y of CO2.")))
  })

  output$locus_result <- renderUI({
    ctx <- eos_state$ctx
    if (is.null(ctx)) return(placeholder("chart-area", i18n_r()$t("Pick solutes and conditions, then Calculate.")))
    if (!ctx$is_binary) return(tagList(result_header(ctx), binary_note()))
    lr <- eos_state$locus; if (is.null(lr)) return(placeholder("spinner", i18n_r()$t("Computing...")))
    if (is.null(lr$loc) || all(!is.finite(lr$loc$P_atm)))
      return(tagList(result_header(ctx), div(class = "alert alert-warning", i18n_r()$t("No critical locus found in this temperature range."))))
    tagList(plot_header_row(result_title(ctx), "locus_plot", "locus_data"),
      plotly::plotlyOutput(ns("locus_plot"), height = "430px"),
      div(class = "alert alert-info", style = "margin-top:10px;", icon("info-circle"), " ",
        i18n_r()$t("Above the critical locus the mixture is a single supercritical fluid; below it a two-phase split (and separation) is possible.")))
  })

  output$pxy_plot <- plotly::renderPlotly({
    pr <- eos_state$pxy; req(pr, pr$px); d <- pr$px[is.finite(pr$px$P), , drop = FALSE]
    cx <- if (!is.null(pr$crit) && is.finite(pr$crit$x_c)) pr$crit$x_c else NA_real_
    cP <- if (!is.null(pr$crit) && is.finite(pr$crit$P_c)) u_out(atm2bar(pr$crit$P_c), "P") else NA_real_   # display unit
    # Keep only the SUB-critical branch (liquid x up to the critical composition) and draw in x-order.
    # Grid points past the apex (x1 > x_c) are beyond the critical point and do NOT lie on the two-phase
    # envelope; including them — especially after sorting by pressure — produced a fold/horizontal spur
    # near the top of the diagram. P is monotonic over the kept range, so x-order is the natural curve order.
    if (is.finite(cx)) d <- d[d$x1 <= cx + 1e-6, , drop = FALSE]
    d <- d[order(d$x1), , drop = FALSE]
    bx <- d$x1; dx <- d$y1; py <- u_out(atm2bar(d$P), "P")
    # Close the envelope at the mixture critical point: bubble (liquid x) and dew (vapour y) meet at x = y = x_c.
    if (is.finite(cx) && is.finite(cP)) { bx <- c(bx, cx); dx <- c(dx, cx); py <- c(py, cP) }
    p <- plotly::plot_ly()
    p <- plotly::add_trace(p, x = bx, y = py, type = "scatter", mode = "lines+markers",
      name = i18n$t("bubble (liquid)"), line = list(color = "#2980b9"), marker = list(color = "#2980b9", size = 6))
    p <- plotly::add_trace(p, x = dx, y = py, type = "scatter", mode = "lines+markers",
      name = i18n$t("dew (vapour)"), line = list(color = "#e67e22"), marker = list(color = "#e67e22", size = 6))
    if (!is.null(pr$crit))
      p <- plotly::add_trace(p, x = pr$crit$x_c, y = u_out(atm2bar(pr$crit$P_c), "P"), type = "scatter", mode = "markers",
        name = sprintf("%s: %s %s @ x=%s", i18n$t("critical"), fmt_num(u_out(atm2bar(pr$crit$P_c), "P"), p_dig()), u_lab("P"), fmt_num(pr$crit$x_c, 3)),
        marker = list(color = "#c0392b", size = 13, symbol = "x"))
    plotly::layout(p,
      xaxis = list(title = paste0("<i>x</i>, <i>y</i> &nbsp; ", co2_html, " (mol)"), range = c(0, 1), showline = TRUE, linecolor = "#bbb"),
      yaxis = list(title = paste0("<i>P</i> (", u_lab("P"), ")"), rangemode = "tozero", showline = TRUE, linecolor = "#bbb"),
      legend = list(x = 0.02, y = 0.98, xanchor = "left", yanchor = "top", bgcolor = "rgba(255,255,255,0.6)"),
      margin = list(l = 55, r = 10, t = 10, b = 45))
  })
  output$locus_plot <- plotly::renderPlotly({
    lr <- eos_state$locus; req(lr, lr$loc); d <- lr$loc[is.finite(lr$loc$P_atm), , drop = FALSE]
    p <- plotly::plot_ly(x = u_out(d$T - 273.15, "T"), y = u_out(atm2bar(d$P_atm), "P"), type = "scatter", mode = "lines+markers",
      line = list(color = "#c0392b", width = 2), marker = list(color = "#c0392b", size = 7),
      hovertemplate = paste0("T = %{x:.1f} ", u_lab("T"), "<br>Pc = %{y:.", p_dig(), "f} ", u_lab("P"), "<extra></extra>"))
    plotly::layout(p, xaxis = list(title = paste0("<i>T</i> (", u_lab("T"), ")"), showline = TRUE, linecolor = "#bbb"),
      yaxis = list(title = paste0(i18n$t("critical"), " <i>P</i> (", u_lab("P"), ")"), rangemode = "tozero", showline = TRUE, linecolor = "#bbb"),
      margin = list(l = 55, r = 10, t = 10, b = 45))
  })

  # plot image export (client-side Plotly.downloadImage) + data CSV
  observeEvent(input$pxy_plot_img, shinyjs::runjs(sprintf(
    "var g=document.getElementById('%s'); var d=g&&(g.querySelector('.js-plotly-plot')||g); if(d&&window.Plotly)Plotly.downloadImage(d,{format:'png',filename:'supercrit_pxy',width:1000,height:700});", ns("pxy_plot"))))
  observeEvent(input$locus_plot_img, shinyjs::runjs(sprintf(
    "var g=document.getElementById('%s'); var d=g&&(g.querySelector('.js-plotly-plot')||g); if(d&&window.Plotly)Plotly.downloadImage(d,{format:'png',filename:'supercrit_critical_locus',width:1000,height:700});", ns("locus_plot"))))
  output$pxy_data <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_pxy"), ".csv"),
    content = function(file) { req(eos_state$pxy, eos_state$pxy$px); utils::write.csv(.pxy_csv_df(), file, row.names = FALSE) })
  output$locus_data <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_critical_locus"), ".csv"),
    content = function(file) { req(eos_state$locus, eos_state$locus$loc); utils::write.csv(.locus_csv_df(), file, row.names = FALSE) })
  # P-x,y / critical-locus data in the display units; columns x1, y1, P_<unit> and T_<unit>, x_c, Pc_<unit>
  # (P_bar / T_C / Pc_bar in the default units, as before)
  .pxy_csv_df <- function() {
    pr <- eos_state$pxy; if (is.null(pr) || is.null(pr$px)) return(NULL)
    d <- pr$px; d$P_bar <- u_out(atm2bar(d$P), "P"); d <- d[, c("x1", "y1", "P_bar")]
    names(d)[3] <- paste0("P_", units_pref()$P); d
  }
  .locus_csv_df <- function() {
    lr <- eos_state$locus; if (is.null(lr) || is.null(lr$loc)) return(NULL)
    d <- lr$loc; d$T_C <- u_out(d$T - 273.15, "T"); d$Pc_bar <- u_out(atm2bar(d$P_atm), "P"); d <- d[, c("T_C", "x_c", "Pc_bar")]
    names(d)[c(1, 3)] <- c(paste0("T_", units_pref()$T), paste0("Pc_", units_pref()$P)); d
  }

  # ---- Separator train (cascade depressurisation) ------------------------
  # The CO2-rich extract (CO2 + the selected solute(s)) is flashed through 1-4 separators in series with
  # gceos_separator_train(); gceos_separator_scan() sweeps the first separator's pressure. Both are reached
  # via ::: so the app also works before the NAMESPACE is regenerated (@export-tagged in R/gceos_separators.R).
  SEP_MODELS <- c("gceos", "gcaeos", "gceos-hmw", "gceos-fae", "diaz2005", "ganan2011")
  SEP_DEF <- data.frame(P = c(80, 50, 40, 30), T = c(45, 30, 25, 20))
  SEP_P_RANGE <- c(1, 400)
  sep_state <- reactiveValues(res = NULL, scan = NULL, ctx = NULL)

  sep_selected <- reactive({
    reg <- solute_registry(); sel <- input$solutes %||% character(0); sel <- sel[sel %in% names(reg)]
    reg[sel]
  })
  output$sep_inputs_ui <- renderUI({
    selc <- sep_selected(); n <- length(selc)
    if (n == 0) return(placeholder("filter", i18n_r()$t("Select 1-2 solutes on the left to simulate the separator train.")))
    nms <- vapply(selc, function(c) c$name, character(1))
    unit <- if (isTRUE(input$sep_mass)) i18n_r()$t("g·g⁻¹") else i18n_r()$t("mol·mol⁻¹")
    zdef <- if (n >= 2) c(0.975, 0.02, 0.005) else c(0.975, 0.025)
    zlab <- c(co2_html, nms)
    zfld <- lapply(seq_len(n + 1), function(i) column(4, numericInput(ns(paste0("sep_z", i)),
      HTML(sprintf("%s <span style='color:#888; font-weight:normal;'>(%s)</span>", zlab[i], unit)),
      value = isolate(input[[paste0("sep_z", i)]]) %||% zdef[i], min = 0, max = 1, step = 0.005)))
    mwfld <- lapply(seq_len(n), function(i) column(4, numericInput(ns(paste0("sep_mw", i + 1)),
      HTML(sprintf("<i>M</i><sub>W</sub> %s (g/mol)", nms[i])),
      value = isolate(input[[paste0("sep_mw", i + 1)]]) %||% (if (is.finite(selc[[i]]$mw %||% NA)) round(selc[[i]]$mw, 2) else NA),
      min = 1, step = 0.01)))
    mdl <- resolve_model()$model; if (is.na(mdl)) mdl <- "gceos"
    tagList(
      tags$p(style = "font-size:13px; color:#555; margin-bottom:6px;",
        i18n_r()$t("The extract stream (CO2 + solutes) is let down through the separators in series; each separator collects the liquid phase(s) and passes the vapour on. The vapour leaving the last separator is the CO2 recycle.")),
      tags$label(class = "control-label", i18n_r()$t("Stream composition")),
      fluidRow(zfld),
      div(style = "display:flex; align-items:center; gap:16px; margin:-6px 0 8px 0;",
        uiOutput(ns("sep_total_badge"), inline = TRUE),
        div(class = "eos-mass-toggle",
          checkboxInput(ns("sep_mass"), i18n_r()$t("Mass fractions"), value = isolate(input$sep_mass) %||% FALSE))),
      fluidRow(
        mwfld,
        column(4, selectInput(ns("sep_model"), i18n_r()$t("EOS Model"),
          choices = stats::setNames(SEP_MODELS, vapply(SEP_MODELS, model_pretty, character(1))),
          selected = { cur <- isolate(input$sep_model); if (!is.null(cur) && cur %in% SEP_MODELS) cur else mdl }))),
      fluidRow(column(4, numericInput(ns("sep_flow"), i18n_r()$t("Feed flow (mol/h)"),
        value = isolate(input$sep_flow) %||% 100, min = 0.001, step = 10))))
  })
  outputOptions(output, "sep_inputs_ui", suspendWhenHidden = FALSE)
  # keep the model picker on the components' model when the selection changes
  observeEvent(resolve_model(), {
    mdl <- resolve_model()$model; if (!is.na(mdl) && mdl %in% SEP_MODELS) updateSelectInput(session, "sep_model", selected = mdl)
  }, ignoreInit = TRUE)

  sep_total <- reactive({
    n <- length(sep_selected())
    sum(vapply(seq_len(n + 1), function(i) { v <- input[[paste0("sep_z", i)]]; if (is.null(v) || is.na(v)) 0 else as.numeric(v) }, numeric(1)))
  })
  output$sep_total_badge <- renderUI({
    tot <- sep_total(); ok <- abs(tot - 1) < 1e-6
    tags$span(strong(i18n_r()$t("Total fraction:")), " ",
      span(fmt_num(tot, 4), style = sprintf("background-color:%s; color:white; font-weight:bold; padding:2px 8px; border-radius:4px;",
        if (ok) "#28a745" else "#dc3545")))
  })

  output$sep_stages_ui <- renderUI({
    if (!length(sep_selected())) return(NULL)
    units_pref()                                             # re-render (converted values + unit labels) on a unit change
    ns_n <- suppressWarnings(as.integer(input$sep_n %||% 2)); if (!is.finite(ns_n)) ns_n <- 2L
    prd <- .u_rng(SEP_P_RANGE, "P"); trd <- .u_rng(T_RANGE, "T")
    rows <- lapply(seq_len(ns_n), function(i) fluidRow(
      column(2, tags$div(style = "margin-top:30px; font-weight:bold;", paste0("S", i))),
      column(5, numericInput(ns(paste0("sep_P", i)), if (i == 1) HTML(paste0("<i>P</i> (", u_lab("P"), ")")) else NULL,
        value = .u_val(paste0("sep_P", i), "P", SEP_DEF$P[i]), min = prd[1], max = prd[2], step = 5)),
      column(5, numericInput(ns(paste0("sep_T", i)), if (i == 1) HTML(paste0("<i>T</i> (", u_lab("T"), ")")) else NULL,
        value = .u_val(paste0("sep_T", i), "T", SEP_DEF$T[i]), min = trd[1], max = trd[2], step = 1))))
    tagList(
      fluidRow(column(4, selectInput(ns("sep_n"), i18n_r()$t("Number of separators"), choices = 1:4, selected = ns_n))),
      tags$div(style = "max-width:520px;", rows))
  })
  outputOptions(output, "sep_stages_ui", suspendWhenHidden = FALSE)

  output$sep_buttons_ui <- renderUI({
    selc <- sep_selected(); if (!length(selc)) return(NULL)
    units_pref()                                             # re-render (converted values + unit labels) on a unit change
    nms <- vapply(selc, function(c) c$name, character(1))
    prd <- .u_rng(c(1, 400), "P")
    tagList(
      div(style = "margin:6px 0 10px 0;",
        actionButton(ns("sep_run"), i18n_r()$t("Run Separator Train"), icon = icon("play"), class = "btn-primary", style = "color:white;")),
      tags$details(style = "margin-bottom:10px;",
        tags$summary(style = "cursor:pointer; font-weight:bold;", i18n_r()$t("Scan the first separator pressure")),
        div(style = "padding:8px 0 0 0;",
          fluidRow(
            column(3, numericInput(ns("sep_scan_from"), HTML(paste0(i18n_r()$t("From"), " (", u_lab("P"), ")")), value = .u_val("sep_scan_from", "P", 55), min = prd[1], max = prd[2], step = 5)),
            column(3, numericInput(ns("sep_scan_to"), HTML(paste0(i18n_r()$t("To"), " (", u_lab("P"), ")")), value = .u_val("sep_scan_to", "P", 95), min = prd[1], max = prd[2], step = 5)),
            column(2, numericInput(ns("sep_scan_n"), i18n_r()$t("Points"), value = isolate(input$sep_scan_n) %||% 6, min = 3, max = 15, step = 1)),
            column(4, selectInput(ns("sep_scan_target"), i18n_r()$t("Target solute"), choices = nms,
              selected = if (!is.null(isolate(input$sep_scan_target)) && isolate(input$sep_scan_target) %in% nms) isolate(input$sep_scan_target) else nms[length(nms)]))),
          actionButton(ns("sep_scan_run"), i18n_r()$t("Run Pressure Scan"), icon = icon("chart-line"), class = "btn-info btn-sm"))),
      tags$hr())
  })
  outputOptions(output, "sep_buttons_ui", suspendWhenHidden = FALSE)

  # Collect + validate the separator inputs -> list(comps, z, stages, model, MW, flow, nms) or a message string
  .sep_ctx <- function() {
    selc <- sep_selected(); n <- length(selc)
    if (n < 1) return(i18n$t("Select at least one solute."))
    mdl <- input$sep_model %||% resolve_model()$model; if (is.null(mdl) || is.na(mdl)) mdl <- "gceos"
    if (resolve_model()$conflict) return(i18n$t("The selected components were built with different EOS models. Pick components of the same model."))
    nms <- make.unique(c("CO2", vapply(selc, function(c) c$name, character(1))))
    comps <- stats::setNames(c(list(list(groups = c(CO2 = 1), dc = CO2_DC, Tc = CO2_TC, n = 1)),
      lapply(selc, function(c) list(groups = c$groups, dc = c$dc, Tc = c$Tc, n = 1))), nms)
    zin <- vapply(seq_len(n + 1), function(i) suppressWarnings(as.numeric(input[[paste0("sep_z", i)]] %||% NA)), numeric(1))
    if (any(!is.finite(zin)) || any(zin < 0) || abs(sum(zin) - 1) >= 1e-6) return(i18n$t("Feed fractions must sum to exactly 1."))
    mw <- c(CO2_MW, vapply(seq_len(n), function(i) suppressWarnings(as.numeric(input[[paste0("sep_mw", i + 1)]] %||% NA)), numeric(1)))
    mw_ok <- all(is.finite(mw) & mw > 0)
    if (isTRUE(input$sep_mass)) {
      if (!mw_ok) return(i18n$t("Enter the molar masses to use mass fractions."))
      zin <- zin / mw
    }
    z <- stats::setNames(zin / sum(zin), nms)
    if (z[["CO2"]] < 0.5) return(i18n$t("The stream must be CO2-rich (at least 50 mol% CO2)."))
    k <- suppressWarnings(as.integer(input$sep_n %||% 2)); if (!is.finite(k)) k <- 2L
    # stage inputs are in the display units -> internal bar / degC (the defaults are internal)
    in_or <- function(id, q, def) { v <- input[[id]]; if (is.null(v)) def else suppressWarnings(as.numeric(.num_in(v, q))) }
    P <- vapply(seq_len(k), function(i) in_or(paste0("sep_P", i), "P", SEP_DEF$P[i]), numeric(1))
    Tc <- vapply(seq_len(k), function(i) in_or(paste0("sep_T", i), "T", SEP_DEF$T[i]), numeric(1))
    if (any(!is.finite(P)) || any(P < SEP_P_RANGE[1] | P > SEP_P_RANGE[2]) || any(!is.finite(Tc)) || any(Tc < T_RANGE[1] | Tc > T_RANGE[2])) {
      if (t_def() && p_def())
        return(sprintf(i18n$t("Separator pressures must be %s-%s bar and temperatures %s-%s °C."), SEP_P_RANGE[1], SEP_P_RANGE[2], T_RANGE[1], T_RANGE[2]))
      prd <- .u_rng(SEP_P_RANGE, "P"); trd <- .u_rng(T_RANGE, "T")
      return(sprintf(i18n$t("Separator pressures must be %s-%s %s and temperatures %s-%s %s."),
                     prd[1], prd[2], u_lab("P"), trd[1], trd[2], u_lab("T")))
    }
    flow <- suppressWarnings(as.numeric(input$sep_flow %||% 100)); if (!length(flow) || !is.finite(flow) || flow <= 0) flow <- 100
    list(comps = comps, z = z, nms = nms, model = mdl, flow = flow, mass = isTRUE(input$sep_mass),
         stages = data.frame(P_bar = P, T_C = Tc), MW = if (mw_ok) stats::setNames(mw, nms) else NULL)
  }

  observeEvent(input$sep_run, {
    ctx <- .sep_ctx(); if (is.character(ctx)) { showNotification(ctx, type = "error", duration = 5); return() }
    if (is.unsorted(rev(ctx$stages$P_bar)))
      showNotification(i18n$t("Separator pressures normally decrease along the train."), type = "warning", duration = 4)
    res <- withProgress(message = i18n$t("Simulating the separator train..."), value = 0.4,
      tryCatch(supeRcrit:::gceos_separator_train(ctx$z, ctx$comps, ctx$stages, flow = ctx$flow, model = ctx$model,
                                                 solvent = "CO2", MW = ctx$MW), error = function(e) e))
    if (inherits(res, "error")) { showNotification(paste(i18n$t("Separator calculation failed:"), conditionMessage(res)), type = "error", duration = 8); return() }
    sep_state$res <- res; sep_state$ctx <- ctx; sep_state$scan <- NULL
  })
  observeEvent(input$sep_scan_run, {
    ctx <- .sep_ctx(); if (is.character(ctx)) { showNotification(ctx, type = "error", duration = 5); return() }
    from <- .num_in(input$sep_scan_from, "P"); to <- .num_in(input$sep_scan_to, "P")   # display -> internal bar
    np <- suppressWarnings(as.integer(input$sep_scan_n)); if (!length(np) || !is.finite(np)) np <- 6L
    np <- max(3L, min(15L, np))
    if (!length(from) || !length(to) || any(!is.finite(c(from, to))) || from >= to || from < SEP_P_RANGE[1] || to > SEP_P_RANGE[2]) {
      msg <- if (p_def()) sprintf(i18n$t("Enter a pressure range within %s-%s bar (From < To)."), SEP_P_RANGE[1], SEP_P_RANGE[2])
             else { prd <- .u_rng(SEP_P_RANGE, "P"); sprintf(i18n$t("Enter a pressure range within %s-%s %s (From < To)."), prd[1], prd[2], u_lab("P")) }
      showNotification(msg, type = "error", duration = 5); return() }
    tgt_name <- input$sep_scan_target %||% ctx$nms[length(ctx$nms)]
    tgt <- ctx$nms[-1][match(tgt_name, vapply(sep_selected(), function(c) c$name, character(1)))]
    if (is.na(tgt)) tgt <- ctx$nms[length(ctx$nms)]
    if (nrow(ctx$stages) > 1 && from <= ctx$stages$P_bar[2])
      showNotification(i18n$t("Part of the scan lies at or below the second separator's pressure."), type = "warning", duration = 5)
    sc <- withProgress(message = i18n$t("Scanning the first separator pressure..."), value = 0.3,
      tryCatch(supeRcrit:::gceos_separator_scan(ctx$z, ctx$comps, ctx$stages, P1_bar = seq(from, to, length.out = np),
                                                target = tgt, flow = ctx$flow, model = ctx$model, solvent = "CO2", MW = ctx$MW),
               error = function(e) e))
    if (inherits(sc, "error")) { showNotification(paste(i18n$t("Separator calculation failed:"), conditionMessage(sc)), type = "error", duration = 8); return() }
    sc$target <- tgt; sep_state$scan <- sc; sep_state$ctx <- ctx
  })

  # ---- separator result tables / plots (plain localised headers; reused by the PDF + CSV) ----
  .sep_note <- function(x) vapply(x, function(s) if (is.na(s) || !nzchar(s)) "" else i18n_r()$t(s), character(1), USE.NAMES = FALSE)
  .sep_stages_df <- function(compact = FALSE) {
    r <- sep_state$res; ctx <- sep_state$ctx; if (is.null(r)) return(NULL)
    st <- r$stages; sol <- ctx$nms[-1]
    out <- data.frame(st$separator, u_out(st$P_bar, "P"), u_out(st$T_C, "T"), st$n_phases, signif(st$liquid_mol, 4), round(st$solvent_in_liquid_mol_pct, 2),
                      check.names = FALSE, stringsAsFactors = FALSE)                   # P / T in the display units
    names(out) <- c(i18n_r()$t("Separator"), paste0("P (", u_lab("P"), ")"), paste0("T (", u_lab("T"), ")"), i18n_r()$t("Phases"), i18n_r()$t("Liquid (mol/h)"),
                    paste0("CO₂ ", i18n_r()$t("in liquid"), " (mol%)"))
    for (s in sol) out[[paste0(s, " (mol%, ", i18n_r()$t("CO₂-free"), ")")]] <- round(st[[paste0(s, "_mol_pct")]], 2)
    if (!is.null(ctx$MW)) {
      out[[i18n_r()$t("Solutes (g/h)")]] <- signif(st$liquid_g, 4)
      for (s in sol) out[[paste0(s, " (wt%, ", i18n_r()$t("CO₂-free"), ")")]] <- round(st[[paste0(s, "_wt_pct")]], 2)
    }
    out[[i18n_r()$t("Note")]] <- .sep_note(st$note)
    if (compact) {                                           # PDF: narrower table
      names(out)[1] <- "#"
      if (all(!nzchar(out[[ncol(out)]]))) out[[ncol(out)]] <- NULL
    }
    out
  }
  .sep_dist_df <- function() {
    r <- sep_state$res; if (is.null(r)) return(NULL)
    d <- r$distribution; cols <- setdiff(names(d), "component")
    out <- data.frame(disp_name(d$component), round(100 * as.matrix(d[, cols, drop = FALSE]), 2), check.names = FALSE, stringsAsFactors = FALSE)
    names(out) <- c(i18n_r()$t("Component"), paste0(ifelse(cols == "recycle", i18n_r()$t("CO₂ recycle"), cols), " (%)"))
    out
  }
  .sep_dist_gg <- function() {
    r <- sep_state$res; ctx <- sep_state$ctx; if (is.null(r)) return(NULL)
    d <- r$distribution; d <- d[d$component != "CO2", , drop = FALSE]; cols <- setdiff(names(d), "component")
    dest_lab <- ifelse(cols == "recycle", i18n_r()$t("CO₂ recycle"), cols)
    long <- do.call(rbind, lapply(seq_along(cols), function(j) data.frame(component = d$component, destination = dest_lab[j],
                                                                         share = 100 * d[[cols[j]]], stringsAsFactors = FALSE)))
    long$destination <- factor(long$destination, levels = dest_lab)
    pal <- c(grDevices::hcl.colors(max(2, length(cols) - 1), "Teal")[seq_len(length(cols) - 1)], "#bdbdbd")
    ggplot2::ggplot(long, ggplot2::aes(x = component, y = share, fill = destination)) +
      ggplot2::geom_col(colour = "white", width = 0.7) +
      ggplot2::scale_fill_manual(values = stats::setNames(pal, dest_lab)) +
      ggplot2::labs(x = NULL, y = i18n_r()$t("Share of feed (%)"), fill = NULL) +
      ggplot2::theme_bw(base_size = 11) + ggplot2::theme(legend.position = "bottom")
  }
  .sep_scan_df <- function() {
    sc <- sep_state$scan; if (is.null(sc)) return(NULL)
    d <- sc$data; rc <- grep("^recovery_S1_", names(d), value = TRUE)
    out <- data.frame(u_out(d$P1_bar, "P"), round(100 * as.matrix(d[, rc, drop = FALSE]), 2), round(d$target_purity_mol_pct, 2), check.names = FALSE)
    names(out) <- c(paste0("P(S1) (", u_lab("P"), ")"), paste0(sub("^recovery_S1_", "", rc), " ", i18n_r()$t("recovered in S1"), " (%)"),
                    paste0(sc$target, " ", i18n_r()$t("purity in S1"), " (mol%)"))
    if (!is.null(d$target_purity_wt_pct)) out[[paste0(sc$target, " ", i18n_r()$t("purity in S1"), " (wt%)")]] <- round(d$target_purity_wt_pct, 2)
    out
  }
  .sep_scan_gg <- function() {
    sc <- sep_state$scan; if (is.null(sc)) return(NULL)
    d <- sc$data; rc <- grep("^recovery_S1_", names(d), value = TRUE)
    long <- do.call(rbind, lapply(rc, function(cn) data.frame(P = u_out(d$P1_bar, "P"),
      series = paste0(sub("^recovery_S1_", "", cn), " ", i18n_r()$t("recovered in S1")), value = 100 * d[[cn]], stringsAsFactors = FALSE)))
    pur <- if (!is.null(d$target_purity_wt_pct)) d$target_purity_wt_pct else d$target_purity_mol_pct
    long <- rbind(long, data.frame(P = u_out(d$P1_bar, "P"), series = paste0(sc$target, " ", i18n_r()$t("purity in S1"),
      if (!is.null(d$target_purity_wt_pct)) " (wt%)" else " (mol%)"), value = pur))
    long <- long[is.finite(long$value), , drop = FALSE]
    ggplot2::ggplot(long, ggplot2::aes(x = P, y = value, colour = series)) +
      ggplot2::geom_line() + ggplot2::geom_point(size = 1.6) +
      ggplot2::labs(x = .uP(i18n_r()$t("First separator pressure (bar)")), y = "%", colour = NULL) +
      ggplot2::theme_bw(base_size = 11) + ggplot2::theme(legend.position = "bottom")
  }

  output$sep_result <- renderUI({
    r <- sep_state$res; sc <- sep_state$scan
    if (!length(sep_selected())) return(NULL)
    if (is.null(r) && is.null(sc)) return(div(style = "text-align:center; padding:25px; color:#888;",
      icon("filter", style = "font-size:36px; margin-bottom:10px;"), h4(i18n_r()$t("Set the stream and separators, then Run Separator Train."))))
    ctx <- sep_state$ctx
    tagList(
      if (!is.null(r)) tagList(
        h5(style = "margin:0 0 6px 0;", tags$strong(HTML(paste(disp_name(ctx$nms), collapse = " + "))),
          tags$small(style = "color:#6c757d;", paste0("  (", model_pretty(ctx$model), ")"))),
        h5(tags$strong(i18n_r()$t("Separators"))), DT::dataTableOutput(ns("sep_stage_table")),
        h5(tags$strong(i18n_r()$t("Where each component ends up (% of feed)"))), DT::dataTableOutput(ns("sep_dist_table")),
        plotly::plotlyOutput(ns("sep_dist_plot"), height = "340px"),
        div(class = "alert alert-info", style = "margin-top:10px; font-size:12px;", icon("info-circle"), " ",
          i18n_r()$t("Each separator is an ideal equilibrium stage (no entrainment); the solute composition of each fraction is given on a CO2-free basis."))),
      if (!is.null(sc)) tagList(tags$hr(),
        h5(tags$strong(i18n_r()$t("First-separator pressure scan"))),
        plotly::plotlyOutput(ns("sep_scan_plot"), height = "340px"),
        DT::dataTableOutput(ns("sep_scan_table"))))
  })
  .sep_dt <- function(df, fname) DT::datatable(df, rownames = FALSE, selection = "none", extensions = "Buttons",
    options = list(dom = "Bt", paging = FALSE, ordering = FALSE, scrollX = TRUE, language = tablang(),
                   buttons = create_dt_export_buttons(i18n_r, fname), columnDefs = list(list(className = "dt-center", targets = "_all"))))
  output$sep_stage_table <- DT::renderDataTable({ df <- .sep_stages_df(); req(df); .sep_dt(df, "supercrit_separator_train") }, server = FALSE)
  output$sep_dist_table  <- DT::renderDataTable({ df <- .sep_dist_df(); req(df); .sep_dt(df, "supercrit_separator_distribution") }, server = FALSE)
  output$sep_scan_table  <- DT::renderDataTable({ df <- .sep_scan_df(); req(df); .sep_dt(df, "supercrit_separator_scan") }, server = FALSE)
  output$sep_dist_plot <- plotly::renderPlotly({ g <- .sep_dist_gg(); req(g); quiet_ggplotly(g) })
  output$sep_scan_plot <- plotly::renderPlotly({ g <- .sep_scan_gg(); req(g); quiet_ggplotly(g) })
  .sep_setup_kv <- function() {
    ctx <- sep_state$ctx; if (is.null(ctx)) return(list())
    fmtv <- function(x, d) vapply(x, fmt_num, character(1), digits = d)
    zz <- paste(sprintf("%s %s", disp_name(ctx$nms), fmtv(100 * ctx$z, 3)), collapse = ", ")
    list(list(label = i18n_r()$t("Stream composition"), value = paste0(zz, " mol%")),
         list(label = i18n_r()$t("Feed flow (mol/h)"), value = fmt_num(ctx$flow, 3)),
         list(label = i18n_r()$t("Separators"), value = paste(sprintf("S%d: %s %s / %s %s", seq_len(nrow(ctx$stages)),
           fmtv(u_out(ctx$stages$P_bar, "P"), p_dig()), u_lab("P"), fmtv(u_out(ctx$stages$T_C, "T"), 1), u_lab("T")), collapse = "; ")),
         list(label = i18n_r()$t("EOS Model"), value = model_pretty(ctx$model)))
  }

  # ---- Unified Export (CSV / PDF) — mirrors the on-screen flash table + P-x,y + critical-locus figures ----
  output$has_phase_results <- reactive({ (!is.null(eos_state$flash) && !is.null(eos_state$flash$fl)) ||
                                         !is.null(sep_state$res) || !is.null(sep_state$scan) })
  outputOptions(output, "has_phase_results", suspendWhenHidden = FALSE)

  # Flash phase-composition data.frame with PLAIN (non-HTML) localised headers, for PDF + CSV.
  .phase_flash_df <- function() {
    ctx <- eos_state$ctx; fr <- eos_state$flash
    if (is.null(ctx) || is.null(fr) || is.null(fr$fl) || !(fr$fl$nphase %in% c(2, 3))) return(NULL)
    fl <- fr$fl
    if (fl$nphase == 2) {
      out <- data.frame(disp_name(ctx$nms), signif(fl$x, 5), signif(fl$y, 5), signif(fl$y / fl$x, 5), check.names = FALSE, stringsAsFactors = FALSE)
      names(out) <- c(i18n_r()$t("Component"), "x", "y", "K = y/x")
    } else {
      out <- data.frame(disp_name(ctx$nms), signif(fl$y, 5), signif(fl$x1, 5), signif(fl$x2, 5), check.names = FALSE, stringsAsFactors = FALSE)
      names(out) <- c(i18n_r()$t("Component"), "y", "x₁", "x₂")
    }
    out
  }
  .phase_flash_title <- function() {
    fr <- eos_state$flash; if (is.null(fr) || is.null(fr$fl)) return(NULL)
    if (fr$fl$nphase == 2) i18n_r()$t("Two phases (vapour-liquid)")
    else if (fr$fl$nphase == 3) i18n_r()$t("Three phases (vapour-liquid-liquid)") else NULL
  }
  .phase_setup <- function() {
    ctx <- eos_state$ctx; if (is.null(ctx)) return(list())
    list(
      list(label = i18n_r()$t("Components"), value = paste(disp_name(ctx$nms), collapse = " + ")),
      list(label = i18n_r()$t("Temperature"), value = sprintf("%s %s", fmt_num(u_out(ctx$temp_c, "T"), 2), u_lab("T"))),
      list(label = i18n_r()$t("Pressure"), value = sprintf("%s %s", fmt_num(u_out(ctx$pres_bar, "P"), p_dig()), u_lab("P"))),
      list(label = i18n_r()$t("EOS Model"), value = model_pretty(ctx$model)),
      list(label = i18n_r()$t("Basis"), value = if (isTRUE(ctx$mass)) i18n_r()$t("mass basis") else i18n_r()$t("mole basis")))
  }
  # ggplot twins of the plotly P-x,y and critical-locus figures (for the PDF; binary mixtures only).
  .phase_pxy_gg <- function() {
    pr <- eos_state$pxy; if (is.null(pr) || is.null(pr$px)) return(NULL)
    d <- pr$px[is.finite(pr$px$P), , drop = FALSE]; if (!nrow(d)) return(NULL)
    cx <- if (!is.null(pr$crit) && is.finite(pr$crit$x_c)) pr$crit$x_c else NA_real_
    cP <- if (!is.null(pr$crit) && is.finite(pr$crit$P_c)) u_out(atm2bar(pr$crit$P_c), "P") else NA_real_
    if (is.finite(cx)) d <- d[d$x1 <= cx + 1e-6, , drop = FALSE]
    d <- d[order(d$x1), , drop = FALSE]
    bx <- d$x1; dx <- d$y1; py <- u_out(atm2bar(d$P), "P")                 # display pressure unit
    if (is.finite(cx) && is.finite(cP)) { bx <- c(bx, cx); dx <- c(dx, cx); py <- c(py, cP) }
    df <- rbind(data.frame(xy = bx, P = py, curve = i18n_r()$t("bubble (liquid)")),
                data.frame(xy = dx, P = py, curve = i18n_r()$t("dew (vapour)")))
    g <- ggplot2::ggplot(df, ggplot2::aes(x = xy, y = P, colour = curve)) +
      ggplot2::geom_line(linewidth = 0.7) + ggplot2::geom_point(size = 1.4) +
      ggplot2::scale_colour_manual(values = stats::setNames(c("#2980b9", "#e67e22"),
        c(i18n_r()$t("bubble (liquid)"), i18n_r()$t("dew (vapour)")))) +
      ggplot2::labs(x = expression(italic(x) * "," ~ italic(y) ~ "  CO"[2] ~ "(mol)"), y = paste0("P (", u_lab("P"), ")"), colour = NULL) +
      ggplot2::xlim(0, 1) + ggplot2::theme_minimal(base_size = 12) + ggplot2::theme(legend.position = "top")
    if (is.finite(cx) && is.finite(cP))
      g <- g + ggplot2::annotate("point", x = cx, y = cP, colour = "#c0392b", size = 3, shape = 4, stroke = 1.2)
    g
  }
  .phase_locus_gg <- function() {
    lr <- eos_state$locus; if (is.null(lr) || is.null(lr$loc)) return(NULL)
    d <- lr$loc[is.finite(lr$loc$P_atm), , drop = FALSE]; if (!nrow(d)) return(NULL)
    ggplot2::ggplot(data.frame(T = u_out(d$T - 273.15, "T"), P = u_out(atm2bar(d$P_atm), "P")), ggplot2::aes(x = T, y = P)) +
      ggplot2::geom_line(colour = "#c0392b", linewidth = 0.8) + ggplot2::geom_point(colour = "#c0392b", size = 1.6) +
      ggplot2::labs(x = paste0("T (", u_lab("T"), ")"), y = paste0(i18n_r()$t("critical"), " P (", u_lab("P"), ")")) +
      ggplot2::theme_minimal(base_size = 12)
  }

  # Writes the Phase Behaviour PDF report to `file` (errors propagate). Shared by Export > PDF and the combined
  # project report (register_report below); reactive reads are isolated.
  write_eos_phase_pdf <- function(file) isolate({
    if (is.null(eos_state$flash) && is.null(sep_state$res) && is.null(sep_state$scan)) stop("No phase-behaviour results to report.")
    logo <- if (file.exists("www/altraflora-15-min.png")) "www/altraflora-15-min.png" else NULL
    ver  <- tryCatch(paste0("supeRcrit v", as.character(utils::packageVersion("supeRcrit"))), error = function(e) "supeRcrit")
    # Make sure BOTH binary diagrams exist so neither is silently absent from the report (e.g. the critical
    # locus tab was never opened). compute_* are no-ops for non-binary mixtures / when already computed.
    if (!is.null(eos_state$ctx) && isTRUE(eos_state$ctx$is_binary)) {
      if (is.null(eos_state$pxy)) compute_pxy()
      if (is.null(eos_state$locus)) compute_locus()
    }
    plots <- list()
    pg <- tryCatch(.phase_pxy_gg(), error = function(e) NULL)
    if (!is.null(pg)) plots <- c(plots, list(list(plot = pg, title = i18n_r()$t("P-x,y phase envelope"), height = 3.6)))
    lg <- tryCatch(.phase_locus_gg(), error = function(e) NULL)
    if (!is.null(lg)) plots <- c(plots, list(list(plot = lg, title = i18n_r()$t("Critical locus"), height = 3.4)))
    # Separator train (+ first-separator pressure scan), when run
    sep_secs <- list()
    if (!is.null(sep_state$res) || !is.null(sep_state$scan)) {
      sep_tabs <- list()
      if (!is.null(sep_state$res)) sep_tabs <- list(
        list(df = .sep_stages_df(compact = TRUE), title = i18n_r()$t("Separators"), digits = 4),
        list(df = .sep_dist_df(), title = i18n_r()$t("Where each component ends up (% of feed)"), digits = 3))
      if (!is.null(sep_state$scan)) sep_tabs <- c(sep_tabs, list(list(df = .sep_scan_df(), title = i18n_r()$t("First-separator pressure scan"), digits = 4)))
      sep_plots <- Filter(function(x) !is.null(x$plot), list(
        list(plot = tryCatch(.sep_dist_gg(), error = function(e) NULL), title = i18n_r()$t("Where each component ends up (% of feed)"), height = 3.2),
        list(plot = tryCatch(.sep_scan_gg(), error = function(e) NULL), title = i18n_r()$t("First-separator pressure scan"), height = 3.2)))
      sep_secs <- list(list(title = i18n_r()$t("Separator Train"), setup = .sep_setup_kv(), tables = sep_tabs, plots = sep_plots))
    }
    export <- list(
      intro = i18n_r()$t("Phase-equilibrium results from the GC-EOS / GCA-EOS engine."),
      setup = .phase_setup(), flash_df = .phase_flash_df(), flash_title = .phase_flash_title(), plots = plots,
      extra_sections = sep_secs)
    build_eos_phase_pdf_report(export, i18n_r(), file, company = ver, logo = logo)
  })
  output$export_pdf <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_phase_report"), ".pdf"),
    content = function(file) {
      req(!is.null(eos_state$flash) || !is.null(sep_state$res) || !is.null(sep_state$scan))
      pid <- showNotification(i18n$t("Preparing export..."), type = "message", duration = NULL); on.exit(removeNotification(pid), add = TRUE)
      tryCatch(write_eos_phase_pdf(file),
        error = function(e) showNotification(paste(i18n$t("Error exporting plots:"), e$message), type = "error", duration = 8))
    })
  # Combined project report (Project menu): the same PDF as Export > PDF, once a calculation has produced results
  if (exists("register_report")) register_report(session, id = "eos_phase", title = i18n$t("Phase Behaviour"),
    fn = function(file) write_eos_phase_pdf(file),
    available = function() isolate((!is.null(eos_state$flash) && !is.null(eos_state$flash$fl)) ||
                                   !is.null(sep_state$res) || !is.null(sep_state$scan)))

  output$export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_phase_results"), ".csv"),
    content = function(file) {
      con <- file(file, "wb"); on.exit(close(con), add = TRUE)
      writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)                                   # UTF-8 BOM
      wblock <- function(title, df) { if (is.null(df) || !nrow(df)) return(invisible())
        writeBin(charToRaw(enc2utf8(paste0('"', gsub('"', '""', title), '"\r\n'))), con)
        tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
        utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
        writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con); writeBin(charToRaw("\r\n"), con) }
      # Force-compute both binary diagrams if a tab was never opened, so they are always in the CSV too.
      if (!is.null(eos_state$ctx) && isTRUE(eos_state$ctx$is_binary)) {
        if (is.null(eos_state$pxy)) compute_pxy()
        if (is.null(eos_state$locus)) compute_locus()
      }
      wblock(i18n_r()$t("Flash equilibrium"), .phase_flash_df())
      wblock(i18n_r()$t("P-x,y phase envelope"), .pxy_csv_df())
      wblock(i18n_r()$t("Critical locus"), .locus_csv_df())
      if (!is.null(sep_state$res)) {
        wblock(i18n_r()$t("Separators"), .sep_stages_df())
        wblock(i18n_r()$t("Where each component ends up (% of feed)"), .sep_dist_df())
      }
      if (!is.null(sep_state$scan)) wblock(i18n_r()$t("First-separator pressure scan"), .sep_scan_df())
    },
    contentType = "text/csv")

  # ---- help / reset -----------------------------------------------------
  output$eos_phase_HELP <- renderUI({
    helper(shiny_tag = "", buttonLabel = "OK",
      content = i18n_r()$t("eos_phase_help_en"), type = "markdown", size = "l",
      style = "color:white; font-size:20px; vertical-align:middle; margin-top:0; margin-right:3%;")
  })
  outputOptions(output, "eos_phase_HELP", suspendWhenHidden = FALSE)

  output$accordion_toggle_btn <- renderUI({ create_accordion_toggle_btn(ns, i18n_r, "phase_accordion") })
  outputOptions(output, "accordion_toggle_btn", suspendWhenHidden = FALSE)

  observeEvent(input$reset, {
    # internal defaults (degC / bar) shown in the display units (unchanged in the default units)
    rv_disp <- function(id, q, v) { .u_shown[[id]] <- units_pref()[[q]]
      if (identical(units_pref()[[q]], UNIT_INTERNAL[[q]])) v else round(u_out(v, q), 4) }
    updateNumericInput(session, "temp_c", value = rv_disp("temp_c", "T", 50)); updateNumericInput(session, "pres_bar", value = rv_disp("pres_bar", "P", 100))
    updateNumericInput(session, "tmin_c", value = rv_disp("tmin_c", "T", 20)); updateNumericInput(session, "tmax_c", value = rv_disp("tmax_c", "T", 90))
    updateNumericInput(session, "npts", value = 6); updateCheckboxInput(session, "mass_basis", value = FALSE)
    updateRadioButtons(session, "locus_mode", selected = "range")
    eos_state$ctx <- NULL; eos_state$flash <- NULL; eos_state$pxy <- NULL; eos_state$locus <- NULL
    sep_state$res <- NULL; sep_state$scan <- NULL; sep_state$ctx <- NULL
  })
}
