# SFE Scale-up Server Module (Kinetic Modeling > Scale-up)
# Wraps sfe_scaleup() (+ sfe_fluid_props / diffusivity_sc / mt_correlation) and sends the predicted
# industrial curve to Cost Analysis through session$userData$xfer$kinetic_curve (contract: utils/kinetic_helpers.R).

# Numeric scalar from an input value: NA when missing / empty / non-finite.
.ksu_num <- function(x) {
  v <- suppressWarnings(as.numeric(x)[1])
  if (length(v) == 0 || !is.finite(v)) NA_real_ else v
}
.ksu_pos <- function(x) { v <- .ksu_num(x); if (is.finite(v) && v > 0) v else NA_real_ }
.ksu_fmt <- function(x, digits = 4) {
  v <- suppressWarnings(as.numeric(x))
  if (!length(v)) return("—")
  vapply(v, function(z) {
    if (!is.finite(z)) return("—")
    format(signif(z, digits), trim = TRUE, scientific = (abs(z) < 1e-3 || abs(z) >= 1e7) && z != 0, drop0trailing = TRUE)
  }, "")
}
# Clean a 2-column curve (time, yield): numeric, finite, time >= 0, sorted, duplicated times dropped.
.ksu_clean_curve <- function(df) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) < 2) return(NULL)
  out <- data.frame(time = suppressWarnings(as.numeric(df[[1]])), yield = suppressWarnings(as.numeric(df[[2]])))
  out <- out[is.finite(out$time) & is.finite(out$yield) & out$time >= 0, , drop = FALSE]
  out <- out[order(out$time), , drop = FALSE]
  out <- out[!duplicated(out$time), , drop = FALSE]
  rownames(out) <- NULL
  if (nrow(out) < 2) NULL else out
}
# Read an uploaded curve file (csv/txt; xlsx/xls via readxl). First two numeric columns are time, yield.
.ksu_read_curve <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  df <- if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("Reading Excel files needs the 'readxl' package.")
    as.data.frame(readxl::read_excel(path))
  } else {
    first <- readLines(path, n = 1, warn = FALSE)
    sep <- if (grepl(";", first)) ";" else if (grepl("\t", first)) "\t" else ","
    utils::read.table(path, header = TRUE, sep = sep, dec = if (sep == ";") "," else ".", stringsAsFactors = FALSE,
                      check.names = FALSE, fill = TRUE)
  }
  num <- vapply(df, function(c) sum(is.finite(suppressWarnings(as.numeric(c)))) >= 2, logical(1))
  if (sum(num) < 2) stop("The file needs two numeric columns (time in min, yield in %).")
  .ksu_clean_curve(df[, which(num)[1:2], drop = FALSE])
}

# Package functions are resolved from the namespace: some are not (yet) exported in NAMESPACE.
.ksu_pkg <- function(f) get(f, envir = asNamespace("supeRcrit"), inherits = FALSE)

kin_scaleup_server <- function(input, output, session, defaults, i18n, tablang) {
  ns <- session$ns
  i18n_r <- reactive({ i18n })
  tr <- function(x) i18n_r()$t(x)
  dflt <- function(key, fallback = NA) { v <- defaults[[key]]; if (is.null(v) || (length(v) == 1 && is.na(v))) fallback else v }

  rv <- reactiveValues(curve = NULL, tbl_ver = 0, res = NULL, curve_src = NULL)

  output$kin_scaleup_HELP <- renderUI(create_help_modal(i18n_r, "kin_scaleup_help_en"))

  # ---- Display units (pressure / temperature) ---------------------------------------------------------------
  # sfe_scaleup() and the results stay in bar / degC; the inputs and outputs show the preferred units.
  ust <- kin_u_tracker()
  uin <- function(id, q) kin_u_read(ust, id, q, input[[id]])
  kin_u_sync_inputs(input, session, ust, list(
    list(id = "pres", q = "P", key = "Pressure (bar)", help = "Extraction pressure, identical at both scales.", min = 74),
    list(id = "temp", q = "T", key = "Temperature (°C)", help = "Extraction temperature, identical at both scales.", min = 31)
  ), i18n)
  # "%s bar" / "%s degC" inside a translated format string -> the displayed units
  ufmt <- function(fmt) {
    if (kin_u_is_default()) return(fmt)
    fmt <- gsub("%s (bar|бар)", paste("%s", u_lab("P")), fmt)
    gsub("%s °C", paste("%s", u_lab("T")), fmt, fixed = FALSE)
  }
  output$has_results <- reactive(!is.null(rv$res))
  outputOptions(output, "has_results", suspendWhenHidden = FALSE)

  crit_label <- function(cr) switch(cr, sf = tr("Constant S/F"), residence = tr("Constant residence time"),
                                    velocity = tr("Constant superficial velocity"), "-" = tr("Laboratory"), cr)

  # ---- Lab curve: table / upload / example / hand-off ---------------------------------------------------
  set_curve <- function(df, src = NULL) {
    rv$curve <- .ksu_clean_curve(df)
    rv$curve_src <- src
    rv$tbl_ver <- isolate(rv$tbl_ver) + 1
  }
  output$curve_table <- rhandsontable::renderRHandsontable({
    rv$tbl_ver
    d <- isolate(rv$curve)
    if (is.null(d)) d <- data.frame(time = rep(NA_real_, 8), yield = rep(NA_real_, 8))
    else d <- rbind(d, data.frame(time = rep(NA_real_, 3), yield = rep(NA_real_, 3)))
    rhandsontable::rhandsontable(d, colHeaders = c(tr("Time (min)"), tr("Yield (%)")), rowHeaders = NULL,
                                 stretchH = "all", height = 220, useTypes = TRUE) |>
      rhandsontable::hot_cols(format = "0.[0000]")
  })
  observeEvent(input$curve_table, {
    df <- tryCatch(rhandsontable::hot_to_r(input$curve_table), error = function(e) NULL)
    rv$curve <- .ksu_clean_curve(df)
  }, ignoreInit = TRUE)
  output$curve_note <- renderUI({
    cv <- rv$curve
    if (is.null(cv)) return(tags$small(class = "text-muted", tr("No curve: only the scale-up quantities are computed.")))
    tags$small(class = "text-muted", sprintf(tr("%d points up to %s min."), nrow(cv), .ksu_fmt(max(cv$time))),
               if (!is.null(rv$curve_src)) paste0(" ", rv$curve_src))
  })
  observeEvent(input$curve_file, {
    f <- input$curve_file; req(f)
    cv <- tryCatch(.ksu_read_curve(f$datapath, f$name), error = function(e) {
      showNotification(paste(tr("Error loading file:"), conditionMessage(e)), type = "error"); NULL })
    if (!is.null(cv)) { set_curve(cv); showNotification(tr("Extraction curve loaded."), type = "message") }
  })
  observeEvent(input$clear_curve, { set_curve(NULL); shinyjs::reset("curve_file") })

  # Hand-off from Two-Site / BIC (ignore our own scale-up curve)
  xfer <- session$userData$xfer
  xfer_curve <- reactive({
    cv <- if (is.null(xfer)) NULL else xfer$kinetic_curve
    if (is.null(cv) || identical(cv$source, "scaleup") || length(cv$time_min) < 2) NULL else cv
  })
  observe(shinyjs::toggleState("use_xfer_curve", condition = !is.null(xfer_curve())))
  observeEvent(input$use_xfer_curve, {
    cv <- xfer_curve()
    if (is.null(cv)) { showNotification(tr("No kinetic curve has been sent from the Two-Site or BIC module yet."), type = "warning"); return() }
    m <- cv$meta %||% list()
    showModal(modalDialog(
      title = tr("Use kinetic model curve"),
      tags$p(tags$strong(cv$label %||% "")),
      tags$p(tr("Also fill the laboratory conditions (loaded mass, CO₂ flow, pressure, temperature, time) from this run?")),
      tags$ul(
        if (is.finite(.ksu_num(m$mass_in))) tags$li(paste0(tr("Loaded mass (kg)"), ": ", .ksu_fmt(.ksu_num(m$mass_in) / 1000))),
        if (is.finite(.ksu_num(m$flow))) tags$li(paste0(tr("CO₂ flow"), ": ", .ksu_fmt(.ksu_num(m$flow)), " g/min")),
        if (is.finite(.ksu_num(m$pres))) tags$li(paste0(kin_u_relabel(tr("Pressure (bar)")), ": ", .ksu_fmt(u_out(.ksu_num(m$pres), "P")))),
        if (is.finite(.ksu_num(m$temp))) tags$li(paste0(kin_u_relabel(tr("Temperature (°C)")), ": ", .ksu_fmt(u_out(.ksu_num(m$temp), "T"))))),
      footer = tagList(modalButton(tr("Cancel")),
        actionButton(ns("xfer_curve_only"), tr("Only curve"), class = "btn btn-default"),
        actionButton(ns("xfer_curve_all"), tr("Yes"), class = "btn btn-primary", style = "color: white;")),
      easyClose = TRUE))
  })
  apply_xfer <- function(fill) {
    cv <- xfer_curve(); removeModal(); if (is.null(cv)) return()
    set_curve(data.frame(time = c(0, as.numeric(cv$time_min)), yield = c(0, as.numeric(cv$yield_pct))),
              src = paste0("(", cv$label %||% tr("kinetic model"), ")"))
    if (isTRUE(fill)) {
      m <- cv$meta %||% list()
      if (is.finite(.ksu_num(m$mass_in))) updateNumericInput(session, "lab_mass", value = signif(.ksu_num(m$mass_in) / 1000, 6))
      if (is.finite(.ksu_num(m$flow))) {
        updateSelectInput(session, "lab_flow_unit", selected = "g/min")
        updateNumericInput(session, "lab_flow", value = signif(.ksu_num(m$flow), 6))
      }
      if (is.finite(.ksu_num(m$pres))) kin_u_update(session, ust, "pres", "P", .ksu_num(m$pres))   # meta: bar / degC
      if (is.finite(.ksu_num(m$temp))) kin_u_update(session, ust, "temp", "T", .ksu_num(m$temp))
      updateNumericInput(session, "lab_time", value = max(as.numeric(cv$time_min)))
    }
    showNotification(tr("Extraction curve loaded."), type = "message")
  }
  observeEvent(input$xfer_curve_only, apply_xfer(FALSE))
  observeEvent(input$xfer_curve_all, apply_xfer(TRUE))

  # ---- Example / reset ----------------------------------------------------------------------------------
  # Dimic et al. (2021) cherry-seed oil: 130 g in a 37 mm x 120 mm vessel, 0.4 kg/h CO2, 350 bar / 70 °C.
  # The bed porosity 0.5 is the dataset's value; no particle or solid density is given for this example.
  load_dimic <- function() {
    ex <- supeRcrit::sfex[["dimic"]][["data"]]
    updateRadioButtons(session, "lab_geom", selected = "V")
    updateNumericInput(session, "lab_V", value = round(pi * 0.037^2 / 4 * 0.12 * 1000, 4))
    updateNumericInput(session, "lab_D", value = 0.037)
    updateNumericInput(session, "lab_H", value = 0.12)
    updateNumericInput(session, "lab_mass", value = 0.13)
    updateNumericInput(session, "lab_bed_density", value = NA)
    updateNumericInput(session, "lab_dp_mm", value = 1)
    updateNumericInput(session, "lab_porosity", value = 0.5)
    updateNumericInput(session, "lab_particle_density", value = NA)
    updateNumericInput(session, "lab_solid_density", value = NA)
    updateSelectInput(session, "lab_flow_unit", selected = "kg/h")
    updateNumericInput(session, "lab_flow", value = 0.4)
    updateNumericInput(session, "lab_time", value = 240)
    kin_u_update(session, ust, "pres", "P", 350)
    kin_u_update(session, ust, "temp", "T", 70)
    updateNumericInput(session, "etoh_pct", value = 0)
    updateRadioButtons(session, "tgt_geom", selected = "V")
    updateNumericInput(session, "tgt_V", value = 100)
    updateNumericInput(session, "tgt_HD", value = NA)
    updateNumericInput(session, "n_vessels", value = 2)
    updateNumericInput(session, "tgt_mass", value = NA)
    updateNumericInput(session, "tgt_bed_density", value = NA)
    updateNumericInput(session, "pump_max", value = 600)
    updateNumericInput(session, "target_time", value = NA)
    set_curve(data.frame(time = ex$time_min, yield = ex$yield_percent), src = "(Dimic et al. 2021)")
    showNotification(tr("Example data loaded successfully!"), type = "message")
  }
  # Prado et al. (2012) J. Food Eng. 109, 249, Table 1: grape seed, lab 290 mL vessel (280 g at a bed density of
  # 966 kg/m3, Hb/db 2.31 -> D = (4 V / (pi H/D))^(1/3) = 0.0543 m, H = 0.1254 m; 0.128e-3 kg/s CO2 = 0.4608 kg/h;
  # S/F 8.4 reached in 300 min) -> pilot 5.15 L vessel (4.677 kg at 908 kg/m3, Hb/db 5.94); dp 0.779 mm, true
  # density 1408 kg/m3 (He pycnometry), 313 K / 35 MPa. The constant-S/F criterion should give the published pilot
  # flow 2.14e-3 kg/s = 7.70 kg/h. The paper's extraction curves are figure-only, so no curve is loaded.
  load_prado <- function() {
    updateRadioButtons(session, "lab_geom", selected = "V")
    updateNumericInput(session, "lab_V", value = 0.29)
    updateNumericInput(session, "lab_D", value = 0.0543)
    updateNumericInput(session, "lab_H", value = 0.1254)
    updateNumericInput(session, "lab_mass", value = 0.28)
    updateNumericInput(session, "lab_bed_density", value = 966)
    updateNumericInput(session, "lab_dp_mm", value = 0.779)
    updateNumericInput(session, "lab_porosity", value = NA)
    updateNumericInput(session, "lab_particle_density", value = NA)
    updateNumericInput(session, "lab_solid_density", value = 1408)
    updateSelectInput(session, "lab_flow_unit", selected = "kg/h")
    updateNumericInput(session, "lab_flow", value = 0.4608)
    updateNumericInput(session, "lab_time", value = 300)
    kin_u_update(session, ust, "pres", "P", 350)
    kin_u_update(session, ust, "temp", "T", 40)
    updateNumericInput(session, "etoh_pct", value = 0)
    updateRadioButtons(session, "tgt_geom", selected = "V")
    updateNumericInput(session, "tgt_V", value = 5.15)
    updateNumericInput(session, "tgt_HD", value = 5.94)
    updateNumericInput(session, "n_vessels", value = 1)
    updateNumericInput(session, "tgt_mass", value = 4.677)
    updateNumericInput(session, "tgt_bed_density", value = 908)
    updateNumericInput(session, "pump_max", value = NA)
    updateNumericInput(session, "target_time", value = NA)
    updateRadioButtons(session, "criterion", selected = "sf")
    set_curve(NULL)
    showNotification(tr("Example: grape-seed scale-up of Prado et al. (2012), Table 1, from a 290 mL laboratory vessel to a 5.15 L pilot vessel at 35 MPa and 40 °C. With the constant S/F criterion the plant CO₂ flow should match the published 7.70 kg/h. The paper gives no tabulated extraction curve."),
                     type = "message", duration = 12)
  }
  observeEvent(input$load_example, load_dimic())
  observeEvent(input$example_dimic, load_dimic())
  observeEvent(input$example_prado, load_prado())
  observeEvent(input$reset, {
    for (k in c("lab_V", "lab_D", "lab_H", "lab_mass", "lab_bed_density", "lab_dp_mm", "lab_porosity",
                "lab_particle_density", "lab_solid_density", "lab_flow", "lab_time", "pres", "temp", "etoh_pct", "tgt_V", "tgt_HD",
                "tgt_D", "tgt_H", "n_vessels", "tgt_mass", "tgt_bed_density", "pump_max", "target_time", "D12", "solubility")) {
      if (k %in% c("pres", "temp")) kin_u_update(session, ust, k, if (k == "pres") "P" else "T", dflt(k))
      else updateNumericInput(session, k, value = dflt(k))
    }
    updateRadioButtons(session, "lab_geom", selected = dflt("lab_geom", "V"))
    updateRadioButtons(session, "tgt_geom", selected = dflt("tgt_geom", "V"))
    updateRadioButtons(session, "criterion", selected = dflt("criterion", "sf"))
    updateSelectInput(session, "lab_flow_unit", selected = dflt("lab_flow_unit", "kg/h"))
    updateSelectInput(session, "mt_method", selected = dflt("mt_method", "wakao_kaguei"))
    updateTextInput(session, "solute_formula", value = dflt("solute_formula", "C57H104O6"))
    updateNumericInput(session, "sphericity", value = dflt("sphericity", 1))
    updateRadioButtons(session, "flow_dir", selected = dflt("flow_dir", "down"))
    set_curve(NULL); rv$res <- NULL
    showNotification(tr("Inputs reset to defaults."), type = "message")
  })

  # ---- Calculation --------------------------------------------------------------------------------------
  build_args <- function() {
    geom <- input$lab_geom %||% "V"
    lab <- list(D = .ksu_pos(input$lab_D), mass = .ksu_pos(input$lab_mass),
                bed_density = .ksu_pos(input$lab_bed_density), dp = .ksu_pos(input$lab_dp_mm) / 1000,
                time = .ksu_pos(input$lab_time), porosity = .ksu_pos(input$lab_porosity),
                particle_density = .ksu_pos(input$lab_particle_density),
                solid_density = .ksu_pos(input$lab_solid_density))
    if (identical(geom, "V")) lab$V <- .ksu_pos(input$lab_V) else lab$H <- .ksu_pos(input$lab_H)
    fl <- .ksu_pos(input$lab_flow)
    lab$flow <- if (identical(input$lab_flow_unit, "g/min")) fl * 60 / 1000 else fl
    if (!is.finite(lab$D)) stop(tr("Enter the inner diameter of the laboratory vessel."))
    if (identical(geom, "V") && !is.finite(lab$V)) stop(tr("Enter the volume of the laboratory vessel."))
    if (identical(geom, "H") && !is.finite(lab$H)) stop(tr("Enter the height of the laboratory vessel."))
    if (!is.finite(lab$mass)) stop(tr("Enter the loaded mass of the laboratory run."))
    if (!is.finite(lab$dp) || !is.finite(lab$flow) || !is.finite(lab$time))
      stop(tr("Particle size, CO₂ flow and extraction time must be positive numbers."))
    if (is.finite(lab$porosity) && lab$porosity >= 1) stop(tr("Bed porosity must lie between 0 and 1."))
    lab <- lab[!vapply(lab, function(v) is.na(v), logical(1))]

    nv <- .ksu_num(input$n_vessels); if (!is.finite(nv)) nv <- 1
    tgt <- list(n_vessels = max(1, round(nv)),
                mass = .ksu_pos(input$tgt_mass), bed_density = .ksu_pos(input$tgt_bed_density))
    if (identical(input$tgt_geom %||% "V", "V")) {
      tgt$V <- .ksu_pos(input$tgt_V); tgt$HD <- .ksu_pos(input$tgt_HD)
      if (!is.finite(tgt$V)) stop(tr("Enter the volume of the industrial vessel."))
    } else {
      tgt$D <- .ksu_pos(input$tgt_D); tgt$H <- .ksu_pos(input$tgt_H)
      if (!is.finite(tgt$D) || !is.finite(tgt$H)) stop(tr("Enter the inner diameter and height of the industrial vessel."))
    }
    tgt <- tgt[!vapply(tgt, function(v) is.na(v), logical(1))]

    pres <- .ksu_pos(uin("pres", "P")); temp <- .ksu_num(uin("temp", "T"))   # displayed units -> bar / degC
    if (!is.finite(pres) || !is.finite(temp)) stop(tr("Enter the extraction pressure and temperature."))
    etoh <- .ksu_num(input$etoh_pct); etoh <- if (is.finite(etoh)) etoh / 100 else 0
    if (etoh < 0 || etoh > 0.5) stop(tr("The ethanol fraction must lie between 0 and 50%."))
    sph <- .ksu_num(input$sphericity); if (!is.finite(sph)) sph <- 1
    if (sph <= 0 || sph > 1) stop(tr("The particle sphericity must lie between 0 and 1."))
    list(lab = lab, target = tgt, pres = pres, temp = temp, etoh = etoh,
         sphericity = sph, direction = if (identical(input$flow_dir, "up")) "up" else "down",
         criterion = input$criterion %||% "sf", pump = .ksu_pos(input$pump_max), ttime = .ksu_pos(input$target_time),
         D12_in = .ksu_pos(input$D12), formula = trimws(input$solute_formula %||% ""),
         mt_method = input$mt_method %||% "wakao_kaguei", solubility = .ksu_pos(input$solubility),
         curve = rv$curve)
  }

  run_scaleup <- function(a) {
    wl <- character(0)
    muffle <- function(expr) withCallingHandlers(expr, warning = function(w) {
      wl <<- c(wl, conditionMessage(w)); invokeRestart("muffleWarning") })
    # Diffusivity: user value > formula estimate > 1e-8 m2/s
    D12 <- a$D12_in; D12_src <- tr("user value")
    if (!is.finite(D12) && nzchar(a$formula)) {
      D12 <- tryCatch(muffle(.ksu_pkg("diffusivity_sc")(a$temp, a$pres, formula = a$formula, etoh_frac = a$etoh)$D12),
                      error = function(e) { wl <<- c(wl, paste(tr("Diffusivity estimate failed:"), conditionMessage(e))); NA_real_ })
      D12_src <- sprintf(tr("Wilke-Chang estimate for %s"), a$formula)
    }
    if (!is.finite(D12)) { D12 <- 1e-8; D12_src <- tr("default value") }
    su <- muffle(.ksu_pkg("sfe_scaleup")(a$lab, a$target, criterion = a$criterion, temp = a$temp, pres = a$pres,
      etoh_frac = a$etoh, curve = a$curve, pump_max = if (is.finite(a$pump)) a$pump else NULL,
      target_time = if (is.finite(a$ttime)) a$ttime else NULL, D12 = D12, mt_method = a$mt_method,
      sphericity = a$sphericity, direction = a$direction))
    sm <- su$summary
    # Mass transfer, lab vs plant (chosen criterion), all correlations
    meths <- c("tan_liou", "wakao_kaguei", "puiggene", "king", "wilson_geankoplis", if (is.finite(a$solubility)) "mixed")
    mtc <- function(i) muffle(.ksu_pkg("mt_correlation")(a$temp, a$pres, dp = a$lab$dp, D12 = D12,
      u = sm$u_mm_s[i] / 1000, porosity = sm$porosity[i], method = meths, etoh_frac = a$etoh,
      solubility = if (is.finite(a$solubility)) a$solubility else NULL))
    ich <- which(sm$chosen)[1]
    mt <- tryCatch({
      ml <- mtc(1); mp <- mtc(ich)
      data.frame(method = ml$method, reference = ml$reference, kf_lab = ml$kf, kf_plant = mp$kf,
                 kf_ratio = mp$kf / ml$kf, Re_lab = ml$Re, Re_plant = mp$Re, Sc = ml$Sc, Sh_lab = ml$Sh,
                 Sh_plant = mp$Sh, Re_ok_lab = ml$Re_ok, Re_ok_plant = mp$Re_ok, stringsAsFactors = FALSE)
    }, error = function(e) { wl <<- c(wl, paste(tr("Mass-transfer correlations failed:"), conditionMessage(e))); NULL })
    list(su = su, mt = mt, D12 = D12, D12_src = D12_src, args = a,
         extra_warnings = setdiff(unique(wl), su$warnings), stamp = Sys.time())
  }

  observeEvent(input$calculate, {
    a <- tryCatch(build_args(), error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = 8); NULL })
    if (is.null(a)) return()
    res <- withProgress(message = tr("Computing scale-up..."), value = 0.3, {
      tryCatch(run_scaleup(a), error = function(e) {
        showNotification(paste(tr("Calculation failed:"), conditionMessage(e)), type = "error", duration = 10); NULL })
    })
    rv$res <- res
    if (!is.null(res)) updateTabsetPanel(session, "results_tabs", selected = "summary")
  })

  # ---- Derived data -------------------------------------------------------------------------------------
  chosen_row <- function(r) { sm <- r$su$summary; sm[which(sm$chosen)[1], , drop = FALSE] }
  pump_limited <- function(r) { ch <- chosen_row(r); isFALSE(ch$pump_ok) && is.finite(r$args$pump) }

  # Transposed summary: rows = quantities, columns = Lab / S/F / Residence / Velocity (formatted strings)
  summary_df <- function(r) {
    sm <- r$su$summary
    rows <- list(
      c("n_vessels", tr("Number of vessels")), c("V_L", tr("Vessel volume (L)")), c("D_m", tr("Inner diameter (m)")),
      c("H_m", tr("Vessel height (m)")), c("L_bed_m", tr("Bed length (m)")), c("HD", tr("Bed H/D")),
      c("mass_kg", tr("Load per vessel (kg)")), c("bed_density", tr("Bed density (kg/m³)")),
      c("porosity", tr("Bed porosity")), c("flow_kg_h", tr("CO₂ flow per vessel (kg/h)")),
      c("flow_total_kg_h", tr("Total CO₂ flow (kg/h)")), c("etoh_kg_h", tr("Ethanol flow, total (kg/h)")),
      c("u_mm_s", tr("Superficial velocity (mm/s)")), c("tau_min", tr("Solvent residence time (min)")),
      c("sf_rate_h", tr("Specific solvent rate (kg/kg/h)")), c("time_min", tr("Time to reach lab S/F (min)")),
      c("sf_end", tr("S/F reached (kg/kg)")), c("sf_at_lab_time", tr("S/F at lab time (kg/kg)")),
      c("Re", tr("Reynolds number")), c("kf_m_s", tr("kf (m/s)")), c("HD_ratio", tr("H/D ratio vs lab")),
      c("u_ratio", tr("Velocity ratio vs lab")), c("kf_ratio", tr("kf ratio vs lab")),
      c("flow_ratio", tr("Total flow ratio vs lab")), c("pump_ok", tr("Pump sufficient")),
      c("time_at_pump_min", tr("Time at max. pump flow (min)")))
    # Total porosity (from the solid density; it sets the residence time): shown only when it is known
    if ("porosity_total" %in% names(sm) && any(is.finite(sm$porosity_total)))
      rows <- append(rows, list(c("porosity_total", tr("Total porosity (bed + particle pores)"))), after = 9)
    # Bed hydraulics (per vessel; pressures in the displayed unit). Older results without these columns skip them.
    if ("dP_bar" %in% names(sm)) {
      up <- identical(r$args$direction, "up")
      rows <- c(rows, list(
        c("dP_bar", kin_u_relabel(tr("Pressure drop (bar)")), "P"),
        c("dPdL_bar_m", if (kin_u_is_default()) tr("Pressure gradient (bar/m)") else paste0(tr("Pressure gradient"), " (", u_lab("P"), "/m)"), "P"),
        c("drho_pct", tr("Density drop across the bed (%)")),
        c("lift_ratio", if (up) tr("Drag / bed weight (lift at 1)") else tr("Drag / bed weight (compaction load)"))),
        if (up) list(c("flow_lift_kg_h", tr("Bed-lift flow per vessel (kg/h)"))))
    }
    cols <- vapply(seq_len(nrow(sm)), function(i) crit_label(sm$criterion[i]), "")
    out <- data.frame(q = vapply(rows, `[`, "", 2), stringsAsFactors = FALSE)
    for (i in seq_len(nrow(sm))) {
      out[[cols[i]]] <- vapply(rows, function(rw) {
        v <- sm[[rw[1]]][i]
        if (length(rw) > 2 && identical(rw[3], "P")) v <- u_out(v, "P")
        if (rw[1] == "pump_ok") { if (is.na(v)) "—" else if (isTRUE(v)) tr("Yes") else tr("No") } else .ksu_fmt(v)
      }, "")
    }
    names(out)[1] <- tr("Quantity")
    out
  }
  chosen_col <- function(r) crit_label(r$su$criterion)

  curve_long <- function(r) {
    cv <- r$su$curve; if (is.null(cv)) return(NULL)
    d <- rbind(data.frame(time = cv$time_lab_min, yield = cv$yield, series = tr("Laboratory")),
               data.frame(time = cv$time_ind_min, yield = cv$yield, series = tr("Plant: S/F-controlled")),
               data.frame(time = cv$time_ind_diff_min, yield = cv$yield, series = tr("Plant: diffusion-controlled")))
    if ("time_ind_pump_min" %in% names(cv))
      d <- rbind(d, data.frame(time = cv$time_ind_pump_min, yield = cv$yield, series = tr("Plant: at max. pump flow")))
    d$series <- factor(d$series, levels = unique(d$series))
    d
  }
  curve_plot <- function(r) {
    d <- curve_long(r); if (is.null(d)) return(NULL)
    pal <- c("#424242", "#1565c0", "#2e7d32", "#c62828")[seq_along(levels(d$series))]
    names(pal) <- levels(d$series)
    ggplot(d, aes(x = .data$time, y = .data$yield, colour = .data$series)) +
      geom_line(linewidth = 0.9) + geom_point(size = 1.8) +
      scale_colour_manual(values = pal) +
      labs(x = tr("Extraction time (min)"), y = tr("Yield (%)"), colour = NULL,
           title = sprintf(tr("Scaled extraction curve (%s)"), crit_label(r$su$criterion))) +
      theme_bw() + theme(legend.position = "bottom")
  }

  # Industrial curve for Cost Analysis: whole-minute grid, yield interpolated on the time column in use.
  com_curve <- function(r) {
    cv <- r$su$curve; if (is.null(cv)) return(NULL)
    tcol <- if (pump_limited(r) && "time_ind_pump_min" %in% names(cv)) cv$time_ind_pump_min else cv$time_ind_min
    ok <- is.finite(tcol) & is.finite(cv$yield)
    tcol <- tcol[ok]; y <- cv$yield[ok]
    if (length(unique(tcol)) < 2 || max(tcol) <= 0) return(NULL)
    tt <- kin_curve_time_grid(max(tcol))
    yy <- stats::approx(tcol, y, xout = tt, rule = 2, ties = "ordered")$y
    data.frame(time_min = tt, yield_pct = yy)
  }

  # ---- Outputs ------------------------------------------------------------------------------------------
  kpi_list <- function(r) {
    ch <- chosen_row(r)
    pl <- pump_limited(r)
    k <- list(
      list(label = tr("CO₂ flow (kg/h)"), value = .ksu_fmt(ch$flow_total_kg_h), color = if (pl) "#c62828" else "#1565c0"),
      list(label = tr("Time (min)"), value = .ksu_fmt(ch$time_min), color = "#2e7d32"),
      list(label = tr("S/F (kg/kg)"), value = .ksu_fmt(ch$sf_end), color = "#6a1b9a"),
      list(label = tr("u / u lab"), value = .ksu_fmt(ch$u_ratio, 3),
           color = if (ch$u_ratio > 2 || ch$u_ratio < 0.5) "#f9a825" else "#2e7d32"))
    if (pl) k <- c(k, list(list(label = tr("Time at pump max. (min)"), value = .ksu_fmt(ch$time_at_pump_min), color = "#c62828")))
    if (isTRUE(is.finite(ch$dP_bar))) {
      lr <- ch$lift_ratio; up <- identical(r$args$direction, "up")
      bad <- (isTRUE(lr >= 1)) || isTRUE(ch$drho_pct >= 1)
      near <- up && isTRUE(lr >= 0.8)
      k <- c(k, list(list(label = kin_u_relabel(tr("Pressure drop (bar)")), value = .ksu_fmt(u_out(ch$dP_bar, "P"), 3),
                          color = if (bad) "#c62828" else if (near) "#f9a825" else "#00838f")))
    }
    k
  }
  output$kpi_ui <- renderUI({
    r <- rv$res; req(r)
    ks <- kpi_list(r)
    div(style = "display: flex; gap: 8px; flex-wrap: wrap; margin: 8px 0 12px 0;",
      tags$div(style = "width: 100%; font-weight: bold; color: #555;",
               paste0(tr("Chosen criterion"), ": ", crit_label(r$su$criterion))),
      lapply(ks, function(k) div(style = paste0("flex: 1 1 120px; background:", k$color,
                                                 "; color: white; border-radius: 4px; padding: 8px 10px;"),
        div(style = "font-size: 20px; font-weight: bold;", k$value),
        div(style = "font-size: 12px;", k$label))))
  })
  warn_lines <- function(r) {
    sm <- r$su$summary
    pw <- character(0)
    for (i in which(sm$scale == "industrial" & !sm$chosen)) if (isFALSE(sm$pump_ok[i]))
      pw <- c(pw, sprintf(tr("%s: the required CO₂ flow (%s kg/h) exceeds the pump capacity."),
                          crit_label(sm$criterion[i]), .ksu_fmt(sm$flow_total_kg_h[i])))
    unique(c(r$su$warnings, pw, r$extra_warnings))
  }
  output$warnings_ui <- renderUI({
    r <- rv$res; req(r)
    w <- warn_lines(r)
    tagList(
      if (length(w)) div(class = "alert alert-warning", style = "padding: 8px 12px;",
        tags$strong(icon("triangle-exclamation"), " ", tr("Warnings")),
        tags$ul(style = "margin: 4px 0 0 0; padding-left: 18px;", lapply(w, tags$li)))
      else div(class = "alert alert-success", style = "padding: 8px 12px;", icon("check"), " ", tr("No scale-up warnings for the chosen criterion.")),
      if (length(r$su$notes)) div(class = "text-muted", style = "font-size: 12px; margin-bottom: 8px;",
        tags$strong(tr("Notes")), tags$ul(style = "padding-left: 18px; margin: 2px 0;", lapply(r$su$notes, tags$li))))
  })
  output$summary_table <- DT::renderDataTable({
    r <- rv$res; req(r)
    df <- summary_df(r)
    DT::datatable(df, rownames = FALSE, selection = "none",
                  options = list(dom = "t", pageLength = 50, ordering = FALSE, language = tablang(), scrollX = TRUE)) |>
      DT::formatStyle(chosen_col(r), backgroundColor = "#d4edda", fontWeight = "bold")
  })

  output$curve_info <- renderUI({
    r <- rv$res; req(r)
    if (is.null(r$su$curve))
      return(div(class = "alert alert-info", style = "padding: 8px 12px;",
                 tr("No laboratory curve was given: add one in the input panel to see the scaled curve.")))
    tags$p(class = "text-muted", style = "font-size: 12px;",
      tr("S/F-controlled: same yield at the same solvent-to-feed ratio (solubility / external transfer control). Diffusion-controlled: same yield at the same time (internal diffusion control). The real plant curve lies between the two limits."))
  })
  output$curve_plot <- renderPlotly({
    r <- rv$res; req(r); p <- curve_plot(r); req(p)
    quiet_ggplotly(p) |> plotly::layout(legend = list(orientation = "h", y = -0.2))
  })
  observe(shinyjs::toggleState("send_to_com", condition = !is.null(rv$res) && !is.null(rv$res$su$curve)))

  build_payload <- function(r) {
    cc <- com_curve(r); if (is.null(cc)) return(NULL)
    ch <- chosen_row(r); a <- r$args
    nv <- ch$n_vessels
    flow_v <- if (pump_limited(r)) a$pump / nv else ch$flow_kg_h       # kg/h CO2 per vessel actually run
    lbl <- sprintf(ufmt(tr("Scale-up (%s): %s bar / %s °C")), crit_label(r$su$criterion), kin_fmt_num(u_out(a$pres, "P")),
                   kin_fmt_num(u_out(a$temp, "T")))   # label in the displayed units; meta stays bar / degC
    kin_curve_payload(cc, source = "scaleup", model = "scaleup", label = lbl,
      meta = list(pres = a$pres, temp = a$temp, mass_in = ch$mass_kg * 1000, flow = flow_v * 1000 / 60,
                  moisture = NA_real_, comode = "sfe", n_vessels = nv))
  }
  observeEvent(input$send_to_com, {
    r <- rv$res; req(r)
    pl <- tryCatch(build_payload(r), error = function(e) NULL)
    if (is.null(pl) || is.null(xfer)) { showNotification(tr("No industrial curve to send: add a laboratory curve and calculate first."), type = "warning"); return() }
    xfer$kinetic_curve <- pl
    if (is.function(session$userData$goto_tab)) session$userData$goto_tab("com_analysis")
    showNotification(tr("Industrial curve sent to Cost Analysis."), type = "message")
  })

  output$fluid_table <- DT::renderDataTable({
    r <- rv$res; req(r)
    fl <- r$su$fluid
    df <- data.frame(
      p = c(kin_u_relabel(tr("Temperature (°C)")), kin_u_relabel(tr("Pressure (bar)")), tr("Ethanol mass fraction"), tr("CO₂ density (kg/m³)"),
            tr("Solvent density (kg/m³)"), tr("Solvent viscosity (µPa·s)"), tr("Kinematic viscosity (m²/s)"),
            tr("Diffusivity D12 (m²/s)")),
      v = c(.ksu_fmt(u_out(fl$temp, "T")), .ksu_fmt(u_out(fl$pres, "P")), .ksu_fmt(fl$etoh_frac), .ksu_fmt(fl$rho_co2), .ksu_fmt(fl$rho),
            .ksu_fmt(fl$mu * 1e6), .ksu_fmt(fl$nu), paste0(.ksu_fmt(r$D12), " (", r$D12_src, ")")),
      stringsAsFactors = FALSE)
    names(df) <- c(tr("Property"), tr("Value"))
    DT::datatable(df, rownames = FALSE, selection = "none",
                  options = list(dom = "t", pageLength = 50, ordering = FALSE, language = tablang()))
  })
  mt_df <- function(r) {
    mt <- r$mt; if (is.null(mt)) return(NULL)
    ok <- function(v) ifelse(is.na(v), "—", ifelse(v, tr("Yes"), tr("No")))
    df <- data.frame(mt$reference, .ksu_fmt(mt$kf_lab), .ksu_fmt(mt$kf_plant), .ksu_fmt(mt$kf_ratio, 3),
                     .ksu_fmt(mt$Re_lab), .ksu_fmt(mt$Re_plant), .ksu_fmt(mt$Sc), .ksu_fmt(mt$Sh_lab), .ksu_fmt(mt$Sh_plant),
                     ok(mt$Re_ok_lab), ok(mt$Re_ok_plant), stringsAsFactors = FALSE)
    names(df) <- c(tr("Correlation"), tr("kf lab (m/s)"), tr("kf plant (m/s)"), tr("kf ratio"), tr("Re lab"), tr("Re plant"),
                   "Sc", tr("Sh lab"), tr("Sh plant"), tr("Re in range (lab)"), tr("Re in range (plant)"))
    df
  }
  output$mt_info <- renderUI({
    r <- rv$res; req(r)
    tags$p(class = "text-muted", style = "font-size: 12px;",
      sprintf(tr("Plant values for the chosen criterion (%s). The correlations often disagree by up to an order of magnitude: compare the kf ratios rather than absolute values."),
              crit_label(r$su$criterion)))
  })
  output$mt_table <- DT::renderDataTable({
    r <- rv$res; req(r); df <- mt_df(r); req(df)
    DT::datatable(df, rownames = FALSE, selection = "none",
                  options = list(dom = "t", pageLength = 50, ordering = FALSE, language = tablang(), scrollX = TRUE))
  })

  # ---- Export -------------------------------------------------------------------------------------------
  setup_kv <- function(r) {
    a <- r$args; lb <- a$lab; tg <- a$target
    kv <- function(l, v) if (length(v) && !is.null(v) && is.finite(suppressWarnings(as.numeric(v)))) list(label = l, value = .ksu_fmt(v)) else NULL
    Filter(Negate(is.null), list(
      list(label = tr("Scale-up criterion"), value = crit_label(a$criterion)),
      kv(kin_u_relabel(tr("Pressure (bar)")), u_out(a$pres, "P")), kv(kin_u_relabel(tr("Temperature (°C)")), u_out(a$temp, "T")),
      kv(tr("Ethanol co-solvent (% w/w)"), a$etoh * 100),
      kv(paste(tr("Laboratory"), "-", tr("Vessel volume (L)")), lb$V), kv(paste(tr("Laboratory"), "-", tr("Inner diameter (m)")), lb$D),
      kv(paste(tr("Laboratory"), "-", tr("Vessel height (m)")), lb$H), kv(paste(tr("Laboratory"), "-", tr("Loaded mass (kg)")), lb$mass),
      kv(paste(tr("Laboratory"), "-", tr("Particle size (mm)")), lb$dp * 1000),
      kv(paste(tr("Laboratory"), "-", tr("Bed density (kg/m³)")), lb$bed_density),
      kv(paste(tr("Laboratory"), "-", tr("Bed porosity")), lb$porosity),
      kv(paste(tr("Laboratory"), "-", tr("Particle density (kg/m³)")), lb$particle_density),
      kv(paste(tr("Laboratory"), "-", tr("Solid density (kg/m³)")), lb$solid_density),
      kv(paste(tr("Laboratory"), "-", "CO₂ (kg/h)"), lb$flow),
      kv(paste(tr("Laboratory"), "-", tr("Extraction time (min)")), lb$time),
      kv(paste(tr("Plant"), "-", tr("Vessel volume (L)")), tg$V), kv(paste(tr("Plant"), "-", tr("Inner diameter (m)")), tg$D),
      kv(paste(tr("Plant"), "-", tr("Vessel height (m)")), tg$H), kv(paste(tr("Plant"), "-", tr("Number of vessels")), tg$n_vessels),
      kv(tr("Max. pump capacity (kg/h)"), a$pump),
      kv(tr("Particle sphericity"), a$sphericity),
      if (!is.null(a$direction)) list(label = tr("Flow direction"), value = if (identical(a$direction, "up")) tr("Upflow") else tr("Downflow")),
      list(label = tr("Diffusivity D12 (m²/s)"), value = paste0(.ksu_fmt(r$D12), " (", r$D12_src, ")"))))
  }
  curve_export_df <- function(r) {
    cv <- r$su$curve; if (is.null(cv)) return(NULL)
    r4 <- function(v) signif(v, 4)
    df <- data.frame(r4(cv$time_lab_min), r4(cv$yield), r4(cv$sf), r4(cv$time_ind_min), r4(cv$time_ind_diff_min))
    nm <- c(tr("Lab time (min)"), tr("Yield (%)"), tr("S/F (kg/kg)"), tr("Plant time, S/F-controlled (min)"),
            tr("Plant time, diffusion-controlled (min)"))
    if ("time_ind_pump_min" %in% names(cv)) { df <- cbind(df, r4(cv$time_ind_pump_min)); nm <- c(nm, tr("Plant time at max. pump flow (min)")) }
    names(df) <- nm
    df
  }
  # The module's PDF report (Export > PDF and the combined project report)
  write_pdf_report <- function(file, r) {
    logo <- if (file.exists("www/altraflora-15-min.png")) "www/altraflora-15-min.png" else NULL
    ver  <- tryCatch(paste0("supeRcrit v", as.character(utils::packageVersion("supeRcrit"))), error = function(e) "supeRcrit")
    sdf <- summary_df(r)
    fill <- matrix("", nrow(sdf), ncol(sdf)); fill[, which(names(sdf) == chosen_col(r))] <- "#d4edda"
    w <- warn_lines(r)
    secs <- list(list(title = tr("Scale-up summary"), kpis = kpi_list(r), table = sdf,
                      table_title = tr("All criteria"), body_size = 8.5, cell_fill = fill))
    if (length(w) || length(r$su$notes))
      secs <- c(secs, list(list(title = tr("Warnings and notes"),
        paragraph = paste(c(paste0("• ", w), paste0("– ", r$su$notes)), collapse = "\n"))))
    p <- curve_plot(r)
    if (!is.null(p)) secs <- c(secs, list(list(title = tr("Scaled extraction curve"),
      plots = list(list(plot = p, title = NULL, height = 3.6)), table = curve_export_df(r), digits = 4, body_size = 8.5)))
    fl <- r$su$fluid
    secs <- c(secs, list(list(title = tr("Fluid & mass transfer"),
      context = list(list(label = tr("Solvent density (kg/m³)"), value = .ksu_fmt(fl$rho)),
                     list(label = tr("Solvent viscosity (µPa·s)"), value = .ksu_fmt(fl$mu * 1e6)),
                     list(label = tr("Diffusivity D12 (m²/s)"), value = .ksu_fmt(r$D12))),
      table = mt_df(r), table_title = tr("External mass transfer: laboratory vs plant"), body_size = 7.5)))
    export <- list(title = tr("SFE Scale-up — Report"),
      intro = sprintf(tr("Laboratory-to-plant scale-up of a supercritical CO₂ extraction (%s)."), crit_label(r$su$criterion)),
      setup = setup_kv(r), sections = secs)
    build_module_pdf_report(export, i18n_r(), file, company = ver, logo = logo)
  }
  output$export_pdf <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_kin_scaleup_report"), ".pdf"),
    content = function(file) {
      r <- rv$res; req(r)
      pid <- showNotification(tr("Preparing export..."), type = "message", duration = NULL); on.exit(removeNotification(pid), add = TRUE)
      tryCatch(write_pdf_report(file, r),
               error = function(e) showNotification(paste(tr("Export failed:"), conditionMessage(e)), type = "error", duration = 8))
    })
  if (exists("register_report"))
    register_report(session, id = "kin_scaleup", title = i18n$t("Scale-up"),
                    fn = function(file) isolate(write_pdf_report(file, rv$res)),
                    available = function() isolate(!is.null(rv$res)))
  output$export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_kin_scaleup_results"), ".csv"),
    content = function(file) {
      r <- rv$res; req(r)
      con <- file(file, "wb"); on.exit(close(con), add = TRUE); writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
      wblock <- function(title, df) { if (is.null(df) || !nrow(df)) return(invisible())
        writeBin(charToRaw(enc2utf8(paste0('"', gsub('"', '""', title), '"\r\n'))), con)
        tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
        utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
        writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con); writeBin(charToRaw("\r\n"), con) }
      st <- setup_kv(r)
      wblock(tr("Setup"), data.frame(a = vapply(st, `[[`, "", "label"), b = vapply(st, function(k) as.character(k$value), ""),
                                     stringsAsFactors = FALSE) |> stats::setNames(c(tr("Parameter"), tr("Value"))))
      wblock(tr("Scale-up summary"), summary_df(r))
      w <- warn_lines(r)
      if (length(w)) wblock(tr("Warnings"), stats::setNames(data.frame(w, stringsAsFactors = FALSE), tr("Warnings")))
      wblock(tr("Scaled extraction curve"), curve_export_df(r))
      cc <- tryCatch(com_curve(r), error = function(e) NULL)
      if (!is.null(cc)) wblock(tr("Industrial curve (as sent to Cost Analysis)"),
                               stats::setNames(cc, c(tr("Time (min)"), tr("Yield (%)"))))
      wblock(tr("External mass transfer: laboratory vs plant"), mt_df(r))
    }, contentType = "text/csv")

  # ---- Project files ------------------------------------------------------------------------------------
  if (exists("register_project_hook")) {
    register_project_hook(session, "kin_scaleup",
      get = function() list(units = isolate(units_pref(session)), curve = isolate(rv$curve), curve_src = isolate(rv$curve_src)),
      set = function(x) { if (is.list(x)) set_curve(x$curve, src = x$curve_src) })
  }
}
