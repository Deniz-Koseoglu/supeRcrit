# Kinetic Auxiliary Tools Server Module
# Unified density calculator: substance picker drives the inputs, ranges and
# units; one Calculate button dispatches to bendens / etoh_dens / h2o_dens.
kinetic_aux_tool_server <- function(input, output, session, defaults, i18n, tablang) {



  ns <- session$ns
  i18n_r <- reactive({
    i18n
  })

  # =========================================================================
  # Substance metadata (single source of truth for ranges).
  # Ranges from documented valid ranges of bendens (CO2 Bender EoS),
  # h2o_dens (IAPWS-95 subcritical), and etoh_dens (Poling et al. + Linear
  # Blend Rule). Ethanol temp upper bound 240 degC is below the critical
  # temperature (~241 degC) where the Poling correlation becomes ill-defined.
  # =========================================================================
  substance_meta <- list(
    co2 = list(
      pres = list(min = 1, max = 1000, default = 300),
      temp = list(min = -50, max = 300, default = 45)
    ),
    etoh = list(
      pres = list(min = 1, max = 1000, default = 300),  # only used when CO2 fraction > 0
      temp = list(min = 0, max = 240, default = 55)
    ),
    h2o = list(
      pres = list(min = 1, max = 220, default = 40),
      temp = list(min = 0, max = 374, default = 200)
    )
  )

  # =========================================================================
  # Display units (pressure / temperature). substance_meta, the package calls
  # and the water-properties table stay in bar / degC; the inputs, range
  # badges, messages and outputs show the preferred units (utils/units.R;
  # kin_u_* helpers in utils/kinetic_helpers.R).
  # =========================================================================
  ust <- kin_u_tracker()
  uin <- function(id, q) kin_u_read(ust, id, q, input[[id]])
  # Displayed number for a range limit / caption (unchanged at the default units)
  uo <- function(x, q) if (kin_u_is_default()) x else signif(u_out(x, q), 4)

  # Track whether pressure is in active use by the current calculator.
  pres_used <- reactive({
    sub <- input$substance %||% "co2"
    co2f <- input$co2_frac %||% 0
    if (sub != "etoh") return(TRUE)
    isTRUE(co2f > 0)
  })

  # CO2 fraction only used by the Ethanol calculator.
  co2_frac_used <- reactive({
    (input$substance %||% "co2") == "etoh"
  })

  # =========================================================================
  # Dynamic UI
  # =========================================================================

  output$substance_ui <- renderUI({
    selectInput(
      ns("substance"),
      tags$span(i18n_r()$t("Substance"),
        input_help(i18n_r()$t("Pick the substance whose density you want to calculate: CO\u2082 (Bender EoS), Ethanol (Poling et al. with Linear Blend Rule for CO\u2082 mixtures), or Water (IAPWS-95)."),
                   title = i18n_r()$t("Substance"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(
        c("co2", "etoh", "h2o"),
        c(i18n_r()$t("CO\u2082"),
          i18n_r()$t("Ethanol"),
          i18n_r()$t("Water"))
      ),
      selected = isolate(input$substance) %||% "co2"
    )
  })
  outputOptions(output, "substance_ui", suspendWhenHidden = FALSE)

  # Output units: compact selectInput so it lines up with the radio.
  output$units_ui <- renderUI({
    selectInput(
      ns("units"),
      tags$span(i18n_r()$t("Output Units"),
        input_help(i18n_r()$t("Output units for all three calculators. Choose g/L or g/mL."),
                   title = i18n_r()$t("Output Units"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(c("g/L", "g/mL"),
                         c(i18n_r()$t("g/L"), i18n_r()$t("g/mL"))),
      selected = isolate(input$units) %||% "g/L"
    )
  })
  outputOptions(output, "units_ui", suspendWhenHidden = FALSE)

  # CO2 density Equation of State selector (server-rendered so the Bender /
  # Span-Wagner choice labels are translated). Shown only for CO2.
  output$eos_ui <- renderUI({
    selectInput(
      ns("eos"),
      tags$span(i18n_r()$t("CO2 EoS"),
        input_help(i18n_r()$t("Equation of state used to compute CO2 density. Bender is fast and accurate over a wide range; Span-Wagner is the IUPAC/NIST reference equation, more accurate near the critical point."),
                   title = i18n_r()$t("Equation of State"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(c("bender", "spanwagner"),
                         c(i18n_r()$t("Bender"), i18n_r()$t("Span-Wagner"))),
      selected = isolate(input$eos) %||% "bender"
    )
  })
  outputOptions(output, "eos_ui", suspendWhenHidden = FALSE)

  # Pressure: numericInput with range badge in label. Rendered with the
  # disabled attribute baked in for the initial state on substance change;
  # the shinyjs observer below handles flips during slider/numeric changes.
  output$pres_ui <- renderUI({
    req(input$substance)
    rng <- substance_meta[[input$substance]]$pres
    cur <- isolate(kin_u_read(ust, "pres", "P", input$pres))   # bar
    if (is.null(cur) || is.na(cur) || cur < rng$min || cur > rng$max) cur <- rng$default
    is_used <- isolate(pres_used())

    pres_input <- numericInput(
      ns("pres"), label = NULL, value = kin_u_record(ust, "pres", "P", cur),
      min = uo(rng$min, "P"), max = uo(rng$max, "P"), step = 1
    )
    if (!is_used) pres_input <- shinyjs::disabled(pres_input)

    tags$div(
      tags$label(
        kin_u_relabel(i18n_r()$t("Pressure (bar)")),
        input_help(i18n_r()$t("Set the pressure in bar. The valid range adapts to the selected substance. Pressure is not used for pure ethanol, but is needed when a CO\u2082 fraction is set so the CO\u2082 density can be computed for the Linear Blend Rule."),
                   title = i18n_r()$t("Pressure"), buttonLabel = i18n_r()$t("OK")),
        class = "control-label",
        style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
        tags$span(
          paste0(uo(rng$min, "P"), "\u2013", uo(rng$max, "P")),
          style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;",
          title = paste0(i18n_r()$t("Valid range:"), " ", uo(rng$min, "P"), "\u2013", uo(rng$max, "P"), " ",
                         if (kin_u_is_default()) i18n_r()$t("bar") else u_lab("P"))
        )
      ),
      pres_input
    )
  })
  outputOptions(output, "pres_ui", suspendWhenHidden = FALSE)

  # Temperature: numericInput with range badge.
  output$temp_ui <- renderUI({
    req(input$substance)
    rng <- substance_meta[[input$substance]]$temp
    cur <- isolate(kin_u_read(ust, "temp", "T", input$temp))   # degC
    if (is.null(cur) || is.na(cur) || cur < rng$min || cur > rng$max) cur <- rng$default

    tags$div(
      tags$label(
        kin_u_relabel(i18n_r()$t("Temperature (\u00b0C)")),
        input_help(i18n_r()$t("Set the temperature in degrees Celsius. The valid range adapts to the selected substance."),
                   title = i18n_r()$t("Temperature"), buttonLabel = i18n_r()$t("OK")),
        class = "control-label",
        style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
        tags$span(
          paste0(uo(rng$min, "T"), "\u2013", uo(rng$max, "T")),
          style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;",
          title = paste0(i18n_r()$t("Valid range:"), " ", uo(rng$min, "T"), "\u2013", uo(rng$max, "T"), " ", u_lab("T"))
        )
      ),
      numericInput(ns("temp"), label = NULL, value = kin_u_record(ust, "temp", "T", cur),
                   min = uo(rng$min, "T"), max = uo(rng$max, "T"), step = 1)
    )
  })
  outputOptions(output, "temp_ui", suspendWhenHidden = FALSE)

  # CO2 volume fraction: numericInput (was slider) with range badge and
  # auto-correct observer (see below). 0-0.99 is the validated range.
  output$co2_frac_ui <- renderUI({
    cur <- isolate(input$co2_frac)
    if (is.null(cur) || is.na(cur)) cur <- 0
    is_used <- isolate(co2_frac_used())

    co2_frac_input <- numericInput(
      ns("co2_frac"), label = NULL, value = cur,
      min = 0, max = 0.99, step = 0.01
    )
    if (!is_used) co2_frac_input <- shinyjs::disabled(co2_frac_input)

    tags$div(
      tags$label(
        i18n_r()$t("CO\u2082 Volume Fraction"),
        input_help(i18n_r()$t("When Ethanol is selected, this field sets the CO\u2082 volume fraction (0\u20130.99). Leave at 0 for pure ethanol; any value above 0 triggers the Linear Blend Rule mixture calculation."),
                   title = i18n_r()$t("CO\u2082 Volume Fraction"), buttonLabel = i18n_r()$t("OK")),
        class = "control-label",
        style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
        tags$span(
          "0\u20130.99",
          style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;",
          title = paste0(i18n_r()$t("Valid range:"), " 0\u20130.99")
        )
      ),
      co2_frac_input
    )
  })
  outputOptions(output, "co2_frac_ui", suspendWhenHidden = FALSE)

  # =========================================================================
  # Enable/disable Pressure based on whether the active calculator uses it.
  # =========================================================================
  observe({
    if (pres_used()) {
      shinyjs::enable("pres")
    } else {
      shinyjs::disable("pres")
    }
  })

  # CO2 Volume Fraction is enabled only when Ethanol is selected.
  observe({
    if (co2_frac_used()) {
      shinyjs::enable("co2_frac")
    } else {
      shinyjs::disable("co2_frac")
    }
  })

  # =========================================================================
  # When the substance changes, snap Pressure and Temperature to the new
  # substance's defaults (each calculator has very different valid ranges)
  # and clear any stale results from the previous substance.
  # =========================================================================
  observeEvent(input$substance, {
    rng_p <- substance_meta[[input$substance]]$pres
    rng_t <- substance_meta[[input$substance]]$temp
    updateNumericInput(session, "pres", value = kin_u_record(ust, "pres", "P", rng_p$default),
                       min = uo(rng_p$min, "P"), max = uo(rng_p$max, "P"))
    updateNumericInput(session, "temp", value = kin_u_record(ust, "temp", "T", rng_t$default),
                       min = uo(rng_t$min, "T"), max = uo(rng_t$max, "T"))
    output$results <- renderUI({
      div(
        style = "text-align: center; padding: 50px; color: #888;",
        icon("chart-area", style = "font-size: 48px; margin-bottom: 15px;"),
        h4(i18n$t("Output data will appear here")),
        p(i18n$t("Select the parameters and run the calculation to see results."))
      )
    })
  }, ignoreInit = TRUE)

  # =========================================================================
  # Auto-correct observers: clamp out-of-range numeric inputs and notify.
  # =========================================================================
  observeEvent(input$pres, {
    req(isolate(input$substance), input$pres)
    rng <- substance_meta[[isolate(input$substance)]]$pres
    val <- uin("pres", "P")   # bar
    if (!is.null(val) && !is.na(val) && (val < rng$min || val > rng$max)) {
      clamped <- max(rng$min, min(rng$max, val))
      showNotification(
        sprintf("%s %s\u2013%s %s.",
                i18n$t("Pressure was adjusted to the valid range"),
                uo(rng$min, "P"), uo(rng$max, "P"), if (kin_u_is_default()) i18n$t("bar") else u_lab("P")),
        type = "warning"
      )
      kin_u_update(session, ust, "pres", "P", clamped)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$temp, {
    req(isolate(input$substance), input$temp)
    rng <- substance_meta[[isolate(input$substance)]]$temp
    val <- uin("temp", "T")   # degC
    if (!is.null(val) && !is.na(val) && (val < rng$min - 1e-9 || val > rng$max + 1e-9)) {
      clamped <- max(rng$min, min(rng$max, val))
      showNotification(
        sprintf("%s %s\u2013%s %s.",
                i18n$t("Temperature was adjusted to the valid range"),
                uo(rng$min, "T"), uo(rng$max, "T"), u_lab("T")),
        type = "warning"
      )
      kin_u_update(session, ust, "temp", "T", clamped)
    }
  }, ignoreInit = TRUE)

  # CO2 fraction auto-correct to [0, 0.99].
  observeEvent(input$co2_frac, {
    val <- input$co2_frac
    if (!is.null(val) && !is.na(val) && (val < 0 || val > 0.99)) {
      clamped <- max(0, min(0.99, val))
      showNotification(
        i18n$t("CO\u2082 volume fraction was adjusted to the valid range (0\u20130.99)."),
        type = "warning"
      )
      updateNumericInput(session, "co2_frac", value = clamped)
    }
  }, ignoreInit = TRUE)

  # =========================================================================
  # Helpers
  # =========================================================================

  # Convert density from g/L to the user-selected output unit.
  to_user_units <- function(rho_g_per_L) {
    if (is.null(rho_g_per_L) || is.na(rho_g_per_L)) return(NA_real_)
    units_sel <- input$units %||% "g/L"
    if (units_sel == "g/mL") rho_g_per_L / 1000 else rho_g_per_L
  }

  # Format a number at up to 3 dp with trailing zeroes stripped.
  fmt_num <- function(x, digits = 3) {
    if (is.null(x) || is.na(x)) return("\u2014")
    s <- formatC(round(x, digits), format = "f", digits = digits)
    if (grepl(".", s, fixed = TRUE)) s <- sub("\\.?0+$", "", s)   # strip trailing zeros only past the decimal (else "100" -> "1")
    s
  }

  # =========================================================================
  # Calculate Density
  # =========================================================================
  observeEvent(input$calc, {
    req(input$substance, input$temp, input$units)
    sub <- input$substance
    units_sel <- input$units

    withProgress(message = i18n$t("Calculating density..."), {

      if (sub == "co2") {
        req(input$pres)
        results <- tryCatch(
          co2dens(pres = uin("pres", "P"), temp = uin("temp", "T"), units = units_sel, eos = input$eos %||% "bender"),
          error = function(e) {
            showNotification(
              paste(i18n$t("Error calculating CO\u2082 density:"), e$message),
              type = "error", duration = 5
            )
            NULL
          }
        )
        if (!is.null(results)) {
          rho_val <- unname(results["rho"])
          ent_val <- unname(results["ent"])
          output$results <- renderUI({
            tagList(
              h5(tags$strong(i18n_r()$t("CO\u2082 Density Results"))),
              tags$p(
                tags$strong(
                  i18n_r()$t("Density"), " (",
                  HTML("&rho;"),
                  "):"
                ),
                " ", fmt_num(rho_val), " ", i18n_r()$t(units_sel)
              ),
              tags$p(
                tags$strong(
                  i18n_r()$t("Specific Enthalpy"), " (",
                  HTML("h<sub>spec</sub>"),
                  "):"
                ),
                " ", fmt_num(ent_val), " ", i18n_r()$t("kJ/kg")
              )
            )
          })
        }

      } else if (sub == "etoh") {
        co2f <- input$co2_frac %||% 0
        # etoh_dens internally needs CO2 density in g/L for the Linear Blend
        # Rule. If the user wants a mixture (co2_frac > 0), compute that CO2
        # density on the fly from the current P/T via the Bender EoS.
        co2_rho_g_per_L <- 0
        if (isTRUE(co2f > 0)) {
          req(input$pres)
          co2_rho_g_per_L <- tryCatch(
            unname(co2dens(pres = uin("pres", "P"), temp = uin("temp", "T"), units = "g/L", eos = input$eos %||% "bender")["rho"]),
            error = function(e) {
              showNotification(
                paste(i18n$t("Could not compute CO\u2082 density for the mixture:"), e$message),
                type = "error", duration = 5
              )
              NA_real_
            }
          )
          if (is.na(co2_rho_g_per_L)) return()
        }

        results <- tryCatch(
          etoh_dens(temp = uin("temp", "T"), co2_frac = co2f, co2_rho = co2_rho_g_per_L),
          error = function(e) {
            showNotification(
              paste(i18n$t("Error calculating ethanol density:"), e$message),
              type = "error", duration = 5
            )
            NULL
          }
        )
        if (!is.null(results)) {
          etoh_disp <- to_user_units(unname(results["etoh"]))
          mix_disp  <- to_user_units(unname(results["co2_etoh"]))
          show_mixture <- isTRUE(co2f > 0) && !is.na(mix_disp)
          # Captured here so the note keeps describing this calculation.
          co2_disp <- to_user_units(co2_rho_g_per_L)
          pres_cap <- uo(uin("pres", "P"), "P")   # caption in the displayed units
          temp_cap <- uo(uin("temp", "T"), "T")
          p_unit_cap <- if (kin_u_is_default()) NULL else u_lab("P"); t_unit_cap <- u_lab("T")
          output$results <- renderUI({
            tagList(
              h5(tags$strong(i18n_r()$t("Ethanol Density Results"))),
              tags$p(
                tags$strong(
                  i18n_r()$t("Pure Ethanol Density"), " (",
                  HTML("&rho;"),
                  "):"
                ),
                " ", fmt_num(etoh_disp), " ", i18n_r()$t(units_sel)
              ),
              if (show_mixture) {
                tagList(
                  tags$p(
                    tags$strong(
                      i18n_r()$t("CO\u2082\u2013Ethanol Mixture Density"), " (",
                      HTML("&rho;"),
                      "):"
                    ),
                    " ", fmt_num(mix_disp), " ", i18n_r()$t(units_sel)
                  ),
                  tags$p(
                    style = "font-size: 11px; color: #6c757d;",
                    sprintf(
                      "%s %s %s, %s %s.",
                      i18n_r()$t("Mixture density computed via the Linear Blend Rule using a CO\u2082 density of"),
                      fmt_num(co2_disp),
                      i18n_r()$t(units_sel),
                      i18n_r()$t("at"),
                      paste0(pres_cap, " ", p_unit_cap %||% i18n_r()$t("bar"), " / ", temp_cap, " ", t_unit_cap)
                    )
                  )
                )
              }
            )
          })
        }

      } else if (sub == "h2o") {
        req(input$pres)
        # h2o_dens validates the subcritical region itself.
        results <- tryCatch(
          h2o_dens(temp = uin("temp", "T"), pres = uin("pres", "P")),
          error = function(e) {
            showNotification(
              paste(i18n$t("Error calculating water density:"), e$message),
              type = "error", duration = 5
            )
            NULL
          }
        )
        if (!is.null(results)) {
          rho_disp <- to_user_units(unname(results))
          output$results <- renderUI({
            tagList(
              h5(tags$strong(i18n_r()$t("Water Density Results"))),
              tags$p(
                tags$strong(
                  i18n_r()$t("Water Density"), " (",
                  HTML("&rho;"),
                  "):"
                ),
                " ", fmt_num(rho_disp), " ", i18n_r()$t(units_sel)
              )
            )
          })
        }
      }
    })
  })

  # Help button: substance-specific help bundle.
  output$kinetic_aux_tool_density_HELP <- renderUI({
    sub <- input$substance %||% "co2"
    content_key <- switch(sub,
      "co2"  = "kinetic_aux_tool_co2_density_help_en",
      "etoh" = "kinetic_aux_tool_etoh_density_help_en",
      "h2o"  = "kinetic_aux_tool_h2o_density_help_en",
      "kinetic_aux_tool_co2_density_help_en"
    )
    helper(
      shiny_tag = "",
      buttonLabel = "OK",
      content = i18n_r()$t(content_key),
      type = "markdown",
      size = "l",
      style = "color:white; font-size:20px; vertical-align:middle ; margin-top: 0; margin-right: 3%;"
    )
  })

  # suspendWhenHidden for renderUI outputs (auto-added)
  outputOptions(output, "kinetic_aux_tool_density_HELP", suspendWhenHidden = FALSE)

  # =========================================================================
  # Subcritical water properties: density, permittivity, pKw, Hansen
  # parameters and the "equivalent" organic solvent over a temperature range,
  # at a fixed pressure or along the saturation curve (water_props()), plus
  # the permittivity / pKw vs T chart (water_props_plot()). Reached via :::
  # so the app also works before the NAMESPACE is regenerated (both are
  # @export-tagged in R/swe_water.R).
  # =========================================================================
  wp_state <- reactiveValues(tab = NULL, plot = NULL, P = NULL, model = NULL)

  output$wp_inputs_ui <- renderUI({
    lab <- function(txt, help) tags$span(txt, input_help(i18n_r()$t(help), title = txt, buttonLabel = i18n_r()$t("OK")))
    sat <- (isolate(input$wp_pmode) %||% "sat") == "sat"
    # values: current (as shown, in the unit they were last rendered in) or the default, in the preferred units
    sv <- function(id, q, dflt) kin_u_show(ust, id, q, isolate(input[[id]]), dflt)
    p_in <- numericInput(ns("wp_pres"), label = lab(kin_u_relabel(i18n_r()$t("Pressure (bar)")),
      "Fixed pressure for the whole temperature range (1-220 bar). The water must stay liquid: points below the saturation pressure are flagged."),
      value = sv("wp_pres", "P", 100), min = uo(1, "P"), max = uo(220, "P"), step = 5)
    if (sat) p_in <- shinyjs::disabled(p_in)
    fluidRow(
      column(2, numericInput(ns("wp_tmin"), lab(kin_u_relabel(i18n_r()$t("T min (°C)")), "Lowest temperature of the table (above 0 °C)."),
        value = sv("wp_tmin", "T", 25), min = uo(1, "T"), max = uo(373, "T"), step = 5)),
      column(2, numericInput(ns("wp_tmax"), lab(kin_u_relabel(i18n_r()$t("T max (°C)")), "Highest temperature of the table (below the critical temperature, 373.9 °C)."),
        value = sv("wp_tmax", "T", 300), min = uo(1, "T"), max = uo(373.9, "T"), step = 5)),
      column(2, numericInput(ns("wp_tstep"), lab(kin_u_relabel(i18n_r()$t("Step (°C)")), "Temperature step of the table."),
        value = sv("wp_tstep", "dT", 25), min = uo(0.5, "dT"), max = uo(100, "dT"), step = 5)),
      column(2, radioButtons(ns("wp_pmode"), lab(i18n_r()$t("Pressure"), "Saturation: the liquid at its own vapour pressure (at least 1 atm). Fixed: one pressure for all temperatures."),
        choices = stats::setNames(c("sat", "fixed"), c(i18n_r()$t("Saturation"), i18n_r()$t("Fixed"))),
        selected = isolate(input$wp_pmode) %||% "sat", inline = TRUE)),
      column(2, p_in),
      column(2, div(class = "form-group", style = "margin-top: 25px;",
        actionButton(ns("wp_calc"), i18n_r()$t("Calculate Properties"), icon = icon("calculator"),
          class = "btn btn-primary btn-block", style = "color: white !important;")))
    )
  })
  outputOptions(output, "wp_inputs_ui", suspendWhenHidden = FALSE)
  observeEvent(input$wp_pmode, {
    if (identical(input$wp_pmode, "fixed")) shinyjs::enable("wp_pres") else shinyjs::disable("wp_pres")
  }, ignoreInit = TRUE)

  output$wp_has_results <- reactive({ !is.null(wp_state$tab) })
  outputOptions(output, "wp_has_results", suspendWhenHidden = FALSE)

  # translated status for water_props()$flag
  .wp_status <- function(flag) vapply(flag, function(f) {
    if (identical(f, "ok")) i18n_r()$t("liquid")
    else if (grepl("^T outside", f)) i18n_r()$t("not liquid (temperature)")
    else if (grepl("critical pressure", f)) i18n_r()$t("above the critical pressure")
    else if (grepl("saturation", f)) i18n_r()$t("steam (below saturation pressure)")
    else if (grepl("density failed", f)) i18n_r()$t("too close to the critical point")
    else f
  }, character(1), USE.NAMES = FALSE)
  .wp_solvent <- function(s) {
    lab <- c(water = "Water", glycerol = "Glycerol", DMSO = "DMSO", `ethylene glycol` = "Ethylene glycol",
             acetonitrile = "Acetonitrile", methanol = "Methanol", ethanol = "Ethanol", acetone = "Acetone",
             `1-propanol` = "1-Propanol", `2-propanol` = "2-Propanol", `1-butanol` = "1-Butanol",
             dichloromethane = "Dichloromethane", tetrahydrofuran = "Tetrahydrofuran", `acetic acid` = "Acetic acid",
             `ethyl acetate` = "Ethyl acetate", chloroform = "Chloroform", `diethyl ether` = "Diethyl ether",
             toluene = "Toluene", `n-hexane` = "n-Hexane")
    vapply(s, function(x) if (is.na(x)) "" else if (x %in% names(lab)) i18n_r()$t(lab[[x]]) else x, character(1), USE.NAMES = FALSE)
  }
  # Translate the English labels baked into water_props_plot() (facet strips, axis, title, subtitle).
  .wp_translate_plot <- function(p, P) {
    lv_en <- c("Relative permittivity (dielectric constant)", "Ionic product, pKw")
    lv_tr <- c(i18n_r()$t("Relative permittivity (dielectric constant)"), i18n_r()$t("Ionic product, pKw"))
    relab <- function(df) { if (is.data.frame(df) && "property" %in% names(df))
      df$property <- factor(lv_tr[match(as.character(df$property), lv_en)], levels = lv_tr); df }
    p$data <- relab(p$data)
    for (i in seq_along(p$layers)) if (is.data.frame(p$layers[[i]]$data)) p$layers[[i]]$data <- relab(p$layers[[i]]$data)
    if (!kin_u_is_default()) {
      # temperature axis in the displayed unit: breaks at round displayed values, data untouched (degC)
      p <- suppressMessages(p + ggplot2::scale_x_continuous(
        breaks = function(lim) u_in(pretty(u_out(lim, "T")), "T"),
        labels = function(b) format(round(u_out(b, "T"), 6), trim = TRUE)))
    }
    p + ggplot2::labs(x = kin_u_relabel(i18n_r()$t("Temperature (°C)")),
      title = if (identical(P, "sat")) i18n_r()$t("Saturated liquid water")
              else sprintf("%s %s %s", i18n_r()$t("Liquid water at"), uo(P, "P"), if (kin_u_is_default()) "bar" else u_lab("P")),
      subtitle = paste0(i18n_r()$t("Permittivity: Uematsu & Franck (1980); pKw: Bandura & Lvov (2006), IAPWS"), " ", wp_state$model,
                        "\n", i18n_r()$t("Red points: organic solvents with the same room-temperature permittivity")))
  }

  observeEvent(input$wp_calc, {
    # displayed units -> degC / bar
    tmin <- suppressWarnings(as.numeric(uin("wp_tmin", "T"))); tmax <- suppressWarnings(as.numeric(uin("wp_tmax", "T")))
    step <- suppressWarnings(as.numeric(uin("wp_tstep", "dT")))
    if (!length(tmin) || !length(tmax) || !length(step) || any(!is.finite(c(tmin, tmax, step))) || step <= 0 ||
        tmin <= 0 || tmax >= 373.946 || tmin >= tmax) {
      showNotification(i18n$t("Enter 0 < T min < T max < 373.9 °C and a positive step."), type = "error", duration = 5); return() }
    tt <- seq(tmin, tmax, by = step); if (tail(tt, 1) < tmax - 1e-9) tt <- c(tt, tmax)
    if (length(tt) > 200) { showNotification(i18n$t("At most 200 temperatures: increase the step."), type = "error", duration = 5); return() }
    P <- if (identical(input$wp_pmode, "fixed")) suppressWarnings(as.numeric(uin("wp_pres", "P"))) else "sat"
    if (!identical(P, "sat") && (!length(P) || !is.finite(P) || P < 1 || P > 220)) {
      showNotification(i18n$t("Enter a pressure between 1 and 220 bar."), type = "error", duration = 5); return() }
    res <- withProgress(message = i18n$t("Calculating water properties..."), {
      tab <- tryCatch(supeRcrit:::water_props(tt, P_bar = P), error = function(e) e)
      incProgress(0.5)
      plt <- tryCatch(supeRcrit:::water_props_plot(P_bar = P, T_range = c(tmin, tmax)), error = function(e) NULL)
      list(tab = tab, plt = plt)
    })
    if (inherits(res$tab, "error")) {
      showNotification(paste(i18n$t("Error calculating water properties:"), conditionMessage(res$tab)), type = "error", duration = 6); return() }
    if (!any(res$tab$valid)) showNotification(i18n$t("Water is not liquid at any of these states (check the pressure)."), type = "warning", duration = 6)
    wp_state$tab <- res$tab; wp_state$plot <- res$plt; wp_state$P <- P; wp_state$model <- attr(res$tab, "pkw_model") %||% "R11-24"
  })

  .wp_df <- function(html = TRUE) {
    w <- wp_state$tab; if (is.null(w)) return(NULL)
    r <- function(x, d) round(x, d)
    out <- data.frame(r(u_out(w$T_C, "T"), 2), r(u_out(w$P_bar, "P"), 3), r(w$rho_kgm3, 2), r(w$eps_r, 2), r(w$pKw, 3),
                      r(w$dD, 2), r(w$dP, 2), r(w$dH, 2), r(w$dT, 2),
                      ifelse(is.na(w$equiv_solvent), "", paste0(.wp_solvent(w$equiv_solvent), " (", w$equiv_solvent_eps, ")")),
                      .wp_status(w$flag), check.names = FALSE, stringsAsFactors = FALSE)
    names(out) <- if (html)
      c("<i>T</i> (°C)", "<i>P</i> (bar)", "&rho; (kg/m³)", "&epsilon;<sub>r</sub>", "p<i>K</i><sub>w</sub>",
        "&delta;<sub>D</sub>", "&delta;<sub>P</sub>", "&delta;<sub>H</sub>", "&delta;<sub>t</sub>",
        i18n_r()$t("Equivalent solvent (ε)"), i18n_r()$t("State"))
    else c("T_C", "P_bar", "rho_kg_m3", "eps_r", "pKw", "dD_MPa0.5", "dP_MPa0.5", "dH_MPa0.5", "dT_MPa0.5",
           "equivalent_solvent", "state")
    if (!kin_u_is_default()) {   # displayed units in the T / P headers
      pr <- units_pref()
      names(out)[1:2] <- if (html) c(paste0("<i>T</i> (", u_lab("T"), ")"), paste0("<i>P</i> (", u_lab("P"), ")"))
                         else c(paste0("T_", pr$T), paste0("P_", pr$P))
    }
    out
  }
  output$wp_table <- DT::renderDataTable({
    df <- .wp_df(TRUE); req(df)
    DT::datatable(df, rownames = FALSE, escape = FALSE, selection = "none", extensions = "Buttons",
      options = list(dom = "Btip", pageLength = 15, scrollX = TRUE, ordering = FALSE, language = tablang(),
                     buttons = create_dt_export_buttons(i18n_r, "subcritical_water_properties"),
                     columnDefs = list(list(className = "dt-center", targets = "_all"))),
      caption = htmltools::tags$caption(style = "caption-side: bottom; font-size: 11px; color: #6c757d;",
        paste0("δ: ", i18n_r()$t("Hansen solubility parameters"), " (MPa½). ",
               i18n_r()$t("Equivalent solvent: organic solvent with the closest room-temperature permittivity (polarity analogy only)."))))
  })
  output$wp_plot <- renderPlot({
    p <- wp_state$plot
    shiny::validate(shiny::need(!is.null(p), i18n_r()$t("Water is not liquid over the requested temperature range at this pressure.")))
    .wp_translate_plot(p, wp_state$P)
  }, res = 96)
  output$wp_export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("subcritical_water_properties"), ".csv"),
    content = function(file) {
      df <- .wp_df(FALSE); req(df)
      con <- file(file, "wb"); on.exit(close(con), add = TRUE)
      writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
      tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
      utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con)
    },
    contentType = "text/csv")
  # The module's PDF (the water-properties chart): Export Plot and the combined project report
  .wp_write_pdf <- function(file) {
    p <- wp_state$plot; req(p)
    ggplot2::ggsave(file, plot = .wp_translate_plot(p, wp_state$P), device = cairo_pdf, width = 8, height = 8, units = "in")
  }
  output$wp_export_plot <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("subcritical_water_plot"), ".pdf"),
    content = function(file) .wp_write_pdf(file),
    contentType = "application/pdf")
  if (exists("register_report"))
    register_report(session, id = "kinetic_aux_tool", title = i18n$t("Kinetic Auxiliary Tool"),
                    fn = function(file) isolate(.wp_write_pdf(file)),
                    available = function() isolate(!is.null(wp_state$plot)))

  output$kinetic_aux_tool_water_props_HELP <- renderUI({
    helper(shiny_tag = "", buttonLabel = "OK", content = i18n_r()$t("kinetic_aux_tool_water_props_help_en"),
      type = "markdown", size = "l",
      style = "color:white; font-size:20px; vertical-align:middle ; margin-top: 0; margin-right: 3%;")
  })
  outputOptions(output, "kinetic_aux_tool_water_props_HELP", suspendWhenHidden = FALSE)

  # Reset button handler
  observeEvent(input$reset, {
    sub <- input$substance %||% "co2"
    rng_p <- substance_meta[[sub]]$pres
    rng_t <- substance_meta[[sub]]$temp
    kin_u_update(session, ust, "pres", "P", rng_p$default)   # defaults: bar / degC
    kin_u_update(session, ust, "temp", "T", rng_t$default)
    updateNumericInput(session, "co2_frac", value = 0)
    updateSelectInput(session, "units", selected = "g/L")
    output$results <- renderUI({
      div(
        style = "text-align: center; padding: 50px; color: #888;",
        icon("chart-area", style = "font-size: 48px; margin-bottom: 15px;"),
        h4(i18n$t("Output data will appear here")),
        p(i18n$t("Select the parameters and run the calculation to see results."))
      )
    })
  })

}
