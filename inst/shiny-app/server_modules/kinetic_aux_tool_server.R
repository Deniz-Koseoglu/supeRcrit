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

  # =========================================================================
  # Bed hydraulics (sfe_bed_hydraulics): superficial velocity, Reynolds
  # number, solvent residence time, Ergun pressure drop, density drop across
  # the bed and bed-lift check, plus a pressure-drop-versus-flow curve with the
  # lift limit and the operating point. The package works in bar / degC / kg/h;
  # pressure and temperature are shown in the preferred display units.
  # =========================================================================
  bh_state <- reactiveValues(op = NULL, curve = NULL, args = NULL, flow_unit = "kg/h")
  bh_d <- function(key, fallback) { v <- defaults[[key]]; if (is.null(v) || (length(v) == 1 && is.na(v))) fallback else v }
  bh_num <- function(x) { v <- suppressWarnings(as.numeric(x)[1]); if (length(v) == 0 || !is.finite(v)) NA_real_ else v }
  bh_fmt <- function(x, digits = 4) {
    v <- suppressWarnings(as.numeric(x)[1])
    if (!length(v) || !is.finite(v)) return("—")
    format(signif(v, digits), trim = TRUE, scientific = (abs(v) < 1e-3 || abs(v) >= 1e7) && v != 0, drop0trailing = TRUE)
  }
  # Default values of the inputs (settings key -> fallback); used for the first render and for Reset
  bh_defaults <- list(bh_fluid = "co2", bh_etoh_pct = 5, bh_pres = 300, bh_temp = 40, bh_flow = 100, bh_flow_unit = "kg/h",
                      bh_geom = "DL", bh_D = 0.2, bh_L = 1, bh_V = 30, bh_HD = 4, bh_mass = 15, bh_bed_density = NA,
                      bh_porosity = 0.4, bh_particle_density = 1200, bh_solid_density = NA, bh_dp_mm = 0.5,
                      bh_sphericity = 1, bh_direction = "down", bh_pores = "open")
  bh_def <- function(id) bh_d(id, bh_defaults[[id]])

  output$bh_inputs_ui <- renderUI({
    t <- function(x) i18n_r()$t(x)
    lab <- function(txt, help) tags$span(txt, input_help(t(help), title = txt, buttonLabel = t("OK")))
    cur <- function(id) { v <- isolate(input[[id]]); if (is.null(v)) bh_def(id) else v }
    sv <- function(id, q) kin_u_show(ust, id, q, isolate(input[[id]]), bh_def(id))
    fluid <- cur("bh_fluid")
    etoh_in <- numericInput(ns("bh_etoh_pct"), lab(t("Ethanol co-solvent (% w/w)"),
      "Ethanol mass fraction in the total solvent (0-50%). The ethanol flow is added to the CO₂ flow."),
      value = cur("bh_etoh_pct"), min = 0, max = 50, step = 1)
    if (!identical(fluid, "co2_etoh")) etoh_in <- shinyjs::disabled(etoh_in)
    tagList(
      fluidRow(
        column(2, selectInput(ns("bh_fluid"), lab(t("Fluid"),
          "Solvent flowing through the bed: CO₂ (Span-Wagner density, Fenghour viscosity), CO₂ + ethanol (mixing rules), or liquid water (IAPWS-95 density, IAPWS 2008 viscosity)."),
          choices = stats::setNames(c("co2", "co2_etoh", "water"), c(t("CO₂"), t("CO₂ + ethanol"), t("Water"))),
          selected = fluid)),
        column(2, etoh_in),
        column(2, numericInput(ns("bh_pres"), lab(kin_u_relabel(t("Inlet pressure (bar)")),
          "Pressure at the bed inlet. For water it must keep the water liquid (above the saturation pressure, at most 220 bar)."),
          value = sv("bh_pres", "P"), min = 0, step = 5)),
        column(2, numericInput(ns("bh_temp"), lab(kin_u_relabel(t("Temperature (°C)")), "Temperature of the bed (isothermal)."),
          value = sv("bh_temp", "T"), step = 1)),
        column(2, numericInput(ns("bh_flow"), lab(t("Mass flow"),
          "Mass flow of CO₂ (or water) through one bed. With a co-solvent, the ethanol is added on top."),
          value = cur("bh_flow"), min = 0, step = 10)),
        column(2, selectInput(ns("bh_flow_unit"), t("Flow unit"), choices = c("kg/h", "g/min"), selected = cur("bh_flow_unit")))
      ),
      fluidRow(
        column(3, radioButtons(ns("bh_geom"), lab(t("Bed geometry"),
          "How the bed is described: inner diameter and bed length; bed volume and length-to-diameter ratio; or charge mass, inner diameter and bed density."),
          choices = stats::setNames(c("DL", "VHD", "MD"), c(t("Diameter + bed length"), t("Bed volume + L/D"), t("Charge mass + diameter"))),
          selected = cur("bh_geom"))),
        column(2,
          conditionalPanel("input.bh_geom != 'VHD'", ns = ns,
            numericInput(ns("bh_D"), lab(t("Inner diameter (m)"), "Inner diameter of the extraction vessel (or basket) in metres."),
              value = cur("bh_D"), min = 0, step = 0.01)),
          conditionalPanel("input.bh_geom == 'VHD'", ns = ns,
            numericInput(ns("bh_V"), lab(t("Bed volume (L)"), "Volume occupied by the packed bed, in litres."),
              value = cur("bh_V"), min = 0, step = 1))),
        column(2,
          conditionalPanel("input.bh_geom == 'DL'", ns = ns,
            numericInput(ns("bh_L"), lab(t("Bed length (m)"), "Height of the packed bed (not of the vessel) in metres."),
              value = cur("bh_L"), min = 0, step = 0.05)),
          conditionalPanel("input.bh_geom == 'VHD'", ns = ns,
            numericInput(ns("bh_HD"), lab(t("Bed L/D ratio"), "Bed length divided by the inner diameter."),
              value = cur("bh_HD"), min = 0, step = 0.5)),
          conditionalPanel("input.bh_geom == 'MD'", ns = ns,
            numericInput(ns("bh_mass"), lab(t("Charge mass (kg)"), "Mass of raw material in the bed (as loaded)."),
              value = cur("bh_mass"), min = 0, step = 1))),
        column(2, numericInput(ns("bh_bed_density"), lab(t("Bed density (kg/m³)"),
          "Bulk density of the packed bed (as loaded). Required with the charge-mass geometry; otherwise optional: with the particle density it gives the porosity, with the solid density the total porosity, and with the porosity alone it estimates the particle density for the lift check."),
          value = cur("bh_bed_density"), min = 0, step = 10)),
        column(3, numericInput(ns("bh_porosity"), lab(t("Bed porosity"),
          "Inter-particle bed porosity (0-1), as used by the Ergun equation. Leave empty to compute it from the bed density and the particle (envelope) density; with only the solid density the total porosity is used instead (an upper limit: the pressure drop is then a lower bound). The pressure drop is very sensitive to it."),
          value = cur("bh_porosity"), min = 0, max = 1, step = 0.05))
      ),
      # Densities: particle (envelope) density -> inter-particle porosity; solid (true) density -> total porosity
      # and, with open pores, the buoyant bed weight
      fluidRow(
        column(2, numericInput(ns("bh_particle_density"), lab(t("Particle (envelope) density (kg/m³)"),
          "Particle (envelope) density: dry particle mass per particle volume including the internal pores. Leave empty to estimate it from the bed density and porosity. Do not enter the helium-pycnometer true density here: use Solid density."),
          value = cur("bh_particle_density"), min = 0, step = 50)),
        column(2, numericInput(ns("bh_solid_density"), lab(t("Solid density (kg/m³)"),
          "Solid (true, skeletal) density, e.g. by helium pycnometry. Optional. Open pores (as in milled plant material) fill with solvent, so the buoyant bed weight is bed density x (1 - fluid density / solid density) x g; with the bed density it also gives the total porosity used for the residence time."),
          value = cur("bh_solid_density"), min = 0, step = 50)),
        column(2, numericInput(ns("bh_dp_mm"), lab(t("Particle size (mm)"),
          "Mean (volume-equivalent or sieve) particle diameter in millimetres. For a Sauter (surface-volume) mean diameter use sphericity 1, as it already contains the particle shape."),
          value = cur("bh_dp_mm"), min = 0, step = 0.05)),
        column(2, numericInput(ns("bh_sphericity"), lab(t("Particle sphericity"),
          "Sphericity of the particles (0-1]: 1 for spheres. Values for milled plant material are not tabulated in the SFE literature, so values below 1 are an estimate; 1 gives the lowest pressure drop. Use 1 if the particle size is a Sauter (surface-volume) mean diameter. The Ergun equation uses sphericity x particle size."),
          value = cur("bh_sphericity"), min = 0.1, max = 1, step = 0.05)),
        column(4, radioButtons(ns("bh_direction"), lab(t("Flow direction"),
          "Downflow (usual in laboratory extractors): the drag presses the bed down (compaction check). Upflow (frequent in industrial extractors, with a top frit or basket): the drag can lift (fluidise) the bed when it exceeds the buoyant bed weight."),
          choices = stats::setNames(c("down", "up"), c(t("Downflow"), t("Upflow"))), selected = cur("bh_direction"), inline = TRUE))
      ),
      fluidRow(
        column(6, radioButtons(ns("bh_pores"), lab(t("Particle pores"),
          "Open pores (milled plant material) fill with solvent: the buoyant bed weight then follows from the solid density. Choose Closed when the particle density entered is already an effective, solvent-filled density (as in the del Valle et al. 2019 example) or when the pores are sealed."),
          choices = stats::setNames(c("open", "closed"), c(t("Open (fill with solvent)"), t("Closed (empty)"))), selected = cur("bh_pores"), inline = TRUE))
      ),
      # Buttons in their own row. Load Example loads the validated default (Prado et al. 2011); the caret menu
      # offers both examples.
      fluidRow(
        column(12, div(style = "display: flex; justify-content: flex-end; gap: 6px; margin-bottom: 10px;",
          div(style = "flex: 0 1 260px;", actionButton(ns("bh_calc"), t("Calculate Hydraulics"), icon = icon("calculator"),
            class = "btn btn-primary btn-block", style = "color: white !important;")),
          div(style = "flex: 0 0 auto;", div(class = "btn-group",
            actionButton(ns("bh_example"), t("Load Example"), icon = icon("flask"), class = "btn btn-info"),
            tags$button(type = "button", class = "btn btn-info dropdown-toggle", `data-toggle` = "dropdown",
              `aria-haspopup` = "true", `aria-expanded` = "false", tags$span(class = "caret")),
            tags$ul(class = "dropdown-menu dropdown-menu-right",
              tags$li(actionLink(ns("bh_example_prado"), t("Prado et al. (2011): clove pilot bed, 5.15 L (validated residence time)"),
                style = "padding: 5px 15px; display: block;")),
              tags$li(actionLink(ns("bh_example_dv"), t("del Valle et al. (2019): 3.6 m industrial upflow bed (lift check)"),
                style = "padding: 5px 15px; display: block;"))))),
          div(style = "flex: 0 0 auto;", actionButton(ns("bh_reset"), t("Reset"), icon = icon("undo"), class = "btn btn-default"))))
      )
    )
  })
  outputOptions(output, "bh_inputs_ui", suspendWhenHidden = FALSE)
  observeEvent(input$bh_fluid, {
    shinyjs::toggleState("bh_etoh_pct", condition = identical(input$bh_fluid, "co2_etoh"))
  }, ignoreInit = TRUE)

  output$bh_has_results <- reactive({ !is.null(bh_state$op) })
  outputOptions(output, "bh_has_results", suspendWhenHidden = FALSE)

  # Inputs -> sfe_bed_hydraulics() arguments (internal units: bar, degC, kg/h, m, kg/m3)
  bh_args <- function() {
    t <- function(x) i18n_r()$t(x)
    num <- function(id) bh_num(input[[id]])
    pos <- function(id) { v <- num(id); if (is.finite(v) && v > 0) v else NA_real_ }
    fluid <- input$bh_fluid %||% "co2"
    pres <- bh_num(uin("bh_pres", "P")); temp <- bh_num(uin("bh_temp", "T"))
    if (!is.finite(pres) || pres <= 0 || !is.finite(temp)) stop(t("Enter the inlet pressure and the temperature."))
    flow <- pos("bh_flow")
    if (!is.finite(flow)) stop(t("Enter a positive mass flow."))
    if (identical(input$bh_flow_unit, "g/min")) flow <- flow * 60 / 1000
    dp <- pos("bh_dp_mm")
    if (!is.finite(dp)) stop(t("Enter the particle size."))
    sph <- num("bh_sphericity"); if (!is.finite(sph)) sph <- 1
    if (sph <= 0 || sph > 1) stop(t("The particle sphericity must lie between 0 and 1."))
    etoh <- 0
    if (identical(fluid, "co2_etoh")) {
      etoh <- num("bh_etoh_pct"); etoh <- if (is.finite(etoh)) etoh / 100 else 0
      if (etoh < 0 || etoh > 0.5) stop(t("The ethanol fraction must lie between 0 and 50%."))
    }
    a <- list(temp = temp, pres = pres, fluid = if (identical(fluid, "water")) "water" else "co2", etoh_frac = etoh,
              dp = dp / 1000, sphericity = sph, direction = if (identical(input$bh_direction, "up")) "up" else "down",
              bed_density = pos("bh_bed_density"), porosity = pos("bh_porosity"), particle_density = pos("bh_particle_density"),
              solid_density = pos("bh_solid_density"), pores = if (identical(input$bh_pores, "closed")) "closed" else "open")
    if (is.finite(a$porosity) && a$porosity >= 1) stop(t("Bed porosity must lie between 0 and 1."))
    geom <- input$bh_geom %||% "DL"
    if (identical(geom, "DL")) {
      a$D <- pos("bh_D"); a$L <- pos("bh_L")
      if (!is.finite(a$D) || !is.finite(a$L)) stop(t("Enter the inner diameter and the bed length."))
    } else if (identical(geom, "VHD")) {
      a$V <- pos("bh_V"); a$HD <- pos("bh_HD")
      if (!is.finite(a$V) || !is.finite(a$HD)) stop(t("Enter the bed volume and the L/D ratio."))
    } else {
      a$mass <- pos("bh_mass"); a$D <- pos("bh_D")
      if (!is.finite(a$mass) || !is.finite(a$D) || !is.finite(a$bed_density))
        stop(t("Enter the charge mass, the inner diameter and the bed density."))
    }
    if (!is.finite(a$porosity) && !(is.finite(a$bed_density) && (is.finite(a$particle_density) || is.finite(a$solid_density))))
      stop(t("Enter the bed porosity, or the bed density with the particle density or the solid density."))
    list(args = a[!vapply(a, function(v) is.numeric(v) && is.na(v), logical(1))], flow = flow)
  }

  observeEvent(input$bh_calc, {
    b <- tryCatch(bh_args(), error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = 6); NULL })
    if (is.null(b)) return()
    run <- function(flow) do.call(sfe_bed_hydraulics, c(list(flow = flow), b$args, list(quiet = TRUE)))
    res <- withProgress(message = i18n$t("Calculating bed hydraulics..."), {
      op <- tryCatch(run(b$flow), error = function(e) e)
      incProgress(0.5)
      cv <- NULL
      if (!inherits(op, "error")) {
        ql <- op$results$flow_lift_kg_h
        qmax <- max(2 * b$flow, if (is.finite(ql)) min(1.25 * ql, 10 * b$flow) else 0)
        cv <- tryCatch(run(sort(unique(c(seq(0, qmax, length.out = 81)[-1], b$flow)))), error = function(e) NULL)
      }
      list(op = op, cv = cv)
    })
    if (inherits(res$op, "error")) {
      showNotification(paste(i18n$t("Error calculating bed hydraulics:"), conditionMessage(res$op)), type = "error", duration = 8)
      return()
    }
    bh_state$op <- res$op; bh_state$curve <- res$cv; bh_state$args <- b$args
    bh_state$flow_unit <- if (identical(input$bh_flow_unit, "g/min")) "g/min" else "kg/h"
  })

  # Flow in the unit chosen for the input (results are kg/h)
  bh_flow_out <- function(q) if (identical(bh_state$flow_unit, "g/min")) q * 1000 / 60 else q
  bh_p_lab <- function(key) kin_u_relabel(i18n_r()$t(key))

  # Translated warnings from the result flags (all conditions grow with the flow)
  bh_warn_lines <- function() {
    op <- bh_state$op; if (is.null(op)) return(character(0))
    t <- function(x) i18n_r()$t(x)
    r <- op$results; f <- op$fluid; b <- op$bed
    fu <- t(bh_state$flow_unit)
    w <- character(0)
    # input consistency (porosity versus the densities)
    if (identical(b$porosity_source, "given") && isTRUE(is.finite(b$bed_density)) && isFALSE(b$particle_density_estimated) &&
        isTRUE(abs(b$porosity - (1 - b$bed_density / b$particle_density)) > 0.02))
      w <- c(w, sprintf(t("The bed porosity (%s) and 1 - bed density / particle density (%s) disagree: the porosity is used for the pressure drop and the particle density for the bed weight."),
                        bh_fmt(b$porosity, 3), bh_fmt(1 - b$bed_density / b$particle_density, 3)))
    if (isTRUE(b$porosity > b$porosity_total + 1e-6))
      w <- c(w, sprintf(t("The inter-particle porosity (%s) exceeds the total porosity from the bed and solid densities (%s): check the densities and the porosity."),
                        bh_fmt(b$porosity, 3), bh_fmt(b$porosity_total, 3)))
    if (isTRUE(is.infinite(r$lift_ratio)))   # only when the skeleton is not denser than the fluid
      w <- c(w, sprintf(t("The particles (%s kg/m³) are not denser than the solvent (%s kg/m³): buoyancy lifts the bed unless a top frit or basket lid restrains it."),
                        bh_fmt(if (identical(b$weight_basis, "solid")) b$solid_density else b$particle_density, 4), bh_fmt(f$rho, 4)))
    if (isTRUE(r$lift))
      w <- c(w, sprintf(t("Upflow: the drag exceeds the buoyant bed weight (ratio %s): the bed lifts / fluidises or is pressed against the top frit. Keep the flow below %s %s (Ergun estimate; compressible or agglomerating plant beds can lift at a lower flow, Lack & Seidlitz 1993) or use downflow."),
                        bh_fmt(r$lift_ratio, 3), bh_fmt(bh_flow_out(r$flow_lift_kg_h), 4), fu))
    if (isTRUE(r$near_lift))
      w <- c(w, sprintf(t("Upflow: the drag carries %s%% of the buoyant bed weight; the bed lifts at %s %s (Ergun estimate; compressible or agglomerating plant beds can lift at a lower flow, Lack & Seidlitz 1993)."),
                        bh_fmt(100 * r$lift_ratio, 3), bh_fmt(bh_flow_out(r$flow_lift_kg_h), 4), fu))
    if (isTRUE(r$compaction))
      w <- c(w, sprintf(t("Downflow: the drag exceeds the buoyant bed weight; the bottom of the bed carries %s times its own weight, so compressible plant beds may compact (heuristic threshold, not a validated criterion)."),
                        bh_fmt(1 + r$lift_ratio, 3)))
    if (isTRUE(r$flashing))
      w <- c(w, if (f$fluid == "water" && r$P_out_bar > 0)
        t("The outlet pressure is below the saturation pressure of water: the water would flash to steam. Raise the back-pressure.")
        else if (f$fluid == "co2" && r$P_out_bar > 0)
          t("The outlet pressure is below the vapour pressure of liquid CO₂: the CO₂ would boil in the bed. Raise the back-pressure.")
        else t("The outlet pressure (inlet pressure minus the pressure drop, with the hydrostatic head) is not positive: this flow is not feasible."))
    if (isTRUE(r$high_dp) && !isTRUE(r$flashing))
      w <- c(w, sprintf(t("The pressure drop is %s%% of the inlet pressure."), bh_fmt(r$dP_pct, 3)))
    if (isTRUE(r$high_drho))
      w <- c(w, sprintf(t("The solvent density falls by %s%% across the bed: solubility falls more steeply than density, so tall beds at low pressure extract more slowly (del Valle et al. 2019)."),
                        bh_fmt(r$drho_pct, 3)))
    if (isTRUE(r$Re_high))
      w <- c(w, sprintf(t("The Ergun Reynolds number (%s) exceeds 1000: Ergun's constants are uncertain in this range."), bh_fmt(r$Re_m, 4)))
    w
  }
  # Translated notes on the basis of the result (porosity route, bed-weight basis, residence time, outlet state)
  bh_note_lines <- function() {
    op <- bh_state$op; if (is.null(op)) return(character(0))
    t <- function(x) i18n_r()$t(x)
    b <- op$bed; r <- op$results
    n <- character(0)
    if (identical(b$porosity_source, "solid_density"))
      n <- c(n, t("Inter-particle porosity not given: the total porosity from the bed and solid densities is used in the Ergun equation. It is an upper limit of the inter-particle porosity, so the pressure drop and the drag / bed weight ratio are lower bounds and the bed-lift flow is an upper bound."))
    if (identical(b$weight_basis, "envelope"))
      n <- c(n, t("Bed weight from the particle (envelope) density with empty pores. Open pores fill with solvent, so the real buoyant weight is higher and the drag / bed weight ratio is an upper bound; enter the solid density for the exact value."))
    if (!is.null(b$weight_basis) && is.na(b$weight_basis) && isTRUE(b$particle_density <= op$fluid$rho))
      n <- c(n, t("The particle (envelope) density is not above the solvent density. With open pores the bed still sinks if the solid (true) density is higher than the solvent density: enter the solid density to compute the bed weight and the lift check."))
    if (isTRUE(is.finite(b$porosity_total)) && identical(b$pores, "open") && isTRUE(b$porosity_total > b$porosity))
      n <- c(n, t("Residence time from the total porosity (solvent in the open particle pores included)."))
    c(n, t("Outlet pressure and density include the hydrostatic head (outlet at the top in upflow: lower pressure; at the bottom in downflow: higher pressure). The pressure drop and the lift check are frictional only."))
  }
  output$bh_warnings_ui <- renderUI({
    req(bh_state$op)
    w <- bh_warn_lines()
    nt <- bh_note_lines()
    tagList(
      if (length(w)) div(class = "alert alert-warning", style = "padding: 8px 12px;",
        tags$strong(icon("triangle-exclamation"), " ", i18n_r()$t("Warnings")),
        tags$ul(style = "margin: 4px 0 0 0; padding-left: 18px;", lapply(w, tags$li)))
      else div(class = "alert alert-success", style = "padding: 8px 12px;", icon("check"), " ", i18n_r()$t("No hydraulic warnings.")),
      if (length(nt)) div(class = "text-muted", style = "font-size: 12px; margin-bottom: 8px;",
        tags$strong(i18n_r()$t("Notes")), tags$ul(style = "padding-left: 18px; margin: 2px 0;", lapply(nt, tags$li))))
  })

  # Results table: Quantity / Value (pressures in the display unit)
  bh_df <- function() {
    op <- bh_state$op; if (is.null(op)) return(NULL)
    t <- function(x) i18n_r()$t(x)
    r <- op$results; b <- op$bed; f <- op$fluid
    up <- identical(b$direction, "up")
    fu <- t(bh_state$flow_unit)
    pg_lab <-if (kin_u_is_default()) t("Pressure gradient (bar/m)") else paste0(t("Pressure gradient"), " (", u_lab("P"), "/m)")
    rows <- list(
      c(t("Fluid density at the inlet (kg/m³)"), bh_fmt(f$rho)),
      c(t("Fluid viscosity (µPa·s)"), bh_fmt(f$mu * 1e6)),
      c(t("Inner diameter (m)"), bh_fmt(b$D)), c(t("Bed length (m)"), bh_fmt(b$L)), c(t("Bed L/D ratio"), bh_fmt(b$HD, 3)),
      c(t("Bed volume (L)"), bh_fmt(b$V_L)), c(t("Bed porosity"), bh_fmt(b$porosity, 3)),
      # porosity from the solid density (total porosity): rho_b/(1 - eps) would just return the solid density, not an
      # envelope density, so the particle-density row is left out (as in print.sfe_bed_hydraulics)
      if (!identical(b$porosity_source, "solid_density"))
        c(t("Particle density (kg/m³)"), paste0(bh_fmt(b$particle_density), if (isTRUE(b$particle_density_estimated)) paste0(" (", t("estimated"), ")") else "")))
    rows <- Filter(Negate(is.null), rows)
    # pore assumption of the bed weight (shown and exported, so the result can be reproduced)
    rows <- c(rows, list(c(t("Particle pores"), t(if (identical(b$pores, "closed")) "Closed (empty)" else "Open (fill with solvent)"))))
    # solid density and total porosity (bed + open particle pores), when the solid density is given
    if (isTRUE(is.finite(b$solid_density)))
      rows <- c(rows, list(c(t("Solid density (kg/m³)"), bh_fmt(b$solid_density)),
                           c(t("Total porosity (bed + particle pores)"), bh_fmt(b$porosity_total, 3))))
    rows <- c(rows, list(
      c(t("Superficial velocity (mm/s)"), bh_fmt(r$u_mm_s)), c(t("Interstitial velocity (mm/s)"), bh_fmt(r$u_int_mm_s)),
      c(t("Reynolds number"), bh_fmt(r$Re, 3)), c(t("Ergun Reynolds number"), bh_fmt(r$Re_m, 3)),
      c(t("Solvent residence time (min)"), bh_fmt(r$tau_min)),
      c(pg_lab, bh_fmt(u_out(r$dPdL_bar_m, "P"))),
      c(bh_p_lab("Pressure drop (bar)"), bh_fmt(u_out(r$dP_bar, "P"))),
      c(t("Pressure drop (% of inlet)"), bh_fmt(r$dP_pct, 3)),
      c(t("Viscous share of the pressure drop (%)"), bh_fmt(100 * r$visc_frac, 3)),
      c(bh_p_lab("Outlet pressure (bar)"), bh_fmt(u_out(r$P_out_bar, "P"), 6)),
      c(t("Fluid density at the outlet (kg/m³)"), bh_fmt(r$rho_out)),
      c(t("Density drop across the bed (%)"), bh_fmt(r$drho_pct, 3)),
      c(bh_p_lab("Hydrostatic head (bar)"), bh_fmt(u_out(r$dP_static_bar, "P"))),
      c(if (up) t("Drag / bed weight (lift at 1)") else t("Drag / bed weight (compaction load)"), bh_fmt(r$lift_ratio, 3))))
    if (up) rows <- c(rows, list(
      c(paste0(t("Bed-lift flow"), " (", fu, ")"), bh_fmt(bh_flow_out(r$flow_lift_kg_h))),
      c(bh_p_lab("Pressure drop at bed lift (bar)"), bh_fmt(u_out(r$dP_lift_bar, "P")))))
    df <- data.frame(q = vapply(rows, `[`, "", 1), v = vapply(rows, `[`, "", 2), stringsAsFactors = FALSE)
    names(df) <- c(t("Quantity"), t("Value"))
    df
  }
  output$bh_table <- DT::renderDataTable({
    df <- bh_df(); req(df)
    DT::datatable(df, rownames = FALSE, selection = "none",
      options = list(dom = "t", pageLength = 50, ordering = FALSE, language = tablang(),
                     columnDefs = list(list(className = "dt-right", targets = 1))))
  })

  # Pressure drop versus flow with the lift limit and the operating point (ggplot; shown via quiet_ggplotly)
  bh_plot_gg <- function() {
    op <- bh_state$op; cv <- bh_state$curve
    if (is.null(op) || is.null(cv)) return(NULL)
    t <- function(x) i18n_r()$t(x)
    r <- op$results; up <- identical(op$bed$direction, "up")
    d <- data.frame(x = bh_flow_out(cv$results$flow_kg_h), y = u_out(cv$results$dP_bar, "P"))
    pt <- data.frame(x = bh_flow_out(r$flow_kg_h), y = u_out(r$dP_bar, "P"))
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_line(colour = "#1f5f8b", linewidth = 1)
    if (is.finite(r$dP_lift_bar)) {
      yl <- u_out(r$dP_lift_bar, "P")
      p <- p + ggplot2::geom_hline(yintercept = yl, linetype = "dashed", colour = "#c62828") +
        ggplot2::annotate("text", x = min(d$x), y = yl, vjust = -0.6, hjust = 0, colour = "#c62828", size = 3.4,
                          label = if (up) t("Bed-lift limit (buoyant bed weight)") else t("Drag = buoyant bed weight"))
      if (up && is.finite(r$flow_lift_kg_h) && bh_flow_out(r$flow_lift_kg_h) <= max(d$x))
        p <- p + ggplot2::geom_vline(xintercept = bh_flow_out(r$flow_lift_kg_h), linetype = "dotted", colour = "#c62828")
    }
    p + ggplot2::geom_point(data = pt, colour = "#e65100", size = 3.5) +
      ggplot2::labs(x = paste0(t("Mass flow"), " (", t(bh_state$flow_unit), ")"), y = bh_p_lab("Pressure drop (bar)"),
                    title = t("Pressure drop versus flow"),
                    subtitle = paste0(t("Ergun equation"), "; ", if (up) t("Upflow") else t("Downflow"),
                                      "; ", t("operating point in orange"))) +
      ggplot2::theme_bw()
  }
  output$bh_plot <- renderPlotly({
    p <- bh_plot_gg(); req(p)
    quiet_ggplotly(p)
  })
  output$bh_plot_note <- renderUI({
    req(bh_state$op)
    tags$p(class = "text-muted", style = "font-size: 12px; margin-top: 6px;",
      i18n_r()$t("Frictional pressure drop of the packed bed (Ergun, inlet properties). Dashed line: the pressure drop at which the drag equals the buoyant weight of the bed; in upflow the bed lifts above it, in downflow the drag doubles the load on the bottom of the bed."))
  })

  output$bh_export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("bed_hydraulics"), ".csv"),
    content = function(file) {
      df <- bh_df(); req(df)
      con <- file(file, "wb"); on.exit(close(con), add = TRUE)
      writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
      wblock <- function(title, d) {
        if (is.null(d) || !nrow(d)) return(invisible())
        writeBin(charToRaw(enc2utf8(paste0('"', gsub('"', '""', title), '"\r\n'))), con)
        tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
        utils::write.csv(d, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
        writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con); writeBin(charToRaw("\r\n"), con)
      }
      wblock(i18n_r()$t("Results"), df)
      w <- bh_warn_lines()
      if (length(w)) wblock(i18n_r()$t("Warnings"), stats::setNames(data.frame(w, stringsAsFactors = FALSE), i18n_r()$t("Warnings")))
      cv <- bh_state$curve
      if (!is.null(cv)) {
        cr <- cv$results
        pu <- if (kin_u_is_default()) "bar" else u_lab("P")
        cd <- data.frame(signif(bh_flow_out(cr$flow_kg_h), 5), signif(u_out(cr$dP_bar, "P"), 5), signif(u_out(cr$dPdL_bar_m, "P"), 5),
                         signif(cr$drho_pct, 4), signif(cr$tau_min, 5), signif(cr$lift_ratio, 4))
        names(cd) <- c(paste0("flow_", bh_state$flow_unit), paste0("dP_", pu), paste0("dPdL_", pu, "_per_m"), "drho_pct",
                       "tau_min", "lift_ratio")
        wblock(i18n_r()$t("Pressure drop versus flow"), cd)
      }
    },
    contentType = "text/csv")
  .bh_write_pdf <- function(file) {
    p <- bh_plot_gg(); req(p)
    ggplot2::ggsave(file, plot = p, device = cairo_pdf, width = 9, height = 6, units = "in")
  }
  output$bh_export_plot <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("bed_hydraulics_plot"), ".pdf"),
    content = function(file) .bh_write_pdf(file),
    contentType = "application/pdf")
  if (exists("register_report"))
    register_report(session, id = "kinetic_aux_tool_bed", title = i18n$t("Bed Hydraulics"),
                    fn = function(file) isolate(.bh_write_pdf(file)),
                    available = function() isolate(!is.null(bh_state$op)))

  output$kinetic_aux_tool_bed_hydraulics_HELP <- renderUI({
    helper(shiny_tag = "", buttonLabel = "OK", content = i18n_r()$t("kinetic_aux_tool_bed_hydraulics_help_en"),
      type = "markdown", size = "l",
      style = "color:white; font-size:20px; vertical-align:middle ; margin-top: 0; margin-right: 3%;")
  })
  outputOptions(output, "kinetic_aux_tool_bed_hydraulics_HELP", suspendWhenHidden = FALSE)

  # Examples.
  # (1) Default, validated: clove pilot run PS1 of Prado et al. (2011) J. Supercrit. Fluids 56, 231, Table 1
  #     (p. 233): 3.434 kg in the 5.15 L Thar vessel at a bed density of 670 kg/m3 (bed volume 5.125 L, Hb/db 5.94),
  #     true density 1389 kg/m3 (He pycnometry), dp 0.884 mm (ASAE), 313 K / 15 MPa, 1.45e-3 kg/s = 5.22 kg/h CO2.
  #     Check: published solvent residence time 24 min (total porosity 0.518). The inter-particle porosity and the
  #     flow direction are not reported (downflow assumed; the lift ratio is ~0.002 either way).
  # (2) del Valle et al. (2019) industrial upflow bed (abstract only): 3.6 m, 10 MPa, 50 degC, dp 0.5 mm, porosity
  #     0.30, CO2 flux 4.54 kg/(s m2) at incipient fluidisation; per 1 m2 of cross-section (D = sqrt(4/pi), a
  #     normalisation) -> 16344 kg/h. The particle density is NOT in the paper: 1625 kg/m3 is back-calculated so that
  #     this flux is the minimum-fluidisation flux (rho + (dP/L)/[(1 - eps) g]); the ~0.31 bar is this tool's Ergun value.
  bh_set <- function(vals) {
    for (id in names(vals)) {
      v <- vals[[id]]
      if (id %in% c("bh_pres", "bh_temp")) kin_u_update(session, ust, id, if (id == "bh_pres") "P" else "T", v)
      else if (id %in% c("bh_fluid", "bh_flow_unit")) updateSelectInput(session, id, selected = v)
      else if (id %in% c("bh_geom", "bh_direction", "bh_pores")) updateRadioButtons(session, id, selected = v)
      else updateNumericInput(session, id, value = v)
    }
  }
  bh_load_prado <- function() {
    bh_set(list(bh_fluid = "co2", bh_pres = 150, bh_temp = 40, bh_flow = 5.22, bh_flow_unit = "kg/h", bh_geom = "VHD",
                bh_V = 5.125, bh_HD = 5.94, bh_bed_density = 670, bh_porosity = NA, bh_particle_density = NA,
                bh_solid_density = 1389, bh_dp_mm = 0.884, bh_sphericity = 1, bh_direction = "down", bh_pores = "open"))
    showNotification(i18n_r()$t("Example: clove pilot run PS1 of Prado et al. (2011), Table 1: 3.434 kg in a 5.15 L vessel at 15 MPa and 40 °C, 5.22 kg/h CO₂, solid density 1389 kg/m³. Check: the published solvent residence time is 24 min. The inter-particle porosity and the flow direction are not reported: the total porosity is used, so the pressure drop is a lower bound."),
                     type = "message", duration = 12)
  }
  bh_load_delvalle <- function() {
    bh_set(list(bh_fluid = "co2", bh_pres = 100, bh_temp = 50, bh_flow = 16344, bh_flow_unit = "kg/h", bh_geom = "DL",
                bh_D = round(sqrt(4 / pi), 4), bh_L = 3.6, bh_bed_density = NA, bh_porosity = 0.3, bh_particle_density = 1625,
                bh_solid_density = NA, bh_dp_mm = 0.5, bh_sphericity = 1, bh_direction = "up", bh_pores = "closed"))
    showNotification(i18n_r()$t("Example: 3.6 m industrial citrus-peel bed at 10 MPa and 50 °C in upflow (del Valle et al. 2019), per 1 m² of cross-section at the published incipient-fluidisation flux of 4.54 kg/(s·m²). The particle density (1625 kg/m³) is not given in the paper: it is back-calculated so that this flux is the minimum-fluidisation flux. The pressure drop is this tool's Ergun value, not a published one."),
                     type = "message", duration = 12)
  }
  observeEvent(input$bh_example, bh_load_prado())
  observeEvent(input$bh_example_prado, bh_load_prado())
  observeEvent(input$bh_example_dv, bh_load_delvalle())
  observeEvent(input$bh_reset, {
    bh_set(lapply(stats::setNames(names(bh_defaults), names(bh_defaults)), bh_def))
    bh_state$op <- NULL; bh_state$curve <- NULL; bh_state$args <- NULL
  })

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
