# SWE Temperature Window UI Module
# Subcritical water extraction: two-site desorption + degradation kinetics fitted per temperature, Arrhenius
# temperature dependence, and the temperature-time operating window under degradation / by-product limits; the severity
# factor (log R0, combined severity, ramps, logged profiles, iso-severity lines) and the solubility of the target compound
# in subcritical water vs temperature (Miller / Srinivas correlations, minimum water-to-feed ratio).
swe_window_ui <- function(id, defaults, i18n) {
  ns <- NS(id)
  d <- function(key, fallback) { v <- defaults[[key]]; if (is.null(v) || (length(v) == 1 && is.na(v))) fallback else v }
  # Label with an inline help icon (static i18n tags go straight into the parent span)
  lbl <- function(label, help) tags$span(i18n$t(label), input_help(i18n$t(help), title = i18n$t(label), buttonLabel = i18n$t("OK")))
  sec <- function(txt) tags$p(tags$strong(i18n$t(txt)), style = "margin-top: 10px; margin-bottom: 8px; font-size: 14px; color: #333;")
  placeholder <- function(icon_name) div(
    style = "text-align: center; padding: 50px; color: #888;",
    icon(icon_name, style = "font-size: 48px; margin-bottom: 15px;"),
    h4(i18n$t("Output data will appear here")),
    p(i18n$t("Select the parameters and run the calculation to see results.")))

  tagList(
    column(
      width = 5,
      # Action row: Reset | Calculate (fit + window) | Export (CSV + PDF dropdown)
      fluidRow(
        column(4, actionButton(ns("reset"), i18n$t("Reset"), class = "btn btn-default btn-block")),
        column(4, with_tooltip(div(actionButton(ns("calculate"), i18n$t("Calculate"), class = "btn btn-primary btn-block",
          style = "color: white;")), "Fit the kinetic curves (if any) and find the operating window")),
        rp_export_dropdown_col(ns, i18n, "has_results", width = 4)
      ),
      br(),
      box(
        title = div(
          style = "display: flex; align-items: center;",
          span(i18n$t("SWE Temperature Window")),
          div(uiOutput(ns("swe_window_HELP")))
        ),
        width = NULL, status = "success", solidHeader = TRUE, collapsible = TRUE,
        shinydashboardPlus::accordion(
          id = ns("param_accordion"),
          # ---- 1. Extraction curves -------------------------------------------------------------------
          accordionItem(
            title = div(i18n$t("Extraction Curves")),
            value = "curves_section",
            collapsed = FALSE,
            sec("1. Data Source"),
            div(style = "display: flex; align-items: baseline; gap: 15px; flex-wrap: wrap;",
              radioButtons(ns("input_type"), NULL,
                choiceNames = list(i18n$t("Manual Input"), i18n$t("Upload File")),
                choiceValues = c("manual", "upload"), selected = d("input_type", "manual"), inline = TRUE)
            ),
            conditionalPanel(
              condition = "input.input_type == 'upload'", ns = ns,
              fileInput(ns("upload"), NULL, accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls"),
                buttonLabel = i18n$t("Browse"), placeholder = i18n$t("No file selected")),
              tags$small(class = "text-muted", style = "display:block; margin-top:-10px; margin-bottom:10px;",
                i18n$t("Wide format: first column time (min), one yield column per temperature; temperatures are read from the column names (e.g. Yield_120C)."))
            ),
            div(style = "display: flex; align-items: flex-end; gap: 10px; flex-wrap: wrap;",
              div(style = "flex: 1 1 220px;",
                selectInput(ns("example_set"), lbl("Example dataset", "Published subcritical water extraction curves at several temperatures (package data swex). Loading an example also sets the fit options of its source model (duba1, duba2: f fixed at 0.24 and kd at 0, as in Duba 2015) and shows the published parameters next to the fit."),
                  choices = c("duba1 (80/100/120 \u00B0C)" = "duba1", "duba2 (80/100/120 \u00B0C)" = "duba2",
                              "abidin (115/182/250 \u00B0C)" = "abidin", "kim (120-180 \u00B0C)" = "kim",
                              "jamaludin1 (100/120/140 \u00B0C)" = "jamaludin1", "jamaludin2 (100/120/140 \u00B0C)" = "jamaludin2"),
                  selected = d("example_set", "duba1"))),
              div(style = "flex: 0 0 auto;",
                actionButton(ns("load_example"), i18n$t("Load Example"), icon = icon("flask"),
                  class = "btn btn-info btn-sm", style = "margin-bottom: 15px;"))
            ),
            textInput(ns("temps"), lbl("Temperatures (\u00B0C), comma-separated",
                "One yield column per temperature. Editing this list renames, adds or removes the temperature columns of the table."),
              value = d("temps", "120, 150, 180")),
            sec("2. Data Preview"),
            tags$small(class = "text-muted", style = "display:block; margin-bottom:6px;",
              i18n$t("Time in minutes; cumulative yield in any consistent unit (the same as the total content c0). Paste from a spreadsheet; right-click to add rows.")),
            rhandsontable::rHandsontableOutput(ns("curve_table")),
            div(style = "margin-top: 8px;",
              actionButton(ns("clear_data"), i18n$t("Clear Data"), icon = icon("eraser"), class = "btn btn-default btn-sm"))
          ),
          # ---- 2. Kinetic fit ---------------------------------------------------------------------------
          accordionItem(
            title = div(i18n$t("Kinetic Fit")),
            value = "fit_section",
            collapsed = TRUE,
            fluidRow(
              column(6, numericInput(ns("c0"), lbl("Total content c0",
                  "Total initial content of the target compound in the raw material, in the units of the yield (e.g. from an exhaustive extraction). Leave empty to fit c0 (only possible with kd fixed or in consecutive mode)."),
                value = d("c0", NA), min = 0)),
              column(6, numericInput(ns("nstart"), lbl("Random starts",
                  "Number of random starting points of the multi-start optimisation per curve."),
                value = d("nstart", 40), min = 5, max = 500, step = 5))
            ),
            radioButtons(ns("mode"), lbl("Degradation scheme",
                "Parallel: bound compound is extracted and degraded in place at the same time (dynamic, flow-through SWE). Consecutive: compound degrades after it is released into the hot liquor (static/batch SWE)."),
              choiceNames = list(i18n$t("Parallel"), i18n$t("Consecutive")), choiceValues = c("parallel", "consecutive"),
              selected = d("mode", "parallel"), inline = TRUE),
            fluidRow(
              column(6, radioButtons(ns("kd_mode"), lbl("Degradation constant kd",
                  "Fit kd from the curves (needs c0 in parallel mode) or fix it, e.g. at 0 or at a value from a separate stability test."),
                choiceNames = list(i18n$t("Fitted"), i18n$t("Fixed")), choiceValues = c("fit", "fixed"),
                selected = d("kd_mode", "fit"), inline = TRUE)),
              column(6, conditionalPanel("input.kd_mode == 'fixed'", ns = ns,
                numericInput(ns("kd_value"), i18n$t("kd (1/min)"), value = d("kd_value", 0), min = 0, step = 0.001)))
            ),
            fluidRow(
              column(6, radioButtons(ns("f_mode"), lbl("Fast-site fraction f",
                  "Fraction of the extractable compound held in the fast site (0-1): fitted, or fixed at a known value."),
                choiceNames = list(i18n$t("Fitted"), i18n$t("Fixed")), choiceValues = c("fit", "fixed"),
                selected = d("f_mode", "fit"), inline = TRUE)),
              column(6, conditionalPanel("input.f_mode == 'fixed'", ns = ns,
                numericInput(ns("f_value"), i18n$t("f (fixed)"), value = d("f_value", 0.5), min = 0, max = 1, step = 0.05)))
            ),
            actionButton(ns("run_fit"), i18n$t("Fit Kinetics"), icon = icon("chart-line"), class = "btn btn-primary btn-sm",
              style = "color: white;")
          ),
          # ---- 3. Operating window ----------------------------------------------------------------------
          accordionItem(
            title = div(i18n$t("Operating Window")),
            value = "window_section",
            collapsed = TRUE,
            radioButtons(ns("k_source"), lbl("Rate constants",
                "Use the Arrhenius fits of the kinetic curves, or enter the pre-exponential factor A (1/min) and activation energy Ea (kJ/mol) of each rate constant."),
              choiceNames = list(i18n$t("From the Arrhenius fit"), i18n$t("Manual A / Ea")), choiceValues = c("fit", "manual"),
              selected = d("k_source", "fit"), inline = TRUE),
            conditionalPanel("input.k_source == 'manual'", ns = ns,
              fluidRow(
                column(6, numericInput(ns("k1_A"), i18n$t("k1: A (1/min)"), value = d("k1_A", 2e5), min = 0)),
                column(6, numericInput(ns("k1_Ea"), i18n$t("k1: Ea (kJ/mol)"), value = d("k1_Ea", 50), min = 0)),
                column(6, numericInput(ns("k2_A"), i18n$t("k2: A (1/min)"), value = d("k2_A", 5e4), min = 0)),
                column(6, numericInput(ns("k2_Ea"), i18n$t("k2: Ea (kJ/mol)"), value = d("k2_Ea", 55), min = 0)),
                column(6, numericInput(ns("kd_A"), i18n$t("kd: A (1/min)"), value = d("kd_A", 1e9), min = 0)),
                column(6, numericInput(ns("kd_Ea"), i18n$t("kd: Ea (kJ/mol)"), value = d("kd_Ea", 90), min = 0))
              ),
              actionButton(ns("use_fitted"), i18n$t("Use fitted values"), icon = icon("arrow-down"), class = "btn btn-default btn-sm",
                style = "margin-bottom: 10px;")
            ),
            fluidRow(
              column(6, numericInput(ns("f_win"), lbl("Fast-site fraction f",
                  "Fast-site fraction used for the window (filled with the mean fitted f after a kinetic fit)."),
                value = d("f_win", 0.6), min = 0, max = 1, step = 0.05)),
              column(6, numericInput(ns("c0_win"), lbl("Total content c0",
                  "Total content used to express the window yields (filled from the kinetic fit)."),
                value = d("c0_win", 10), min = 0)),
              column(6, numericInput(ns("T_min"), i18n$t("Min. temperature (\u00B0C)"), value = d("T_min", 100), min = 1, max = 370)),
              column(6, numericInput(ns("T_max"), i18n$t("Max. temperature (\u00B0C)"), value = d("T_max", 250), min = 1, max = 370)),
              column(6, numericInput(ns("t_min"), i18n$t("Min. time (min)"), value = d("t_min", 0), min = 0)),
              column(6, numericInput(ns("t_max"), i18n$t("Max. time (min)"), value = d("t_max", 120), min = 1)),
              column(6, numericInput(ns("nT"), i18n$t("Temperature grid points"), value = d("nT", 61), min = 5, max = 301)),
              column(6, numericInput(ns("nt"), i18n$t("Time grid points"), value = d("nt", 61), min = 5, max = 301)),
              column(6, numericInput(ns("max_degraded"), lbl("Max. degraded (% of c0)",
                  "Largest acceptable amount of target compound destroyed, as a percentage of c0 (100 = no limit)."),
                value = d("max_degraded", 100), min = 0, max = 100))
            ),
            tags$hr(style = "margin: 6px 0 10px 0;"),
            radioButtons(ns("bp_model"), lbl("By-product model",
                "Optional limit on a by-product such as 5-hydroxymethylfurfural (HMF). Zero order: P = kb t. First order from a precursor S0: P = S0 (1 - exp(-kb t)). An optional first-order loss of the by-product can be added."),
              choiceNames = list(i18n$t("None"), i18n$t("Zero order"), i18n$t("First order from precursor")),
              choiceValues = c("none", "zero", "first"), selected = d("bp_model", "zero")),
            conditionalPanel("input.bp_model != 'none'", ns = ns,
              fluidRow(
                column(6, textInput(ns("bp_name"), i18n$t("By-product name"), value = d("bp_name", "HMF"))),
                column(6, numericInput(ns("bp_limit"), lbl("By-product limit",
                    "Maximum acceptable by-product level, in the by-product's units."), value = d("bp_limit", 0.01), min = 0)),
                column(6, numericInput(ns("bp_A"), i18n$t("Formation: A (1/min)"), value = d("bp_A", 1e10), min = 0)),
                column(6, numericInput(ns("bp_Ea"), i18n$t("Formation: Ea (kJ/mol)"), value = d("bp_Ea", 110), min = 0))
              ),
              conditionalPanel("input.bp_model == 'first'", ns = ns,
                numericInput(ns("bp_precursor"), i18n$t("Precursor amount S0"), value = d("bp_precursor", 1), min = 0)),
              checkboxInput(ns("bp_loss"), i18n$t("By-product is itself degraded (first-order loss)"), value = isTRUE(d("bp_loss", FALSE))),
              conditionalPanel("input.bp_loss", ns = ns,
                fluidRow(
                  column(6, numericInput(ns("bp_loss_A"), i18n$t("Loss: A (1/min)"), value = d("bp_loss_A", 1e8), min = 0)),
                  column(6, numericInput(ns("bp_loss_Ea"), i18n$t("Loss: Ea (kJ/mol)"), value = d("bp_loss_Ea", 80), min = 0))
                ))
            ),
            actionButton(ns("run_window"), i18n$t("Find Window"), icon = icon("temperature-half"), class = "btn btn-primary btn-sm",
              style = "color: white;")
          ),
          # ---- 4. Severity factor -----------------------------------------------------------------------
          accordionItem(
            title = div(i18n$t("Severity Factor")),
            value = "severity_section",
            collapsed = TRUE,
            sec("1. Severity Parameters"),
            fluidRow(
              column(4, numericInput(ns("sev_T_ref"), lbl("Reference temperature (°C)",
                  "Reference temperature of the severity factor: 100 °C by convention (Overend & Chornet 1987)."),
                value = d("sev_T_ref", 100), min = 1, max = 370)),
              column(4, numericInput(ns("sev_omega"), lbl("ω (°C)",
                  "Empirical temperature parameter of the severity factor, 14.75 by convention (calibrated on lignocellulose hydrolysis). It corresponds to an activation energy Ea ≈ R·Tref²/ω (about 78 kJ/mol), so another value can be used for reactions with a different Ea."),
                value = d("sev_omega", 14.75), min = 0.1, step = 0.25)),
              column(4, numericInput(ns("sev_pH"), lbl("Liquor pH (optional)",
                  "pH of the extract (liquor) measured at room temperature after the treatment. When given, the combined severity CS = log R0 − pH is reported."),
                value = d("sev_pH", NA), min = 0, max = 14, step = 0.1))
            ),
            sec("2. Heat-up and Cool-down"),
            checkboxInput(ns("sev_ramps"), i18n$t("Include heat-up and cool-down ramps"), value = isTRUE(d("sev_ramps", FALSE))),
            conditionalPanel("input.sev_ramps", ns = ns,
              radioButtons(ns("sev_ramp_shape"), lbl("Ramp shape",
                  "Linear: constant heating/cooling rate. First-order lag: a lumped vessel approaching its target exponentially, ending within 1 °C of it at the end of the ramp."),
                choiceNames = list(i18n$t("Linear"), i18n$t("First-order lag")), choiceValues = c("linear", "first_order"),
                selected = d("sev_ramp_shape", "linear"), inline = TRUE),
              fluidRow(
                column(6, numericInput(ns("sev_T_start"), i18n$t("Start temperature (°C)"), value = d("sev_T_start", 25), min = 1, max = 370)),
                column(6, numericInput(ns("sev_T_end"), i18n$t("End temperature (°C)"), value = d("sev_T_end", 40), min = 1, max = 370)),
                column(6, numericInput(ns("sev_t_heat"), i18n$t("Heat-up time (min)"), value = d("sev_t_heat", 20), min = 0)),
                column(6, numericInput(ns("sev_t_cool"), i18n$t("Cool-down time (min)"), value = d("sev_t_cool", 10), min = 0))
              )
            ),
            sec("3. Logged Temperature Profile"),
            tags$small(class = "text-muted", style = "display:block; margin-bottom:6px;",
              i18n$t("Optional reactor log: time and temperature (in the displayed temperature unit). Paste from a spreadsheet or upload a CSV whose first two columns are time and temperature. When present, the Severity tab uses it instead of the window optimum and the ramps.")),
            radioButtons(ns("sev_time_unit"), i18n$t("Time unit of the profile"),
              choiceNames = list(i18n$t("min"), i18n$t("s"), i18n$t("h")), choiceValues = c("min", "s", "h"),
              selected = d("sev_time_unit", "min"), inline = TRUE),
            fileInput(ns("sev_upload"), NULL, accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls"),
              buttonLabel = i18n$t("Browse"), placeholder = i18n$t("No file selected")),
            rhandsontable::rHandsontableOutput(ns("sev_profile_table")),
            div(style = "margin-top: 8px; margin-bottom: 4px; display: flex; gap: 8px; flex-wrap: wrap;",
              with_tooltip(div(actionButton(ns("sev_load_example"), i18n$t("Load Example"), icon = icon("flask"),
                  class = "btn btn-info btn-sm")),
                "Laboratory-scale log of Alonso-Riaño et al. (2023), Ind. Crops Prod. 191, 115927: 100 → 174 °C in 9.04 min, 45 min at 174 °C, 174 → 100 °C in 61.87 min (linear segments built from the stated durations). Expected log R0 = 3.95 (hold alone: 3.83, as reported)."),
              actionButton(ns("sev_clear"), i18n$t("Clear Data"), icon = icon("eraser"), class = "btn btn-default btn-sm")),
            sec("4. Iso-severity Lines"),
            checkboxInput(ns("sev_iso_show"), i18n$t("Show iso-severity lines on the window plot"), value = !isFALSE(d("sev_iso_show", TRUE))),
            textInput(ns("sev_iso_levels"), lbl("Iso-severity levels (log R0)",
                "Comma-separated log R0 values drawn as lines of equal severity on the temperature-time plot (with the ramps when they are included). Leave empty for automatic levels."),
              value = d("sev_iso_levels", "")),
            actionButton(ns("run_severity"), i18n$t("Calculate Severity"), icon = icon("fire"), class = "btn btn-primary btn-sm",
              style = "color: white;")
          ),
          # ---- 5. Solubility in subcritical water ---------------------------------------------------------
          accordionItem(
            title = div(i18n$t("Solubility in Water")),
            value = "solubility_section",
            collapsed = TRUE,
            sec("1. Solute"),
            div(style = "display: flex; align-items: flex-end; gap: 10px; flex-wrap: wrap;",
              div(style = "flex: 1 1 240px;",
                radioButtons(ns("sol_example"), lbl("Example compound",
                    "Crystalline solutes with measured data. Anthracene: ambient value of Miller et al. (1998) and 10 mole fractions at 40–210 °C (Karásek et al. 2006). Gallic acid, protocatechuic acid and catechin: solubilities at 25.6–142.7 °C (Srinivas et al. 2010), loaded as g per kg water. Chrysene: ambient value only (Miller et al. 1998, via Yabalak et al. 2023). The points can be fitted with Fit C."),
                  choiceNames = list(i18n$t("Chrysene"), i18n$t("Anthracene"), i18n$t("Gallic acid"), i18n$t("Protocatechuic acid"),
                                     i18n$t("Catechin")),
                  choiceValues = c("chrysene", "anthracene", "gallic", "protocatechuic", "catechin"), selected = d("sol_example", "chrysene"), inline = TRUE)),
              div(style = "flex: 0 0 auto;",
                actionButton(ns("sol_load_example"), i18n$t("Load Example"), icon = icon("flask"),
                  class = "btn btn-info btn-sm", style = "margin-bottom: 15px;"))
            ),
            radioButtons(ns("sol_class"), lbl("Solute type",
                "Used for the applicability notes: the correlations describe neutral solutes in pure water. Ionisable acids and bases, glycosides and sugars lie outside their basis."),
              choiceNames = list(i18n$t("Neutral"), i18n$t("Phenolic"), i18n$t("Acid"), i18n$t("Base"), i18n$t("Glycoside"), i18n$t("Sugar")),
              choiceValues = c("neutral", "phenolic", "acid", "base", "glycoside", "sugar"), selected = d("sol_class", "neutral"), inline = TRUE),
            radioButtons(ns("sol_state"), lbl("Solute state at T0",
                "Crystalline solid or liquid at the reference temperature. The published constants (Miller C = 15, Srinivas C = 11) were fitted to crystalline solids and over-predict liquid solutes (alkylbenzenes, terpenes, carvone, 1,8-cineole, eugenol ...) 25- to 100-fold at 200 °C (Miller & Hawthorne 2000; Mathis et al. 2004). For a liquid solute C is set to 0; fit C to measured points where available."),
              choiceNames = list(i18n$t("Solid (crystalline)"), i18n$t("Liquid")), choiceValues = c("solid", "liquid"),
              selected = d("sol_state", "solid"), inline = TRUE),
            fluidRow(
              column(6, numericInput(ns("sol_S0"), lbl("Ambient solubility",
                  "Solubility in water at the reference temperature T0, in the unit selected next to it."),
                value = d("sol_S0", 6.3e-10), min = 0)),
              column(6, radioButtons(ns("sol_S0_unit"), lbl("Unit",
                  "g/L and mg/L are per litre of water at the temperature (IAPWS-95 density); g/kg water needs no density. Literature g/L values for hot water often refer to the volume of water at ambient temperature (Srinivas et al. 2010 report up to 2870 g/L): enter such data as g/kg water. Measured points use the same unit."),
                choiceNames = list(i18n$t("Mole fraction"), i18n$t("g/L"), i18n$t("mg/L"), i18n$t("g/kg water")),
                choiceValues = c("x", "gL", "mgL", "gkg"), selected = d("sol_S0_unit", "x"), inline = TRUE)),
              column(6, numericInput(ns("sol_M"), lbl("Molar mass (g/mol)",
                  "Molar mass of the solute: needed for solubilities in g/L and for the g/kg, g/L and S/F results."),
                value = d("sol_M", 228.29), min = 1)),
              column(6, numericInput(ns("sol_T0"), i18n$t("Reference temperature T0 (°C)"), value = d("sol_T0", 25), min = 1, max = 370))
            ),
            sec("2. Correlation"),
            radioButtons(ns("sol_model"), lbl("Correlation",
                "Miller et al. (1998), crystalline non-polar solids (PAHs; 298–498 K): ln x = (T0/T) ln x0 + C (T/T0 − 1)³, C = 15. Srinivas et al. (2010), phenolics (gallic acid, protocatechuic acid, catechin): ln x = (T0/T) ln x0 + C (1 − T0/T), C = 11. T in K. Neither constant applies to solutes that are liquid at T0 (see the solute state)."),
              choiceNames = list(i18n$t("Miller (non-polar solids)"), i18n$t("Srinivas (phenolics)")), choiceValues = c("miller", "srinivas"),
              selected = d("sol_model", "miller"), inline = TRUE),
            fluidRow(
              column(6, numericInput(ns("sol_C"), lbl("Constant C",
                  "Published value for crystalline solids: 15 (Miller) or 11 (Srinivas); 0 for a liquid solute. C = 11 suits gallic acid (fitted 11.1) but the Srinivas et al. (2010) data give 6.5 for protocatechuic acid and 12.9 for catechin, so expect up to 3-fold error for other phenolics. C is reset when the correlation or the solute state changes and replaced by the fitted value after a fit."),
                value = d("sol_C", 15), step = 0.5)),
              column(6, numericInput(ns("sol_loading"), lbl("Solute content of the feed (mg/g)",
                  "Extractable amount of the solute in the raw material (mg/g = g/kg). Gives the solubility-limited minimum water-to-feed ratio S/F = content / solubility (kg water per kg feed). Leave empty to skip."),
                value = d("sol_loading", 5), min = 0))
            ),
            sec("3. Temperature Range"),
            fluidRow(
              column(4, numericInput(ns("sol_T_min"), i18n$t("Min. temperature (°C)"), value = d("sol_T_min", 25), min = 1, max = 370)),
              column(4, numericInput(ns("sol_T_max"), i18n$t("Max. temperature (°C)"), value = d("sol_T_max", 250), min = 1, max = 370)),
              column(4, numericInput(ns("sol_n"), i18n$t("Points"), value = d("sol_n", 46), min = 3, max = 501))
            ),
            fluidRow(
              column(6, radioButtons(ns("sol_P_mode"), i18n$t("Pressure"),
                choiceNames = list(i18n$t("Saturation"), i18n$t("Custom (bar)")), choiceValues = c("sat", "custom"),
                selected = d("sol_P_mode", "sat"), inline = TRUE)),
              column(6, conditionalPanel("input.sol_P_mode == 'custom'", ns = ns,
                numericInput(ns("sol_P"), i18n$t("Pressure (bar)"), value = d("sol_P", 50), min = 1, max = 220)))
            ),
            sec("4. Measured Solubilities (optional)"),
            tags$small(class = "text-muted", style = "display:block; margin-bottom:6px;",
              i18n$t("Temperature and solubility measured in hot water, in the unit of the ambient solubility. Used to fit the constant C (and optionally the ambient solubility).")),
            rhandsontable::rHandsontableOutput(ns("sol_points_table")),
            uiOutput(ns("sol_ex_src_ui")),
            checkboxInput(ns("sol_fit_x0"), i18n$t("Also fit the ambient solubility"), value = isTRUE(d("sol_fit_x0", FALSE))),
            div(style = "display: flex; gap: 8px; flex-wrap: wrap;",
              actionButton(ns("sol_fit"), i18n$t("Fit C"), icon = icon("chart-line"), class = "btn btn-default btn-sm"),
              actionButton(ns("sol_clear"), i18n$t("Clear Data"), icon = icon("eraser"), class = "btn btn-default btn-sm"),
              actionButton(ns("run_solubility"), i18n$t("Calculate Solubility"), icon = icon("droplet"), class = "btn btn-primary btn-sm",
                style = "color: white;"))
          ),
          # ---- 6. Water properties ----------------------------------------------------------------------
          accordionItem(
            title = div(i18n$t("Water Properties")),
            value = "water_section",
            collapsed = TRUE,
            fluidRow(
              column(6, numericInput(ns("water_T"), lbl("Temperature (\u00B0C)",
                  "Temperature for the water-properties table. Leave empty to use the optimum temperature of the window."),
                value = d("water_T", NA), min = 1, max = 373)),
              column(6, radioButtons(ns("water_P_mode"), i18n$t("Pressure"),
                choiceNames = list(i18n$t("Saturation"), i18n$t("Custom (bar)")), choiceValues = c("sat", "custom"),
                selected = d("water_P_mode", "sat"), inline = TRUE))
            ),
            conditionalPanel("input.water_P_mode == 'custom'", ns = ns,
              numericInput(ns("water_P"), i18n$t("Pressure (bar)"), value = d("water_P", 50), min = 1, max = 220))
          )
        )
      )
    ),

    # Right panel - results
    column(
      width = 7,
      tabBox(
        id = ns("results_tabs"), width = NULL,
        tabPanel(
          title = i18n$t("Kinetic Fit"), value = "fit_tab",
          conditionalPanel("!output.has_fit", ns = ns, placeholder("chart-line")),
          conditionalPanel("output.has_fit", ns = ns,
            uiOutput(ns("fit_warnings_ui")),
            plotlyOutput(ns("fit_plot"), height = "420px"),
            br(),
            box(title = i18n$t("Fitted Parameters per Temperature"), width = NULL, status = "primary", solidHeader = TRUE,
              DT::dataTableOutput(ns("fit_table"))),
            conditionalPanel("output.has_pub", ns = ns,
              box(title = i18n$t("Published parameters of the example"), width = NULL, status = "info", solidHeader = TRUE,
                uiOutput(ns("pub_note_ui")),
                DT::dataTableOutput(ns("pub_table")))))
        ),
        tabPanel(
          title = i18n$t("Arrhenius"), value = "arr_tab",
          conditionalPanel("!output.has_arr", ns = ns, placeholder("temperature-half")),
          conditionalPanel("output.has_arr", ns = ns,
            plotlyOutput(ns("arr_plot"), height = "380px"),
            br(),
            box(title = i18n$t("Arrhenius Parameters"), width = NULL, status = "primary", solidHeader = TRUE,
              DT::dataTableOutput(ns("arr_table"))))
        ),
        tabPanel(
          title = i18n$t("Operating Window"), value = "window_tab",
          conditionalPanel("!output.has_win", ns = ns, placeholder("temperature-half")),
          conditionalPanel("output.has_win", ns = ns,
            uiOutput(ns("win_kpis_ui")),
            uiOutput(ns("win_warnings_ui")),
            plotlyOutput(ns("win_plot"), height = "470px"),
            tags$small(class = "text-muted", i18n$t("Colour: target yield. Grey: infeasible (limits exceeded). Red line: by-product limit; orange dashed line: degradation limit; white marker: optimum.")),
            tags$small(class = "text-muted", style = "display:block;",
              i18n$t("Dotted cyan lines: iso-severity (log R0), including the heat-up and cool-down ramps when they are enabled (Severity Factor section).")))
        ),
        tabPanel(
          title = i18n$t("Severity"), value = "sev_tab",
          conditionalPanel("!output.has_sev", ns = ns, uiOutput(ns("sev_error_ui")), placeholder("fire")),
          conditionalPanel("output.has_sev", ns = ns,
            uiOutput(ns("sev_kpis_ui")),
            uiOutput(ns("sev_note_ui")),
            plotlyOutput(ns("sev_plot"), height = "400px"),
            br(),
            box(title = i18n$t("Severity Summary"), width = NULL, status = "primary", solidHeader = TRUE,
              DT::dataTableOutput(ns("sev_table"))))
        ),
        tabPanel(
          title = i18n$t("Solubility vs Temperature"), value = "sol_tab",
          conditionalPanel("!output.has_sol", ns = ns, placeholder("droplet")),
          conditionalPanel("output.has_sol", ns = ns,
            uiOutput(ns("sol_warnings_ui")),
            uiOutput(ns("sol_kpis_ui")),
            plotlyOutput(ns("sol_plot"), height = "420px"),
            tags$small(class = "text-muted", style = "display:block;",
              i18n$t("Solid line: solubility (left axis, log scale); dashed line: minimum water-to-feed ratio (right axis, log scale); markers: measured points; dotted vertical line: optimum temperature of the window.")),
            br(),
            box(title = i18n$t("Solubility Table"), width = NULL, status = "primary", solidHeader = TRUE,
              DT::dataTableOutput(ns("sol_table"))))
        ),
        tabPanel(
          title = i18n$t("Water Properties"), value = "water_tab",
          uiOutput(ns("water_note_ui")),
          DT::dataTableOutput(ns("water_table")),
          br(),
          tags$small(class = "text-muted", i18n$t("Relative permittivity: Uematsu-Franck; pKw: IAPWS (Bandura-Lvov); Hansen parameters corrected for density and temperature; equivalent solvent = organic solvent with the closest room-temperature permittivity."))
        )
      )
    )
  )
}
