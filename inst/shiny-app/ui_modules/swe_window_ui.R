# SWE Temperature Window UI Module
# Subcritical water extraction: two-site desorption + degradation kinetics fitted per temperature, Arrhenius
# temperature dependence, and the temperature-time operating window under degradation / by-product limits.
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
                selectInput(ns("example_set"), lbl("Example dataset", "Published subcritical water extraction curves at several temperatures (package data swex)."),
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
          # ---- 4. Water properties ----------------------------------------------------------------------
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
              DT::dataTableOutput(ns("fit_table"))))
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
            tags$small(class = "text-muted", i18n$t("Colour: target yield. Grey: infeasible (limits exceeded). Red line: by-product limit; orange dashed line: degradation limit; white marker: optimum.")))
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
