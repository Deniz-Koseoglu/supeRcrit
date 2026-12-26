# COM Analysis UI Module
com_analysis_ui <- function(id, defaults, i18n) {
  ns <- NS(id)

  # Plot-box header: the title followed by "Export Plot" (PNG, downloaded client-side by the matching
  # observeEvent(input$<plot_id>_img) in com_analysis_server.R) and "Export Data" (the plot's existing CSV
  # downloadHandler). The row is a wrapping flex box so on a narrow box (the width-5 breakdown box) the buttons
  # drop below the title instead of overlapping it. Tooltips go through with_tooltip() with the PLAIN English key:
  # an i18n$t() tag pasted into a title attribute (the old sprintf/<script> hack) leaked its
  # <span class="i18n"> markup into the browser tooltip. `title` is the i18n$t() tag itself (tag content is fine),
  # passed in at the call site so each title stays a literal $t("...") key for the i18n key-scanner scripts.
  plot_box_title <- function(title, plot_id, data_id) {
    div(style = "display: flex; align-items: center; flex-wrap: wrap; gap: 6px;",
      span(title),
      span(style = "display: inline-flex; flex-wrap: wrap; gap: 5px;",
        with_tooltip(actionButton(ns(paste0(plot_id, "_img")), i18n$t("Export Plot"), icon = icon("image"),
                                  class = "btn btn-success btn-xs", style = "color: white;"),
                     "Export plot as PNG image"),
        with_tooltip(downloadButton(ns(data_id), i18n$t("Export Data"), icon = icon("table"),
                                    class = "btn btn-success btn-xs", style = "color: white;"),
                     "Export plot data as CSV")))
  }

  # Help-icon shorthand for the new Investment / Risk / Energy / Biorefinery inputs.
  hlp <- function(key, title) input_help(i18n$t(key), title = i18n$t(title), buttonLabel = i18n$t("OK"))

  # Currency labels on the STATIC input labels (i18n spans whose English key contains "USD" or "($"): the
  # server sends the selected code (message "com_currency"); this rewrites the span text and re-applies it
  # whenever shiny.i18n swaps the text on a language change (MutationObserver). Values are never converted.
  # data-cur-base keeps the translated text with "USD"; data-cur-set the text written here, so a change made
  # by the translator (text no longer equal to data-cur-set) is taken as the new base.
  currency_js <- tags$script(HTML("
(function () {
  if (window.supercritComCurrency) return;
  var st = { cur: 'USD', roots: {} };
  function conv(s, cur) { return cur === 'USD' ? s : s.replace(/\\bUSD\\b/g, cur).split('($').join('(' + cur); }
  function fix(el) {
    var t = el.textContent, set = el.getAttribute('data-cur-set');
    var base = (set !== null && t === set) ? (el.getAttribute('data-cur-base') || t) : t;
    el.setAttribute('data-cur-base', base);
    var nt = conv(base, st.cur);
    el.setAttribute('data-cur-set', nt);
    if (nt !== t) el.textContent = nt;
  }
  function apply(root) {
    if (!root) return;
    var els = root.querySelectorAll('span.i18n[data-key*=\"USD\"], span.i18n[data-key*=\"($\"]');
    for (var i = 0; i < els.length; i++) fix(els[i]);
  }
  function watch(id) {
    var root = document.getElementById(id);
    if (!root || st.roots[id]) return root;
    var pending = false;
    var obs = new MutationObserver(function () {
      if (pending) return; pending = true;
      setTimeout(function () { pending = false; apply(root); }, 30);
    });
    obs.observe(root, { childList: true, characterData: true, subtree: true });
    st.roots[id] = obs;
    return root;
  }
  window.supercritComCurrency = st;
  function reg() {
    Shiny.addCustomMessageHandler('com_currency', function (msg) {
      st.cur = (msg && msg.cur) ? msg.cur : 'USD';
      apply(watch(msg.root));
    });
  }
  if (window.Shiny && Shiny.addCustomMessageHandler) reg(); else $(document).on('shiny:connected', reg);
})();"))

  tagList(
    currency_js,
    # display: contents keeps the two floated columns laid out exactly as before; the div only scopes the
    # currency-label observer above
    div(id = ns("com_root"), style = "display: contents;",
    column(
      width = 5,
      fluidRow(
        column(4, actionButton(ns("reset"), i18n$t("Reset"), class = "btn btn-default btn-block")),
        column(4, actionButton(ns("calculate"), i18n$t("Calculate"), class = "btn btn-primary btn-block", style = "color: white;")),
        # Export dropdown (PDF / CSV) — sits to the RIGHT of Calculate and is active ONLY after a calculation
        # has been run (contextual, same gate as the results panel). Reuses the existing, already-functional
        # download handlers (download_pdf_report / download_all_results); no separate JSON save for this module.
        column(4,
          conditionalPanel(condition = "!output.show_export_all_results", ns = ns,
            tags$button(class = "btn btn-success dropdown-toggle", disabled = NA,
              style = "color:white; opacity:0.65; width:100%;",
              icon("download"), " ", i18n$t("Export"), " ", tags$span(class = "caret"))),
          conditionalPanel(condition = "output.show_export_all_results", ns = ns,
            div(class = "btn-group", style = "width:100%;",
              tags$button(type = "button", class = "btn btn-success dropdown-toggle",
                `data-toggle` = "dropdown", `aria-haspopup` = "true", `aria-expanded` = "false",
                style = "color:white; width:100%;",
                icon("download"), " ", i18n$t("Export"), " ", tags$span(class = "caret")),
              tags$ul(class = "dropdown-menu dropdown-menu-right", style = "min-width:100%;",
                tags$li(downloadLink(ns("download_pdf_report"), tagList(icon("file-pdf"), " ", i18n$t("Export PDF")),
                  style = "padding:5px 15px; display:block;")),
                tags$li(downloadLink(ns("download_all_results"), tagList(icon("file-csv"), " ", i18n$t("Export CSV")),
                  style = "padding:5px 15px; display:block;")),
                # Hand the current cost settings to the DoE Desirability module (cost objective)
                tags$li(class = "divider", role = "separator"),
                tags$li(actionLink(ns("send_to_desir"), tagList(icon("share-square"), " ", i18n$t("Send settings to DoE Desirability")),
                  style = "padding:5px 15px; display:block;"))
              ))
          )
        )
      ),
      br(),
      # Help button ile başlık ekle

      box(
        title = div(
          style = "display: flex; align-items: center;",
          span(i18n$t("Cost of Manufacturing")),
          div(uiOutput(ns("com_analysis_HELP"))),
          div(style = "position: absolute; right: 40px;", uiOutput(ns("accordion_toggle_btn")))
        ),
        width = NULL,
        # status = "primary",
        status = "success",
        solidHeader = TRUE,
        collapsible = TRUE,
        # style = "height: calc(100vh - 100px);",#overflow-y: scroll",

        # Accordion for parameter groups
        shinydashboardPlus::accordion(
          id = ns("param_accordion"),


          # Input Data Section
          accordionItem(
            title = div(
              i18n$t("Input Data"),
            ),
            value = "input_data_section",
            collapsed = FALSE,
            # Step 1: Select input type with Load Example button inline
            tags$p(tags$strong(i18n$t("Data Source")),
              input_help(i18n$t("Choose how to provide extraction data. Upload CSV loads a file with time and yield columns. Single Value calculates COM at one specific point. Manual Input lets you type data directly into a table."),
                         title = i18n$t("Data Source"), buttonLabel = i18n$t("OK")),
              style = "margin-top: 10px; margin-bottom: 8px; font-size: 14px; color: #333;"),
            div(style = "display: flex; align-items: baseline; gap: 15px; flex-wrap: wrap;",
              div(style = "margin-bottom: 0;",
                radioButtons(ns("input_type"), NULL,
                  choiceNames = list(i18n$t("Upload CSV"), i18n$t("Single Value"), i18n$t("Manual Input")),
                  choiceValues = c("csv", "single", "text"),
                  selected = defaults$input_type,
                  inline = TRUE
                )
              ),
              actionButton(ns("load_example_data"), i18n$t("Load Example"),
                icon = icon("flask"),
                class = "btn btn-info btn-sm",
                style = "margin-bottom: 15px;"
              ),
              # Published SWE plant (Todd & Baroutian 2017): sets the whole cost case and the SWE energy panel
              with_tooltip(div(style = "display: inline-block; margin-bottom: 15px;",
                actionButton(ns("load_example_swe"), i18n$t("Load SWE example"),
                  icon = icon("tint"), class = "btn btn-info btn-sm")),
                "Subcritical water extraction plant of Todd & Baroutian (2017, J. Clean. Prod. 158:349): 100 t/y of grape-marc extract at 125 °C and 100 bar. Sets the process, cost and SWE energy inputs (single value, SWE).")
            ),

            # Note shown while the Manual Input table holds a curve sent from a Kinetic Modeling module
            # ("Extraction curve: from <model>" + a Clear link that restores the previous input).
            uiOutput(ns("kinetic_curve_note_ui")),

            # CSV file upload with Reload button (only shown in CSV mode)
            conditionalPanel(
              condition = "input.input_type == 'csv'",
              ns = ns,
              uiOutput(ns("csv_file_div")),
              uiOutput(ns("column_validation_message"))
            ),
            
            
            # Data Preview section (shown in CSV and text modes, not single)
            conditionalPanel(
              condition = "input.input_type != 'single'",
              ns = ns,
              tags$p(tags$strong(i18n$t("Data Preview")), style = "margin-top: 15px; margin-bottom: 8px; font-size: 14px; color: #333;"),
              uiOutput(ns("data_preview_ui"))
            ),
            
            # Section 3: Primary Response Settings (combined variable selection + response parameters)
            tags$hr(style = "margin: 15px 0; border-top: 1px dashed #ccc;"),
            tags$p(tags$strong(i18n$t("Primary Response")), style = "margin-top: 10px; margin-bottom: 8px; font-size: 14px; color: #333;"),
            
            # For CSV/text mode: show column selectors (dynamically rendered)
            conditionalPanel(
              condition = "input.input_type != 'single'",
              ns = ns,
              uiOutput(ns("primary_response_ui"))
            ),
            
            # For single mode only: show response value, time, name, unit, etc.
            conditionalPanel(
              condition = "input.input_type == 'single'",
              ns = ns,
              fluidRow(
                column(4, numericInput(ns("single_yield"),
                  tags$span(i18n$t("Response"),
                    input_help(i18n$t("Measured yield or response value at the specified extraction time."),
                               title = i18n$t("Response"), buttonLabel = i18n$t("OK"))), value = defaults$single_yield, min = 0)),
                column(4,
                  textInput(ns("response_name"),
                    tags$span(i18n$t("Response Name"),
                      input_help(i18n$t("A descriptive name for the primary response (e.g. Total Extract, Beta-Carotene). Shown in results tables and plots."),
                                 title = i18n$t("Response Name"), buttonLabel = i18n$t("OK"))), value = defaults$response_name %||% "Primary")
                ),
                column(4, 
                  selectInput(ns("response_unit_single"),
                    tags$span(i18n$t("Response Unit"),
                      input_help(i18n$t("Unit of the response data. Grams for absolute mass, percent or permille for yield relative to raw material."),
                                 title = i18n$t("Response Unit"), buttonLabel = i18n$t("OK"))),
                    choices = c("%" = "percent", "g" = "g", "kg" = "kg"),
                    selected = defaults$response_unit %||% "percent"
                  )
                )
              ),
              fluidRow(
                column(4, uiOutput(ns("single_time_ui"))),
                column(4,
                  numericInput(ns("dilfac_single"),
                    tags$span(i18n$t("Dilution Factor"),
                      input_help(i18n$t("Factor by which the extract is diluted during analysis. The measured response is multiplied by this factor to obtain the true yield."),
                                 title = i18n$t("Dilution Factor"), buttonLabel = i18n$t("OK"))), value = defaults$dilfac, min = 0)
                ),
                column(4,
                  numericInput(ns("pr_sale_single"),
                    tags$span(i18n$t("Sales Price (USD/kg)"),
                      input_help(i18n$t("Selling price of the extract in US dollars per kilogram. Used to calculate revenue and payback period."),
                                 title = i18n$t("Sales Price"), buttonLabel = i18n$t("OK"))), value = defaults$pr_sale, min = 0)
                )
              )
            ),
            
            # Section 4: Additional Responses (dynamically rendered based on data availability)
            uiOutput(ns("additional_responses_section_ui"))
          ),

          # Calculation Mode
          accordionItem(
            title = div(
              i18n$t("Calculation Mode")
            ),
            value = "calc_mode",
            collapsed = TRUE,
            fluidRow(
            ),
            # Process Type Selection
            fluidRow(
              column(12,
                uiOutput(ns("comode_ui"))
              )
            ),
            tags$hr(style = "margin: 10px 0;"),
            # CO2 Density Equation of State
            fluidRow(
              column(12,
                tags$p(tags$strong(i18n$t("CO2 Density Equation of State")),
                  input_help(i18n$t("Equation of state used to compute CO2 density. Bender is fast and accurate over a wide range; Span-Wagner is the IUPAC/NIST reference equation, more accurate near the critical point."),
                             title = i18n$t("Equation of State"), buttonLabel = i18n$t("OK")),
                  style = "margin-top: 10px; margin-bottom: 8px; font-size: 14px; color: #333;"),
                radioButtons(ns("eos"), NULL,
                  choiceNames = list(i18n$t("Bender"), i18n$t("Span-Wagner")),
                  choiceValues = c("bender", "spanwagner"),
                  selected = "bender", inline = TRUE)
              )
            ),
            tags$hr(style = "margin: 10px 0;"),
            # COM Equation Section
            fluidRow(
              column(12,
                tags$label(i18n$t("COM Calculation Method"), class = "control-label", style = "font-weight: bold;"),
                uiOutput(ns("use_coefs_ui")),
                # Dynamic equation display with inline coefficient inputs
                uiOutput(ns("com_equation_display"))
              )
            ),
            tags$hr(style = "margin: 10px 0;"),
            # Currency: labels only (every amount is taken to be in the chosen currency; nothing is converted)
            fluidRow(
              column(8,
                radioButtons(ns("currency"),
                  tags$span(i18n$t("Currency"),
                    hlp("Currency used in all labels, tables, plots and exports of this module. Only the labels change: every amount you enter is taken to be in this currency and nothing is converted.", "Currency")),
                  choiceNames = list("USD", "EUR", "TRY", "RUB", "GBP", "CNY", i18n$t("Other")),
                  choiceValues = c("USD", "EUR", "TRY", "RUB", "GBP", "CNY", "other"),
                  selected = defaults$currency %||% "USD", inline = TRUE)),
              column(4,
                conditionalPanel(condition = "input.currency == 'other'", ns = ns,
                  textInput(ns("currency_other"), i18n$t("Currency code (3 letters)"),
                            value = defaults$currency_other %||% "", placeholder = "CHF")))
            )
          ),

          # General Parameters
          accordionItem(
            title = div(
              i18n$t("General Parameters"),
            ),
            value = "gen_params",
            collapsed = TRUE,
            fluidRow(
              column(6, numericInput(ns("volex"),
                tags$span(i18n$t("Extractor Volume (L)"),
                  input_help(i18n$t("Internal volume of each extraction vessel in liters. Used to calculate apparent density, bed geometry, and equipment purchase cost."),
                             title = i18n$t("Extractor Volume"), buttonLabel = i18n$t("OK"))), value = defaults$volex, min = 0)),
              column(6, uiOutput(ns("load_input_ui"))),
              column(6, uiOutput(ns("pres_input_ui"))),
              column(6, uiOutput(ns("temp_input_ui"))),
              column(6, uiOutput(ns("flow_input_ui"))),
              column(6, numericInput(ns("csol_flow"),
                tags$span(i18n$t("Co-Solvent Flow (mL/min)"),
                  input_help(i18n$t("Volumetric flow rate of co-solvent (e.g. ethanol) in mL/min. Set to 0 if no co-solvent is used."),
                             title = i18n$t("Co-Solvent Flow"), buttonLabel = i18n$t("OK"))), value = defaults$csol_flow, min = 0)),
              column(6, uiOutput(ns("extime_input_ui"))),
              column(6, uiOutput(ns("cosol_loss_input_ui"))),
              column(6, uiOutput(ns("msol_loss_frac_input_ui"))),
              column(6, uiOutput(ns("moisture_content_input_ui")))
            )
          ),

          # Other parameters
          accordionItem(
            title = div(
              i18n$t("Other parameters")
            ),
            value = "other_params",
            collapsed = TRUE,
            # Auxiliary Material Parameters (Dynamic)
            tags$label(i18n$t("Auxiliary Materials"), style = "font-weight: bold; margin-bottom: 5px; display: block;"),
            div(id = ns("aux_materials_container"),
              # Dynamic auxiliary material inputs will be inserted here
              uiOutput(ns("aux_materials_ui"))
            ),
            fluidRow(
              column(12,
                actionButton(ns("add_aux_material"), i18n$t("Add Material"), icon = icon("plus"), class = "btn-success btn-sm", style = "margin-bottom: 10px;")
              )
            ),
            # Flow Measurement Parameters
            tags$hr(style = "margin: 10px 0; border-top: 1px dashed #ccc;"),
            tags$label(i18n$t("Flow Measurement Parameters"), style = "font-weight: bold; margin-bottom: 5px; display: block;"),
            fluidRow(
              column(12, uiOutput(ns("flowpar_auto_ui")))
            ),
            fluidRow(
              column(6, uiOutput(ns("flowpar_pres_input_ui"))),
              column(6, uiOutput(ns("flowpar_temp_input_ui")))
            )
          ),

          # Cost of Raw Materials
          accordionItem(
            title = div(
              i18n$t("Cost of Raw Materials")
            ),
            value = "crm_params",
            collapsed = TRUE,
            fluidRow(
              column(6, uiOutput(ns("bh_input_ui"))),
              column(6, uiOutput(ns("id_input_ui"))),
              column(6, numericInput(ns("pr_mat"),
                tags$span(i18n$t("Raw Material Price (USD/kg)"),
                  input_help(i18n$t("Purchase price of the raw material in US dollars per kilogram. The largest contributor to the Cost of Raw Materials (CRM)."),
                             title = i18n$t("Material Price"), buttonLabel = i18n$t("OK"))), value = defaults$pr_mat, min = 0)),
              column(6, numericInput(ns("pr_msol"),
                tags$span(i18n$t("Main Solvent Price (USD/kg)"),
                  input_help(i18n$t("Purchase price of the main solvent (CO2) per kilogram. Only the non-recovered fraction is costed."),
                             title = i18n$t("Solvent Price"), buttonLabel = i18n$t("OK"))), value = defaults$pr_msol, min = 0)),
              column(6, numericInput(ns("pr_csol"),
                tags$span(i18n$t("Co-solvent Price (USD/kg)"),
                  input_help(i18n$t("Purchase price of the co-solvent per kilogram. Only the lost fraction (set in Other Parameters) is costed."),
                             title = i18n$t("Co-solvent Price"), buttonLabel = i18n$t("OK"))), value = defaults$pr_csol, min = 0)),
              column(6, uiOutput(ns("recp_input_ui"))),
              column(6, uiOutput(ns("rect_input_ui"))),
              column(6, uiOutput(ns("sept_input_ui")))
            )
          ),

          # Cost of Utilities
          accordionItem(
            title = div(
              i18n$t("Cost of Utilities"),
            ),
            value = "cut_params",
            collapsed = TRUE,
            fluidRow(
              column(6, numericInput(ns("pw_main"),
                tags$span(i18n$t("Main Power (kW)"),
                  input_help(i18n$t("Power consumption of the main extraction system (pump, heater, cooler) in kilowatts. The primary contributor to the Cost of Utilities (CUT)."),
                             title = i18n$t("Main Power"), buttonLabel = i18n$t("OK"))), value = defaults$pw_main, min = 0)),
              column(6, numericInput(ns("pr_kwh"),
                tags$span(i18n$t("Energy Price (USD/kWh)"),
                  input_help(i18n$t("Electricity cost in US dollars per kilowatt-hour. Applied to all power-consuming operations."),
                             title = i18n$t("Energy Price"), buttonLabel = i18n$t("OK"))), value = defaults$pr_kwh, min = 0)),
              column(6, numericInput(ns("pw_dry"),
                tags$span(i18n$t("Drying Power (kW)"),
                  input_help(i18n$t("Power consumption of the drying equipment in kilowatts."),
                             title = i18n$t("Drying Power"), buttonLabel = i18n$t("OK"))), value = defaults$pw_dry, min = 0)),
              column(6, numericInput(ns("cap_dry"),
                tags$span(i18n$t("Drying Capacity (kg/h)"),
                  input_help(i18n$t("Processing capacity of the dryer in kilograms per hour."),
                             title = i18n$t("Drying Capacity"), buttonLabel = i18n$t("OK"))), value = defaults$cap_dry, min = 0)),
              column(6, numericInput(ns("pw_com"),
                tags$span(i18n$t("Comminution Power (kW)"),
                  input_help(i18n$t("Power consumption of the grinding/milling equipment in kilowatts."),
                             title = i18n$t("Comminution Power"), buttonLabel = i18n$t("OK"))), value = defaults$pw_com, min = 0)),
              column(6, numericInput(ns("cap_com"),
                tags$span(i18n$t("Comminution Capacity (kg/h)"),
                  input_help(i18n$t("Processing capacity of the grinder/mill in kilograms per hour."),
                             title = i18n$t("Comminution Capacity"), buttonLabel = i18n$t("OK"))), value = defaults$cap_com, min = 0)),
              column(6, numericInput(ns("pw_evap"),
                tags$span(i18n$t("Evaporation Power (kW)"),
                  input_help(i18n$t("Power consumption of the evaporation/solvent recovery unit in kilowatts."),
                             title = i18n$t("Evaporation Power"), buttonLabel = i18n$t("OK"))), value = defaults$pw_evap, min = 0)),
              column(6, numericInput(ns("cap_evap"),
                tags$span(i18n$t("Evaporation Capacity (kg/h)"),
                  input_help(i18n$t("Processing capacity of the evaporator in kilograms per hour."),
                             title = i18n$t("Evaporation Capacity"), buttonLabel = i18n$t("OK"))), value = defaults$cap_evap, min = 0))
            ),
            # Power ratings from the SFE energy model (Energy & CO2 tab -> "Use as utility power inputs")
            div(style = "margin-top: -5px; margin-bottom: 8px; font-size: 12px;",
              actionLink(ns("energy_goto"), tagList(icon("bolt"), " ", i18n$t("Estimate power from the energy model"))))
          ),

          # Cost of Labor
          accordionItem(
            title = div(
              i18n$t("Cost of Labor"),
            ),
            value = "col_params",
            collapsed = TRUE,
            fluidRow(
              column(6, numericInput(ns("oper"),
                tags$span(i18n$t("Number of Operators"),
                  input_help(i18n$t("Number of personnel operating the extraction system per shift. Used to calculate the Cost of Labor (COL)."),
                             title = i18n$t("Operators"), buttonLabel = i18n$t("OK"))), value = defaults$oper, min = 0)),
              column(6, numericInput(ns("whr"),
                tags$span(i18n$t("Shift Duration (hours)"),
                  input_help(i18n$t("Duration of one work shift in hours."),
                             title = i18n$t("Shift Duration"), buttonLabel = i18n$t("OK"))), value = defaults$whr, min = 0)),
              column(6, numericInput(ns("shifts"),
                tags$span(i18n$t("Number of Shifts"),
                  input_help(i18n$t("Number of work shifts per day."),
                             title = i18n$t("Shifts"), buttonLabel = i18n$t("OK"))), value = defaults$shifts, min = 0)),
              column(6, numericInput(ns("wage"),
                tags$span(i18n$t("Monthly Wage (USD)"),
                  input_help(i18n$t("Monthly salary per operator in US dollars."),
                             title = i18n$t("Wage"), buttonLabel = i18n$t("OK"))), value = defaults$wage, min = 0)),
              column(6, numericInput(ns("wdays"),
                tags$span(i18n$t("Working Days (monthly)"),
                  input_help(i18n$t("Number of working days per month."),
                             title = i18n$t("Working Days"), buttonLabel = i18n$t("OK"))), value = defaults$wdays, min = 0))
            )
          ),

          # Fixed Costs and Tax Rate
          accordionItem(
            title = div(
              i18n$t("Fixed Costs and Tax Rate"),
            ),
            value = "fci_params",
            collapsed = TRUE,
            fluidRow(
              column(6, numericInput(ns("capex"),
                tags$span(i18n$t("Capital Investment (USD)"),
                  input_help(i18n$t("Total capital expenditure (CAPEX) for the extraction system in US dollars. Can be estimated automatically using Turton et al. coefficients."),
                             title = i18n$t("CAPEX"), buttonLabel = i18n$t("OK"))), value = defaults$capex, min = 0),
                # CAPEX estimator (capex_estimate) and multi-extractor schedule (vessel_schedule) modals
                div(style = "margin-top: -10px; margin-bottom: 10px; font-size: 12px;",
                  actionLink(ns("capex_estimate_open"), tagList(icon("calculator"), " ", i18n$t("Estimate CAPEX"))),
                  HTML("&nbsp;&middot;&nbsp;"),
                  actionLink(ns("schedule_open"), tagList(icon("calendar-alt"), " ", i18n$t("Plant schedule"))))),
              column(6, numericInput(ns("maint"),
                tags$span(i18n$t("Maintenance Cost (USD/month)"),
                  input_help(i18n$t("Monthly maintenance and repair costs in US dollars."),
                             title = i18n$t("Maintenance"), buttonLabel = i18n$t("OK"))), value = defaults$maint, min = 0)),
              column(6, numericInput(ns("other"),
                tags$span(i18n$t("Other Fixed Costs (USD/month)"),
                  input_help(i18n$t("Other monthly fixed costs such as insurance, rent, and administrative overhead."),
                             title = i18n$t("Other Costs"), buttonLabel = i18n$t("OK"))), value = defaults$other, min = 0)),
              column(6, uiOutput(ns("depr_input_ui"))),
              column(6, uiOutput(ns("taxrate_input_ui")))
            )
          )
        )

        # Calculation button
      )
    ),

    # Right Panel - Results
    column(
      width = 7,
      tabBox(
        id = ns("results_tabs"),
        width = NULL,
        height = "calc(100vh - 100px)",
        
        # Tab 1 - Detailed Results (MOVED TO FIRST POSITION)
        tabPanel(
          title = i18n$t("Detailed Results"),
          value = "detailed",
          # Placeholder when no results
          conditionalPanel(
            condition = "!output.show_export_all_results",
            ns = ns,
            div(
              style = "text-align: center; padding: 50px; color: #888;",
              icon("list-alt", style = "font-size: 48px; margin-bottom: 15px;"),
              h4(i18n$t("Output data will appear here")),
              p(i18n$t("Select the parameters and run the calculation to see results."))
            )
          ),
          # Actual content when results are available
          conditionalPanel(
            condition = "output.show_export_all_results",
            ns = ns,
            
            # (The Export CSV / Generate PDF buttons were moved out of the output tab into the Export
            #  dropdown beside Calculate — same download handlers, contextual on a completed calculation.)

            # Time selection slider (only shown for multi-value data)
            conditionalPanel(
              condition = "output.has_multi_data",
              ns = ns,
              fluidRow(
                column(12, sliderInput(ns("time_slider_detailed"), i18n$t("Select Process Time (min)"),
                  min = 0, max = 1, value = 0.5, step = 1, width = "100%"
                )),
                column(12, uiOutput(ns("optimal_time_buttons_detailed")))
              )
            ),
            
            # Cost Breakdown Overview - Charts Row
            fluidRow(
              # Pie Chart for COM Components
              box(
                title = plot_box_title(i18n$t("Cost of Manufacturing Breakdown"), "com_pie_chart", "export_com_breakdown_csv"),
                width = 5,
                status = "primary",
                solidHeader = TRUE,
                plotlyOutput(ns("com_pie_chart"), height = "350px")
              ),
              # Horizontal Bar Chart for Cost Categories
              box(
                title = plot_box_title(i18n$t("Monthly Cost Summary"), "cost_waterfall_chart", "export_cost_summary_csv"),
                width = 7,
                status = "primary",
                solidHeader = TRUE,
                plotlyOutput(ns("cost_waterfall_chart"), height = "350px")
              )
            ),
            
            # Summary Cards Row
            fluidRow(
              column(12,
                box(
                  title = i18n$t("Cost Components at a Glance"),
                  width = NULL,
                  status = "info",
                  solidHeader = TRUE,
                  collapsible = TRUE,
                  collapsed = FALSE,
                  fluidRow(
                    valueBoxOutput(ns("crm_value_box"), width = 3),
                    valueBoxOutput(ns("cut_value_box"), width = 3),
                    valueBoxOutput(ns("col_value_box"), width = 3),
                    valueBoxOutput(ns("fci_value_box"), width = 3)
                  )
                )
              )
            ),
            
            # Detailed Tables in Accordion
            fluidRow(
              column(12,
                box(
                  title = i18n$t("Detailed Cost Breakdown"),
                  width = NULL,
                  status = "primary",
                  solidHeader = TRUE,
                  collapsible = TRUE,
                  
                  # Materials & Requirements Section
                  shinydashboardPlus::accordion(
                    id = ns("detailed_accordion"),
                    
                    # Production Overview
                    accordionItem(
                      title = i18n$t("Production Overview"),
                      value = "production_overview",
                      collapsed = TRUE,
                      DT::dataTableOutput(ns("production_table")),
                      # Per-response extract breakdown (shown when multiple responses)
                      uiOutput(ns("per_response_extract_ui")),
                      br()
                    ),
                    
                    # Raw Materials (CRM Components)
                    accordionItem(
                      title = i18n$t("Cost of Raw Materials (CRM)"),
                      value = "crm_details",
                      collapsed = TRUE,
                      DT::dataTableOutput(ns("crm_table")),
                      br()
                    ),
                    
                    # Utilities (CUT Components)
                    accordionItem(
                      title = i18n$t("Cost of Utilities (CUT)"),
                      value = "cut_details",
                      collapsed = TRUE,
                      DT::dataTableOutput(ns("cut_table")),
                      br()
                    ),
                    
                    # COL & FMC
                    accordionItem(
                      title = i18n$t("Cost of Labour (COL) and Fixed Manufacturing Costs (FMC)"),
                      value = "col_fmc_details",
                      collapsed = TRUE,
                      DT::dataTableOutput(ns("col_fmc_table")),
                      br()
                    ),
                    
                    # Financial Results
                    accordionItem(
                      title = i18n$t("Financial Results"),
                      value = "financial_results",
                      collapsed = TRUE,
                      DT::dataTableOutput(ns("financial_table")),
                      # Per-response revenue breakdown (shown when multiple responses)
                      uiOutput(ns("per_response_revenue_ui")),
                      br()
                    )
                  )
                )
              )
            ),
            
            # Input Parameters Section
            fluidRow(
              column(12,
                box(
                  title = i18n$t("Input Parameters"),
                  width = NULL,
                  status = "warning",
                  solidHeader = TRUE,
                  collapsible = TRUE,
                  collapsed = TRUE,
                  
                  shinydashboardPlus::accordion(
                    id = ns("input_params_accordion"),
                    
                    # General Parameters
                    accordionItem(
                      title = i18n$t("General Parameters"),
                      value = "input_general",
                      collapsed = TRUE,
                      DT::dataTableOutput(ns("input_general_table")),
                      br()
                    ),
                    
                    # Cost of Raw Materials Parameters
                    accordionItem(
                      title = i18n$t("Raw Material Parameters"),
                      value = "input_crm",
                      collapsed = TRUE,
                      DT::dataTableOutput(ns("input_crm_table")),
                      br()
                    ),
                    
                    # Cost of Utilities Parameters
                    accordionItem(
                      title = i18n$t("Utility Parameters"),
                      value = "input_cut",
                      collapsed = TRUE,
                      DT::dataTableOutput(ns("input_cut_table")),
                      br()
                    ),
                    
                    # Labour Parameters
                    accordionItem(
                      title = i18n$t("Labour Parameters"),
                      value = "input_col",
                      collapsed = TRUE,
                      DT::dataTableOutput(ns("input_col_table")),
                      br()
                    ),
                    
                    # Fixed Costs Parameters
                    accordionItem(
                      title = i18n$t("Fixed Cost Parameters"),
                      value = "input_fci",
                      collapsed = TRUE,
                      DT::dataTableOutput(ns("input_fci_table")),
                      br()
                    )
                  )
                )
              )
            )
          )
        ),
        
        # Tab 2 - General Results
        tabPanel(
          title = i18n$t("General Results"),
          value = "general",
          # Placeholder when no results
          conditionalPanel(
            condition = "!output.show_export_all_results",
            ns = ns,
            div(
              style = "text-align: center; padding: 50px; color: #888;",
              icon("chart-line", style = "font-size: 48px; margin-bottom: 15px;"),
              h4(i18n$t("Output data will appear here")),
              p(i18n$t("Select the parameters and run the calculation to see results."))
            )
          ),
          # Actual content when results are available
          conditionalPanel(
            condition = "output.show_export_all_results",
            ns = ns,

            # Info boxes for key metrics
            fluidRow(
              infoBoxOutput(ns("extract_box"), width = 6),
              infoBoxOutput(ns("profit_box"), width = 6)
            ),
            fluidRow(
              infoBoxOutput(ns("margin_box"), width = 6),
              infoBoxOutput(ns("payback_box"), width = 6)
            ),
            tags$p(
              i18n$t("*MONTHLY"),
              style = "font-size: 15px; color: grey;"
            ),

            # Time selection slider
            conditionalPanel(
              condition = "output.has_multi_data",
              ns = ns,
              fluidRow(
                column(12, sliderInput(ns("time_slider"), i18n$t("Select Process Time (min)"),
                  min = 0, max = 1, value = 0.5, step = 1, width = "100%"
                )),
                column(12, uiOutput(ns("optimal_time_buttons")))
              )
            ),

            # ROI and Payback Chart
            fluidRow(
              box(
                title = i18n$t("5-Year ROI and Payback Period"),
                width = NULL,
                status = "primary",
                solidHeader = TRUE,
                plotlyOutput(ns("roi_plot"), height = "300px")
              )
            ),

            # Monthly Table
            fluidRow(
              box(
                title = i18n$t("Monthly Table"),
                width = NULL,
                status = "primary",
                solidHeader = TRUE,
                DT::dataTableOutput(ns("roi_monthly_table")),
                br()
              )
            )
          )
        ),


        # Tab 3 - Plot Analysis
        tabPanel(
          title = i18n$t("Optimal Performance Window"),
          value = "plot_analysis",
          # Placeholder when no results
          conditionalPanel(
            condition = "!output.show_export_all_results",
            ns = ns,
            div(
              style = "text-align: center; padding: 50px; color: #888;",
              icon("chart-area", style = "font-size: 48px; margin-bottom: 15px;"),
              h4(i18n$t("Output data will appear here")),
              p(i18n$t("Select the parameters and run the calculation to see results."))
            )
          ),
          # Actual content when results are available
          conditionalPanel(
            condition = "output.show_export_all_results",
            ns = ns,
            conditionalPanel(
              condition = "!output.has_multi_data",
              ns = ns,
              h4(i18n$t("Plots are available only when multiple time-yield data points are provided."))
            ),
            conditionalPanel(
              condition = "output.has_multi_data",
              ns = ns,
              fluidRow(
                box(
                  title = plot_box_title(i18n$t("Payback Plot"), "payback_plot", "export_payback_csv"),
                  width = NULL,
                  status = "primary",
                  solidHeader = TRUE,
                  plotlyOutput(ns("payback_plot"), height = "300px"),
                  uiOutput(ns("payback_y_range_ui"))
                )
              ),
              fluidRow(
                box(
                  title = plot_box_title(i18n$t("Specific Cost Plot"), "sc_plot", "export_sc_csv"),
                  width = NULL,
                  status = "primary",
                  solidHeader = TRUE,
                  plotlyOutput(ns("sc_plot"), height = "300px"),
                  uiOutput(ns("sc_y_range_ui"))
                )
              )
            )
          )
        ),
        # Tab 4 - Performance Overview
        tabPanel(
          title = i18n$t("Performance Overview"),
          value = "performance_overview",
          # Placeholder when no results
          conditionalPanel(
            condition = "!output.show_export_all_results",
            ns = ns,
            div(
              style = "text-align: center; padding: 50px; color: #888;",
              icon("table", style = "font-size: 48px; margin-bottom: 15px;"),
              h4(i18n$t("Output data will appear here")),
              p(i18n$t("Select the parameters and run the calculation to see results."))
            )
          ),
          # Actual content when results are available
          conditionalPanel(
            condition = "output.show_export_all_results",
            ns = ns,
            conditionalPanel(
              condition = "output.has_multi_data",
              ns = ns,
              box(
                title = i18n$t("Performance Overview"),
                width = NULL,
                status = "primary",
                solidHeader = TRUE,
                DT::dataTableOutput(ns("performance_overview_table")),
                br()
              )
            ),
            conditionalPanel(
              condition = "!output.has_multi_data",
              ns = ns,
              h4(i18n$t("This overview is available only when multiple time-yield data points are provided."))
            )
          )
        ),

        # Tab 5 - Investment appraisal (com_cashflow) + optional second stage on the residue (biorefinery_com)
        tabPanel(
          title = i18n$t("Investment"),
          value = "investment",
          conditionalPanel(
            condition = "!output.show_export_all_results",
            ns = ns,
            div(
              style = "text-align: center; padding: 50px; color: #888;",
              icon("piggy-bank", style = "font-size: 48px; margin-bottom: 15px;"),
              h4(i18n$t("Output data will appear here")),
              p(i18n$t("Select the parameters and run the calculation to see results."))
            )
          ),
          conditionalPanel(
            condition = "output.show_export_all_results",
            ns = ns,
            box(
              title = i18n$t("Investment assumptions"),
              width = NULL, status = "primary", solidHeader = TRUE, collapsible = TRUE,
              fluidRow(
                column(3, numericInput(ns("inv_life"),
                  tags$span(i18n$t("Project life (years)"), hlp("Number of operating years appraised. Cash flows are annual; year 0 is the capital investment.", "Project life")),
                  value = defaults$inv_life %||% 10, min = 1, max = 50, step = 1)),
                column(3, numericInput(ns("inv_rate"),
                  tags$span(i18n$t("Discount rate (%)"), hlp("Rate used to discount future cash flows (cost of capital or required return). The NPV is the sum of the discounted cash flows.", "Discount rate")),
                  value = defaults$inv_rate %||% 10, min = 0, max = 100, step = 0.5)),
                column(3, numericInput(ns("inv_tax"),
                  tags$span(i18n$t("Corporate tax rate (%)"), hlp("Income tax on the annual profit after depreciation. Independent of the tax rate used for the monthly net profit.", "Corporate tax rate")),
                  value = defaults$inv_tax %||% 20, min = 0, max = 99, step = 1)),
                column(3, numericInput(ns("inv_dep_years"),
                  tags$span(i18n$t("Depreciation period (years)"), hlp("Straight-line depreciation period of the capital investment (less salvage) for tax purposes.", "Depreciation period")),
                  value = defaults$inv_dep_years %||% 10, min = 1, max = 50, step = 1))
              ),
              fluidRow(
                column(3, numericInput(ns("inv_wc"),
                  tags$span(i18n$t("Working capital (% of revenue)"), hlp("Stock and receivables tied up in the business, as a share of annual revenue. Invested one year ahead and recovered at the end of the project.", "Working capital")),
                  value = defaults$inv_wc %||% 10, min = 0, max = 99, step = 1)),
                column(3, numericInput(ns("inv_salvage"),
                  tags$span(i18n$t("Salvage value (USD)"), hlp("Resale value of the plant at the end of the project life (between 0 and the capital investment).", "Salvage value")),
                  value = defaults$inv_salvage %||% 0, min = 0)),
                column(3, textInput(ns("inv_ramp"),
                  tags$span(i18n$t("Ramp-up utilisation (%)"), hlp("Capacity utilisation of the first years, separated by commas (e.g. 60, 85 = 60% in year 1, 85% in year 2, full output afterwards). Revenue and variable costs scale with utilisation; fixed costs do not.", "Ramp-up utilisation")),
                  value = defaults$inv_ramp %||% "100")),
                column(3, checkboxInput(ns("inv_loss_carry"), i18n$t("Carry tax losses forward"),
                                        value = isTRUE(defaults$inv_loss_carry %||% TRUE)))
              ),
              fluidRow(
                column(3, numericInput(ns("inv_esc_rev"),
                  tags$span(i18n$t("Price escalation (%/year)"), hlp("Annual change of the sales price (and so of revenue).", "Price escalation")),
                  value = defaults$inv_esc_rev %||% 0, step = 0.5)),
                column(3, numericInput(ns("inv_esc_cost"),
                  tags$span(i18n$t("Cost escalation (%/year)"), hlp("Annual change of the cash operating costs.", "Cost escalation")),
                  value = defaults$inv_esc_cost %||% 0, step = 0.5)),
                column(6,
                  conditionalPanel(condition = "output.has_multi_data", ns = ns,
                    selectInput(ns("inv_time"),
                      tags$span(i18n$t("Evaluate at extraction time"), hlp("Extraction time whose monthly economics are appraised. By default the time with the highest NPV is selected.", "Evaluate at extraction time")),
                      choices = NULL, width = "100%")))
              )
            ),
            uiOutput(ns("inv_kpis")),
            uiOutput(ns("inv_note")),
            fluidRow(
              box(title = plot_box_title(i18n$t("Cumulative discounted cash flow"), "inv_dcf_plot", "export_inv_cashflow_csv"),
                  width = NULL, status = "primary", solidHeader = TRUE,
                  plotlyOutput(ns("inv_dcf_plot"), height = "320px"))
            ),
            conditionalPanel(
              condition = "output.has_multi_data",
              ns = ns,
              fluidRow(
                box(title = plot_box_title(i18n$t("NPV vs extraction time"), "inv_npv_plot", "export_inv_npv_csv"),
                    width = NULL, status = "primary", solidHeader = TRUE,
                    plotlyOutput(ns("inv_npv_plot"), height = "300px"))
              )
            ),
            fluidRow(
              box(title = i18n$t("Annual cash flow"), width = NULL, status = "primary", solidHeader = TRUE,
                  collapsible = TRUE,
                  DT::dataTableOutput(ns("inv_cf_table")), br())
            ),
            # Optional second stage processing the stage-1 residue (e.g. SWE after SFE)
            fluidRow(
              box(
                title = i18n$t("Second stage on residue (biorefinery)"),
                width = NULL, status = "info", solidHeader = TRUE, collapsible = TRUE, collapsed = TRUE,
                tags$p(style = "color: #555; font-size: 13px;",
                  i18n$t("Stage 1 is the current scenario at the extraction time selected above; stage 2 processes its residue (load = stage-1 residue per batch, raw material free of charge, no drying or milling). Each stage is a separate production line with its own capital, labour and utilities.")),
                fluidRow(
                  column(4, radioButtons(ns("bio_mode"), i18n$t("Second-stage process"),
                    choiceNames = list(i18n$t("Subcritical water (SWE)"), i18n$t("SFE / CO2 + ethanol")),
                    choiceValues = c("swe", "sfe"), selected = defaults$bio_mode %||% "swe")),
                  column(4, textInput(ns("bio_label"), i18n$t("Stage-2 label"), value = defaults$bio_label %||% "SWE")),
                  column(4, numericInput(ns("bio_time"), i18n$t("Extraction time (min)"), value = defaults$bio_time %||% 60, min = 1)),
                  column(4, numericInput(ns("bio_yield"),
                    tags$span(i18n$t("Yield (% of residue)"), hlp("Stage-2 extract yield as a percentage of the residue loaded into stage 2.", "Yield (% of residue)")),
                    value = defaults$bio_yield %||% 15, min = 0)),
                  column(4, numericInput(ns("bio_pr_sale"), i18n$t("Sales Price (USD/kg)"), value = defaults$bio_pr_sale %||% 25, min = 0)),
                  column(4, numericInput(ns("bio_pres"), i18n$t("Pressure (bar)"), value = defaults$bio_pres %||% 50, min = 1)),
                  column(4, numericInput(ns("bio_temp"), i18n$t("Temperature (°C)"), value = defaults$bio_temp %||% 160)),
                  column(4, numericInput(ns("bio_flow"), i18n$t("Solvent flow (mL/min)"), value = defaults$bio_flow %||% 3000, min = 0)),
                  column(4, numericInput(ns("bio_extime"), i18n$t("Cycle overhead time (min)"), value = defaults$bio_extime %||% 30, min = 0)),
                  column(4, numericInput(ns("bio_pr_msol"), i18n$t("Main Solvent Price (USD/kg)"), value = defaults$bio_pr_msol %||% 0.01, min = 0)),
                  column(4, numericInput(ns("bio_csol_flow"), i18n$t("Co-Solvent Flow (mL/min)"), value = defaults$bio_csol_flow %||% 0, min = 0)),
                  column(4, numericInput(ns("bio_pr_csol"), i18n$t("Co-solvent Price (USD/kg)"), value = defaults$bio_pr_csol %||% 2, min = 0)),
                  column(4, numericInput(ns("bio_pw_main"), i18n$t("Main Power (kW)"), value = defaults$bio_pw_main %||% 25, min = 0)),
                  column(4, numericInput(ns("bio_capex"), i18n$t("Capital Investment (USD)"), value = defaults$bio_capex %||% 150000, min = 0)),
                  column(4, numericInput(ns("bio_oper"), i18n$t("Number of Operators"), value = defaults$bio_oper %||% 1, min = 0))
                ),
                actionButton(ns("bio_run"), i18n$t("Run two-stage analysis"), icon = icon("play"),
                             class = "btn btn-primary", style = "color: white; margin-bottom: 10px;"),
                uiOutput(ns("bio_note")),
                plotlyOutput(ns("bio_plot"), height = "340px"),
                DT::dataTableOutput(ns("bio_table"))
              )
            )
          )
        ),

        # Tab 6 - Sensitivity (com_sensitivity tornado) and Monte Carlo risk (com_montecarlo)
        tabPanel(
          title = i18n$t("Sensitivity & Risk"),
          value = "risk",
          conditionalPanel(
            condition = "!output.show_export_all_results",
            ns = ns,
            div(
              style = "text-align: center; padding: 50px; color: #888;",
              icon("random", style = "font-size: 48px; margin-bottom: 15px;"),
              h4(i18n$t("Output data will appear here")),
              p(i18n$t("Select the parameters and run the calculation to see results."))
            )
          ),
          conditionalPanel(
            condition = "output.show_export_all_results",
            ns = ns,
            uiOutput(ns("risk_point_note")),
            box(
              title = i18n$t("Tornado sensitivity"),
              width = NULL, status = "primary", solidHeader = TRUE, collapsible = TRUE,
              fluidRow(
                column(6, selectizeInput(ns("sens_vars"),
                  tags$span(i18n$t("Inputs to vary"), hlp("Each input is varied one at a time to its low and high value while all others stay at their base value.", "Inputs to vary")),
                  choices = NULL, multiple = TRUE, width = "100%")),
                column(3, sliderInput(ns("sens_delta"), i18n$t("Variation (\u00b1%)"), min = 5, max = 50,
                                      value = defaults$sens_delta %||% 20, step = 5)),
                column(3, radioButtons(ns("sens_metric"), i18n$t("Metric"),
                  choiceNames = list(i18n$t("NPV"), i18n$t("Specific cost"), i18n$t("Monthly profit")),
                  choiceValues = c("NPV", "SC_per_kg", "monthly_profit"), selected = defaults$sens_metric %||% "NPV"))
              ),
              actionButton(ns("sens_run"), i18n$t("Run sensitivity"), icon = icon("play"),
                           class = "btn btn-primary", style = "color: white; margin-bottom: 10px;"),
              plotlyOutput(ns("sens_plot"), height = "380px"),
              DT::dataTableOutput(ns("sens_table"))
            ),
            box(
              title = i18n$t("Monte Carlo risk analysis"),
              width = NULL, status = "primary", solidHeader = TRUE, collapsible = TRUE,
              fluidRow(
                column(12, selectizeInput(ns("mc_vars"),
                  tags$span(i18n$t("Uncertain inputs (up to 6)"), hlp("Choose the uncertain inputs and their distributions. With \u00b1% the limits are relative to the base value; with Absolute they are values of the input itself (the base value is the mode of a triangular and the mean of a normal distribution). Yield and the financial rates are always relative.", "Uncertain inputs")),
                  choices = NULL, multiple = TRUE, options = list(maxItems = 6), width = "100%"))
              ),
              uiOutput(ns("mc_dist_ui")),
              fluidRow(
                column(4, numericInput(ns("mc_n"), i18n$t("Number of draws"), value = defaults$mc_n %||% 1000,
                                       min = 100, max = 20000, step = 100)),
                column(4, numericInput(ns("mc_seed"), i18n$t("Random seed"), value = defaults$mc_seed %||% 1, step = 1)),
                column(4, div(style = "margin-top: 25px;",
                  actionButton(ns("mc_run"), i18n$t("Run Monte Carlo"), icon = icon("dice"),
                               class = "btn btn-primary btn-block", style = "color: white;")))
              ),
              uiOutput(ns("mc_kpis")),
              plotlyOutput(ns("mc_hist"), height = "300px"),
              plotlyOutput(ns("mc_cdf"), height = "300px"),
              DT::dataTableOutput(ns("mc_table"))
            ),
            # Global sensitivity (com_gsa): Morris screening or Sobol indices on the same inputs / distributions
            box(
              title = i18n$t("Global sensitivity (Morris / Sobol)"),
              width = NULL, status = "primary", solidHeader = TRUE, collapsible = TRUE,
              tags$p(style = "color: #555; font-size: 13px;",
                i18n$t("All selected inputs vary together over their ranges, so interactions are captured. Morris screening ranks the inputs with few model runs; Sobol indices give the share of the output variance due to each input alone (S1) and including its interactions (ST).")),
              fluidRow(
                column(6, selectizeInput(ns("gsa_vars"),
                  tags$span(i18n$t("Inputs to vary"), hlp("Each selected input varies uniformly between its base value minus and plus the variation, all at the same time. With Monte Carlo distributions, the inputs and distributions of the Monte Carlo panel are used instead.", "Inputs to vary")),
                  choices = NULL, multiple = TRUE, options = list(maxItems = 10), width = "100%")),
                column(3, radioButtons(ns("gsa_method"), i18n$t("Method"),
                  choiceNames = list(i18n$t("Sobol indices"), i18n$t("Morris screening")),
                  choiceValues = c("sobol", "morris"), selected = defaults$gsa_method %||% "sobol")),
                column(3, radioButtons(ns("gsa_metric"), i18n$t("Metric"),
                  choiceNames = list(i18n$t("NPV"), i18n$t("Specific cost"), i18n$t("Monthly profit")),
                  choiceValues = c("NPV", "SC_per_kg", "monthly_profit"), selected = defaults$gsa_metric %||% "NPV"))
              ),
              fluidRow(
                column(3, radioButtons(ns("gsa_source"),
                  tags$span(i18n$t("Input ranges"), hlp("Uniform ±%: each input is uniform between base × (1 − variation) and base × (1 + variation). Monte Carlo distributions: the uncertain inputs and the uniform, triangular or normal distributions set in the Monte Carlo panel.", "Input ranges")),
                  choiceNames = list(i18n$t("Uniform ±%"), i18n$t("Monte Carlo distributions")),
                  choiceValues = c("uniform", "mc"), selected = defaults$gsa_source %||% "uniform")),
                column(2, conditionalPanel(condition = "input.gsa_source != 'mc'", ns = ns,
                  numericInput(ns("gsa_delta"), i18n$t("Variation (±%)"), value = defaults$gsa_delta %||% 20,
                               min = 1, max = 90, step = 5))),
                column(2,
                  conditionalPanel(condition = "input.gsa_method != 'morris'", ns = ns,
                    numericInput(ns("gsa_n"),
                      tags$span(i18n$t("Base sample size N"), hlp("Sobol design size: the analysis needs N × (number of inputs + 2) model evaluations. 512 is usually enough for stable total-effect indices; larger N narrows the confidence intervals.", "Base sample size N")),
                      value = defaults$gsa_n %||% 512, min = 16, max = 8192, step = 64)),
                  conditionalPanel(condition = "input.gsa_method == 'morris'", ns = ns,
                    numericInput(ns("gsa_r"),
                      tags$span(i18n$t("Trajectories r"), hlp("Number of Morris trajectories: r × (number of inputs + 1) model evaluations. 10–50 is typical for screening.", "Trajectories r")),
                      value = defaults$gsa_r %||% 20, min = 4, max = 500, step = 1))),
                column(2, conditionalPanel(condition = "input.gsa_method == 'morris'", ns = ns,
                  numericInput(ns("gsa_levels"),
                    tags$span(i18n$t("Grid levels p"), hlp("Number of levels of the Morris grid; the step is p / (2 (p − 1)) of each input range. It must be even (4 to 8 is typical), because only then does the step land on the grid; an odd entry is rounded up.", "Grid levels p")),
                    value = defaults$gsa_levels %||% 4, min = 2, max = 20, step = 2))),
                column(3, numericInput(ns("gsa_seed"), i18n$t("Random seed"), value = defaults$gsa_seed %||% 1, step = 1))
              ),
              uiOutput(ns("gsa_eval_note")),
              actionButton(ns("gsa_run"), i18n$t("Run global sensitivity"), icon = icon("project-diagram"),
                           class = "btn btn-primary", style = "color: white; margin-bottom: 10px;"),
              conditionalPanel(
                condition = "output.gsa_done",
                ns = ns,
                uiOutput(ns("gsa_kpis")),
                div(style = "margin: 6px 0;",
                    plot_box_title(i18n$t("Global sensitivity indices"), "gsa_plot", "export_gsa_csv")),
                plotlyOutput(ns("gsa_plot"), height = "380px"),
                DT::dataTableOutput(ns("gsa_table"))
              )
            )
          )
        ),

        # Tab 7 - Energy and carbon footprint: the SFE cycle (sfe_energy / sfe_energy_to_cut) for SFE and CC-SFE,
        # the SWE heating + water-removal model (swe_energy / swe_energy_to_cut) when the process type is SWE
        tabPanel(
          title = i18n$t("Energy & CO2"),
          value = "energy",
          conditionalPanel(
          condition = "input.comode != 'swe'",
          ns = ns,
          box(
            title = i18n$t("Energy & CO2 footprint"),
            width = NULL, status = "primary", solidHeader = TRUE, collapsible = TRUE,
            tags$p(style = "color: #555; font-size: 13px;",
              i18n$t("Energy balance of one batch of supercritical CO2 extraction with CO2 recycle (Span-Wagner CO2 properties): pump or compressor, heaters, separators, condenser, optional drying and co-solvent evaporation, converted into electricity, fuel and CO2-equivalent emissions.")),
            actionLink(ns("en_fill"), tagList(icon("sync"), " ", i18n$t("Fill from process inputs"))),
            tags$h5(tags$strong(i18n$t("Process")), style = "margin-top: 12px;"),
            fluidRow(
              column(4, numericInput(ns("en_ext_pres"), i18n$t("Extraction pressure (bar)"), value = defaults$pres, min = 1)),
              column(4, numericInput(ns("en_ext_temp"), i18n$t("Extraction temperature (°C)"), value = defaults$temp)),
              column(4, numericInput(ns("en_sep_pres"), i18n$t("Separator pressure (bar)"), value = defaults$recp, min = 1)),
              column(4, numericInput(ns("en_sep_temp"), i18n$t("Separator temperature (°C)"), value = defaults$sept)),
              column(4, numericInput(ns("en_flow"),
                tags$span(i18n$t("CO2 flow (kg/h)"), hlp("Mass flow of CO2. Filled from the main solvent flow (volumetric flows are converted with the CO2 density at the flow measurement conditions).", "CO2 flow")),
                value = NA, min = 0)),
              column(4, numericInput(ns("en_time"), i18n$t("Extraction time (min)"), value = NA, min = 1)),
              column(4, numericInput(ns("en_load"), i18n$t("Raw material load (kg)"), value = defaults$load, min = 0)),
              column(4, numericInput(ns("en_extract"), i18n$t("Extract per batch (kg)"), value = NA, min = 0)),
              column(4, numericInput(ns("en_volex"), i18n$t("Extractor Volume (L)"), value = defaults$volex, min = 0)),
              column(4, numericInput(ns("en_cosolvent"), i18n$t("Co-solvent evaporated (kg/batch)"), value = 0, min = 0)),
              column(4, numericInput(ns("en_base_kw"), i18n$t("Base electrical load (kW)"), value = defaults$en_base_kw %||% 0, min = 0)),
              column(4, numericInput(ns("en_loss"),
                tags$span(i18n$t("CO2 losses (% of circulated)"), hlp("Leaks and purge per batch as a share of the circulated CO2; the vessel vent is added separately from the extractor volume and the separator pressure.", "CO2 losses")),
                value = defaults$en_loss %||% 1, min = 0, max = 100, step = 0.5)),
              column(4, numericInput(ns("en_porosity"),
                tags$span(i18n$t("Bed porosity (void fraction)"), hlp("Fraction of the extractor volume filled by the solvent (inter-particle voids), used only for the residence time. Typical packed beds of milled plant material: 0.3–0.5; estimate as 1 − bulk density / particle density.", "Bed porosity")),
                value = defaults$en_porosity %||% 0.4, min = 0.05, max = 1, step = 0.05))
            ),
            uiOutput(ns("en_residence")),
            tags$h5(tags$strong(i18n$t("Equipment and utilities"))),
            fluidRow(
              column(4, radioButtons(ns("en_recycle"), i18n$t("CO2 recycle"),
                choiceNames = list(i18n$t("Liquid pump (condensed)"), i18n$t("Gas compressor")),
                choiceValues = c("pump", "compressor"), selected = defaults$en_recycle %||% "pump")),
              column(4, numericInput(ns("en_eff_pump"), i18n$t("Pump efficiency (%)"), value = defaults$en_eff_pump %||% 65, min = 1, max = 100)),
              column(4, numericInput(ns("en_eff_comp"), i18n$t("Compressor efficiency (%)"), value = defaults$en_eff_comp %||% 75, min = 1, max = 100)),
              column(4, numericInput(ns("en_eff_motor"), i18n$t("Motor efficiency (%)"), value = defaults$en_eff_motor %||% 92, min = 1, max = 100)),
              column(4, numericInput(ns("en_chiller_cop"), i18n$t("Chiller COP"), value = defaults$en_chiller_cop %||% 3, min = 0.1, step = 0.1)),
              column(4, numericInput(ns("en_comp_stages"), i18n$t("Compressor stages"), value = 1, min = 1, max = 5, step = 1))
            ),
            fluidRow(
              column(6, radioButtons(ns("en_heat"), i18n$t("Heating"),
                choiceNames = list(i18n$t("Electric"), i18n$t("Heat pump"), i18n$t("Natural gas"), i18n$t("LPG"), i18n$t("Fuel oil")),
                choiceValues = c("electric", "heat_pump", "natural_gas", "lpg", "fuel_oil"),
                selected = defaults$en_heat %||% "electric", inline = TRUE)),
              column(3, conditionalPanel(condition = "input.en_heat == 'heat_pump'", ns = ns,
                numericInput(ns("en_hp_cop"), i18n$t("Heat pump COP"), value = 3, min = 0.5, step = 0.1))),
              column(3, conditionalPanel(condition = "['natural_gas','lpg','fuel_oil'].indexOf(input.en_heat) >= 0", ns = ns,
                numericInput(ns("en_boiler_eff"), i18n$t("Boiler efficiency (%)"), value = 90, min = 1, max = 100),
                numericInput(ns("en_pr_fuel"),
                  tags$span(i18n$t("Fuel price (USD/kWh)"), hlp("Price per kWh of fuel (net calorific value). Needed to express fuel as electricity-equivalent utility inputs, because the cost model prices all utilities per kWh of electricity.", "Fuel price")),
                  value = defaults$en_pr_fuel %||% 0.05, min = 0, step = 0.01)))
            ),
            fluidRow(
              column(6, radioButtons(ns("en_grid"),
                tags$span(i18n$t("Electricity emission factor"), hlp("Indicative grid factors (kg CO2e/kWh): EU-27 0.251 (EEA 2022), Turkey 0.45 (Ember 2023), World 0.48 (Ember 2023), USA 0.373 (EPA eGRID2022), UK 0.207 (DESNZ 2024). Use your supplier's value when known.", "Electricity emission factor")),
                choiceNames = list("EU", "TR", i18n$t("World"), "US", "UK", i18n$t("Custom")),
                choiceValues = c("EU", "TR", "World", "US", "UK", "custom"),
                selected = defaults$en_grid %||% "EU", inline = TRUE)),
              column(3, conditionalPanel(condition = "input.en_grid == 'custom'", ns = ns,
                numericInput(ns("en_grid_custom"), i18n$t("kg CO2e/kWh"), value = defaults$en_grid_custom %||% 0.4, min = 0, step = 0.01))),
              column(3, numericInput(ns("en_makeup_ef"),
                tags$span(i18n$t("Make-up CO2 factor"), hlp("kg CO2e per kg of make-up CO2: 1 for the vented CO2 itself plus about 0.15 for its purification, liquefaction and transport (indicative).", "Make-up CO2 factor")),
                value = defaults$en_makeup_ef %||% 1.15, min = 0, step = 0.05))
            ),
            fluidRow(
              column(4, checkboxInput(ns("en_dry"), i18n$t("Include biomass drying"), value = FALSE)),
              conditionalPanel(condition = "input.en_dry", ns = ns,
                column(4, numericInput(ns("en_dry_feed"), i18n$t("Wet feed per batch (kg)"), value = NA, min = 0)),
                column(2, numericInput(ns("en_dry_min"), i18n$t("Moisture in (%)"), value = 60, min = 0, max = 99)),
                column(2, numericInput(ns("en_dry_mout"), i18n$t("Moisture out (%)"), value = 10, min = 0, max = 99)))
            ),
            actionButton(ns("en_run"), i18n$t("Calculate energy balance"), icon = icon("bolt"),
                         class = "btn btn-primary", style = "color: white;")
          ),
          uiOutput(ns("en_kpis")),
          fluidRow(
            box(title = plot_box_title(i18n$t("Energy and emissions by unit operation"), "en_plot", "export_energy_csv"),
                width = NULL, status = "primary", solidHeader = TRUE,
                plotlyOutput(ns("en_plot"), height = "360px"))
          ),
          fluidRow(
            box(title = i18n$t("Duties per batch"), width = NULL, status = "primary", solidHeader = TRUE,
                DT::dataTableOutput(ns("en_table")),
                div(style = "margin-top: 10px;",
                  actionButton(ns("en_apply"), i18n$t("Use as utility power inputs"), icon = icon("plug"),
                               class = "btn btn-success", style = "color: white;")),
                uiOutput(ns("en_apply_note")))
          )
          ),
          # SWE: water heating with feed-effluent heat recovery + water removal (swe_energy / swe_energy_to_cut)
          conditionalPanel(
            condition = "input.comode == 'swe'",
            ns = ns,
            box(
              title = i18n$t("SWE energy & CO2 footprint"),
              width = NULL, status = "primary", solidHeader = TRUE, collapsible = TRUE,
              tags$p(style = "color: #555; font-size: 13px;",
                i18n$t("Energy balance of one batch of subcritical water extraction (IAPWS-95 water properties): high-pressure pump, water heater with feed-effluent heat recovery and extract cooler, then removal of the water of the aqueous extract by reverse osmosis, evaporation and drying, converted into electricity, fuel and CO2-equivalent emissions.")),
              actionLink(ns("sw_fill"), tagList(icon("sync"), " ", i18n$t("Fill from process inputs"))),
              tags$h5(tags$strong(i18n$t("Process")), style = "margin-top: 12px;"),
              fluidRow(
                column(4, numericInput(ns("sw_temp"), i18n$t("Extraction temperature (°C)"), value = defaults$sw_temp %||% 150, min = 1)),
                column(4, numericInput(ns("sw_pres"), i18n$t("Extraction pressure (bar)"), value = defaults$sw_pres %||% 50, min = 1)),
                column(4, numericInput(ns("sw_inlet_temp"), i18n$t("Water inlet temperature (°C)"), value = defaults$sw_inlet_temp %||% 20)),
                column(4, numericInput(ns("sw_flow"),
                  tags$span(i18n$t("Water flow (kg/h)"), hlp("Mass flow of water through the extractor. Filled from the main solvent flow (volumetric flows are converted with the water density at the flow measurement conditions).", "Water flow")),
                  value = NA, min = 0)),
                column(4, numericInput(ns("sw_time"), i18n$t("Extraction time (min)"), value = NA, min = 1)),
                column(4, numericInput(ns("sw_load"), i18n$t("Raw material load (kg)"), value = defaults$load, min = 0)),
                column(4, numericInput(ns("sw_extract"),
                  tags$span(i18n$t("Extract per batch (kg)"), hlp("Dry extract (dissolved solids) per batch, without any dilution factor. It sets the solids content of the aqueous extract and so the water to remove.", "Extract per batch")),
                  value = NA, min = 0)),
                column(4, numericInput(ns("sw_volex"), i18n$t("Extractor Volume (L)"), value = defaults$volex, min = 0)),
                column(4, numericInput(ns("sw_porosity"),
                  tags$span(i18n$t("Bed porosity (void fraction)"), hlp("Fraction of the extractor volume filled by the solvent (inter-particle voids), used only for the residence time. Typical packed beds of milled plant material: 0.3–0.5; estimate as 1 − bulk density / particle density.", "Bed porosity")),
                  value = defaults$sw_porosity %||% 0.4, min = 0.05, max = 1, step = 0.05)),
                column(4, numericInput(ns("sw_base_kw"), i18n$t("Base electrical load (kW)"), value = defaults$sw_base_kw %||% 0, min = 0))
              ),
              uiOutput(ns("sw_residence")),
              tags$h5(tags$strong(i18n$t("Heating and heat recovery"))),
              fluidRow(
                column(4, numericInput(ns("sw_hx_eff"),
                  tags$span(i18n$t("Heat recovery (exchanger effectiveness, %)"), hlp("Share of the largest possible heat that the feed-effluent exchanger transfers from the hot extract to the fresh water. 0 = no heat recovery. Regenerative sections of dairy pasteurisers reach 90–95% (Tetra Pak Dairy Processing Handbook); the default 70% is a design option, conservative for a hot, pressurised and possibly fouling extract. The published SWE techno-economic study (Todd & Baroutian 2017) and pilot SWE plants have no heat recovery: enter 0 to compare with them (70% cuts the heater duty by 70%).", "Heat recovery")),
                  value = defaults$sw_hx_eff %||% 70, min = 0, max = 99, step = 5)),
                column(4, numericInput(ns("sw_cool_temp"),
                  tags$span(i18n$t("Extract cooling temperature (°C)"), hlp("Temperature to which the extract is cooled after the heat exchanger, before depressurisation and collection (cooling water, or the chiller below 30 °C).", "Extract cooling temperature")),
                  value = defaults$sw_cool_temp %||% 40)),
                column(2, numericInput(ns("sw_eff_pump"), i18n$t("Pump efficiency (%)"), value = defaults$sw_eff_pump %||% 65, min = 1, max = 100)),
                column(2, numericInput(ns("sw_eff_motor"), i18n$t("Motor efficiency (%)"), value = defaults$sw_eff_motor %||% 92, min = 1, max = 100))
              ),
              fluidRow(
                column(6, radioButtons(ns("sw_heat"), i18n$t("Heating"),
                  choiceNames = list(i18n$t("Electric"), i18n$t("Heat pump"), i18n$t("Natural gas"), i18n$t("LPG"), i18n$t("Fuel oil")),
                  choiceValues = c("electric", "heat_pump", "natural_gas", "lpg", "fuel_oil"),
                  selected = defaults$sw_heat %||% "electric", inline = TRUE)),
                column(3, conditionalPanel(condition = "input.sw_heat == 'heat_pump'", ns = ns,
                  numericInput(ns("sw_hp_eta"),
                    tags$span(i18n$t("Heat pump efficiency (% of Carnot)"), hlp("Second-law efficiency of the heat pump: its COP is this share of the Carnot COP T_sink / (T_sink − T_source) of each heating duty (sink = extraction temperature, heating-steam temperature or spray-dryer air temperature). Industrial high-temperature heat pumps reach 40–60% (COP 1.6–5.8 at lifts of 130–25 K; Arpagaus et al. 2018).", "Heat pump efficiency")),
                    value = defaults$sw_hp_eta %||% 50, min = 10, max = 100, step = 5),
                  numericInput(ns("sw_hp_src"),
                    tags$span(i18n$t("Heat pump source temperature (°C)"), hlp("Temperature of the heat source of the heat pump: ambient air or cooling water (about 20 °C), or a waste-heat stream such as the effluent leaving the heat exchanger.", "Heat pump source temperature")),
                    value = defaults$sw_hp_src %||% 20),
                  numericInput(ns("sw_hp_cop"),
                    tags$span(i18n$t("Fixed heat pump COP (optional)"), hlp("Leave empty to compute the COP of each duty from its temperature. A value entered here is used for every heating duty (water heater, evaporator steam, spray dryer); a COP of 3 suits low-lift duties (up to about 60 K) but exceeds the Carnot limit above about 167 °C with a 20 °C source. Heat pumps supply at most about 160 °C (Arpagaus et al. 2018): with the computed COP, hotter duties are heated electrically; a fixed COP is applied to them with a warning.", "Heat pump COP")),
                    value = defaults$sw_hp_cop %||% NA, min = 0.5, step = 0.1))),
                column(3, conditionalPanel(condition = "['natural_gas','lpg','fuel_oil'].indexOf(input.sw_heat) >= 0", ns = ns,
                  numericInput(ns("sw_boiler_eff"), i18n$t("Boiler efficiency (%)"), value = 90, min = 1, max = 100),
                  numericInput(ns("sw_pr_fuel"),
                    tags$span(i18n$t("Fuel price (USD/kWh)"), hlp("Price per kWh of fuel (net calorific value). Needed to express fuel as electricity-equivalent utility inputs, because the cost model prices all utilities per kWh of electricity.", "Fuel price")),
                    value = defaults$sw_pr_fuel %||% 0.05, min = 0, step = 0.01)))
              ),
              conditionalPanel(condition = "input.sw_heat == 'heat_pump'", ns = ns, uiOutput(ns("sw_hp_note"))),
              fluidRow(
                column(6, radioButtons(ns("sw_grid"),
                  tags$span(i18n$t("Electricity emission factor"), hlp("Indicative grid factors (kg CO2e/kWh): EU-27 0.251 (EEA 2022), Turkey 0.45 (Ember 2023), World 0.48 (Ember 2023), USA 0.373 (EPA eGRID2022), UK 0.207 (DESNZ 2024). Use your supplier's value when known.", "Electricity emission factor")),
                  choiceNames = list("EU", "TR", i18n$t("World"), "US", "UK", i18n$t("Custom")),
                  choiceValues = c("EU", "TR", "World", "US", "UK", "custom"),
                  selected = defaults$sw_grid %||% "EU", inline = TRUE)),
                column(3, conditionalPanel(condition = "input.sw_grid == 'custom'", ns = ns,
                  numericInput(ns("sw_grid_custom"), i18n$t("kg CO2e/kWh"), value = defaults$sw_grid_custom %||% 0.4, min = 0, step = 0.01)))
              ),
              tags$h5(tags$strong(i18n$t("Water removal"))),
              tags$p(style = "color: #666; font-size: 12px;",
                i18n$t("Specific energies are editable indicative values: RO 4–8 kWh/m³ permeate (Alfa Laval); steam economy 0.75–0.95 kg/kg per effect (Hackett 2018); MVR 10–15 kWh/t evaporated (Tetra Pak, GEA); spray drying 3–20 MJ/kg water, mean 4.87 (Baker & McKenzie 2005); freeze drying 2.5–6 kWh/kg water (Delaveau 2020).")),
              fluidRow(
                column(4, checkboxInput(ns("sw_ro"), i18n$t("Reverse osmosis pre-concentration"), value = isTRUE(defaults$sw_ro %||% FALSE))),
                conditionalPanel(condition = "input.sw_ro", ns = ns,
                  column(4, numericInput(ns("sw_ro_conc"),
                    tags$span(i18n$t("RO concentrate solids (%)"), hlp("Solids content reached by reverse osmosis. Osmotic pressure limits single-stage RO to about 25–30% soluble solids for fruit juices (Jiao et al. 2004).", "RO concentrate solids")),
                    value = defaults$sw_ro_conc %||% 20, min = 1, max = 60)),
                  column(4, numericInput(ns("sw_ro_kwh"), i18n$t("RO specific energy (kWh/m³ permeate)"), value = defaults$sw_ro_kwh %||% 6, min = 0, step = 0.5)))
              ),
              fluidRow(
                column(6, radioButtons(ns("sw_evap"), i18n$t("Evaporation"),
                  choiceNames = list(i18n$t("None"), i18n$t("Single-effect"), i18n$t("Multiple-effect"), i18n$t("Multiple-effect + TVR"), i18n$t("MVR")),
                  choiceValues = c("none", "single", "multi", "tvr", "mvr"), selected = defaults$sw_evap %||% "multi", inline = TRUE)),
                conditionalPanel(condition = "input.sw_evap != 'none'", ns = ns,
                  column(3, numericInput(ns("sw_evap_conc"), i18n$t("Concentrate solids (%)"), value = defaults$sw_evap_conc %||% 40, min = 1, max = 90)))
              ),
              fluidRow(
                conditionalPanel(condition = "input.sw_evap == 'multi' || input.sw_evap == 'tvr'", ns = ns,
                  column(3, numericInput(ns("sw_effects"), i18n$t("Number of effects"), value = defaults$sw_effects %||% 3, min = 1, max = 10, step = 1))),
                conditionalPanel(condition = "input.sw_evap == 'tvr'", ns = ns,
                  column(3, numericInput(ns("sw_tvr_gain"),
                    tags$span(i18n$t("TVR economy gain (×)"), hlp("Factor by which the thermocompressor multiplies the steam economy: steam = water evaporated / (gain × economy × number of effects). 2 (default): a thermocompressor approximately doubles the economy of a three-effect evaporator (Hackett 2018; triple effect with TVR: steam economy 4–8). Lower bound (N + 1)/N: TVR worth one extra effect (Hackett 2018). Dairy falling-film evaporators with thermal recompression: 0.13 kg steam per kg water for three effects (Tetra Pak, Table 7.6.2), a gain of about 3.", "TVR economy gain")),
                    value = defaults$sw_tvr_gain %||% 2, min = 1, max = 4, step = 0.1))),
                conditionalPanel(condition = "input.sw_evap == 'single' || input.sw_evap == 'multi' || input.sw_evap == 'tvr'", ns = ns,
                  column(3, numericInput(ns("sw_economy"),
                    tags$span(i18n$t("Steam economy per effect (kg/kg)"), hlp("Water evaporated per kg of heating steam in one effect, typically 0.75–0.95 (Hackett 2018). The evaporator uses water evaporated / (economy × number of effects) of steam; a triple effect gives 2.4–2.8 kg/kg (Hackett 2018). With a thermocompressor choose Multiple-effect + TVR (triple effect with TVR: 4–8 kg/kg).", "Steam economy")),
                    value = defaults$sw_economy %||% 0.85, min = 0.3, max = 1.2, step = 0.05)),
                  column(3, numericInput(ns("sw_steam_temp"),
                    tags$span(i18n$t("Heating steam temperature (°C)"), hlp("Saturation temperature of the heating steam (with TVR, of the motive steam); vacuum evaporators are heated with vapour below 100 °C. Its latent heat is taken as the boiler heat per kg of steam, i.e. the condensate returns to the boiler; with fresh feed water at 20 °C the boiler heat is about 19% higher at 120 °C.", "Heating steam temperature")),
                    value = defaults$sw_steam_temp %||% 120, min = 50, max = 250))),
                conditionalPanel(condition = "input.sw_evap == 'mvr'", ns = ns,
                  column(3, numericInput(ns("sw_mvr"),
                    tags$span(i18n$t("MVR electricity (kWh/t evaporated)"), hlp("Electricity of mechanical vapour recompression per tonne of water evaporated: about 10–12.5 kWh/t (Tetra Pak) to 15 kWh/t (GEA) for dairy liquids; more for liquids with a large boiling-point elevation.", "MVR electricity")),
                    value = defaults$sw_mvr %||% 12, min = 0, step = 1)))
              ),
              fluidRow(
                column(6, radioButtons(ns("sw_dryer"), i18n$t("Drying"),
                  choiceNames = list(i18n$t("None"), i18n$t("Spray dryer"), i18n$t("Freeze dryer")),
                  choiceValues = c("none", "spray", "freeze"), selected = defaults$sw_dryer %||% "spray", inline = TRUE)),
                conditionalPanel(condition = "input.sw_dryer != 'none'", ns = ns,
                  column(3, numericInput(ns("sw_moist"), i18n$t("Product moisture (%)"), value = defaults$sw_moist %||% 5, min = 0, max = 50)))
              ),
              fluidRow(
                conditionalPanel(condition = "input.sw_dryer == 'spray'", ns = ns,
                  column(3, numericInput(ns("sw_spray_mj"),
                    tags$span(i18n$t("Spray dryer heat (MJ/kg water)"), hlp("Heat per kg of water evaporated. Industrial spray dryers use about 3–20 MJ/kg, mean 4.87 MJ/kg with a fuel-to-electricity ratio of about 27 (Baker & McKenzie 2005), giving 4.7 MJ/kg heat and 0.05 kWh/kg electricity. Pilot or small dryers need more, on average about 7 MJ/kg (range about 4–11 MJ/kg; thermal efficiency 28–73% on a pilot dryer; Bordón et al. 2021).", "Spray dryer heat")),
                    value = defaults$sw_spray_mj %||% 4.7, min = 0, step = 0.1)),
                  column(3, numericInput(ns("sw_spray_kwh"), i18n$t("Spray dryer electricity (kWh/kg water)"), value = defaults$sw_spray_kwh %||% 0.05, min = 0, step = 0.01)),
                  conditionalPanel(condition = "input.sw_heat == 'heat_pump'", ns = ns,
                    column(3, numericInput(ns("sw_spray_air"),
                      tags$span(i18n$t("Spray dryer inlet air temperature (°C)"), hlp("Inlet-air temperature of the spray dryer: the heat-sink temperature of a heat pump that heats the drying air. Above the heat-pump supply limit (about 160 °C) the air is heated electrically.", "Spray dryer inlet air temperature")),
                      value = defaults$sw_spray_air %||% 200, min = 50, max = 400)))),
                conditionalPanel(condition = "input.sw_dryer == 'freeze'", ns = ns,
                  column(3, numericInput(ns("sw_freeze_kwh"),
                    tags$span(i18n$t("Freeze dryer electricity (kWh/kg water)"), hlp("Electricity per kg of water removed (freezing, vacuum, condenser refrigeration, shelf heating): typically 2.5–6 kWh/kg for industrial freeze dryers (Delaveau 2020). Sublimation alone needs about 0.8 kWh/kg. The range is an order of magnitude from the background of a patent, which does not state whether it is electricity or primary energy.", "Freeze dryer electricity")),
                    value = defaults$sw_freeze_kwh %||% 4, min = 0, step = 0.5)))
              ),
              actionButton(ns("sw_run"), i18n$t("Calculate energy balance"), icon = icon("bolt"),
                           class = "btn btn-primary", style = "color: white;")
            ),
            uiOutput(ns("sw_kpis")),
            fluidRow(
              box(title = plot_box_title(i18n$t("Energy and emissions by unit operation"), "sw_plot", "export_swe_energy_csv"),
                  width = NULL, status = "primary", solidHeader = TRUE,
                  plotlyOutput(ns("sw_plot"), height = "360px"))
            ),
            fluidRow(
              box(title = i18n$t("Duties per batch"), width = NULL, status = "primary", solidHeader = TRUE,
                  DT::dataTableOutput(ns("sw_table")),
                  div(style = "margin-top: 10px;",
                    actionButton(ns("sw_apply"), i18n$t("Use as utility power inputs"), icon = icon("plug"),
                                 class = "btn btn-success", style = "color: white;")),
                  uiOutput(ns("sw_apply_note")))
            ),
            fluidRow(
              box(title = i18n$t("Water removal mass balance"), width = NULL, status = "primary", solidHeader = TRUE,
                  collapsible = TRUE,
                  DT::dataTableOutput(ns("sw_mass_table")))
            )
          )
        )
      )
    )
    )
  )
}
