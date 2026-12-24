# Export dropdown (PDF + CSV) like rp_export_dropdown_col() (utils/report_module.R), but with explicit download
# ids so several tabs of this module can each carry their own Export menu.
aux_export_dropdown_col <- function(ns, i18n, has_output, pdf_id, csv_id, width = 4, extra_style = "") {
  column(width, style = extra_style,
    div(style = "width:100%;",
      conditionalPanel(condition = paste0("!output.", has_output), ns = ns,
        tags$button(class = "btn btn-success btn-block dropdown-toggle", disabled = NA,
          style = "color:white; opacity:0.65; width:100%; margin:0;",
          icon("download"), " ", i18n$t("Export"), " ", tags$span(class = "caret"))),
      conditionalPanel(condition = paste0("output.", has_output), ns = ns,
        div(class = "btn-group", style = "width:100%; display:block;",
          tags$button(type = "button", class = "btn btn-success btn-block dropdown-toggle",
            `data-toggle` = "dropdown", `aria-haspopup` = "true", `aria-expanded` = "false",
            style = "color:white; width:100%; margin:0;",
            icon("download"), " ", i18n$t("Export"), " ", tags$span(class = "caret")),
          tags$ul(class = "dropdown-menu dropdown-menu-right", style = "min-width:100%;",
            tags$li(downloadLink(ns(pdf_id), tagList(icon("file-pdf"), " ", i18n$t("Export PDF")),
              style = "padding:5px 15px; display:block;")),
            tags$li(downloadLink(ns(csv_id), tagList(icon("file-csv"), " ", i18n$t("Export CSV")),
              style = "padding:5px 15px; display:block;")))))))
}

auxiliary_tools_ui <- function(id, defaults, i18n) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        width = 12,
        tabBox(
          width = NULL,
          id = ns("aux_tools_tabset"),
          tabPanel(
            title = i18n$t("Mixture Critical Parameters"),
            value = "mixture_crit_params",
            fluidRow(
              # Left: Button + Inputs
              column(
                width = 4,
                fluidRow(
                  column(4, actionButton(ns("reset_crit"), i18n$t("Reset"), class = "btn btn-default btn-block")),
                  column(8, actionButton(ns("calc_crit"), i18n$t("Calculate Critical Parameters"), class = "btn btn-primary btn-block", style = "color: white;"))
                ),
                br(),
                box(
                  title = div(
                    style = "display: flex; align-items: center;",
                    span(i18n$t("Parameters")),
                    div(uiOutput(ns("sfe_aux_tool_crit_params_HELP")))
                  ),
                  status = "success",
                  solidHeader = TRUE,
                  width = NULL,
                  # Inner tabs for mixture type
                  tabsetPanel(
                    id = ns("mixture_type_tabs"),
                    tabPanel(
                      title = i18n$t("CO\u2082 + Ethanol"),
                      value = "co2_etoh",
                      br(),
                      div(id = ns("etoh_co2_frac_wrapper"), uiOutput(ns("etoh_co2_frac_ui"))),
                      div(id = ns("etoh_method_wrapper"), uiOutput(ns("etoh_method_ui")))
                    ),
                    tabPanel(
                      title = i18n$t("General Mixture"),
                      value = "gen_mixture",
                      br(),
                      uiOutput(ns("gen_solvent_inputs")),
                      hr(),
                      fluidRow(
                        column(6, div(id = ns("gen_tc_method_wrapper"), uiOutput(ns("gen_tc_method_ui")))),
                        column(6, div(id = ns("gen_pc_method_wrapper"), uiOutput(ns("gen_pc_method_ui"))))
                      )
                    )
                  ),
                  # Shared: Pressure and Temperature
                  fluidRow(
                    column(6, div(id = ns("shared_pres_wrapper"), uiOutput(ns("shared_pres_ui")))),
                    column(6, div(id = ns("shared_temp_wrapper"), uiOutput(ns("shared_temp_ui"))))
                  )
                )
              ),
              # Right: Results
              column(
                width = 8,
                box(
                  title = i18n$t("Results"),
                  status = "primary",
                  solidHeader = TRUE,
                  width = NULL,
                  # Placeholder when no results
                  conditionalPanel(
                    condition = "!output.has_crit_results",
                    ns = ns,
                    div(
                      style = "text-align: center; padding: 50px; color: #888;",
                      icon("flask", style = "font-size: 48px; margin-bottom: 15px;"),
                      h4(i18n$t("Output data will appear here")),
                      p(i18n$t("Set the parameters and click Calculate to see results."))
                    )
                  ),
                  # Actual results
                  conditionalPanel(
                    condition = "output.has_crit_results",
                    ns = ns,
                    uiOutput(ns("crit_results"))
                  )
                ),
                # CO2-EtOH demo (shown only when on CO2+EtOH tab and results exist)
                conditionalPanel(
                  condition = sprintf("input['%s'] == 'co2_etoh'", ns("mixture_type_tabs")),
                  box(
                    title = i18n$t("Show model data within experimental range"),
                    status = "primary",
                    solidHeader = TRUE,
                    width = NULL,
                    collapsible = TRUE,
                    collapsed = TRUE,
                    # Generated the first time this accordion is opened (the outputs are lazy while collapsed).
                    h4(i18n$t("Critical Temperature Plot")),
                    plotOutput(ns("iscrit_etoh_demo_tc_plot")),
                    hr(),
                    h4(i18n$t("Critical Pressure Plot")),
                    plotOutput(ns("iscrit_etoh_demo_pc_plot")),
                    hr(),
                    h4(i18n$t("Data Table")),
                    DT::dataTableOutput(ns("iscrit_etoh_demo_table"))
                  )
                )
              )
            )
          ),
          # ---- Raw scCO2 solubility source data (experimental measurements from 69 primary papers) ----
          tabPanel(
            title = i18n$t("Solubility Source Data"),
            value = "solub_source",
            fluidRow(
              column(
                width = 4,
                box(
                  title = i18n$t("Experimental scCO₂ solubility"),
                  status = "success", solidHeader = TRUE, width = NULL,
                  uiOutput(ns("ssrc_compound_ui")),
                  uiOutput(ns("ssrc_units_ui")),
                  # Two toggles inline on one row; each label is kept on a single line (no wrapping in any language).
                  div(style = "display:flex; flex-wrap:nowrap; gap:18px; margin-top:6px;",
                    div(class = "ck-flush", style = "white-space:nowrap;",
                      checkboxInput(ns("ssrc_cosolv"), i18n$t("Include co-solvent systems"), value = FALSE)),
                    div(class = "ck-flush", style = "white-space:nowrap;",
                      checkboxInput(ns("ssrc_logy"), i18n$t("Logarithmic y-axis"), value = TRUE))),
                  hr(),
                  uiOutput(ns("ssrc_info"))
                )
              ),
              column(
                width = 8,
                box(
                  title = i18n$t("Solubility isotherms"),
                  status = "primary", solidHeader = TRUE, width = NULL,
                  conditionalPanel("output.ssrc_has == false", ns = ns,
                    div(style = "text-align:center; padding:40px; color:#888;",
                      icon("chart-line", style = "font-size:42px; margin-bottom:12px;"),
                      h4(i18n$t("Select a compound to view its measured solubility.")))),
                  conditionalPanel("output.ssrc_has == true", ns = ns,
                    div(style = "display:flex; justify-content:flex-end; gap:8px; margin-bottom:6px;",
                      actionButton(ns("ssrc_to_fit"), i18n$t("Fit correlations"), icon = icon("chart-line"),
                        class = "btn btn-primary btn-sm", style = "color:white;"),
                      downloadButton(ns("ssrc_plot_export"), i18n$t("Export plot (PDF)"), class = "btn btn-success btn-sm", style = "color:white;"),
                      downloadButton(ns("ssrc_export"), i18n$t("Export data (CSV)"), class = "btn btn-success btn-sm", style = "color:white;")),
                    plotly::plotlyOutput(ns("ssrc_plot"), height = "440px"))
                ),
                conditionalPanel("output.ssrc_has == true", ns = ns,
                  box(
                    title = i18n$t("Measured data points"),
                    status = "primary", solidHeader = TRUE, width = NULL, collapsible = TRUE,
                    DT::dataTableOutput(ns("ssrc_table"))
                  ))
              )
            )
          ),
          # ---- Fit semi-empirical solubility correlations to measured data + calibrate a predictive engine ----
          tabPanel(
            title = i18n$t("Fit Solubility Data"),
            value = "solub_fit",
            fluidRow(
              # Left: action row + inputs
              column(
                width = 4,
                fluidRow(
                  style = "display: flex; align-items: stretch;",
                  column(4, style = "display: flex; align-items: center;",
                    actionButton(ns("sfit_reset"), i18n$t("Reset"), class = "btn btn-default btn-block")),
                  column(4, style = "display: flex; align-items: center;",
                    actionButton(ns("sfit_run"), i18n$t("Fit Models"), icon = icon("play"),
                      class = "btn btn-primary btn-block", style = "color: white;")),
                  rp_export_dropdown_col(ns, i18n, "sfit_has_results", width = 4,
                    extra_style = "display: flex; align-items: center;")
                ),
                br(),
                box(
                  title = div(
                    style = "display: flex; align-items: center;",
                    span(i18n$t("Measured Data")),
                    div(uiOutput(ns("sfe_aux_tool_solub_fit_HELP")))
                  ),
                  status = "success", solidHeader = TRUE, width = NULL,
                  tabsetPanel(
                    id = ns("sfit_src_tabs"),
                    tabPanel(
                      title = i18n$t("Paste / Upload"), value = "paste",
                      br(),
                      fileInput(ns("sfit_file"), i18n$t("Upload a CSV / TXT file"), accept = c(".csv", ".txt", ".tsv", "text/csv", "text/plain"),
                        buttonLabel = i18n$t("Browse..."), placeholder = i18n$t("No file selected")),
                      textAreaInput(ns("sfit_text"), i18n$t("Or paste data: T, P, solubility [, co-solvent fraction]"),
                        rows = 8, width = "100%",
                        placeholder = "T\tP\tS\n40\t100\t0.00012\n40\t150\t0.00031"),
                      div(style = "display:flex; gap:6px; flex-wrap:wrap;",
                        actionButton(ns("sfit_example"), i18n$t("Load Example"), icon = icon("flask"), class = "btn btn-info btn-sm"))
                    ),
                    tabPanel(
                      title = i18n$t("From Source Data"), value = "source",
                      br(),
                      uiOutput(ns("sfit_src_compound_ui")),
                      uiOutput(ns("sfit_src_source_ui")),
                      div(class = "ck-flush", style = "white-space:nowrap;",
                        checkboxInput(ns("sfit_src_cosolv"), i18n$t("Include co-solvent systems"), value = FALSE)),
                      actionButton(ns("sfit_src_load"), i18n$t("Load into table"), icon = icon("table"),
                        class = "btn btn-info btn-sm")
                    )
                  ),
                  hr(),
                  uiOutput(ns("sfit_units_ui")),
                  uiOutput(ns("sfit_models_ui"))
                ),
                box(
                  title = i18n$t("Predict Solubility"),
                  status = "success", solidHeader = TRUE, width = NULL, collapsible = TRUE,
                  uiOutput(ns("sfit_pred_ui")),
                  uiOutput(ns("sfit_pred_result"))
                ),
                box(
                  title = i18n$t("Calibrate a Predictive Engine"),
                  status = "success", solidHeader = TRUE, width = NULL, collapsible = TRUE,
                  uiOutput(ns("sfit_cal_ui")),
                  uiOutput(ns("sfit_cal_rows_ui")),
                  actionButton(ns("sfit_cal_run"), i18n$t("Calibrate"), icon = icon("bullseye"),
                    class = "btn btn-primary btn-block", style = "color: white;")
                )
              ),
              # Right: data preview + results
              column(
                width = 8,
                box(
                  title = i18n$t("Data Table"),
                  status = "primary", solidHeader = TRUE, width = NULL, collapsible = TRUE,
                  uiOutput(ns("sfit_data_info")),
                  DT::dataTableOutput(ns("sfit_data_table"))
                ),
                box(
                  title = i18n$t("Model Ranking"),
                  status = "primary", solidHeader = TRUE, width = NULL,
                  conditionalPanel(
                    condition = "!output.sfit_has_results", ns = ns,
                    div(style = "text-align:center; padding:40px; color:#888;",
                      icon("flask", style = "font-size:42px; margin-bottom:12px;"),
                      h4(i18n$t("Output data will appear here")),
                      p(i18n$t("Enter or load measured data, choose the models and click Fit Models.")))),
                  conditionalPanel(
                    condition = "output.sfit_has_results", ns = ns,
                    uiOutput(ns("sfit_warn_ui")),
                    DT::dataTableOutput(ns("sfit_rank_table")))
                ),
                conditionalPanel(
                  condition = "output.sfit_has_results", ns = ns,
                  box(
                    title = i18n$t("Coefficients"),
                    status = "primary", solidHeader = TRUE, width = NULL, collapsible = TRUE,
                    uiOutput(ns("sfit_coef_head")),
                    DT::dataTableOutput(ns("sfit_coef_table"))
                  ),
                  box(
                    title = i18n$t("Plots"),
                    status = "primary", solidHeader = TRUE, width = NULL, collapsible = TRUE,
                    tabsetPanel(
                      id = ns("sfit_plot_tabs"),
                      tabPanel(title = i18n$t("Isotherms"), value = "iso",
                        plotly::plotlyOutput(ns("sfit_iso_plot"), height = "430px")),
                      tabPanel(title = i18n$t("Parity Plot"), value = "parity",
                        plotly::plotlyOutput(ns("sfit_parity_plot"), height = "430px"))
                    )
                  )
                ),
                conditionalPanel(
                  condition = "output.sfit_has_cal", ns = ns,
                  box(
                    title = i18n$t("Calibration Results"),
                    status = "primary", solidHeader = TRUE, width = NULL, collapsible = TRUE,
                    uiOutput(ns("sfit_cal_summary")),
                    plotly::plotlyOutput(ns("sfit_cal_plot"), height = "400px"),
                    DT::dataTableOutput(ns("sfit_cal_table"))
                  )
                )
              )
            )
          ),
          # ---- Solid solubility of a solute in liquid organic solvents (CSP SLE) + infinite-dilution gamma ----
          tabPanel(
            title = i18n$t("Solid Solubility in Solvents"),
            value = "sle_solvents",
            fluidRow(
              column(
                width = 4,
                fluidRow(
                  style = "display: flex; align-items: stretch;",
                  column(4, style = "display: flex; align-items: center;",
                    actionButton(ns("sle_reset"), i18n$t("Reset"), class = "btn btn-default btn-block")),
                  column(4, style = "display: flex; align-items: center;",
                    actionButton(ns("sle_run"), i18n$t("Calculate"), icon = icon("play"),
                      class = "btn btn-primary btn-block", style = "color: white;")),
                  aux_export_dropdown_col(ns, i18n, "sle_has_results", "sle_export_pdf", "sle_export_csv", width = 4,
                    extra_style = "display: flex; align-items: center;")
                ),
                br(),
                box(
                  title = div(
                    style = "display: flex; align-items: center;",
                    span(i18n$t("Solute and Solvents")),
                    div(uiOutput(ns("sfe_aux_tool_sle_HELP")))
                  ),
                  status = "success", solidHeader = TRUE, width = NULL,
                  uiOutput(ns("sle_inputs_ui")),
                  uiOutput(ns("sle_fusion_info"))
                )
              ),
              column(
                width = 8,
                box(
                  title = i18n$t("Solubility in Liquid Solvents"),
                  status = "primary", solidHeader = TRUE, width = NULL,
                  conditionalPanel(
                    condition = "!output.sle_has_results", ns = ns,
                    div(style = "text-align:center; padding:40px; color:#888;",
                      icon("flask", style = "font-size:42px; margin-bottom:12px;"),
                      h4(i18n$t("Output data will appear here")),
                      p(i18n$t("Pick a solute, the candidate solvents and the temperatures, then click Calculate.")))),
                  conditionalPanel(
                    condition = "output.sle_has_results", ns = ns,
                    uiOutput(ns("sle_summary_ui")),
                    plotly::plotlyOutput(ns("sle_plot"), height = "420px"))
                ),
                conditionalPanel(
                  condition = "output.sle_has_results", ns = ns,
                  box(
                    title = i18n$t("Solubility Table"),
                    status = "primary", solidHeader = TRUE, width = NULL, collapsible = TRUE,
                    DT::dataTableOutput(ns("sle_table"))
                  ),
                  box(
                    title = i18n$t("Infinite-Dilution Activity Coefficients"),
                    status = "primary", solidHeader = TRUE, width = NULL, collapsible = TRUE,
                    DT::dataTableOutput(ns("sle_gamma_table"))
                  )
                )
              )
            )
          ),
          # ---- Model validation viewer: openCOSMO-RS-Phi global validation + CSP-2021 residual set ----
          tabPanel(
            title = i18n$t("Model Validation"),
            value = "model_val",
            fluidRow(
              column(
                width = 4,
                fluidRow(
                  style = "display: flex; align-items: stretch;",
                  column(6, style = "display: flex; align-items: center;",
                    actionButton(ns("mval_reset"), i18n$t("Reset"), class = "btn btn-default btn-block")),
                  aux_export_dropdown_col(ns, i18n, "mval_has_results", "mval_export_pdf", "mval_export_csv", width = 6,
                    extra_style = "display: flex; align-items: center;")
                ),
                br(),
                box(
                  title = div(
                    style = "display: flex; align-items: center;",
                    span(i18n$t("Validation Set")),
                    div(uiOutput(ns("sfe_aux_tool_mval_HELP")))
                  ),
                  status = "success", solidHeader = TRUE, width = NULL,
                  uiOutput(ns("mval_inputs_ui")),
                  hr(),
                  uiOutput(ns("mval_info"))
                )
              ),
              column(
                width = 8,
                box(
                  title = i18n$t("Parity Plot"),
                  status = "primary", solidHeader = TRUE, width = NULL,
                  conditionalPanel("!output.mval_has_results", ns = ns,
                    div(style = "text-align:center; padding:40px; color:#888;",
                      icon("chart-line", style = "font-size:42px; margin-bottom:12px;"),
                      h4(i18n$t("No validation points match the current filters.")))),
                  conditionalPanel("output.mval_has_results", ns = ns,
                    plotly::plotlyOutput(ns("mval_parity_plot"), height = "470px"))
                ),
                box(
                  title = i18n$t("Accuracy by Compound Class"),
                  status = "primary", solidHeader = TRUE, width = NULL, collapsible = TRUE,
                  DT::dataTableOutput(ns("mval_metrics_table"))
                ),
                box(
                  title = i18n$t("Prediction Uncertainty of All Methods"),
                  status = "primary", solidHeader = TRUE, width = NULL, collapsible = TRUE, collapsed = TRUE,
                  uiOutput(ns("mval_unc_note")),
                  DT::dataTableOutput(ns("mval_unc_table"))
                )
              )
            )
          ),
          tabPanel(
            title = i18n$t("Available Solvents Database"),
            value = "solvents_db",
            box(
              title = div(
                style = "display: flex; align-items: center;",
                span(i18n$t("Available Solvents Data (HSP co-solvent mode only)")),
                div(uiOutput(ns("sfe_aux_tool_solvents_db_HELP")))
              ),
              status = "primary",
              solidHeader = TRUE,
              width = NULL,
              DT::dataTableOutput(ns("show_solv_table"))
            )
          ),
          tabPanel(
            title = i18n$t("GCM Method Selection Chart"),
            value = "gcm_chart",
            box(
              title = div(
                style = "display: flex; align-items: center;",
                span(i18n$t("GCM Method Selection Chart")),
                div(uiOutput(ns("sfe_aux_tool_gcm_chart_HELP")))
              ),
              status = "primary",
              solidHeader = TRUE,
              width = NULL,
              DT::dataTableOutput(ns("show_gcm_table"))
            )
          )
        )
      )
    )
  )
}
