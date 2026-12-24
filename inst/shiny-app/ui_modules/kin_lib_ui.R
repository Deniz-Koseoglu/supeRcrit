# Extraction-Kinetics Model Library UI Module
# Compare empirical and physically based OEC models (kin_compare), parameter uncertainty (kin_uncertainty),
# global multi-curve fits with shared parameters (kin_global_fit) and predictive kinetics over P/T (kin_pt_model).

# Model keys with a translatable short name and the (untranslated) literature citation.
.klib_model_info <- function() {
  list(
    logistic       = c(name = "Logistic", cite = "Martinez et al., 2003"),
    esquivel       = c(name = "Hyperbolic", cite = "Esquivel et al., 1999"),
    zekovic        = c(name = "Single exponential", cite = "Zekovic et al., 2003"),
    pkm            = c(name = "Parallel kinetic model", cite = "Patricelli et al., 1979"),
    spline         = c(name = "Three-line spline", cite = "Rodrigues et al., 2002"),
    hot_ball       = c(name = "Hot-ball diffusion", cite = "Bartle et al., 1990"),
    shrinking_core = c(name = "Shrinking core", cite = "Roy/Goto et al., 1996")
  )
}

kin_lib_ui <- function(id, defaults, i18n) {
  ns <- NS(id)
  mi <- .klib_model_info()
  `%d%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a
  lbl <- function(txt, help, title = txt) tags$span(i18n$t(txt), input_help(i18n$t(help), title = i18n$t(title)))
  num <- function(id_, txt, help, value, step = NA, min = NA, max = NA)
    numericInput(ns(id_), lbl(txt, help), value = value, step = step, min = min, max = max)
  placeholder <- function(icon_name) div(
    style = "text-align: center; padding: 50px; color: #888;",
    icon(icon_name, style = "font-size: 48px; margin-bottom: 15px;"),
    h4(i18n$t("Output data will appear here")),
    p(i18n$t("Select the parameters and run the calculation to see results.")))

  tagList(
    column(
      width = 5,
      # Action row: Reset | Compare | Export (CSV + PDF)
      fluidRow(
        column(4, actionButton(ns("reset"), i18n$t("Reset"), class = "btn btn-default btn-block")),
        column(4, actionButton(ns("calculate"), i18n$t("Compare Models"), icon = icon("ranking-star"),
          class = "btn btn-primary btn-block", style = "color: white;")),
        rp_export_dropdown_col(ns, i18n, "has_results", width = 4)
      ),
      br(),
      box(
        title = div(style = "display: flex; align-items: center;",
          span(i18n$t("Extraction Kinetics Model Library")),
          div(uiOutput(ns("kin_lib_HELP")))),
        width = NULL, status = "success", solidHeader = TRUE, collapsible = TRUE,
        shinydashboardPlus::accordion(
          id = ns("klib_accordion"),
          accordionItem(
            title = div(i18n$t("Extraction Curve")), collapsed = FALSE,
            tags$p(tags$strong(i18n$t("1. Data Source")), style = "margin-top: 10px; margin-bottom: 8px; font-size: 14px; color: #333;"),
            div(style = "display: flex; align-items: flex-end; gap: 10px; flex-wrap: wrap;",
              div(style = "flex: 1 1 180px;",
                selectInput(ns("example"), lbl("Example Dataset", "Published SFE extraction curves bundled with the package (sfex). Load one to try the models."),
                  choices = c("dimic", "rizza1", "rizza2", "rizza3"), selected = defaults$example %d% "dimic")),
              div(style = "margin-bottom: 15px;",
                actionButton(ns("load_example_data"), i18n$t("Load Example"), icon = icon("flask"), class = "btn btn-info btn-sm")),
              div(style = "margin-bottom: 15px;",
                actionButton(ns("clear_data"), i18n$t("Clear"), icon = icon("eraser"), class = "btn btn-default btn-sm"))
            ),
            fileInput(ns("file_upload"), lbl("Upload CSV/Excel File", "A table with a header row: time (min) and/or specific solvent amount q (kg/kg) and the cumulative yield. Comma, semicolon or tab separated text, or the first sheet of an .xlsx file."),
              accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls")),
            tags$p(tags$strong(i18n$t("2. Data (paste or edit)")), style = "margin-top: 5px; margin-bottom: 8px; font-size: 14px; color: #333;"),
            rhandsontable::rHandsontableOutput(ns("curve_table")),
            tags$p(tags$strong(i18n$t("3. Variables & Options")), style = "margin-top: 15px; margin-bottom: 8px; font-size: 14px; color: #333;"),
            fluidRow(
              column(6, uiOutput(ns("x_col_ui"))),
              column(6, uiOutput(ns("y_col_ui")))
            ),
            fluidRow(
              column(6, radioButtons(ns("x_type"), lbl("Abscissa", "Time (min) or the specific solvent amount q (kg solvent per kg raw material). The physical models (hot ball, shrinking core) need time."),
                choiceNames = list(i18n$t("Time (min)"), i18n$t("Specific solvent q (kg/kg)")),
                choiceValues = c("time", "q"), selected = defaults$x_type %d% "time")),
              column(6, div(style = "margin-top: 25px;", checkboxInput(ns("cumulative"), i18n$t("Cumulative Data"), value = defaults$cumulative %d% TRUE)))
            )
          ),
          accordionItem(
            title = div(i18n$t("Models")), collapsed = FALSE,
            checkboxGroupInput(ns("models"), lbl("Models to compare", "Each selected model is fitted by multi-start least squares and ranked. Models with as many parameters as data points are skipped."),
              choiceNames = lapply(names(mi), function(m) tags$span(i18n$t(mi[[m]][["name"]]), paste0(" (", mi[[m]][["cite"]], ")"))),
              choiceValues = names(mi),
              selected = defaults$models %d% c("logistic", "esquivel", "zekovic", "pkm", "spline")),
            selectInput(ns("rank_by"), lbl("Rank by", "AICc (default) is recommended for the few points of a typical extraction curve. Akaike weights are always computed on an information criterion."),
              choices = c("AICc" = "aicc", "AIC" = "aic", "BIC" = "bic", "AARD" = "aard", "RMSE" = "rmse"),
              selected = defaults$rank_by %d% "aicc"),
            tags$div(class = "alert alert-info", style = "padding: 6px 10px; font-size: 12.5px; margin-bottom: 8px;",
              icon("clock"), " ",
              i18n$t("The shrinking-core model is slow: about 20-50 s per fit (and per bootstrap replicate).")),
            checkboxInput(ns("fix_yinf"), lbl("Fix the asymptotic yield", "Hold the extractable content (m0, e_lim or y_inf) at a known value, e.g. from an exhaustive extraction. Recommended for the physical models, whose parameters are otherwise strongly correlated."),
              value = defaults$fix_yinf %d% FALSE),
            conditionalPanel(condition = "input.fix_yinf", ns = ns,
              num("yinf_value", "Asymptotic yield (yield units)", "Known extractable content, in the units of the yield column.", defaults$yinf_value %d% NA, min = 0))
          ),
          accordionItem(
            title = div(i18n$t("Model Constants")), collapsed = TRUE,
            tags$p(class = "text-muted", style = "font-size: 12.5px;",
              i18n$t("Only needed for the physical models (hot ball, shrinking core) and for P/T predictions.")),
            fluidRow(
              column(6, num("dp_mm", "Particle diameter (mm)", "Mean particle diameter of the milled raw material. Used by the hot-ball and shrinking-core models.", defaults$dp_mm %d% 1, step = 0.05, min = 0)),
              column(6, num("pres", "Pressure (bar)", "Extraction pressure; the shrinking-core model computes the CO2 density from P and T.", defaults$pres %d% 300, min = 1)),
              column(6, num("temp", "Temperature (°C)", "Extraction temperature.", defaults$temp %d% 40))
            ),
            conditionalPanel(
              condition = "input.models && input.models.indexOf('shrinking_core') > -1", ns = ns,
              tags$p(tags$strong(i18n$t("Shrinking-core model")), style = "margin-top: 5px; color: #333;"),
              fluidRow(
                column(6, num("sc_L", "Bed length (m)", "Length of the packed bed in the lab extractor.", defaults$sc_L %d% 0.12, step = 0.01, min = 0)),
                column(6, num("sc_D", "Bed diameter (m)", "Inner diameter of the lab extractor.", defaults$sc_D %d% 0.037, step = 0.001, min = 0)),
                column(6, num("sc_mass_in", "Loaded mass (g)", "Mass of raw material loaded in the extractor.", defaults$sc_mass_in %d% 130, min = 0)),
                column(6, num("sc_flow", "CO₂ flow (g/min)", "Solvent mass flow rate.", defaults$sc_flow %d% 6.67, min = 0)),
                column(6, num("sc_ys", "Solubility (g/g CO₂)", "Solubility of the extract in the solvent at the extraction conditions (g solute per g solvent).", defaults$sc_ys %d% 0.005, step = 0.0005, min = 0)),
                column(6, num("sc_x0", "Extractable fraction x0 (g/g)", "Initial extractable solute content of the raw material (g solute per g feed).", defaults$sc_x0 %d% 0.06, step = 0.005, min = 0)),
                column(6, num("sc_eps", "Bed porosity", "Inter-particle void fraction of the bed (0-1).", defaults$sc_eps %d% 0.5, step = 0.05, min = 0.01, max = 0.99))
              )
            )
          ),
          accordionItem(
            title = div(i18n$t("Advanced Parameters")), collapsed = TRUE,
            fluidRow(
              column(6, num("nstart", "Random starts", "Number of seeded random starting points screened before the local searches.", defaults$nstart %d% 50, min = 5, step = 5)),
              column(6, num("seed", "Random seed", "Seed for the starting points (results are reproducible).", defaults$seed %d% 1, step = 1))
            )
          )
        )
      )
    ),

    # ---- Results ------------------------------------------------------------------------------------
    column(
      width = 7,
      tabBox(
        id = ns("results_tabs"), width = NULL,
        tabPanel(
          title = i18n$t("Comparison"), value = "comparison",
          conditionalPanel(condition = "!output.has_compare", ns = ns, placeholder("ranking-star")),
          conditionalPanel(condition = "output.has_compare", ns = ns,
            uiOutput(ns("compare_alerts")),
            uiOutput(ns("best_badges")),
            plotlyOutput(ns("compare_plot"), height = "420px"),
            br(),
            box(title = i18n$t("Model Ranking"), width = NULL, status = "primary", solidHeader = TRUE,
              DT::dataTableOutput(ns("ranking_table"))),
            box(title = i18n$t("Model Parameters"), width = NULL, status = "primary", solidHeader = TRUE,
              DT::dataTableOutput(ns("params_table")))
          )
        ),
        tabPanel(
          title = i18n$t("Uncertainty"), value = "uncertainty",
          conditionalPanel(condition = "!output.has_compare", ns = ns, placeholder("chart-area")),
          conditionalPanel(condition = "output.has_compare", ns = ns,
            box(title = i18n$t("Uncertainty Settings"), width = NULL, status = "success", solidHeader = TRUE,
              fluidRow(
                column(6, uiOutput(ns("unc_model_ui"))),
                column(6, radioButtons(ns("unc_method"), lbl("Method", "Hessian: fast asymptotic standard errors from the least-squares Jacobian. Bootstrap: residual resampling and refitting (slower, more robust for non-linear models)."),
                  choiceNames = list(i18n$t("Hessian (asymptotic)"), i18n$t("Bootstrap")),
                  choiceValues = c("hessian", "bootstrap"), selected = defaults$unc_method %d% "hessian", inline = TRUE))
              ),
              fluidRow(
                column(4, num("unc_level", "Confidence level", "Confidence level of the intervals (e.g. 0.95).", defaults$unc_level %d% 0.95, step = 0.01, min = 0.5, max = 0.999)),
                column(4, conditionalPanel(condition = "input.unc_method == 'bootstrap'", ns = ns,
                  num("unc_n", "Bootstrap replicates", "Number of bootstrap refits (200 is a good default; at least 20).", defaults$unc_n %d% 200, step = 10, min = 20))),
                column(4, conditionalPanel(condition = "input.unc_method == 'bootstrap'", ns = ns,
                  num("unc_seed", "Random seed", "Seed for the bootstrap resampling.", defaults$unc_seed %d% 1, step = 1)))
              ),
              actionButton(ns("run_uncertainty"), i18n$t("Run Uncertainty Analysis"), icon = icon("play"),
                class = "btn btn-primary", style = "color: white;")
            ),
            conditionalPanel(condition = "output.has_uncertainty", ns = ns,
              uiOutput(ns("unc_flags")),
              box(title = i18n$t("Parameter Confidence Intervals"), width = NULL, status = "primary", solidHeader = TRUE,
                DT::dataTableOutput(ns("unc_table"))),
              box(title = i18n$t("Parameter Correlation Matrix"), width = NULL, status = "primary", solidHeader = TRUE,
                plotlyOutput(ns("corr_plot"), height = "360px"))
            )
          )
        ),
        tabPanel(
          title = i18n$t("Global Fit"), value = "global",
          box(title = i18n$t("Curves"), width = NULL, status = "success", solidHeader = TRUE, collapsible = TRUE,
            div(style = "display: flex; align-items: flex-end; gap: 10px; flex-wrap: wrap;",
              div(style = "flex: 1 1 160px;", uiOutput(ns("gc_sel_ui"))),
              div(style = "flex: 1 1 160px;",
                selectInput(ns("gc_example"), lbl("Example Dataset", "Multi-temperature subcritical-water extraction curves bundled with the package (swex)."),
                  choices = c("kim", "duba1", "duba2", "abidin", "jamaludin1", "jamaludin2"),
                  selected = defaults$gc_example %d% "kim")),
              div(style = "margin-bottom: 15px;",
                actionButton(ns("gc_load_example"), i18n$t("Load Example"), icon = icon("flask"), class = "btn btn-info btn-sm"))
            ),
            fluidRow(
              column(6, textInput(ns("gc_label"), lbl("Curve label", "A unique name for the curve (e.g. 300 bar / 40 °C)."), value = "")),
              column(6, num("gc_dp", "Particle diameter (mm)", "Particle diameter for this curve (blank = the value under Model Constants).", NA, step = 0.05, min = 0)),
              column(6, num("gc_pres", "Pressure (bar)", "Pressure of this run (needed for P/T predictions).", NA)),
              column(6, num("gc_temp", "Temperature (°C)", "Temperature of this run (needed for P/T predictions).", NA))
            ),
            fileInput(ns("gc_file"), lbl("Upload curve", "Two columns: abscissa (time or q, same type as the main curve) and cumulative yield."),
              accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls")),
            rhandsontable::rHandsontableOutput(ns("gc_table")),
            div(style = "display: flex; gap: 8px; flex-wrap: wrap; margin-top: 10px;",
              actionButton(ns("gc_add"), i18n$t("Add Curve"), icon = icon("plus"), class = "btn btn-success btn-sm", style = "color: white;"),
              actionButton(ns("gc_update"), i18n$t("Update Curve"), icon = icon("pen"), class = "btn btn-default btn-sm"),
              actionButton(ns("gc_remove"), i18n$t("Remove Curve"), icon = icon("trash"), class = "btn btn-default btn-sm"),
              actionButton(ns("gc_copy_main"), i18n$t("Copy Main Curve"), icon = icon("copy"), class = "btn btn-default btn-sm")),
            br(),
            DT::dataTableOutput(ns("gc_list_table"))
          ),
          box(title = i18n$t("Global Fit Settings"), width = NULL, status = "success", solidHeader = TRUE, collapsible = TRUE,
            fluidRow(
              column(6, uiOutput(ns("glob_model_ui"))),
              column(6, div(style = "margin-top: 25px;", checkboxInput(ns("glob_scale"), lbl("Scale curves", "Divide each curve's residuals by its maximum yield so curves of very different magnitude contribute comparably."),
                value = defaults$glob_scale %d% FALSE)))
            ),
            uiOutput(ns("glob_shared_ui")),
            actionButton(ns("run_global"), i18n$t("Run Global Fit"), icon = icon("play"), class = "btn btn-primary", style = "color: white;")
          ),
          conditionalPanel(condition = "output.has_global", ns = ns,
            uiOutput(ns("glob_alerts")),
            plotlyOutput(ns("glob_plot"), height = "400px"),
            br(),
            box(title = i18n$t("Parameters per Curve"), width = NULL, status = "primary", solidHeader = TRUE,
              DT::dataTableOutput(ns("glob_pars_table"))),
            box(title = i18n$t("Shared vs Separate Fits (F-test)"), width = NULL, status = "primary", solidHeader = TRUE,
              uiOutput(ns("glob_ftest_verdict")),
              DT::dataTableOutput(ns("glob_ftest_table")))
          )
        ),
        tabPanel(
          title = i18n$t("Predict at New P/T"), value = "pt",
          box(title = i18n$t("Runs (fitted parameters at each P, T)"), width = NULL, status = "success", solidHeader = TRUE, collapsible = TRUE,
            fluidRow(
              column(6, uiOutput(ns("pt_model_ui"))),
              column(6, div(style = "margin-top: 25px;",
                actionButton(ns("pt_fill"), i18n$t("Fit Each Curve"), icon = icon("table"), class = "btn btn-info btn-sm"),
                input_help(i18n$t("Fits the chosen model to every curve of the Global Fit tab separately and fills the run table with the parameters, pressures and temperatures. You can also paste your own values."),
                  title = i18n$t("Fit Each Curve"))))
            ),
            rhandsontable::rHandsontableOutput(ns("pt_runs_table"))
          ),
          box(title = i18n$t("Prediction Settings"), width = NULL, status = "success", solidHeader = TRUE, collapsible = TRUE,
            fluidRow(
              column(6, uiOutput(ns("pt_surface_ui"))),
              column(6, uiOutput(ns("pt_transform_ui"))),
              column(4, num("pt_new_pres", "New pressure (bar)", "Pressure at which to predict the extraction curve.", defaults$pt_new_pres %d% 300)),
              column(4, num("pt_new_temp", "New temperature (°C)", "Temperature at which to predict the extraction curve.", defaults$pt_new_temp %d% 50)),
              column(4, num("pt_xmax", "Abscissa maximum", "Upper end of the predicted curve (blank = 120% of the largest run abscissa).", defaults$pt_xmax %d% NA, min = 0))
            ),
            actionButton(ns("run_pt"), i18n$t("Predict"), icon = icon("play"), class = "btn btn-primary", style = "color: white;")
          ),
          conditionalPanel(condition = "output.has_pt", ns = ns,
            uiOutput(ns("pt_alerts")),
            plotlyOutput(ns("pt_plot"), height = "380px"),
            br(),
            box(title = i18n$t("Response Surfaces"), width = NULL, status = "primary", solidHeader = TRUE,
              uiOutput(ns("pt_formula")),
              DT::dataTableOutput(ns("pt_stats_table"))),
            box(title = i18n$t("Predicted Parameters"), width = NULL, status = "primary", solidHeader = TRUE,
              DT::dataTableOutput(ns("pt_pred_table")))
          )
        )
      )
    )
  )
}
