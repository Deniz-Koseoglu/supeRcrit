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
    shrinking_core = c(name = "Shrinking core", cite = "Roy/Goto et al., 1996"),
    sovova_plug    = c(name = "Partition BIC, plug flow", cite = "Sovová, 2005"),
    sovova_mix     = c(name = "Partition BIC, ideal mixing", cite = "Sovová, 2005"),
    kubatova       = c(name = "Partition coefficient K_D", cite = "Kubátová et al., 2002")
  )
}

# Partition-regime models (need the specific solvent flow with a time abscissa)
.klib_partition_models <- c("sovova_plug", "sovova_mix", "kubatova")
# Bundled example curves: Compare tab (sfex, plus a real-data validation case of the K_D model) and Regime Test tab
.klib_examples <- c("dimic", "rizza1", "rizza2", "rizza3", "kim120")
.klib_reg_examples <- c("vasquez", "jamaludin2021")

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
                selectInput(ns("example"), lbl("Example Dataset", "Published extraction curves bundled with the package: SFE curves (sfex) and kim120, a subcritical-water curve that validates the K_D model against a published value. Load one to try the models."),
                  choices = .klib_examples, selected = defaults$example %d% "dimic")),
              div(style = "margin-bottom: 15px;",
                actionButton(ns("load_example_data"), i18n$t("Load Example"), icon = icon("flask"), class = "btn btn-info btn-sm")),
              div(style = "margin-bottom: 15px;",
                actionButton(ns("clear_data"), i18n$t("Clear"), icon = icon("eraser"), class = "btn btn-default btn-sm"))
            ),
            uiOutput(ns("example_desc")),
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
            ),
            conditionalPanel(
              condition = local({
                js <- paste0("['", paste(.klib_partition_models, collapse = "','"), "']")
                sprintf("(input.models && %s.some(function(m) { return input.models.indexOf(m) > -1; })) || %s.indexOf(input.glob_model) > -1 || %s.indexOf(input.pt_model) > -1",
                        js, js, js)
              }), ns = ns,
              tags$p(tags$strong(i18n$t("Partition models (Sovová 2005, K_D)")), style = "margin-top: 5px; color: #333;"),
              tags$p(class = "text-muted", style = "font-size: 12.5px;",
                i18n$t("With a time abscissa the solvent-to-feed ratio is q = flow × time / loaded mass; with the q abscissa the flow and mass are not used.")),
              fluidRow(
                column(6, num("part_flow", "Solvent flow (g/min)", "Solvent mass flow rate of the run. For subcritical water enter the mass flow, volume flow (mL/min) × water density at the extraction temperature and pressure (g/mL), so that K_D is on the mass basis of the literature; a volume flow gives q and K_D in mL/g.", defaults$part_flow %d% 6.67, min = 0)),
                column(6, num("part_mass", "Loaded mass (g)", "Mass of raw material loaded in the extractor.", defaults$part_mass %d% 130, min = 0)),
                column(6, num("part_gamma", "Solvent held in the bed γ (kg/kg)", "Mass of solvent in the bed voids per unit mass of feed (Sovová models). 0 neglects the fluid hold-up.", defaults$part_gamma %d% 0, step = 0.05, min = 0)),
                column(6, num("part_ys", "Solubility limit ys", "Optional solubility of the broken-cell extract, in yield units per unit of q (e.g. 0.5 for 0.005 g/g with the yield in %). Give it for seed oils (solubility-limited, Sovová 2005 Type A), e.g. from the initial slope. Blank = no solubility limit (pure partition, Type D, e.g. essential oils).", defaults$part_ys %d% NA, min = 0))
              ),
              conditionalPanel(
                condition = "(input.models && input.models.indexOf('kubatova') > -1) || input.glob_model == 'kubatova' || input.pt_model == 'kubatova'", ns = ns,
                fluidRow(
                  column(12, radioButtons(ns("part_kd_form"), lbl("K_D model form", "Stepwise (default): the published form of Kubátová et al. (2002), in which each collected fraction equilibrates with the sample; the fraction boundaries are the data points unless given below. Every published K_D was fitted with it. Continuous: e = S0 (1 - exp(-q/K_D)), the limit for very small fractions, for curves whose points are not collected fractions; its K_D is larger than the published value by about half a fraction (Δq/2)."),
                    choiceNames = list(i18n$t("Stepwise (per fraction)"), i18n$t("Continuous")),
                    choiceValues = c("stepwise", "continuous"), selected = defaults$part_kd_form %d% "stepwise", inline = TRUE)),
                  column(6, textInput(ns("part_fractions"), lbl("Fraction boundaries (optional)", "Abscissa values (in the unit of the abscissa) at which the extract fractions were collected, separated by commas or spaces, e.g. 2.5, 5, 7.5. Blank = the data points. Used by the stepwise K_D model."),
                    value = defaults$part_fractions %d% "")),
                  column(6, num("part_s0", "S0 known (fix, K_D model)", "Measured total content of the analyte in the sample (extract plus exhaustive extraction of the residue), in yield units. Published K_D values are fitted with S0 fixed at this value (Kubátová et al. 2002). Blank = S0 is fitted; the K_D is then not comparable with published values.", defaults$part_s0 %d% NA, min = 0))
                )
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
          title = i18n$t("Regime Test"), value = "regime",
          box(title = i18n$t("Runs at Different Flow Rates"), width = NULL, status = "success", solidHeader = TRUE, collapsible = TRUE,
            tags$p(class = "text-muted", style = "font-size: 12.5px;",
              i18n$t("Uses the curves of the Global Fit tab: the same material extracted at two or more solvent flow rates. Enter the flow rate and the loaded mass of each run, in the same units for all runs.")),
            div(style = "display: flex; align-items: flex-end; gap: 10px; flex-wrap: wrap;",
              div(style = "flex: 1 1 180px;",
                selectInput(ns("reg_example"), lbl("Example Dataset", "Multi-flow-rate example. vasquez: measured curves of Barrera Vázquez et al. (2015). jamaludin2021: curves regenerated from the published fit parameters of Jamaludin et al. (2021), not measured points. Loading replaces the curves of the Global Fit tab."),
                  choices = .klib_reg_examples, selected = defaults$reg_example %d% "vasquez")),
              div(style = "margin-bottom: 15px;",
                actionButton(ns("reg_load_example"), i18n$t("Load Example (3 flow rates)"), icon = icon("flask"), class = "btn btn-info btn-sm"))
            ),
            uiOutput(ns("reg_example_desc")),
            rhandsontable::rHandsontableOutput(ns("reg_table"))
          ),
          box(title = i18n$t("Regime Test Settings"), width = NULL, status = "success", solidHeader = TRUE, collapsible = TRUE,
            fluidRow(
              column(6, uiOutput(ns("reg_model_ui"))),
              column(6, num("reg_alpha", "Significance level", "Level of the F-tests of superposition (common curve vs separate fits of each run).", defaults$reg_alpha %d% 0.05, step = 0.01, min = 0.001, max = 0.5)),
              column(4, num("reg_ratio_min", "Preference ratio", "Ratio of the residual sums of squares of the two common fits (time / S/F) regarded as a clear preference for one abscissa.", defaults$reg_ratio_min %d% 2, step = 0.5, min = 1)),
              column(4, num("reg_ratio_strong", "Decisive ratio", "Ratio regarded as decisive when the F-test rejects the superposition on both abscissas (deviations small compared with the difference between the abscissas).", defaults$reg_ratio_strong %d% 10, step = 1, min = 1)),
              column(4, num("reg_initial_frac", "Initial period (fraction)", "Fraction of the final yield that delimits the initial period used for the initial slopes de/dq.", defaults$reg_initial_frac %d% 0.4, step = 0.05, min = 0.05, max = 0.9)),
              column(6, num("reg_dead_volume", "Dead volume", "Void volume between the extraction cell and the collection vessel, in the volume (or mass) unit of the flow rates. Each curve's time axis is shifted by dead volume / flow rate (Kubátová et al. 2002 shifted their curves by 5 min at 0.25 mL/min for a 1.25 mL void volume). An uncorrected dead volume biases the verdict towards partition. 0 = no correction.", defaults$reg_dead_volume %d% 0, step = 0.1, min = 0))
            ),
            actionButton(ns("run_regime"), i18n$t("Run Regime Test"), icon = icon("play"), class = "btn btn-primary", style = "color: white;")
          ),
          conditionalPanel(condition = "output.has_regime", ns = ns,
            uiOutput(ns("reg_verdict")),
            plotlyOutput(ns("reg_plot"), height = "400px"),
            br(),
            box(title = i18n$t("Superposition Statistics"), width = NULL, status = "primary", solidHeader = TRUE,
              DT::dataTableOutput(ns("reg_stats_table"))),
            box(title = i18n$t("Initial Slopes"), width = NULL, status = "primary", solidHeader = TRUE,
              uiOutput(ns("reg_init_note")),
              DT::dataTableOutput(ns("reg_init_table"))),
            div(style = "margin-bottom: 15px;",
              downloadButton(ns("reg_csv"), i18n$t("Download CSV"), class = "btn btn-default btn-sm"))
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
