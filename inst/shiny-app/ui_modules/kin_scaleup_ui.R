# SFE Scale-up UI Module (Kinetic Modeling > Scale-up)
# Lab extractor run (+ optional extraction curve) -> industrial extractor(s) under the three classical
# scale-up criteria (constant S/F, residence time, superficial velocity); see supeRcrit::sfe_scaleup().
kin_scaleup_ui <- function(id, defaults, i18n) {
  ns <- NS(id)
  d <- function(key, fallback = NA) { v <- defaults[[key]]; if (is.null(v) || (length(v) == 1 && is.na(v))) fallback else v }
  # Label with a help icon (static i18n tags; input_help stores the English data-key for live translation)
  lbl <- function(txt, help) tags$span(i18n$t(txt), input_help(i18n$t(help), title = i18n$t(txt), buttonLabel = i18n$t("OK")))
  placeholder <- function(ic) div(style = "text-align: center; padding: 50px; color: #888;",
    icon(ic, style = "font-size: 48px; margin-bottom: 15px;"),
    h4(i18n$t("Output data will appear here")),
    p(i18n$t("Select the parameters and run the calculation to see results.")))

  tagList(
    column(
      width = 5,
      fluidRow(
        column(4, actionButton(ns("reset"), i18n$t("Reset"), class = "btn btn-default btn-block")),
        column(4, actionButton(ns("calculate"), i18n$t("Calculate"), class = "btn btn-primary btn-block", style = "color: white;")),
        rp_export_dropdown_col(ns, i18n, "has_results", width = 4)
      ),
      br(),
      box(
        title = div(style = "display: flex; align-items: center;",
          span(i18n$t("SFE Scale-up")),
          div(uiOutput(ns("kin_scaleup_HELP")))),
        width = NULL, status = "success", solidHeader = TRUE, collapsible = TRUE,
        # Load Example: the button loads the default example (Dimic et al. 2021); the caret menu offers both examples
        div(style = "display: flex; align-items: baseline; gap: 10px; flex-wrap: wrap; margin-bottom: 5px;",
          div(class = "btn-group",
            actionButton(ns("load_example"), i18n$t("Load Example"), icon = icon("flask"), class = "btn btn-info btn-sm"),
            tags$button(type = "button", class = "btn btn-info btn-sm dropdown-toggle", `data-toggle` = "dropdown",
              `aria-haspopup` = "true", `aria-expanded` = "false", tags$span(class = "caret")),
            tags$ul(class = "dropdown-menu",
              tags$li(actionLink(ns("example_dimic"), i18n$t("Dimic et al. (2021): cherry seed, 0.13 L → 2 × 100 L"),
                style = "padding: 5px 15px; display: block;")),
              tags$li(actionLink(ns("example_prado"), i18n$t("Prado et al. (2012): grape seed, 290 mL → 5.15 L (validated)"),
                style = "padding: 5px 15px; display: block;"))))),
        shinydashboardPlus::accordion(
          id = ns("su_accordion"),
          accordionItem(
            title = div(i18n$t("Laboratory run")), value = "lab_section", collapsed = FALSE,
            radioButtons(ns("lab_geom"), lbl("Vessel geometry", "Give the inner diameter plus either the vessel volume or the vessel height."),
              choiceNames = list(i18n$t("Volume + diameter"), i18n$t("Diameter + height")),
              choiceValues = c("V", "H"), selected = d("lab_geom", "V"), inline = TRUE),
            fluidRow(
              column(4, conditionalPanel("input.lab_geom == 'V'", ns = ns,
                numericInput(ns("lab_V"), lbl("Vessel volume (L)", "Inner volume of the laboratory extraction vessel in litres."),
                  value = d("lab_V"), min = 0, step = 0.01)),
                conditionalPanel("input.lab_geom == 'H'", ns = ns,
                numericInput(ns("lab_H"), lbl("Vessel height (m)", "Inner height of the laboratory extraction vessel in metres."),
                  value = d("lab_H"), min = 0, step = 0.01))),
              column(4, numericInput(ns("lab_D"), lbl("Inner diameter (m)", "Inner diameter of the laboratory extraction vessel in metres."),
                value = d("lab_D"), min = 0, step = 0.001)),
              column(4, numericInput(ns("lab_mass"), lbl("Loaded mass (kg)", "Mass of raw material loaded into the laboratory vessel (kg, as loaded)."),
                value = d("lab_mass"), min = 0, step = 0.01))
            ),
            fluidRow(
              column(4, numericInput(ns("lab_bed_density"), lbl("Bed density (kg/m³)", "Bulk density of the packed bed. Leave empty if the vessel is completely filled (computed as mass / volume)."),
                value = d("lab_bed_density"), min = 0)),
              column(4, numericInput(ns("lab_dp_mm"), lbl("Particle size (mm)", "Mean particle diameter of the ground raw material in millimetres."),
                value = d("lab_dp_mm"), min = 0, step = 0.05)),
              column(4, numericInput(ns("lab_porosity"), lbl("Bed porosity", "Inter-particle bed porosity (0-1), as used by the Ergun pressure drop. Optional: computed from the particle (envelope) density if given; otherwise the total porosity from the solid density is used (an upper limit, so the pressure drop is then a lower bound); otherwise 0.4 is assumed."),
                value = d("lab_porosity"), min = 0, max = 1, step = 0.05))
            ),
            # Densities: particle (envelope) density -> inter-particle porosity; solid (true) density -> total porosity
            fluidRow(
              column(4, numericInput(ns("lab_particle_density"), lbl("Particle (envelope) density (kg/m³)", "Particle (envelope) density: dry particle mass per particle volume including the internal pores. Optional: gives the inter-particle porosity when the porosity is not entered. Do not enter the helium-pycnometer true density here (use Solid density): with it, 1 - bed density / density is the total porosity and the Ergun pressure drop would be too low."),
                value = d("lab_particle_density"), min = 0)),
              column(4, numericInput(ns("lab_solid_density"), lbl("Solid density (kg/m³)", "Solid (true, skeletal) density of the raw material, e.g. by helium pycnometry as reported in SFE scale-up studies. Optional: with the bed density it gives the total porosity (bed + particle pores), used for the solvent residence time and for the bed weight of the lift check (open pores filled with solvent)."),
                value = d("lab_solid_density"), min = 0)),
              column(4, numericInput(ns("etoh_pct"), lbl("Ethanol co-solvent (% w/w)", "Ethanol mass fraction in the total solvent (0-50%). Affects the fluid density and viscosity; S/F ratios are on a CO₂ basis."),
                value = d("etoh_pct", 0), min = 0, max = 50, step = 1))
            ),
            fluidRow(
              column(4, numericInput(ns("lab_flow"), lbl("CO₂ flow", "Mass flow rate of CO₂ through the laboratory vessel."),
                value = d("lab_flow"), min = 0, step = 0.1)),
              column(4, selectInput(ns("lab_flow_unit"), i18n$t("Flow unit"), choices = c("kg/h", "g/min"),
                selected = d("lab_flow_unit", "kg/h"))),
              column(4, numericInput(ns("lab_time"), lbl("Extraction time (min)", "Duration of the laboratory extraction at which the lab yield was reached."),
                value = d("lab_time"), min = 0, step = 5))
            ),
            fluidRow(
              column(4, numericInput(ns("pres"), lbl("Pressure (bar)", "Extraction pressure, identical at both scales."),
                value = d("pres", 300), min = 74, step = 10)),
              column(4, numericInput(ns("temp"), lbl("Temperature (°C)", "Extraction temperature, identical at both scales."),
                value = d("temp", 40), min = 31, step = 1))
            )
          ),
          accordionItem(
            title = div(i18n$t("Laboratory extraction curve (optional)")), value = "curve_section", collapsed = FALSE,
            tags$p(class = "text-muted", style = "font-size: 12px;",
              i18n$t("Cumulative yield in % of the raw material as loaded versus extraction time in minutes. Paste into the table, upload a CSV file, or take the curve from the Two-Site / BIC modules.")),
            div(style = "display: flex; align-items: flex-end; gap: 10px; flex-wrap: wrap;",
              div(style = "flex: 1 1 220px;",
                fileInput(ns("curve_file"), NULL, accept = c(".csv", ".txt", ".xlsx", ".xls"),
                  buttonLabel = i18n$t("Browse"), placeholder = i18n$t("No file selected"))),
              div(style = "margin-bottom: 15px;",
                with_tooltip(div(shinyjs::disabled(actionButton(ns("use_xfer_curve"), i18n$t("Use curve from Two-Site / BIC"),
                  icon = icon("arrow-right-to-bracket"), class = "btn btn-default btn-sm"))),
                  "Use the model curve last sent from the Two-Site or Broken-and-Intact Cells module")),
              div(style = "margin-bottom: 15px;",
                actionButton(ns("clear_curve"), i18n$t("Clear"), icon = icon("eraser"), class = "btn btn-default btn-sm"))
            ),
            rhandsontable::rHandsontableOutput(ns("curve_table")),
            uiOutput(ns("curve_note"))
          ),
          accordionItem(
            title = div(i18n$t("Industrial extractor")), value = "target_section", collapsed = FALSE,
            radioButtons(ns("tgt_geom"), lbl("Vessel geometry", "Give the vessel volume (the laboratory H/D is kept unless an H/D ratio is given) or its inner diameter and height."),
              choiceNames = list(i18n$t("Volume (+ H/D)"), i18n$t("Diameter + height")),
              choiceValues = c("V", "DH"), selected = d("tgt_geom", "V"), inline = TRUE),
            conditionalPanel("input.tgt_geom == 'V'", ns = ns, fluidRow(
              column(6, numericInput(ns("tgt_V"), lbl("Vessel volume (L)", "Inner volume of one industrial extraction vessel in litres."),
                value = d("tgt_V"), min = 0, step = 10)),
              column(6, numericInput(ns("tgt_HD"), lbl("H/D ratio", "Height-to-diameter ratio of the industrial vessel. Leave empty to keep the laboratory H/D (geometric similarity)."),
                value = d("tgt_HD"), min = 0, step = 0.5)))),
            conditionalPanel("input.tgt_geom == 'DH'", ns = ns, fluidRow(
              column(6, numericInput(ns("tgt_D"), lbl("Inner diameter (m)", "Inner diameter of one industrial extraction vessel in metres."),
                value = d("tgt_D"), min = 0, step = 0.01)),
              column(6, numericInput(ns("tgt_H"), lbl("Vessel height (m)", "Inner height of one industrial extraction vessel in metres."),
                value = d("tgt_H"), min = 0, step = 0.05)))),
            fluidRow(
              column(4, numericInput(ns("n_vessels"), lbl("Number of vessels", "Number of identical vessels extracted simultaneously in parallel, sharing the CO₂ pump."),
                value = d("n_vessels", 1), min = 1, step = 1)),
              column(4, numericInput(ns("tgt_mass"), lbl("Load per vessel (kg)", "Raw material loaded per industrial vessel. Leave empty for a full vessel at the bed density."),
                value = d("tgt_mass"), min = 0)),
              column(4, numericInput(ns("tgt_bed_density"), lbl("Bed density (kg/m³)", "Bulk density of the industrial bed. Leave empty to use the laboratory bed density."),
                value = d("tgt_bed_density"), min = 0))
            ),
            fluidRow(
              column(6, numericInput(ns("pump_max"), lbl("Max. pump capacity (kg/h)", "Maximum CO₂ flow of the plant pump, total for all parallel vessels. Optional."),
                value = d("pump_max"), min = 0, step = 50)),
              column(6, numericInput(ns("target_time"), lbl("Target time for S/F (min)", "Industrial extraction time for the constant S/F criterion. Leave empty to use the laboratory time."),
                value = d("target_time"), min = 0, step = 5))
            )
          ),
          accordionItem(
            title = div(i18n$t("Criterion and mass transfer")), value = "crit_section", collapsed = FALSE,
            radioButtons(ns("criterion"), lbl("Scale-up criterion", "Criterion used for the industrial curve and the headline results. All three criteria are always shown in the summary table."),
              choiceNames = list(i18n$t("Constant S/F"), i18n$t("Constant residence time"), i18n$t("Constant superficial velocity")),
              choiceValues = c("sf", "residence", "velocity"), selected = d("criterion", "sf")),
            fluidRow(
              column(6, textInput(ns("solute_formula"), lbl("Solute formula", "Molecular formula of a representative solute (e.g. C57H104O6 for triolein); its diffusivity is estimated with the Wilke-Chang correlation."),
                value = d("solute_formula", "C57H104O6"))),
              column(6, numericInput(ns("D12"), lbl("Diffusivity D12 (m²/s)", "Solute diffusion coefficient in the solvent. Optional: overrides the estimate from the formula."),
                value = d("D12"), min = 0))
            ),
            fluidRow(
              column(6, selectInput(ns("mt_method"), lbl("kf correlation", "Sherwood-number correlation used for the external mass-transfer coefficient in the summary table."),
                choices = c("Wakao & Kaguei (1982)" = "wakao_kaguei", "Tan, Liang & Liou (1988)" = "tan_liou",
                            "Puiggene et al. (1997)" = "puiggene", "King et al. (1997)" = "king",
                            "Wilson & Geankoplis (1966)" = "wilson_geankoplis"),
                selected = d("mt_method", "wakao_kaguei"))),
              column(6, numericInput(ns("solubility"), lbl("Solubility (g/g)", "Solute solubility as a mass fraction in the solvent. Optional: enables the natural-convection (mixed) correlation."),
                value = d("solubility"), min = 0, max = 0.5, step = 0.001))
            )
          ),
          accordionItem(
            title = div(i18n$t("Bed hydraulics")), value = "hyd_section", collapsed = TRUE,
            tags$p(class = "text-muted", style = "font-size: 12px;",
              i18n$t("Ergun pressure drop, density drop across the bed (hydrostatic head included) and bed-lift check for every row of the summary. The bed weight uses the solid density if given, otherwise the particle (envelope) density or its estimate from the bed density and porosity.")),
            fluidRow(
              column(6, numericInput(ns("sphericity"), lbl("Particle sphericity", "Sphericity of the particles (0-1]: 1 for spheres. Values for milled plant material are not tabulated in the SFE literature, so values below 1 are an estimate; 1 gives the lowest pressure drop. Use 1 if the particle size is a Sauter (surface-volume) mean diameter. The Ergun equation uses sphericity x particle size."),
                value = d("sphericity", 1), min = 0.1, max = 1, step = 0.05)),
              column(6, radioButtons(ns("flow_dir"), lbl("Flow direction", "Downflow (usual in laboratory extractors): the drag presses the bed down (compaction check). Upflow (frequent in industrial extractors, with a top frit or basket): the drag can lift (fluidise) the bed when it exceeds the buoyant bed weight."),
                choiceNames = list(i18n$t("Downflow"), i18n$t("Upflow")), choiceValues = c("down", "up"),
                selected = d("flow_dir", "down"), inline = TRUE))
            )
          )
        )
      )
    ),

    column(
      width = 7,
      tabBox(
        id = ns("results_tabs"), width = NULL,
        tabPanel(
          title = i18n$t("Summary"), value = "summary",
          conditionalPanel("!output.has_results", ns = ns, placeholder("up-right-and-down-left-from-center")),
          conditionalPanel("output.has_results", ns = ns,
            uiOutput(ns("kpi_ui")),
            uiOutput(ns("warnings_ui")),
            tags$h4(style = "font-weight: bold;", i18n$t("All criteria")),
            DT::dataTableOutput(ns("summary_table")))
        ),
        tabPanel(
          title = i18n$t("Scaled curve"), value = "curve",
          conditionalPanel("!output.has_results", ns = ns, placeholder("chart-line")),
          conditionalPanel("output.has_results", ns = ns,
            uiOutput(ns("curve_info")),
            plotlyOutput(ns("curve_plot"), height = "450px"),
            br(),
            fluidRow(column(6, offset = 6,
              with_tooltip(div(shinyjs::disabled(actionButton(ns("send_to_com"), i18n$t("Send to Cost Analysis"),
                icon = icon("coins"), class = "btn btn-info btn-block", style = "color: white;"))),
                "Send the predicted industrial extraction curve to Cost Analysis"))))
        ),
        tabPanel(
          title = i18n$t("Fluid & mass transfer"), value = "mass_transfer",
          conditionalPanel("!output.has_results", ns = ns, placeholder("water")),
          conditionalPanel("output.has_results", ns = ns,
            tags$h4(style = "font-weight: bold;", i18n$t("Solvent properties")),
            DT::dataTableOutput(ns("fluid_table")),
            br(),
            tags$h4(style = "font-weight: bold;", i18n$t("External mass transfer: laboratory vs plant")),
            uiOutput(ns("mt_info")),
            DT::dataTableOutput(ns("mt_table")))
        )
      )
    )
  )
}
