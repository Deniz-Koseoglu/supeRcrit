# Kinetic Auxiliary Tools UI Module
# Unified density calculator for CO2 (Bender EoS), Ethanol (Poling et al. +
# Linear Blend Rule), and Water (IAPWS-95). Inputs box on the left in a
# 2-row grid layout (each cell 4 of 12 cols so contents never wrap);
# Results box on the right.
kinetic_aux_tool_ui <- function(id, defaults, i18n) {
  ns <- NS(id)

  tagList(
    # Module-local CSS: keep labels and badges on one line.
    tags$head(tags$style(HTML(sprintf(
      "
      #%1$s_inputs .control-label { white-space: nowrap; }
      ",
      id
    )))),

    fluidRow(
      # ====== INPUTS BOX (left, wide) =====================================
      column(
        width = 8,
        box(
          title = div(
            style = "display: flex; align-items: center;",
            span(i18n$t("Density Calculator")),
            div(uiOutput(ns("kinetic_aux_tool_density_HELP")))
          ),
          status = "success",
          solidHeader = TRUE,
          width = NULL,

          div(
            id = paste0(id, "_inputs"),

            # --- Row 1: CO2 EoS (CO2 only) | Substance | Units | Calculate ---
            fluidRow(
              column(
                3,
                conditionalPanel(
                  condition = "input.substance == 'co2'",
                  ns = ns,
                  uiOutput(ns("eos_ui"))
                )
              ),
              column(
                3,
                div(id = ns("substance_wrapper"), uiOutput(ns("substance_ui")))
              ),
              column(
                2,
                div(id = ns("units_wrapper"), uiOutput(ns("units_ui")))
              ),
              column(
                4,
                div(
                  id = ns("calc_wrapper"),
                  class = "form-group",
                  style = "margin-top: 25px;",
                  div(
                    style = "display: flex; gap: 6px;",
                    div(style = "flex: 1;",
                      actionButton(
                        ns("calc"),
                        i18n$t("Calculate Density"),
                        icon = icon("calculator"),
                        class = "btn btn-primary btn-block",
                        style = "color: white !important;"
                      )
                    ),
                    div(style = "flex: 0 0 auto;",
                      actionButton(
                        ns("reset"),
                        i18n$t("Reset"),
                        icon = icon("undo"),
                        class = "btn btn-default"
                      )
                    )
                  )
                )
              )
            ),

            # --- Row 2: Pressure | Temperature | CO2 Volume Fraction ----
            fluidRow(
              column(
                4,
                div(id = ns("pres_wrapper"), uiOutput(ns("pres_ui")))
              ),
              column(
                4,
                div(id = ns("temp_wrapper"), uiOutput(ns("temp_ui")))
              ),
              column(
                4,
                div(id = ns("co2_frac_wrapper"), uiOutput(ns("co2_frac_ui")))
              )
            )
          )
        )
      ),

      # ====== RESULTS BOX (right, narrow) =================================
      column(
        width = 4,
        box(
          title = i18n$t("Results"),
          status = "success",
          solidHeader = TRUE,
          width = NULL,
          uiOutput(ns("results"))
        )
      )
    ),

    # ====== SUBCRITICAL WATER PROPERTIES (water_props / water_props_plot) ====
    fluidRow(
      column(
        width = 12,
        box(
          title = div(
            style = "display: flex; align-items: center;",
            span(i18n$t("Subcritical Water Properties")),
            div(uiOutput(ns("kinetic_aux_tool_water_props_HELP")))
          ),
          status = "success",
          solidHeader = TRUE,
          width = NULL,
          collapsible = TRUE,
          uiOutput(ns("wp_inputs_ui")),
          conditionalPanel(
            condition = "!output.wp_has_results",
            ns = ns,
            div(
              style = "text-align: center; padding: 30px; color: #888;",
              icon("tint", style = "font-size: 40px; margin-bottom: 12px;"),
              h4(i18n$t("Output data will appear here")),
              p(i18n$t("Set the temperature range and pressure, then click Calculate Properties."))
            )
          ),
          conditionalPanel(
            condition = "output.wp_has_results",
            ns = ns,
            fluidRow(
              column(
                width = 7,
                div(style = "display:flex; justify-content:flex-end; gap:8px; margin-bottom:6px;",
                  downloadButton(ns("wp_export_csv"), i18n$t("Export data (CSV)"), class = "btn btn-success btn-sm", style = "color:white;")),
                DT::dataTableOutput(ns("wp_table"))
              ),
              column(
                width = 5,
                div(style = "display:flex; justify-content:flex-end; gap:8px; margin-bottom:6px;",
                  downloadButton(ns("wp_export_plot"), i18n$t("Export plot (PDF)"), class = "btn btn-success btn-sm", style = "color:white;")),
                plotOutput(ns("wp_plot"), height = "560px")
              )
            )
          )
        )
      )
    ),

    # ====== BED HYDRAULICS (sfe_bed_hydraulics): Ergun pressure drop, bed lift, residence time ====
    fluidRow(
      column(
        width = 12,
        box(
          title = div(
            style = "display: flex; align-items: center;",
            span(i18n$t("Bed Hydraulics")),
            div(uiOutput(ns("kinetic_aux_tool_bed_hydraulics_HELP")))
          ),
          status = "success",
          solidHeader = TRUE,
          width = NULL,
          collapsible = TRUE,
          uiOutput(ns("bh_inputs_ui")),
          conditionalPanel(
            condition = "!output.bh_has_results",
            ns = ns,
            div(
              style = "text-align: center; padding: 30px; color: #888;",
              icon("layer-group", style = "font-size: 40px; margin-bottom: 12px;"),
              h4(i18n$t("Output data will appear here")),
              p(i18n$t("Describe the fluid, the bed and the flow, then click Calculate Hydraulics."))
            )
          ),
          conditionalPanel(
            condition = "output.bh_has_results",
            ns = ns,
            fluidRow(
              column(
                width = 5,
                div(style = "display:flex; justify-content:flex-end; gap:8px; margin-bottom:6px;",
                  downloadButton(ns("bh_export_csv"), i18n$t("Export data (CSV)"), class = "btn btn-success btn-sm", style = "color:white;")),
                uiOutput(ns("bh_warnings_ui")),
                DT::dataTableOutput(ns("bh_table"))
              ),
              column(
                width = 7,
                div(style = "display:flex; justify-content:flex-end; gap:8px; margin-bottom:6px;",
                  downloadButton(ns("bh_export_plot"), i18n$t("Export plot (PDF)"), class = "btn btn-success btn-sm", style = "color:white;")),
                plotlyOutput(ns("bh_plot"), height = "480px"),
                uiOutput(ns("bh_plot_note"))
              )
            )
          )
        )
      )
    )
  )
}
