# Run Database UI Module
# Records extraction runs (traceability / future training data): a filterable run table with an
# Add / Edit / Duplicate / Delete modal form, CSV/JSON import + export, a PDF report, a summary view
# (yield vs conditions, curve overlay) and hand-offs of a run's extraction curve to the kinetic modules.
# Everything whose label must be a plain string (choice names, modal form) is rendered server-side.
run_db_ui <- function(id, defaults, i18n) {
  ns <- NS(id)

  tagList(
    # Module-local CSS: compact table, long free-text cells cut with an ellipsis (full text in the detail panel).
    tags$head(tags$style(HTML(sprintf(
      "
      #%1$s_root .dataTables_wrapper { font-size: 12px; }
      #%1$s_root td.rdb-ellip { max-width: 220px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
      #%1$s_root .rdb-detail dt { width: 170px; }
      #%1$s_root .rdb-detail dd { margin-left: 185px; word-break: break-word; }
      #%1$s_root .rdb-actions .btn { margin-bottom: 6px; }
      ",
      id
    )))),

    div(
      id = paste0(id, "_root"),
      fluidRow(
        column(
          width = 12,

          # ====== ACTION ROW ==================================================
          fluidRow(
            class = "rdb-actions",
            column(2, actionButton(ns("add_run"), i18n$t("Add Run"), icon = icon("plus"),
                                   class = "btn btn-primary btn-block", style = "color: white;")),
            column(2, actionButton(ns("edit_run"), i18n$t("Edit"), icon = icon("pen"),
                                   class = "btn btn-default btn-block")),
            column(2, actionButton(ns("dup_run"), i18n$t("Duplicate"), icon = icon("copy"),
                                   class = "btn btn-default btn-block")),
            column(2, actionButton(ns("delete_run"), i18n$t("Delete"), icon = icon("trash"),
                                   class = "btn btn-danger btn-block", style = "color: white;")),
            column(2, actionButton(ns("import_open"), i18n$t("Import"), icon = icon("file-import"),
                                   class = "btn btn-info btn-block", style = "color: white;")),
            rp_export_dropdown_col(ns, i18n, "has_runs", width = 2)
          ),

          # Shown only while the runs of an opened project file are displayed instead of the user's database.
          uiOutput(ns("project_banner")),

          box(
            title = div(
              style = "display: flex; align-items: center;",
              span(i18n$t("Run Database")),
              div(uiOutput(ns("run_db_HELP")))
            ),
            status = "success",
            solidHeader = TRUE,
            width = NULL,

            tabsetPanel(
              id = ns("view_tabs"),

              # ---- Runs: table + selected-run detail + hand-offs ----------------------------
              tabPanel(
                title = i18n$t("Run Table"),
                value = "runs",
                br(),
                fluidRow(
                  column(6, uiOutput(ns("export_scope_ui"))),
                  column(6,
                    div(style = "text-align: right;",
                      downloadButton(ns("export_json"), i18n$t("Export JSON"), class = "btn btn-default btn-sm"),
                      tags$span(style = "margin-left: 10px; color: #6c757d;", textOutput(ns("db_status"), inline = TRUE))))
                ),
                DT::DTOutput(ns("runs_table")),
                tags$hr(),
                fluidRow(
                  column(6,
                    uiOutput(ns("run_detail")),
                    div(
                      style = "margin-top: 10px; display: flex; gap: 8px; flex-wrap: wrap;",
                      actionButton(ns("send_tws"), i18n$t("Send to Two-Site Desorption"), icon = icon("share"),
                                   class = "btn btn-success", style = "color: white;"),
                      actionButton(ns("send_bic"), i18n$t("Send to Broken-and-Intact Cells"), icon = icon("share"),
                                   class = "btn btn-success", style = "color: white;")
                    )
                  ),
                  column(6, plotly::plotlyOutput(ns("run_curve_plot"), height = "300px"))
                )
              ),

              # ---- Summary: yield vs conditions + curve overlay -----------------------------
              tabPanel(
                title = i18n$t("Summary"),
                value = "summary",
                br(),
                tags$p(class = "text-muted", style = "font-size: 12px;",
                       i18n$t("The plots use the runs that pass the table filters; the curve overlay uses the selected runs.")),
                fluidRow(
                  column(3, uiOutput(ns("sum_x_ui"))),
                  column(3, uiOutput(ns("sum_color_ui"))),
                  column(3, uiOutput(ns("curve_x_ui")))
                ),
                fluidRow(
                  column(6, plotly::plotlyOutput(ns("yield_scatter"), height = "420px")),
                  column(6, plotly::plotlyOutput(ns("curve_overlay"), height = "420px"))
                )
              )
            )
          )
        )
      )
    )
  )
}
