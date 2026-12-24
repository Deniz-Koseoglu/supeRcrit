#' Launch the supeRcrit Shiny Dashboard
#'
#' Launches the interactive supeRcrit dashboard, which bundles all modules (Cost Analysis; Solubility & Fractionation;
#' Design of Experiments; Kinetic Modeling; Process Simulation) into a single interface, optionally opening on a
#' chosen module.
#'
#' @param app_name The module (sidebar tab) to open first. One of \code{"com_analysis"} (default),
#' \code{"solute_characterization"}, \code{"miscibility_optimization"}, \code{"miscibility_comparison"}, \code{"lle"},
#' \code{"auxiliary_tools"}, \code{"doe_design"}, \code{"doe_analysis"}, \code{"doe_desir"}, \code{"kinetic_tws"},
#' \code{"kinetic_bic"}, \code{"kinetic_aux_tool"}, \code{"eos_components"}, \code{"eos_phase"}, \code{"run_db"}, \code{"kin_lib"},
#' \code{"kin_scaleup"} or \code{"swe_window"}.
#' @param ... Additional arguments passed to \code{\link[shiny]{runApp}} (e.g. \code{port}).
#'
#' @return Runs the dashboard (called for its side effect).
#' @export
#'
#' @examples
#' \dontrun{
#' # Launch the dashboard on the Cost Analysis module
#' run_app()
#'
#' # Open on the Design of Experiments analysis module
#' run_app("doe_analysis")
#'
#' # Open on Liquid-Liquid Extraction, on a fixed port
#' run_app("lle", port = 3838)
#' }
run_app <- function(app_name = "com_analysis", ...) {
  # Packages the dashboard attaches at start-up (see inst/shiny-app/app.R)
  required_packages <- c("shiny", "shinydashboard", "shinydashboardPlus", "shinyWidgets", "shinyjs", "shinyhelper",
                         "shiny.i18n", "shinyalert", "waiter", "rintrojs", "colourpicker", "DT", "plotly",
                         "rhandsontable", "jsonlite", "base64enc", "ggplot2")
  missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages) > 0) {
    stop("The following required packages are missing: ",
         paste(missing_packages, collapse = ", "),
         ". Please install them using: install.packages(c(\"",
         paste(missing_packages, collapse = "\", \""), "\"))")
  }

  tabs <- c("com_analysis", "solute_characterization", "miscibility_optimization", "miscibility_comparison", "lle",
            "auxiliary_tools", "doe_design", "doe_analysis", "doe_desir", "kinetic_tws", "kinetic_bic",
            "kinetic_aux_tool", "eos_components", "eos_phase", "run_db", "kin_lib", "kin_scaleup", "swe_window")
  if (length(app_name) != 1 || !app_name %in% tabs)
    stop("Module '", paste(app_name, collapse = ", "), "' is not available. Choose one of: ",
         paste0("'", tabs, "'", collapse = ", "), ".")

  app_path <- system.file("shiny-app", package = "supeRcrit")
  if (app_path == "") app_path <- "inst/shiny-app" # development checkout
  if (!dir.exists(app_path)) stop("Shiny app directory not found at: ", app_path)
  if (!file.exists(file.path(app_path, "app.R"))) stop("Main app file not found at: ", file.path(app_path, "app.R"))

  # The app reads this option once per session and opens on that tab
  old <- options(supercrit.start_tab = app_name)
  on.exit(options(old), add = TRUE)
  shiny::runApp(app_path, ...)
}
