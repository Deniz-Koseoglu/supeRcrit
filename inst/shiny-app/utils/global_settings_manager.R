# Global Settings Manager for supeRcrit
#
# Collects settings from all inputs and applies them back.
# Used by JSON import/export and Load Defaults.

# =============================================================================
# COLLECT SETTINGS
# =============================================================================

#' Collect all current settings from Shiny inputs
#'
#' @param input Shiny input object (from main session)
#' @param default_settings Default settings structure (from config JSON)
#' @return Named list of all settings, organized by module
collect_global_settings <- function(input, default_settings) {
  settings <- list()

  # Settings that are complex data, not simple UI inputs
  excluded_settings <- c(
    "input_data", "saved_design", "multi_solutes",
    "specific_solvents", "mixtures"
  )

  for (module_name in names(default_settings)) {
    if (module_name == "behavior") next

    module_defaults <- default_settings[[module_name]]
    module_settings <- list()

    for (setting_name in names(module_defaults)) {
      if (setting_name %in% excluded_settings) next

      input_id <- paste0(module_name, "-", setting_name)
      value <- input[[input_id]]

      module_settings[[setting_name]] <- if (!is.null(value)) value else module_defaults[[setting_name]]
    }

    settings[[module_name]] <- module_settings
  }

  # Add metadata
  settings[["_metadata"]] <- list(
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    version = tryCatch(as.character(packageVersion("supeRcrit")), error = function(e) "unknown"),
    app = "supeRcrit",
    # pressure / temperature inputs are stored as displayed, so the display units are recorded with them
    units = if (exists("units_pref", mode = "function")) tryCatch(units_pref(), error = function(e) NULL) else NULL
  )

  settings
}

# Display units recorded in a settings / project file (NULL for files saved before units existed = bar / degC)
settings_units <- function(settings) {
  u <- settings[["_metadata"]][["units"]]
  if (is.null(u)) return(list(P = "bar", T = "C"))
  list(P = as.character(unlist(u$P %||% "bar"))[1], T = as.character(unlist(u$T %||% "C"))[1])
}

# Run `then` with the app's display units switched to `units` first (when they differ), so stored pressure /
# temperature values are read in the units they were saved in. The switch is applied before the next flush,
# letting the modules re-render their inputs in those units before the values are set.
with_settings_units <- function(session, units, then) {
  cur <- tryCatch(if (is.function(session$userData$units)) shiny::isolate(session$userData$units()) else NULL,
                  error = function(e) NULL)
  if (!is.null(units) && !is.null(cur) && is.function(session$userData$set_units) &&
      (!identical(units$P, cur$P) || !identical(units$T, cur$T))) {
    session$userData$set_units(P = units$P, T = units$T)
    session$onFlushed(function() shiny::isolate(then()), once = TRUE)
  } else then()
  invisible(TRUE)
}


# =============================================================================
# APPLY SETTINGS
# =============================================================================

#' Apply settings to Shiny inputs (for selected modules)
#'
#' @param session Shiny session object (main session)
#' @param settings Named list of settings to apply (only included modules)
#' @param default_settings Default settings structure (for reference)
#' @return Invisible TRUE
apply_global_settings <- function(session, settings, default_settings) {

  excluded_settings <- c(
    "input_data", "saved_design", "multi_solutes",
    "specific_solvents", "mixtures"
  )

  # Remove metadata if present
  settings[["_metadata"]] <- NULL

  for (module_name in names(settings)) {
    if (module_name == "behavior") next

    module_settings <- settings[[module_name]]
    if (!is.list(module_settings)) next

    for (setting_name in names(module_settings)) {
      if (setting_name %in% excluded_settings) next

      value <- module_settings[[setting_name]]
      input_id <- paste0(module_name, "-", setting_name)

      tryCatch(
        update_input_by_type(session, input_id, value),
        error = function(e) {},
        warning = function(w) {}
      )
    }
  }

  invisible(TRUE)
}


# =============================================================================
# HELPER: Update Input by Type
# =============================================================================

#' Update a Shiny input based on its value type
#'
#' @param session Shiny session
#' @param input_id Input ID to update
#' @param value Value to set
update_input_by_type <- function(session, input_id, value) {
  if (is.null(value)) return(invisible(NULL))

  # JSON arrays arrive as lists (read_json, simplifyVector = FALSE): flatten an array of strings to a vector.
  if (is.list(value) && length(value) > 0 && all(vapply(value, function(v) is.character(v) && length(v) == 1, logical(1)))) {
    value <- unlist(value, use.names = FALSE)
  }
  # Free-entry (create = TRUE) selectize inputs: the values must also be sent as choices or they are dropped.
  create_tag_settings <- c("k1_est", "k2_est", "ksas_est", "teval")

  tryCatch({
    if (sub("^.*-", "", input_id) %in% create_tag_settings && (is.character(value) || is.numeric(value)) && !anyNA(value)) {
      value <- as.character(value)
      updateSelectizeInput(session, input_id, choices = value, selected = value)

    } else if (is.logical(value) && length(value) == 1) {
      updateCheckboxInput(session, input_id, value = value)

    } else if (is.numeric(value) && length(value) == 1) {
      updateNumericInput(session, input_id, value = value)

    } else if (is.character(value) && length(value) == 1) {
      updateTextInput(session, input_id, value = value)
      suppressWarnings(suppressMessages({
        try(updateSelectInput(session, input_id, selected = value), silent = TRUE)
        try(updateRadioButtons(session, input_id, selected = value), silent = TRUE)
      }))

    } else if (is.character(value) && length(value) > 1) {
      suppressWarnings(suppressMessages({
        try(updateCheckboxGroupInput(session, input_id, selected = value), silent = TRUE)
        try(updateSelectInput(session, input_id, selected = value), silent = TRUE)
      }))

    } else if (is.list(value)) {
      return(invisible(NULL))

    } else {
      updateTextInput(session, input_id, value = as.character(value))
    }
  }, error = function(e) {}, warning = function(w) {})

  invisible(NULL)
}


# =============================================================================
# VALIDATION
# =============================================================================

#' Validate settings structure
#'
#' @param settings Settings object to validate
#' @return TRUE if valid
validate_settings <- function(settings) {
  is.list(settings) && length(settings) > 0
}

#' Merge settings with defaults (fill missing values)
#'
#' @param settings User settings
#' @param defaults Default settings
#' @return Merged settings
merge_with_defaults <- function(settings, defaults) {
  merged <- defaults
  for (module_name in names(settings)) {
    if (module_name %in% names(merged)) {
      for (setting_name in names(settings[[module_name]])) {
        merged[[module_name]][[setting_name]] <- settings[[module_name]][[setting_name]]
      }
    } else {
      merged[[module_name]] <- settings[[module_name]]
    }
  }
  merged
}
