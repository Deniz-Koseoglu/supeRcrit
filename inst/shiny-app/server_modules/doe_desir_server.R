doe_desir_server <- function(input, output, session, defaults, i18n, tablang, doe_rv) {



  ns <- session$ns
  i18n_r <- reactive({
    i18n
  })

  # Helper function to get numeric columns excluding integers for formatting
  get_numeric_cols_for_formatting <- function(data) {
    names(data)[sapply(data, function(x) {
      is.numeric(x) && !all(x == floor(x), na.rm = TRUE)
    })]
  }

 # Helper function to convert raw equation to LaTeX format
  convert_equation_to_latex <- function(eq) {
    if (is.null(eq) || is.na(eq) || eq == "") return("")
    
    # Start with the equation
    latex_eq <- eq
    
    # Replace multiplication asterisks with proper LaTeX notation
    # First handle coefficients multiplied by terms: "3.1*A" -> "3.1A"
    latex_eq <- gsub("([0-9.]+)\\*([A-Za-z])", "\\1 \\2", latex_eq)
    
    # Handle squared terms: "A^2" -> "A^{2}"
    latex_eq <- gsub("\\^([0-9]+)", "^{\\1}", latex_eq)
    
    # Handle interaction terms: "A*B" -> "A \\cdot B" or just "AB"
    latex_eq <- gsub("([A-Za-z])\\*([A-Za-z])", "\\1 \\\\cdot \\2", latex_eq)
    
    # Replace remaining asterisks
    latex_eq <- gsub("\\*", " \\\\cdot ", latex_eq)
    
    # Add Y = at the beginning
    latex_eq <- paste0("Y = ", latex_eq)
    
    return(latex_eq)
  }

  output$doe_desir_HELP <- renderUI({
    create_help_modal(i18n_r, "doe_desir_help_en")
  })

  # Render accordion expand/collapse button with translated tooltips
  output$accordion_toggle_btn <- renderUI({
    create_accordion_toggle_btn(ns, i18n_r, "desir_accordion")
  })

  # Source the save modal UI
  source(file.path("ui_modules", "doe_desir_ui.R"), local = TRUE)$value

  # Source intro steps
  # Reactive values for storing data
  desir_data <- reactiveValues(
    available_setups = NULL,
    available_setups_full = NULL, # Cache full analysis objects for comparison
    selected_setups = NULL,
    loaded_setups_data = list(),
    last_dtype = "coded",
    analysis_results = list(),
    desir_result = NULL,
    response_info = list(),
    refresh_trigger = NULL, # Trigger to refresh analysis list after deletion
    com_settings = NULL,    # calcom() settings received from Cost Analysis (cost objective)
    cost_scan = NULL        # quick scan of the specific cost over the design region
  )

  # Categorical factors of the loaded analyses (coded letter -> list(name, levels)); NULL when none. doe_desir()
  # optimises every level combination of these factors, so they get no numeric range input.
  desir_cat_info <- function() {
    out <- list()
    for (a in desir_data$loaded_setups_data) {
      ci <- tryCatch(a$models$initial$cat_info, error = function(e) NULL)
      for (L in names(ci)) if (is.null(out[[L]])) out[[L]] <- list(name = ci[[L]]$name, levels = ci[[L]]$levels)
    }
    if (length(out)) out else NULL
  }

  # Reactive output to check if results are available
  output$has_results <- reactive({
    !is.null(desir_data$desir_result)
  })
  outputOptions(output, "has_results", suspendWhenHidden = FALSE)

  # Observer to enable/disable result tabs based on results availability
  observe({
    has_results <- !is.null(desir_data$desir_result)
    if (has_results) {
      session$sendCustomMessage("enableTabs", list(tabsetId = ns("results_tabs")))
    } else {
      session$sendCustomMessage("disableTabs", list(tabsetId = ns("results_tabs"), keepFirst = TRUE))
    }
  })

  # ============================================================================
  # 1. LOAD AVAILABLE SETUPS (from .RData files)
  # ============================================================================

  norm_analysis_path <- function(p) {
    nm <- names(p)
    setNames(normalizePath(p, winslash = "/", mustWork = FALSE), nm)
  }

  # Desirability optimisation works on response-surface / factorial (doe_analyze) results only: saved mixture
  # (Scheffe) and Taguchi S/N analyses (type / analysis_type "mixture" / "taguchi") are not listed.
  is_rsm_analysis <- function(obj, type = NULL) {
    if (!is.null(type) && !identical(type, "rsm")) return(FALSE)
    is.list(obj) && is.null(obj$analysis_type) && is.list(obj$models) && is.list(obj$results)
  }

  # Helper function to refresh available analyses (hybrid: session + file system)
  refresh_available_analyses <- function() {
    all_analyses_info <- list() # Collect analysis info with timestamps
    n_special <- 0L # saved mixture / Taguchi analyses that are not listed

    # 1. Get from file system (.RData files) with timestamps
    file_analyses <- list_doe_analyses("doe_analysis")
    # A file saved in this session is also a session entry: list it once
    session_paths <- unlist(lapply(doe_rv$saved_analyses, function(x) {
      if (!is.null(x$filepath) && file.exists(x$filepath)) norm_analysis_path(x$filepath) else NULL
    }))
    if (length(file_analyses) > 0 && length(session_paths) > 0) {
      file_analyses <- file_analyses[!norm_analysis_path(file_analyses) %in% session_paths]
    }
    # print(paste("DEBUG: Found", length(file_analyses), "analyses from file system"))
    if (length(file_analyses) > 0) {
      for (i in seq_along(file_analyses)) {
        filepath <- file_analyses[i]
        name <- names(file_analyses)[i]

        # Load analysis to get timestamp (temporary load to get metadata)
        analysis_obj <- NULL
        timestamp <- NA
        tryCatch(
          {
            analysis_obj <- load_doe_analysis(filepath)
            if (!is_rsm_analysis(analysis_obj)) {
              n_special <- n_special + 1L
              next
            }
            timestamp <- if (!is.null(analysis_obj$metadata$timestamp)) {
              as.POSIXct(analysis_obj$metadata$timestamp)
            } else {
              # Fallback to file modification time
              file.info(filepath)$mtime
            }
          },
          error = function(e) {
            warning(paste("Could not load timestamp for", name, ":", e$message))
            timestamp <- file.info(filepath)$mtime # fallback to file mod time
          }
        )

        all_analyses_info[[length(all_analyses_info) + 1]] <- list(
          path = filepath,
          name = name,
          timestamp = timestamp,
          source = "file"
        )
      }
      # print(paste("DEBUG: File analyses:", paste(names(file_analyses), collapse = ", ")))
    }

    # 2. Get from session storage (may include just-saved analyses) with timestamps
    if (!is.null(doe_rv$saved_analyses) && length(doe_rv$saved_analyses) > 0) {
      # print(paste("DEBUG: Found", length(doe_rv$saved_analyses), "analyses in session"))
      for (saved_analysis in doe_rv$saved_analyses) {
        # Check if this is a valid analysis entry
        has_filepath <- !is.null(saved_analysis$filepath) && file.exists(saved_analysis$filepath)
        has_analysis_obj <- !is.null(saved_analysis$analysis_obj)
        
        if (!has_filepath && !has_analysis_obj) {
          next # Skip invalid entries
        }
        if (has_analysis_obj && !is_rsm_analysis(saved_analysis$analysis_obj, saved_analysis$type)) {
          n_special <- n_special + 1L
          next # Mixture / Taguchi analyses: not usable for desirability optimisation
        }
        
        # Determine path
        if (has_filepath) {
          path <- saved_analysis$filepath
        } else {
          path <- paste0("session://", saved_analysis$id)
        }

        # Get timestamp
        timestamp <- if (!is.null(saved_analysis$analysis_obj$metadata$timestamp)) {
          as.POSIXct(saved_analysis$analysis_obj$metadata$timestamp)
        } else {
          Sys.time() # Current time as fallback for newly created
        }

        all_analyses_info[[length(all_analyses_info) + 1]] <- list(
          path = path,
          name = saved_analysis$name,
          timestamp = timestamp,
          source = "session"
        )
      }
      # print(paste("DEBUG: Session analyses added:", paste(sapply(all_analyses_info[all_analyses_info$source == "session"], function(x) x$name), collapse = ", ")))
    } else {
      # print("DEBUG: No analyses in session storage")
    }

    desir_data$n_special <- n_special

    # Sort by timestamp descending (newest first), then prioritize session over file
    if (length(all_analyses_info) > 0) {
      sorted_analyses <- all_analyses_info[order(
        sapply(all_analyses_info, function(x) x$timestamp),
        sapply(all_analyses_info, function(x) if (x$source == "file") 1 else 0), # file = 1, session = 0, so session sorts first
        decreasing = c(TRUE, FALSE) # timestamp desc, source asc (session before file)
      )]

      # Take only the first 6 (most recent)
      limited_analyses <- head(sorted_analyses, 6)

      # Create the final named vector (filepath with name labels)
      final_analyses <- sapply(limited_analyses, function(x) {
        setNames(x$path, x$name)
      })
      names(final_analyses) <- sapply(limited_analyses, function(x) x$name)

      # print(paste("DEBUG: Total unique analyses:", length(all_analyses_info)))
      # print(paste("DEBUG: Limited to", length(limited_analyses), "most recent analyses"))
      desir_data$available_setups <- final_analyses

      # Cache full analysis objects for comparison
      cached_objects <- list()
      for (item in limited_analyses) {
        filepath <- item$path
        tryCatch(
          {
            # Load the full analysis object
            if (grepl("^session://", filepath)) {
              # From session storage
              session_id <- as.numeric(sub("^session://", "", filepath))
              for (saved_analysis in doe_rv$saved_analyses) {
                if (!is.null(saved_analysis$id) && saved_analysis$id == session_id) {
                  cached_objects[[filepath]] <- saved_analysis$analysis_obj
                  break
                }
              }
            } else {
              # From file system
              cached_objects[[filepath]] <- load_doe_analysis(filepath)
            }
          },
          error = function(e) {
            warning(paste("Could not cache analysis object for", item$name, ":", e$message))
          }
        )
      }
      desir_data$available_setups_full <- cached_objects
      # print(paste("DEBUG: Cached", length(cached_objects), "full analysis objects"))
    } else {
      # print("DEBUG: No analyses found from any source")
      desir_data$available_setups <- NULL
      desir_data$available_setups_full <- NULL
    }
  }

  # Initialize available setups on module load
  observe({
    refresh_available_analyses()
  })

  # Also refresh when session storage changes
  observeEvent(doe_rv$saved_analyses,
    {
      refresh_available_analyses()
    },
    ignoreNULL = FALSE
  )

  # Load Example Data button handler
  observeEvent(input$load_example_data, {
    seed_data <- doe_rv$seed_analyses
    if (length(seed_data) == 0) {
      showNotification(i18n$t("No example data available."), type = "warning")
      return()
    }
    
    # Check if seed data is already loaded (avoid duplicates)
    existing_names <- sapply(doe_rv$saved_analyses, function(x) x$name)
    seed_names <- sapply(seed_data, function(x) x$name)
    
    new_seeds <- seed_data[!seed_names %in% existing_names]
    
    if (length(new_seeds) == 0) {
      showNotification(i18n$t("Example data already loaded."), type = "message")
      return()
    }
    
    # Append seed data to saved_analyses (already has correct structure from helper)
    current_len <- length(doe_rv$saved_analyses)
    # IDs continue after the highest one in use: the list shrinks on delete,
    # so its length can repeat an ID that a remaining entry still holds
    existing_ids <- suppressWarnings(as.numeric(unlist(lapply(doe_rv$saved_analyses, function(x) x$id))))
    existing_ids <- existing_ids[!is.na(existing_ids)]
    max_id <- if (length(existing_ids) > 0) max(existing_ids) else 0
    for (i in seq_along(new_seeds)) {
      seed <- new_seeds[[i]]
      # Update ID to avoid conflicts
      seed$id <- max_id + i
      doe_rv$saved_analyses[[current_len + i]] <- seed
    }
    
    showNotification(
      sprintf(i18n$t("Loaded %d example analysis(es)."), length(new_seeds)), 
      type = "message"
    )
  })

  # Refresh when triggered by deletion
  observeEvent(desir_data$refresh_trigger, {
    refresh_available_analyses()
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  # Listen for refresh button click
  observeEvent(input$refresh_analyses, {
    refresh_available_analyses()

    # Clear all selections
    updateCheckboxGroupButtons(
      session,
      "selected_analyses",
      selected = character(0),
      disabledChoices = character(0) # Enable all choices
    )

    # Enable the refresh button itself
    shinyjs::enable("refresh_analyses")

    showNotification(i18n$t("Analysis list refreshed!"), type = "message", duration = 2)
  })

  # Render dtype selectInput with i18n
  output$dtype_ui <- renderUI({
    selectInput(ns("dtype"),
      tags$span(i18n_r()$t("Factor Type"),
        input_help(i18n_r()$t("Whether to express factor ranges in coded (-1 to +1) or uncoded (actual) units. Coded units are standardized; uncoded use the original measurement scales."),
                   title = i18n_r()$t("Factor Type"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(c("coded", "uncoded"), c(i18n_r()$t("Coded"), i18n_r()$t("Uncoded"))),
      selected = input$dtype %||% defaults$dtype %||% "coded"
    )
  })
  outputOptions(output, "dtype_ui", suspendWhenHidden = FALSE)

  # Render modbase selectInput with i18n
  output$modbase_ui <- renderUI({
    selectInput(ns("modbase"),
      tags$span(i18n_r()$t("Model Base"),
        input_help(i18n_r()$t("Which model from the DOE Analysis to use for predictions. Initial uses the full model before trimming. Final uses the simplified model after removing insignificant terms."),
                   title = i18n_r()$t("Model Base"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(c("initial", "final"), c(i18n_r()$t("Initial"), i18n_r()$t("Final"))),
      selected = input$modbase %||% defaults$modbase %||% "final"
    )
  })
  outputOptions(output, "modbase_ui", suspendWhenHidden = FALSE)

  # Render optmet selectInput with i18n
  optmet_default <- if (isTRUE(defaults$optmet %in% c("nlopt", "optim"))) defaults$optmet else "nlopt"
  output$optmet_ui <- renderUI({
    selectInput(ns("optmet"),
      tags$span(i18n_r()$t("Optimization Method"),
        input_help(i18n_r()$t("Optimization algorithm for finding factor settings that maximize overall desirability. Global searches broadly using multiple starting points (recommended). Local uses a single-start Nelder-Mead simplex method."),
                   title = i18n_r()$t("Optimization Method"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(c("nlopt", "optim"), c(
        i18n_r()$t("Non-Linear (Global)"),
        i18n_r()$t("Nelder-Mead (Local)")
      )),
      selected = optmet_default
    )
  })
  outputOptions(output, "optmet_ui", suspendWhenHidden = FALSE)

  # Render kmed selectInput with i18n
  output$kmed_ui <- renderUI({
    selectInput(ns("kmed"),
      tags$span(i18n_r()$t("Clustering"),
        input_help(i18n_r()$t("Apply k-medoids clustering to group similar optimal solutions. Auto detects the best number of clusters. None disables clustering. Useful when multiple local optima exist."),
                   title = i18n_r()$t("Clustering"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(
        c("NA", "auto", "2", "3", "4", "5"),
        c(i18n_r()$t("None"), i18n_r()$t("Auto"), "2", "3", "4", "5")
      ),
      selected = "NA"
    )
  })
  outputOptions(output, "kmed_ui", suspendWhenHidden = FALSE)

  output$use_default_ranges_ui <- renderUI({
    tags$span(
      checkboxInput(ns("use_default_ranges"), i18n_r()$t("Use Default Factor Ranges"),
                    value = isolate(input$use_default_ranges) %||% defaults$use_default_ranges),
      title = i18n_r()$t("When enabled, factor ranges are set to the coded design limits (-1 to +1) or the corresponding uncoded values. Disable to specify custom ranges.")
    )
  })

  output$spts_random_ui <- renderUI({
    numericInput(ns("spts_random"),
      tags$span(i18n_r()$t("Random Starting Points"),
        input_help(i18n_r()$t("Number of randomly generated starting points for the optimization search. More starting points increase the chance of finding the global optimum but take longer to compute."),
                   title = i18n_r()$t("Random Starting Points"), buttonLabel = i18n_r()$t("OK"))),
      value = isolate(input$spts_random) %||% defaults$spts_random, min = 10, max = 1000, step = 10
    )
  })

  output$spts_data_ui <- renderUI({
    numericInput(ns("spts_data"),
      tags$span(i18n_r()$t("Data Starting Points"),
        input_help(i18n_r()$t("Number of starting points drawn from the experimental data itself. These complement random starting points by seeding the search near observed conditions."),
                   title = i18n_r()$t("Data Starting Points"), buttonLabel = i18n_r()$t("OK"))),
      value = isolate(input$spts_data) %||% defaults$spts_data, min = 1, max = 100, step = 1
    )
  })

  # Render analysis selection UI
  output$analysis_selection_ui <- renderUI({
    setups <- desir_data$available_setups
    n_sp <- desir_data$n_special %||% 0L
    special_note <- if (n_sp > 0) div(class = "text-muted", style = "font-size: 12px; margin-top: 4px;",
      icon("info-circle"),
      sprintf(i18n_r()$t("%d saved mixture / Taguchi analysis(es) not listed: desirability optimisation uses response-surface / factorial analyses only."), n_sp))

    if (is.null(setups) || length(setups) == 0) {
      return(tagList(
        div(
          class = "alert alert-warning",
          icon("exclamation-triangle"),
          strong(i18n$t("No saved DOE analyses found.")),
          br(),
          i18n$t("Please create and save DOE analyses first in the DOE Analysis tab.")
        ),
        special_note
      ))
    }

    # setups is a named vector: names = display names, values = filepaths
    tagList(
      # Header row with label and delete button
      div(
        style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 5px;",
        tags$label(i18n$t("Available Analyses"), class = "control-label", style = "margin-bottom: 0;"),
        actionButton(
          ns("delete_selected_analyses"),
          label = i18n$t("Delete Selected"),
          icon = icon("trash-alt"),
          class = "btn-xs btn-danger",
          style = "color: white;",
          disabled = "disabled"
        )
      ),
      div(
        style = "max-height: 240px; overflow-y: auto;",
        checkboxGroupButtons(
          inputId = ns("selected_analyses"),
          label = NULL,
          choices = setups,
          selected = NULL,
          direction = "vertical",
          individual = TRUE,
          width = "100%",
          checkIcon = list(
            yes = icon("ok", lib = "glyphicon"),
            no = icon("unchecked", lib = "glyphicon")
          )
        )
      ),
      special_note
    )
  })

  # Enable/disable Delete Selected and Load Selected buttons based on checkbox selection
  observe({
    selected <- input$selected_analyses
    has_selection <- !is.null(selected) && length(selected) > 0
    shinyjs::toggleState("delete_selected_analyses", condition = has_selection)
    shinyjs::toggleState("load_analyses", condition = has_selection)
  })

  # Observer for delete button
  observeEvent(input$delete_selected_analyses, {
    req(input$selected_analyses)
    req(length(input$selected_analyses) > 0)
    
    # Get display names for selected analyses
    setups <- desir_data$available_setups
    selected_names <- names(setups)[setups %in% input$selected_analyses]
    
    # Show confirmation dialog
    showModal(modalDialog(
      title = i18n$t("Confirm Deletion"),
      p(i18n$t("Are you sure you want to delete the selected analysis/analyses?")),
      tags$ul(lapply(selected_names, function(n) tags$li(tags$strong(n)))),
      div(
        style = "background-color: #f8d7da; border: 1px solid #f5c6cb; border-radius: 4px; padding: 10px; margin-top: 10px;",
        tags$span(
          style = "color: #721c24; font-weight: bold;",
          icon("exclamation-triangle"),
          i18n$t("This will permanently delete the file(s) from disk.")
        )
      ),
      footer = tagList(
        modalButton(i18n$t("Cancel")),
        actionButton(ns("confirm_delete_analyses"), i18n$t("Delete"),
          class = "btn-danger", style = "color: white;")
      )
    ))
  })

  # Observer for confirm delete
  observeEvent(input$confirm_delete_analyses, {
    removeModal()
    
    req(input$selected_analyses)
    
    deleted_count <- 0
    for (filepath in input$selected_analyses) {
      # Delete the file if it exists on disk (not session-based)
      if (!grepl("^session://", filepath) && file.exists(filepath)) {
        tryCatch({
          file.remove(filepath)
          deleted_count <- deleted_count + 1
          # Drop the session copy of this file too, or it is listed again
          deleted_path <- norm_analysis_path(filepath)
          doe_rv$saved_analyses <- Filter(function(x) {
            is.null(x$filepath) || !identical(unname(norm_analysis_path(x$filepath)), unname(deleted_path))
          }, doe_rv$saved_analyses)
        }, error = function(e) {
          showNotification(
            paste0(i18n$t("Error deleting file: "), e$message),
            type = "error"
          )
        })
      } else if (grepl("^session://", filepath)) {
        # Remove from session storage
        session_id <- as.numeric(sub("^session://", "", filepath))
        doe_rv$saved_analyses <- Filter(function(x) {
          is.null(x$id) || x$id != session_id
        }, doe_rv$saved_analyses)
        deleted_count <- deleted_count + 1
      }
    }
    
    if (deleted_count > 0) {
      showNotification(
        paste0(i18n$t("Deleted "), deleted_count, i18n$t(" analysis/analyses")),
        type = "warning",
        duration = 3
      )
    }

    # Trigger refresh of the analysis list
    desir_data$refresh_trigger <- Sys.time()
  })

  # ============================================================================
  # 1B. MONITOR SELECTIONS AND DISABLE UNRELATED ANALYSES
  # ============================================================================

  # Observe when user selects/deselects analyses
  observeEvent(input$selected_analyses,
    {
      req(desir_data$available_setups)
      req(desir_data$available_setups_full)

      if (length(input$selected_analyses) == 0) {
        # No selections - enable everything
        updateCheckboxGroupButtons(
          session,
          "selected_analyses",
          disabledChoices = character(0)
        )
        shinyjs::enable("refresh_analyses")
        # print("DEBUG: No selections - all analyses enabled")
      } else {
        # At least one analysis selected - implement relatedness logic
        shinyjs::disable("refresh_analyses")

        # Get the reference data from the first selected analysis
        first_path <- input$selected_analyses[1]

        if (!first_path %in% names(desir_data$available_setups_full)) {
          warning(paste("Selected analysis not found in cache:", first_path))
          return()
        }

        reference_obj <- desir_data$available_setups_full[[first_path]]

        # Get Orig_Data from results$initial
        if (is.null(reference_obj$results) ||
          is.null(reference_obj$results$initial) ||
          is.null(reference_obj$results$initial$Orig_Data)) {
          warning(paste("Could not find Orig_Data in reference analysis:", first_path))
          return()
        }

        reference_data <- reference_obj$results$initial$Orig_Data
        # print(paste("DEBUG: Reference analysis:", first_path))
        # print(paste("DEBUG: Reference Orig_Data dimensions:", nrow(reference_data), "x", ncol(reference_data)))

        # Check all available analyses for compatibility
        unrelated_choices <- c()

        for (analysis_path in names(desir_data$available_setups_full)) {
          # Skip if it's the currently selected one
          if (analysis_path %in% input$selected_analyses) {
            next
          }

          current_obj <- desir_data$available_setups_full[[analysis_path]]

          # Safety check
          if (is.null(current_obj$results) ||
            is.null(current_obj$results$initial) ||
            is.null(current_obj$results$initial$Orig_Data)) {
            unrelated_choices <- c(unrelated_choices, analysis_path)
            next
          }

          current_data <- current_obj$results$initial$Orig_Data

          # Compare using identical()
          if (!identical(reference_data, current_data)) {
            unrelated_choices <- c(unrelated_choices, analysis_path)
            sc_debug(paste(
              "DEBUG: Unrelated analysis:", analysis_path,
              "- dimensions:", nrow(current_data), "x", ncol(current_data)
            ))
          } else {
            sc_debug(paste("DEBUG: Related analysis:", analysis_path))
          }
        }

        # Update UI to disable unrelated choices
        updateCheckboxGroupButtons(
          session,
          "selected_analyses",
          disabledChoices = unrelated_choices
        )

        sc_debug(paste("DEBUG: Disabled", length(unrelated_choices), "unrelated analyses"))
      }
    },
    ignoreNULL = FALSE
  )

  # ============================================================================
  # 2. LOAD SELECTED ANALYSES
  # ============================================================================

  observeEvent(input$load_analyses, {
    req(input$selected_analyses)

    # Validate selection count
    n_selected <- length(input$selected_analyses)
    if (n_selected < 2) {
      showNotification(
        i18n$t("Please select at least 2 analyses."),
        type = "error"
      )
      return()
    }

    if (n_selected > 6) {
      showNotification(
        i18n$t("Please select maximum 6 analyses."),
        type = "warning"
      )
      return()
    }

    # Load selected setups from .RData files OR session storage
    withProgress(message = i18n$t("Loading analyses..."), value = 0, {
      loaded_data <- list()

      for (i in seq_along(input$selected_analyses)) {
        filepath <- input$selected_analyses[i]
        incProgress(1 / length(input$selected_analyses),
          detail = paste(i18n$t("Loading"), basename(filepath))
        )

        tryCatch(
          {
            # Initialize variables
            analysis_obj <- NULL
            setup_name <- NULL

            # Check if this is a session-only analysis
            if (grepl("^session://", filepath)) {
              # Extract session ID
              session_id <- as.numeric(sub("^session://", "", filepath))
              sc_debug(paste("DEBUG: Loading from session, ID:", session_id))

              # Find in session storage
              for (saved_analysis in doe_rv$saved_analyses) {
                if (!is.null(saved_analysis$id) && saved_analysis$id == session_id) {
                  analysis_obj <- saved_analysis$analysis_obj
                  setup_name <- saved_analysis$name
                  sc_debug(paste("DEBUG: Found session analysis:", setup_name))
                  break
                }
              }

              if (is.null(analysis_obj)) {
                stop(paste("Session analysis with ID", session_id, "not found"))
              }
            } else {
              # Load analysis object from .RData file
              analysis_obj <- load_doe_analysis(filepath)

              # Extract setup name from metadata
              setup_name <- if (!is.null(analysis_obj$metadata$name)) {
                analysis_obj$metadata$name
              } else {
                # Fallback: use filename without extension and timestamp
                basename(tools::file_path_sans_ext(filepath))
              }
            }

            # Store the FULL analysis object (already contains doe_analyze result)
            # No need to transform - we'll use it directly
            # Same-named analyses get distinct keys instead of replacing each other
            setup_name <- make.unique(c(names(loaded_data), setup_name))[length(loaded_data) + 1]
            loaded_data[[setup_name]] <- analysis_obj
            sc_debug(paste("DEBUG: Loaded setup:", setup_name))
          },
          error = function(e) {
            showNotification(
              paste(i18n$t("Error loading"), basename(filepath), ":", e$message),
              type = "error"
            )
          }
        )
      }

      # Only one model per response can be optimised: keep the first
      loaded_resps <- sapply(loaded_data, function(x) x$metadata$parameters$response_var %||% NA_character_)
      dup_resps <- duplicated(loaded_resps) & !is.na(loaded_resps)
      if (any(dup_resps)) {
        showNotification(
          paste(i18n$t("Several selected analyses model the same response; only the first one is used for:"),
                paste(unique(loaded_resps[dup_resps]), collapse = ", ")),
          type = "warning", duration = 10
        )
        loaded_data <- loaded_data[!dup_resps]
      }

      desir_data$loaded_setups_data <- loaded_data
      desir_data$selected_setups <- names(loaded_data)

      # Calculate response ranges across all loaded setups
      response_ranges <- list()
      for (setup_name in names(loaded_data)) {
        analysis_obj <- loaded_data[[setup_name]]
        resp_var <- analysis_obj$metadata$parameters$response_var
        data <- analysis_obj$metadata$input_data

        # Ensure resp_var exists in data
        if (!is.null(resp_var) && resp_var %in% names(data) && length(data[[resp_var]]) > 0) {
          resp_values <- data[[resp_var]]

          # Handle cases where response might be numeric or factor/character
          if (is.numeric(resp_values)) {
            resp_values <- as.numeric(resp_values)
          } else {
            # Try to convert to numeric, skip if not possible
            resp_values_num <- suppressWarnings(as.numeric(resp_values))
            if (any(is.na(resp_values_num))) {
              warning(paste("Non-numeric response values found for", resp_var, "in", setup_name))
              next
            }
            resp_values <- resp_values_num
          }

          # Calculate range only if we have valid numeric values
          valid_values <- resp_values[!is.na(resp_values)]
          if (length(valid_values) > 0) {
            if (!resp_var %in% names(response_ranges)) {
              response_ranges[[resp_var]] <- c(min = Inf, max = -Inf)
            }
            response_ranges[[resp_var]]["min"] <- min(response_ranges[[resp_var]]["min"], min(valid_values))
            response_ranges[[resp_var]]["max"] <- max(response_ranges[[resp_var]]["max"], max(valid_values))
          }
        }
      }

      desir_data$response_info <- response_ranges
      sc_debug("Calculated response ranges:")
      sc_debug(str(response_ranges))
    })

    showNotification(
      paste(i18n$t("Loaded"), length(desir_data$loaded_setups_data), i18n$t("analyses successfully.")),
      type = "message"
    )
  })

  # ============================================================================
  # 3. SELECTED ANALYSES PREVIEW
  # ============================================================================

  output$selected_analyses_preview <- renderUI({
    req(desir_data$loaded_setups_data)

    if (length(desir_data$loaded_setups_data) == 0) {
      return(NULL)
    }

    # Create preview cards
    cards <- lapply(names(desir_data$loaded_setups_data), function(setup_name) {
      analysis_obj <- desir_data$loaded_setups_data[[setup_name]]
      params <- analysis_obj$metadata$parameters

      div(
        class = "alert alert-info",
        style = "margin-bottom: 10px; padding: 10px;",
        strong(setup_name),
        br(),
        tags$small(
          icon("flask"), " ", i18n$t("Response"), " ", params$response_var, br(),
          icon("cog"), " ", i18n$t("Model Order"), " ", params$mod_order, br(),
          icon("calendar"), " ", analysis_obj$metadata$timestamp
        )
      )
    })

    tagList(
      h5(i18n$t("Selected Analyses:")),
      cards
    )
  })

  # ============================================================================
  # 4. DYNAMIC DESIRABILITY SETTINGS UI
  # ============================================================================

  # Responses shown by the last render of the settings UI (NULL when empty)
  last_settings_responses <- NULL

  output$desirability_settings_ui <- renderUI({
    # Check if any analyses have been loaded
    if (length(desir_data$loaded_setups_data) == 0) {
      last_settings_responses <<- NULL
      return(div(
        class = "text-muted", 
        style = "font-style: italic; padding: 10px 0;",
        i18n$t("Load DOE analyses above to configure desirability settings.")
      ))
    }

    # Extract unique responses
    responses <- unique(sapply(desir_data$loaded_setups_data, function(x) {
      x$metadata$parameters$response_var
    }))

    # Touch objective inputs to re-render when they change (for greyed-out state)
    for (ri in seq_along(responses)) input[[paste0("obj_", ri)]]

    if (length(responses) == 0) {
      return(div(class = "alert alert-info", i18n$t("No responses found in loaded analyses.")))
    }

    # Values typed for a previous set of responses stay in `input` under the
    # same positional ids; they are reused only while the responses are unchanged
    keep_inputs <- identical(last_settings_responses, responses)
    last_settings_responses <<- responses
    cur_input <- function(id) if (keep_inputs) isolate(input[[id]]) else NULL


    # Create settings for each response
    response_settings <- lapply(seq_along(responses), function(i) {
      resp <- responses[i]
      
      # Get response data range for range badges
      resp_min <- desir_data$response_info[[resp]][["min"]] %||% 0
      resp_max <- desir_data$response_info[[resp]][["max"]] %||% 100
      resp_badge <- paste0(round(resp_min, 2), "\u2013", round(resp_max, 2))
      
      # Defaults span the observed range, rounded outwards so that they
      # cannot meet or cross for a narrow range
      lower_def <- floor(resp_min * 100) / 100
      upper_def <- ceiling(resp_max * 100) / 100
      lower_val <- cur_input(paste0("lower_", i)) %||% lower_def
      upper_val <- cur_input(paste0("upper_", i)) %||% upper_def
      target_val <- cur_input(paste0("target_", i)) %||% signif(mean(c(lower_def, upper_def)), 4)
      obj_val <- cur_input(paste0("obj_", i)) %||% "max"
      
      is_target <- identical(obj_val, "trg")

      tagList(
        h4(paste(i18n$t("Response"), i, ":", resp)),
        # Row 1: Objective + Target Value
        div(
          style = "display: flex; align-items: center; gap: 8px; margin-bottom: 8px;",
          div(
            style = "flex: 1;",
            selectInput(
              inputId = ns(paste0("obj_", i)),
              label = tags$span(i18n$t("Objective"),
                if (i == 1) input_help(i18n_r()$t("Desirability objective for this response. Maximize drives the response toward its upper limit. Minimize drives it toward its lower limit. Target aims for a specific value between the limits."),
                                       title = i18n_r()$t("Objective"), buttonLabel = i18n_r()$t("OK"))),
              choices = setNames(
                c("max", "min", "trg"),
                c(i18n$t("Maximize"), i18n$t("Minimize"), i18n$t("Target"))
              ),
              selected = obj_val,
              width = "100%"
            )
          ),
          div(
            style = paste0("flex: 1;", if (!is_target) " opacity: 0.4; pointer-events: none;" else ""),
            tags$div(
              tags$label(
                i18n$t("Target Value"),
                if (i == 1) input_help(i18n_r()$t("Desired target value for this response when the objective is set to Target. The desirability is highest at this value and decreases toward the limits. Only active when Objective is set to Target."),
                                       title = i18n_r()$t("Target Value"), buttonLabel = i18n_r()$t("OK")),
                class = "control-label",
                style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
                tags$span(resp_badge,
                  style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;"
                )
              ),
              numericInput(ns(paste0("target_", i)), label = NULL, value = target_val, step = 0.1)
            )
          )
        ),
        # Row 2: Lower Limit + Upper Limit
        div(
          style = "display: flex; align-items: center; gap: 8px; margin-bottom: 8px;",
          div(
            style = "flex: 1;",
            tags$div(
              tags$label(
                i18n$t("Lower Limit"),
                if (i == 1) input_help(i18n_r()$t("Lower boundary of the acceptable range for this response. For Maximize, the desirability is zero at or below this value. For Target, it defines the lower end of the desirability window."),
                                       title = i18n_r()$t("Lower Limit"), buttonLabel = i18n_r()$t("OK")),
                class = "control-label",
                style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
                tags$span(resp_badge,
                  style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;"
                )
              ),
              numericInput(ns(paste0("lower_", i)), label = NULL, value = lower_val, step = 0.1)
            )
          ),
          div(
            style = "flex: 1;",
            tags$div(
              tags$label(
                i18n$t("Upper Limit"),
                if (i == 1) input_help(i18n_r()$t("Upper boundary of the acceptable range for this response. For Minimize, the desirability is zero at or above this value. For Target, it defines the upper end of the desirability window."),
                                       title = i18n_r()$t("Upper Limit"), buttonLabel = i18n_r()$t("OK")),
                class = "control-label",
                style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
                tags$span(resp_badge,
                  style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;"
                )
              ),
              numericInput(ns(paste0("upper_", i)), label = NULL, value = upper_val, step = 0.1)
            )
          )
        ),
        # Row 3: Weight (Lower) + Weight (Upper)
        div(
          style = "display: flex; align-items: center; gap: 8px; margin-bottom: 8px;",
          div(
            style = "flex: 1;",
            tags$div(
              tags$label(
                i18n$t("Weight (Lower)"),
                if (i == 1) input_help(i18n_r()$t("Shape parameter for the desirability function below the target (or for the entire range when maximizing/minimizing). Values less than 1 give a convex shape (lenient), 1 is linear, and values greater than 1 give a concave shape (strict)."),
                                       title = i18n_r()$t("Weight"), buttonLabel = i18n_r()$t("OK")),
                class = "control-label",
                style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
                tags$span("0.1\u201310",
                  style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;"
                )
              ),
              numericInput(ns(paste0("weight1_", i)), label = NULL, value = cur_input(paste0("weight1_", i)) %||% 1, min = 0.1, max = 10, step = 0.1)
            )
          ),
          div(
            style = paste0("flex: 1;", if (!is_target) " opacity: 0.4; pointer-events: none;" else ""),
            tags$div(
              tags$label(
                i18n$t("Weight (Upper)"),
                class = "control-label",
                style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
                tags$span("0.1\u201310",
                  style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;"
                )
              ),
              numericInput(ns(paste0("weight2_", i)), label = NULL, value = cur_input(paste0("weight2_", i)) %||% 1, min = 0.1, max = 10, step = 0.1)
            )
          ),
          div(
            style = "flex: 1;",
            tags$div(
              tags$label(
                i18n$t("Importance"),
                if (i == 1) input_help(i18n_r()$t("Relative importance of this response in the overall desirability (1 = least, 5 = most important). The overall desirability is the importance-weighted geometric mean of the individual desirabilities; equal importances give the ordinary geometric mean. Unlike the weights, importance does not change the shape of the individual desirability function."),
                                       title = i18n_r()$t("Importance"), buttonLabel = i18n_r()$t("OK")),
                class = "control-label",
                style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
                tags$span("1–5",
                  style = "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal;"
                )
              ),
              numericInput(ns(paste0("importance_", i)), label = NULL, value = cur_input(paste0("importance_", i)) %||% 1, min = 1, max = 5, step = 1)
            )
          )
        ),
        if (i < length(responses)) hr() else NULL
      )
    })

    tagList(response_settings)
  })

  # ============================================================================
  # 5. DYNAMIC FACTOR RANGE UI
  # ============================================================================

  output$factor_range_ui <- renderUI({
    # Re-render when factor type changes
    input$dtype
    
    # Check if any analyses have been loaded
    if (length(desir_data$loaded_setups_data) == 0) {
      return(div(
        class = "text-muted", 
        style = "font-style: italic; padding: 10px 0;",
        i18n$t("Load DOE analyses above to configure factor ranges.")
      ))
    }

    # Get factors from first setup (assuming all have same factors)
    first_analysis <- desir_data$loaded_setups_data[[1]]
    data <- first_analysis$metadata$input_data

    # Identify coded factors (categorical factors are optimised over all their levels: no range input)
    cat_info <- desir_cat_info()
    coded_factors <- setdiff(grep("^[A-Z]$", names(data), value = TRUE), names(cat_info))
    cat_note <- if (length(cat_info)) div(class = "text-muted", style = "font-size: 12px; margin-top: 6px;",
      icon("info-circle"), " ",
      paste0(i18n_r()$t("Categorical factors (every level combination is optimised):"), " ",
             paste0(vapply(names(cat_info), function(L) paste0(L, " (", cat_info[[L]]$name, "): ",
                                                               paste(cat_info[[L]]$levels, collapse = ", ")), character(1)),
                    collapse = "; ")))
    
    # Get uncoded factor names if available
    realnames <- get_aligned_realnames(first_analysis, coded_factors)
    
    # Determine factor type
    factor_type <- input$dtype %||% "coded"
    is_coded <- factor_type == "coded"

    # Detect if factor type just changed (to suppress auto-correct and reset values)
    dtype_changed <- !identical(isolate(desir_data$last_dtype), factor_type)
    desir_data$last_dtype <- factor_type

    # Compute label width dynamically based on longest factor name
    label_width <- if (!is_coded && !is.null(realnames)) {
      max_label <- max(nchar(paste0(coded_factors, " (", realnames, ")")), na.rm = TRUE)
      max(50, min(200, max_label * 8))
    } else {
      15
    }

    # Create range inputs for each factor
    factor_inputs <- lapply(seq_along(coded_factors), function(i) {
      fac <- coded_factors[i]
      
      # Build label
      has_uncoded <- !is.null(realnames) && length(realnames) >= i && !is.na(realnames[i])
      fac_label <- if (!is_coded && has_uncoded) {
        paste0(fac, " (", realnames[i], ")")
      } else {
        fac
      }
      
      # Get data range - try multiple sources
      fac_range <- c(-1, 1)  # default fallback
      if (is_coded) {
        if (fac %in% names(data)) fac_range <- range(data[, fac], na.rm = TRUE)
      } else if (has_uncoded) {
        # Try input_data first, then orig_df from the model
        if (realnames[i] %in% names(data)) {
          fac_range <- range(data[, realnames[i]], na.rm = TRUE)
        } else {
          # Compute uncoded range from coded range via linear interpolation
          # coded range is always in data
          coded_range <- range(data[, fac], na.rm = TRUE)
          # Use doe_decode to get uncoded equivalents
          tryCatch({
            orig_df <- first_analysis$models$final$orig_df
            if (!is.null(orig_df) && realnames[i] %in% names(orig_df)) {
              fac_range <- range(orig_df[, realnames[i]], na.rm = TRUE)
            }
          }, error = function(e) NULL)
        }
      }
      
      # Current values - reset on dtype change, preserve otherwise
      if (dtype_changed) {
        cur_min <- fac_range[1]
        cur_max <- fac_range[2]
      } else {
        cur_min <- isolate(input[[paste0("fac_min_", fac)]])
        cur_max <- isolate(input[[paste0("fac_max_", fac)]])
        if (is.null(cur_min) || is.na(cur_min)) cur_min <- fac_range[1]
        if (is.null(cur_max) || is.na(cur_max)) cur_max <- fac_range[2]
      }
      
      badge_text <- paste0(round(fac_range[1], 2), "\u2013", round(fac_range[2], 2))
      badge_style <- "font-size: 10px; padding: 1px 5px; border-radius: 3px; background-color: #6c757d; color: white; margin-left: auto; font-weight: normal; white-space: nowrap;"
      
      div(
        style = paste0("display: flex; align-items: flex-end; gap: 8px; margin-bottom: 5px;"),
        tags$span(
          style = paste0("font-weight: bold; min-width: ", label_width, "px; text-align: right; padding-bottom: 7px;"),
          fac_label
        ),
        div(
          style = "flex: 1;",
          tags$label(
            i18n$t("Min"),
            if (i == 1) input_help(i18n_r()$t("Minimum value of this factor for the optimization search space. The optimizer will not explore below this value."),
                                    title = i18n_r()$t("Min"), buttonLabel = i18n_r()$t("OK")),
            class = "control-label",
            style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
            tags$span(badge_text, style = badge_style)
          ),
          numericInput(ns(paste0("fac_min_", fac)), label = NULL, value = round(cur_min, 2), step = 0.1) |>
            tagAppendAttributes(style = "margin-bottom: 0;")
        ),
        div(
          style = "flex: 1;",
          tags$label(
            i18n$t("Max"),
            if (i == 1) input_help(i18n_r()$t("Maximum value of this factor for the optimization search space. The optimizer will not explore above this value."),
                                    title = i18n_r()$t("Max"), buttonLabel = i18n_r()$t("OK")),
            class = "control-label",
            style = "display: flex; align-items: center; justify-content: space-between; width: 100%;",
            tags$span(badge_text, style = badge_style)
          ),
          numericInput(ns(paste0("fac_max_", fac)), label = NULL, value = round(cur_max, 2), step = 0.1) |>
            tagAppendAttributes(style = "margin-bottom: 0;")
        )
      )
    })

    tagList(factor_inputs, cat_note)
  })

  # Auto-correct factor range values when user edits them
  # Use a single observer per possible factor letter (A-Z)
  lapply(LETTERS, function(fac) {
    observeEvent(input[[paste0("fac_min_", fac)]], {
      req(desir_data$loaded_setups_data)
      req(length(desir_data$loaded_setups_data) > 0)
      
      fac_range <- get_factor_range(fac)
      if (is.null(fac_range)) return()
      
      val <- input[[paste0("fac_min_", fac)]]
      if (!is.null(val) && !is.na(val) && (val < fac_range[1] || val > fac_range[2])) {
        clamped <- max(fac_range[1], min(fac_range[2], val))
        fac_label <- get_factor_label(fac)
        showNotification(paste0(fac_label, " Min ", i18n$t("was adjusted to the valid range.")), type = "warning")
        updateNumericInput(session, paste0("fac_min_", fac), value = round(clamped, 2))
      }
    }, ignoreInit = TRUE)
    
    observeEvent(input[[paste0("fac_max_", fac)]], {
      req(desir_data$loaded_setups_data)
      req(length(desir_data$loaded_setups_data) > 0)
      
      fac_range <- get_factor_range(fac)
      if (is.null(fac_range)) return()
      
      val <- input[[paste0("fac_max_", fac)]]
      if (!is.null(val) && !is.na(val) && (val < fac_range[1] || val > fac_range[2])) {
        clamped <- max(fac_range[1], min(fac_range[2], val))
        fac_label <- get_factor_label(fac)
        showNotification(paste0(fac_label, " Max ", i18n$t("was adjusted to the valid range.")), type = "warning")
        updateNumericInput(session, paste0("fac_max_", fac), value = round(clamped, 2))
      }
    }, ignoreInit = TRUE)
  })
  
  # Helper: uncoded names aligned with the coded factor letters (NA where
  # unknown). The final model keeps names only for factors that survive
  # trimming, so they are taken from the complete initial model by letter.
  get_aligned_realnames <- function(first_analysis, coded_factors) {
    rn <- tryCatch(first_analysis$models$initial$realnames, error = function(e) NULL)
    if (is.null(rn) || !is.character(rn) || anyNA(rn)) return(NULL)
    unname(setNames(rn, LETTERS[seq_along(rn)])[coded_factors])
  }

  # Helper: get current factor range based on dtype
  get_factor_range <- function(fac) {
    tryCatch({
      first_analysis <- desir_data$loaded_setups_data[[1]]
      data <- first_analysis$metadata$input_data
      coded_factors <- grep("^[A-Z]$", names(data), value = TRUE)
      if (!(fac %in% coded_factors)) return(NULL)
      
      idx <- which(coded_factors == fac)
      realnames <- get_aligned_realnames(first_analysis, coded_factors)
      factor_type <- input$dtype %||% "coded"
      is_coded <- factor_type == "coded"
      has_uncoded <- !is.null(realnames) && length(realnames) >= idx && !is.na(realnames[idx])
      
      if (is_coded && fac %in% names(data)) {
        return(range(data[, fac], na.rm = TRUE))
      } else if (!is_coded && has_uncoded) {
        if (realnames[idx] %in% names(data)) {
          return(range(data[, realnames[idx]], na.rm = TRUE))
        }
        orig_df <- tryCatch(first_analysis$models$final$orig_df, error = function(e) NULL)
        if (!is.null(orig_df) && realnames[idx] %in% names(orig_df)) {
          return(range(orig_df[, realnames[idx]], na.rm = TRUE))
        }
      }
      return(c(-1, 1))
    }, error = function(e) NULL)
  }
  
  # Helper: get factor label based on dtype
  get_factor_label <- function(fac) {
    tryCatch({
      first_analysis <- desir_data$loaded_setups_data[[1]]
      data <- first_analysis$metadata$input_data
      coded_factors <- grep("^[A-Z]$", names(data), value = TRUE)
      idx <- which(coded_factors == fac)
      realnames <- get_aligned_realnames(first_analysis, coded_factors)
      factor_type <- input$dtype %||% "coded"
      has_uncoded <- !is.null(realnames) && length(realnames) >= idx && !is.na(realnames[idx])
      
      if (factor_type != "coded" && has_uncoded) {
        paste0(fac, " (", realnames[idx], ")")
      } else {
        fac
      }
    }, error = function(e) fac)
  }

  # ============================================================================
  # 5b. COST OBJECTIVE (specific cost of manufacturing from the Cost Analysis settings)
  # ============================================================================
  # Cost Analysis ("Send settings to DoE Desirability") puts its calcom() argument list in
  # session$userData$xfer$com_settings = list(args, label, stamp) and opens this tab. Module servers start on
  # demand (the first time their tab is opened), so the settings may already be there when this server starts:
  # the receiving observer therefore runs with ignoreInit = FALSE and remembers the stamp so that the same
  # settings are not applied twice.
  cost_fun_builder <- function() {
    if (exists("doe_cost_objective", mode = "function")) get("doe_cost_objective", mode = "function")
    else utils::getFromNamespace("doe_cost_objective", "supeRcrit")
  }
  cost_last_stamp <- NULL
  cost_xfer <- session$userData$xfer
  if (!is.null(cost_xfer)) {
    observeEvent(cost_xfer$com_settings, {
      st <- cost_xfer$com_settings
      if (!is.list(st) || !is.list(st$args)) return()
      if (!is.null(st$stamp) && identical(st$stamp, cost_last_stamp)) return()
      cost_last_stamp <<- st$stamp
      desir_data$com_settings <- st
      ru <- st$args$response_unit
      if (!is.null(ru) && ru %in% c("percent", "g", "kg")) updateSelectInput(session, "cost_yield_unit", selected = ru)
      showNotification(sprintf(i18n_r()$t("Cost settings received from Cost Analysis: %s"), st$label %||% ""), type = "message", duration = 6)
    }, ignoreInit = FALSE, ignoreNULL = TRUE)
  }

  # calcom() inputs a DoE factor can be mapped to
  cost_target_choices <- function() {
    v <- c("", "gen.pres", "gen.temp", "input.time", "gen.flow", "gen.csol_flow", "gen.extime", "gen.load")
    setNames(v, c(i18n_r()$t("(not used)"), i18n_r()$t("Pressure (bar)"), i18n_r()$t("Temperature (\u00B0C)"),
                  i18n_r()$t("Extraction time (min)"), i18n_r()$t("Main solvent flow"), i18n_r()$t("Co-solvent flow"),
                  i18n_r()$t("Batch changeover time (min)"), i18n_r()$t("Material loading (kg)")))
  }
  # Auto-guess of the COM input from a factor name
  cost_guess_target <- function(nm) {
    n <- tolower(nm)
    if (grepl("etoh|ethanol|co.?solv|cosol|csol|modifier|entrainer", n)) "gen.csol_flow"
    else if (grepl("flow|rate", n)) "gen.flow"
    else if (grepl("^p$|^p[_. ]|pres|bar|mpa", n)) "gen.pres"
    else if (grepl("^t$|^t[_. ]|temp|degc|celsius", n)) "gen.temp"
    else if (grepl("time|min|hour|^t_?h|durat", n)) "input.time"
    else if (grepl("load|mass|charge", n)) "gen.load"
    else ""
  }
  # DoE analyses (doe_analyze results) of the loaded setups, named by response
  cost_mods <- function() {
    ld <- desir_data$loaded_setups_data
    if (!length(ld)) return(list())
    out <- list()
    for (a in ld) {
      rv <- a$metadata$parameters$response_var
      if (is.null(rv) || !nzchar(rv)) next
      a$metadata <- NULL
      if (is.null(a$plots)) a$plots <- list()
      out[[rv]] <- a
    }
    out
  }
  # Factors (coded letter, real name, real range) of the first loaded analysis
  cost_factors <- function() {
    ld <- desir_data$loaded_setups_data
    if (!length(ld)) return(NULL)
    first <- ld[[1]]
    data <- first$metadata$input_data
    codes <- grep("^[A-Z]$", names(data), value = TRUE)
    rn <- get_aligned_realnames(first, codes)
    if (is.null(rn) || anyNA(rn)) return(NULL)
    orig <- tryCatch(first$results$initial$Orig_Data, error = function(e) NULL)
    if (is.null(orig)) orig <- data
    rng <- t(vapply(rn, function(f) {
      v <- suppressWarnings(as.numeric(if (f %in% names(orig)) orig[[f]] else data[[f]]))
      if (all(is.na(v))) c(NA_real_, NA_real_) else range(v, na.rm = TRUE)
    }, numeric(2)))
    data.frame(code = codes, real = rn, lo = rng[, 1], hi = rng[, 2], stringsAsFactors = FALSE)
  }
  # Current factor -> COM input map (only mapped factors)
  cost_map <- function() {
    fac <- cost_factors()
    if (is.null(fac)) return(character(0))
    v <- vapply(fac$code, function(cd) { x <- input[[paste0("cost_map_", cd)]]; if (is.null(x)) "" else as.character(x) }, character(1))
    m <- setNames(v, fac$real)
    m[nzchar(m)]
  }
  # Cost function from the received settings, the factor map and the yield choice
  cost_build <- function(modbase = "final") {
    st <- desir_data$com_settings
    if (is.null(st)) stop(i18n_r()$t("No settings received from Cost Analysis."))
    fm <- cost_map()
    if (!length(fm)) stop(i18n_r()$t("Map at least one DoE factor to a cost input."))
    if (anyDuplicated(unname(fm))) stop(i18n_r()$t("Each cost input can be mapped to one factor only."))
    yr <- input$cost_yield_resp %||% "__fixed__"
    mods <- cost_mods()
    ym <- if (!identical(yr, "__fixed__") && yr %in% names(mods)) mods[[yr]] else NULL
    cost_fun_builder()(st$args, factor_map = fm, yield_model = ym,
                       yield_response = if (is.null(ym)) NULL else yr,
                       yield_unit = input$cost_yield_unit %||% (st$args$response_unit %||% "percent"),
                       model = modbase)
  }
  # Quick scan of the specific cost over the design region (3 levels per factor; 2 when calcom() itself is used)
  cost_run_scan <- function(update_limits = TRUE) {
    fac <- cost_factors()
    cf <- tryCatch(cost_build(isolate(input$modbase) %||% "final"), error = function(e) e)
    if (inherits(cf, "error") || is.null(fac)) {
      desir_data$cost_scan <- list(error = if (inherits(cf, "error")) conditionMessage(cf) else NULL)
      return(invisible(NULL))
    }
    lv <- if (identical(attr(cf, "method"), "light")) 3 else 2
    if (nrow(fac) > 6) lv <- 2
    grid <- expand.grid(lapply(seq_len(nrow(fac)), function(i) seq(fac$lo[i], fac$hi[i], length.out = lv)), KEEP.OUT.ATTRS = FALSE)
    names(grid) <- fac$real
    vals <- tryCatch(suppressWarnings(cf(grid)), error = function(e) rep(NA_real_, nrow(grid)))
    ok <- is.finite(vals) & vals > 0
    if (!any(ok)) {
      desir_data$cost_scan <- list(error = i18n_r()$t("The cost could not be computed over the design region (check the factor mapping and units)."))
      return(invisible(NULL))
    }
    lo <- signif(min(vals[ok]), 4); hi <- signif(max(vals[ok]), 4)
    if (hi <= lo) hi <- signif(lo * 1.1 + 1e-9, 4)
    desir_data$cost_scan <- list(low = lo, high = hi, n = sum(ok), method = attr(cf, "method"))
    if (update_limits) {
      updateNumericInput(session, "cost_low", value = lo)
      updateNumericInput(session, "cost_high", value = hi)
    }
    invisible(NULL)
  }
  # Re-scan when the settings, the mapping or the yield choice change (sets default limits)
  cost_config_key <- reactive({
    st <- desir_data$com_settings
    fac <- cost_factors()
    if (is.null(st) || is.null(fac)) return(NULL)
    list(stamp = st$stamp, map = cost_map(), yr = input$cost_yield_resp, yu = input$cost_yield_unit)
  })
  observeEvent(cost_config_key(), { cost_run_scan(TRUE) }, ignoreNULL = TRUE)
  observeEvent(input$cost_scan, { cost_run_scan(TRUE) })

  output$cost_ui <- renderUI({
    st <- desir_data$com_settings
    fac <- cost_factors()
    resps <- names(cost_mods())
    cb <- checkboxInput(ns("cost_enable"), i18n_r()$t("Include the specific cost in the overall desirability"),
                        value = isTRUE(isolate(input$cost_enable)) && !is.null(st))
    head <- tagList(
      p(i18n_r()$t("Adds the specific cost of manufacturing (cost per kg extract, computed as in Cost Analysis) as one more desirability term, so the optimum balances the responses against cost."),
        style = "font-size: 12px; color: #666;"),
      if (is.null(st)) {
        div(class = "alert alert-info", style = "padding: 8px; font-size: 12px;", icon("info-circle"), " ",
            i18n_r()$t("No settings received yet. In Cost Analysis, open Export and choose 'Send settings to DoE Desirability'."))
      } else {
        div(class = "alert alert-success", style = "padding: 8px; font-size: 12px;", icon("check"), " ",
            sprintf(i18n_r()$t("Settings received from Cost Analysis: %s"), st$label %||% ""))
      },
      if (is.null(st)) shinyjs::disabled(cb) else cb
    )
    if (is.null(st)) return(head)
    if (is.null(fac)) return(tagList(head, div(class = "alert alert-warning", style = "padding: 8px; font-size: 12px;",
                                               i18n_r()$t("Load DOE analyses with real (uncoded) factor names to map their factors."))))
    ch <- cost_target_choices()
    used <- character(0)
    rows <- lapply(seq_len(nrow(fac)), function(i) {
      cur <- isolate(input[[paste0("cost_map_", fac$code[i])]])
      if (is.null(cur)) {
        g <- cost_guess_target(fac$real[i])
        if (g %in% used) g <- ""
        cur <- g
      }
      if (nzchar(cur)) used <<- c(used, cur)
      fluidRow(
        column(5, tags$div(style = "padding-top: 7px; font-weight: 600;", paste0(fac$code[i], " (", fac$real[i], ")"))),
        column(7, selectInput(ns(paste0("cost_map_", fac$code[i])), NULL, choices = ch, selected = cur))
      )
    })
    yr_cur <- isolate(input$cost_yield_resp)
    if (is.null(yr_cur) || !yr_cur %in% c(resps, "__fixed__")) {
      hit <- grep("yield|extract|oil|ext", resps, ignore.case = TRUE, value = TRUE)
      yr_cur <- if (length(hit)) hit[1] else if (length(resps)) resps[1] else "__fixed__"
    }
    yu_cur <- isolate(input$cost_yield_unit) %||% (st$args$response_unit %||% "percent")
    scan <- isolate(desir_data$cost_scan)
    tagList(
      head,
      tags$h5(tags$strong(i18n_r()$t("Factor mapping to cost inputs"))),
      p(i18n_r()$t("Each factor must be in the same units as the Cost Analysis input it replaces; inputs that are not mapped keep their Cost Analysis values."),
        style = "font-size: 11px; color: #777;"),
      rows,
      fluidRow(
        column(7, selectInput(ns("cost_yield_resp"), i18n_r()$t("Yield response"),
                              choices = c(setNames(resps, resps), setNames("__fixed__", i18n_r()$t("Fixed (yield from Cost Analysis)"))),
                              selected = yr_cur)),
        column(5, selectInput(ns("cost_yield_unit"), i18n_r()$t("Yield unit"),
                              choices = setNames(c("percent", "g", "kg"), c(i18n_r()$t("% of raw material"), "g", "kg")),
                              selected = yu_cur))
      ),
      fluidRow(
        column(4, tags$div(class = "form-group", tags$label(class = "control-label", i18n_r()$t("Goal")),
                           tags$div(style = "padding-top: 7px;", i18n_r()$t("Minimize")))),
        column(4, numericInput(ns("cost_low"), i18n_r()$t("Lower Limit"), value = isolate(input$cost_low) %||% scan$low)),
        column(4, numericInput(ns("cost_high"), i18n_r()$t("Upper Limit"), value = isolate(input$cost_high) %||% scan$high))
      ),
      fluidRow(
        column(6, selectInput(ns("cost_importance"), i18n_r()$t("Importance"), choices = as.character(1:5),
                              selected = isolate(input$cost_importance) %||% "3")),
        column(6, tags$div(style = "padding-top: 25px;",
                           actionButton(ns("cost_scan"), i18n_r()$t("Scan cost range"), icon = icon("search-dollar"), class = "btn btn-default btn-sm")))
      ),
      uiOutput(ns("cost_scan_info"))
    )
  })
  outputOptions(output, "cost_ui", suspendWhenHidden = FALSE)

  output$cost_scan_info <- renderUI({
    sc <- desir_data$cost_scan
    if (is.null(sc)) return(NULL)
    if (!is.null(sc$error)) return(div(class = "text-danger", style = "font-size: 12px;", sc$error))
    if (is.null(sc$low)) return(NULL)
    div(style = "font-size: 12px; color: #555;",
        sprintf(i18n_r()$t("Specific cost over the design region: %s to %s per kg extract (%d points). Full desirability at the lower limit, none at the upper limit."),
                format(sc$low, big.mark = ","), format(sc$high, big.mark = ","), as.integer(sc$n)))
  })
  outputOptions(output, "cost_scan_info", suspendWhenHidden = FALSE)

  # Cost argument for doe_desir() (NULL when the cost objective is off)
  cost_desir_arg <- function(modbase) {
    if (!isTRUE(input$cost_enable) || is.null(desir_data$com_settings)) return(NULL)
    cf <- cost_build(modbase)
    lo <- suppressWarnings(as.numeric(input$cost_low)); hi <- suppressWarnings(as.numeric(input$cost_high))
    if (!isTRUE(is.finite(lo)) || !isTRUE(is.finite(hi)) || lo >= hi)
      stop(i18n_r()$t("The cost Lower Limit must be less than its Upper Limit."))
    imp <- suppressWarnings(as.numeric(input$cost_importance %||% 3))
    if (!isTRUE(is.finite(imp)) || imp < 1 || imp > 5) imp <- 3
    list(fun = cf, goal = "min", limits = c(lo, hi), importance = imp)
  }

  # ============================================================================
  # 6. CALCULATE DESIRABILITY
  # ============================================================================

  observeEvent(input$calculate, {
    req(desir_data$loaded_setups_data)


    # Debug: Print all available inputs
    all_inputs <- names(reactiveValuesToList(input))
    sc_debug("All available inputs:")
    sc_debug(all_inputs)

    # Debug: Look specifically for our inputs
    desir_inputs <- all_inputs[grepl("^(obj_|lower_|upper_|target_|weight|importance_)", all_inputs)]
    sc_debug("Desirability-related inputs:")
    sc_debug(desir_inputs)


    tryCatch(
      {
        withProgress(message = i18n$t("Calculating desirability..."), value = 0, {
          # STEP 1: Extract saved analysis results (no need to re-run doe_analyze!)
          incProgress(0.1, detail = i18n$t("Loading saved analyses..."))

          mods <- list()
          n_setups <- length(desir_data$loaded_setups_data)

          for (i in seq_along(desir_data$loaded_setups_data)) {
            setup_name <- names(desir_data$loaded_setups_data)[i]
            analysis_obj <- desir_data$loaded_setups_data[[setup_name]]

            incProgress(0.4 / n_setups, detail = paste(i18n$t("Processing"), setup_name))

            # Get response variable name
            resp_var <- analysis_obj$metadata$parameters$response_var

            # Validate response variable
            if (is.null(resp_var) || resp_var == "") {
              warning(paste("Response variable is NULL or empty for setup:", setup_name))
              next
            }

            # The analysis_obj structure is:
            # - Top level: doe_analyze result + metadata we added
            # - We need to extract just the doe_analyze result parts

            # Create a clean doe_analyze result by removing our added metadata
            analysis_result <- analysis_obj
            analysis_result$metadata <- NULL # Remove our added metadata

            # CRITICAL: Ensure plots exists (validation requirement)
            # Old saved files might have plots = NULL, but validation requires it to exist
            if (is.null(analysis_result$plots)) {
              analysis_result$plots <- list()
              sc_debug(paste("WARNING: plots was NULL for", setup_name, "- set to empty list"))
            }

            # Debug: Check structure
            sc_debug(paste("Analysis result for", setup_name, "has elements:", paste(names(analysis_result), collapse = ", ")))
            sc_debug(paste("Class:", paste(class(analysis_result), collapse = ", ")))

            # Validate required elements for doe_desir
            required_elements <- c("models", "results", "plots", "statements", "call")
            missing_elements <- setdiff(required_elements, names(analysis_result))
            if (length(missing_elements) > 0) {
              warning(paste("Missing required elements for", setup_name, ":", paste(missing_elements, collapse = ", ")))
              next
            }

            mods[[resp_var]] <- analysis_result
          }

          desir_data$analysis_results <- mods
          sc_debug(paste("Loaded", length(mods), "analysis results"))
          sc_debug(paste("Response variables:", paste(names(mods), collapse = ", ")))

          # Validate that we have analyses
          if (length(mods) == 0) {
            stop(i18n$t("No valid analyses were loaded. Please check your saved analysis files."))
          }

          # STEP 2: Prepare desirability parameters
          incProgress(0.2, detail = i18n$t("Preparing parameters..."))

          responses <- names(mods)
          n_resp <- length(responses)

          sc_debug(paste("Number of responses for desirability:", n_resp))

          # Additional validation
          if (n_resp < 2) {
            stop(paste(i18n$t("Desirability function requires at least 2 responses. Only found:"), n_resp))
          }

          # Build frng
          if (input$use_default_ranges) {
            frng <- "default"
            sc_debug("Using default factor ranges")
          } else {
            # Get coded factors
            first_analysis <- desir_data$loaded_setups_data[[1]]
            data <- first_analysis$metadata$input_data
            coded_factors <- setdiff(grep("^[A-Z]$", names(data), value = TRUE), names(desir_cat_info()))

            frng <- list()
            sc_debug("Building custom factor ranges")
            for (fac in coded_factors) {
              frng[[fac]] <- c(
                input[[paste0("fac_min_", fac)]],
                input[[paste0("fac_max_", fac)]]
              )
            }
          }

          sc_debug("frng structure:")
          str(frng)

          # Build dsrng
          dsrng <- list()
          obj <- character(n_resp)
          wts <- list() # Initialize as list (one element per response)
          imp <- rep(1, length(responses)) # response importances (weighted geometric mean)

          for (i in seq_along(responses)) {
            resp <- responses[i]

            # Debug: Check what we're looking for
            lower_id <- paste0("lower_", i)
            upper_id <- paste0("upper_", i)
            obj_id <- paste0("obj_", i)

            sc_debug(paste("Looking for inputs:", lower_id, upper_id, obj_id))

            lower <- input[[lower_id]]
            upper <- input[[upper_id]]
            objective <- input[[obj_id]]

            # Validation: Check if inputs exist
            if (is.null(lower) || is.null(upper) || is.null(objective)) {
              stop(paste(
                "Missing input values for response", i, ":", resp,
                "- lower:", is.null(lower),
                "- upper:", is.null(upper),
                "- objective:", is.null(objective)
              ))
            }

            sc_debug(paste("Response", i, "values - lower:", lower, "upper:", upper, "objective:", objective))

            # A zero-width or inverted range gives a degenerate desirability function
            if (!isTRUE(is.finite(lower)) || !isTRUE(is.finite(upper)) || lower >= upper) {
              stop(paste(i18n$t("Lower Limit must be less than Upper Limit for response:"), resp))
            }

            if (objective == "trg") {
              target_id <- paste0("target_", i)
              target <- input[[target_id]]

              if (is.null(target)) {
                stop(paste("Missing target value for response", i, ":", resp))
              }
              if (!isTRUE(is.finite(target)) || target <= lower || target >= upper) {
                stop(paste(i18n$t("Target Value must lie between the Lower and Upper Limits for response:"), resp))
              }

              dsrng[[resp]] <- c(lower, target, upper)

              # Get weights with proper defaults
              weight1 <- input[[paste0("weight1_", i)]]
              weight2 <- input[[paste0("weight2_", i)]]

              # Ensure weights are not NULL
              if (is.null(weight1)) weight1 <- 1
              if (is.null(weight2)) weight2 <- 1

              # Both weights as a length-2 vector for target objective
              wts[[i]] <- c(weight1, weight2)
            } else {
              dsrng[[resp]] <- c(lower, upper)

              # For max/min: get single weight
              weight1 <- input[[paste0("weight1_", i)]]

              # Ensure weight is not NULL
              if (is.null(weight1)) weight1 <- 1

              # Single weight for max/min objective
              wts[[i]] <- weight1
            }

            obj[i] <- objective

            # Importance (1-5) of this response in the overall desirability
            imp_i <- suppressWarnings(as.numeric(input[[paste0("importance_", i)]]))
            if (length(imp_i) != 1 || is.na(imp_i)) imp_i <- 1
            if (imp_i < 1 || imp_i > 5) stop(paste(i18n$t("Importance must be between 1 and 5 for response:"), resp))
            imp[i] <- imp_i
          }

          # Additional validation for wts
          if (length(wts) == 0) {
            stop("No weights were collected. Check that weight inputs are properly defined.")
          }

          sc_debug("Final weights vector:")
          sc_debug(wts)
          sc_debug(paste("Length of wts:", length(wts)))




          # STEP 3: Run doe_desir
          incProgress(0.2, detail = i18n$t("Optimizing desirability..."))


          kmed_val <- if (input$kmed == "NA") NA else if (input$kmed == "auto") "auto" else as.numeric(input$kmed)

          # cat("\n=== DEBUG: doe_desir parameters ===\n")

          # cat("mods:\n")
          # # print(names(mods))
          # cat("mods class:", class(mods), "\n")
          # cat("mods names:", names(mods), "\n\n")

          # cat("dsrng:\n")
          # print(str(dsrng))
          # cat("dsrng class:", class(dsrng), "\n")
          # cat("dsrng names:", names(dsrng), "\n\n")

          # cat("frng:\n")
          # print(str(frng))
          # cat("frng class:", class(frng), "\n")
          # if (is.list(frng)) cat("frng names:", names(frng), "\n")
          # cat("frng value:", frng, "\n\n")

          # cat("obj:\n")
          # print(obj)
          # cat("obj class:", class(obj), "\n")
          # cat("obj length:", length(obj), "\n\n")

          # cat("dtype:\n")
          # print(input$dtype)
          # cat("dtype class:", class(input$dtype), "\n\n")

          # cat("wts:\n")
          # print(wts)
          # cat("wts class:", class(wts), "\n")
          # cat("wts length:", length(wts), "\n\n")

          # cat("spts:\n")
          spts_val <- c(input$spts_random, input$spts_data)
          # print(spts_val)
          # cat("spts class:", class(spts_val), "\n")
          # cat("spts length:", length(spts_val), "\n\n")

          # cat("modbase:\n")
          # print(input$modbase)
          # cat("modbase class:", class(input$modbase), "\n\n")

          # cat("optmet:\n")
          # print(input$optmet)
          # cat("optmet class:", class(input$optmet), "\n\n")

          # cat("kmed:\n")
          # print(kmed_val)
          # cat("kmed class:", class(kmed_val), "\n\n")

          # cat("export: 'none'\n")
          # cat("silent: TRUE\n")
          # cat("=== END DEBUG ===\n\n")
          # browser()


          # Optional cost objective (Cost objective panel)
          cost_arg <- cost_desir_arg(input$modbase %||% "final")

          desir_result <- doe_desir(
            mods = mods,
            dsrng = dsrng,
            frng = frng,
            obj = obj,
            dtype = input$dtype,
            wts = wts,
            spts = c(input$spts_random, input$spts_data),
            modbase = input$modbase,
            optmet = input$optmet,
            kmed = kmed_val,
            export = "none",
            silent = FALSE,
            importance = imp,
            cost = cost_arg
          )
          #           doe_lst1 <- load_internal("doe_lst1")

          # desir_result <- doe_desir(mods = doe_lst1,
          #                      dsrng = list(CarnosicAcid_mgg = c(0,150),
          #                      Carnosol_mgg = c(0,65), ExtYield = c(1,7)),
          #                      frng = list(B = c(40,60), A = c(10,30), C = c(1,3)),
          #                      obj = c("max", "max", "max"),
          #                      dtype = "uncoded",
          #                      wts = rep(1,3),
          #                      spts = c(100,10),
          #                      modbase = "final",
          #                      optmet = "nlopt",
          #                      kmed = "auto",
          #                      export = "none",
          #                      silent = FALSE)

          desir_data$desir_result <- desir_result
          desir_data$modbase_used <- input$modbase   # model base used, for the overlay / sweet-spot surfaces

          incProgress(0.1, detail = i18n$t("Complete!"))
        })

        showNotification(
          i18n$t("Desirability analysis completed successfully!"),
          type = "message"
        )
      },
      error = function(e) {
        showNotification(
          paste(i18n$t("Error in desirability calculation:"), e$message),
          type = "error"
        )
      }
    )
  })

  # ============================================================================
  # 7. RENDER RESULTS - SUMMARY TAB
  # ============================================================================

  output$factor_limits_table <- DT::renderDataTable(
    {
      req(desir_data$desir_result)

      # Prepare pretty column names
      add_prettynames <- c(
        i18n_r()$t("Code Name"),
        i18n_r()$t("Name"),
        i18n_r()$t("Goal"),
        i18n_r()$t("Lower Limit"),
        i18n_r()$t("Upper Limit"),
        i18n_r()$t("Lower Limit (Uncoded)"),
        i18n_r()$t("Upper Limit (Uncoded)")
      )

      # Prepare translations for goal column
      goal_translations <- c(
        "in_range" = i18n_r()$t("In Range")
      )

      # Transform data
      dt_data <- desir_data$desir_result$factor_lims
      dt_data$goal <- my_mapvalues(dt_data$goal, names(goal_translations), goal_translations, warn_missing = FALSE)

      # Get numeric columns for formatting
      numeric_cols <- get_numeric_cols_for_formatting(dt_data)

      DT::datatable(
        dt_data,
        colnames = add_prettynames,
        options = list(
          dom = "t",
          pageLength = 20,
          language = tablang()
        ),
        rownames = FALSE,
        escape = FALSE
      ) %>% DT::formatRound(columns = numeric_cols, digits = 5)
    },
    server = FALSE
  )

  output$response_limits_table <- DT::renderDataTable(
    {
      req(desir_data$desir_result)

      # Transform data
      dt_data <- desir_data$desir_result$response_lims
      cost_nm <- desir_data$desir_result$cost$name
      if (!is.null(cost_nm)) dt_data$name[dt_data$name == cost_nm] <- i18n_r()$t("Specific cost (per kg extract)")
      
      # Prepare translations for goal column
      goal_translations <- c(
        "max" = i18n_r()$t("Maximize"),
        "min" = i18n_r()$t("Minimize"),
        "trg" = i18n_r()$t("Target")
      )
      dt_data$goal <- my_mapvalues(dt_data$goal, names(goal_translations), goal_translations, warn_missing = FALSE)

      # Build pretty names dynamically based on actual columns
      col_name_map <- c(
        name = i18n_r()$t("Name"),
        goal = i18n_r()$t("Goal"),
        lower_lim = i18n_r()$t("Lower Limit"),
        target = i18n_r()$t("Target Value"),
        upper_lim = i18n_r()$t("Upper Limit"),
        lower_wt = i18n_r()$t("Lower Weight"),
        upper_wt = i18n_r()$t("Upper Weight"),
        importance = i18n_r()$t("Importance")
      )
      add_prettynames <- unname(col_name_map[colnames(dt_data)])
      add_prettynames[is.na(add_prettynames)] <- colnames(dt_data)[is.na(add_prettynames)]

      # Get numeric columns for formatting
      numeric_cols <- get_numeric_cols_for_formatting(dt_data)

      DT::datatable(
        dt_data,
        colnames = add_prettynames,
        options = list(
          dom = "t",
          pageLength = 20,
          language = tablang()
        ),
        rownames = FALSE,
        escape = FALSE
      ) %>% DT::formatRound(columns = numeric_cols, digits = 2)
    },
    server = FALSE
  )

  output$model_summaries_table <- DT::renderDataTable(
    {
      req(desir_data$desir_result)

      # Prepare pretty column names
      add_prettynames <- c(
        i18n_r()$t("Response"),
        i18n_r()$t("Model Type"),
        i18n_r()$t("Order"),
        i18n_r()$t("R²"),
        i18n_r()$t("Adjusted R²"),
        i18n_r()$t("Standard Error"),
        i18n_r()$t("F"),
        i18n_r()$t("Degrees of Freedom 1"),
        i18n_r()$t("Degrees of Freedom 2"),
        i18n_r()$t("Lack of Fit p-value"),
        i18n_r()$t("Model Equation")
      )

      # Prepare translations for model_type column
      model_type_translations <- c(
        "initial" = i18n_r()$t("Initial"),
        "final" = i18n_r()$t("Final")
      )

      # Transform data
      dt_data <- desir_data$desir_result$mod_sums
      dt_data$model_type <- my_mapvalues(dt_data$model_type, names(model_type_translations), model_type_translations, warn_missing = FALSE)

      # Store original equations for modal display
      original_equations <- dt_data$model_equation
      
      # Replace equation column with just a view button
      dt_data$model_equation <- sapply(seq_along(original_equations), function(i) {
        eq <- original_equations[i]
        # Create a button that triggers the modal
        paste0(
          '<button class="btn btn-xs btn-info view-equation-btn" ',
          'data-equation="', htmltools::htmlEscape(eq), '" ',
          'data-response="', htmltools::htmlEscape(dt_data$response[i]), '" ',
          'data-model-type="', htmltools::htmlEscape(dt_data$model_type[i]), '" ',
          'style="padding: 4px 10px;" ',
          'title="', i18n_r()$t("View full equation"), '">',
          '<i class="fa fa-eye"></i> ', i18n_r()$t("View"),
          '</button>'
        )
      })

      # Get numeric columns for formatting (excluding the equation column now)
      numeric_cols <- get_numeric_cols_for_formatting(dt_data[, !names(dt_data) %in% "model_equation"])

      DT::datatable(
        dt_data,
        extensions = "Buttons",
        colnames = add_prettynames,
        options = list(
          scrollX = TRUE,
          pageLength = 20,
          dom = "Bfrtip",
          language = tablang(),
          columnDefs = list(
            list(width = '100px', targets = ncol(dt_data) - 1, className = 'dt-center')  # Narrow centered column for button
          ),
          buttons = create_dt_export_buttons(i18n_r, "supercrit_doe_desir_model_summaries")
        ),
        rownames = FALSE,
        escape = FALSE  # Important: allow HTML in cells
      ) %>% DT::formatRound(columns = numeric_cols, digits = 5)
    },
    server = FALSE
  )
  
  # Observer for equation view button clicks (using JavaScript callback)
  observeEvent(input$equation_modal_data, {
    req(input$equation_modal_data)
    
    eq_data <- input$equation_modal_data
    raw_equation <- eq_data$equation
    response_name <- eq_data$response
    model_type <- eq_data$model_type
    
    # Convert to LaTeX
    latex_equation <- convert_equation_to_latex(raw_equation)
    
    showModal(modalDialog(
      title = paste0(i18n_r()$t("Model Equation"), " - ", response_name, " (", model_type, ")"),
      size = "l",
      easyClose = TRUE,
      
      # Mathematical notation section
      div(
        style = "margin-bottom: 20px;",
        tags$h5(i18n_r()$t("Mathematical Notation:"), style = "margin-bottom: 10px; color: #333;"),
        div(
          id = ns("latex_equation_display"),
          style = "background-color: #f8f9fa; padding: 20px; border-radius: 8px; text-align: center; font-size: 1.2em; overflow-x: auto;",
          # KaTeX will render here
          tags$span(class = "latex-equation", `data-equation` = latex_equation)
        )
      ),
      
      # Raw equation section
      div(
        tags$h5(i18n_r()$t("Raw Equation:"), style = "margin-bottom: 10px; color: #333;"),
        div(
          style = "background-color: #f0f0f0; padding: 15px; border-radius: 8px; font-family: 'Courier New', monospace; font-size: 0.9em; word-wrap: break-word; overflow-x: auto;",
          raw_equation
        )
      ),
      
      # JavaScript to render KaTeX
      tags$script(HTML(sprintf("
        setTimeout(function() {
          var latexEl = document.querySelector('#%s .latex-equation');
          if (latexEl && typeof katex !== 'undefined') {
            var equation = latexEl.getAttribute('data-equation');
            try {
              katex.render(equation, latexEl, {
                throwOnError: false,
                displayMode: true
              });
            } catch(e) {
              console.log('KaTeX render error:', e);
              latexEl.textContent = equation;
            }
          }
        }, 100);
      ", ns("latex_equation_display")))),
      
      footer = modalButton(i18n_r()$t("Close"))
    ))
  })

  # ============================================================================
  # 8. RENDER RESULTS - OPTIMIZATION TAB
  # ============================================================================

  # Helper: build grouped header DT container for desirability output tables
  build_desir_sketch <- function(col_names, c_facs, uc_facs, resps) {
    cost_nm <- desir_data$desir_result$cost$name
    cat_cols <- as.character(desir_data$desir_result$categorical$name)  # categorical level columns (if any)
    # Categorize columns
    str_coded <- paste0("str_", c_facs)
    str_uncoded <- paste0("str_", uc_facs)
    di_cols <- paste0("di_", resps)
    
    # Build display names, group assignments, and tooltips
    groups <- character(length(col_names))
    display <- character(length(col_names))
    tooltips <- character(length(col_names))
    
    for (j in seq_along(col_names)) {
      cn <- col_names[j]
      if (cn == "type") {
        groups[j] <- ""
        display[j] <- i18n_r()$t("Type")
        tooltips[j] <- i18n_r()$t("Starting point source: random or from design data")
      } else if (cn %in% str_coded) {
        groups[j] <- i18n_r()$t("Starting Points (Coded)")
        display[j] <- gsub("str_", "", cn)
        tooltips[j] <- paste0(i18n_r()$t("Starting point for coded factor"), " ", gsub("str_", "", cn))
      } else if (cn %in% str_uncoded) {
        groups[j] <- i18n_r()$t("Starting Points (Uncoded)")
        display[j] <- gsub("str_", "", cn)
        tooltips[j] <- paste0(i18n_r()$t("Starting point for uncoded factor"), " ", gsub("str_", "", cn))
      } else if (cn %in% cat_cols) {
        groups[j] <- i18n_r()$t("Optimal Values (Uncoded)")
        display[j] <- cn
        tooltips[j] <- paste0(i18n_r()$t("Level of the categorical factor"), " ", cn)
      } else if (cn %in% c_facs) {
        groups[j] <- i18n_r()$t("Optimal Values (Coded)")
        display[j] <- cn
        tooltips[j] <- paste0(i18n_r()$t("Optimized coded factor value for"), " ", cn)
      } else if (cn %in% uc_facs) {
        groups[j] <- i18n_r()$t("Optimal Values (Uncoded)")
        display[j] <- cn
        tooltips[j] <- paste0(i18n_r()$t("Optimized uncoded factor value for"), " ", cn)
      } else if (!is.null(cost_nm) && cn %in% c(cost_nm, paste0("di_", cost_nm))) {
        is_d <- cn != cost_nm
        groups[j] <- if (is_d) i18n_r()$t("Individual Desirability") else i18n_r()$t("Predicted Responses")
        display[j] <- i18n_r()$t("Specific cost")
        tooltips[j] <- if (is_d) i18n_r()$t("Desirability of the specific cost (0\u20131)") else i18n_r()$t("Predicted specific cost of manufacturing (cost per kg extract)")
      } else if (cn %in% resps) {
        groups[j] <- i18n_r()$t("Predicted Responses")
        display[j] <- cn
        tooltips[j] <- paste0(i18n_r()$t("Predicted response value for"), " ", cn)
      } else if (cn %in% di_cols) {
        groups[j] <- i18n_r()$t("Individual Desirability")
        resp_name <- gsub("di_", "", cn)
        display[j] <- resp_name
        tooltips[j] <- paste0(i18n_r()$t("Individual desirability score for"), " ", resp_name, " (0\u20131)")
      } else if (cn == "DO") {
        groups[j] <- i18n_r()$t("Individual Desirability")
        display[j] <- "DO"
        tooltips[j] <- i18n_r()$t("Overall desirability (geometric mean of individual desirabilities)")
      } else if (cn == "Clustering") {
        groups[j] <- ""
        display[j] <- i18n_r()$t("Cluster")
        tooltips[j] <- i18n_r()$t("K-medoids cluster assignment")
      } else {
        groups[j] <- ""
        display[j] <- cn
        tooltips[j] <- cn
      }
    }
    
    # Build the two-row header
    unique_groups <- rle(groups)
    
    header_row1 <- tags$tr(
      lapply(seq_along(unique_groups$lengths), function(k) {
        grp <- unique_groups$values[k]
        span <- unique_groups$lengths[k]
        if (grp == "") {
          idx <- sum(unique_groups$lengths[seq_len(k - 1)]) + seq_len(span)
          lapply(idx, function(ii) tags$th(rowspan = 2, display[ii], title = tooltips[ii],
            style = "vertical-align: bottom; text-align: center; border-left: 2px solid #ccc; cursor: help;"))
        } else {
          list(tags$th(colspan = span, grp, style = "text-align: center; border-bottom: 2px solid #ddd; border-left: 2px solid #ccc;"))
        }
      })
    )
    
    # Second row: only grouped columns
    header_row2_items <- list()
    for (k in seq_along(unique_groups$lengths)) {
      grp <- unique_groups$values[k]
      span <- unique_groups$lengths[k]
      if (grp != "") {
        idx <- sum(unique_groups$lengths[seq_len(k - 1)]) + seq_len(span)
        for (ii in idx) {
          is_first_in_group <- (ii == idx[1])
          border_style <- if (is_first_in_group) "text-align: center; border-left: 2px solid #ccc; cursor: help;" else "text-align: center; cursor: help;"
          header_row2_items <- c(header_row2_items, list(tags$th(display[ii], title = tooltips[ii], style = border_style)))
        }
      }
    }
    header_row2 <- tags$tr(header_row2_items)
    
    htmltools::withTags(table(
      class = "display",
      thead(header_row1, header_row2)
    ))
    
    # Find group boundary column indices (0-based for JS)
    boundary_cols <- c()
    unique_groups <- rle(groups)
    pos <- 0
    for (k in seq_along(unique_groups$lengths)) {
      if (k > 1) boundary_cols <- c(boundary_cols, pos)
      pos <- pos + unique_groups$lengths[k]
    }
    
    list(
      sketch = htmltools::withTags(table(class = "display", thead(header_row1, header_row2))),
      boundary_cols = as.list(boundary_cols)
    )
  }

  # Helper: extract factor/response info from desir result
  get_desir_col_info <- function() {
    first_analysis <- desir_data$loaded_setups_data[[1]]
    data <- first_analysis$metadata$input_data
    c_facs <- grep("^[A-Z]$", names(data), value = TRUE)
    realnames <- get_aligned_realnames(first_analysis, c_facs)
    uc_facs <- if (!is.null(realnames) && !any(is.na(realnames))) realnames else c_facs
    resps <- unique(sapply(desir_data$loaded_setups_data, function(x) x$metadata$parameters$response_var))
    cost_nm <- desir_data$desir_result$cost$name
    if (!is.null(cost_nm)) resps <- c(resps, cost_nm)
    list(c_facs = c_facs, uc_facs = uc_facs, resps = resps)
  }

  output$unique_solutions_table <- DT::renderDataTable(
    {
      req(desir_data$desir_result)

      my_data <- desir_data$desir_result$unique_solutions
      col_info <- get_desir_col_info()
      
      # Build grouped header
      sketch_info <- build_desir_sketch(colnames(my_data), col_info$c_facs, col_info$uc_facs, col_info$resps)

      # Identify column groups for smart rounding
      di_cols <- grep("^di_|^DO$", colnames(my_data), value = TRUE)
      coded_cols <- colnames(my_data)[colnames(my_data) %in% c(col_info$c_facs, paste0("str_", col_info$c_facs))]
      other_numeric <- setdiff(get_numeric_cols_for_formatting(my_data), c(di_cols, coded_cols))

      # Smart format coded factors: remove trailing zeros
      for (cc in coded_cols) {
        if (cc %in% colnames(my_data) && is.numeric(my_data[[cc]])) {
          my_data[[cc]] <- sapply(my_data[[cc]], function(v) if (is.na(v)) NA else sub("\\.$", "", sub("0+$", "", formatC(v, digits = 4, format = "f"))))
        }
      }

      dt <- DT::datatable(
        my_data,
        container = sketch_info$sketch,
        options = list(
          scrollX = TRUE,
          pageLength = 10,
          columnDefs = list(
            list(className = "dt-center", targets = "_all"),
            list(className = "dt-group-border", targets = sketch_info$boundary_cols)
          ),
          initComplete = htmlwidgets::JS("function(settings, json) { $(this.api().table().node()).find('td.dt-group-border, th.dt-group-border').css('border-left', '2px solid #ccc'); }"),
          dom = "Bfrtip",
          language = tablang(),
          buttons = create_dt_export_buttons(i18n_r, "desirability_unique_solutions")
        ),
        extensions = "Buttons",
        rownames = FALSE
      )
      if (length(di_cols) > 0) dt <- dt %>% DT::formatRound(columns = di_cols, digits = 3)
      if (length(other_numeric) > 0) dt <- dt %>% DT::formatRound(columns = other_numeric, digits = 2)
      dt
    },
    server = FALSE
  )

  output$output_data_table <- DT::renderDataTable(
    {
      req(desir_data$desir_result)

      my_data <- desir_data$desir_result$output_data
      col_info <- get_desir_col_info()
      
      # Build grouped header
      sketch_info <- build_desir_sketch(colnames(my_data), col_info$c_facs, col_info$uc_facs, col_info$resps)

      # Identify column groups for smart rounding
      di_cols <- grep("^di_|^DO$", colnames(my_data), value = TRUE)
      coded_cols <- colnames(my_data)[colnames(my_data) %in% c(col_info$c_facs, paste0("str_", col_info$c_facs))]
      other_numeric <- setdiff(get_numeric_cols_for_formatting(my_data), c(di_cols, coded_cols))

      # Smart format coded factors: remove trailing zeros
      for (cc in coded_cols) {
        if (cc %in% colnames(my_data) && is.numeric(my_data[[cc]])) {
          my_data[[cc]] <- sapply(my_data[[cc]], function(v) if (is.na(v)) NA else sub("\\.$", "", sub("0+$", "", formatC(v, digits = 4, format = "f"))))
        }
      }

      dt <- DT::datatable(
        my_data,
        container = sketch_info$sketch,
        options = list(
          scrollX = TRUE,
          pageLength = 20,
          columnDefs = list(
            list(className = "dt-center", targets = "_all"),
            list(className = "dt-group-border", targets = sketch_info$boundary_cols)
          ),
          initComplete = htmlwidgets::JS("function(settings, json) { $(this.api().table().node()).find('td.dt-group-border, th.dt-group-border').css('border-left', '2px solid #ccc'); }"),
          dom = "Bfrtip",
          language = tablang(),
          buttons = create_dt_export_buttons(i18n_r, "desirability_output_data")
        ),
        extensions = "Buttons",
        rownames = FALSE
      )
      if (length(di_cols) > 0) dt <- dt %>% DT::formatRound(columns = di_cols, digits = 3)
      if (length(other_numeric) > 0) dt <- dt %>% DT::formatRound(columns = other_numeric, digits = 2)
      dt
    },
    server = FALSE
  )

  output$orig_data_table <- DT::renderDataTable(
    {
      req(desir_data$desir_result)

      my_data <- desir_data$desir_result$orig_data
      col_names <- colnames(my_data)
      
      # Categorize columns into two groups
      di_and_do <- grep("^di_|^DO$", col_names, value = TRUE)
      orig_cols <- setdiff(col_names, di_and_do)
      
      # Build display names and tooltips
      display <- sapply(col_names, function(cn) {
        if (grepl("^di_", cn)) gsub("di_", "", cn)
        else if (cn == "DO") "DO"
        else cn
      })
      
      tooltips <- sapply(col_names, function(cn) {
        if (grepl("^di_", cn)) paste0(i18n_r()$t("Individual desirability score for"), " ", gsub("di_", "", cn), " (0\u20131)")
        else if (cn == "DO") i18n_r()$t("Overall desirability (geometric mean of individual desirabilities)")
        else cn
      })
      
      # Build two-row header
      n_orig <- length(orig_cols)
      n_desir <- length(di_and_do)
      
      header_row1 <- tags$tr(
        tags$th(colspan = n_orig, i18n_r()$t("Original Data"),
          style = "text-align: center; border-bottom: 2px solid #ddd;"),
        tags$th(colspan = n_desir, i18n_r()$t("Desirabilities"),
          style = "text-align: center; border-bottom: 2px solid #ddd; border-left: 2px solid #ccc;")
      )
      
      header_row2 <- tags$tr(
        lapply(seq_along(col_names), function(j) {
          is_first_desir <- (col_names[j] == di_and_do[1])
          border_style <- if (is_first_desir) "text-align: center; border-left: 2px solid #ccc; cursor: help;" else "text-align: center; cursor: help;"
          tags$th(display[j], title = tooltips[j], style = border_style)
        })
      )
      
      sketch <- htmltools::withTags(table(
        class = "display",
        thead(header_row1, header_row2)
      ))
      
      # Boundary column (first desirability column, 0-based)
      boundary_idx <- which(col_names == di_and_do[1]) - 1
      
      # Identify column groups for rounding
      other_numeric <- setdiff(get_numeric_cols_for_formatting(my_data), di_and_do)

      dt <- DT::datatable(
        my_data,
        container = sketch,
        options = list(
          scrollX = TRUE,
          pageLength = 20,
          columnDefs = list(
            list(className = "dt-center", targets = "_all"),
            list(className = "dt-group-border", targets = list(boundary_idx))
          ),
          initComplete = htmlwidgets::JS("function(settings, json) { $(this.api().table().node()).find('td.dt-group-border, th.dt-group-border').css('border-left', '2px solid #ccc'); }"),
          dom = "Bfrtip",
          language = tablang(),
          buttons = create_dt_export_buttons(i18n_r, "desirability_original_data")
        ),
        extensions = "Buttons",
        rownames = FALSE
      )
      if (length(di_and_do) > 0) dt <- dt %>% DT::formatRound(columns = di_and_do, digits = 3)
      if (length(other_numeric) > 0) dt <- dt %>% DT::formatRound(columns = other_numeric, digits = 2)
      dt
    },
    server = FALSE
  )

  # Categorical factors: best solution of every level combination (doe_desir()$combination_summary)
  cat_combo_df <- function() {
    cs <- desir_data$desir_result$combination_summary
    if (!is.data.frame(cs) || !nrow(cs)) return(NULL)
    cs$status <- ifelse(cs$status == "ok", i18n_r()$t("OK"), cs$status)
    names(cs)[names(cs) == "DO"] <- i18n_r()$t("Overall Desirability")
    names(cs)[names(cs) == "n_solutions"] <- i18n_r()$t("Unique Solutions")
    names(cs)[names(cs) == "status"] <- i18n_r()$t("Status")
    cost_nm <- desir_data$desir_result$cost$name
    if (!is.null(cost_nm)) names(cs)[names(cs) == cost_nm] <- i18n_r()$t("Specific cost")
    cs
  }
  output$cat_combos_ui <- renderUI({
    if (is.null(desir_data$desir_result$combination_summary)) return(NULL)
    box(
      title = i18n_r()$t("Categorical Level Combinations"),
      width = NULL, status = "primary", solidHeader = TRUE,
      p(i18n_r()$t("Best solution found at each combination of the categorical factor levels, ranked by overall desirability."),
        style = "font-size: 12px; color: #666;"),
      div(style = "overflow-x:auto", DT::dataTableOutput(ns("cat_combos_table")))
    )
  })
  output$cat_combos_table <- DT::renderDataTable({
    d <- cat_combo_df(); req(d)
    num <- names(d)[vapply(d, function(x) is.numeric(x) && !all(x == floor(x), na.rm = TRUE), logical(1))]
    dt <- DT::datatable(d, rownames = FALSE,
                        options = list(dom = "t", pageLength = 50, scrollX = TRUE, language = tablang(),
                                       columnDefs = list(list(className = "dt-center", targets = "_all"))))
    if (length(num)) dt <- dt %>% DT::formatRound(columns = num, digits = 3)
    dt
  }, server = FALSE)

  # ============================================================================
  # 9. DOWNLOAD HANDLERS
  # ============================================================================

  output$download_factor_limits <- downloadHandler(
    filename = function() {
      paste0(generate_filename_with_timestamp("desirability_factor_limits"), ".csv")
    },
    content = function(file) {
      req(desir_data$desir_result)
      write.csv(desir_data$desir_result$factor_lims, file, row.names = FALSE)
    }
  )

  output$download_response_limits <- downloadHandler(
    filename = function() {
      paste0(generate_filename_with_timestamp("desirability_response_limits"), ".csv")
    },
    content = function(file) {
      req(desir_data$desir_result)
      write.csv(desir_data$desir_result$response_lims, file, row.names = FALSE)
    }
  )

  output$download_model_summaries <- downloadHandler(
    filename = function() {
      paste0(generate_filename_with_timestamp("desirability_model_summaries"), ".csv")
    },
    content = function(file) {
      req(desir_data$desir_result)
      write.csv(desir_data$desir_result$mod_sums, file, row.names = FALSE)
    }
  )

  # ============================================================================
  # OVERLAY / SWEET SPOT TAB — overall-desirability contour (doe_desir_surface) and the feasible-region overlay
  # (doe_overlay) over two chosen factors, the other factors held at the best optimum found.
  # ============================================================================
  # Factors of the desirability run (coded letter + uncoded name) from its factor-limits table
  ov_factors <- function() {
    fl <- desir_data$desir_result$factor_lims
    if (is.null(fl) || !nrow(fl) || !all(c("codename", "name") %in% names(fl))) return(NULL)
    data.frame(code = as.character(fl$codename), real = as.character(fl$name), stringsAsFactors = FALSE)
  }
  ov_mods <- function() {
    mods <- desir_data$analysis_results
    if (!length(mods)) return(NULL)
    mods
  }
  ov_modbase <- function() desir_data$modbase_used %||% "final"
  # Categorical runs: the level combination shown on the Overlay tab (selectors; default = best solution)
  ov_cat <- function() {
    cd <- desir_data$desir_result$categorical
    if (!is.data.frame(cd) || !nrow(cd)) NULL else cd
  }
  ov_best_levels <- function() {
    cd <- ov_cat(); if (is.null(cd)) return(NULL)
    us <- desir_data$desir_result$unique_solutions
    src <- if (is.data.frame(us) && nrow(us) && all(cd$name %in% names(us))) us else desir_data$desir_result$combination_summary
    setNames(as.character(unlist(src[1, cd$name, drop = FALSE])), cd$name)
  }
  ov_levels <- function() {
    cd <- ov_cat(); if (is.null(cd)) return(NULL)
    best <- ov_best_levels()
    lv <- vapply(seq_len(nrow(cd)), function(i) {
      v <- input[[paste0("ov_lvl_", cd$codename[i])]]
      levs <- trimws(strsplit(cd$levels[i], ",", fixed = TRUE)[[1]])
      if (!is.null(v) && v %in% levs) v else best[[cd$name[i]]]
    }, character(1))
    setNames(lv, cd$name)
  }
  # Models conditioned on the chosen levels (numeric-only, for doe_overlay)
  ov_cond_mods <- function(mods, lv) {
    if (is.null(lv)) return(mods)
    lapply(mods, function(m) {
      ci <- m$models$initial$cat_info
      if (is.null(ci)) return(m)
      nms <- vapply(ci, function(x) x$name, character(1))
      doe_cat_condition(m, setNames(as.list(unname(lv[nms])), nms))
    })
  }
  ov_hold <- function() { lv <- ov_levels(); if (is.null(lv)) "optimum" else as.list(lv) }

  output$ov_controls_ui <- renderUI({
    req(desir_data$desir_result)
    fac <- ov_factors()
    if (is.null(fac) || nrow(fac) < 2) {
      return(div(class = "alert alert-warning", i18n_r()$t("At least two factors are needed for the overlay plots.")))
    }
    ch <- setNames(fac$code, paste0(fac$code, " (", fac$real, ")"))
    cur_x <- isolate(input$ov_x); cur_y <- isolate(input$ov_y)
    sel_x <- if (!is.null(cur_x) && cur_x %in% fac$code) cur_x else fac$code[1]
    sel_y <- if (!is.null(cur_y) && cur_y %in% fac$code && cur_y != sel_x) cur_y else setdiff(fac$code, sel_x)[1]
    cd <- ov_cat()
    lvl_ui <- NULL
    if (!is.null(cd)) {
      best <- ov_best_levels()
      lvl_ui <- fluidRow(lapply(seq_len(nrow(cd)), function(i) {
        levs <- trimws(strsplit(cd$levels[i], ",", fixed = TRUE)[[1]])
        cur <- isolate(input[[paste0("ov_lvl_", cd$codename[i])]])
        column(max(3, 12 %/% nrow(cd)), selectInput(ns(paste0("ov_lvl_", cd$codename[i])),
          tags$span(paste0(cd$name[i], " (", i18n_r()$t("level"), ")"),
            input_help(i18n_r()$t("Categorical factor level for the plots below. The numeric factors not on the axes are held at the optimum found for this level combination."),
                       title = i18n_r()$t("Categorical level"), buttonLabel = i18n_r()$t("OK"))),
          choices = levs, selected = if (!is.null(cur) && cur %in% levs) cur else best[[cd$name[i]]]))
      }))
    }
    tagList(
      fluidRow(
        column(6, selectInput(ns("ov_x"), i18n_r()$t("X-axis factor"), choices = ch, selected = sel_x)),
        column(6, selectInput(ns("ov_y"), i18n_r()$t("Y-axis factor"), choices = ch, selected = sel_y))
      ),
      lvl_ui
    )
  })

  # Overall desirability over the chosen pair (other factors at the optimum)
  ov_desir_surface <- reactive({
    req(desir_data$desir_result, input$ov_x, input$ov_y)
    shiny::validate(shiny::need(input$ov_x != input$ov_y, i18n_r()$t("Choose two different factors.")))
    mods <- ov_mods(); req(mods)
    tryCatch(doe_desir_surface(unname(mods), desir_data$desir_result, x = input$ov_x, y = input$ov_y,
                               hold = ov_hold(), model = ov_modbase(), resolution = 60),
             error = function(e) shiny::validate(shiny::need(FALSE, paste(i18n_r()$t("Overlay could not be computed:"), conditionMessage(e)))))
  })

  # Acceptable limits per response, following the desirability goals: maximise -> above the lower limit,
  # minimise -> below the upper limit, target -> between both limits (i.e. where the individual desirability > 0)
  ov_limits <- function() {
    rl <- as.data.frame(desir_data$desir_result$response_lims, stringsAsFactors = FALSE)
    cost_nm <- desir_data$desir_result$cost$name
    if (!is.null(cost_nm)) rl <- rl[rl$name != cost_nm, , drop = FALSE]   # (the cost is not a model response)
    out <- list()
    for (i in seq_len(nrow(rl))) {
      lo <- suppressWarnings(as.numeric(rl$lower_lim[i])); hi <- suppressWarnings(as.numeric(rl$upper_lim[i]))
      out[[as.character(rl$name[i])]] <- switch(as.character(rl$goal[i]), max = c(lo, NA), min = c(NA, hi), c(lo, hi))
    }
    out
  }

  ov_sweet <- reactive({
    ds <- ov_desir_surface(); req(ds)
    mods <- ov_mods(); req(mods)
    hold <- if (!is.null(ds$optimum)) ds$optimum$coded else NULL
    mods <- ov_cond_mods(mods, ds$levels)   # categorical runs: models at the chosen levels
    tryCatch(doe_overlay(unname(mods), limits = ov_limits(), x = input$ov_x, y = input$ov_y, hold = hold,
                         model = ov_modbase(), resolution = 100),
             error = function(e) shiny::validate(shiny::need(FALSE, paste(i18n_r()$t("Overlay could not be computed:"), conditionMessage(e)))))
  })

  output$ov_info_ui <- renderUI({
    ds <- tryCatch(ov_desir_surface(), error = function(e) NULL); req(ds)
    h <- ds$hold
    held <- if (nrow(h)) paste0(ifelse(is.na(h$name), h$code, h$name), " = ", signif(h$uncoded, 4), collapse = ", ") else "—"
    opt <- ds$optimum
    opt_txt <- if (!is.null(opt)) paste0(i18n_r()$t("Optimum found"), ": ", paste0(names(opt$uncoded), " = ", signif(opt$uncoded, 4), collapse = ", "),
                                         "; ", i18n_r()$t("Overall Desirability"), " = ", signif(opt$DO, 4)) else ""
    lv_txt <- if (length(ds$levels)) paste0(i18n_r()$t("Categorical levels:"), " ",
                                            paste0(names(ds$levels), " = ", ds$levels, collapse = ", ")) else NULL
    div(style = "font-size: 12px; color: #555; margin: 0 0 8px 0;",
        if (!is.null(lv_txt)) tags$div(icon("tags"), " ", lv_txt),
        tags$div(icon("crosshairs"), " ", opt_txt),
        tags$div(paste0(i18n_r()$t("Other factors held at the optimum:"), " ", held)))
  })

  # Shared pieces for both plotly figures: axis vectors/labels, design points, optimum marker
  ov_axes <- function(s, g) {
    xcol <- if (is.na(s$x$name)) s$x$code else s$x$name
    ycol <- if (is.na(s$y$name)) s$y$code else s$y$name
    list(xcol = xcol, ycol = ycol, xv = sort(unique(g[[xcol]])), yv = sort(unique(g[[ycol]])))
  }
  ov_add_points <- function(p, ds, ax) {
    orig <- desir_data$desir_result$orig_data
    if (is.data.frame(orig) && all(c(ax$xcol, ax$ycol) %in% names(orig))) {
      on <- rep(TRUE, nrow(orig))
      for (i in seq_len(nrow(ds$hold))) {
        cv <- suppressWarnings(as.numeric(orig[[ds$hold$code[i]]]))
        on <- on & !is.na(cv) & abs(cv - ds$hold$coded[i]) <= 1e-6 * max(1, abs(ds$hold$coded[i]))
      }
      for (nm in intersect(names(ds$levels), names(orig))) on <- on & as.character(orig[[nm]]) == ds$levels[[nm]]
      px <- suppressWarnings(as.numeric(orig[[ax$xcol]])); py <- suppressWarnings(as.numeric(orig[[ax$ycol]]))
      p <- p %>% add_markers(x = px, y = py, name = i18n_r()$t("Design points"), hoverinfo = "text",
                             text = paste0(ax$xcol, ": ", signif(px, 4), "<br>", ax$ycol, ": ", signif(py, 4)),
                             marker = list(size = 9, color = ifelse(on, "black", "white"), line = list(color = "black", width = 1.5)))
    }
    if (!is.null(ds$optimum)) {
      ox <- ds$optimum$uncoded[[ax$xcol]]; oy <- ds$optimum$uncoded[[ax$ycol]]
      if (!is.null(ox) && !is.null(oy)) {
        p <- p %>% add_markers(x = ox, y = oy, name = i18n_r()$t("Optimum"), hoverinfo = "text",
                               text = paste0(i18n_r()$t("Optimum"), "<br>", ax$xcol, ": ", signif(ox, 4), "<br>", ax$ycol, ": ", signif(oy, 4),
                                             "<br>", i18n_r()$t("Overall Desirability"), ": ", signif(ds$optimum$DO, 4)),
                               marker = list(size = 14, color = "red", symbol = "diamond", line = list(color = "black", width = 1)))
      }
    }
    p %>% layout(xaxis = list(title = ax$xcol), yaxis = list(title = ax$ycol), legend = list(orientation = "h", y = -0.15))
  }

  output$ov_desir_plot <- renderPlotly({
    ds <- ov_desir_surface(); req(ds)
    g <- ds$grid; ax <- ov_axes(ds, g)
    zm <- t(matrix(g$DO, nrow = length(ax$xv)))
    lab_do <- i18n_r()$t("Overall Desirability")
    p <- plot_ly() %>%
      add_contour(x = ax$xv, y = ax$yv, z = zm, colorscale = "Viridis", zmin = 0, zmax = 1, name = lab_do,
                  contours = list(start = 0, end = 1, size = 0.1, showlabels = TRUE, labelfont = list(size = 10, color = "white")),
                  colorbar = list(title = list(text = lab_do)),
                  hovertemplate = paste0(ax$xcol, ": %{x:.4g}<br>", ax$ycol, ": %{y:.4g}<br>", lab_do, ": %{z:.3f}<extra></extra>"))
    ov_add_points(p, ds, ax)
  })

  # Specific-cost contour (runs with a cost objective)
  output$ov_cost_ui <- renderUI({
    ds <- tryCatch(ov_desir_surface(), error = function(e) NULL)
    cn <- desir_data$desir_result$cost$name
    if (is.null(ds) || is.null(cn) || !cn %in% names(ds$grid)) return(NULL)
    shinydashboard::box(title = i18n_r()$t("Specific Cost of Manufacturing"), width = NULL, status = "primary", solidHeader = TRUE,
        p(i18n_r()$t("Specific cost (per kg extract) predicted from the Cost Analysis settings and the predicted yield; other factors held at the optimum."),
          style = "font-size: 12px; color: #666;"),
        plotlyOutput(ns("ov_cost_plot"), height = "480px"))
  })
  output$ov_cost_plot <- renderPlotly({
    ds <- ov_desir_surface(); req(ds)
    cn <- desir_data$desir_result$cost$name; req(cn, cn %in% names(ds$grid))
    g <- ds$grid; ax <- ov_axes(ds, g)
    zm <- t(matrix(g[[cn]], nrow = length(ax$xv)))
    lab <- i18n_r()$t("Specific cost")
    p <- plot_ly() %>%
      add_contour(x = ax$xv, y = ax$yv, z = zm, colorscale = "Viridis", reversescale = TRUE, name = lab,
                  contours = list(showlabels = TRUE, labelfont = list(size = 10, color = "white")),
                  colorbar = list(title = list(text = lab)),
                  hovertemplate = paste0(ax$xcol, ": %{x:.4g}<br>", ax$ycol, ": %{y:.4g}<br>", lab, ": %{z:.4g}<extra></extra>"))
    ov_add_points(p, ds, ax)
  })

  output$ov_sweet_plot <- renderPlotly({
    ov <- ov_sweet(); req(ov)
    ds <- ov_desir_surface()
    g <- ov$grid; ax <- ov_axes(ov, g)
    tomat <- function(z) t(matrix(z, nrow = length(ax$xv)))
    p <- plot_ly() %>%
      add_heatmap(x = ax$xv, y = ax$yv, z = tomat(as.numeric(g$feasible)), zmin = 0, zmax = 1,
                  colorscale = list(c(0, "#e0e0e0"), c(1, "#fff59d")), showscale = FALSE, hoverinfo = "skip",
                  name = i18n_r()$t("Feasible region"))
    pal <- c("#1f77b4", "#d62728", "#2ca02c", "#9467bd", "#ff7f0e", "#8c564b")
    for (i in seq_len(nrow(ov$limits))) {
      rn <- ov$limits$response[i]; z <- g[[rn]]; zr <- range(z, na.rm = TRUE)
      for (side in c("min", "max")) {
        lv <- ov$limits[[side]][i]
        if (is.na(lv) || lv <= zr[1] || lv >= zr[2]) next
        p <- p %>% add_contour(x = ax$xv, y = ax$yv, z = tomat(z), showscale = FALSE, hoverinfo = "skip",
                               name = paste0(rn, " ", if (side == "min") i18n_r()$t("Lower Limit") else i18n_r()$t("Upper Limit"), " (", signif(lv, 4), ")"),
                               showlegend = TRUE,
                               contours = list(coloring = "none", start = lv, end = lv, size = 1, showlabels = FALSE),
                               line = list(color = pal[(i - 1) %% length(pal) + 1], width = 2.5, dash = if (side == "min") "solid" else "dash"))
      }
    }
    p <- ov_add_points(p, ds, ax)
    p %>% layout(annotations = list(list(x = 1, y = 1.06, xref = "paper", yref = "paper", showarrow = FALSE, xanchor = "right",
      text = paste0(i18n_r()$t("Feasible area"), ": ", round(100 * ov$feasible_fraction, 1), "%"))))
  })

  # Translated ggplot versions for the PDF report
  .desir_overlay_plots <- function() {
    ds <- tryCatch(isolate(ov_desir_surface()), error = function(e) NULL)
    if (is.null(ds)) {   # tab never opened: use the first two factors
      mods <- ov_mods(); fac <- ov_factors()
      if (is.null(mods) || is.null(fac) || nrow(fac) < 2) return(list())
      ds <- tryCatch(doe_desir_surface(unname(mods), desir_data$desir_result, x = fac$code[1], y = fac$code[2],
                                       hold = ov_hold(), model = ov_modbase(), resolution = 50), error = function(e) NULL)
      if (is.null(ds)) return(list())
    }
    h <- ds$hold
    sub <- if (nrow(h)) paste0(i18n_r()$t("Other factors held at the optimum:"), " ",
                               paste0(ifelse(is.na(h$name), h$code, h$name), " = ", signif(h$uncoded, 4), collapse = ", ")) else NULL
    if (length(ds$levels)) sub <- paste(c(paste0(i18n_r()$t("Categorical levels:"), " ",
                                                 paste0(names(ds$levels), " = ", ds$levels, collapse = ", ")), sub), collapse = "\n")
    out <- list(list(plot = ds$plot + ggplot2::labs(title = i18n_r()$t("Overall Desirability"), subtitle = sub,
                                                    fill = i18n_r()$t("Overall Desirability"),
                                                    caption = i18n_r()$t("Red diamond: optimum found. Filled points: design runs at the held levels.")),
                     title = NULL, height = 4.2))
    ov <- tryCatch(doe_overlay(unname(ov_cond_mods(ov_mods(), ds$levels)), limits = ov_limits(), x = ds$x$code, y = ds$y$code,
                               hold = if (!is.null(ds$optimum)) ds$optimum$coded else NULL, model = ov_modbase()),
                   error = function(e) NULL)
    if (!is.null(ds$cost_plot)) {
      out[[length(out) + 1]] <- list(plot = ds$cost_plot + ggplot2::labs(title = i18n_r()$t("Specific Cost of Manufacturing"), subtitle = sub,
                                                                       fill = i18n_r()$t("Specific cost"),
                                                                       caption = i18n_r()$t("Red diamond: optimum found. Filled points: design runs at the held levels.")),
                                     title = NULL, height = 4.2)
    }
    if (!is.null(ov)) {
      gp <- suppressMessages(ov$plot +
        ggplot2::scale_fill_manual(values = c("Feasible" = "#fff59d", "Outside limits" = "grey88"), drop = FALSE, name = NULL,
                                   labels = c("Feasible" = i18n_r()$t("Feasible region"), "Outside limits" = i18n_r()$t("Outside limits"))) +
        ggplot2::labs(title = i18n_r()$t("Sweet Spot (Overlay Plot)"), subtitle = sub, colour = i18n_r()$t("Response"),
                      linetype = i18n_r()$t("Limit")))
      if (any(vapply(gp$layers, function(l) inherits(l$geom, "GeomContour"), logical(1))))
        gp <- suppressMessages(gp + ggplot2::scale_linetype_manual(values = c("Minimum" = "solid", "Maximum" = "dashed"),
          breaks = c("Minimum", "Maximum"), labels = c("Minimum" = i18n_r()$t("Lower Limit"), "Maximum" = i18n_r()$t("Upper Limit")),
          name = i18n_r()$t("Limit"), guide = ggplot2::guide_legend(override.aes = list(colour = "grey25"))))
      out[[length(out) + 1]] <- list(plot = gp, title = NULL, height = 4.2)
    }
    out
  }

  # ---- Unified Export (CSV / PDF) — mirrors the on-screen result tables (factor/response limits, model
  # summaries, optimal solutions, augmented data). The ZIP export (export_all) is kept for the full bundle.
  .desir_goal_tr <- function(v) {
    m <- c("in_range" = i18n_r()$t("In Range"), "max" = i18n_r()$t("Maximize"),
           "min" = i18n_r()$t("Minimize"), "trg" = i18n_r()$t("Target"), "target" = i18n_r()$t("Target"))
    ifelse(v %in% names(m), unname(m[v]), v)
  }
  # Raw column name -> proper localised header (mirrors the on-screen DT colnames). Unknown names get a
  # snake/dot -> Title Case fallback; di_<response> -> d(<response>) individual desirability.
  # Maps the ACTUAL raw column names produced by the desirability engine (desir_sumlims / desir_tabs) to
  # localised headers. factor_lims uses codename/lowlim/uplim(+_uncoded); response_lims uses lower_lim/
  # upper_lim/lower_wt/upper_wt; mod_sums uses adj_r2/stnd_error/DOF_1/DOF_2; unique_solutions has type/DO.
  .desir_colmap <- function() c(
    codename = i18n_r()$t("Code Name"), code_name = i18n_r()$t("Code Name"), name = i18n_r()$t("Name"),
    goal = i18n_r()$t("Goal"), type = i18n_r()$t("Type"),
    lowlim = i18n_r()$t("Lower Limit"), uplim = i18n_r()$t("Upper Limit"),
    lowlim_uncoded = i18n_r()$t("Lower Limit (Uncoded)"), uplim_uncoded = i18n_r()$t("Upper Limit (Uncoded)"),
    lower_lim = i18n_r()$t("Lower Limit"), upper_lim = i18n_r()$t("Upper Limit"), target = i18n_r()$t("Target Value"),
    lower_lim_uncoded = i18n_r()$t("Lower Limit (Uncoded)"), upper_lim_uncoded = i18n_r()$t("Upper Limit (Uncoded)"),
    lower_wt = i18n_r()$t("Lower Weight"), upper_wt = i18n_r()$t("Upper Weight"), importance = i18n_r()$t("Importance"),
    response = i18n_r()$t("Response"), model_type = i18n_r()$t("Model Type"), order = i18n_r()$t("Order"),
    R2 = "R²", r2 = "R²", adj_R2 = i18n_r()$t("Adjusted R²"), adj_r2 = i18n_r()$t("Adjusted R²"),
    std_err = i18n_r()$t("Standard Error"), stnd_error = i18n_r()$t("Standard Error"),
    F = "F", f_value = "F", df1 = i18n_r()$t("Degrees of Freedom 1"), df2 = i18n_r()$t("Degrees of Freedom 2"),
    DOF_1 = i18n_r()$t("Degrees of Freedom 1"), DOF_2 = i18n_r()$t("Degrees of Freedom 2"),
    LoF_p = i18n_r()$t("Lack of Fit p-value"), lof_pvalue = i18n_r()$t("Lack of Fit p-value"),
    DO = i18n_r()$t("Overall Desirability"), overall_desirability = i18n_r()$t("Overall Desirability"),
    desirability = i18n_r()$t("Desirability"), SC_per_kg = i18n_r()$t("Specific cost (per kg extract)"))
  .desir_rename <- function(nm) { map <- .desir_colmap()
    vapply(nm, function(c) {
      if (c %in% names(map)) return(unname(map[c]))
      if (grepl("^di_", c)) return(paste0("d(", sub("^di_", "", c), ")"))
      s <- gsub("[._]", " ", c); gsub("\\b([a-z])", "\\U\\1", s, perl = TRUE)
    }, character(1), USE.NAMES = FALSE) }
  .desir_tbl <- function(field, drop = character(0), drop_str = FALSE, sig = 6) {
    r <- desir_data$desir_result; if (is.null(r) || is.null(r[[field]])) return(NULL)
    d <- as.data.frame(r[[field]], check.names = FALSE)
    # drop_str strips the optimisation STARTING-point columns (str_<factor>) which bloat Optimal Solutions to
    # ~18 unreadable columns and are not part of the reported optimum. A generated start column ALWAYS has a
    # matching bare column (str_A↔A, str_temperature↔temperature), so we only drop "str_X" when "X" is also a
    # column — this never removes a user factor/response literally named e.g. "str_rate" (no bare "rate" column).
    if (isTRUE(drop_str)) {
      strcols <- names(d)[startsWith(tolower(names(d)), "str_") & sub("(?i)^str_", "", names(d), perl = TRUE) %in% names(d)]
      drop <- union(drop, strcols)
    }
    d <- d[, setdiff(names(d), drop), drop = FALSE]
    if ("goal" %in% names(d)) d$goal <- .desir_goal_tr(d$goal)
    cost_nm <- r$cost$name   # cost row of the response limits (cost objective)
    if (!is.null(cost_nm) && "name" %in% names(d)) d$name[d$name == cost_nm] <- i18n_r()$t("Specific cost (per kg extract)")
    d[] <- lapply(d, function(c) if (is.numeric(c)) signif(c, sig) else c)
    names(d) <- .desir_rename(names(d)); d
  }
  # Model equations (from mod_sums) in PROPER math notation (plotmath): a quoted upright "<response> (Initial):"
  # label line then the wrapped equation, per model — rendered via rp_math_block (not a plain text paragraph).
  .desir_eq_lines <- function() {
    r <- desir_data$desir_result; ms <- r$mod_sums; if (is.null(ms) || is.null(ms$model_equation)) return(character(0))
    ms <- as.data.frame(ms, check.names = FALSE)
    mt <- my_mapvalues(ms$model_type, c("initial", "final"), c(i18n_r()$t("Initial"), i18n_r()$t("Final")), warn_missing = FALSE)
    out <- character(0)
    for (i in seq_len(nrow(ms))) {
      rhs <- trimws(sub("^\\s*[A-Za-z0-9_.]+\\s*=\\s*", "", ms$model_equation[i]))
      eqlines <- rp_eq_to_plotmath(ms$response[i], rhs)
      if (!length(eqlines)) next
      if (length(out)) out <- c(out, rp_pm_quote(" "))                 # blank spacer between equations
      out <- c(out, rp_pm_quote(paste0(ms$response[i], " (", mt[i], "):")), eqlines)
    }
    out
  }
  .desir_sections <- function(plots = TRUE) {
    secs <- list()
    add <- function(field, title, drop = character(0), drop_str = FALSE, digits = 6, sig = 6) {
      d <- .desir_tbl(field, drop, drop_str, sig); if (!is.null(d) && nrow(d)) secs[[length(secs) + 1L]] <<- list(title = title, table = d, digits = digits) }
    add("factor_lims", i18n_r()$t("Factor limits"))
    add("response_lims", i18n_r()$t("Response limits"))
    add("mod_sums", i18n_r()$t("Model summaries"), drop = "model_equation")   # equation shown separately below
    eq <- .desir_eq_lines(); if (length(eq)) secs[[length(secs) + 1L]] <- list(title = i18n_r()$t("Model equations"), math = eq, math_size = 11)
    cc <- cat_combo_df()   # categorical runs: best solution of every level combination
    if (!is.null(cc)) {
      cc[] <- lapply(cc, function(c) if (is.numeric(c)) signif(c, 4) else c)
      secs[[length(secs) + 1L]] <- list(title = i18n_r()$t("Categorical Level Combinations"), table = cc, digits = 4)
    }
    add("unique_solutions", i18n_r()$t("Optimal solutions"), drop_str = TRUE, digits = 4, sig = 4)
    ovp <- if (isTRUE(plots)) tryCatch(.desir_overlay_plots(), error = function(e) list()) else list()
    if (length(ovp)) secs[[length(secs) + 1L]] <- list(title = i18n_r()$t("Overlay / Sweet spot"), plots = ovp)
    add("orig_data", i18n_r()$t("Experimental data with desirabilities"))
    secs
  }
  # Export > PDF and the combined project report (register_report below) share this writer; reactive reads isolated.
  write_desir_pdf <- function(file) isolate({
    logo <- if (file.exists("www/altraflora-15-min.png")) "www/altraflora-15-min.png" else NULL
    ver  <- tryCatch(paste0("supeRcrit v", as.character(utils::packageVersion("supeRcrit"))), error = function(e) "supeRcrit")
    export <- list(title = i18n_r()$t("Desirability Optimization — Report"),
      intro = i18n_r()$t("Multi-response desirability optimization: limits, model summaries and optimal solutions."),
      sections = .desir_sections())
    build_module_pdf_report(export, i18n_r(), file, company = ver, logo = logo)
  })
  output$export_pdf <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_desirability_report"), ".pdf"),
    content = function(file) {
      req(desir_data$desir_result)
      pid <- showNotification(i18n$t("Preparing export..."), type = "message", duration = NULL); on.exit(removeNotification(pid), add = TRUE)
      tryCatch(write_desir_pdf(file),
               error = function(e) showNotification(paste(i18n$t("Error exporting plots:"), e$message), type = "error", duration = 8))
    })
  if (exists("register_report")) register_report(session, id = "doe_desir", title = i18n$t("Desirability Function"),
    fn = function(file) write_desir_pdf(file),
    available = function() isolate(!is.null(desir_data$desir_result)))
  output$export_csv <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp("supercrit_desirability_results"), ".csv"),
    content = function(file) {
      con <- file(file, "wb"); on.exit(close(con), add = TRUE); writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
      for (sec in .desir_sections(plots = FALSE)) {
        if (is.null(sec$table) || !is.data.frame(sec$table) || !nrow(sec$table)) next   # skip the math-only equations section
        writeBin(charToRaw(enc2utf8(paste0('"', gsub('"', '""', sec$title), '"\r\n'))), con)
        tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
        utils::write.csv(sec$table, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
        writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con); writeBin(charToRaw("\r\n"), con)
      }
    }, contentType = "text/csv")

  output$export_all <- downloadHandler(
    filename = function() {
      paste0(generate_filename_with_timestamp("desirability_results"), ".zip")
    },
    content = function(file) {
      req(desir_data$desir_result)

      temp_dir <- file.path(tempdir(), paste0("desir_export_", format(Sys.time(), "%d-%m-%Y_%Hhrs-%Mmin-%Ssec")))
      dir.create(temp_dir, recursive = TRUE)

      tryCatch({
        desir_export(input = desir_data$desir_result, expath = temp_dir, silent = TRUE)

        files_to_zip <- list.files(temp_dir, full.names = TRUE, recursive = TRUE)
        zip::zip(zipfile = file, files = files_to_zip, mode = "cherry-pick")
      }, error = function(e) {
        showNotification(paste(i18n$t("Error exporting results:"), e$message), type = "error")
      }, finally = {
        unlink(temp_dir, recursive = TRUE)
      })
    },
    contentType = "application/zip"
  )

  # ============================================================================
  # 10. RESET FUNCTION
  # ============================================================================

  observeEvent(input$reset, {
    desir_data$loaded_setups_data <- list()
    desir_data$selected_setups <- NULL
    desir_data$analysis_results <- list()
    desir_data$desir_result <- NULL
    desir_data$modbase_used <- NULL
    desir_data$response_info <- list()

    # Reset checkboxGroupButtons (use correct function for shinyWidgets)
    updateCheckboxGroupButtons(
      session,
      "selected_analyses",
      selected = character(0),
      disabledChoices = character(0)
    )

    # Re-enable refresh button if it was disabled
    shinyjs::enable("refresh_analyses")

    # Reset Global Parameters to defaults
    updateSelectInput(session, "dtype", selected = defaults$dtype %||% "coded")
    updateSelectInput(session, "modbase", selected = defaults$modbase %||% "final")
    updateSelectInput(session, "optmet", selected = optmet_default)
    updateSelectInput(session, "kmed", selected = defaults$kmed %||% "NA")
    updateNumericInput(session, "spts_random", value = defaults$spts_random)
    updateNumericInput(session, "spts_data", value = defaults$spts_data)

    # Reset Factor Range Settings
    updateCheckboxInput(session, "use_default_ranges", value = defaults$use_default_ranges)
    # Cost objective off (received Cost Analysis settings are kept)
    updateCheckboxInput(session, "cost_enable", value = FALSE)

    showNotification(i18n$t("Reset complete"), type = "message")
  })

  # ============================================================================
  # 11. HELP BUTTON OBSERVERS
  # ============================================================================
  # Ensure UI outputs in collapsed accordions are rendered immediately

  # suspendWhenHidden for renderUI outputs (auto-added)
  outputOptions(output, "accordion_toggle_btn", suspendWhenHidden = FALSE)
  outputOptions(output, "analysis_selection_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "doe_desir_HELP", suspendWhenHidden = FALSE)
  outputOptions(output, "selected_analyses_preview", suspendWhenHidden = FALSE)
  outputOptions(output, "spts_data_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "spts_random_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "use_default_ranges_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "desirability_settings_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "factor_range_ui", suspendWhenHidden = FALSE)


}
