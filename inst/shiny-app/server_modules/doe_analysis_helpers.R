# ==============================================================================
# OPTIMIZATION RESULTS HELPERS
# Helper functions to generate optimization outputs for both initial and final models
# ==============================================================================

# Helper: Create Predicted Response output
create_predicted_response_output <- function(analysis_results, model_type = "final", i18n = NULL) {
  result <- analysis_results$analysis_result

  if (!is.null(result$results[[model_type]]$Model_Metrics$Canonical_Analysis)) {
    ca <- result$results[[model_type]]$Model_Metrics$Canonical_Analysis
    predicted <- ca$predicted

    html_content <- paste0(
      '<div style="text-align: center; padding: 20px;">',
      '<h2 style="color: #3c8dbc;">', sprintf("%.4f", predicted), "</h2>",
      '<p style="margin-top: 15px; font-size: 14px;">',
      if (!is.null(i18n)) i18n$t("Predicted") else "Predicted", " ",
      analysis_results$response_var, " ",
      if (!is.null(i18n)) i18n$t("at stationary point") else "at stationary point",
      "</p>",
      "</div>"
    )
  } else {
    html_content <- paste0(
      '<div style="text-align: center; padding: 20px;">',
      '<p class="text-muted">',
      if (!is.null(i18n)) i18n$t("Not available") else "Not available",
      "</p>",
      "</div>"
    )
  }

  return(HTML(html_content))
}

# Helper: Create Optimal Conditions Detailed table
create_optimal_conditions_detailed <- function(analysis_results, model_type = "final") {
  result <- analysis_results$analysis_result
  ca <- result$results[[model_type]]$Model_Metrics$Canonical_Analysis

  if (!is.null(ca)) {
    coded_names <- names(ca$xs)
    realnames <- result$models[[model_type]]$realnames

    # Build the optimal conditions data frame
    optimal_df <- data.frame(
      Factor = coded_names,
      stringsAsFactors = FALSE
    )

    # Add Factor Name column if uncoded names are available
    has_realnames <- !is.null(realnames) && length(realnames) == length(coded_names)
    if (has_realnames) {
      optimal_df$Name <- realnames
    }

    optimal_df$Coded <- round(as.vector(ca$xs), 4)

    # Add decoded values if available
    if (!is.null(ca$xs_decoded)) {
      optimal_df$Decoded <- round(as.vector(ca$xs_decoded), 4)
      if (has_realnames) {
        add_prettynames <- c(
          i18n_r()$t("Factor"),
          i18n_r()$t("Factor Name"),
          i18n_r()$t("Coded Value"),
          i18n_r()$t("Decoded Value")
        )
      } else {
        add_prettynames <- c(
          i18n_r()$t("Factor"),
          i18n_r()$t("Coded Value"),
          i18n_r()$t("Decoded Value")
        )
      }
    } else {
      if (has_realnames) {
        add_prettynames <- c(
          i18n_r()$t("Factor"),
          i18n_r()$t("Factor Name"),
          i18n_r()$t("Coded Value")
        )
      } else {
        add_prettynames <- c(
          i18n_r()$t("Factor"),
          i18n_r()$t("Coded Value")
        )
      }
    }

    DT::datatable(
      optimal_df,
      colnames = add_prettynames,
      options = list(
        dom = "t",
        pageLength = 20,
        language = tablang()
      ),
      rownames = FALSE,
      caption = htmltools::tags$caption(
        style = "caption-side: top; text-align: center; color: #666; font-size: 14px; padding: 10px;",
        i18n$t("Stationary point from Canonical Analysis (for quadratic models)")
      )
    )
  } else {
    DT::datatable(
      data.frame(Message = i18n_r()$t("Canonical analysis not available (requires quadratic model)")),
      options = list(dom = "t", language = tablang()),
      rownames = FALSE
    )
  }
}

# Helper: Create Min/Max Comparison table
create_minmax_comparison <- function(analysis_results, model_type = "final") {
  result <- analysis_results$analysis_result

  if (!is.null(result$results[[model_type]]$Model_Metrics$Trad_Opt)) {
    trad_opt <- result$results[[model_type]]$Model_Metrics$Trad_Opt

    # Determine if we should show coded, decoded, or both
    has_coded <- !is.null(trad_opt$coded)
    has_decoded <- !is.null(trad_opt$decoded)

    if (has_coded && has_decoded) {
      # Show both coded and decoded factor values
      coded_df <- trad_opt$coded
      decoded_df <- trad_opt$decoded

      if (nrow(coded_df) >= 2 && nrow(decoded_df) >= 2) {
        coded_factor_cols <- setdiff(names(coded_df), analysis_results$response_var)
        decoded_factor_cols <- setdiff(names(decoded_df), analysis_results$response_var)

        comparison_list <- list(
          Type = c(i18n_r()$t("Minimum"), i18n_r()$t("Maximum"))
        )

        # Coded factors (A, B, C)
        for (col in coded_factor_cols) {
          comparison_list[[col]] <- round(coded_df[[col]], 4)
        }

        # Decoded factors (actual names like Pressure, Temperature)
        for (col in decoded_factor_cols) {
          comparison_list[[col]] <- doea_round(decoded_df[[col]], 4)
        }

        # Response
        comparison_list[[i18n_r()$t("Response")]] <- round(coded_df[[analysis_results$response_var]], 4)

        comparison_df <- as.data.frame(comparison_list, stringsAsFactors = FALSE, check.names = FALSE)
        colnames(comparison_df)[1] <- i18n_r()$t("Type")

        DT::datatable(
          comparison_df,
          options = list(
            dom = "t",
            pageLength = 10,
            scrollX = TRUE,
            language = tablang()
          ),
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = "caption-side: top; text-align: center; color: #666; font-size: 14px; padding: 10px;",
            i18n_r()$t("Min/Max predictions from Traditional Optimization")
          )
        )
      } else {
        DT::datatable(
          data.frame(Message = i18n_r()$t("Insufficient optimization data")),
          options = list(dom = "t", language = tablang()),
          rownames = FALSE
        )
      }
    } else if (has_coded) {
      # Show only coded values
      coded_df <- trad_opt$coded

      if (nrow(coded_df) >= 2) {
        factor_cols <- setdiff(names(coded_df), analysis_results$response_var)

        # Get decoded factor names if available
        realnames <- result$models[[model_type]]$realnames
        # Build named mapping: A->Pressure, B->Temperature, etc.
        codenames_vec <- if (!is.null(result$models[[model_type]]$codenames)) {
          result$models[[model_type]]$codenames[nchar(result$models[[model_type]]$codenames[, "data"]) == 1, "data"]
        } else factor_cols
        rn_map <- if (!is.null(realnames) && length(realnames) == length(codenames_vec)) {
          setNames(realnames, codenames_vec)
        } else NULL
        
        comparison_list <- list(
          Type = c(i18n_r()$t("Minimum"), i18n_r()$t("Maximum"))
        )

        for (col in factor_cols) {
          col_label <- if (!is.null(rn_map) && col %in% names(rn_map)) rn_map[[col]] else col
          comparison_list[[col_label]] <- round(coded_df[[col]], 4)
        }
        
        comparison_list[[i18n_r()$t("Response")]] <- round(coded_df[[analysis_results$response_var]], 4)

        comparison_df <- as.data.frame(comparison_list, stringsAsFactors = FALSE, check.names = FALSE)
        colnames(comparison_df)[1] <- i18n_r()$t("Type")

        DT::datatable(
          comparison_df,
          options = list(
            dom = "t",
            pageLength = 10,
            language = tablang()
          ),
          rownames = FALSE,
          caption = htmltools::tags$caption(
            style = "caption-side: top; text-align: center; color: #666; font-size: 14px; padding: 10px;",
            i18n_r()$t("Min/Max predictions (coded values only)")
          )
        )
      } else {
        DT::datatable(
          data.frame(Message = i18n_r()$t("Insufficient optimization data")),
          options = list(dom = "t", language = tablang()),
          rownames = FALSE
        )
      }
    } else {
      DT::datatable(
        data.frame(Message = i18n_r()$t("Traditional optimization data format issue")),
        options = list(dom = "t", language = tablang()),
        rownames = FALSE
      )
    }
  } else {
    DT::datatable(
      data.frame(Message = i18n_r()$t("Traditional optimization not available")),
      options = list(dom = "t", language = tablang()),
      rownames = FALSE
    )
  }
}

# Helper: Create Eigenvalues Table
create_eigenvalues_table <- function(analysis_results, model_type = "final") {
  result <- analysis_results$analysis_result

  if (!is.null(result$results[[model_type]]$Model_Metrics$Canonical_Analysis)) {
    ca <- result$results[[model_type]]$Model_Metrics$Canonical_Analysis

    # Create translated sign labels
    sign_positive <- i18n_r()$t("Positive (+)")
    sign_negative <- i18n_r()$t("Negative (-)")
    sign_zero <- i18n_r()$t("Zero (0)")

    eigen_df <- data.frame(
      Factor = names(ca$xs),
      Eigenvalue = round(ca$eigen$values, 6),
      Sign = ifelse(ca$eigen$values > 0, sign_positive,
        ifelse(ca$eigen$values < 0, sign_negative, sign_zero)
      ),
      stringsAsFactors = FALSE
    )
    add_prettynames <- c(
      i18n_r()$t("Factor"),
      i18n_r()$t("Eigenvalue"),
      i18n_r()$t("Sign")
    )

    DT::datatable(
      eigen_df,
      colnames=add_prettynames,
      options = list(
        dom = "t",
        pageLength = 20,
        language = tablang()
      ),
      rownames = FALSE
    ) %>%
      DT::formatStyle(
        "Sign",
        backgroundColor = DT::styleEqual(
          c(sign_positive, sign_negative, sign_zero),
          c("#d4edda", "#f8d7da", "#fff3cd")
        )
      )
  } else {
    DT::datatable(
      data.frame(Message = "Eigenvalue analysis not available"),
      options = list(dom = "t", language = tablang()),
      rownames = FALSE
    )
  }
}

# Helper: Create Optimization Notes output
create_ca_warnings <- function(analysis_results, model_type = "final") {
  result <- analysis_results$analysis_result
  statements <- result$statements
  
  if (is.null(statements)) {
    return(HTML(paste0('<p style="color: #666; font-style: italic;">', i18n_r()$t("No optimization notes available."), '</p>')))
  }
  
  # Helper to translate dynamic source-code statements
  translate_stmt <- function(name, text) {
    if (grepl("Optim_1_", name)) {
      text <- sub("^The (initial|final) model yielded the following stationary point",
                  i18n_r()$t("The model yielded the following stationary point"), text)
      text <- sub("\\(uncoded values in brackets if available\\)",
                  paste0("(", i18n_r()$t("uncoded values in brackets if available"), ")"), text)
      text <- sub(", with eigenvalues:", paste0(", ", i18n_r()$t("with eigenvalues"), ":"), text)
    } else if (grepl("Optim_4_", name)) {
      text <- sub("The stationary point found by canonical analysis is a ",
                  paste0(i18n_r()$t("The stationary point found by canonical analysis is a"), " "), text)
      text <- sub("maximum\\.", paste0(i18n_r()$t("maximum"), "."), text)
      text <- sub("minimum\\.", paste0(i18n_r()$t("minimum"), "."), text)
      text <- sub("saddle point\\.", paste0(i18n_r()$t("saddle point"), "."), text)
    } else if (grepl("Optim_5_", name)) {
      text <- sub("Model prediction at the stationary point yields the response value:",
                  paste0(i18n_r()$t("Model prediction at the stationary point yields the response value"), ":"), text)
    } else if (grepl("Optim_2_", name)) {
      text <- sub("^NOTE:", paste0(i18n_r()$t("NOTE"), ":"), text)
      text <- sub("optimum decoded CA values are out of range!",
                  i18n_r()$t("optimum decoded CA values are out of range!"), text)
    } else if (grepl("Optim_3_", name)) {
      text <- sub("^NOTE:", paste0(i18n_r()$t("NOTE"), ":"), text)
      text <- sub("CA eigen values are positive!",
                  i18n_r()$t("CA eigen values are positive!"), text)
    }
    text
  }

  # Get model-specific suffix
  model_suffix <- if (model_type == "final") "_final" else "_initial"
  
  # Collect relevant statements for THIS model only
  notes <- c()
  
  # Optim_1: Stationary point description
  optim1_key <- paste0("Optim_1", model_suffix)
  if (optim1_key %in% names(statements)) {
    notes <- c(notes, translate_stmt(optim1_key, statements[[optim1_key]]))
  }
  
  # Optim_4: Stationary point type (maximum/minimum/saddle)
  optim4_key <- paste0("Optim_4", model_suffix)
  if (optim4_key %in% names(statements)) {
    notes <- c(notes, translate_stmt(optim4_key, statements[[optim4_key]]))
  }
  
  # Optim_5: Predicted response at stationary point
  optim5_key <- paste0("Optim_5", model_suffix)
  if (optim5_key %in% names(statements)) {
    notes <- c(notes, translate_stmt(optim5_key, statements[[optim5_key]]))
  }
  
  # Optim_2: Out of range warning (if present)
  optim2_key <- paste0("Optim_2", model_suffix)
  if (optim2_key %in% names(statements)) {
    notes <- c(notes, translate_stmt(optim2_key, statements[[optim2_key]]))
  }
  
  # Optim_3: Eigenvalue sign note (if present)
  optim3_key <- paste0("Optim_3", model_suffix)
  if (optim3_key %in% names(statements)) {
    notes <- c(notes, translate_stmt(optim3_key, statements[[optim3_key]]))
  }
  
  if (length(notes) > 0) {
    # Format as simple paragraphs
    html_content <- paste0(
      '<div style="padding: 10px;">',
      paste0('<p style="margin-bottom: 10px; line-height: 1.5;">', notes, '</p>', collapse = ""),
      '</div>'
    )
  } else {
    html_content <- paste0('<p style="color: #666; font-style: italic; padding: 10px;">', i18n_r()$t("No canonical analysis available for this model. Canonical analysis requires a quadratic model (Model Order = 2)."), '</p>')
  }
  
  return(HTML(html_content))
}

# Helper: Create Steepest Ascent Table
create_steepest_ascent_table <- function(analysis_results, model_type = "final") {
  result <- analysis_results$analysis_result

  steep_data <- result$results[[model_type]]$Model_Metrics$Steepest_Ascent
  
  # Check if steepest ascent data exists and is a data frame
  if (!is.null(steep_data) && is.data.frame(steep_data)) {
    steep_df <- steep_data
    
    # Only try to round the response variable if it exists in the data frame
    resp_var <- analysis_results$response_var
    if (!is.null(resp_var) && resp_var %in% names(steep_df)) {
      steep_df[[resp_var]] <- round(steep_df[[resp_var]], 3)
    }

    DT::datatable(
      steep_df,
      options = list(
        dom = "t",
        pageLength = 10,
        language = tablang()
      ),
      rownames = FALSE
    )
  } else {
    DT::datatable(
      data.frame(Message = i18n_r()$t("Steepest Ascent data not available for this model.")),
      colnames = i18n_r()$t("Message"),
      options = list(dom = "t", language = tablang()),
      rownames = FALSE
    )
  }
}

# Helper: Create Coefficients Table
create_coefficients_table <- function(analysis_results, model_type = "final") {
  result <- analysis_results$analysis_result

  if (is.null(result)) {
    return(DT::datatable(
      data.frame(Message = "No analysis results available"),
      options = list(dom = "t", language = tablang()),
      rownames = FALSE
    ))
  }

  coeffs <- result$results[[model_type]]$Model_Results %>%
    select(Term, Estimate, Stnd_Error, t_value, p_value, Signif_Level) %>%
    mutate(
      Estimate = round(Estimate, 4),
      Stnd_Error = round(Stnd_Error, 4),
      t_value = round(t_value, 4),
      p_value = round(p_value, 4)
    )

  # Column names translation
  add_prettynames <- c(
    i18n_r()$t("Term"),
    i18n_r()$t("Estimate"),
    i18n_r()$t("Standard Error"),
    paste0("<em>t</em>", i18n_r()$t("-value")),
    paste0("<em>p</em>", i18n_r()$t("-value")),
    i18n_r()$t("Significance Level")
  )

  # Term values translation (Intercept and common DOE terms)
  term_translations <- c(
    "Intercept" = i18n_r()$t("Intercept")
  )

  # Apply translation to Term column
  dt_data <- coeffs
  dt_data$Term <- my_mapvalues(dt_data$Term, names(term_translations), term_translations, warn_missing = FALSE)

  DT::datatable(
    dt_data,
    extensions = "Buttons",
    colnames = add_prettynames,
    rownames = FALSE,
    escape = FALSE,
    options = list(
      scrollX = TRUE,
      pageLength = 20,
      language = tablang(),
      dom = "Bfrtip",
      buttons = list(
        list(
          extend = "copy",
          text = i18n$t("Copy"),
          titleAttr = i18n$t("Copy"),
          action = copy_button_no_popup(
            copy_label = i18n$t("Copy"),
            copied_label = i18n$t("Copied!")
          )
        ),
        list(extend = "csv", filename = generate_filename_with_timestamp(paste0("supercrit_doe_", model_type, "_model_coefficient"))),
        list(extend = "excel", filename = generate_filename_with_timestamp(paste0("supercrit_doe_", model_type, "_model_coefficient"))),
        list(extend = "pdf", filename = generate_filename_with_timestamp(paste0("supercrit_doe_", model_type, "_model_coefficient")))
      )
    )
  )
}

# Helper: Create Model Data Table
create_model_data_table <- function(analysis_results, model_type = "final") {
  result <- analysis_results$analysis_result

  if (is.null(result)) {
    return(DT::datatable(
      data.frame(Message = "No analysis results available"),
      options = list(dom = "t", language = tablang()),
      rownames = FALSE
    ))
  }

  model_data <- result$results[[model_type]]$Model_Data

  # Translate column names
  col_translations <- c(
    "Residual" = i18n$t("Residual")
  )
  curr_names <- colnames(model_data)
  for (i in seq_along(curr_names)) {
    if (curr_names[i] %in% names(col_translations)) {
      curr_names[i] <- col_translations[[curr_names[i]]]
    }
  }

  DT::datatable(
    model_data,
    colnames = curr_names,
    rownames = FALSE,
    options = list(
      scrollX = TRUE,
      pageLength = 25,
      language = tablang(),
      dom = "Bfrtip",
      buttons = list(
        list(
          extend = "copy",
          text = i18n$t("Copy"),
          titleAttr = i18n$t("Copy"),
          action = copy_button_no_popup(
            copy_label = i18n$t("Copy"),
            copied_label = i18n$t("Copied!")
          )
        ),
        list(extend = "csv", filename = generate_filename_with_timestamp(paste0("supercrit_doe_", model_type, "_model_data"))),
        list(extend = "excel", filename = generate_filename_with_timestamp(paste0("supercrit_doe_", model_type, "_model_data"))),
        list(extend = "pdf", filename = generate_filename_with_timestamp(paste0("supercrit_doe_", model_type, "_model_data")))
      )
    ),
    extensions = "Buttons"
  ) %>%
    formatRound("Residual", 3)
}

# ==============================================================================
# MIXTURE (SCHEFFE) AND TAGUCHI S/N ANALYSIS MODES
# The DoE Analysis module has three analysis modes: "rsm" (doe_analyze, the default), "mixture" (doe_mixture_fit,
# ternary contour, Cox trace, optimum blend) and "taguchi" (doe_taguchi_sn). The mode is chosen with the
# analysis_mode radio and set automatically when a saved mixture / Taguchi design (or a CSV whose proportions sum
# to 1) is loaded. doea_special_modes_server() registers the inputs/outputs of the two extra modes and returns
# list(state = <reactiveValues>, mode = <reactive>, has_results = <function>, export_pdf = <function(file)>,
# export_csv = <function(file)>).
# ==============================================================================

# Round numeric values only (categorical level names are kept as they are)
doea_round <- function(x, digits = 4) if (is.numeric(x)) round(x, digits) else x

# Analysis mode of a design: from the saved design type / matrix name, else from the data (mixture proportions)
doea_detect_mode <- function(data, design_type = NULL, matrix_name = NULL) {
  dt <- tolower(as.character(design_type %||% ""))
  mn <- as.character(matrix_name %||% "")
  if (identical(dt, "mixture") || grepl("^Mixture_", mn)) return("mixture")
  if (identical(dt, "tm") || grepl("^Taguchi_", mn)) return("taguchi")
  if (is.data.frame(data) && nrow(data) > 0) {
    if ("Point_Type" %in% names(data) &&
        any(grepl("Vertex|centroid|component blend|Axial check|Edge midpoint", as.character(data$Point_Type)))) return("mixture")
    uc <- grep("^[A-Z]_", names(data), value = TRUE)
    uc <- uc[vapply(data[uc], is.numeric, logical(1))]
    if (length(uc) >= 3) {
      X <- as.matrix(data[, uc, drop = FALSE])
      if (all(is.finite(X)) && all(X >= -1e-9) && all(abs(rowSums(X) - 1) < 1e-6)) return("mixture")
    }
  }
  "rsm"
}

# Categorical factors of a design: coded letters whose (uncoded) level column holds text; "auto" when there are none
# (doe_analyze() then still detects text columns among the associated uncoded factors)
doea_cat_facs <- function(data) {
  if (!is.data.frame(data)) return("auto")
  lets <- grep("^[A-Z]$", names(data), value = TRUE)
  hit <- lets[vapply(lets, function(L) {
    cols <- c(L, grep(paste0("^", L, "_"), names(data), value = TRUE))
    any(vapply(cols, function(cc) { v <- data[[cc]]; !is.numeric(v) && any(is.na(suppressWarnings(as.numeric(as.character(v[!is.na(v)]))))) }, logical(1)))
  }, logical(1))]
  if (length(hit)) sort(hit) else "auto"
}

# Numeric data columns that can be factors / components / responses (run-order bookkeeping columns excluded)
doea_numeric_cols <- function(data) {
  if (!is.data.frame(data)) return(character(0))
  nm <- names(data)[vapply(data, function(v) is.numeric(v) || all(is.na(v)), logical(1))]
  setdiff(nm, c("Standard_Order", "Actual_Order", "Run_Order", "Block", "Whole_Plot"))
}

# Default mixture components: uncoded proportion columns summing to 1 (else coded letters)
doea_default_components <- function(data) {
  uc <- grep("^[A-Z]_", names(data), value = TRUE)
  uc <- uc[vapply(data[uc], is.numeric, logical(1))]
  if (length(uc) >= 2) {
    X <- as.matrix(data[, uc, drop = FALSE])
    if (all(is.finite(X)) && all(abs(rowSums(X) - 1) < 1e-6)) return(uc)
  }
  lets <- grep("^[A-Z]$", names(data), value = TRUE)
  if (length(uc) >= 2) uc else lets
}

# Plain-data copy of a result for session / project storage: drops functions, environments, reactives and ggplot
# objects (plots are rebuilt from the data), so the object serialises compactly and round-trips in project files.
doea_plain <- function(x) {
  if (is.function(x) || is.environment(x) || inherits(x, c("ggplot", "reactive", "reactiveVal", "reactivevalues"))) return(NULL)
  if (is.list(x) && !is.data.frame(x) && !inherits(x, "lm")) {
    keep <- !vapply(x, function(e) is.function(e) || is.environment(e) ||
                      inherits(e, c("ggplot", "reactive", "reactiveVal", "reactivevalues")), logical(1))
    at <- attributes(x)
    x <- lapply(x[keep], doea_plain)
    at$names <- names(x)
    attributes(x) <- at
  }
  x
}

# Saved-analysis container for the mixture (Scheffe) and Taguchi S/N modes. Saved entries carry
# analysis_type / type = "mixture" or "taguchi" (RSM entries: "rsm"); the Desirability module uses RSM analyses only.
doea_special_saved_obj <- function(mode, state, data = NULL) {
  if (identical(mode, "mixture")) {
    fit <- shiny::isolate(state$mix)
    if (is.null(fit)) stop("No mixture analysis to save.")
    params <- list(analysis_type = "mixture", response_var = fit$response, components = fit$components,
                   model = fit$model_type, selection = fit$selection)
    obj <- list(analysis_type = "mixture", result = doea_plain(fit), params = params)
  } else if (identical(mode, "taguchi")) {
    r <- shiny::isolate(state$tag)
    pp <- shiny::isolate(state$tag_params)
    if (is.null(r)) stop("No Taguchi analysis to save.")
    params <- list(analysis_type = "taguchi", response_var = paste(pp$responses, collapse = ", "),
                   factors = pp$factors, responses = pp$responses, sn_type = pp$type %||% r$type)
    obj <- list(analysis_type = "taguchi", result = doea_plain(r), params = params)
  } else stop("Unknown analysis mode: ", mode)
  list(obj = obj, params = params)
}

doea_special_modes_server <- function(input, output, session, analysis_results, i18n, i18n_r, tablang, doe_rv) {
  ns <- session$ns
  tr <- function(x) i18n_r()$t(x)
  state <- reactiveValues(mix = NULL, tag = NULL, tag_params = NULL)
  mode <- reactive(input$analysis_mode %||% "rsm")

  dt_simple <- function(df, digits = 4, page = 15) {
    if (is.null(df) || !nrow(df)) return(DT::datatable(data.frame(Message = tr("Not available")), rownames = FALSE,
                                                       options = list(dom = "t", language = tablang())))
    df[] <- lapply(df, doea_round, digits = digits)
    DT::datatable(df, rownames = FALSE,
                  options = list(dom = if (nrow(df) > page) "tp" else "t", pageLength = page, scrollX = TRUE, language = tablang()))
  }
  tr_plot <- function(p) {
    if (!inherits(p, "ggplot")) return(p)
    for (k in c("title", "x", "y", "colour", "color", "caption"))
      if (!is.null(p$labels[[k]]) && is.character(p$labels[[k]]) && nzchar(p$labels[[k]])) p$labels[[k]] <- tr(p$labels[[k]])
    p
  }
  num_or_na <- function(x) if (is.null(x) || !length(x)) NA_real_ else suppressWarnings(as.numeric(x)[1])

  # ---- Analysis-mode selector ----
  output$analysis_mode_ui <- renderUI({
    radioButtons(ns("analysis_mode"),
      tags$span(tr("Analysis Mode"),
        input_help(tr("Response surface / factorial: polynomial models of process factors (doe_analyze). Mixture: Scheffé blending models of component proportions that sum to 1 (co-solvent blends). Taguchi S/N: signal-to-noise analysis of orthogonal arrays with replicate responses. The mode is set automatically when a mixture or Taguchi design is loaded."),
                   title = tr("Analysis Mode"), buttonLabel = tr("OK"))),
      choiceNames = list(tr("Response surface / factorial"), tr("Mixture (Scheffé)"), tr("Taguchi S/N")),
      choiceValues = c("rsm", "mixture", "taguchi"), selected = isolate(input$analysis_mode) %||% "rsm", inline = TRUE)
  })

  # Automatic mode detection when a design is loaded (runs after the loaders, which set analysis_results$input_data)
  set_mode <- function(m, notify = TRUE) {
    if (identical(m, isolate(mode()))) return(invisible())
    updateRadioButtons(session, "analysis_mode", selected = m)
    if (notify && m != "rsm") showNotification(if (m == "mixture") tr("Mixture design detected: switched to mixture analysis.") else
                                                  tr("Taguchi design detected: switched to Taguchi S/N analysis."), type = "message")
  }
  observeEvent(input$load_saved_design, {
    id <- suppressWarnings(as.numeric(input$saved_design))
    sd <- if (length(id) == 1 && !is.na(id) && id >= 1 && id <= length(doe_rv$saved_designs)) doe_rv$saved_designs[[id]] else NULL
    if (is.null(sd)) return()
    set_mode(doea_detect_mode(analysis_results$input_data, sd$design_type, sd$data$results$design_matrix_name))
  }, priority = -10)
  observeEvent(input$import_file_csv, {
    set_mode(doea_detect_mode(analysis_results$input_data))
  }, priority = -10)
  observeEvent(input$load_example_data, set_mode("rsm", notify = FALSE), priority = -10)
  observeEvent(input$reset, {
    state$mix <- NULL; state$tag <- NULL; state$tag_params <- NULL
    set_mode("rsm", notify = FALSE)
  }, priority = -10)

  # ---- Variable selection (left panel) ----
  output$special_vars_ui <- renderUI({
    analysis_results$table_render_trigger
    data <- analysis_results$input_data
    m <- mode()
    if (m == "rsm") return(NULL)
    if (is.null(data)) return(div(class = "alert alert-info", tr("Load a design or a CSV file first.")))
    numc <- doea_numeric_cols(data)
    if (m == "mixture") {
      cur <- isolate(input$mix_components)
      comps <- if (length(cur) && all(cur %in% numc)) cur else intersect(doea_default_components(data), numc)
      cur_r <- isolate(input$mix_response)
      rch <- setdiff(numc, c(comps, grep("^[A-Z]$", names(data), value = TRUE), grep("^[A-Z]_", names(data), value = TRUE)))
      if (!length(rch)) rch <- setdiff(numc, comps)
      rsel <- if (!is.null(cur_r) && cur_r %in% rch) cur_r else if ("response" %in% rch) "response" else tail(rch, 1)
      tagList(
        selectizeInput(ns("mix_components"),
          tags$span(tr("Mixture Components"),
            input_help(tr("The columns holding the component proportions of each blend (they should sum to 1 in every run; amounts or percentages are re-normalised)."),
                       title = tr("Mixture Components"), buttonLabel = tr("OK"))),
          choices = numc, selected = comps, multiple = TRUE),
        selectInput(ns("mix_response"), tr("Response Variable"), choices = rch, selected = rsel)
      )
    } else {
      cur <- isolate(input$tag_factors)
      ucf <- grep("^[A-Z]_", names(data), value = TRUE)
      dflt <- if (length(ucf)) ucf else grep("^[A-Z]$", names(data), value = TRUE)
      allf <- setdiff(names(data), c("Standard_Order", "Actual_Order", "Run_Order", "Block", "Whole_Plot"))
      facs <- if (length(cur) && all(cur %in% allf)) cur else dflt
      cur_r <- isolate(input$tag_responses)
      rch <- setdiff(numc, c(grep("^[A-Z]$", names(data), value = TRUE), ucf, facs))
      rsel <- if (length(cur_r) && all(cur_r %in% rch)) cur_r else rch
      tagList(
        selectizeInput(ns("tag_factors"),
          tags$span(tr("Factors"),
            input_help(tr("The factor columns of the orthogonal array (uncoded level columns are recommended)."),
                       title = tr("Factors"), buttonLabel = tr("OK"))),
          choices = allf, selected = facs, multiple = TRUE),
        selectizeInput(ns("tag_responses"),
          tags$span(tr("Replicate Responses"),
            input_help(tr("One column per replicate measurement of every run (e.g. Y1, Y2, Y3). The S/N ratio of each run is computed from its replicates; nominal-the-best needs at least two."),
                       title = tr("Replicate Responses"), buttonLabel = tr("OK"))),
          choices = rch, selected = rsel, multiple = TRUE)
      )
    }
  })

  output$special_params_ui <- renderUI({
    m <- mode()
    if (m == "mixture") {
      fluidRow(
        column(6, selectInput(ns("mix_model"),
          tags$span(tr("Scheffé Model"),
            input_help(tr("Linear: pure-component effects. Quadratic: plus binary blending (synergy/antagonism) terms. Special cubic: plus ternary blending terms. Auto fits every estimable model and keeps the one with the highest predicted R² (adjusted R² when unavailable)."),
                       title = tr("Scheffé Model"), buttonLabel = tr("OK"))),
          choices = setNames(c("auto", "linear", "quadratic", "special_cubic"),
                             c(tr("Auto (best predicted R²)"), tr("Linear"), tr("Quadratic"), tr("Special cubic"))),
          selected = isolate(input$mix_model) %||% "auto")),
        column(6, radioButtons(ns("mix_goal"), tr("Optimum Blend Goal"),
          choiceNames = list(tr("Maximize"), tr("Minimize")), choiceValues = c("max", "min"),
          selected = isolate(input$mix_goal) %||% "max", inline = TRUE))
      )
    } else if (m == "taguchi") {
      fluidRow(column(12, selectInput(ns("tag_sn_type"),
        tags$span(tr("S/N Ratio Type"),
          input_help(tr("Larger-the-better: -10 log10(mean(1/y²)), e.g. extraction yield. Smaller-the-better: -10 log10(mean(y²)), e.g. residual solvent. Nominal-the-best: 10 log10(mean²/variance), for a target value. A larger S/N is always better."),
                     title = tr("S/N Ratio Type"), buttonLabel = tr("OK"))),
        choices = setNames(c("larger", "smaller", "nominal"), c(tr("Larger-the-better"), tr("Smaller-the-better"), tr("Nominal-the-best"))),
        selected = isolate(input$tag_sn_type) %||% "larger")))
    } else NULL
  })

  # ---- Run the analysis ----
  # Component labels: real names without the "A_" prefix when unique (doe_mixture_fit matches them to the columns)
  mix_labels <- function(cols) {
    lab <- sub("^[A-Z]_", "", cols)
    if (anyDuplicated(lab) || any(!nzchar(lab))) cols else lab
  }
  run_mixture <- function(data) {
    comps <- input$mix_components; resp <- input$mix_response
    if (length(comps) < 2) { showNotification(tr("Select at least two mixture components."), type = "error"); return() }
    if (is.null(resp) || !nzchar(resp)) { showNotification(tr("Please select a response variable."), type = "error"); return() }
    if (resp %in% comps) { showNotification(tr("The response cannot be one of the mixture components."), type = "error"); return() }
    d <- as.data.frame(data, check.names = FALSE)
    lab <- mix_labels(comps)
    # Use the real names only when they unambiguously identify the chosen columns
    if (!identical(lab, comps) && (any(lab %in% names(d)) ||
        any(vapply(lab, function(l) length(grep(paste0("^[A-Z]_", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", l), "$"), names(d))) != 1, logical(1)))))
      lab <- comps
    tryCatch({
      fit <- suppressMessages(doe_mixture_fit(d, components = lab, response = resp, model = input$mix_model %||% "auto"))
      state$mix <- fit
      showNotification(tr("Analysis completed successfully!"), type = "message")
    }, error = function(e) showNotification(paste(tr("Analysis error"), conditionMessage(e)), type = "error", duration = 8))
  }
  run_taguchi <- function(data) {
    facs <- input$tag_factors; resps <- input$tag_responses; type <- input$tag_sn_type %||% "larger"
    if (length(facs) < 1) { showNotification(tr("Select at least one factor."), type = "error"); return() }
    if (length(resps) < 1) { showNotification(tr("Select at least one response column."), type = "error"); return() }
    if (any(resps %in% facs)) { showNotification(tr("A column cannot be both a factor and a response."), type = "error"); return() }
    tryCatch({
      res <- suppressWarnings(doe_taguchi_sn(as.data.frame(data, check.names = FALSE), factors = facs, responses = resps, type = type))
      state$tag <- res
      state$tag_params <- list(factors = facs, responses = resps, type = type)
      showNotification(tr("Analysis completed successfully!"), type = "message")
    }, error = function(e) showNotification(paste(tr("Analysis error"), conditionMessage(e)), type = "error", duration = 8))
  }
  observeEvent(input$analyze, {
    m <- mode()
    if (m == "rsm") return()
    data <- analysis_results$input_data
    if (is.null(data)) { showNotification(tr("Please load data before running analysis."), type = "error"); return() }
    if (m == "mixture") run_mixture(data) else run_taguchi(data)
  })

  output$has_mix_results <- reactive(!is.null(state$mix))
  outputOptions(output, "has_mix_results", suspendWhenHidden = FALSE)
  output$has_tag_results <- reactive(!is.null(state$tag))
  outputOptions(output, "has_tag_results", suspendWhenHidden = FALSE)
  has_results <- function() {
    m <- mode()
    if (m == "mixture") !is.null(state$mix) else if (m == "taguchi") !is.null(state$tag) else !is.null(analysis_results$analysis_result)
  }
  output$has_any_results <- reactive(has_results())
  outputOptions(output, "has_any_results", suspendWhenHidden = FALSE)

  # ======================= MIXTURE OUTPUTS =======================
  mix_model_name <- function(m) switch(m %||% "", linear = tr("Linear"), quadratic = tr("Quadratic"), special_cubic = tr("Special cubic"), m)
  mix_source_name <- function(s) {
    map <- c("Model" = "Model", "Linear mixture" = "Linear mixture", "Quadratic blending" = "Quadratic blending",
             "Special cubic blending" = "Special cubic blending", "Residual" = "Residual", "Lack of fit" = "Lack of Fit",
             "Pure error" = "Pure Error", "Total (corrected)" = "Total (corrected)")
    vapply(s, function(x) if (x %in% names(map)) tr(map[[x]]) else x, character(1), USE.NAMES = FALSE)
  }
  mix_coef_df <- function(fit) {
    d <- fit$coefficients
    names(d) <- c(tr("Term"), tr("Estimate"), tr("Standard Error"), "t", "p")
    d
  }
  mix_anova_df <- function(fit) {
    d <- fit$anova
    d$Source <- mix_source_name(d$Source)
    names(d) <- c(tr("Source"), tr("Df"), tr("Sum of Squares"), tr("Mean Square"), "F", "p")
    d
  }
  mix_cmp_df <- function(fit) {
    cmp <- fit$model_comparison
    if (is.null(cmp)) return(NULL)
    d <- data.frame(a = vapply(cmp$Model, mix_model_name, character(1)), b = cmp$R2, c = cmp$Adj_R2, d = cmp$Pred_R2,
                    e = ifelse(cmp$Selected, "✓", ifelse(cmp$Fitted, "", tr("not estimable"))),
                    check.names = FALSE, stringsAsFactors = FALSE)
    names(d) <- c(tr("Model"), "R²", tr("Adjusted R²"), tr("Predicted R²"), tr("Selected"))
    d
  }
  output$mix_fit_stats <- renderUI({
    fit <- state$mix; req(fit)
    mt <- fit$metrics
    badge <- function(v, d = 4) if (is.na(v)) "—" else formatC(v, format = "f", digits = d)
    rows <- list(c(tr("Response Variable"), fit$response),
                 c(tr("Mixture Components"), paste(fit$components, collapse = ", ")),
                 c(tr("Scheffé Model"), paste0(mix_model_name(fit$model_type), if (identical(fit$selection, "auto")) paste0(" (", tr("auto-selected"), ")") else "")),
                 c("R²", badge(num_or_na(mt$R2))), c(tr("Adjusted R²"), badge(num_or_na(mt$Adj_R2))),
                 c(tr("Predicted R²"), badge(num_or_na(mt$Pred_R2))), c(tr("PRESS"), badge(num_or_na(mt$PRESS))),
                 c(tr("Residual Std Error"), badge(num_or_na(mt$Residual_Stnd_Error))),
                 c(tr("Runs"), as.character(mt$n)), c(tr("Model terms"), as.character(mt$p)))
    tags$table(class = "table table-condensed", style = "margin-bottom: 0;",
      tags$tbody(lapply(rows, function(r) tags$tr(tags$th(style = "width: 45%;", r[1]), tags$td(r[2])))))
  })
  output$mix_model_cmp <- DT::renderDataTable(dt_simple(mix_cmp_df(req(state$mix))), server = FALSE)
  output$mix_equation <- renderUI({
    fit <- state$mix; req(fit)
    div(style = "background-color: #f8f9fa; padding: 12px; border-radius: 4px; font-family: monospace; overflow-x: auto;", fit$equation)
  })
  output$mix_coef_table <- DT::renderDataTable(dt_simple(mix_coef_df(req(state$mix))), server = FALSE)
  output$mix_anova_table <- DT::renderDataTable(dt_simple(mix_anova_df(req(state$mix))), server = FALSE)

  # Ternary contour: choose 3 components (4+ components) and hold the others
  output$mix_ternary_controls <- renderUI({
    fit <- state$mix; req(fit)
    comps <- fit$components; q <- length(comps)
    if (q < 3) return(div(class = "alert alert-info", tr("A ternary plot needs at least 3 mixture components.")))
    if (q == 3) return(NULL)
    sel <- isolate(c(input$mix_tern_1, input$mix_tern_2, input$mix_tern_3))
    if (length(sel) != 3 || !all(sel %in% comps) || anyDuplicated(sel)) sel <- comps[1:3]
    tagList(
      fluidRow(lapply(1:3, function(i) column(4, selectInput(ns(paste0("mix_tern_", i)),
        gsub("{n}", i, tr("Plotted component {n}"), fixed = TRUE), choices = comps, selected = sel[i])))),
      uiOutput(ns("mix_hold_ui"))
    )
  })
  mix_tern_sel <- reactive({
    fit <- state$mix; req(fit)
    comps <- fit$components
    if (length(comps) <= 3) return(comps)
    sel <- c(input$mix_tern_1, input$mix_tern_2, input$mix_tern_3)
    if (length(sel) != 3 || !all(sel %in% comps)) sel <- comps[1:3]
    sel
  })
  output$mix_hold_ui <- renderUI({
    fit <- state$mix; req(fit)
    others <- setdiff(fit$components, mix_tern_sel())
    if (!length(others)) return(NULL)
    tagList(tags$label(class = "control-label", tr("Hold the other components at (proportion):")),
      fluidRow(lapply(others, function(o) {
        cur <- isolate(input[[paste0("mix_hold_", o)]])
        val <- if (!is.null(cur) && is.finite(cur)) cur else signif(mean(fit$data[[o]]), 3)
        column(max(3, floor(12 / length(others))), numericInput(ns(paste0("mix_hold_", o)), o, value = val, min = 0, max = 1, step = 0.05))
      })))
  })
  mix_ternary_plot <- reactive({
    fit <- state$mix; req(fit)
    shiny::validate(shiny::need(length(fit$components) >= 3, tr("A ternary plot needs at least 3 mixture components.")))
    sel <- mix_tern_sel()
    shiny::validate(shiny::need(!anyDuplicated(sel), tr("Choose three different components.")))
    others <- setdiff(fit$components, sel)
    hold <- if (length(others)) vapply(others, function(o) { v <- input[[paste0("mix_hold_", o)]]; if (is.null(v) || !is.finite(v)) mean(fit$data[[o]]) else v }, numeric(1)) else NULL
    p <- tryCatch(doe_mixture_plot(fit, components = sel, hold = hold),
                  error = function(e) { shiny::validate(shiny::need(FALSE, paste(tr("The ternary plot could not be drawn:"), conditionMessage(e)))) })
    p$labels$title <- paste0(fit$response, " – ", tr("ternary contour"), " (", mix_model_name(fit$model_type), ")")
    if (length(others)) p$labels$subtitle <- paste0(tr("Held:"), " ", paste0(names(hold), " = ", signif(hold, 3), collapse = ", "))
    p$labels$caption <- tr("Grid lines at 0.2, 0.4, 0.6, 0.8 of the plotted total.")
    p
  })
  output$mix_ternary_plot <- renderPlot(mix_ternary_plot(), res = 96)

  mix_trace <- reactive({
    fit <- state$mix; req(fit)
    tryCatch(doe_mixture_trace(fit), error = function(e) { shiny::validate(shiny::need(FALSE, paste(tr("The trace plot could not be drawn:"), conditionMessage(e)))) })
  })
  mix_trace_plot <- reactive({
    tr0 <- mix_trace(); fit <- state$mix
    p <- tr_plot(tr0$plot)
    p$labels$title <- paste0(tr("Trace (Cox) plot"), " – ", fit$response)
    p$labels$subtitle <- paste0(tr("Reference blend:"), " ", paste0(names(tr0$reference$blend), " = ", signif(tr0$reference$blend, 3), collapse = ", "))
    p$labels$y <- paste0(tr("Predicted"), " ", fit$response)
    p
  })
  output$mix_trace_plot <- renderPlot(mix_trace_plot(), res = 96)
  output$mix_trace_ref <- renderUI({
    tr0 <- mix_trace()
    p(class = "text-muted", style = "font-size: 12px;",
      paste0(tr("Each line varies one component along the Cox direction through the reference blend; the other components keep their relative proportions. Predicted response at the reference blend:"),
             " ", signif(tr0$reference$predicted, 5)))
  })

  # Optimum blend within bounds (default: the observed range of each component)
  output$mix_bounds_ui <- renderUI({
    fit <- state$mix; req(fit)
    rg <- fit$range
    tagList(tags$label(class = "control-label", tr("Component bounds for the optimum (proportion):")),
      lapply(seq_len(nrow(rg)), function(i) {
        cl <- rg$component[i]
        lo <- isolate(input[[paste0("mix_lo_", cl)]]); hi <- isolate(input[[paste0("mix_hi_", cl)]])
        fluidRow(
          column(4, tags$div(style = "padding-top: 30px; font-weight: 600;", cl)),
          column(4, numericInput(ns(paste0("mix_lo_", cl)), tr("Lower Bound"), value = if (is.null(lo)) signif(rg$min[i], 4) else lo, min = 0, max = 1, step = 0.05)),
          column(4, numericInput(ns(paste0("mix_hi_", cl)), tr("Upper Bound"), value = if (is.null(hi)) signif(rg$max[i], 4) else hi, min = 0, max = 1, step = 0.05)))
      }))
  })
  mix_opt <- reactive({
    fit <- state$mix; req(fit)
    comps <- fit$components
    lo <- vapply(comps, function(cl) { v <- input[[paste0("mix_lo_", cl)]]; if (is.null(v) || !is.finite(v)) fit$range$min[fit$range$component == cl] else v }, numeric(1))
    hi <- vapply(comps, function(cl) { v <- input[[paste0("mix_hi_", cl)]]; if (is.null(v) || !is.finite(v)) fit$range$max[fit$range$component == cl] else v }, numeric(1))
    tryCatch(doe_mixture_optimum(fit, goal = input$mix_goal %||% "max", lower = lo, upper = hi),
             error = function(e) { shiny::validate(shiny::need(FALSE, paste(tr("The optimum blend could not be found:"), conditionMessage(e)))) })
  })
  mix_opt_df <- function(op) {
    cn <- names(op$blend)
    d <- data.frame(a = cn, b = unname(op$blend), c = unname(op$lower[cn]), e = unname(op$upper[cn]),
                    check.names = FALSE, stringsAsFactors = FALSE)
    names(d) <- c(tr("Component"), tr("Optimum Proportion"), tr("Lower Bound"), tr("Upper Bound"))
    d
  }
  output$mix_opt_summary <- renderUI({
    op <- mix_opt(); fit <- state$mix
    goal <- if (identical(op$goal, "max")) tr("Maximum") else tr("Minimum")
    div(style = "text-align: center; padding: 10px;",
      tags$h3(style = "color: #3c8dbc; margin: 0;", formatC(op$predicted, format = "g", digits = 6)),
      tags$p(style = "margin-top: 6px;", paste0(tr("Predicted"), " ", fit$response, " (", goal, ")")),
      if (all(is.finite(op$interval))) tags$p(class = "text-muted", style = "font-size: 12px;",
        paste0(round(100 * op$level), "% ", tr("confidence interval"), ": ", signif(op$interval[["lower"]], 5), " – ", signif(op$interval[["upper"]], 5))))
  })
  output$mix_opt_table <- DT::renderDataTable(dt_simple(mix_opt_df(mix_opt())), server = FALSE)

  # ======================= TAGUCHI OUTPUTS =======================
  tag_type_name <- function(t) switch(t %||% "", larger = tr("Larger-the-better"), smaller = tr("Smaller-the-better"), nominal = tr("Nominal-the-best"), t)
  tag_sn_df <- function(r) {
    d <- r$sn
    names(d)[names(d) == "Standard_Order"] <- tr("Standard Order")
    names(d)[names(d) == "Mean"] <- tr("Mean")
    names(d)[names(d) == "SD"] <- tr("Std. Deviation")
    names(d)[names(d) == "SN"] <- tr("S/N Ratio (dB)")
    names(d) <- sub("^[A-Z]_", "", names(d))
    d
  }
  tag_rt_df <- function(r) {
    d <- r$response_table
    d <- d[order(d$Rank), , drop = FALSE]
    names(d) <- c(tr("Factor"), tr("Delta"), tr("Rank"), tr("Best Level"), tr("Mean S/N at Best Level"))
    d
  }
  tag_me_df <- function(r) {
    d <- r$main_effects
    names(d) <- c(tr("Factor"), tr("Level"), tr("Mean S/N (dB)"), tr("Mean Response"), "N")
    d
  }
  tag_pred_df <- function(r) {
    d <- r$prediction
    names(d)[names(d) == "Predicted_SN"] <- tr("Predicted S/N (dB)")
    names(d)[names(d) == "Predicted_Mean"] <- tr("Predicted Mean Response")
    names(d)[names(d) == "Overall_Mean_SN"] <- tr("Overall Mean S/N (dB)")
    d
  }
  tag_anova_df <- function(r) {
    d <- r$anova
    d$Source[d$Source == "Error / interactions"] <- tr("Error / interactions")
    d$Source[d$Source == "Total"] <- tr("Total")
    names(d) <- c(tr("Source"), tr("Df"), tr("Sum of Squares"), tr("Mean Square"), tr("Contribution (%)"))
    d
  }
  tag_sn_plot <- reactive({
    r <- state$tag; req(r)
    p <- tr_plot(r$plot)
    p$labels$subtitle <- paste0(tr("Signal-to-noise:"), " ", tag_type_name(r$type), "; ", tr("dashed line = overall mean S/N"))
    p
  })
  tag_means_plot <- reactive({
    r <- state$tag; req(r)
    p <- tr_plot(r$plot_means)
    p$labels$subtitle <- tr("Dashed line = overall mean response")
    p
  })
  output$tag_sn_table <- DT::renderDataTable(dt_simple(tag_sn_df(req(state$tag)), page = 20), server = FALSE)
  output$tag_response_table <- DT::renderDataTable(dt_simple(tag_rt_df(req(state$tag))), server = FALSE)
  output$tag_main_effects <- DT::renderDataTable(dt_simple(tag_me_df(req(state$tag)), page = 20), server = FALSE)
  output$tag_sn_plot <- renderPlot(tag_sn_plot(), res = 96)
  output$tag_means_plot <- renderPlot(tag_means_plot(), res = 96)
  output$tag_pred_table <- DT::renderDataTable(dt_simple(tag_pred_df(req(state$tag))), server = FALSE)
  output$tag_anova_table <- DT::renderDataTable(dt_simple(tag_anova_df(req(state$tag))), server = FALSE)
  output$tag_pred_summary <- renderUI({
    r <- state$tag; req(r)
    pr <- r$prediction
    best <- r$best_levels
    div(style = "text-align: center; padding: 10px;",
      tags$h3(style = "color: #3c8dbc; margin: 0;", paste0(formatC(pr$Predicted_SN, format = "f", digits = 3), " dB")),
      tags$p(style = "margin-top: 6px;", paste0(tr("Predicted S/N ratio at the best level combination"), " (", tag_type_name(r$type), ")")),
      tags$p(paste0(tr("Best levels:"), " ", paste0(names(best), " = ", best, collapse = ", "))),
      tags$p(class = "text-muted", style = "font-size: 12px;",
        paste0(tr("Predicted mean response:"), " ", signif(pr$Predicted_Mean, 5), ". ",
               tr("Additive model: overall mean S/N plus the gain of the best level of every factor; confirm it with a verification run."))))
  })

  # ======================= EXPORTS (PDF / CSV) =======================
  export_pdf <- function(file) {
    m <- isolate(mode())
    logo <- if (file.exists("www/altraflora-15-min.png")) "www/altraflora-15-min.png" else NULL
    ver <- tryCatch(paste0("supeRcrit v", as.character(utils::packageVersion("supeRcrit"))), error = function(e) "supeRcrit")
    kp <- function(label, v, d = 4, col = "#1565c0") list(label = label, value = if (is.na(v)) "—" else formatC(v, format = "f", digits = d), color = col)
    if (m == "mixture") {
      fit <- isolate(state$mix); req(fit)
      mt <- fit$metrics
      secs <- list(list(title = tr("Mixture Model"),
        context = list(list(label = tr("Response Variable"), value = fit$response),
                       list(label = tr("Mixture Components"), value = paste(fit$components, collapse = ", ")),
                       list(label = tr("Scheffé Model"), value = mix_model_name(fit$model_type)),
                       list(label = tr("Runs"), value = as.character(mt$n))),
        kpis = list(kp("R²", num_or_na(mt$R2)), kp(tr("Adjusted R²"), num_or_na(mt$Adj_R2)), kp(tr("Predicted R²"), num_or_na(mt$Pred_R2)),
                    kp(tr("PRESS"), num_or_na(mt$PRESS)))))
      cmp <- mix_cmp_df(fit)
      if (!is.null(cmp)) secs <- c(secs, list(list(title = tr("Model Selection"), table = cmp, digits = 4)))
      secs <- c(secs, list(list(title = tr("Model Equation"), paragraph = fit$equation, paragraph_col = "#263238"),
                           list(title = tr("Model Coefficients"), table = mix_coef_df(fit), digits = 4),
                           list(title = tr("ANOVA"), table = mix_anova_df(fit), digits = 4)))
      tp <- tryCatch(isolate(mix_ternary_plot()), error = function(e) NULL)
      if (inherits(tp, "ggplot")) secs <- c(secs, list(list(title = tr("Ternary Plot"), plots = list(list(plot = tp, height = 4.2)))))
      trp <- tryCatch(isolate(mix_trace_plot()), error = function(e) NULL)
      if (inherits(trp, "ggplot")) secs <- c(secs, list(list(title = tr("Trace Plot"), plots = list(list(plot = trp, height = 3.4)))))
      op <- tryCatch(isolate(mix_opt()), error = function(e) NULL)
      if (!is.null(op)) secs <- c(secs, list(list(title = tr("Optimum Blend"),
        kpis = list(kp(paste0(tr("Predicted"), " ", fit$response), op$predicted, 4, "#2e7d32")),
        table = mix_opt_df(op), digits = 4)))
      export <- list(title = tr("DOE Analysis — Mixture Report"),
                     intro = tr("Mixture analysis: Scheffé model, ternary contour, trace plot and optimum blend."), sections = secs)
    } else {
      r <- isolate(state$tag); req(r)
      pp <- isolate(state$tag_params)
      secs <- list(list(title = tr("Taguchi S/N Analysis"),
          context = list(list(label = tr("S/N Ratio Type"), value = tag_type_name(r$type)),
                         list(label = tr("Factors"), value = paste(pp$factors, collapse = ", ")),
                         list(label = tr("Replicate Responses"), value = paste(pp$responses, collapse = ", "))),
          kpis = list(kp(tr("Predicted S/N (dB)"), r$prediction$Predicted_SN, 3, "#2e7d32"),
                      kp(tr("Predicted Mean Response"), r$prediction$Predicted_Mean, 4))),
        list(title = tr("Best Level Combination"), table = tag_pred_df(r), digits = 4),
        list(title = tr("Response Table (Delta and Rank)"), table = tag_rt_df(r), digits = 4),
        list(title = tr("Main Effects"), table = tag_me_df(r), digits = 4,
             plots = list(list(plot = isolate(tag_sn_plot()), height = 3.2), list(plot = isolate(tag_means_plot()), height = 3.2))),
        list(title = tr("S/N ANOVA"), table = tag_anova_df(r), digits = 4),
        list(title = tr("S/N Ratios by Run"), table = tag_sn_df(r), digits = 4))
      export <- list(title = tr("DOE Analysis — Taguchi Report"),
                     intro = tr("Taguchi signal-to-noise analysis: main effects, best levels and the predicted S/N ratio."), sections = secs)
    }
    build_module_pdf_report(export, i18n_r(), file, company = ver, logo = logo)
  }
  export_csv <- function(file) {
    m <- isolate(mode())
    con <- file(file, "wb"); on.exit(close(con), add = TRUE); writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
    wblock <- function(title, df) {
      if (is.null(df) || !nrow(df)) return(invisible())
      writeBin(charToRaw(enc2utf8(paste0('"', gsub('"', '""', title), '"\r\n'))), con)
      tmp <- tempfile(fileext = ".csv"); on.exit(unlink(tmp), add = TRUE)
      utils::write.csv(df, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      writeBin(readBin(tmp, "raw", n = file.info(tmp)$size), con); writeBin(charToRaw("\r\n"), con)
    }
    if (m == "mixture") {
      fit <- isolate(state$mix); req(fit)
      mt <- fit$metrics
      st <- data.frame(a = c("R²", tr("Adjusted R²"), tr("Predicted R²"), tr("PRESS"), tr("Residual Std Error")),
                       b = c(num_or_na(mt$R2), num_or_na(mt$Adj_R2), num_or_na(mt$Pred_R2), num_or_na(mt$PRESS), num_or_na(mt$Residual_Stnd_Error)))
      names(st) <- c(tr("Statistic"), tr("Value"))
      wblock(tr("Fit Statistics"), st)
      wblock(tr("Model Selection"), mix_cmp_df(fit))
      eqd <- data.frame(x = fit$equation); names(eqd) <- tr("Model Equation")
      wblock(tr("Model Equation"), eqd)
      wblock(tr("Model Coefficients"), mix_coef_df(fit))
      wblock(tr("ANOVA"), mix_anova_df(fit))
      op <- tryCatch(isolate(mix_opt()), error = function(e) NULL)
      if (!is.null(op)) wblock(tr("Optimum Blend"), op$table)
      trd <- tryCatch(isolate(mix_trace())$data, error = function(e) NULL)
      if (!is.null(trd)) wblock(tr("Trace Plot"), trd)
      wblock(tr("Model data"), fit$data)
    } else {
      r <- isolate(state$tag); req(r)
      wblock(tr("Best Level Combination"), tag_pred_df(r))
      wblock(tr("Response Table (Delta and Rank)"), tag_rt_df(r))
      wblock(tr("Main Effects"), tag_me_df(r))
      wblock(tr("S/N ANOVA"), tag_anova_df(r))
      wblock(tr("S/N Ratios by Run"), tag_sn_df(r))
    }
  }

  list(state = state, mode = mode, has_results = has_results, export_pdf = export_pdf, export_csv = export_csv,
       reactives = list(mix_ternary_plot = mix_ternary_plot, mix_trace = mix_trace, mix_trace_plot = mix_trace_plot,
                        mix_opt = mix_opt, tag_sn_plot = tag_sn_plot, tag_means_plot = tag_means_plot))
}
