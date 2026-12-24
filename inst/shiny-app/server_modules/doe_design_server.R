# DOE Design Server Module
doe_design_server <- function(input, output, session, defaults, i18n, tablang, doe_rv) {



  # Load required libraries
  library(dplyr)
  library(DT)
  library(shinyWidgets)

  # Helper for creating namespaced ids inside this module
  ns <- session$ns
  i18n_r <- reactive({
    i18n
  })

  # Local wrapper for range_badge_input that uses module's ns and i18n_r
  # Calls the global version from utils/general_helpers.R with include_minmax = FALSE
  local_range_badge_input <- function(input_id, label_text, value, min_val, max_val,
                                      step = NA, range_text = NULL, tooltip = NULL,
                                      help_content = NULL, help_title = NULL) {
    range_badge_input(ns, i18n_r, input_id, label_text, value, min_val, max_val,
                      step = step, range_text = range_text, tooltip = tooltip,
                      help_content = help_content, help_title = help_title,
                      include_minmax = FALSE)
  }

  # Helper: translate design description from source code output
  translate_design_description <- function(desc, i18n_fn) {
    if (is.null(desc) || desc == "") return("")
    
    # Parse the description to extract components
    # Examples:
    # "A 3^3 BBD (BOX-BEHNKEN) OPTIMIZATION DESIGN WITH 15 RUNS"
    # "A 3^4 CCC (CENTRAL COMPOSITE) OPTIMIZATION DESIGN WITH 8 STAR POINTS AND 6 CENTER POINTS FOR A TOTAL OF 30 RUNS"
    # "A 2^5 FFD (FULL FACTORIAL) SCREENING DESIGN WITH 32 RUNS"
    # "A 2^(5-2) FRFD (FRACTIONAL FACTORIAL) SCREENING DESIGN WITH 8 RUNS"
    # "A 3^4 TM (TAGUCHI METHOD) SCREENING DESIGN WITH 9 RUNS"
    
    # Extract components using regex
    levels_match <- regmatches(desc, regexpr("[0-9]+\\^", desc))
    factors_match <- regmatches(desc, regexpr("\\^\\([0-9]+-[0-9]+\\)|\\^[0-9]+(-[0-9]+)?", desc))
    runs_match <- regmatches(desc, regexpr("[0-9]+ RUNS", desc))
    
    if (length(levels_match) == 0 || length(runs_match) == 0) return(desc)
    
    levels <- gsub("\\^", "", levels_match)
    factors_str <- gsub("\\^", "", factors_match)
    # The fractional factorial description has no parentheses ("2^5-2")
    if (length(factors_str) == 1 && grepl("^[0-9]+-[0-9]+$", factors_str)) factors_str <- paste0("(", factors_str, ")")
    runs <- gsub(" RUNS", "", runs_match)
    
    # Build levels^factors string (keep parentheses for fractional)
    level_factor_str <- paste0(levels, "^", factors_str)
    
    # Determine design type and key
    design_type <- ""
    design_key <- ""
    if (grepl("BBD|BOX-BEHNKEN", desc)) {
      design_type <- "BBD"
      design_key <- "Box-Behnken"
    } else if (grepl("CCC|CIRCUMSCRIBED", desc)) {
      design_type <- "CCC"
      design_key <- "Circumscribed Central Composite"
    } else if (grepl("CCF|FACE-CENTERED", desc)) {
      design_type <- "CCF"
      design_key <- "Face-Centered Central Composite"
    } else if (grepl("CENTRAL COMPOSITE", desc)) {
      design_type <- "CCD"
      design_key <- "Central Composite"
    } else if (grepl("FRFD|FRACTIONAL FACTORIAL", desc)) {
      design_type <- "FrFD"
      design_key <- "Fractional Factorial"
    } else if (grepl("FFD|FULL FACTORIAL", desc)) {
      design_type <- "FFD"
      design_key <- "Full Factorial"
    } else if (grepl("TM|TAGUCHI", desc)) {
      design_type <- "TM"
      design_key <- "Taguchi Method"
    }
    
    # Determine if optimization or screening
    is_optimization <- grepl("OPTIMIZATION", desc)
    
    # Check for star points (CCD)
    has_star_points <- grepl("STAR POINTS", desc)
    
    # Use full sentence templates with placeholders for proper grammar in each language
    # Template: "{purpose} {design_name} design {level_factor} ({type}) with {runs} runs"
    # Russian: "Оптимизационный дизайн Бокса-Бенкена 3^3 (BBD) с 15 опытами"
    
    if (has_star_points) {
      star_match <- regmatches(desc, regexpr("[0-9]+ STAR POINTS", desc))
      star_num <- gsub(" STAR POINTS", "", star_match)
      center_match <- regmatches(desc, regexpr("[0-9]+ CENTER POINTS", desc))
      center_num <- gsub(" CENTER POINTS", "", center_match)
      
      # Template for CCD with star/center points
      if (is_optimization) {
        template <- i18n_fn$t("Optimization {design} design {lf} ({type}) with {star} star points and {center} center points; {runs} runs total")
      } else {
        template <- i18n_fn$t("Screening {design} design {lf} ({type}) with {star} star points and {center} center points; {runs} runs total")
      }
      
      # Replace placeholders
      result <- template
      result <- gsub("\\{design\\}", i18n_fn$t(design_key), result)
      result <- gsub("\\{lf\\}", level_factor_str, result)
      result <- gsub("\\{type\\}", design_type, result)
      result <- gsub("\\{star\\}", star_num, result)
      result <- gsub("\\{center\\}", center_num, result)
      result <- gsub("\\{runs\\}", runs, result)
      
    } else {
      # Simple template without star/center points
      if (is_optimization) {
        template <- i18n_fn$t("Optimization {design} design {lf} ({type}) with {runs} runs")
      } else {
        template <- i18n_fn$t("Screening {design} design {lf} ({type}) with {runs} runs")
      }
      
      # Replace placeholders
      result <- template
      result <- gsub("\\{design\\}", i18n_fn$t(design_key), result)
      result <- gsub("\\{lf\\}", level_factor_str, result)
      result <- gsub("\\{type\\}", design_type, result)
      result <- gsub("\\{runs\\}", runs, result)
    }
    
    return(result)
  }

  # Helper: translate design matrix name (e.g., "BBD_3sup3" -> "BBD 3³")
  translate_matrix_name <- function(name, i18n_fn) {
    if (is.null(name) || name == "") return("")
    
    # Parse patterns like "BBD_3sup3", "CCC_2sup4", "FFD_2sup5", "FRFD_2sup5-2", "TM_3sup4"
    if (grepl("sup", name)) {
      parts <- strsplit(name, "_")[[1]]
      design_type <- parts[1]
      
      # Extract levels and factors from "3sup3" or "2sup5-2"
      level_factor <- gsub("^[A-Z]+_", "", name)
      if (grepl("-", level_factor)) {
        # Fractional: "2sup5-2" -> "2^(5-2)"
        match <- regmatches(level_factor, regexpr("([0-9]+)sup([0-9]+)-([0-9]+)", level_factor, perl = TRUE))
        if (length(match) > 0) {
          nums <- regmatches(match, gregexpr("[0-9]+", match))[[1]]
          return(paste0(design_type, " ", nums[1], "^(", nums[2], "-", nums[3], ")"))
        }
      } else {
        # Regular: "3sup3" -> "3³"
        match <- regmatches(level_factor, regexpr("([0-9]+)sup([0-9]+)", level_factor, perl = TRUE))
        if (length(match) > 0) {
          nums <- regmatches(match, gregexpr("[0-9]+", match))[[1]]
          # Use Unicode superscript
          superscripts <- c("⁰", "¹", "²", "³", "⁴", "⁵", "⁶", "⁷", "⁸", "⁹")
          sup_str <- paste0(sapply(strsplit(nums[2], "")[[1]], function(d) superscripts[as.numeric(d) + 1]), collapse = "")
          return(paste0(design_type, " ", nums[1], sup_str))
        }
      }
    }
    
    return(name)
  }

  # Extended description translation: mixture / D-optimal base descriptions and the "; ..." segments appended by
  # doe_augment() (fold-over, axial, centre points), doe_htc_order() (whole plots) and doe_doptimal() (D-efficiency).
  translate_design_description_base <- translate_design_description
  fill_tpl <- function(tpl, vals) { for (nm in names(vals)) tpl <- gsub(paste0("{", nm, "}"), vals[[nm]], tpl, fixed = TRUE); tpl }
  rx1 <- function(pattern, x) { m <- regmatches(x, regexec(pattern, x)); if (length(m[[1]])) m[[1]] else character(0) }
  translate_design_description <- function(desc, i18n_fn) {
    if (is.null(desc) || !nzchar(desc)) return("")
    segs <- strsplit(desc, "; ", fixed = TRUE)[[1]]
    first <- segs[1]
    base <- if (grepl("MIXTURE DESIGN", first)) {
      q <- rx1("FOR ([0-9]+) COMPONENTS", first)[2]; runs <- rx1("WITH ([0-9]+) RUNS", first)[2]
      out <- if (grepl("SIMPLEX-LATTICE", first)) {
        lat <- rx1("\\{([0-9]+,[0-9]+)\\}", first)[2]
        fill_tpl(i18n_fn$t("Mixture design: simplex-lattice {lat} for {q} components with {runs} runs"), list(lat = paste0("{", lat, "}"), q = q, runs = runs))
      } else if (grepl("SIMPLEX-CENTROID", first)) {
        fill_tpl(i18n_fn$t("Mixture design: simplex-centroid for {q} components with {runs} runs"), list(q = q, runs = runs))
      } else fill_tpl(i18n_fn$t("Mixture design: extreme vertices for {q} components with {runs} runs"), list(q = q, runs = runs))
      if (grepl("L-PSEUDOCOMPONENTS", first)) out <- paste0(out, " (", i18n_fn$t("L-pseudocomponents"), ")")
      if (grepl("AXIAL AND CENTROID", first)) out <- paste0(out, ", ", i18n_fn$t("with axial and centroid check points"))
      else if (grepl("AXIAL CHECK", first)) out <- paste0(out, ", ", i18n_fn$t("with axial check points"))
      else if (grepl("CENTROID CHECK", first)) out <- paste0(out, ", ", i18n_fn$t("with a centroid check point"))
      out
    } else if (grepl("D-OPTIMAL", first)) {
      m <- rx1("FOR ([0-9]+) FACTORS \\(([A-Z]+) MODEL, ([0-9]+) PARAMETERS\\) WITH ([0-9]+) RUNS SELECTED FROM ([0-9]+) CANDIDATE", first)
      if (length(m) == 6) {
        mdl <- switch(tolower(m[3]), linear = i18n_fn$t("linear"), interaction = i18n_fn$t("interaction"), quadratic = i18n_fn$t("quadratic"), tolower(m[3]))
        out <- fill_tpl(i18n_fn$t("D-optimal design for {k} factors with {runs} runs selected from {cand} candidate points; model: {model} ({p} parameters)"),
                        list(k = m[2], runs = m[5], cand = m[6], model = mdl, p = m[4]))
        if (grepl("UNDER CONSTRAINTS", first)) out <- paste0(out, " (", i18n_fn$t("constrained region"), ")")
        out
      } else first
    } else if (grepl("^A DESIGN WITH [0-9]+ RUNS$", first)) {
      fill_tpl(i18n_fn$t("Design with {runs} runs"), list(runs = rx1("([0-9]+) RUNS", first)[2]))
    } else translate_design_description_base(first, i18n_fn)
    rest <- vapply(segs[-1], function(sg) {
      if (grepl("^D-EFFICIENCY", sg)) return(fill_tpl(i18n_fn$t("D-efficiency {x}%"), list(x = rx1("([0-9.]+)%", sg)[2])))
      if (grepl("^CATEGORICAL FACTOR", sg)) { m <- rx1("^CATEGORICAL FACTOR ([A-Z]) \\((.*)\\) WITH LEVELS: (.*)$", sg)
        return(if (length(m) == 4) fill_tpl(i18n_fn$t("categorical factor {f} ({name}) with levels: {levels}"), list(f = m[2], name = m[3], levels = m[4])) else sg) }
      if (grepl("^TOTAL OF", sg)) { m <- rx1("TOTAL OF ([0-9]+) RUNS IN ([0-9]+) BLOCKS", sg)
        return(if (length(m) == 3) fill_tpl(i18n_fn$t("total of {n} runs in {b} blocks"), list(n = m[2], b = m[3])) else sg) }
      if (grepl("WHOLE PLOTS", sg)) { m <- rx1("INTO ([0-9]+) WHOLE PLOTS FOR HARD-TO-CHANGE FACTOR\\(S\\) (.*)$", sg)
        return(if (length(m) == 3) fill_tpl(i18n_fn$t("runs ordered into {w} whole plots for hard-to-change factor(s) {f}"), list(w = m[2], f = m[3])) else sg) }
      if (grepl("FOLD-OVER", sg)) {
        m <- rx1("\\(([0-9]+) RUNS ADDED IN BLOCK ([0-9]+)\\)", sg)
        f <- rx1("FOLD-OVER ON FACTOR ([A-Z])", sg)
        out <- if (length(f) == 2) fill_tpl(i18n_fn$t("augmented by a fold-over on factor {f} ({n} runs added in block {b})"), list(f = f[2], n = m[2], b = m[3]))
               else fill_tpl(i18n_fn$t("augmented by a full fold-over ({n} runs added in block {b})"), list(n = m[2], b = m[3]))
        cp <- rx1("AND ([0-9]+) CENTER POINTS", sg)
        if (length(cp) == 2) out <- paste0(out, ", ", fill_tpl(i18n_fn$t("{c} center points included"), list(c = cp[2])))
        return(out)
      }
      if (grepl("AXIAL \\(STAR\\) POINTS", sg)) { m <- rx1("WITH ([0-9]+) AXIAL \\(STAR\\) POINTS \\(ALPHA = ([0-9.]+)\\) AND ([0-9]+) CENTER POINTS .*\\(BLOCK ([0-9]+)\\)", sg)
        return(if (length(m) == 5) fill_tpl(i18n_fn$t("augmented with {k} axial points (alpha = {a}) and {c} center points into a central composite design (block {b})"),
                                            list(k = m[2], a = m[3], c = m[4], b = m[5])) else sg) }
      if (grepl("AUGMENTED WITH [0-9]+ CENTER POINTS", sg)) { m <- rx1("WITH ([0-9]+) CENTER POINTS \\(BLOCK ([0-9]+)\\)", sg)
        return(if (length(m) == 3) fill_tpl(i18n_fn$t("augmented with {c} center points (block {b})"), list(c = m[2], b = m[3])) else sg) }
      sg
    }, character(1), USE.NAMES = FALSE)
    paste(c(base, rest), collapse = "; ")
  }

  # Extended matrix-name translation (mixture, D-optimal, augmented and HTC-ordered designs)
  translate_matrix_name_base <- translate_matrix_name
  translate_matrix_name <- function(name, i18n_fn) {
    if (is.null(name) || !nzchar(name)) return("")
    if (grepl("_HTC$", name)) return(paste0(translate_matrix_name(sub("_HTC$", "", name), i18n_fn), " (", i18n_fn$t("HTC order"), ")"))
    if (grepl("_foldover$", name)) return(paste0(translate_matrix_name(sub("_foldover$", "", name), i18n_fn), " + ", i18n_fn$t("fold-over")))
    if (grepl("_plus_[0-9]+cp$", name)) {
      n <- rx1("_plus_([0-9]+)cp$", name)[2]
      return(paste0(translate_matrix_name(sub("_plus_[0-9]+cp$", "", name), i18n_fn), " + ", n, " ", i18n_fn$t("center points")))
    }
    if (grepl("^CCD_from_", name)) return(paste0("CCD (", i18n_fn$t("augmented from"), " ", translate_matrix_name(sub("^CCD_from_", "", name), i18n_fn), ")"))
    m <- rx1("^Mixture_SLD_([0-9]+)_([0-9]+)$", name)
    if (length(m) == 3) return(paste0(i18n_fn$t("Mixture"), " {", m[2], ",", m[3], "} ", i18n_fn$t("simplex-lattice")))
    m <- rx1("^Mixture_SCD_([0-9]+)$", name)
    if (length(m) == 2) return(paste0(i18n_fn$t("Mixture"), " ", i18n_fn$t("simplex-centroid"), " (", m[2], ")"))
    m <- rx1("^Mixture_XVD_([0-9]+)$", name)
    if (length(m) == 2) return(paste0(i18n_fn$t("Mixture"), " ", i18n_fn$t("extreme vertices"), " (", m[2], ")"))
    m <- rx1("^Doptimal_([a-z]+)_([0-9]+)fac_([0-9]+)runs$", name)
    if (length(m) == 4) return(paste0(i18n_fn$t("D-optimal"), " (", i18n_fn$t(m[2]), ", ", m[4], " ", i18n_fn$t("runs"), ")"))
    translate_matrix_name_base(name, i18n_fn)
  }

  # Point types of mixture designs and extra design columns, localised for display/export
  translate_point_type <- function(x, i18n_fn) {
    out <- as.character(x)
    for (k in c("Vertex", "Edge midpoint", "Overall centroid", "Axial check")) out[out == k] <- i18n_fn$t(k)
    bl <- grepl("^[0-9]+-component blend$", out)
    if (any(bl)) out[bl] <- vapply(sub("-component blend$", "", out[bl]), function(n) fill_tpl(i18n_fn$t("{n}-component blend"), list(n = n)), character(1))
    out
  }
  localise_design_df <- function(df, i18n_fn) {
    if ("Point_Type" %in% names(df)) df$Point_Type <- translate_point_type(df$Point_Type, i18n_fn)
    col_names <- names(df)
    col_names <- gsub("Standard_Order", i18n_fn$t("Standard Order"), col_names, fixed = TRUE)
    col_names[col_names == "Point_Type"] <- i18n_fn$t("Point Type")
    col_names[col_names == "Whole_Plot"] <- i18n_fn$t("Whole Plot")
    col_names[col_names == "Run_Order"] <- i18n_fn$t("Run Order")
    col_names[col_names == "Block"] <- i18n_fn$t("Block")
    col_names <- gsub("^[A-Z]_", "", col_names)                 # drop A_/B_/... prefixes from uncoded factors
    names(df) <- col_names
    df
  }

  output$doe_design_HELP <- renderUI({
    create_help_modal(i18n_r, "doe_design_help_en")
  })

  # Accordion expand/collapse all button
  output$accordion_toggle_btn <- renderUI({
    create_accordion_toggle_btn(ns, i18n_r, "param_accordion")
  })

  # Note: %||% operator and generate_filename_with_timestamp are now defined
  # in utils/general_helpers.R and available globally

  # Function to get design requirements and validation
  get_design_requirements <- function(design_type, n_factors, design_specific = NULL) {
    switch(design_type,
      "bbd" = {
        if (n_factors < 3 || n_factors > 4) {
          list(
            valid = FALSE,
            error = i18n$t("Box-Behnken Design requires 3-4 factors only!")
          )
        } else {
          list(
            valid = TRUE,
            info = i18n$t("BBD designs include 3 center points by default. Additional center points can be added.")
          )
        }
      },
      "ccd" = {
        if (n_factors < 2 || n_factors > 4) {
          list(
            valid = FALSE,
            error = i18n$t("Central Composite Design requires 2-4 factors only!")
          )
        } else {
          recommended_cpts <- if (n_factors == 2) 4 else 6
          star_points <- 2 * n_factors
          list(
            valid = TRUE,
            info = sprintf(i18n$t("CCD includes star points automatically. Recommended center points: %d"), recommended_cpts)
          )
        }
      },
      "ffd" = {
        # Get the levels from design_specific if available
        levels <- if (!is.null(design_specific$levels)) design_specific$levels else 2

        # Validate levels
        if (levels < 2 || levels > 3) {
          list(
            valid = FALSE,
            error = i18n$t("Only 2- and 3-level FFDs are available at present!")
          )
        } else if (levels == 3) {
          # 3-level FFD: only 2-3 factors allowed
          if (n_factors < 2 || n_factors > 3) {
            list(
              valid = FALSE,
              error = i18n$t("Only FFDs for 2 to 3 factors are available for 3-level FFD!")
            )
          } else {
            list(
              valid = TRUE,
              info = i18n$t("Note that 3-level FFD designs must contain 3 center points by default! Only ADDITIONAL center points are provided in 'cpts'.")
            )
          }
        } else {
          # 2-level FFD: 2-5 factors allowed
          if (n_factors < 2 || n_factors > 5) {
            list(
              valid = FALSE,
              error = i18n$t("Only FFDs for 2 to 5 factors are available for 2-level FFD!")
            )
          } else {
            list(
              valid = TRUE,
              info = i18n$t("2-level FFD designs do not include default center points.")
            )
          }
        }
      },
      "frfd" = {
        if (n_factors < 3 || n_factors > 5) {
          list(
            valid = FALSE,
            error = i18n$t("Fractional Factorial Design requires 3-5 factors!")
          )
        } else {
          p_required <- if (n_factors %in% 2:4) 1 else "1-2"

          # Check if custom aliasing is selected
          info_msg <- sprintf(i18n$t("Fraction (p) must be %s for %d factors."), p_required, n_factors)

          if (isTRUE(design_specific$aliasing_mode == "custom")) {
            info_msg <- paste0(info_msg, i18n$t(" Custom aliasing patterns will be used if provided."))
          }

          list(
            valid = TRUE,
            info = info_msg
          )
        }
      },
      "tm" = {
        if (n_factors < 3 || n_factors > 5) {
          list(
            valid = FALSE,
            error = i18n$t("Taguchi Method requires 3-5 factors!")
          )
        } else if (design_specific$levels < 2 | design_specific$levels > 4) {
          list(
            valid = FALSE,
            error = i18n$t("For Taguchi designs, 2-4 factor 'levels' are currently supported!")
          )
        } else {
          list(
            valid = TRUE,
            info = i18n$t("Taguchi designs do not support additional center points.")
          )
        }
      },
      "mixture" = {
        if (n_factors < 2 || n_factors > 6) {
          list(valid = FALSE, error = i18n$t("Mixture designs require 2-6 components!"))
        } else {
          lows <- vapply(seq_len(n_factors), function(i) suppressWarnings(as.numeric(input[[paste0("mix_lower_", i)]] %||% 0)), numeric(1))
          if (any(is.na(lows))) lows[is.na(lows)] <- 0
          if (sum(lows) >= 1) {
            list(valid = TRUE, warning = i18n$t("The lower bounds sum to 1 or more: no feasible mixture region!"))
          } else {
            list(valid = TRUE, info = i18n$t("Component proportions sum to 1. Lower bounds are handled with L-pseudocomponents; upper bounds that cut the simplex switch to an extreme-vertices design."))
          }
        }
      },
      "doptimal" = {
        if (n_factors < 2 || n_factors > 6) {
          list(valid = FALSE, error = i18n$t("D-optimal designs are available for 2-6 factors here!"))
        } else {
          p <- dopt_n_params(n_factors, input$dopt_model %||% "quadratic")
          msg <- gsub("{p}", p, i18n$t("The selected model has {p} parameters: at least {p} runs are needed, about {p5} are recommended."), fixed = TRUE)
          msg <- gsub("{p5}", p + 5, msg, fixed = TRUE)
          list(valid = TRUE, info = msg)
        }
      },
      list(valid = TRUE, info = NULL, warning = NULL, error = NULL)
    )
  }

  # Number of parameters of the D-optimal model (intercept + terms) and the default number of runs
  dopt_n_params <- function(k, model) {
    k <- suppressWarnings(as.integer(k %||% 2)); if (is.na(k)) k <- 2L
    switch(model %||% "quadratic", linear = 1 + k, interaction = 1 + k + k * (k - 1) / 2, 1 + 2 * k + k * (k - 1) / 2)
  }
  dopt_default_runs <- function() dopt_n_params(isolate(input$factors) %||% 2, isolate(input$dopt_model) %||% "quadratic") + 5

  # Factor-name choices (value = factor index) for the D-optimal constraint builder and the HTC selector
  dopt_factor_choices <- function(k) {
    k <- suppressWarnings(as.integer(k %||% 2)); if (is.na(k) || k < 1) k <- 2L
    fn <- vapply(seq_len(k), function(i) {
      v <- input[[paste0("factor_name_", i)]]
      if (is.null(v) || !nzchar(trimws(v))) paste0(if (identical(input$design_type, "mixture")) "Component" else "Factor", i) else v
    }, character(1))
    setNames(as.character(seq_len(k)), fn)
  }
  # Keep the constraint-builder / HTC choices in step with the factor names typed by the user
  observe({
    req(input$design_type, input$factors)
    fch <- dopt_factor_choices(input$factors)
    if (identical(input$design_type, "doptimal")) {
      updateSelectInput(session, "dopt_con_x", choices = fch, selected = isolate(input$dopt_con_x) %||% "1")
      updateSelectInput(session, "dopt_con_y", choices = fch, selected = isolate(input$dopt_con_y) %||% "2")
    }
    if (!identical(input$design_type, "mixture")) {
      updateSelectInput(session, "htc_factors", choices = fch, selected = intersect(isolate(input$htc_factors), fch))
    }
  })
  # Update the suggested number of D-optimal runs when the model or the number of factors changes
  observeEvent(list(input$dopt_model, input$factors), {
    if (identical(input$design_type, "doptimal")) updateNumericInput(session, "dopt_runs", value = dopt_default_runs())
  }, ignoreInit = TRUE)

  # Hard-to-change factor ordering (not for mixture designs)
  output$htc_ui <- renderUI({
    req(input$design_type)
    if (identical(input$design_type, "mixture")) return(NULL)
    fch <- isolate(dopt_factor_choices(input$factors))
    tagList(
      tags$span(
        checkboxInput(ns("htc_enable"), i18n_r()$t("Order runs for hard-to-change factors"), value = isTRUE(isolate(input$htc_enable))),
        title = i18n_r()$t("Group runs that share the level of a hard-to-change factor (e.g. temperature) into consecutive whole plots. Whole plots and the runs inside them are randomised.")),
      conditionalPanel(
        condition = "input.htc_enable",
        ns = ns,
        fluidRow(
          column(7, selectInput(ns("htc_factors"), i18n_r()$t("Hard-to-change factor(s)"), choices = fch,
                                selected = isolate(input$htc_factors) %||% "1", multiple = TRUE)),
          column(5, numericInput(ns("htc_max_wp"),
            tags$span(i18n_r()$t("Max. runs per whole plot"),
              input_help(i18n_r()$t("Optional: split large groups so that the hard-to-change factor is reset after at most this many runs. 0 = one whole plot per level."),
                         title = i18n_r()$t("Max. runs per whole plot"), buttonLabel = i18n_r()$t("OK"))),
            value = isolate(input$htc_max_wp) %||% 0, min = 0, step = 1))
        ),
        div(class = "alert alert-warning", style = "padding: 6px 10px; font-size: 12px;",
          icon("exclamation-triangle"), " ",
          i18n_r()$t("Restricted randomisation makes this a split-plot experiment: effects of hard-to-change factors have larger (whole-plot) error. The app does not provide a REML split-plot analysis, so treat their p-values with caution."))
      )
    )
  })

  # Reactive values for storing results
  design_results <- reactiveValues(
    full_design_result = NULL, # Stores the complete output from doe_* functions
    design_data = NULL, # Stores the data.frame for display
    design_description = NULL, # YENİ
    design_matrix_name = NULL, # YENİ
    confounding_pattern = NULL, # YENİ (sadece frfd için)
    design_type = NULL,
    factors = NULL,
    factor_names = NULL,
    factor_limits = NULL,
    cpts = NULL, # centre points the design was generated with (NA for Taguchi)
    randomize = NULL,
    htc_note = NULL, # split-plot note when runs were ordered for hard-to-change factors
    augmented = FALSE
  )

  # Observer to enable/disable Save Design button based on results availability
  observe({
    if (!is.null(design_results$full_design_result)) {
      shinyjs::enable("save_design")
    } else {
      shinyjs::disable("save_design")
    }
  })

  # -- Settings modal integration ---------------------------------------------
  observeEvent(input$open_settings, {
    showModal(doe_design_settings_modal_ui(ns("settings_modal"), i18n))
  })

  output$design_type_ui <- renderUI({
    radioButtons(ns("design_type"),
      tags$span(i18n_r()$t("Select Design Type"),
        input_help(i18n_r()$t("Choose the type of experimental design to generate. Box-Behnken and Central Composite are response surface designs. Full and Fractional Factorial are screening designs. Taguchi uses orthogonal arrays for robust design. Mixture designs are for blends whose proportions sum to 1 (e.g. co-solvent mixtures). D-optimal designs pick the most informative runs for a chosen model, also inside constrained regions."),
                   title = i18n_r()$t("Design Type"), buttonLabel = i18n_r()$t("OK"))),
      choiceNames = list(
        i18n_r()$t("Box-Behnken Design (BBD)"),
        i18n_r()$t("Central Composite Design (CCD)"),
        i18n_r()$t("Full Factorial Design (FFD)"),
        i18n_r()$t("Fractional Factorial Design (FrFD)"),
        i18n_r()$t("Taguchi Method (TM)"),
        i18n_r()$t("Mixture Design (simplex)"),
        i18n_r()$t("D-optimal Design")
      ),
      choiceValues = c("bbd", "ccd", "ffd", "frfd", "tm", "mixture", "doptimal"),
      selected = isolate(input$design_type) %||% defaults$design_type
    )
  })

  output$randomize_ui <- renderUI({
    tags$span(
      checkboxInput(ns("randomize"), i18n_r()$t("Randomize Run Order"),
                    value = isolate(input$randomize) %||% defaults$randomize),
      title = i18n_r()$t("Randomize the order of experimental runs. Highly recommended to reduce the effect of systematic errors and time-dependent variability.")
    )
  })

  # Number of factors input with dynamic range based on design type
  output$factors_input <- renderUI({
    design_type <- input$design_type %||% defaults$design_type %||% "bbd"
    
    # Determine min/max factors based on design type
    # BBD: 3-4, CCD: 2-4, FFD: 2-5 (or 2-3 for 3-level), FrFD: 2-5, TM: 3-5
    factor_range <- switch(design_type,
      "bbd" = c(3, 4),
      "ccd" = c(2, 4),
      "ffd" = c(2, 5),  # Will be 2-3 for 3-level, but we show max range
      "frfd" = c(3, 5),
      "tm" = c(3, 5),
      "mixture" = c(2, 6),
      "doptimal" = c(2, 6),
      c(2, 5)  # default
    )
    
    cur_val <- if (is.null(input$factors)) defaults$factors else input$factors
    
    if (identical(design_type, "mixture")) {
      return(local_range_badge_input("factors", i18n_r()$t("Number of Components"),
        value = cur_val, min_val = factor_range[1], max_val = factor_range[2],
        help_content = i18n_r()$t("Number of mixture components (e.g. solvents in a co-solvent blend). Their proportions always sum to 1."),
        help_title = i18n_r()$t("Number of Components")))
    }
    local_range_badge_input("factors", i18n_r()$t("Number of Factors"),
      value = cur_val, min_val = factor_range[1], max_val = factor_range[2],
      help_content = i18n_r()$t("Number of independent variables (factors) in the experimental design. The valid range depends on the selected design type."),
      help_title = i18n_r()$t("Number of Factors")
    )
  })

  # Value that Reset / loaded settings want in the centre-points input. The
  # input is rebuilt when the design type changes, after their update message.
  pending_cpts <- NULL
  observeEvent(input$cpts, { pending_cpts <<- NULL }, ignoreInit = TRUE)

  # Center points input (conditional for Taguchi Method)
  output$center_points_input <- renderUI({
    req(input$design_type)
    # Touch tm_levels to re-render badge when value changes
    input$tm_levels

    # For Taguchi: show Levels input on same row as factors (no center points)
    if (input$design_type == "tm") {
      return(local_range_badge_input("tm_levels", i18n_r()$t("Levels"), value = input$tm_levels %||% 3, min_val = 2, max_val = 4,
        help_content = i18n_r()$t("Number of levels per factor in the Taguchi orthogonal array. More levels capture more complex factor effects but require more runs."),
        help_title = i18n_r()$t("Levels")))
    }
    # Mixture: lattice degree in this slot (centre points do not apply)
    if (input$design_type == "mixture") {
      input$mix_degree
      return(local_range_badge_input("mix_degree", i18n_r()$t("Lattice Degree"), value = isolate(input$mix_degree) %||% 2, min_val = 1, max_val = 4,
        help_content = i18n_r()$t("Simplex-lattice degree m: proportions take the values 0, 1/m, ..., 1. Degree 2 supports a quadratic Scheffe model, degree 3 a cubic one. For simplex-centroid designs it limits the blends to at most m components (plus the overall centroid)."),
        help_title = i18n_r()$t("Lattice Degree")))
    }
    # D-optimal: number of runs in this slot
    if (input$design_type == "doptimal") {
      return(numericInput(ns("dopt_runs"),
        tags$span(i18n_r()$t("Number of Runs"),
          input_help(i18n_r()$t("Number of experimental runs to select. It must be at least the number of model parameters; about 5 more runs give degrees of freedom for lack-of-fit and error."),
                     title = i18n_r()$t("Number of Runs"), buttonLabel = i18n_r()$t("OK"))),
        value = isolate(input$dopt_runs) %||% dopt_default_runs(), min = 2, step = 1))
    }

    numericInput(ns("cpts"),
      tags$span(i18n_r()$t("Center Points"),
        input_help(i18n_r()$t("Number of extra center point runs to add to the design. Center points help detect curvature and estimate pure error. Three-level designs already include 3 center points by default."),
                   title = i18n_r()$t("Center Points"), buttonLabel = i18n_r()$t("OK"))),
      value = pending_cpts %||% isolate(input$cpts) %||% defaults$cpts %||% 0, min = 0)
  })

  # Design requirements and validation
  output$design_requirements <- renderUI({
    req(input$design_type, input$factors)

    design_type <- input$design_type
    n_factors <- input$factors
    design_specific <- get_design_specific_params(input)

    requirements <- get_design_requirements(design_type, n_factors, design_specific)

    if (!requirements$valid && !is.null(requirements$error)) {
      div(
        class = "alert alert-danger",
        icon("exclamation-triangle"),
        strong(i18n$t("Invalid Configuration:")),
        br(),
        requirements$error
      )
    } else if (!is.null(requirements$warning)) {
      div(
        class = "alert alert-warning",
        icon("exclamation-triangle"),
        strong(i18n$t("Requirements:")),
        br(),
        requirements$warning
      )
    } else if (!is.null(requirements$info)) {
      div(
        class = "alert alert-info",
        icon("info-circle"),
        strong(i18n$t("Information:")),
        br(),
        requirements$info
      )
    }
  })

  # Dynamic UI for factor inputs
  output$factor_inputs <- renderUI({
    req(input$factors, input$design_type)

    n_factors <- input$factors
    design_type <- input$design_type
    # Only the level inputs can change the validity of the factor count; everything else is read isolated so that
    # typing a bound / constraint / run count does not rebuild (and defocus) the factor inputs.
    input$ffd_levels; input$tm_levels
    design_specific <- isolate(get_design_specific_params(input))

    # Validate factor count for design type
    requirements <- isolate(get_design_requirements(design_type, n_factors, design_specific))
    if (!requirements$valid) {
      return(NULL)
    }

    # Mixture components: name + lower/upper proportion bounds
    if (design_type == "mixture") {
      mix_ui <- lapply(1:n_factors, function(i) {
        comp_label <- gsub("{n}", i, i18n_r()$t("Component {n} Name"), fixed = TRUE)
        name_label <- if (i == 1) tags$span(comp_label,
          input_help(i18n_r()$t("A descriptive name for this mixture component (e.g. Ethanol, Water)."),
                     title = i18n_r()$t("Component Name"), buttonLabel = i18n_r()$t("OK"))) else comp_label
        low_label <- if (i == 1) tags$span(i18n_r()$t("Lower Bound"),
          input_help(i18n_r()$t("Minimum proportion (0-1) of this component in every blend. The lower bounds must sum to less than 1."),
                     title = i18n_r()$t("Lower Bound"), buttonLabel = i18n_r()$t("OK"))) else i18n_r()$t("Lower Bound")
        up_label <- if (i == 1) tags$span(i18n_r()$t("Upper Bound"),
          input_help(i18n_r()$t("Maximum proportion (0-1) of this component. Leave at 1 for no upper limit."),
                     title = i18n_r()$t("Upper Bound"), buttonLabel = i18n_r()$t("OK"))) else i18n_r()$t("Upper Bound")
        fluidRow(
          column(4, textInput(ns(paste0("factor_name_", i)), name_label,
                              value = isolate(input[[paste0("factor_name_", i)]]) %||% paste0("Component", i))),
          column(4, numericInput(ns(paste0("mix_lower_", i)), low_label,
                                 value = isolate(input[[paste0("mix_lower_", i)]]) %||% 0, min = 0, max = 1, step = 0.05)),
          column(4, numericInput(ns(paste0("mix_upper_", i)), up_label,
                                 value = isolate(input[[paste0("mix_upper_", i)]]) %||% 1, min = 0, max = 1, step = 0.05))
        )
      })
      return(do.call(tagList, mix_ui))
    }

    factor_ui <- lapply(1:n_factors, function(i) {
      # Use template for factor name label: "Factor {n} Name"
      factor_label <- gsub("\\{n\\}", i, i18n_r()$t("Factor {n} Name"))
      
      # Add help icons only to the first factor row
      name_label <- if (i == 1) {
        tags$span(factor_label,
          input_help(i18n_r()$t("A descriptive name for this factor (e.g. Pressure, Temperature, Time). Used in design matrix column headers and analysis outputs."),
                     title = i18n_r()$t("Factor Name"), buttonLabel = i18n_r()$t("OK")))
      } else factor_label
      
      min_label <- if (i == 1) {
        tags$span(i18n_r()$t("Min"),
          input_help(i18n_r()$t("The minimum (low) level of this factor in the experimental design. For CCD designs, star points may extend beyond this range."),
                     title = i18n_r()$t("Min"), buttonLabel = i18n_r()$t("OK")))
      } else i18n_r()$t("Min")
      
      max_label <- if (i == 1) {
        tags$span(i18n_r()$t("Max"),
          input_help(i18n_r()$t("The maximum (high) level of this factor in the experimental design. For CCD designs, star points may extend beyond this range."),
                     title = i18n_r()$t("Max"), buttonLabel = i18n_r()$t("OK")))
      } else i18n_r()$t("Max")
      
      # Full factorial and D-optimal designs: a factor may be categorical (named levels instead of a numeric range)
      if (design_type %in% c("ffd", "doptimal")) {
        cat_id <- paste0("factor_cat_", i)
        cat_cond <- paste0("input.", cat_id)
        cat_label <- if (i == 1) tags$span(i18n_r()$t("Categorical"),
          input_help(i18n_r()$t("Tick for a qualitative factor such as co-solvent type or raw-material origin, and enter its level names separated by commas. Full factorial designs need as many names as design levels (2 or 3); D-optimal designs support two-level categorical factors. Centre points of 2-level designs are split between the two levels."),
                     title = i18n_r()$t("Categorical"), buttonLabel = i18n_r()$t("OK"))) else i18n_r()$t("Categorical")
        return(tagList(
          fluidRow(
            column(4, textInput(ns(paste0("factor_name_", i)), name_label,
              value = isolate(input[[paste0("factor_name_", i)]]) %||% paste0("Factor", i))),
            conditionalPanel(condition = paste0("!", cat_cond), ns = ns,
              column(4, numericInput(ns(paste0("factor_min_", i)), min_label,
                value = isolate(input[[paste0("factor_min_", i)]]) %||% (if (i == 1) 100 else if (i == 2) 35 else if (i == 3) 2 else 0))),
              column(4, numericInput(ns(paste0("factor_max_", i)), max_label,
                value = isolate(input[[paste0("factor_max_", i)]]) %||% (if (i == 1) 300 else if (i == 2) 65 else if (i == 3) 4 else 10)))),
            conditionalPanel(condition = cat_cond, ns = ns,
              column(8, textInput(ns(paste0("factor_levels_", i)), i18n_r()$t("Level names (comma-separated)"),
                value = isolate(input[[paste0("factor_levels_", i)]]) %||% "",
                placeholder = i18n_r()$t("e.g. Ethanol, Water"))))
          ),
          div(style = "margin-top: -12px; margin-bottom: 4px;",
            checkboxInput(ns(cat_id), cat_label, value = isTRUE(isolate(input[[cat_id]]))))
        ))
      }

      row <- fluidRow(
        column(if (design_type == "ccd") 4 else 4, textInput(ns(paste0("factor_name_", i)),
          name_label,
          value = isolate(input[[paste0("factor_name_", i)]]) %||% paste0("Factor", i)
        )),
        column(if (design_type == "ccd") 3 else 4, numericInput(ns(paste0("factor_min_", i)),
          min_label,
          value = isolate(input[[paste0("factor_min_", i)]]) %||% (if (i == 1) 100 else if (i == 2) 35 else if (i == 3) 2 else 0)
        )),
        column(if (design_type == "ccd") 3 else 4, numericInput(ns(paste0("factor_max_", i)),
          max_label,
          value = isolate(input[[paste0("factor_max_", i)]]) %||% (if (i == 1) 300 else if (i == 2) 65 else if (i == 3) 4 else 10)
        )),
        if (design_type == "ccd") {
          column(2, 
            tags$label("\u00A0", style = "display: block; margin-bottom: 5px;"),
            tags$div(
              title = i18n_r()$t("Constrain star points within factor range"),
              style = "margin-top: 2px;",
              checkboxInput(ns(paste0("hard_limit_", i)),
                i18n_r()$t("Hard"),
                value = isTRUE(isolate(input[[paste0("hard_limit_", i)]]))
              )
            )
          )
        }
      )
      row
    })

    do.call(tagList, factor_ui)
  })

  # Render CCD design type selectInput (server-side for i18n)
  output$ccd_design_ui <- renderUI({
    selectInput(ns("ccd_design"),
      tags$span(i18n_r()$t("CCD Type"),
        input_help(i18n_r()$t("Circumscribed (CCC) places star points outside the factor range at a distance of \u00B11.414, creating 5 levels. Face-Centered (CCF) places star points at the factor faces (\u00B11.0), creating 3 levels."),
                   title = i18n_r()$t("CCD Type"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(c("CCC", "CCF"), c(i18n_r()$t("Circumscribed (CCC)"), i18n_r()$t("Face-Centered (CCF)"))),
      selected = input$ccd_design %||% "CCC"
    )
  })

  # Render FRFD aliasing selectInput (server-side for i18n)
  output$frfd_aliasing_ui <- renderUI({
    selectInput(ns("frfd_aliasing"),
      tags$span(i18n_r()$t("Aliasing"),
        input_help(i18n_r()$t("Aliasing pattern for the fractional factorial design. Default uses the standard generator. Custom allows you to specify your own aliasing structure."),
                   title = i18n_r()$t("Aliasing"), buttonLabel = i18n_r()$t("OK"))),
      choices = setNames(c("default", "custom"), c(i18n_r()$t("Default"), i18n_r()$t("Custom"))),
      selected = input$frfd_aliasing %||% "default"
    )
  })

  # Dynamic UI for design-specific parameters
  output$design_specific_params <- renderUI({
    req(input$design_type, input$factors)
    # Touch level/fraction inputs to re-render badges when values change
    input$ffd_levels
    input$frfd_p

    n_factors <- input$factors

    switch(input$design_type,
      "ccd" = {
        # CCD automatically sets levels based on design type
        ccd_type <- input$ccd_design
        if (!is.null(ccd_type)) {
          auto_levels <- if (ccd_type == "CCC") 5 else 3
          ccd_description <- if (ccd_type == "CCC") {
            i18n$t("Star points extend beyond factor range (±1.414)")
          } else {
            i18n$t("Star points are at factor faces (±1.0)")
          }

          fluidRow(
            column(6, uiOutput(ns("ccd_design_ui"))),
            column(6, div(
              style = "margin-top: 25px;",
              strong(i18n$t("Levels")), paste0(auto_levels, " (", i18n$t("auto-set"), ")"),
              br(),
              em(style = "font-size: 0.9em; color: #666;", ccd_description)
            ))
          )
        } else {
          fluidRow(
            column(6, uiOutput(ns("ccd_design_ui"))),
            column(6, div(
              style = "margin-top: 25px;",
              strong(i18n$t("Levels")), paste0("5 (", i18n$t("auto-set"), ")"),
              br(),
              em(style = "font-size: 0.9em; color: #666;", i18n$t("Star points extend beyond factor range (±1.414)"))
            ))
          )
        }
      },
      "ffd" = fluidRow(
        column(6, local_range_badge_input("ffd_levels", i18n_r()$t("Levels"), value = input$ffd_levels %||% 3, min_val = 2, max_val = 3,
          help_content = i18n_r()$t("Number of levels per factor. 2 levels test linear effects only. 3 levels can detect curvature (quadratic effects)."),
          help_title = i18n_r()$t("Levels")))
      ),
      "frfd" = {
        # Validate p value based on factors
        max_p <- if (n_factors == 5) 2 else 1
        current_p <- input$frfd_p
        if (!is.null(current_p) && current_p > max_p) {
          current_p <- max_p
        }

        tagList(
          fluidRow(
            column(6, local_range_badge_input("frfd_p", i18n_r()$t("Fraction (p)"),
              value = current_p %||% 1, min_val = 1, max_val = max_p,
              help_content = i18n_r()$t("Fractionation level. A 2^(k-p) design uses 1/2^p of the full factorial runs. Higher p = fewer runs but more aliased (confounded) effects."),
              help_title = i18n_r()$t("Fraction (p)"))),
            column(6, uiOutput(ns("frfd_aliasing_ui")))
          ),
          # Custom aliasing input (conditional)
          conditionalPanel(
            condition = "input.frfd_aliasing == 'custom'",
            ns = ns,
            fluidRow(
              column(
                12,
                textAreaInput(ns("frfd_custom_aliasing"),
                  i18n_r()$t("Custom Aliasing Patterns:"),
                  placeholder = i18n_r()$t("Enter one generator per aliased factor, separated by commas, e.g., AB, AC"),
                  rows = 3
                ),
                div(
                  class = "alert alert-info",
                  style = "margin-top: 10px;",
                  icon("info-circle"),
                  " ",
                  i18n_r()$t("Each generator defines one aliased factor as a product of base factors; the number of generators must equal p. For 5 factors with p = 2 the base factors are A, B and C, and 'AB, AC' means D = AB and E = AC.")
                )
              )
            )
          )
        )
      },
      "mixture" = tagList(
        fluidRow(
          column(6, selectInput(ns("mix_type"),
            tags$span(i18n_r()$t("Mixture Design Type"),
              input_help(i18n_r()$t("Simplex-lattice: all blends whose proportions are multiples of 1/m. Simplex-centroid: every subset of components blended in equal proportions (pure components, 50:50 blends, ..., overall centroid)."),
                         title = i18n_r()$t("Mixture Design Type"), buttonLabel = i18n_r()$t("OK"))),
            choices = setNames(c("simplex_lattice", "simplex_centroid"),
                               c(i18n_r()$t("Simplex-lattice"), i18n_r()$t("Simplex-centroid"))),
            selected = isolate(input$mix_type) %||% "simplex_lattice")),
          column(6, checkboxGroupInput(ns("mix_augment"),
            tags$span(i18n_r()$t("Check Points"),
              input_help(i18n_r()$t("Extra blends to test the model: axial check points lie halfway between the overall centroid and each pure component; the overall centroid is the equal blend of all components."),
                         title = i18n_r()$t("Check Points"), buttonLabel = i18n_r()$t("OK"))),
            choices = setNames(c("axial", "centroid"), c(i18n_r()$t("Axial check points"), i18n_r()$t("Overall centroid"))),
            selected = isolate(input$mix_augment)))
        )
      ),
      "doptimal" = {
        k <- n_factors
        fch <- isolate(dopt_factor_choices(k))
        tagList(
          fluidRow(
            column(6, selectInput(ns("dopt_model"),
              tags$span(i18n_r()$t("Model to Support"),
                input_help(i18n_r()$t("The model the design must estimate. Linear: main effects. Interaction: plus two-factor interactions. Quadratic: plus squared terms (response surface)."),
                           title = i18n_r()$t("Model to Support"), buttonLabel = i18n_r()$t("OK"))),
              choices = setNames(c("linear", "interaction", "quadratic"),
                                 c(i18n_r()$t("Linear (1)"), i18n_r()$t("Linear + Interactions (1.5)"), i18n_r()$t("Quadratic (2)"))),
              selected = isolate(input$dopt_model) %||% "quadratic")),
            column(6, div(style = "margin-top: 25px;",
              checkboxInput(ns("dopt_use_con"), i18n_r()$t("Add a linear constraint"), value = isTRUE(isolate(input$dopt_use_con)))))
          ),
          conditionalPanel(
            condition = "input.dopt_use_con",
            ns = ns,
            div(class = "well well-sm", style = "padding: 8px 10px;",
              tags$p(style = "font-size: 12px; color: #555; margin-bottom: 6px;",
                i18n_r()$t("Constraint in real units: a · X + b · Y (≤ or ≥) c. Runs outside the feasible region are never selected, e.g. to avoid unsafe pressure-temperature combinations.")),
              fluidRow(
                column(3, numericInput(ns("dopt_con_a"), "a", value = isolate(input$dopt_con_a) %||% 1, step = 0.1)),
                column(3, selectInput(ns("dopt_con_x"), "X", choices = fch, selected = isolate(input$dopt_con_x) %||% "1")),
                column(3, numericInput(ns("dopt_con_b"), "b", value = isolate(input$dopt_con_b) %||% 1, step = 0.1)),
                column(3, selectInput(ns("dopt_con_y"), "Y", choices = fch, selected = isolate(input$dopt_con_y) %||% (if (k >= 2) "2" else "1")))
              ),
              fluidRow(
                column(6, selectInput(ns("dopt_con_op"), i18n_r()$t("Relation"), choices = c("≤" = "le", "≥" = "ge"),
                                      selected = isolate(input$dopt_con_op) %||% "le")),
                column(6, numericInput(ns("dopt_con_c"), "c", value = isolate(input$dopt_con_c) %||% 350, step = 1))
              )
            )
          )
        )
      },
      "tm" = NULL,  # Levels now in center_points_input slot
      # BBD has no additional parameters
      fluidRow()
    )
  })

  # Calculate design
  observeEvent(input$calculate, {
    tryCatch(
      {
        # Show progress
        withProgress(message = i18n$t("Generating design..."), value = 0, {
          # Prepare parameters
          incProgress(0.2, detail = i18n$t("Preparing parameters..."))
          params <- prepare_design_parameters(input)

          # Generate design based on type
          incProgress(0.6, detail = i18n$t("Generating design matrix..."))
          design_result_full <- generate_design(input$design_type, params)

          # Optional hard-to-change factor ordering into whole plots (split-plot run order)
          htc_note <- NULL
          if (isTRUE(input$htc_enable) && !identical(input$design_type, "mixture") && length(input$htc_factors) > 0) {
            htc_idx <- as.integer(input$htc_factors)
            htc_idx <- htc_idx[!is.na(htc_idx) & htc_idx >= 1 & htc_idx <= params$factors]
            if (length(htc_idx) > 0) {
              mwp <- suppressWarnings(as.numeric(input$htc_max_wp))
              ho <- doe_htc_order(design_result_full$full_result, htc = LETTERS[htc_idx],
                                  max_wp_size = if (length(mwp) == 1 && !is.na(mwp) && mwp >= 1) mwp else NULL)
              keep <- design_result_full$full_result[setdiff(names(design_result_full$full_result), c("doe", "description"))]
              design_result_full$full_result <- c(ho[c("doe", "description")], keep, list(htc_note = ho$note, whole_plots = ho$whole_plots))
              design_result_full$data <- as.data.frame(ho$doe[[1]])
              htc_note <- ho$note
            }
          }

          # Store results
          design_results$full_design_result <- design_result_full$full_result # Store the complete result
          design_results$design_data <- design_result_full$data # Store the data.frame for display
          design_results$design_description <- design_result_full$full_result$description # Store description
          design_results$design_matrix_name <- names(design_result_full$full_result$doe)[1] # Store matrix name
          design_results$confounding_pattern <- if (input$design_type == "frfd" && !is.null(design_result_full$full_result$doe[["CONFOUNDING PATTERN"]])) {
            design_result_full$full_result$doe[["CONFOUNDING PATTERN"]]
          } else {
            NULL
          }
          design_results$design_type <- input$design_type
          design_results$factors <- input$factors
          design_results$factor_names <- params$fnames
          design_results$factor_limits <- params$flims
          design_results$cpts <- if (input$design_type %in% c("tm", "mixture", "doptimal")) NA else params$cpts
          design_results$randomize <- isTRUE(params$randomize)
          design_results$htc_note <- htc_note
          design_results$augmented <- FALSE

          incProgress(1, detail = i18n$t("Completed!"))
        })

        showNotification(i18n$t("Design generated successfully!"), type = "message")
      },
      error = function(e) {
        showNotification(paste(i18n$t("Error:"), e$message), type = "error")
      }
    )
  })

  # Prepare design parameters
  prepare_design_parameters <- function(input) {
    n_factors <- input$factors

    # Get factor names
    fnames <- sapply(1:n_factors, function(i) {
      name <- input[[paste0("factor_name_", i)]]
      if (is.null(name) || name == "") paste0("Factor", i) else name
    })

    # Get factor limits (with hard/soft naming for CCD); for mixtures the lower/upper proportion bounds
    flims <- lapply(1:n_factors, function(i) {
      if (identical(input$design_type, "mixture")) {
        return(c(input[[paste0("mix_lower_", i)]] %||% 0, input[[paste0("mix_upper_", i)]] %||% 1))
      }
      min_val <- input[[paste0("factor_min_", i)]]
      max_val <- input[[paste0("factor_max_", i)]]
      c(min_val, max_val)
    })
    
    # For CCD designs, name flims as "hard" or "soft" based on checkboxes
    if (input$design_type == "ccd") {
      names(flims) <- sapply(1:n_factors, function(i) {
        is_hard <- input[[paste0("hard_limit_", i)]]
        if (!is.null(is_hard) && isTRUE(is_hard)) "hard" else "soft"
      })
    }

    # Handle center points (NULL for Taguchi Method; not used by mixture / D-optimal designs)
    cpts <- if (input$design_type %in% c("tm", "mixture", "doptimal")) 0 else (input$cpts %||% 0)

    # Get randomize option
    randomize <- input$randomize %||% TRUE

    # Categorical factors (full factorial / D-optimal): level names per factor index
    cat_levels <- list()
    if (input$design_type %in% c("ffd", "doptimal")) {
      for (i in seq_len(n_factors)) {
        if (!isTRUE(input[[paste0("factor_cat_", i)]])) next
        lv <- trimws(strsplit(input[[paste0("factor_levels_", i)]] %||% "", ",", fixed = TRUE)[[1]])
        lv <- lv[nzchar(lv)]
        if (length(lv) < 2 || anyDuplicated(lv)) stop(paste(i18n$t("Enter at least two different level names for the categorical factor:"), fnames[i]))
        cat_levels[[as.character(i)]] <- lv
      }
    }

    list(
      factors = n_factors,
      cpts = cpts,
      fnames = fnames,
      flims = flims,
      randomize = randomize,
      design_specific = get_design_specific_params(input),
      cat_levels = cat_levels
    )
  }

  # Get design-specific parameters
  get_design_specific_params <- function(input) {
    switch(input$design_type,
      "ccd" = list(
        design = input$ccd_design %||% "CCC",
        levels = if (input$ccd_design %||% "CCC" == "CCC") 5 else 3
      ),
      "ffd" = list(
        levels = input$ffd_levels %||% 3
      ),
      "frfd" = {
        aliasing_mode <- input$frfd_aliasing %||% "default"

        if (aliasing_mode == "custom") {
          # Parse custom aliasing patterns
          custom_text <- input$frfd_custom_aliasing
          if (!is.null(custom_text) && nchar(trimws(custom_text)) > 0) {
            # Split by comma and trim whitespace
            aliasing_patterns <- trimws(strsplit(custom_text, ",")[[1]])
            # Remove empty strings
            aliasing_patterns <- aliasing_patterns[nchar(aliasing_patterns) > 0]
            # The engine takes the generator word only: "AB", "D=AB" and "AB=D" all become "AB"
            aliasing_patterns <- vapply(aliasing_patterns, function(x) {
              parts <- strsplit(toupper(gsub("\\s", "", x)), "=", fixed = TRUE)[[1]]
              parts <- parts[nchar(parts) > 0]
              if (length(parts) == 0) "" else parts[which.max(nchar(parts))]
            }, character(1), USE.NAMES = FALSE)
            aliasing_patterns <- aliasing_patterns[nchar(aliasing_patterns) > 0]

            list(
              p = input$frfd_p %||% 1,
              aliasing = if (length(aliasing_patterns) > 0) aliasing_patterns else "default",
              aliasing_mode = "custom"
            )
          } else {
            # If custom is selected but no input provided, use default
            list(
              p = input$frfd_p %||% 1,
              aliasing = "default",
              aliasing_mode = "custom"
            )
          }
        } else {
          list(
            p = input$frfd_p %||% 1,
            aliasing = "default",
            aliasing_mode = "default"
          )
        }
      },
      "tm" = list(
        levels = input$tm_levels %||% 3
      ),
      "mixture" = list(
        type = input$mix_type %||% "simplex_lattice",
        degree = input$mix_degree %||% 2,
        augment = if (length(input$mix_augment)) input$mix_augment else "none"
      ),
      "doptimal" = list(
        model = input$dopt_model %||% "quadratic",
        n_runs = input$dopt_runs,
        constraint = if (isTRUE(input$dopt_use_con)) list(
          a = input$dopt_con_a %||% 1, x = as.integer(input$dopt_con_x %||% 1),
          b = input$dopt_con_b %||% 1, y = as.integer(input$dopt_con_y %||% 2),
          op = input$dopt_con_op %||% "le", c = input$dopt_con_c) else NULL
      ),
      "bbd" = list(), # No additional parameters
      list()
    )
  }

  # Generate design based on type
  generate_design <- function(design_type, params) {
    switch(design_type,
      "bbd" = {
        result <- doe_bbd(
          factors = params$factors,
          cpts = params$cpts,
          fnames = params$fnames,
          flims = params$flims,
          randomize = params$randomize
        )


        data_df <- as.data.frame(result$doe[[1]])


        list(
          full_result = result, # Store the complete result
          data = data_df
        )
      },
      "ccd" = {
        result <- doe_ccd(
          design = params$design_specific$design,
          levels = params$design_specific$levels,
          factors = params$factors,
          cpts = params$cpts,
          fnames = params$fnames,
          flims = params$flims,
          randomize = params$randomize
        )
        # Extract and clean the data frame
        data_df <- as.data.frame(result$doe[[1]])

        list(
          full_result = result, # Store the complete result
          data = data_df
        )
      },
      "ffd" = {
        default_cpts <- if (params$design_specific$levels == 3) 3 else 0
        total_cpts <- default_cpts + params$cpts

        flims_ffd <- params$flims
        for (ci in names(params$cat_levels)) flims_ffd[[as.integer(ci)]] <- c(0, 1)
        for (ci in names(params$cat_levels)) {
          if (length(params$cat_levels[[ci]]) != params$design_specific$levels)
            stop(paste0(i18n$t("A categorical factor of a full factorial design needs as many level names as design levels:"), " ",
                        params$fnames[as.integer(ci)], " (", params$design_specific$levels, ")"))
        }
        result <- doe_ffd(
          levels = params$design_specific$levels,
          factors = params$factors,
          cpts = params$cpts,
          fnames = params$fnames,
          flims = flims_ffd,
          randomize = params$randomize
        )
        if (length(params$cat_levels)) {
          lv <- params$cat_levels
          names(lv) <- LETTERS[as.integer(names(lv))]
          result <- doe_set_categorical(result, lv)
        }

        # Extract and clean the data frame
        data_df <- as.data.frame(result$doe[[1]])

        # Ensure proper column names and structure. The expected layout is Standard_Order + one CODED column
        # per factor (A, B, C, ...) + one UNCODED column per factor (fnames). The coded-column count MUST
        # track the number of factors — hardcoding "A","B","C" truncated 4- and 5-factor designs, silently
        # dropping the last (factors - 3) uncoded columns on screen (e.g. D_Flow, E_CoSol for 5 factors).
        if (!is.null(params$fnames) && length(params$fnames) > 0) {
          expected_cols <- c("Standard_Order", LETTERS[seq_len(params$factors)], params$fnames)
          if (ncol(data_df) >= length(params$fnames)) {
            data_df <- data_df[, 1:min(ncol(data_df), length(expected_cols)), drop = FALSE]
          }
        }


        list(
          full_result = result, # Store the complete result
          data = data_df
        )
      },
      "frfd" = {
        aliasing <- params$design_specific$aliasing
        if (!identical(aliasing, "default")) {
          base_facs <- LETTERS[seq_len(params$factors - params$design_specific$p)]
          if (length(aliasing) != params$design_specific$p) {
            stop(i18n$t("The number of custom aliasing generators must equal the fraction (p)."))
          }
          gen_ok <- vapply(strsplit(aliasing, ""), function(g) {
            length(g) >= 2 && !anyDuplicated(g) && all(g %in% base_facs)
          }, logical(1))
          if (!all(gen_ok)) {
            stop(paste(i18n$t("Each aliasing generator must combine two or more different base factors from:"),
                       paste(base_facs, collapse = ", ")))
          }
        }
        result <- doe_frfd(
          factors = params$factors,
          p = params$design_specific$p,
          cpts = params$cpts,
          aliasing = params$design_specific$aliasing,
          fnames = params$fnames,
          flims = params$flims,
          randomize = params$randomize
        )
        # Extract and clean the data frame
        data_df <- as.data.frame(result$doe[[1]])


        list(
          full_result = result, # Store the complete result
          data = data_df
        )
      },
      "tm" = {
        result <- doe_tm(
          levels = params$design_specific$levels,
          factors = params$factors,
          fnames = params$fnames,
          flims = params$flims,
          randomize = params$randomize
        )
        # Extract and clean the data frame
        data_df <- as.data.frame(result$doe[[1]])


        list(
          full_result = result, # Store the complete result
          data = data_df
        )
      },
      "mixture" = {
        ds <- params$design_specific
        lows <- vapply(params$flims, function(x) as.numeric(x[1]), numeric(1))
        ups <- vapply(params$flims, function(x) as.numeric(x[2]), numeric(1))
        if (any(is.na(c(lows, ups)))) stop(i18n$t("Every component needs a lower and an upper bound between 0 and 1."))
        result <- doe_mixture(components = params$fnames, type = ds$type, degree = ds$degree,
                              lower = lows, upper = ups, augment = ds$augment, randomize = params$randomize)
        list(full_result = result, data = as.data.frame(result$doe[[1]]))
      },
      "doptimal" = {
        ds <- params$design_specific
        cat_i <- as.integer(names(params$cat_levels))
        for (i in seq_along(params$flims)) {
          if (i %in% cat_i) next
          if (any(is.na(params$flims[[i]])) || params$flims[[i]][1] >= params$flims[[i]][2])
            stop(paste(i18n$t("Min must be less than Max for factor:"), params$fnames[i]))
        }
        facs <- setNames(lapply(params$flims, function(x) as.numeric(unname(x))), params$fnames)
        for (ci in names(params$cat_levels)) {
          if (length(params$cat_levels[[ci]]) != 2)
            stop(paste(i18n$t("D-optimal designs support two-level categorical factors only:"), params$fnames[as.integer(ci)]))
          facs[[as.integer(ci)]] <- params$cat_levels[[ci]]
        }
        con_fun <- NULL
        cn <- ds$constraint
        if (!is.null(cn)) {
          if (any(vapply(list(cn$a, cn$b, cn$c), function(v) is.null(v) || is.na(v), logical(1))))
            stop(i18n$t("Complete the constraint coefficients a, b and c."))
          if (any(c(cn$x, cn$y) %in% cat_i)) stop(i18n$t("The linear constraint can only use numeric factors."))
          xn <- params$fnames[cn$x]; yn <- params$fnames[cn$y]
          a <- cn$a; b <- cn$b; cc <- cn$c; op <- cn$op
          con_fun <- function(x) { v <- a * x[[xn]] + b * x[[yn]]; if (identical(op, "ge")) v >= cc else v <= cc }
        }
        n_runs <- suppressWarnings(as.integer(ds$n_runs))
        if (length(n_runs) != 1 || is.na(n_runs)) n_runs <- NULL
        result <- doe_doptimal(factors = facs, model = ds$model, n_runs = n_runs, constraints = con_fun,
                               n_start = 10, randomize = params$randomize)
        if (!is.null(cn)) result$constraint_text <- paste0(cn$a, " · ", params$fnames[cn$x], " + ", cn$b, " · ",
                                                           params$fnames[cn$y], if (identical(cn$op, "ge")) " ≥ " else " ≤ ", cn$c)
        list(full_result = result, data = as.data.frame(result$doe[[1]]))
      }
    )
  }

  # ============================================================================
  # DESIGN EVALUATION (doe_evaluate): VIF, leverage, efficiencies, FDS plot
  # ============================================================================
  is_mixture_design <- function(res) {
    d <- tryCatch(as.data.frame(res$doe[[1]]), error = function(e) NULL)
    !is.null(res$components) || (!is.null(d) && "Point_Type" %in% names(d))
  }
  default_eval_model <- function() {
    dt <- design_results$design_type %||% ""
    if (dt %in% c("bbd", "ccd")) return("quadratic")
    if (dt == "doptimal") return(design_results$full_design_result$model %||% "quadratic")
    if (dt == "tm") return("linear")
    d <- design_results$design_data
    if (!is.null(d)) {
      lv <- vapply(LETTERS[LETTERS %in% names(d)], function(L) length(unique(round(suppressWarnings(as.numeric(d[[L]])), 6))), numeric(1))
      if (length(lv) && all(lv >= 3)) return("quadratic")
    }
    "interaction"
  }
  output$eval_controls <- renderUI({
    req(design_results$design_data)
    if (is_mixture_design(design_results$full_design_result)) return(NULL)
    fluidRow(
      column(6, selectInput(ns("eval_model"),
        tags$span(i18n_r()$t("Model to Evaluate"),
          input_help(i18n_r()$t("The model whose estimation quality is evaluated: variance inflation, leverage, efficiencies and prediction variance all depend on the model."),
                     title = i18n_r()$t("Model to Evaluate"), buttonLabel = i18n_r()$t("OK"))),
        choices = setNames(c("linear", "interaction", "quadratic"),
                           c(i18n_r()$t("Linear (1)"), i18n_r()$t("Linear + Interactions (1.5)"), i18n_r()$t("Quadratic (2)"))),
        selected = isolate(input$eval_model) %||% default_eval_model())),
      column(6, selectInput(ns("eval_region"),
        tags$span(i18n_r()$t("Design Region"),
          input_help(i18n_r()$t("Region over which the scaled prediction variance is sampled for the FDS plot: cuboidal (each factor over its range) or spherical (suitable for rotatable central composite designs)."),
                     title = i18n_r()$t("Design Region"), buttonLabel = i18n_r()$t("OK"))),
        choices = setNames(c("cube", "sphere"), c(i18n_r()$t("Cuboidal"), i18n_r()$t("Spherical"))),
        selected = isolate(input$eval_region) %||% "cube"))
    )
  })
  # Reset the evaluation model to the design's natural model whenever a new design is generated / augmented
  observeEvent(design_results$full_design_result, {
    if (!is.null(design_results$design_data)) updateSelectInput(session, "eval_model", selected = default_eval_model())
  }, ignoreNULL = TRUE)

  eval_result <- reactive({
    req(design_results$full_design_result)
    res <- design_results$full_design_result
    if (is_mixture_design(res)) return(list(error = "mixture"))
    mdl <- input$eval_model %||% default_eval_model()
    reg <- input$eval_region %||% "cube"
    warn <- character(0)
    out <- tryCatch(withCallingHandlers(doe_evaluate(res, model = mdl, region = reg, n_sample = 4000),
                                        warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart("muffleWarning") }),
                    error = function(e) list(error = conditionMessage(e)))
    out$warnings <- warn
    out
  })
  eval_metric_label <- function(m) {
    switch(m,
      "Runs" = i18n_r()$t("Runs"), "Parameters" = i18n_r()$t("Parameters"),
      "D-efficiency (%)" = i18n_r()$t("D-efficiency (%)"), "A-efficiency (%)" = i18n_r()$t("A-efficiency (%)"),
      "G-efficiency (%, approx.)" = i18n_r()$t("G-efficiency (%, approx.)"), "log|X'X|" = "log|X'X|",
      "Condition number" = i18n_r()$t("Condition number"), "Max VIF" = i18n_r()$t("Max VIF"),
      "Max leverage" = i18n_r()$t("Max leverage"), "Mean SPV" = i18n_r()$t("Mean SPV"), "Max SPV" = i18n_r()$t("Max SPV"), m)
  }
  eval_eff_df <- function(ev) {
    d <- ev$efficiency
    d$Metric <- vapply(d$Metric, eval_metric_label, character(1))
    d$Value <- signif(d$Value, 4)
    names(d) <- c(i18n_r()$t("Metric"), i18n_r()$t("Value"))
    d
  }
  eval_term_label <- function(tm) vapply(tm, function(x) {
    if (nchar(x) == 2 && substr(x, 1, 1) == substr(x, 2, 2)) paste0(substr(x, 1, 1), "²") else if (nchar(x) == 2) paste0(substr(x, 1, 1), "×", substr(x, 2, 2)) else x
  }, character(1), USE.NAMES = FALSE)
  eval_vif_df <- function(ev) {
    d <- ev$vif
    d$Term <- eval_term_label(d$Term)
    d$VIF <- signif(d$VIF, 4)
    names(d) <- c(i18n_r()$t("Term"), "VIF")
    d
  }
  output$has_evaluation <- reactive({
    ev <- tryCatch(eval_result(), error = function(e) NULL)
    !is.null(ev) && is.null(ev$error)
  })
  outputOptions(output, "has_evaluation", suspendWhenHidden = FALSE)
  output$eval_messages <- renderUI({
    req(design_results$design_data)
    ev <- eval_result()
    msgs <- list()
    if (identical(ev$error, "mixture")) {
      return(div(class = "alert alert-info", icon("info-circle"), " ",
                 i18n_r()$t("Design evaluation is not available for mixture designs (Scheffe models have no intercept). Use doe_mixture_fit() in R to analyse mixture experiments.")))
    }
    if (!is.null(ev$error)) return(div(class = "alert alert-danger", icon("exclamation-triangle"), " ", paste(i18n_r()$t("Error:"), ev$error)))
    if (length(ev$aliasing)) {
      msgs <- c(msgs, list(div(class = "alert alert-warning", icon("exclamation-triangle"), " ",
        strong(i18n_r()$t("Aliased (inestimable) terms:")), " ",
        paste(gsub("Intercept", i18n_r()$t("Intercept"), ev$aliasing, fixed = TRUE), collapse = "; "))))
    }
    vmax <- suppressWarnings(max(ev$vif$VIF, na.rm = TRUE))
    if (is.finite(vmax) && vmax > 10) {
      msgs <- c(msgs, list(div(class = "alert alert-warning", icon("exclamation-triangle"), " ",
        i18n_r()$t("Some VIFs exceed 10: model terms are strongly correlated (multicollinearity)."))))
    }
    if (!is.null(design_results$htc_note)) {
      msgs <- c(msgs, list(div(class = "alert alert-info", icon("info-circle"), " ",
        i18n_r()$t("Restricted randomisation makes this a split-plot experiment: effects of hard-to-change factors have larger (whole-plot) error. The app does not provide a REML split-plot analysis, so treat their p-values with caution."))))
    }
    do.call(tagList, msgs)
  })
  output$eval_efficiency_table <- DT::renderDataTable({
    ev <- eval_result(); req(is.null(ev$error))
    DT::datatable(eval_eff_df(ev), rownames = FALSE,
                  options = list(dom = "Bt", pageLength = 20, language = tablang(), ordering = FALSE,
                                 buttons = create_dt_export_buttons(i18n_r, "supercrit_doe_design_efficiency")),
                  extensions = "Buttons")
  }, server = FALSE)
  output$eval_vif_table <- DT::renderDataTable({
    ev <- eval_result(); req(is.null(ev$error))
    d <- eval_vif_df(ev)
    DT::datatable(d, rownames = FALSE,
                  options = list(dom = "Bt", pageLength = 50, language = tablang(),
                                 buttons = create_dt_export_buttons(i18n_r, "supercrit_doe_design_vif")),
                  extensions = "Buttons") %>%
      DT::formatStyle("VIF", backgroundColor = DT::styleInterval(c(5, 10), c("#d4edda", "#fff3cd", "#f8d7da")))
  }, server = FALSE)
  output$eval_leverage_table <- DT::renderDataTable({
    ev <- eval_result(); req(is.null(ev$error))
    d <- ev$leverage
    d$Leverage <- signif(d$Leverage, 4)
    names(d) <- c(i18n_r()$t("Run"), i18n_r()$t("Standard Order"), i18n_r()$t("Leverage"))
    DT::datatable(d, rownames = FALSE,
                  options = list(dom = "Bfrtip", pageLength = 15, language = tablang(),
                                 buttons = create_dt_export_buttons(i18n_r, "supercrit_doe_design_leverage")),
                  extensions = "Buttons")
  }, server = FALSE)
  eval_fds_ggplot <- function(ev) {
    ev$plot + ggplot2::labs(x = i18n_r()$t("Fraction of design space"), y = i18n_r()$t("Scaled prediction variance (SPV)"),
                            title = i18n_r()$t("Fraction of Design Space (FDS) Plot"), subtitle = NULL, caption = NULL)
  }
  output$eval_fds_plot <- plotly::renderPlotly({
    ev <- eval_result(); req(is.null(ev$error))
    quiet_ggplotly(eval_fds_ggplot(ev))
  })
  outputOptions(output, "eval_controls", suspendWhenHidden = FALSE)

  # ============================================================================
  # AUGMENT DESIGN (doe_augment): fold-over / axial points / centre points
  # ============================================================================
  output$augment_ui <- renderUI({
    saved <- doe_rv$saved_designs
    src_choices <- c(setNames("current", i18n_r()$t("Current design")))
    if (length(saved) > 0) src_choices <- c(src_choices, setNames(paste0("saved_", seq_along(saved)), vapply(saved, function(x) x$name %||% "", character(1))))
    tagList(
      div(class = "alert alert-info", style = "padding: 6px 10px; font-size: 12px;", icon("info-circle"), " ",
          i18n_r()$t("Add runs to a two-level factorial for sequential experimentation: a fold-over de-aliases effects, axial points turn it into a central composite design, extra centre points add pure error. The added runs form a new block.")),
      fluidRow(
        column(6, selectInput(ns("aug_source"), i18n_r()$t("Design to Augment"), choices = src_choices,
                              selected = { v <- intersect(isolate(input$aug_source), src_choices); if (length(v)) v[1] else "current" })),
        column(6, selectInput(ns("aug_type"), i18n_r()$t("Augmentation"),
                              choices = setNames(c("foldover", "axial", "center"),
                                                 c(i18n_r()$t("Fold-over"), i18n_r()$t("Add axial (star) points"), i18n_r()$t("Add centre points"))),
                              selected = isolate(input$aug_type) %||% "foldover"))
      ),
      conditionalPanel(condition = "input.aug_type == 'foldover'", ns = ns,
        fluidRow(column(12, selectInput(ns("aug_fold_factor"),
          tags$span(i18n_r()$t("Fold on"),
            input_help(i18n_r()$t("Full fold-over reverses the signs of all factors (separates main effects from two-factor interactions). Folding on one factor de-aliases that factor and all its two-factor interactions."),
                       title = i18n_r()$t("Fold on"), buttonLabel = i18n_r()$t("OK"))),
          choices = c(setNames("all", i18n_r()$t("All factors (full fold-over)")), setNames(LETTERS[1:5], paste(i18n_r()$t("Factor"), LETTERS[1:5]))),
          selected = isolate(input$aug_fold_factor) %||% "all")))),
      conditionalPanel(condition = "input.aug_type == 'axial'", ns = ns,
        fluidRow(column(12, selectInput(ns("aug_alpha"),
          tags$span(i18n_r()$t("Axial distance (alpha)"),
            input_help(i18n_r()$t("Rotatable: alpha = F^(1/4) with F factorial runs (star points outside the factor range). Face-centred: alpha = 1 (stays within the range). Spherical: alpha = square root of the number of factors."),
                       title = i18n_r()$t("Axial distance (alpha)"), buttonLabel = i18n_r()$t("OK"))),
          choices = setNames(c("rotatable", "face", "spherical"), c(i18n_r()$t("Rotatable"), i18n_r()$t("Face-centred"), i18n_r()$t("Spherical"))),
          selected = isolate(input$aug_alpha) %||% "rotatable")))),
      fluidRow(
        column(6, numericInput(ns("aug_cpts"),
          tags$span(i18n_r()$t("Centre points to add"),
            input_help(i18n_r()$t("Number of centre points added with the new runs. Leave empty for the default: 0 for a fold-over, enough to reach 4 (2 factors) or 6 (3+ factors) in total for axial points, 3 for centre-point augmentation."),
                       title = i18n_r()$t("Centre points to add"), buttonLabel = i18n_r()$t("OK"))),
          value = isolate(input$aug_cpts), min = 0, step = 1)),
        column(6, div(style = "margin-top: 25px;",
          actionButton(ns("aug_run"), i18n_r()$t("Augment design"), icon = icon("plus-square"), class = "btn btn-primary btn-block", style = "color: white;")))
      )
    )
  })
  outputOptions(output, "augment_ui", suspendWhenHidden = FALSE)

  observeEvent(input$aug_run, {
    tryCatch({
      src <- input$aug_source %||% "current"
      if (identical(src, "current")) {
        if (is.null(design_results$full_design_result)) stop(i18n$t("Generate or select a design first."))
        base <- design_results$full_design_result
        base_type <- design_results$design_type
      } else {
        sd <- doe_rv$saved_designs[[as.integer(sub("^saved_", "", src))]]
        if (is.null(sd)) stop(i18n$t("Generate or select a design first."))
        dm <- as.data.frame(sd$data$results$design_matrix)
        base <- list(doe = setNames(list(dm), sd$data$results$design_matrix_name %||% sd$name), description = sd$data$results$design_description %||% "")
        if (!is.null(sd$data$results$confounding_pattern)) base$doe[["CONFOUNDING PATTERN"]] <- sd$data$results$confounding_pattern
        base_type <- sd$design_type
      }
      if (is_mixture_design(base)) stop(i18n$t("Mixture designs cannot be augmented."))
      cp <- suppressWarnings(as.integer(input$aug_cpts))
      fac <- if (identical(input$aug_fold_factor %||% "all", "all")) NULL else input$aug_fold_factor
      res <- doe_augment(base, type = input$aug_type %||% "foldover", factor = fac,
                         alpha = input$aug_alpha %||% "rotatable", cpts = if (length(cp) == 1 && !is.na(cp)) cp else NULL,
                         randomize = isTRUE(input$randomize %||% TRUE))
      design_results$full_design_result <- res
      design_results$design_data <- as.data.frame(res$doe[[1]])
      design_results$design_description <- res$description
      design_results$design_matrix_name <- names(res$doe)[1]
      design_results$confounding_pattern <- res$doe[["CONFOUNDING PATTERN"]]
      design_results$design_type <- "augmented"
      lets <- LETTERS[LETTERS %in% names(design_results$design_data)]
      design_results$factors <- length(lets)
      design_results$factor_names <- vapply(lets, function(L) {
        m <- grep(paste0("^", L, "_"), names(design_results$design_data), value = TRUE)
        if (length(m)) sub("^[A-Z]_", "", m[1]) else L
      }, character(1), USE.NAMES = FALSE)
      design_results$factor_limits <- NULL
      design_results$cpts <- sum(rowSums(abs(as.matrix(design_results$design_data[, lets, drop = FALSE]))) == 0)
      design_results$htc_note <- NULL
      design_results$augmented <- TRUE
      showNotification(i18n$t("Design augmented successfully!"), type = "message")
    }, error = function(e) {
      showNotification(paste(i18n$t("Error:"), e$message), type = "error", duration = 8)
    })
  })

  # Render design table
  output$design_table <- DT::renderDataTable(
    {
      req(design_results$design_data)
      raw <- design_results$design_data
      # Localised column names (Standard Order, Point Type, ...; A_/B_ prefixes dropped) and point types
      data <- localise_design_df(raw, i18n_r())

      # Round the numeric factor columns only (not Standard Order / Block / Whole Plot / Run Order or text columns)
      int_cols <- c("Standard_Order", "Block", "Whole_Plot", "Run_Order")
      format_cols_index <- which(vapply(raw, is.numeric, logical(1)) & !names(raw) %in% int_cols)



      dt_output <- DT::datatable(
        data,
        rownames = FALSE,
        options = list(
          scrollX = TRUE,
          # columnDefs = list(defaultContent = "-",targets = "_all"),
          pageLength = 30,
          dom = "Bfrtip",
          language = tablang(),
          buttons = create_dt_export_buttons(i18n_r, "supercrit_doe_design_matrix")
        ),
        extensions = "Buttons"
      )

      if (length(format_cols_index) > 0) {
        dt_output <- dt_output %>% DT::formatRound(columns = format_cols_index, digits = 2)
      }

      dt_output
    },
    server = FALSE
  )

  # Design description output (translated)
  output$design_description <- renderText({
    req(design_results$design_description)
    translated_desc <- translate_design_description(design_results$design_description, i18n_r())
    HTML(paste0(translated_desc, "<br>"))
  })

  # Design matrix name output (translated to human-readable format)
  output$design_matrix_name <- renderUI({
    req(design_results$design_matrix_name)
    translated_name <- translate_matrix_name(design_results$design_matrix_name, i18n_r())
    tags$h5(style = "color:#ffffff;", paste0("(", translated_name, ")"))
  })

  # Confounding pattern table output
  output$confounding_table <- DT::renderDataTable(
    {
      req(design_results$confounding_pattern)
      add_prettynames= c(
        i18n_r()$t("Effect"),
        i18n_r()$t("Alias")
        
     
      )
      DT::datatable(
        design_results$confounding_pattern,
        rownames = FALSE,
        colnames = add_prettynames,
        options = list(
          scrollX = TRUE,
          pageLength = 30,
          language = tablang(),
          dom = "Bfrtip",
          buttons = create_dt_export_buttons(i18n_r, "supercrit_doe_confounding_pattern")
        ),
        extensions = "Buttons"
      )
    },
    server = FALSE
  )

  # Reactive to check if confounding pattern exists for conditional panel
  output$has_confounding_pattern <- reactive({
    !is.null(design_results$confounding_pattern)
  })
  outputOptions(output, "has_confounding_pattern", suspendWhenHidden = FALSE)

  # Reactive to check if export button should be visible
  output$show_export_button <- reactive({
    !is.null(design_results$design_data)
  })
  outputOptions(output, "show_export_button", suspendWhenHidden = FALSE)

  # Ensure accordion-hidden UI outputs render properly
  outputOptions(output, "factors_input", suspendWhenHidden = FALSE)
  outputOptions(output, "center_points_input", suspendWhenHidden = FALSE)
  outputOptions(output, "design_requirements", suspendWhenHidden = FALSE)
  outputOptions(output, "factor_inputs", suspendWhenHidden = FALSE)
  outputOptions(output, "ccd_design_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "frfd_aliasing_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "design_specific_params", suspendWhenHidden = FALSE)
  outputOptions(output, "design_matrix_name", suspendWhenHidden = FALSE)

  # Observer to enable/disable result tabs based on results availability
  observe({
    has_results <- !is.null(design_results$design_data)
    if (has_results) {
      session$sendCustomMessage("enableTabs", list(tabsetId = ns("results_tabs")))
    } else {
      session$sendCustomMessage("disableTabs", list(tabsetId = ns("results_tabs"), keepFirst = TRUE))
    }
  })

  # Save design - show modal
  observeEvent(input$save_design, {
    req(design_results$design_data)
    showModal(doe_design_save_modal_ui(ns("save_modal"), i18n))
  })

  # Render filename preview in modal
  output[["save_modal-design_name_preview"]] <- renderUI({
    req(input[["save_modal-design_name"]])
    user_input_name <- input[["save_modal-design_name"]]

    # Basic sanitization for filename
    sanitized_name <- gsub("[^a-zA-Z0-9_.-]", "_", user_input_name)
    if (nchar(sanitized_name) == 0) {
      sanitized_name <- "untitled"
    }

    # timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    final_filename <- generate_filename_with_timestamp(paste0(sanitized_name, "_", design_results$design_type %||% input$design_type))

    div(
      class = "alert alert-info",
      icon("info-circle"),
      strong(i18n$t("Final filename:")),
      br(),
      final_filename
    )
  })

  # Confirm save design from modal
  observeEvent(input[["save_modal-confirm_save_design"]], {
    req(design_results$design_data, input[["save_modal-design_name"]])

    removeModal() # Close the modal

    tryCatch(
      {
        # Create design data structure
        design_data <- list(
          design_type = design_results$design_type,
          parameters = list(
            factors = design_results$factors,
            factor_names = design_results$factor_names,
            factor_limits = design_results$factor_limits
          ),
          results = list(
            design_matrix = design_results$design_data,
            design_description = design_results$design_description,
            design_matrix_name = design_results$design_matrix_name,
            confounding_pattern = design_results$confounding_pattern
          ),
          metadata = list(
            created_date = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            app_version = as.character(utils::packageVersion("supeRcrit"))
          )
        )

        # Generate display name using user input
        user_input_name <- input[["save_modal-design_name"]]
        sanitized_name <- gsub("[^a-zA-Z0-9_.-]", "_", user_input_name)
        if (nchar(sanitized_name) == 0) {
          sanitized_name <- "untitled"
        }

        # Save to session-based storage
        new_id <- length(doe_rv$saved_designs) + 1
        doe_rv$saved_designs[[new_id]] <- list(
          id = new_id,
          name = sanitized_name,
          timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          design_type = design_results$design_type %||% input$design_type,
          data = design_data
        )

        showNotification(i18n$t("Design saved successfully!"), type = "message")
      },
      error = function(e) {
        showNotification(paste(i18n$t("Error saving design:"), e$message), type = "error")
      }
    )
  })

  # Export design
  # Shared: the localised design matrix data.frame (Standard Order + factor levels), used by BOTH exports.
  .doe_export_df <- function() {
    design_df <- as.data.frame(design_results$full_design_result$doe[[1]])
    localise_design_df(design_df, i18n_r())
  }
  # Localised key-value summary of the design (type / runs / factors / centre points / randomised).
  .doe_export_setup <- function() {
    df <- tryCatch(.doe_export_df(), error = function(e) NULL)
    runs <- if (!is.null(df)) nrow(df) else NA_integer_
    nfac <- suppressWarnings(as.integer(design_results$factors %||% NA))
    if (length(nfac) != 1 || is.na(nfac) || nfac == 0) {
      nfac <- length(LETTERS[LETTERS %in% names(design_results$design_data %||% data.frame())])
    }
    pairs <- list(
      list(label = i18n_r()$t("Design type"), value = translate_matrix_name(design_results$design_matrix_name %||% "", i18n_r())),
      list(label = i18n_r()$t("Runs"), value = if (is.finite(runs)) as.character(runs) else ""),
      list(label = i18n_r()$t("Factors"), value = if (is.finite(nfac)) as.character(nfac) else ""))
    cp <- suppressWarnings(as.integer(design_results$cpts %||% NA)); if (isTRUE(is.finite(cp)))
      pairs <- c(pairs, list(list(label = i18n_r()$t("Centre points"), value = as.character(cp))))
    pairs <- c(pairs, list(list(label = i18n_r()$t("Randomized"),
      value = if (isTRUE(design_results$randomize)) i18n_r()$t("Yes") else i18n_r()$t("No"))))
    fr <- design_results$full_design_result
    if (!is.null(fr$efficiency$D_efficiency))
      pairs <- c(pairs, list(list(label = i18n_r()$t("D-efficiency (%)"), value = formatC(fr$efficiency$D_efficiency, format = "f", digits = 1))))
    if (!is.null(fr$whole_plots))
      pairs <- c(pairs, list(list(label = i18n_r()$t("Whole plots"), value = as.character(fr$whole_plots))))
    dd <- design_results$design_data
    if (!is.null(dd) && "Block" %in% names(dd))
      pairs <- c(pairs, list(list(label = i18n_r()$t("Blocks"), value = as.character(length(unique(dd$Block))))))
    pairs
  }

  # Export > PDF and the combined project report (register_report below) share this writer; reactive reads isolated.
  write_design_pdf <- function(file) isolate({
    logo <- if (file.exists("www/altraflora-15-min.png")) "www/altraflora-15-min.png" else NULL
    ver  <- tryCatch(paste0("supeRcrit v", as.character(utils::packageVersion("supeRcrit"))), error = function(e) "supeRcrit")
    export <- list(
      intro = translate_design_description(design_results$design_description, i18n_r()),
      matrix_name = translate_matrix_name(design_results$design_matrix_name %||% "", i18n_r()),
      setup = .doe_export_setup(),
      design_df = .doe_export_df(),
      confounding = design_results$confounding_pattern,
      notes = c(if (!is.null(design_results$htc_note)) i18n_r()$t("Restricted randomisation makes this a split-plot experiment: effects of hard-to-change factors have larger (whole-plot) error. The app does not provide a REML split-plot analysis, so treat their p-values with caution."),
                if (!is.null(design_results$full_design_result$constraint_text)) paste0(i18n_r()$t("Constraint:"), " ", design_results$full_design_result$constraint_text)),
      evaluation = tryCatch({
        ev <- eval_result()
        if (is.null(ev$error)) list(title = paste0(i18n_r()$t("Design evaluation"), " (", i18n_r()$t(ev$model), ")"),
                                    efficiency = eval_eff_df(ev), vif = eval_vif_df(ev), fds_plot = eval_fds_ggplot(ev),
                                    aliasing = ev$aliasing) else NULL
      }, error = function(e) NULL))
    build_doe_design_pdf_report(export, i18n_r(), file, company = ver, logo = logo)
  })
  output$export_pdf <- downloadHandler(
    filename = function() paste0(generate_filename_with_timestamp(paste0("supercrit_doe_design_", design_results$design_type)), ".pdf"),
    content = function(file) {
      req(design_results$full_design_result, design_results$design_description)
      pid <- showNotification(i18n$t("Preparing export..."), type = "message", duration = NULL); on.exit(removeNotification(pid), add = TRUE)
      tryCatch(write_design_pdf(file),
               error = function(e) showNotification(paste(i18n$t("Error exporting design:"), e$message), type = "error", duration = 8))
    })
  if (exists("register_report")) register_report(session, id = "doe_design", title = i18n$t("DOE Design"),
    fn = function(file) write_design_pdf(file),
    available = function() isolate(!is.null(design_results$full_design_result) && !is.null(design_results$design_description)))

  output$export_csv <- downloadHandler(
    filename = function() {
      # Use the helper function to generate the filename (changed to .csv)
      paste0(generate_filename_with_timestamp(paste0("supercrit_doe_design_export_", design_results$design_type)), ".csv")
    },
    content = function(file) {
      req(design_results$full_design_result, design_results$design_description)

      # Show preparing notification
      prep_notif <- showNotification(i18n$t("Preparing export..."), type = "message", duration = NULL)
      on.exit(removeNotification(prep_notif), add = TRUE)

      tryCatch(
        {
          # Get the design data frame (localised as in the UI table)
          design_df <- .doe_export_df()
          
          # Get the translated design description
          translated_desc <- translate_design_description(design_results$design_description, i18n_r())
          
          # Build CSV content with header comment
          header_line <- translated_desc
          
          # Create CSV content
          csv_content <- capture.output({
            cat(header_line, "\n", sep = "")
            write.csv(design_df, row.names = FALSE)
          })
          
          # Split-plot note (hard-to-change factor ordering)
          if (!is.null(design_results$htc_note)) {
            csv_content <- c(csv_content, "", paste0('"', gsub('"', '""', i18n_r()$t("Restricted randomisation makes this a split-plot experiment: effects of hard-to-change factors have larger (whole-plot) error. The app does not provide a REML split-plot analysis, so treat their p-values with caution.")), '"'))
          }

          # Design evaluation (efficiency + VIF) when available
          ev <- tryCatch(eval_result(), error = function(e) NULL)
          if (!is.null(ev) && is.null(ev$error)) {
            ev_lines <- capture.output({
              cat("\n")
              cat(i18n_r()$t("Design Efficiency"), "\n")
              write.csv(eval_eff_df(ev), row.names = FALSE)
              cat("\n")
              cat(i18n_r()$t("Variance Inflation Factors (VIF)"), "\n")
              write.csv(eval_vif_df(ev), row.names = FALSE)
            })
            csv_content <- c(csv_content, ev_lines)
          }

          # Append confounding pattern for FrFD designs
          if (!is.null(design_results$confounding_pattern)) {
            conf_lines <- capture.output({
              cat("\n")
              cat(i18n_r()$t("Confounding Pattern"), "\n")
              write.csv(design_results$confounding_pattern, row.names = FALSE)
            })
            csv_content <- c(csv_content, conf_lines)
          }
          
          content_str <- paste(csv_content, collapse = "\n")
          
          # Write with UTF-8 BOM for proper Cyrillic display
          con <- file(file, "wb")
          writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)  # UTF-8 BOM
          writeBin(charToRaw(content_str), con)
          close(con)
          
          removeNotification(prep_notif)
          showNotification(i18n$t("Done!"), type = "message", duration = 3)
        },
        error = function(e) {
          showNotification(paste(i18n$t("Error exporting design:"), e$message), type = "error")
        }
      )
    }
  )

  # Reset function
  observeEvent(input$reset, {
    # Reset all inputs
    updateRadioButtons(session, "design_type", selected = defaults$design_type)
    updateNumericInput(session, "factors", value = defaults$factors)
    updateNumericInput(session, "cpts", value = defaults$cpts)
    pending_cpts <<- defaults$cpts
    updateCheckboxInput(session, "randomize", value = defaults$randomize)

    # Clear results
    design_results$full_design_result <- NULL
    design_results$design_data <- NULL
    design_results$design_description <- NULL
    design_results$design_matrix_name <- NULL
    design_results$confounding_pattern <- NULL
    design_results$design_type <- NULL
    design_results$cpts <- NULL
    design_results$randomize <- NULL
    design_results$htc_note <- NULL
    design_results$augmented <- FALSE

    showNotification(i18n$t("Parameters reset"), type = "message")
  })

  # Apply design settings function
  apply_design_settings <- function(session, settings) {
    updateRadioButtons(session, "design_type", selected = settings$design_type)
    updateNumericInput(session, "factors", value = settings$factors)
    updateNumericInput(session, "cpts", value = settings$cpts)
    pending_cpts <<- settings$cpts

    # Update factor inputs after a short delay to allow UI to render

    if (!is.null(settings$factor_names)) {
      for (i in 1:length(settings$factor_names)) {
        updateTextInput(session, paste0("factor_name_", i), value = settings$factor_names[i])
      }
    }
    if (!is.null(settings$factor_limits)) {
      for (i in 1:length(settings$factor_limits)) {
        updateNumericInput(session, paste0("factor_min_", i), value = settings$factor_limits[[i]][1])
        updateNumericInput(session, paste0("factor_max_", i), value = settings$factor_limits[[i]][2])
      }
    }
  }

  # suspendWhenHidden for renderUI outputs (auto-added)
  outputOptions(output, "accordion_toggle_btn", suspendWhenHidden = FALSE)
  outputOptions(output, "design_type_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "doe_design_HELP", suspendWhenHidden = FALSE)
  outputOptions(output, "randomize_ui", suspendWhenHidden = FALSE)

}
