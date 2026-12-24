# Load required libraries
library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(DT)
library(plotly)
library(ggplot2)
library(shinydashboardPlus)
library(jsonlite)
library(shiny.i18n)
library(rhandsontable)
library(rintrojs)
library(shinyjs)
library(grid)
library(grDevices)
library(base64enc)
library(colourpicker)
library(shinyhelper)
library(waiter)
library(shinyalert)
# Attach supeRcrit so the modules' bare calls (gceos_*, bicmod, ktsmod, ...) resolve in a
# deployed app (shinyapps.io), not only under devtools::load_all. Also ensures rsconnect
# records it as a dependency. Loading it initialises the JVM via rcdk/rJava (needs Java on
# the host - on shinyapps.io enable Package Cache so the prebuilt rJava binary is used).
library(supeRcrit)
# jsonlite (attached above) also exports validate(); make sure module code always gets Shiny's validate/need
assign("validate", shiny::validate, envir = globalenv())
assign("need", shiny::need, envir = globalenv())
# The modules call the unexported my_mapvalues() bare. source() evaluates them in the global environment,
# so the alias goes there (app.R itself may run in a child environment under runApp).
assign("my_mapvalues", supeRcrit:::my_mapvalues, envir = globalenv())


Sys.setlocale("LC_ALL", "en_US.UTF-8")
options(encoding = "UTF-8")

# The experimental-property DB tables (~8k rows) are rendered client-side on purpose so the
# "Download Database" buttons export ALL rows (server-side export only dumps the visible page).
# DT warns that this payload is large ("too big for client-side DataTables"); silence that advisory
# since the client-side behaviour is intentional and the table performs fine at this size.
options(DT.warn.size = FALSE)

# Load default settings
app_config_path <- system.file("shiny-app", "config", "default-settings.json", package = "supeRcrit")

default_settings <- tryCatch(
  {
    jsonlite::read_json(app_config_path)
  },
  error = function(e) {
    message("An error occurred reading config: ", e$message)
    NULL
  }
)

# Convert NULL to NA recursively
convert_null_to_na <- function(x) {
  if (is.null(x)) {
    return(NA)
  }
  if (is.list(x)) {
    lapply(x, convert_null_to_na)
  } else {
    x
  }
}
default_settings <- lapply(default_settings, convert_null_to_na)

# Helper modules
source("utils/com_analysis_input_data.R")
source("utils/com_analysis_helpers.R")
source("utils/com_analysis_download.R")
source("utils/general_helpers.R")
source("utils/settings_utils.R")
source("utils/kinetic_helpers.R")
source("utils/button_state_helpers.R")
source("utils/doe_seed_data_helpers.R")
source("utils/input_help.R")
source("utils/report_pdf.R")   # reusable pure-R (cairo_pdf/grid) "Export Results as PDF" toolkit
source("utils/report_module.R")   # generic section-based PDF builder + shared Export dropdown (built on report_pdf.R)
source("utils/sol_char_export.R")   # Solute Characterization PDF/CSV export (built on report_pdf.R)
source("utils/cosolv_export.R")   # Co-Solvent Selection PDF export (built on report_pdf.R)
source("utils/comp_export.R")   # Co-Solvent Comparison PDF export (all graphs; built on report_pdf.R)
source("utils/lle_export.R")   # Liquid-Liquid Extraction PDF export (plots + tables; built on report_pdf.R)
source("utils/sfe_seed_data_helpers.R")
source("utils/eos_seed_data_helpers.R")
source("utils/eos_column_export.R")
source("utils/doe_design_export.R")   # DOE Design PDF export (design matrix + confounding; built on report_pdf.R)
source("utils/eos_phase_export.R")   # Phase Behaviour PDF export (flash + P-x,y + locus; built on report_pdf.R)
source("utils/exp_db_helpers.R")
source("utils/cosmo_similarity.R")   # COSMO DB membership + structural-similarity suggestions (Solute Characterization)
source("utils/cs25_bridge.R")   # CS25 (JCOSMO) local bridge engine for LLE (auto-disabled where Java/JCOSMO absent)
source("utils/lle_extended_solvents.R")   # AMS-style extended solvent library (auto-search pool) for LLE
source("utils/lle_worker.R")   # self-contained flash/optimize computation for the cancellable background worker

# Global settings manager
source("utils/global_settings_manager.R")
source("utils/project_file.R")   # .scproj project files: save / open the whole workspace
source("utils/units.R")          # display-unit preference (pressure / temperature) and conversions
source("utils/project_report.R") # combined PDF report of all modules (Project menu)


# Global settings modal
source("ui_modules/global_settings_modal_ui.R")
source("server_modules/global_settings_modal_server.R")

# Cost analysis modules
source("ui_modules/com_analysis_ui.R")
source("server_modules/com_analysis_server.R")

# Solubility & Fractionation modules
source("ui_modules/sfe_sol_char_ui.R")
source("server_modules/sfe_sol_char_server.R")

source("ui_modules/sfe_misc_comp_ui.R")
source("server_modules/sfe_misc_comp_server.R")

source("ui_modules/sfe_aux_tool_ui.R")
source("server_modules/sfe_aux_tool_server.R")

source("ui_modules/sfe_misc_opt_ui.R")
source("server_modules/sfe_misc_opt_server.R")

source("ui_modules/sfe_sep_cascade_ui.R")
source("server_modules/sfe_sep_cascade_server.R")
source("ui_modules/lle_ui.R")
source("server_modules/lle_server.R")

# DOE modules
source("ui_modules/doe_design_ui.R")
source("server_modules/doe_design_server.R")
source("ui_modules/doe_analysis_ui.R")
source("server_modules/doe_analysis_server.R")
source("ui_modules/doe_desir_ui.R")
source("server_modules/doe_desir_server.R")


# Kinetic modules
source("ui_modules/kinetic_tws_ui.R")
source("server_modules/kinetic_tws_server.R")
source("ui_modules/kinetic_bic_ui.R")
source("server_modules/kinetic_bic_server.R")
source("ui_modules/kinetic_aux_tool_ui.R")
source("server_modules/kinetic_aux_tool_server.R")

# Process Simulation modules (GC/GCA-EOS phase equilibria + columns)
source("ui_modules/eos_components_ui.R")
source("server_modules/eos_components_server.R")
source("ui_modules/eos_phase_ui.R")
source("server_modules/eos_phase_server.R")
source("ui_modules/eos_column_ui.R")
source("server_modules/eos_column_server.R")
# Run Database (extraction runs: conditions, lots, yield curves)
source("ui_modules/run_db_ui.R")
# Kinetics: model library, scale-up, subcritical-water temperature/time window
source("ui_modules/kin_lib_ui.R")
source("server_modules/kin_lib_server.R")
source("ui_modules/kin_scaleup_ui.R")
source("server_modules/kin_scaleup_server.R")
source("ui_modules/swe_window_ui.R")
source("server_modules/swe_window_server.R")
source("server_modules/run_db_server.R")



# Intro modules
source("intro/intro_general.R")




# Initialize translation. merge_translation_jsons() rebuilds translation.json from the per-module JSONs and
# writes it into the app folder; on a read-only install keep the shipped (already merged) translation.json.
# The desktop build (SUPERCRIT_DESKTOP=1) always ships an already-merged file, so it never rewrites it.
tryCatch(
  if (!identical(Sys.getenv("SUPERCRIT_DESKTOP"), "1") && file.access("./www/i18n", 2) == 0)
    merge_translation_jsons(dir_path = "./www/i18n/", output_filename = "translation.json"),
  error = function(e) message("Could not refresh translation.json (", conditionMessage(e), "); using the shipped copy.")
)
i18n <- Translator$new(translation_json_path = "./www/i18n/translation.json")
i18n$set_translation_language("en")

# Append a version query (the file's mtime) to a www asset URL so the browser refetches it whenever the
# file changes — otherwise an updated logo keeps showing the stale, same-named cached image.
.asset_v <- function(f) paste0(f, "?v=", tryCatch(as.integer(file.mtime(file.path("www", f))), error = function(e) "1"))

# Main UI
ui <- dashboardPage(
  skin = "green",
  dashboardHeader(
    title = tags$a(
      href = "#", onclick = "Shiny.setInputValue('show_about', Math.random())",
      style = "color: inherit; text-decoration: none; cursor: pointer;",
      # supeRcrit brand logo (replaces the plain "supeRcrit" text) on a white badge so the dark logotype
      # stays legible against the green header.
      tags$img(src = .asset_v("supercrit-logo.png"), alt = "supeRcrit",
               style = "height:44px; vertical-align:middle;")   # sits on the white .logo cell (CSS below); no badge
    ),
     tags$li(
      class = "dropdown",
      div(
        style = "display: inline-block; /* div'i satır içi blok yapar */
                 background-color: rgba(255, 255, 255, 0.8); /* Yarı saydam beyaz veya header rengine yakın bir renk */
                 padding: 5px 10px; /* Kenarlara biraz boşluk ekler */
                 border-radius: 8px; /* Köşeleri yumuşatır */
                 margin-top: 7px; margin-right: 5px; /* Konumlandırma */
                 vertical-align: middle;
                 /*box-shadow: 0 0 5px rgba(0, 0, 0, 0.2); Hafif bir gölge ekler */",
        tags$a(
          href = "https://www.altraflora.com",
          target = "_blank",
          tags$img(
            src = .asset_v("altraflora-15-min.png"),
            style = "max-height:200px; max-width:200px; display: inline-block; vertical-align: middle;"
            # Resme artık box-shadow veya border-radius uygulamaya gerek yok
          ),
          class = "dropdown-toggle"
          # Eğer linkin kendi text rengi varsa, onu şeffaf veya aynı renk yapabilirsiniz
          # style = "color: transparent;" # Linkin altında bir metin olmadığından gerek olmayabilir
        )
      )
    ),
    tags$li(
      class = "dropdown",
      div(
        style = "display: inline-block; float: left;margin-top:15px;margin-right:10px;",
        actionButton("intro_general", i18n$t("Intro"), icon = icon("info-circle"), class = "btn-secondary")
      )
    ),
    tags$li(
      class = "dropdown",
      div(
        style = "display: inline-block; float: left;margin-top:15px;margin-right:10px;",
        div(class = "btn-group",
          tags$button(type = "button", class = "btn btn-secondary dropdown-toggle", `data-toggle` = "dropdown",
            `aria-haspopup` = "true", `aria-expanded` = "false",
            icon("folder-open"), " ", i18n$t("Project"), " ", tags$span(class = "caret")),
          tags$ul(class = "dropdown-menu dropdown-menu-right",
            tags$li(downloadLink("project_save", tagList(icon("floppy-disk"), " ", i18n$t("Save Project")),
              style = "padding: 5px 15px; display: block;")),
            tags$li(actionLink("project_open", tagList(icon("folder-open"), " ", i18n$t("Open Project")),
              style = "padding: 5px 15px; display: block;")),
            tags$li(class = "divider"),
            tags$li(downloadLink("project_report", tagList(icon("file-pdf"), " ", i18n$t("Project report (PDF)")),
              style = "padding: 5px 15px; display: block;"))))
      )
    ),
    tags$li(
      class = "dropdown",
      div(
        style = "display: inline-block; float: left;margin-top:15px;margin-right:10px;",
        uiOutput("settings_button_ui")
      )
    ),
    tags$li(
      class = "dropdown",
      div(
        id = "language_picker_wrapper",
        style = "display: inline-block; float: left;margin-top:15px;margin-right:5px;",
        pickerInput(
          inputId = "selected_language",
          label = NULL,
          choices = setNames(i18n$get_languages(), c("English", "Русский", "Türkçe")), # Dil isimlerini görünür yapın
          selected = i18n$get_key_translation(),
          width = "100%",
          options = list(
            style = "btn-secondary",
            size = 5,
            `icon-base` = "fa"
          )
        )
      )
    )
  ),
  dashboardSidebar(
    sidebarMenu(
      id = "main_menu",

      # Cost Analysis
      menuItem(textOutput("menu_cost_analysis", inline = TRUE), tabName = "com_analysis", icon = icon("calculator")),
      # Solubility & Fractionation
      menuItem(
        text = textOutput("menu_sfe_co_sel", inline = TRUE),
        icon = icon("flask"),
        tabName = "sfe_co_sel_main", # tabName for the main Solubility & Fractionation menu
        menuSubItem(textOutput("menu_solute_characterization", inline = TRUE), tabName = "solute_characterization", icon = icon("atom")),
        menuSubItem(textOutput("menu_miscibility_optimization", inline = TRUE), tabName = "miscibility_optimization", icon = icon("flask")),
        menuSubItem(textOutput("menu_miscibility_comparison", inline = TRUE), tabName = "miscibility_comparison", icon = icon("balance-scale")),
        # PARKED 2026-11-06 (intentional, user-confirmed): the Separator Cascade is hidden from the menu
        # while its mass-balance fractionation is considered too finicky/inaccurate to expose. The tabItem +
        # server (sep_cascade_server) remain wired below, so re-enabling is just uncommenting this one line.
        # menuSubItem(textOutput("menu_sep_cascade", inline = TRUE), tabName = "sep_cascade", icon = icon("layer-group")),
        menuSubItem(textOutput("menu_lle", inline = TRUE), tabName = "lle", icon = icon("droplet")),
        menuSubItem(textOutput("menu_auxiliary_tools", inline = TRUE), tabName = "auxiliary_tools", icon = icon("toolbox"))
      ),
      # DOE
      menuItem(
        text = textOutput("menu_doe", inline = TRUE),
        icon = icon("project-diagram"), tabName = "doe_main",
        menuSubItem(textOutput("menu_doe_design", inline = TRUE), tabName = "doe_design", icon = icon("project-diagram")),
        menuSubItem(textOutput("menu_doe_analysis", inline = TRUE), tabName = "doe_analysis", icon = icon("chart-line")),
        menuSubItem(textOutput("menu_doe_desir", inline = TRUE), tabName = "doe_desir", icon = icon("star"))
      ),
      # Kinetic Modeling
      menuItem(
        text = textOutput("menu_kinetic_modeling", inline = TRUE),
        icon = icon("flask"),
        tabName = "kinetic_main",
        menuSubItem(textOutput("menu_kinetic_tws", inline = TRUE), tabName = "kinetic_tws", icon = icon("wave-square")),
        menuSubItem(uiOutput("menu_kinetic_bic", inline = TRUE), tabName = "kinetic_bic", icon = icon("atom")),
        menuSubItem(textOutput("menu_kin_lib", inline = TRUE), tabName = "kin_lib", icon = icon("chart-line")),
        menuSubItem(textOutput("menu_kin_scaleup", inline = TRUE), tabName = "kin_scaleup", icon = icon("up-right-and-down-left-from-center")),
        menuSubItem(textOutput("menu_swe_window", inline = TRUE), tabName = "swe_window", icon = icon("temperature-half")),
        menuSubItem(textOutput("menu_kinetic_aux_tool", inline = TRUE), tabName = "kinetic_aux_tool", icon = icon("calculator"))
      ),
      # Process Simulation (GC/GCA-EOS phase equilibria & fractionation columns)
      menuItem(
        text = textOutput("menu_process_sim", inline = TRUE),
        icon = icon("flask-vial"),
        tabName = "process_sim_main",
        menuSubItem(textOutput("menu_eos_components", inline = TRUE), tabName = "eos_components", icon = icon("atom")),
        menuSubItem(textOutput("menu_eos_phase", inline = TRUE), tabName = "eos_phase", icon = icon("chart-area"))
        # PARKED 2026-11-06: the Fractionation Column is hidden from the menu (tabItem + eos_column_server stay
        # wired below; re-enable by restoring the comma after eos_phase above and uncommenting the next line).
        # , menuSubItem(textOutput("menu_eos_column", inline = TRUE), tabName = "eos_column", icon = icon("layer-group"))
      ),

      # Run Database
      menuItem(textOutput("menu_run_db", inline = TRUE), tabName = "run_db", icon = icon("database"))
    )
  ),
  dashboardBody(
    shiny.i18n::usei18n(i18n),
    introjsUI(),
    useShinyjs(),
    use_waiter(),
    waiter_show_on_load(
      html = tagList(
        div(style = "text-align:center;color:white",
            # supeRcrit brand logo (replaces the "supeRcrit is loading..." text) on a white badge so the
            # dark logotype reads against the green splash; the spinner below still signals loading.
            tags$img(src = .asset_v("supercrit-logo.png"), alt = "supeRcrit",
                     style = "height:120px; background:#fff; padding:16px 28px; border-radius:12px; box-shadow:0 2px 12px rgba(0,0,0,0.18);"),
            div(style = "margin-top:24px;", waiter::spin_ellipsis())
        )
      ),
      color = "#00a65a"
    ),
    tags$head(
      # Top-left brand cell: a clean WHITE panel (the dark supeRcrit logo reads on white) instead of the
      # default green square with a crammed badge. The green navbar is ~64px tall (its right-hand
      # custom-menu/AltraFlora logo drives the height), so the logo cell is grown to match via MIN-height
      # (only ever grows — never `height`/`max-height`, which would clip the navbar's floated content and
      # collapse the layout width, as happened before). Both logo + navbar share min-height:64px so their
      # bottom edges line up exactly; the (absolutely-positioned) sidebar's top padding is pushed to 64px so
      # its first menu item still sits just below the taller brand panel. Header is non-fixed → content
      # reflows below on its own.
      tags$style(HTML(paste0(
        ".skin-green .main-header .logo, .skin-green .main-header .logo:hover { background-color:#ffffff !important; }",
        ".skin-green .main-header .logo, .skin-green .main-header .navbar { min-height:64px !important; }",
        ".skin-green .main-header .logo { line-height:64px !important; }",
        ".skin-green .main-sidebar { padding-top:64px !important; }"))),
      tags$link(rel = "stylesheet", type = "text/css", href = "css/fileInput.css"),
      tags$link(rel = "stylesheet", type = "text/css", href = "css/disabled_tabs.css"),
      tags$link(rel = "stylesheet", type = "text/css", href = "css/box_header_help.css"),
      tags$link(rel = "stylesheet", type = "text/css", href = "css/tooltip_cursor.css"),
      tags$link(rel = "stylesheet", type = "text/css", href = "css/input_helper.css"),
      tags$link(rel = "stylesheet", type = "text/css", href = "css/a11y.css"),   # keyboard focus ring, skip link, reduced motion
      tags$script(src = "js/global_settings_manager.js"),
      tags$script(src = "js/tab_controls.js"),
      tags$script(src = "js/accordion_expand_collapse.js"),
      tags$script(src = "js/help_i18n.js"),
      tags$script(src = "js/help_perf.js"),   # replaces shinyhelper's stacking per-icon click rebinding with one delegated handler
      tags$script(src = "js/pdf_font.js"),   # Unicode font for the DataTables per-table PDF export (symbols)
      tags$script(src = "js/a11y.js")   # html lang, accessible names for icon-only buttons, announced notifications
    ),
    
    


    # KaTeX CSS and JS - served from the app's own www/katex (KaTeX 0.16.9, MIT; byte-identical to the
    # jsdelivr files, verified against their SRI hashes) so equations also render offline / behind proxies.
    tags$head(
      tags$link(rel = "stylesheet", href = "katex/katex.min.css"),
      tags$script(src = "katex/katex.min.js"),
      # KaTeX auto-render extension — used to typeset math inside help modals (see the shown.bs.modal
      # handler below). KaTeX is already loaded app-wide and is orders of magnitude faster than MathJax,
      # whose observe_helpers(withMathJax=TRUE) full-DOCUMENT re-typeset made every help modal take
      # several seconds on this all-tabs-in-DOM dashboard.
      tags$script(src = "katex/contrib/auto-render.min.js"),
      # Typeset math ONLY inside a modal as it opens (help modals especially), instead of MathJax walking
      # the entire dashboard. Scoped to e.target (the .modal element) so it is near-instant.
      tags$script(HTML("
        $(document).on('shown.bs.modal', function(e){
          if (typeof renderMathInElement === 'function') {
            try {
              // Delimiters mirror MathJax's defaults ($$ / \\[ display, \\( inline). Single '$' is
              // intentionally omitted: it was never enabled under the old MathJax config either, and
              // enabling it would mis-parse literal '$' currency amounts in non-help modals as math.
              renderMathInElement(e.target, {
                delimiters: [
                  {left: '$$', right: '$$', display: true},
                  {left: '\\\\[', right: '\\\\]', display: true},
                  {left: '\\\\(', right: '\\\\)', display: false}
                ],
                throwOnError: false
              });
            } catch(err) { console.log('KaTeX modal render error:', err); }
          }
        });
      ")),
       tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
    ),
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "css/sidebar_menu.css")
    ),
    # Detect browser language and send to Shiny
    tags$script("
      $(document).on('shiny:connected', function(event) {
        var browserLang = navigator.language || navigator.userLanguage;
        var langCode = browserLang.toLowerCase().split('-')[0];

        // Map browser language to supported languages
        var supportedLangs = {
          'en': 'en',
          'ru': 'ru',
          'tr': 'tr'
        };

        // Default to English if language not supported
        var selectedLang = supportedLangs[langCode] || 'en';

        Shiny.setInputValue('browser_language', selectedLang);
      });
    "),
    # Global JavaScript handler for custom messages
    tags$script("
      Shiny.addCustomMessageHandler('refreshSavedDesigns', function(message) {
        // Trigger refresh in DOE Analysis module
        Shiny.setInputValue('doe_analysis-refresh_designs', Math.random());
      });
      Shiny.addCustomMessageHandler('toggleField', function(message) {
        var el = document.getElementById(message.id);
        if(el) {
          if(message.disabled) {
            el.dataset.savedValue = el.value;
            el.value = '';
            el.disabled = true;
            el.style.backgroundColor = '#e9ecef';
            el.placeholder = message.placeholder || '';
            el.type = 'text';
          } else {
            if(el.type === 'text') el.type = 'number';
            el.disabled = false;
            el.style.backgroundColor = '';
            el.placeholder = '';
            if(el.dataset.savedValue && !el.value) {
              el.value = el.dataset.savedValue;
              $(el).trigger('change');
            }
          }
        }
      });
      Shiny.addCustomMessageHandler('updateFlowLabel', function(msg) {
        var wrapper = document.getElementById(msg.wrapper_id);
        if(!wrapper) return;
        var label = wrapper.querySelector('label.control-label span');
        if(label) {
          var helpIcon = label.querySelector('.shinyhelper-container, [data-modal-size]');
          var helpHtml = helpIcon ? helpIcon.outerHTML : '';
          label.innerHTML = msg.label + ' ' + helpHtml;
        }
        var btn = document.getElementById(msg.btn_id);
        if(btn) {
          btn.textContent = msg.badge_text;
          btn.style.backgroundColor = msg.badge_color;
        }
      });
      Shiny.addCustomMessageHandler('switchLoadToFeed', function(msg) {
        var wrapper = document.getElementById(msg.wrapper_id);
        if(!wrapper) return;
        var label = wrapper.querySelector('label.control-label');
        if(!label) return;
        var helpIcon = label.querySelector('.shinyhelper-container, [data-modal-size]');
        var helpHtml = helpIcon ? helpIcon.outerHTML : '';
        var badge = '<button id=\"' + msg.btn_id + '\" type=\"button\" class=\"btn btn-default action-button btn-xs\" ' +
          'style=\"font-size:10px;padding:1px 5px;border-radius:3px;background-color:' + msg.badge_color +
          ';color:white;margin-left:auto;font-weight:normal;border:none;\">' + msg.badge_text + '</button>';
        label.innerHTML = '<span>' + msg.label + ' ' + helpHtml + '</span>' + badge;
        label.style.display = 'flex';
        label.style.alignItems = 'center';
        label.style.justifyContent = 'space-between';
        label.style.width = '100%';
      });
      Shiny.addCustomMessageHandler('switchLoadToLoad', function(msg) {
        var wrapper = document.getElementById(msg.wrapper_id);
        if(!wrapper) return;
        var label = wrapper.querySelector('label.control-label');
        if(!label) return;
        var helpIcon = label.querySelector('.shinyhelper-container, [data-modal-size]');
        var helpHtml = helpIcon ? helpIcon.outerHTML : '';
        label.innerHTML = '<span>' + msg.label + ' ' + helpHtml + '</span>';
        label.style.display = '';
        label.style.justifyContent = '';
      });
    "),
    tags$head(
  tags$style(HTML("
    /* shinyWidgets checkboxGroupButtons vertical fix */
    .sw-dropdown-content .btn-group-vertical,
    .btn-group-container-sw .btn-group {
      display: block !important;
          text-align: left !important;
      padding-left: 15px !important;
    }
    .sw-dropdown-content .btn-group-vertical > .btn,
    .btn-group-container-sw .btn-group > .btn,
    .btn-group-container-sw .btn-group > label.btn {
      display: block !important;
      width: 100% !important;
      float: none !important;
          text-align: left !important;
      padding-left: 15px !important;
    }

    /* Fix for long button text overflow (multi-language support) */
    .btn-block {
      white-space: normal !important;
      word-wrap: break-word !important;
      overflow-wrap: break-word !important;
      height: auto !important;
      min-height: 34px !important;
      padding-top: 6px !important;
      padding-bottom: 6px !important;
      line-height: 1.3 !important;
    }

  "))
),
    



    # KaTeX rendering for DataTables
    tags$script(HTML("
  // Render KaTeX after DataTable is drawn
  $(document).on('draw.dt', function(e, settings) {
    // Find all elements with $$ markers (KaTeX format)
    $('table').find('td, th').each(function() {
      var text = $(this).html();
      if(text && typeof text === 'string') {
        // Handle $$ delimited math
        if(text.indexOf('$$') !== -1) {
          var matches = text.match(/(\\$\\$[^\\$]+\\$\\$)/g);
          if(matches) {
            var newtext = text;
            for(var i = 0; i < matches.length; i++) {
              var code = matches[i].slice(2, -2); // Remove $$ delimiters
              try {
                var rendered = katex.renderToString(code, {throwOnError: false});
                newtext = newtext.replace(matches[i], rendered);
              } catch(e) {
                console.log('KaTeX error for ' + code + ':', e);
              }
            }
            $(this).html(newtext);
          }
        }
        // Keep existing %% support for backward compatibility
        if(text.indexOf('%%') !== -1) {
          var matches = text.match(/(%%[^%]+%%)/g);
          if(matches) {
            var newtext = text;
            for(var i = 0; i < matches.length; i++) {
              var code = matches[i].slice(2, -2);
              try {
                var rendered = katex.renderToString(code, {throwOnError: false});
                newtext = newtext.replace(matches[i], rendered);
              } catch(e) {
                console.log('KaTeX error for ' + code + ':', e);
              }
            }
            $(this).html(newtext);
          }
        }
      }
    });
  });

  // Also render on initial load
  $(document).ready(function() {
    setTimeout(function() {
      $('table').find('td, th').each(function() {
        var text = $(this).html();
        if(text && typeof text === 'string') {
          // Handle both $$ and %% formats
          if(text.indexOf('$$') !== -1) {
            var matches = text.match(/(\\$\\$[^\\$]+\\$\\$)/g);
            if(matches) {
              var newtext = text;
              for(var i = 0; i < matches.length; i++) {
                var code = matches[i].slice(2, -2);
                try {
                  var rendered = katex.renderToString(code, {throwOnError: false});
                  newtext = newtext.replace(matches[i], rendered);
                } catch(e) {
                  console.log('KaTeX error for ' + code + ':', e);
                }
              }
              $(this).html(newtext);
            }
          }
          if(text.indexOf('%%') !== -1) {
            var matches = text.match(/(%%[^%]+%%)/g);
            if(matches) {
              var newtext = text;
              for(var i = 0; i < matches.length; i++) {
                var code = matches[i].slice(2, -2);
                try {
                  var rendered = katex.renderToString(code, {throwOnError: false});
                  newtext = newtext.replace(matches[i], rendered);
                } catch(e) {
                  console.log('KaTeX error for ' + code + ':', e);
                }
              }
              $(this).html(newtext);
            }
          }
        }
      });
    }, 500);
  });
")),
    tabItems(
      tabItem(
        tabName = "com_analysis",
        com_analysis_ui("com_analysis", default_settings$com_analysis, i18n)
      ),
      tabItem(
        tabName = "doe_design",
        doe_design_ui("doe_design", default_settings$doe_design, i18n)
      ),
      tabItem(
        tabName = "doe_analysis",
        doe_analysis_ui("doe_analysis", default_settings$doe_analysis, i18n)
      ),
      tabItem(
        tabName = "doe_desir",
        doe_desir_ui("doe_desir", default_settings$doe_desir, i18n)
      ),
      tabItem(
        tabName = "kinetic_tws",
        kinetic_tws_ui("kinetic_tws", default_settings$kinetic_tws, i18n)
      ),
      tabItem(
        tabName = "kinetic_bic",
        kinetic_bic_ui("kinetic_bic", default_settings$kinetic_bic, i18n)
      ),
      tabItem(
        tabName = "kinetic_aux_tool",
        kinetic_aux_tool_ui("kinetic_aux_tool", default_settings$kinetic_aux_tool, i18n)
      ),
      tabItem(
        tabName = "eos_components",
        eos_components_ui("eos_components", default_settings$eos_components, i18n)
      ),
      tabItem(
        tabName = "eos_phase",
        eos_phase_ui("eos_phase", default_settings$eos_phase, i18n)
      ),
      tabItem(
        tabName = "eos_column",
        eos_column_ui("eos_column", default_settings$eos_column, i18n)
      ),
      tabItem(
        tabName = "solute_characterization",
        solute_characterization_ui("solute_characterization", default_settings$solute_characterization, i18n)
      ),
      tabItem(
        tabName = "miscibility_optimization",
        miscibility_optimization_ui("miscibility_optimization", default_settings$miscibility_optimization, i18n)
      ),
      tabItem(
        tabName = "miscibility_comparison",
        miscomp_ui("miscibility_comparison", default_settings$miscibility_comparison, i18n)
      ),
      tabItem(
        tabName = "sep_cascade",
        sep_cascade_ui("sep_cascade", default_settings$sep_cascade, i18n)
      ),
      tabItem(
        tabName = "lle",
        lle_ui("lle", default_settings$lle, i18n)
      ),
      tabItem(
        tabName = "auxiliary_tools",
        auxiliary_tools_ui("auxiliary_tools", default_settings$auxiliary_tools, i18n)
      ),
      tabItem(tabName = "kin_lib", kin_lib_ui("kin_lib", default_settings$kin_lib, i18n)),
      tabItem(tabName = "kin_scaleup", kin_scaleup_ui("kin_scaleup", default_settings$kin_scaleup, i18n)),
      tabItem(tabName = "swe_window", swe_window_ui("swe_window", default_settings$swe_window, i18n)),
      tabItem(
        tabName = "run_db",
        run_db_ui("run_db", default_settings$run_db, i18n)
      )
    )
  )
)

# Main Server
server <- function(input, output, session) {
  withMathJax()
  shinyjs::useShinyjs()

  # Start module chosen with run_app("<tab>") (default: the first sidebar item)
  start_tab <- getOption("supercrit.start_tab")
  if (is.character(start_tab) && length(start_tab) == 1 && nzchar(start_tab) && start_tab != "com_analysis") {
    session$onFlushed(function() shinydashboard::updateTabItems(session, "main_menu", start_tab), once = TRUE)
  }

  # About dialog
  observeEvent(input$show_about, {
    pkg_version <- tryCatch(
      as.character(utils::packageVersion("supeRcrit")),
      error = function(e) "0.95.0"
    )
    showModal(modalDialog(
      title = tags$div(
        style = "display: flex; align-items: center; gap: 10px;",
        tags$strong("supeRcrit"),
        tags$span(paste0("v", pkg_version),
                  style = "font-size: 13px; color: #888; font-weight: normal;")
      ),
      tags$div(
        style = "text-align: center; padding: 10px 0;",
        tags$p(style = "font-size: 14px; margin-bottom: 15px;",
          i18n$t("Process design software for supercritical fluid and subcritical water extraction.")),
        tags$hr(),
        tags$p(style = "margin-bottom: 5px;",
          tags$strong(i18n$t("Developer:")), " Deniz Can K\u00f6seo\u011flu"),
        tags$p(style = "margin-bottom: 5px;",
          tags$strong(i18n$t("Company:")), " AltraFlora Natural Extracts Inc."),
        tags$p(style = "margin-bottom: 5px; font-size: 12px; color: #888;",
          "AltraFlora Do\u011fal Bitki \u00dcr\u00fcnleri San. ve Tic. A.\u015e."),
        tags$p(style = "margin-bottom: 5px;",
          tags$strong(i18n$t("Website:")), " ",
          tags$a(href = "https://www.altraflora.com", target = "_blank", "www.altraflora.com")),
        tags$p(style = "margin-bottom: 5px;",
          tags$strong(i18n$t("Contact:")), " ",
          tags$a(href = "mailto:denizcan@altraflora.com", "denizcan@altraflora.com")),
        tags$hr(),
        tags$p(style = "font-size: 12px; color: #888; margin-top: 10px;",
          paste0("\u00a9 ", format(Sys.Date(), "%Y"), " AltraFlora Natural Extracts Inc. ", i18n$t("All rights reserved.")))
      ),
      footer = modalButton(i18n$t("Close")),
      easyClose = TRUE,
      size = "s"
    ))
  })

  # Initialize shinyhelper. withMathJax is intentionally FALSE: shiny::withMathJax wraps each markdown help
  # modal in a FULL-DOCUMENT MathJax re-typeset (MathJax.Hub.Queue(["Typeset", MathJax.Hub])) plus a first-use
  # CDN download — on this dashboard every tab module lives in the DOM at once, so that walk took ~10s on every
  # help-icon click. Math in help modals is now typeset by the KaTeX auto-render shown.bs.modal handler
  # (UI head), scoped to just the modal element, so help opens near-instantly.
  observe_helpers(help_dir = "help_mds", withMathJax = FALSE)

  # Set language based on browser detection
  observeEvent(input$browser_language, {
    req(input$browser_language)
    shiny.i18n::update_lang(input$browser_language)
    i18n$set_translation_language(input$browser_language)
    updatePickerInput(session, "selected_language", selected = input$browser_language)
    updateActionButton(session, "intro_general", label = i18n$t("Intro"))
  }, once = TRUE, priority = 1000)

     tablang <- reactive({
      list(
        sDecimal = i18n$t("."),
        sInfoThousands = i18n$t(","),
        sProcessing = i18n$t("Processing..."),
        sSearch = i18n$t("Search:"),
        sLengthMenu = i18n$t("Show _MENU_ entries"),
        sInfo = i18n$t("Showing _START_ to _END_ of _TOTAL_ entries"),
        sInfoEmpty = i18n$t("Showing 0 to 0 of 0 entries"),
        sInfoFiltered = i18n$t("(filtered from _MAX_ total entries)"),
        sInfoPostFix = "",
        sLoadingRecords = i18n$t("Loading..."),
        sZeroRecords = i18n$t("No matching records found"),
        sEmptyTable = i18n$t("No data available in table"),
        oPaginate = list(
          sFirst = i18n$t("First"), sPrevious = i18n$t("Previous"),
          sNext = i18n$t("Next"), sLast = i18n$t("Last")
        ),
        oAria = list(
          sSortAscending = i18n$t(": activate to sort column ascending"),
          sSortDescending = i18n$t(": activate to sort column descending")
        ),
        buttons = list(
          copy = i18n$t("Copy"),
          copyTitle = i18n$t("Copy to clipboard"),
          copySuccess = list(
            `_` = i18n$t("%d rows copied"),
            `1` = i18n$t("1 row copied")
          )
        ))
    })

  #
  observeEvent(input$selected_language, {
    shiny.i18n::update_lang(input$selected_language)
    i18n$set_translation_language(input$selected_language)
    updateActionButton(session, "intro_general", label = i18n$t("Intro"))
  })


  output$menu_cost_analysis <- renderText({
    i18n$t("Cost Analysis")
  })

  output$menu_doe_design <- renderText({
    i18n$t("DOE Design")
  })

  output$menu_doe_analysis <- renderText({
    i18n$t("DOE Analysis")
  })

  output$menu_doe <- renderText({
    i18n$t("Design of Experiments")
  })

  output$menu_doe_desir <- renderText({
    i18n$t("Desirability Function")
  })

  output$menu_kinetic_modeling <- renderText({
    i18n$t("Kinetic Modeling")
  })

  output$menu_kinetic_tws <- renderText({
    i18n$t("Two-Site Desorption")
  })

  output$menu_kinetic_bic <- renderText({
    i18n$t("Broken-And-Intact Cells")
  })

  output$menu_kin_lib <- renderText(i18n$t("Model Library"))
  output$menu_kin_scaleup <- renderText(i18n$t("Scale-up"))
  output$menu_swe_window <- renderText(i18n$t("SWE Temperature Window"))

  output$menu_kinetic_aux_tool <- renderText({
    i18n$t("Auxiliary Tools")
  })

  output$menu_process_sim <- renderText({
    i18n$t("Process Simulation")
  })

  output$menu_eos_components <- renderText({
    i18n$t("Components & Parameters")
  })

  output$menu_run_db <- renderText({
    i18n$t("Run Database")
  })

  output$menu_eos_phase <- renderText({
    i18n$t("Phase Behaviour")
  })

  output$menu_eos_column <- renderText({
    i18n$t("Fractionation Column")
  })

  output$menu_sfe_co_sel <- renderText({
    i18n$t("Solubility & Fractionation")
  })

  output$menu_solute_characterization <- renderText({
    i18n$t("Solute Characterization")
  })

  output$settings_button_ui <- renderUI({
    actionButton("global_settings_button", i18n$t("Settings"), icon = icon("cog"), class = "btn-secondary")
  })

  output$menu_miscibility_optimization <- renderText({
    i18n$t("Co-Solvent Selection")
  })

  output$menu_miscibility_comparison <- renderText({
    i18n$t("Co-Solvent Comparison")
  })

  output$menu_sep_cascade <- renderText({
    i18n$t("Solubility & Separator Cascade")
  })

  output$menu_lle <- renderText({
    i18n$t("Liquid-Liquid Extraction")
  })

  output$menu_auxiliary_tools <- renderText({
    i18n$t("Auxiliary Tools")
  })

  # General Intro
  observeEvent(input$intro_general, {
    introjs(session, options = intro_steps_general(NULL, i18n))
  })

  # Global Settings Modal
  observeEvent(input$global_settings_button, {
    showModal(global_settings_modal_ui("global_settings", i18n))
  })

  # Global Settings Server
  global_settings_modal_server(
    "global_settings",
    main_input = input,
    main_session = session,
    default_settings = default_settings,
    i18n = i18n
  )

  # Reactive Values for inter-module communication
  # Load seed data from config files to provide initial examples (loaded on demand via "Load Example" buttons)
  seed_gcm_calculations <- load_sfe_gcm_seed_data()

  sfe_rv <- reactiveValues(
    solute_data = NULL,
    gcm_results = NULL,
    molecular_plot_data = NULL,
    comparison_list = list(),
    saved_calculations = list(),
    seed_calculations = seed_gcm_calculations  # Seed data stored separately, loaded on demand
  )

  # Process-Simulation (GC/GCA-EOS) shared store: built components are exported
  # here and consumed by the flash / column / phase-diagram tools. Seeded with
  # ready-built example components (limonene, squalene) loaded on demand.
  eos_rv <- reactiveValues(
    saved_components = list(),                 # empty until the user loads examples / from disk
    seed_components = eos_seed_components()     # pre-built examples, loaded on demand
  )

  # DOE modülleri için shared reactive values
  # Load seed data from config files to provide initial examples (loaded on demand via "Load Example" buttons)
  seed_analyses <- load_doe_analysis_seed_data()

  doe_rv <- reactiveValues(
    saved_designs = list(),
    saved_analyses = list(),
    seed_analyses = seed_analyses  # Seed data stored separately, loaded on demand
  )

  # Cross-module hand-offs ("Send to ..." buttons). Module sessions share the root session's userData,
  # so any module can read/write these without changing callModule signatures:
  #   kinetic_curve  - list(time_min, yield_pct, source, label, meta) from the Kinetic modules -> Cost Analysis
  #   doe_optimum    - list(factors (named, uncoded), responses (named), source, label) from DoE -> other modules
  #   compound       - list(name, cas, smiles, Tc, Tb, MW, source) from Solute Characterization -> Components / LLE
  session$userData$xfer <- reactiveValues(kinetic_curve = NULL, doe_optimum = NULL, compound = NULL)
  session$userData$goto_tab <- function(tab) shinydashboard::updateTabItems(session, "main_menu", tab)
  session$userData$project_hooks <- new.env(parent = emptyenv())   # see utils/project_file.R
  session$userData$report_hooks  <- new.env(parent = emptyenv())   # see utils/project_report.R

  # Combined report: every module with results, merged into one PDF (modules register via register_report())
  output$project_report <- downloadHandler(
    filename = function() paste0("supeRcrit_project_report_", format(Sys.time(), "%Y%m%d_%H%M"), ".pdf"),
    content = function(file) {
      res <- tryCatch(withProgress(message = i18n$t("Building the project report..."), value = 0, {
        build_project_report(file, session$userData$report_hooks, i18n,
                             progress = function(v, what) setProgress(v, detail = what))
      }), error = function(e) e)
      if (inherits(res, "error")) {
        showNotification(i18n$t(conditionMessage(res)), type = "error", duration = 8)
        stop(conditionMessage(res))
      }
      if (length(res$failed))
        showNotification(paste(i18n$t("The report of these modules could not be generated:"), paste(res$failed, collapse = ", ")),
                         type = "warning", duration = 8)
    })

  # ---- Project files (.scproj): every module's inputs + the shared stores + module-registered data ----
  project_stores <- function() list(
    sfe_saved_calculations = sfe_rv$saved_calculations,
    eos_saved_components   = eos_rv$saved_components,
    doe_saved_designs      = doe_rv$saved_designs,
    doe_saved_analyses     = doe_rv$saved_analyses,
    xfer = list(kinetic_curve = session$userData$xfer$kinetic_curve,
                doe_optimum = session$userData$xfer$doe_optimum))
  output$project_save <- downloadHandler(
    filename = function() paste0("supeRcrit_project_", format(Sys.time(), "%Y%m%d_%H%M"), ".scproj"),
    content = function(file) {
      hk <- project_collect_hooks(session$userData$project_hooks)
      write_project_file(file, collect_global_settings(input, default_settings), isolate(project_stores()), hk$data)
      if (length(hk$failed))
        showNotification(paste(i18n$t("Some module data could not be saved:"), paste(hk$failed, collapse = ", ")),
                         type = "warning", duration = 8)
    })
  observeEvent(input$project_open, {
    showModal(modalDialog(
      title = i18n$t("Open Project"), easyClose = TRUE,
      tags$p(style = "color:#6c757d;", i18n$t("Opening a project replaces the current inputs and saved items in every module.")),
      fileInput("project_file", NULL, accept = ".scproj", buttonLabel = i18n$t("Browse..."), placeholder = "*.scproj"),
      footer = modalButton(i18n$t("Cancel"))))
  })
  observeEvent(input$project_file, {
    pf <- input$project_file; req(pf$datapath)
    pr <- tryCatch(read_project_file(pf$datapath), error = function(e) e)
    if (inherits(pr, "error")) { showNotification(i18n$t(conditionMessage(pr)), type = "error", duration = 8); return() }
    removeModal()
    # Every module must be running (inputs rendered, project hooks registered) before it can be restored:
    # start them all, then apply after the next flush has sent their inputs to the browser.
    session$userData$start_all_modules()
    session$onFlushed(function() isolate({
      if (length(pr$settings)) with_settings_units(session, settings_units(pr$settings), function()
        tryCatch(apply_global_settings(session, pr$settings, default_settings), error = function(e) NULL))
      st <- pr$stores
      if (!is.null(st$sfe_saved_calculations)) sfe_rv$saved_calculations <- st$sfe_saved_calculations
      if (!is.null(st$eos_saved_components))   eos_rv$saved_components   <- st$eos_saved_components
      if (!is.null(st$doe_saved_designs))      doe_rv$saved_designs      <- st$doe_saved_designs
      if (!is.null(st$doe_saved_analyses))     doe_rv$saved_analyses     <- st$doe_saved_analyses
      failed <- project_restore_hooks(session$userData$project_hooks, pr$modules)
      msg <- sprintf(i18n$t("Project opened (saved %s with supeRcrit %s)."), pr$manifest$created %||% "?", pr$manifest$version %||% "?")
      showNotification(if (length(failed)) paste(msg, i18n$t("Some module data could not be restored:"), paste(failed, collapse = ", ")) else msg,
                       type = if (length(failed)) "warning" else "message", duration = 8, session = session)
    }), once = TRUE)
  })

  # ---- Module servers: initialised on demand -------------------------------------------------------
  # Initialising all modules eagerly took ~20 s per session. Each module is now started (once) when its tab
  # is first opened; the start tab is started immediately and the remaining visible modules are started one
  # per tick in the background, so every module is ready shortly after the app appears without blocking it.
  # (The parked Fractionation Column / Separator Cascade start only if their tab is ever opened.)
  module_init <- list(
    com_analysis = function() callModule(com_analysis_server, "com_analysis", default_settings$com_analysis, i18n, tablang),
    solute_characterization = function() callModule(solute_characterization_server, "solute_characterization",
                                                    default_settings$solute_characterization, i18n, tablang, sfe_rv),
    miscibility_optimization = function() callModule(miscibility_optimization_server, "miscibility_optimization",
                                                     default_settings$miscibility_optimization, i18n, tablang, sfe_rv),
    miscibility_comparison = function() callModule(miscomp_server, "miscibility_comparison",
                                                   default_settings$miscibility_comparison, i18n, tablang, sfe_rv),
    lle = function() callModule(lle_server, "lle", default_settings$lle, i18n, tablang),
    auxiliary_tools = function() callModule(auxiliary_tools_server, "auxiliary_tools",
                                            default_settings$auxiliary_tools, i18n, tablang),
    doe_design = function() callModule(doe_design_server, "doe_design", default_settings$doe_design, i18n, tablang, doe_rv),
    doe_analysis = function() callModule(doe_analysis_server, "doe_analysis", default_settings$doe_analysis, i18n, tablang,
                                         doe_rv, default_settings$behavior),
    doe_desir = function() callModule(doe_desir_server, "doe_desir", default_settings$doe_desir, i18n, tablang, doe_rv),
    kinetic_tws = function() callModule(kinetic_tws_server, "kinetic_tws", default_settings$kinetic_tws, i18n, tablang),
    kinetic_bic = function() callModule(kinetic_bic_server, "kinetic_bic", default_settings$kinetic_bic, i18n, tablang),
    kinetic_aux_tool = function() callModule(kinetic_aux_tool_server, "kinetic_aux_tool", default_settings$kinetic_aux_tool, i18n, tablang),
    eos_components = function() callModule(eos_components_server, "eos_components", default_settings$eos_components, i18n, tablang, eos_rv),
    eos_phase = function() callModule(eos_phase_server, "eos_phase", default_settings$eos_phase, i18n, tablang, eos_rv),
    eos_column = function() callModule(eos_column_server, "eos_column", default_settings$eos_column, i18n, tablang, eos_rv),
    sep_cascade = function() callModule(sep_cascade_server, "sep_cascade", default_settings$sep_cascade, i18n, tablang, sfe_rv),
    run_db = function() callModule(run_db_server, "run_db", default_settings$run_db, i18n, tablang),
    kin_lib = function() callModule(kin_lib_server, "kin_lib", default_settings$kin_lib, i18n, tablang),
    kin_scaleup = function() callModule(kin_scaleup_server, "kin_scaleup", default_settings$kin_scaleup, i18n, tablang),
    swe_window = function() callModule(swe_window_server, "swe_window", default_settings$swe_window, i18n, tablang)
  )
  parked_tabs <- c("eos_column", "sep_cascade")
  module_started <- new.env(parent = emptyenv())
  start_module <- function(tab) {
    if (!tab %in% names(module_init) || isTRUE(module_started[[tab]])) return(invisible(FALSE))
    module_started[[tab]] <- TRUE
    tryCatch(module_init[[tab]](), error = function(e)
      warning(sprintf("Module '%s' failed to start: %s", tab, conditionMessage(e)), call. = FALSE))
    restore_remembered(tab)   # remembered inputs from the last session (if enabled)
    invisible(TRUE)
  }
  session$userData$start_module <- start_module

  # ---- Remember inputs between sessions (local/desktop use only) -------------------------------------
  # The inputs of every module the user opened are saved when the session ends and restored when that
  # module next starts. Only for a local app (127.0.0.1 / localhost): on a hosted server all visitors
  # would share the same user folder. Switchable in Settings (preferences.json in the user data folder).
  prefs_file <- file.path(supercrit_user_dir(), "preferences.json")
  last_inputs_file <- file.path(supercrit_user_dir(), "last-inputs.json")
  read_json_safe <- function(p) if (file.exists(p)) tryCatch(jsonlite::read_json(p, simplifyVector = FALSE), error = function(e) NULL) else NULL
  write_json_safe <- function(x, p) {
    tmp <- paste0(p, ".tmp")
    ok <- tryCatch({ jsonlite::write_json(x, tmp, auto_unbox = TRUE, pretty = TRUE); TRUE }, error = function(e) FALSE)
    if (ok) file.rename(tmp, p) else unlink(tmp)
  }
  is_local_app <- isTRUE(isolate(session$clientData$url_hostname) %in% c("127.0.0.1", "localhost", "::1", "[::1]"))
  session$userData$remember_available <- is_local_app
  session$userData$remember_inputs <- function(value) {
    if (missing(value)) return(is_local_app && !isFALSE(read_json_safe(prefs_file)$remember_inputs))
    pr <- read_json_safe(prefs_file) %||% list(); pr$remember_inputs <- isTRUE(value); write_json_safe(pr, prefs_file)
    invisible(isTRUE(value))
  }
  last_inputs <- if (session$userData$remember_inputs()) read_json_safe(last_inputs_file) else NULL

  # Display units (pressure / temperature): preferences.json on a local app, session-only on a hosted one
  units0 <- (if (is_local_app) read_json_safe(prefs_file)$units else NULL) %||% list(P = "bar", T = "C")
  session$userData$units <- reactiveVal(list(P = units0$P %||% "bar", T = units0$T %||% "C"))
  session$userData$set_units <- function(P = NULL, T = NULL) {
    u <- isolate(session$userData$units())
    if (!is.null(P) && P %in% UNIT_CHOICES$P) u$P <- P
    if (!is.null(T) && T %in% UNIT_CHOICES$T) u$T <- T
    session$userData$units(u)
    if (is_local_app) { pr <- read_json_safe(prefs_file) %||% list(); pr$units <- u; write_json_safe(pr, prefs_file) }
    invisible(u)
  }
  restore_remembered <- function(tab) {
    st <- last_inputs[[tab]]
    if (is.null(st) || !length(st)) return(invisible())
    # values are stored as displayed: restore them only if they were saved in the current display units
    su <- st[["_units"]] %||% list(P = "bar", T = "C"); st[["_units"]] <- NULL   # older files: bar / degC
    cu <- isolate(session$userData$units())
    if (!identical(su$P, cu$P) || !identical(su$T, cu$T)) return(invisible())
    session$onFlushed(function() isolate(tryCatch(
      apply_global_settings(session, stats::setNames(list(st), tab), default_settings), error = function(e) NULL)), once = TRUE)
  }
  session$onSessionEnded(function() {
    if (!isTRUE(session$userData$remember_inputs())) return()
    opened <- intersect(ls(module_started), names(default_settings))
    if (!length(opened)) return()
    now <- tryCatch(isolate(collect_global_settings(input, default_settings)), error = function(e) NULL)
    if (is.null(now)) return()
    prev <- read_json_safe(last_inputs_file) %||% list()
    un <- isolate(session$userData$units())
    for (tb in opened) prev[[tb]] <- c(now[[tb]], list(`_units` = un))
    write_json_safe(prev, last_inputs_file)
  })
  # Start every (visible) module now, e.g. before a project or settings file is applied to their inputs
  session$userData$start_all_modules <- function() for (tb in setdiff(names(module_init), parked_tabs)) start_module(tb)

  first_tab <- getOption("supercrit.start_tab")
  if (!is.character(first_tab) || length(first_tab) != 1 || !first_tab %in% names(module_init)) first_tab <- "com_analysis"
  start_module(first_tab)
  observeEvent(input$main_menu, start_module(input$main_menu), ignoreInit = FALSE)

  # Background start-up of the remaining visible modules, one per tick, after the first screen is up
  bg_queue <- setdiff(names(module_init), c(first_tab, parked_tabs))
  observe({
    pending <- bg_queue[!vapply(bg_queue, function(tb) isTRUE(module_started[[tb]]), logical(1))]
    if (!length(pending)) return()
    invalidateLater(150)
    isolate(start_module(pending[1]))
  })

  # Hide the loading screen only after the UI has had time to paint. The menu titles, sub-menu
  # titles and language picker are i18n outputs that render progressively after the server
  # function returns; hiding immediately would briefly expose their un-styled/loading state, so
  # delay the hide to keep the overlay until they have settled. (Trimmed 2500->1000ms: by the time
  # the ~18s of module init finishes the i18n menus have long since painted, so the extra buffer was
  # pure dead time on the splash.)
  shinyjs::delay(1000, waiter_hide())
}

# Launch the app
shinyApp(ui, server)
