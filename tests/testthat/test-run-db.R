# Run Database module (inst/shiny-app/server_modules/run_db_server.R): pure helpers + module server, and the
# receiving side of its "Send to ..." hand-off in the Two-Site Desorption / Broken-and-Intact Cells modules.
# The module never touches the user's real database here: R_USER_DATA_DIR points to a temporary folder.

rdb_test_env <- function(with_modules = FALSE) {
  for (p in c("shiny", "jsonlite", "ggplot2", "plotly", "withr")) skip_if_not_installed(p)
  skip_if(shiny_app_dir == "", "Shiny app directory not found")
  # Create the folder and store its normalized (long) path. On Windows, tempdir() can be an 8.3 short path
  # (GitHub runners: C:\Users\RUNNER~1\...), and normalizePath() only expands short names for paths that
  # exist, so a not-yet-created database file would otherwise not compare equal to its folder.
  ud <- tempfile("rdb_user_"); dir.create(ud, recursive = TRUE)
  withr::local_envvar(R_USER_DATA_DIR = normalizePath(ud), .local_envir = parent.frame())
  env <- new.env()
  files <- c("utils/general_helpers.R", "server_modules/run_db_server.R")
  if (with_modules) {
    for (p in c("DT", "shinyjs", "shinyhelper", "rhandsontable", "shinydashboard", "shinyWidgets", "shinydashboardPlus"))
      skip_if_not_installed(p)
    # The kinetic modules call these packages' functions unqualified, as the app (which attaches them) does.
    # suppressWarnings: "package was built under R x.y" is not a test result.
    suppressWarnings(suppressPackageStartupMessages({
      library(shiny); library(DT); library(plotly); library(ggplot2); library(shinyjs); library(shinyhelper)
      library(rhandsontable); library(shinydashboard); library(shinyWidgets); library(shinydashboardPlus)
    }))
    files <- c("utils/general_helpers.R", "utils/input_help.R", "utils/report_pdf.R", "utils/report_module.R",
               "utils/kinetic_helpers.R", "utils/button_state_helpers.R", "utils/project_file.R",
               "server_modules/run_db_server.R", "server_modules/kinetic_tws_server.R", "server_modules/kinetic_bic_server.R")
  }
  for (f in files) source(file.path(shiny_app_dir, f), local = env)
  env
}

# A module server with its function environment captured (so tests can read its internal state), wrapped for
# testServer(). The app's modules use the legacy callModule(input, output, session, ...) signature.
rdb_module <- function(env, fun_name, key, defaults) {
  env$.cap <- new.env()
  f <- get(fun_name, envir = env)
  body(f) <- as.call(c(as.name("{"), bquote(assign(.(key), environment(), envir = .cap)), as.list(body(f))[-1]))
  environment(f) <- env
  i18n <- structure(list(t = function(x) x), class = "Translator")
  tablang <- shiny::reactive(list())
  function(id) shiny::moduleServer(id, function(input, output, session) f(input, output, session, defaults, i18n, tablang))
}
rdb_mock_session <- function() {
  s <- shiny::MockShinySession$new()
  s$userData$xfer <- shiny::reactiveValues(kinetic_curve = NULL, doe_optimum = NULL, compound = NULL)
  s$userData$goto_log <- character(0)
  s$userData$goto_tab <- function(tab) s$userData$goto_log <- c(s$userData$goto_log, tab)
  s$userData$project_hooks <- new.env(parent = emptyenv())
  s
}
rdb_defaults <- function() jsonlite::read_json(file.path(shiny_app_dir, "config/default-settings.json"), simplifyVector = TRUE)

rdb_example_run <- function(env, curve = TRUE) {
  r <- env$rdb_coerce(data.frame(date = "2026-12-01", raw_material = "Sage", process = "sfe", mass_loaded_g = 250,
                                 pressure_bar = 280, temperature_c = 50, flow = 2, flow_unit = "g/min", moisture_pct = 9,
                                 particle_size_mm = 0.4, extraction_time_min = 80, total_yield_pct = 3.1))
  if (curve) r$curve <- list(data.frame(time_min = c(0, 20, 40, 80), yield_pct = c(0, 1.5, 2.4, 3.1),
                                        solvent_kg = c(0, 0.04, 0.08, 0.16)))
  r
}

# ---- Pure helpers ------------------------------------------------------------------------------------

test_that("validation reports required fields and ranges", {
  env <- rdb_test_env()
  expect_length(env$rdb_validate(rdb_example_run(env)), 0)
  e <- env$rdb_validate(env$rdb_coerce(data.frame(date = "not a date", process = "CO2", pressure_bar = 2000, flow = 1)))
  expect_true(any(grepl("Date must be a valid date", e)))
  expect_true(any(grepl("Raw Material is required", e)))
  expect_true(any(grepl("Process must be one of", e)))
  expect_true(any(grepl("Pressure \\(bar\\) must be a number between 1 and 1000", e)))
  expect_true(any(grepl("Mass Loaded \\(g\\) is required", e)))
  expect_true(any(grepl("Temperature .* is required", e)))
  expect_true(any(grepl("Flow Unit is required when a flow is given", e)))
  bad_curve <- rdb_example_run(env); bad_curve$curve <- list(data.frame(time_min = c(0, 10), yield_pct = c(0, 140)))
  expect_true(any(grepl("between 0 and 100", env$rdb_validate(bad_curve))))
  zero_mass <- rdb_example_run(env); zero_mass$mass_loaded_g <- 0
  expect_true(any(grepl("greater than 0", env$rdb_validate(zero_mass))))
})

test_that("pasted curves are parsed (Excel tabs, decimal commas, header, compact form)", {
  env <- rdb_test_env()
  cv <- env$rdb_parse_curve_text("time\tyield\tsolvent\n0\t0\t0\n30\t3,6\t0.6\n60\t5\t1.2")
  expect_equal(cv$time_min, c(0, 30, 60)); expect_equal(cv$yield_pct, c(0, 3.6, 5)); expect_equal(cv$solvent_kg, c(0, 0.6, 1.2))
  cv2 <- env$rdb_parse_curve_text("0;0\n15;2,1\n30;3,6")
  expect_equal(cv2$yield_pct, c(0, 2.1, 3.6)); expect_null(cv2$solvent_kg)
  expect_equal(env$rdb_parse_curve_text("60:5;0:0;30:3.6")$time_min, c(0, 30, 60))   # sorted
  expect_null(env$rdb_parse_curve_text("  "))
  expect_error(env$rdb_parse_curve_text("0\t0\n10\tabc"), "not numeric")
  s <- env$rdb_curve_to_string(cv)
  expect_identical(s, "0:0:0;30:3.6:0.6;60:5:1.2")
  expect_equal(env$rdb_string_to_curve(s), cv)
  expect_equal(env$rdb_parse_curve_text(env$rdb_curve_to_text(cv)), cv)
  f <- tempfile(fileext = ".csv"); writeLines(c("t,y", "0,0", "10,1.5", "20,2.5"), f)
  expect_equal(env$rdb_read_curve_file(f)$yield_pct, c(0, 1.5, 2.5))
})

test_that("upsert, merge, duplicate and delete keep ids and uids consistent", {
  env <- rdb_test_env()
  r <- rdb_example_run(env)
  a <- env$rdb_upsert(env$rdb_empty(), r)
  expect_identical(a$action, "added"); expect_equal(a$db$run_id, 1); expect_false(is.na(a$db$uid))
  upd <- a$db; upd$total_yield_pct <- 3.5
  b <- env$rdb_upsert(a$db, upd)
  expect_identical(b$action, "updated"); expect_equal(nrow(b$db), 1); expect_equal(b$db$total_yield_pct, 3.5)
  expect_identical(b$db$created, a$db$created)
  d <- env$rdb_upsert(b$db, env$rdb_duplicate(b$db))
  expect_equal(nrow(d$db), 2); expect_equal(d$db$run_id, c(1, 2)); expect_false(identical(d$db$uid[1], d$db$uid[2]))
  m <- env$rdb_merge(d$db, d$db[1, , drop = FALSE])
  expect_equal(c(m$added, m$updated), c(0L, 1L))
  bad <- d$db[1, , drop = FALSE]; bad$uid <- NA; bad$pressure_bar <- NA
  m2 <- env$rdb_merge(d$db, bad, rows = 7L)
  expect_equal(m2$added, 0L); expect_match(m2$errors, "^Row 7: ")
  expect_equal(nrow(env$rdb_delete(d$db, d$db$uid[2])), 1)
})

test_that("CSV template round-trips through import and export", {
  env <- rdb_test_env()
  f <- tempfile(fileext = ".csv"); env$rdb_write_csv(env$rdb_template_df(), f)
  expect_identical(as.raw(readBin(f, "raw", 3)), as.raw(c(0xEF, 0xBB, 0xBF)))
  rc <- env$rdb_read_csv(f)
  expect_setequal(names(rc$df), c(env$RDB_COLS, "curve"))
  p <- env$rdb_from_csv_df(rc$df)
  expect_length(p$errors, 0)
  expect_equal(nrow(p$runs), 1); expect_equal(nrow(p$runs$curve[[1]]), 6)
  m <- env$rdb_merge(env$rdb_empty(), p$runs, rows = p$rows)
  expect_equal(m$added, 1L)
  # export -> import again updates (same uid) instead of duplicating
  f2 <- tempfile(fileext = ".csv"); env$rdb_write_csv(env$rdb_to_csv_df(m$db), f2)
  p2 <- env$rdb_from_csv_df(env$rdb_read_csv(f2)$df)
  m2 <- env$rdb_merge(m$db, p2$runs)
  expect_equal(c(m2$added, m2$updated), c(0L, 1L)); expect_equal(m2$db$curve, m$db$curve)
  # semicolon CSV with decimal commas (TR / RU Excel) and a bad number
  f3 <- tempfile(fileext = ".csv")
  writeLines(c("date;raw_material;process;mass_loaded_g;pressure_bar;temperature_c;total_yield_pct",
               "01.12.2026;Hops;SFE;100,5;250;40;4,2", "2026-12-02;Hops;SFE;abc;250;40;4"), f3)
  p3 <- env$rdb_from_csv_df(env$rdb_read_csv(f3)$df)
  expect_equal(nrow(p3$runs), 1); expect_equal(p3$runs$mass_loaded_g, 100.5); expect_identical(p3$runs$date, "2026-12-01")
  expect_match(p3$errors, "Row 2: 'abc' in column mass_loaded_g is not a number")
  f4 <- tempfile(fileext = ".csv"); writeLines(c("a,b", "1,2"), f4)
  expect_error(env$rdb_read_csv(f4), "Run Database columns")
})

test_that("JSON export keeps curves; persistence is atomic with a backup", {
  env <- rdb_test_env()
  db <- env$rdb_upsert(env$rdb_empty(), rdb_example_run(env))$db
  db <- env$rdb_upsert(db, rdb_example_run(env, curve = FALSE))$db
  j <- tempfile(fileext = ".json"); writeLines(env$rdb_to_json(db), j)
  back <- env$rdb_read_json(j)
  expect_identical(back$uid, db$uid); expect_equal(back$curve, db$curve); expect_null(back$curve[[2]])
  f <- file.path(tempfile("rdbdir"), "run_db.rds")
  env$rdb_save(db, f); env$rdb_save(db[1, , drop = FALSE], f)
  expect_true(file.exists(paste0(f, ".bak")))
  ld <- env$rdb_load(f)
  expect_true(ld$ok); expect_equal(nrow(ld$db), 1)
  writeLines("garbage", f)                       # damaged file -> recovered from the backup
  ld2 <- env$rdb_load(f)
  expect_true(ld2$ok); expect_true(ld2$from_backup); expect_equal(nrow(ld2$db), 2)
  expect_true(env$rdb_load(file.path(tempdir(), "no_such_run_db.rds"))$ok)
})

test_that("S/F ratio and hand-off payload", {
  env <- rdb_test_env()
  r <- rdb_example_run(env)
  expect_equal(env$rdb_sf_ratio(r), 0.16 / 0.25)                       # from the curve's cumulative solvent
  r2 <- rdb_example_run(env, curve = FALSE)
  expect_equal(env$rdb_sf_ratio(r2), 2 / 1000 * 80 / 0.25)             # g/min x min / kg
  r3 <- r2; r3$flow_unit <- "mL/min"
  expect_true(is.na(env$rdb_sf_ratio(r3)))                              # volumetric CO2 flow: unknown density
  r3$process <- "SWE"; expect_equal(env$rdb_sf_ratio(r3), 2 / 1000 * 80 / 0.25)
  p <- env$rdb_payload(env$rdb_upsert(env$rdb_empty(), r)$db, "kinetic_bic")
  expect_identical(p$target, "kinetic_bic"); expect_equal(p$yield_pct, c(0, 1.5, 2.4, 3.1)); expect_equal(p$solvent_kg[4], 0.16)
  expect_equal(p$meta[c("pres", "temp", "mass_in", "moisture", "flow", "flow_unit", "particle_mm")],
               list(pres = 280, temp = 50, mass_in = 250, moisture = 9, flow = 2, flow_unit = "g/min", particle_mm = 0.4))
  expect_s3_class(p$stamp, "POSIXct")
  expect_error(env$rdb_payload(r2, "kinetic_tws"), "no extraction curve")
})

# ---- Module server -----------------------------------------------------------------------------------

test_that("run_db_server: add / validate / edit / duplicate / delete / persist / import / hand-off / project hook", {
  env <- rdb_test_env(with_modules = TRUE)
  defs <- rdb_defaults()
  sess <- rdb_mock_session()
  db_file <- NULL
  shiny::testServer(rdb_module(env, "run_db_server", "rdb", defs$run_db), args = list(id = "run_db"), session = sess, {
    e <- env$.cap$rdb
    db_file <<- e$db_path
    expect_true(startsWith(normalizePath(e$db_path, mustWork = FALSE), normalizePath(Sys.getenv("R_USER_DATA_DIR"), mustWork = FALSE)))
    expect_equal(nrow(e$rv$db), 0)
    # add
    session$setInputs(add_run = 1)
    session$setInputs(f_date = as.Date("2026-12-01"), f_raw_material = "Rosemary leaves", f_lot = "L1", f_process = "SFE",
                      f_mass_loaded_g = 500, f_pressure_bar = 300, f_temperature_c = 45, f_flow = 1.2, f_flow_unit = "kg/h",
                      f_extraction_time_min = 60, f_total_yield_pct = 5, f_moisture_pct = 8,
                      f_curve_text = "time\tyield\tsolvent\n0\t0\t0\n30\t3,6\t0.6\n60\t5\t1.2")
    session$setInputs(form_save = 1)
    expect_length(e$rv$form_errors, 0)
    expect_equal(nrow(e$rv$db), 1); expect_equal(e$rv$db$curve[[1]]$solvent_kg, c(0, 0.6, 1.2))
    expect_true(file.exists(e$db_path))
    # invalid input is refused
    session$setInputs(add_run = 2); session$setInputs(f_pressure_bar = 5000, f_raw_material = "")
    session$setInputs(form_save = 2)
    expect_true(any(grepl("Raw Material is required", e$rv$form_errors)))
    expect_equal(nrow(e$rv$db), 1)
    # edit the selected run
    session$setInputs(runs_table_rows_selected = 1, runs_table_rows_all = 1)
    session$setInputs(edit_run = 1)
    expect_identical(e$rv$form_mode, "edit")
    session$setInputs(f_raw_material = "Rosemary leaves", f_pressure_bar = 300, f_total_yield_pct = 6.5)
    session$setInputs(form_save = 3)
    expect_equal(nrow(e$rv$db), 1); expect_equal(e$rv$db$total_yield_pct, 6.5)
    # duplicate
    session$setInputs(dup_run = 1); session$setInputs(f_lot = "L2", f_pressure_bar = 350); session$setInputs(form_save = 4)
    expect_equal(nrow(e$rv$db), 2); expect_equal(e$rv$db$run_id, c(1, 2)); expect_equal(e$rv$db$pressure_bar, c(300, 350))
    # delete the duplicate
    session$setInputs(runs_table_rows_selected = 2, runs_table_rows_all = 1:2)
    session$setInputs(delete_run = 1); session$setInputs(delete_confirm = 1)
    expect_equal(nrow(e$rv$db), 1)
    expect_equal(nrow(env$rdb_load(e$db_path)$db), 1)
    # CSV import of the template
    tf <- tempfile(fileext = ".csv"); env$rdb_write_csv(env$rdb_template_df(), tf)
    session$setInputs(import_file = list(datapath = tf, name = "template.csv"))
    expect_equal(nrow(e$rv$db), 2); expect_identical(e$rv$db$lot[2], "RM-2026-001")
    # hand-off of the selected run's curve
    session$setInputs(runs_table_rows_selected = 1, runs_table_rows_all = 1:2)
    session$setInputs(send_tws = 1)
    p <- session$userData$xfer$oec_curve
    expect_identical(p$target, "kinetic_tws"); expect_equal(p$time_min, c(0, 30, 60)); expect_equal(p$solvent_kg, c(0, 0.6, 1.2))
    expect_equal(p$meta$pres, 300); expect_equal(p$meta$mass_in, 500); expect_identical(p$meta$flow_unit, "kg/h")
    expect_identical(session$userData$goto_log, "kinetic_tws")
    session$setInputs(send_bic = 1)
    expect_identical(session$userData$xfer$oec_curve$target, "kinetic_bic")
    # exports
    session$setInputs(export_scope = "all")
    expect_equal(nrow(env$rdb_from_csv_df(env$rdb_read_csv(output$export_csv)$df)$runs), 2)
    expect_equal(nrow(env$rdb_read_json(output$export_json)), 2)
    session$setInputs(export_scope = "selected")
    expect_equal(nrow(env$rdb_read_json(output$export_json)), 1)
    expect_gt(file.size(output$export_pdf), 5000)
    # project hook: restore replaces the in-memory runs only
    hk <- get("run_db", envir = session$userData$project_hooks)
    expect_equal(nrow(hk$get()), 2)
    hk$set(hk$get()[2, , drop = FALSE]); session$flushReact()
    expect_identical(e$rv$mode, "project"); expect_equal(nrow(e$rv$db), 1)
    expect_equal(nrow(env$rdb_load(e$db_path)$db), 2)            # disk untouched
    session$setInputs(project_back = 1)
    expect_identical(e$rv$mode, "disk"); expect_equal(nrow(e$rv$db), 2)
  })
  # reload: a new session starts from the saved database
  shiny::testServer(rdb_module(env, "run_db_server", "rdb", defs$run_db), args = list(id = "run_db"), session = rdb_mock_session(), {
    expect_equal(nrow(env$.cap$rdb$rv$db), 2)
    expect_identical(env$.cap$rdb$db_path, db_file)
  })
})

test_that("kinetic modules load a Run Database curve sent before they started", {
  env <- rdb_test_env(with_modules = TRUE)
  defs <- rdb_defaults()
  run <- env$rdb_upsert(env$rdb_empty(), rdb_example_run(env))$db
  for (mod in c("kinetic_tws", "kinetic_bic")) {
    sess <- rdb_mock_session()
    sent <- list()
    unlockBinding("sendInputMessage", sess)
    sess$sendInputMessage <- function(inputId, message) sent[[length(sent) + 1L]] <<- list(id = inputId, msg = message)
    sess$userData$xfer$oec_curve <- env$rdb_payload(run, mod)
    shiny::testServer(rdb_module(env, paste0(mod, "_server"), mod, defs[[mod]]), args = list(id = mod), session = sess, {
      session$flushReact()
      e <- get(mod, envir = env$.cap)
      expect_equal(e$manual_input_data$data,
                   data.frame(Time = c(0, 20, 40, 80), Yield = c(0, 1.5, 2.4, 3.1), Solvent_g = c(0, 40, 80, 160)))
      upd <- vapply(sent, function(s) s$id, character(1))
      val <- function(id) { s <- sent[[max(which(upd == id))]]$msg; s$value %||% s$selected }
      num <- function(id) as.numeric(val(id))   # updateNumericInput sends numbers as strings
      mass_id <- if (mod == "kinetic_tws") "m_in" else "mass_in"
      expect_equal(num("pres"), 280); expect_equal(num("temp"), 50); expect_equal(num(mass_id), 250); expect_equal(num("flow"), 2)
      expect_identical(val("flow_units"), "g/min"); expect_identical(val("resp_units"), "percent")
      expect_identical(val("input_type"), "manual"); expect_true(val("use_solvent"))
      if (mod == "kinetic_bic") { expect_equal(num("moisture"), 9); expect_equal(num("dp"), 0.4) }
      if (mod == "kinetic_tws") expect_equal(num("c0"), 3.1)
      session$setInputs(input_type = "manual")
      expect_equal(nrow(e$oec_data()), 4)
      # another module's curve and a repeated stamp are ignored
      e$manual_input_data$data <- NULL
      session$userData$xfer$oec_curve <- env$rdb_payload(run, if (mod == "kinetic_tws") "kinetic_bic" else "kinetic_tws")
      session$flushReact()
      expect_null(e$manual_input_data$data)
      cv <- env$rdb_payload(run, mod)
      session$userData$xfer$oec_curve <- cv; session$flushReact()
      expect_false(is.null(e$manual_input_data$data))
      e$manual_input_data$data <- NULL
      session$userData$xfer$oec_curve <- cv; session$flushReact()
      expect_null(e$manual_input_data$data)
    })
  }
})
