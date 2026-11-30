# supeRcrit desktop entry point.
#
# Started (hidden) by supeRcrit.exe as:  R\bin\x64\Rscript.exe --no-save --no-restore app\launch.R
# with a sanitised environment (see desktop/launcher/supeRcrit-launcher.cs, SetupEnvironment):
#   SUPERCRIT_PORT          port to listen on (127.0.0.1 only)
#   SUPERCRIT_DESKTOP=1     marks the desktop build
#   JAVA_HOME               the bundled JRE (rJava / rcdk / depict)
#   R_LIBS_USER, R_PROFILE_USER, R_ENVIRON_USER  point nowhere -> only the bundled library is used
#
# Everything printed here goes to %LOCALAPPDATA%\supeRcrit\desktop\logs\*.log.
#
# Lifetime: R stops by itself once the last app window has been closed (after a short grace period, so a
# page reload does not kill it), or if no window ever connects. The launcher then exits too.

local({
  t0 <- Sys.time()
  port <- as.integer(Sys.getenv("SUPERCRIT_PORT", "0"))
  if (is.na(port) || port <= 0L) stop("SUPERCRIT_PORT is not set; start supeRcrit through supeRcrit.exe.")

  # Only the bundled library (R_HOME/library); never a user's own R library.
  .libPaths(.Library)

  options(
    warn = 1,                                   # warnings straight to the log
    shiny.launch.browser = FALSE,
    # Non-interactive R would write stray plots to Rplots.pdf in the working directory; use a null device.
    device = function(...) grDevices::pdf(file = NULL)
  )

  # Parallel solubility runs start one R process (each with its own JVM) per worker. Cap the pool by RAM
  # (~1 GB per worker after ~3 GB for Windows + this session) so small laptops don't run out of memory.
  # Inherited by callr workers through the environment; read by supeRcrit:::.supercrit_max_workers().
  if (!nzchar(Sys.getenv("SUPERCRIT_MAX_WORKERS"))) {
    ram_gb <- tryCatch(ps::ps_system_memory()$total / 1024^3, error = function(e) NA_real_)
    if (is.finite(ram_gb)) Sys.setenv(SUPERCRIT_MAX_WORKERS = max(1L, as.integer(floor(ram_gb - 3))))
  }
  cat(sprintf("SUPERCRIT_MAX_WORKERS=%s\n", Sys.getenv("SUPERCRIT_MAX_WORKERS")))

  grace_s <- as.numeric(Sys.getenv("SUPERCRIT_IDLE_GRACE", "20"))       # after the last window closed
  first_s <- as.numeric(Sys.getenv("SUPERCRIT_FIRST_CONNECT", "900"))   # no window ever connected

  cat(sprintf("supeRcrit desktop | R %s | %s | library %s\n", getRversion(), R.home(), .Library))
  cat(sprintf("JAVA_HOME=%s\n", Sys.getenv("JAVA_HOME")))

  if (!requireNamespace("supeRcrit", quietly = TRUE)) stop("The supeRcrit package is missing from the bundle.")
  cat(sprintf("supeRcrit %s\n", as.character(utils::packageVersion("supeRcrit"))))
  app_dir <- system.file("shiny-app", package = "supeRcrit")
  if (!nzchar(app_dir) || !file.exists(file.path(app_dir, "app.R"))) stop("supeRcrit's shiny-app folder is missing.")

  # Build the app object now: shinyAppDir() sources app.R immediately (attaches the packages, starts the
  # JVM, sources the modules), so the first browser request is fast.
  app <- shiny::shinyAppDir(app_dir)
  cat(sprintf("App loaded in %.1f s\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))

  # ---- count open browser sessions, to stop R when the user closes the app window ----------------
  # Event-driven on purpose: no recurring timer. (Shiny's service loop treats later::next_op_secs() as
  # milliseconds, so a permanently pending later() op would make it wake every 1-2 ms while idle.)
  st <- new.env()
  st$n <- 0L; st$ever <- FALSE; st$gen <- 0L; st$cancel_first <- NULL
  stop_app <- function(why) { cat(why, "\n", sep = ""); shiny::stopApp(invisible(0)) }

  # Only the app's own window may open a session: a WebSocket to 127.0.0.1 can be opened from ANY web page
  # the user visits, and neither Shiny nor httpuv checks its Origin. (Host check: DNS-rebinding defence.)
  ok_origin <- tolower(sprintf(c("http://127.0.0.1:%d", "http://localhost:%d"), port))
  ok_host <- tolower(sprintf(c("127.0.0.1:%d", "localhost:%d"), port))

  orig_source <- app$serverFuncSource
  hooked <- is.function(orig_source)
  if (hooked) {
    app$serverFuncSource <- function(...) {
      srv <- orig_source(...)
      function(input, output, session) {
        rq <- session$request
        org <- tolower(if (is.null(rq$HTTP_ORIGIN)) "" else rq$HTTP_ORIGIN)
        hst <- tolower(if (is.null(rq$HTTP_HOST)) "" else rq$HTTP_HOST)
        if (!(org %in% ok_origin) || !(hst %in% ok_host)) {
          message(sprintf("Rejected a session from origin '%s' (host '%s').", org, hst))   # stderr = unbuffered
          session$close()
          return(invisible(NULL))
        }
        st$n <- st$n + 1L; st$gen <- st$gen + 1L
        if (!st$ever) {
          st$ever <- TRUE
          if (is.function(st$cancel_first)) st$cancel_first()
          st$cancel_first <- NULL
        }
        session$onSessionEnded(function() {
          st$n <- st$n - 1L; st$gen <- st$gen + 1L
          message(sprintf("Session closed (%d open).", st$n))
          if (st$n <= 0L) {
            g <- st$gen   # still the same generation after the grace period = nobody (re)connected
            later::later(function() if (st$n <= 0L && st$gen == g) stop_app("Last window closed - stopping supeRcrit."), grace_s)
          }
        })
        message(sprintf("Session opened (%d open).", st$n))   # the launcher's --smoke-test watches these lines
        srv(input = input, output = output, session = session)
      }
    }
  } else {
    message("Note: could not hook session tracking; R will stay up until 'Quit' in the tray icon.")
  }

  # later() callbacks only run inside runApp()'s service loop, i.e. once httpuv is listening.
  later::later(function() {
    message(sprintf("SUPERCRIT_READY port=%d after %.1f s", port, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    if (hooked && !st$ever)
      st$cancel_first <- later::later(function() if (!st$ever) stop_app("No window connected - stopping supeRcrit."), first_s)
  }, 0)

  shiny::runApp(app, port = port, host = "127.0.0.1", launch.browser = FALSE, quiet = FALSE)
  cat("supeRcrit stopped.\n")
})
