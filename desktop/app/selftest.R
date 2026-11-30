# supeRcrit desktop self-test.
#
# Run through the launcher so it gets exactly the app's sanitised environment:
#     supeRcrit.exe --selftest            (shows a PASS/FAIL dialog)
#     supeRcrit.exe --selftest --quiet    (exit code only; used by desktop/build_desktop.R)
# Output lands in %LOCALAPPDATA%\supeRcrit\desktop\logs\*-selftest.log.
# Each check prints "[PASS] ..." or "[FAIL] ...". Exit status 0 = all passed.

.libPaths(.Library)
options(warn = 1, device = function(...) grDevices::pdf(file = NULL))
failed <- 0L

check <- function(name, expr) {
  t0 <- Sys.time()
  res <- tryCatch({
    v <- force(expr)
    list(ok = !isFALSE(v), msg = if (is.character(v)) paste(v, collapse = " ") else "")
  }, error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
  el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  cat(sprintf("[%s] %s%s  (%.1f s)\n", if (res$ok) "PASS" else "FAIL", name,
              if (nzchar(res$msg)) paste0(" - ", res$msg) else "", el))
  if (!res$ok) failed <<- failed + 1L
  invisible(res$ok)
}

np <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
under <- function(p, root) startsWith(tolower(np(p)), tolower(np(root)))

cat(sprintf("supeRcrit desktop self-test | R %s | R_HOME %s\n", getRversion(), np(R.home())))

check("Bundled R library only", {
  lp <- .libPaths()
  if (!all(vapply(lp, under, logical(1), root = R.home()))) stop("foreign library on .libPaths(): ", paste(lp, collapse = "; "))
  paste(length(rownames(utils::installed.packages(lib.loc = lp))), "packages")
})

check("supeRcrit package", {
  suppressPackageStartupMessages(library(supeRcrit))
  paste("version", as.character(utils::packageVersion("supeRcrit")))
})

check("Java runtime (bundled JRE)", {
  rJava::.jinit()
  jh <- rJava::.jcall("java/lang/System", "S", "getProperty", "java.home")
  jv <- rJava::.jcall("java/lang/System", "S", "getProperty", "java.version")
  if (!nzchar(Sys.getenv("JAVA_HOME")) || !under(jh, Sys.getenv("JAVA_HOME")))
    stop("JVM is not the bundled one: java.home=", jh, " JAVA_HOME=", Sys.getenv("JAVA_HOME"))
  paste("Java", jv)
})

check("Chemistry toolkit (rcdk SMILES)", {
  m <- rcdk::parse.smiles("CCO")[[1]]
  f <- rcdk::get.mol2formula(m, charge = 0)@string
  if (!identical(f, "C2H6O")) stop("unexpected formula ", f)
  f
})

check("Molecule drawing (depict)", {
  img <- depict::get_image(depict::depict(depict::depiction(), depict::parse_smiles("Oc1ccccc1 phenol")))
  if (length(dim(img)) < 2 || any(dim(img)[1:2] < 10)) stop("empty image")
  paste(dim(img)[1:2], collapse = "x")
})

check("ML model (xgboost melting point)", {
  tm <- supeRcrit::gcm_mp("OC(=O)c1ccccc1")
  # benzoic acid melts at 395 K; the model's test RMSE is ~42 K, so only a broad sanity band is checked
  if (!is.finite(tm) || tm < 300 || tm > 500) stop(sprintf("implausible prediction %.1f K", tm))
  sprintf("benzoic acid Tm ~ %.0f K", tm)
})

check("Experimental property DB (CDK canonical-SMILES keys)", {
  r <- supeRcrit::exp_prop_lookup("CCO")
  # a NULL here means the bundled CDK canonicalises differently from the one the DB was built with
  if (is.null(r) || !nrow(r)) stop("ethanol not found - CDK/rcdklibs drift?")
  sprintf("ethanol Tb = %.1f K", as.numeric(r$Tb))
})

check("C++ solubility engine (CSP)", {
  s <- supeRcrit::csp_solubility("naphthalene", T = 308.15, P = 200)
  v <- suppressWarnings(as.numeric(unlist(s)[vapply(unlist(s), is.numeric, logical(1))]))
  if (!length(v) || !any(is.finite(v))) stop("no numeric result")
  "naphthalene in scCO2 computed"
})

check("Background worker (callr)", {
  # Real workers load the supeRcrit namespace, which starts their own JVM: do the same here.
  out <- callr::r(function() {
    loadNamespace("supeRcrit")
    list(home = R.home(), v = as.character(utils::packageVersion("supeRcrit")),
         jhome = rJava::.jcall("java/lang/System", "S", "getProperty", "java.home"))
  }, libpath = .libPaths())
  if (!under(out$home, R.home())) stop("worker used another R: ", out$home)
  if (!under(out$jhome, Sys.getenv("JAVA_HOME"))) stop("worker used another Java: ", out$jhome)
  paste("worker loaded supeRcrit", out$v, "+ bundled Java")
})

check("Parallel workers (no network port)", {
  sl <- get0(".solub_lapply", envir = asNamespace("supeRcrit"), inherits = FALSE)
  if (!is.function(sl)) stop("supeRcrit:::.solub_lapply is missing")
  # A PSOCK cluster listens on a TCP port on all interfaces, so Windows Firewall would ask the user to allow
  # "R" the first time a parallel run starts. The workers must be callr processes (pipes and files only).
  if (any(grepl("makeCluster", deparse(body(sl)), fixed = TRUE))) stop("still uses parallel::makeCluster (opens a network port)")
  # .solub_lapply quietly falls back to running in this process when workers fail, so check WHERE the items
  # ran. SUPERCRIT_MAX_WORKERS (set from RAM) may be 1 on a small PC: allow 2 workers for this check.
  old <- Sys.getenv("SUPERCRIT_MAX_WORKERS", NA)
  Sys.setenv(SUPERCRIT_MAX_WORKERS = "2")
  pids <- tryCatch(unlist(sl(list(1, 2), function(i) Sys.getpid(), workers = 2)), finally =
                     if (is.na(old)) Sys.unsetenv("SUPERCRIT_MAX_WORKERS") else Sys.setenv(SUPERCRIT_MAX_WORKERS = old))
  if (length(pids) != 2L || anyNA(pids)) stop("unexpected result: ", paste(pids, collapse = ", "))
  if (any(pids == Sys.getpid())) stop("items ran in this R process: the workers did not start (sequential fallback)")
  if (pids[1] == pids[2]) stop("both items ran in the same process")
  sprintf("2 callr workers (PIDs %d, %d)", pids[1], pids[2])
})

app_dir <- system.file("shiny-app", package = "supeRcrit")
app <- NULL
check("Shiny app loads (app.R + all modules sourced)", {
  app <<- shiny::shinyAppDir(app_dir)
  "ok"
})

check("User data folder is writable", {
  d <- tools::R_user_dir("supeRcrit", "data")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  f <- tempfile("selftest-", tmpdir = d)
  writeLines("ok", f); ok <- file.exists(f); unlink(f)
  if (!ok) stop("cannot write to ", d)
  np(d)
})

check("Safe user-data writes", {
  # User compounds, OECs, settings and saved calculations are written through these two helpers (atomic
  # replace + .bak, and a reader that never turns "unreadable" into "empty"). Exercised in tempdir() only.
  ns <- asNamespace("supeRcrit")
  for (fn in c(".write_atomic", ".read_user_file"))
    if (!exists(fn, envir = ns, inherits = FALSE)) stop("supeRcrit:::", fn, " is missing")
  wa <- get(".write_atomic", envir = ns); ru <- get(".read_user_file", envir = ns)
  d <- tempfile("selftest-io-", tmpdir = tempdir()); dir.create(d)
  f <- file.path(d, "user.rds"); bak <- paste0(f, ".bak")
  r <- ru(f, readRDS)
  if (!isTRUE(r$ok) || !is.null(r$value)) stop("a missing file was not read as 'empty'")
  wa(f, function(tmp) saveRDS(list(v = 1), tmp))
  wa(f, function(tmp) saveRDS(list(v = 2), tmp))
  r <- ru(f, readRDS)
  if (!isTRUE(r$ok) || !identical(r$value, list(v = 2))) stop("write/read round trip failed")
  if (!file.exists(bak) || !identical(readRDS(bak), list(v = 1))) stop("the previous version was not kept as .bak")
  # A writer that fails halfway must leave the existing file as it was.
  try(wa(f, function(tmp) { writeBin(as.raw(1:9), tmp); stop("simulated failure") }), silent = TRUE)
  if (!identical(readRDS(f), list(v = 2))) stop("a failed write damaged the existing file")
  writeBin(as.raw(1:20), f)                                   # a damaged file falls back to its backup
  r <- ru(f, readRDS)
  if (!isTRUE(r$ok) || !identical(r$value, list(v = 1))) stop("a damaged file did not fall back to its .bak")
  # Callers re-save with backup = !from_backup, so the damaged file never replaces the good .bak.
  if (!isTRUE(r$from_backup)) stop("a value read from the .bak was not flagged from_backup")
  wa(f, function(tmp) saveRDS(list(v = 3), tmp), backup = !r$from_backup)
  if (!identical(readRDS(f), list(v = 3)) || !identical(readRDS(bak), list(v = 1)))
    stop("re-saving data recovered from the .bak replaced that .bak")
  writeBin(as.raw(1:20), f)
  unlink(bak)
  r <- ru(f, readRDS)
  if (!isFALSE(r$ok)) stop("an unreadable file was reported as readable")
  unlink(d, recursive = TRUE)
  "atomic write, .bak backup and damaged-file fallback ok"
})

if (!is.null(app)) {
  check("App server initialises (every module, mock session)", {
    n_warn <- 0L; obs_err <- character(); closed <- FALSE
    withCallingHandlers(
      shiny::testServer(app, {
        session$flushReact()
        closed <<- isTRUE(tryCatch(session$isClosed(), error = function(e) FALSE))
      }),
      warning = function(w) {
        m <- conditionMessage(w); n_warn <<- n_warn + 1L
        if (startsWith(m, "Error in")) obs_err <<- c(obs_err, m)   # how Shiny reports a crashed observer
        cat("  warning:", m, "\n"); invokeRestart("muffleWarning")
      }
    )
    # A mock session has none of the input values a browser sends on connect, so observers that read
    # inputs can error here although they are fine in a real session. Report them, don't fail: the
    # authoritative check is the launcher's --smoke-test, which keeps a REAL (headless browser) session
    # open through the whole module start-up and fails if the app closes it.
    if (closed || length(obs_err))
      cat(sprintf("[WARN] Mock session: %d observer error(s) with browser inputs missing, e.g. '%s'\n",
                  max(1L, length(obs_err)), if (length(obs_err)) obs_err[1] else "session closed"))
    sprintf("%d warning(s)", n_warn)
  })
}

cat(sprintf("Self-test finished: %d check(s) failed.\n", failed))
quit(save = "no", status = if (failed > 0L) 1L else 0L)
