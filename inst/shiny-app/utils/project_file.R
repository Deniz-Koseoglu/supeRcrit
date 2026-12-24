# Project files (.scproj): save / open the whole workspace in one file.
#
# A .scproj is a zip archive holding
#   manifest.json  - app name, package version, creation time, list of contents
#   settings.json  - every module's inputs (collect_global_settings), as in the Settings export
#   data.rds       - shared session stores (saved calculations, components, designs, analyses, hand-offs)
#                    plus each module's own data registered through a project hook
#
# Modules register hooks for data that lives inside the module (e.g. an uploaded extraction curve):
#   register_project_hook(session, "kinetic_tws", get = function() <list>, set = function(x) <restore>)
# 'get' must return plain R data (no reactives / closures); 'set' receives exactly what 'get' returned.

PROJECT_FORMAT_VERSION <- 1L

register_project_hook <- function(session, key, get, set) {
  hooks <- session$userData$project_hooks
  if (is.null(hooks)) return(invisible(FALSE))
  assign(key, list(get = get, set = set), envir = hooks)
  invisible(TRUE)
}

# Collect hook data; a failing hook is skipped (and reported) rather than breaking the whole save.
project_collect_hooks <- function(hooks) {
  out <- list(); failed <- character(0)
  for (k in ls(hooks)) {
    v <- tryCatch(get(k, envir = hooks)$get(), error = function(e) structure(conditionMessage(e), class = "hook_error"))
    if (inherits(v, "hook_error")) failed <- c(failed, k) else if (!is.null(v)) out[[k]] <- v
  }
  list(data = out, failed = failed)
}

project_restore_hooks <- function(hooks, data) {
  failed <- character(0)
  for (k in intersect(names(data), ls(hooks))) {
    ok <- tryCatch({ get(k, envir = hooks)$set(data[[k]]); TRUE }, error = function(e) FALSE)
    if (!ok) failed <- c(failed, k)
  }
  failed
}

write_project_file <- function(file, settings, stores, hook_data) {
  tmp <- tempfile("scproj_"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  manifest <- list(
    app = "supeRcrit", format = PROJECT_FORMAT_VERSION,
    version = tryCatch(as.character(utils::packageVersion("supeRcrit")), error = function(e) "unknown"),
    created = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    contents = list(settings = names(settings), stores = names(stores), modules = names(hook_data)))
  jsonlite::write_json(manifest, file.path(tmp, "manifest.json"), auto_unbox = TRUE, pretty = TRUE)
  jsonlite::write_json(settings, file.path(tmp, "settings.json"), auto_unbox = TRUE, pretty = TRUE)
  saveRDS(list(stores = stores, modules = hook_data), file.path(tmp, "data.rds"))
  owd <- setwd(tmp); on.exit(setwd(owd), add = TRUE)
  zip::zip(zipfile = normalizePath(file, mustWork = FALSE), files = c("manifest.json", "settings.json", "data.rds"))
  invisible(file)
}

read_project_file <- function(path) {
  tmp <- tempfile("scproj_"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  ok <- tryCatch({ zip::unzip(path, exdir = tmp); TRUE }, error = function(e) FALSE)
  if (!ok || !file.exists(file.path(tmp, "manifest.json"))) stop("This file is not a supeRcrit project.")
  manifest <- jsonlite::read_json(file.path(tmp, "manifest.json"), simplifyVector = TRUE)
  if (!identical(manifest$app, "supeRcrit")) stop("This file is not a supeRcrit project.")
  if (isTRUE(as.integer(manifest$format) > PROJECT_FORMAT_VERSION))
    stop("This project was saved by a newer version of supeRcrit. Please update the app.")
  settings <- if (file.exists(file.path(tmp, "settings.json")))
    jsonlite::read_json(file.path(tmp, "settings.json"), simplifyVector = FALSE) else list()
  data <- if (file.exists(file.path(tmp, "data.rds"))) readRDS(file.path(tmp, "data.rds")) else list()
  list(manifest = manifest, settings = settings, stores = data$stores %||% list(), modules = data$modules %||% list())
}
