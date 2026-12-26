# Combined project report: one PDF with every module that has results.
#
# Each module registers how to write its own PDF report (the same builder its Export > PDF uses):
#   register_report(session, id = "com_analysis", title = "Cost Analysis",
#                   fn = function(file) <write the module's PDF to file>,
#                   available = function() <TRUE when the module has results to report>)
# The Project menu's "Project report (PDF)" calls every available hook, adds a cover page listing the
# contents, and merges the parts with qpdf. A module whose report fails is skipped and listed on the cover.

register_report <- function(session, id, title, fn, available = function() TRUE) {
  hooks <- session$userData$report_hooks
  if (is.null(hooks)) return(invisible(FALSE))
  assign(id, list(id = id, title = title, fn = fn, available = available), envir = hooks)
  invisible(TRUE)
}

# Order of modules in the combined report (sidebar order); unknown ids follow alphabetically
REPORT_ORDER <- c("com_analysis", "solute_characterization", "miscibility_optimization", "miscibility_comparison",
                  "lle", "auxiliary_tools", "doe_design", "doe_analysis", "doe_desir", "kinetic_tws", "kinetic_bic",
                  "kin_lib", "kin_scaleup", "swe_window", "kinetic_aux_tool", "kinetic_aux_tool_bed", "eos_components", "eos_phase", "run_db")

build_project_report <- function(file, hooks, i18n, progress = NULL) {
  t <- function(x) tryCatch(i18n$t(x), error = function(e) x)
  ids <- ls(hooks)
  ids <- c(intersect(REPORT_ORDER, ids), sort(setdiff(ids, REPORT_ORDER)))
  tmpdir <- tempfile("screp_"); dir.create(tmpdir); on.exit(unlink(tmpdir, recursive = TRUE), add = TRUE)
  parts <- character(); done <- character(); failed <- character()
  for (k in seq_along(ids)) {
    h <- get(ids[k], envir = hooks)
    if (!isTRUE(tryCatch(h$available(), error = function(e) FALSE))) next
    if (is.function(progress)) progress(k / (length(ids) + 1), h$title)
    pf <- file.path(tmpdir, sprintf("%02d_%s.pdf", k, h$id))
    ok <- tryCatch({ h$fn(pf); file.exists(pf) && file.info(pf)$size > 0 }, error = function(e) FALSE)
    if (ok) { parts <- c(parts, pf); done <- c(done, h$title) } else failed <- c(failed, h$title)
  }
  if (!length(parts)) stop("No module has results to report yet. Run a calculation in at least one module first.")

  # Cover page: what the report contains (built with the same branded engine as the module reports)
  cover <- file.path(tmpdir, "00_cover.pdf")
  contents <- data.frame(seq_along(done), done, stringsAsFactors = FALSE)
  names(contents) <- c("#", t("Module"))
  setup <- list(list(label = t("Date"), value = format(Sys.time(), "%Y-%m-%d %H:%M")),
                list(label = t("supeRcrit version"),
                     value = tryCatch(as.character(utils::packageVersion("supeRcrit")), error = function(e) "?")))
  secs <- list(list(title = t("Contents"), table = contents))
  if (length(failed))
    secs <- c(secs, list(list(title = t("Not included"),
      paragraph = paste(t("The report of these modules could not be generated:"), paste(failed, collapse = ", ")))))
  build_module_pdf_report(list(title = t("Project report"), intro = t("supeRcrit project report"), setup = setup,
                               sections = secs), i18n, cover)
  qpdf::pdf_combine(c(cover, parts), output = file)
  invisible(list(included = done, failed = failed))
}
