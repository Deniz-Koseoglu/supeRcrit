#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Safe reads and writes of the user's own data files
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Compounds, OECs, matrices, settings and saved calculations that users add live in the per-user data
# folder (tools::R_user_dir("supeRcrit", "data")). Two failure modes used to lose them:
#   1. A crash, power cut or full disk halfway through saveRDS()/write_json() left a truncated file.
#   2. A reader that turned "cannot read" into "no data" (NULL / list()) made the next save overwrite the
#      file with only the newest entry, silently wiping everything added before.
# .write_atomic() fixes (1): the new content is written to a temporary file next to the target and then
# moved over it, so the target is always either the complete old file or the complete new one, and the
# previous version is kept as <file>.bak. .read_user_file() fixes (2): it tells "file does not exist" (fine,
# start empty) apart from "file exists but is unreadable" (falls back to <file>.bak, else reports ok = FALSE).
# Callers that read in order to modify and re-save must stop() on ok = FALSE instead of writing, and pass
# backup = !from_backup to .write_atomic(): when the value came from the .bak, the main file is the damaged
# copy and must not replace the one good backup.
# The app (inst/shiny-app) calls these as supeRcrit:::.write_atomic / supeRcrit:::.read_user_file.

# file.rename() with a few retries. On Windows R's file.rename() replaces an existing target (MoveFileEx with
# REPLACE_EXISTING), but it fails while another program holds the target open, which antivirus scanners and
# cloud-sync clients (OneDrive, Google Drive) do for a moment right after a file changes. Those locks clear
# within a second or so, so retrying is enough; copying over the target instead would truncate it first and
# could leave it half-written. Returns TRUE once the move succeeded.
.rename_retry <- function(from, to, tries = 6L, wait = 0.25) {
  for (i in seq_len(tries)) {
    if (isTRUE(suppressWarnings(file.rename(from, to)))) return(TRUE)
    if (i < tries) Sys.sleep(wait)
  }
  FALSE
}

#' Write a user file atomically, keeping the previous version as a backup
#'
#' @param path target file.
#' @param writer function(tmp_path) that writes the complete new content to `tmp_path`.
#' @param backup keep the version being replaced as `paste0(path, ".bak")`. Pass `FALSE` when the content
#'   being saved was read from that backup (`.read_user_file()` reported `from_backup = TRUE`).
#' @return `invisible(path)`. Errors from `writer` (or a failed move) propagate; `path` and its `.bak` are
#'   then untouched.
#' @noRd
.write_atomic <- function(path, writer, backup = TRUE) {
  dir <- dirname(path)
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  # The temporary files sit in the SAME folder, so every move is a rename within one volume (atomic on NTFS
  # and POSIX file systems). Their names start with "." and end in "tmp<random>" / "old<random>", so the
  # app's folder listings (pattern "\\.json$", "\\.RData$") never pick up a half-written file.
  tmp <- tempfile(pattern = paste0(".", basename(path), ".tmp"), tmpdir = dir)
  old <- NULL
  on.exit({
    if (file.exists(tmp)) unlink(tmp)
    if (!is.null(old) && file.exists(old)) unlink(old)
  }, add = TRUE)
  writer(tmp)
  if (!file.exists(tmp))
    stop(sprintf("Could not write '%s': the new content was not created.", path), call. = FALSE)
  # The version being replaced is copied aside first and becomes the .bak only AFTER the new file is in
  # place. Overwriting the .bak up front would lose the only good copy whenever the main file was damaged
  # (its reader fell back to the .bak) and the move below then failed.
  if (isTRUE(backup) && file.exists(path)) {
    old <- tempfile(pattern = paste0(".", basename(path), ".old"), tmpdir = dir)
    if (!isTRUE(suppressWarnings(file.copy(path, old, copy.date = TRUE)))) {
      warning(sprintf("Could not keep a backup of '%s'; saving it anyway.", path), call. = FALSE)
      if (file.exists(old)) unlink(old)
      old <- NULL
    }
  }
  if (!.rename_retry(tmp, path))
    stop(sprintf("Could not save %s: the file is in use by another program. Your previous data is unchanged; please try again.",
                 basename(path)), call. = FALSE)
  if (!is.null(old) && !.rename_retry(old, paste0(path, ".bak")))
    warning(sprintf("Saved '%s', but could not update its backup '%s.bak'.", path, path), call. = FALSE)
  invisible(path)
}

#' Read a user file, falling back to its backup when it is unreadable
#'
#' @param path file to read.
#' @param reader function(path) returning the parsed content (e.g. readRDS, jsonlite::fromJSON).
#' @return `list(ok = TRUE, value = <content>, from_backup = FALSE)` when `path` is readable;
#'   `list(ok = TRUE, value = <content>, from_backup = TRUE)` when `path` is unreadable but
#'   `paste0(path, ".bak")` is; `list(ok = TRUE, value = NULL, from_backup = FALSE)` when `path` does not
#'   exist; and `list(ok = FALSE, value = NULL, from_backup = FALSE, error = <message>)` when it exists but
#'   neither it nor its backup can be read. Never throws for a read failure.
#' @noRd
.read_user_file <- function(path, reader) {
  # A missing file is a normal empty state; its .bak is deliberately NOT consulted then, because a file
  # that was removed on purpose (e.g. the last user compound deleted) must not come back from the backup.
  if (!file.exists(path)) return(list(ok = TRUE, value = NULL, from_backup = FALSE))
  # Warnings are muffled: a damaged file makes readRDS() warn "invalid or incomplete compressed data" right
  # before it errors, and the outcome is reported through ok/error instead. The error text is flattened to
  # one line (jsonlite's parse errors span several) because the app shows it in a notification.
  try_read <- function(p, from_backup)
    tryCatch(list(ok = TRUE, value = suppressWarnings(reader(p)), from_backup = from_backup),
             error = function(e) list(ok = FALSE, value = NULL, from_backup = FALSE,
                                      error = trimws(gsub("\\s+", " ", conditionMessage(e)))))
  r <- try_read(path, FALSE)
  if (r$ok) return(r)
  bak <- paste0(path, ".bak")
  if (file.exists(bak)) {
    rb <- try_read(bak, TRUE)
    if (rb$ok) return(rb)
  }
  list(ok = FALSE, value = NULL, from_backup = FALSE,
       error = sprintf("'%s' could not be read (%s)%s.", path, r$error,
                       if (file.exists(bak)) " and neither could its backup" else ""))
}
