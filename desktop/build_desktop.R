# Build the supeRcrit Windows desktop bundle (no R / Java needed on the user's PC).
#
#   Rscript desktop/build_desktop.R [options]          (run from the package root, on Windows x64)
#
# Options
#   --out=DIR             build folder (default: <drive of the package>:\supeRcrit-desktop-build - kept short)
#   --supercrit=MODE      source (default): R CMD build a clean tarball of this source tree and install it into
#                           the bundle - always an optimised (-O2) compile, whatever devtools left in src/
#                           (one C++ compile job, a few minutes, ~1-2 GB RAM at peak);
#                         installed: copy the supeRcrit already installed in this R (no compile), after checking
#                           it is current and was not compiled with -O0 (devtools::load_all debug objects)
#   --jre=PATH            use this JRE (.zip or unpacked folder) instead of downloading Temurin 21
#   --iscc=PATH           Inno Setup compiler (ISCC.exe); default: look in the usual places (the build stops if
#                           none is found - pass --no-installer to build without one)
#   --no-installer        skip the Inno Setup installer
#   --no-zip              skip the portable .zip
#   --no-test             skip the smoke test + self-test of the staged bundle
#   --sources             also download the source code of everything bundled (R, every R package at the
#                           bundled version, the JRE) into <out>/sources - host it next to the installer to meet
#                           the GPL/LGPL "corresponding source" duty (~400 MB; needs internet)
#
# Result (in --out):
#   stage/supeRcrit/                         the app folder (supeRcrit.exe + R/ + jre/ + app/)
#   supeRcrit-<ver>-win64-setup.exe          per-user installer (no admin rights needed)   [needs Inno Setup 6]
#   supeRcrit-<ver>-win64-portable.zip       unzip anywhere and double-click supeRcrit.exe
#
# Memory: apart from the single-job supeRcrit compile, this script is file copying. The two tests each start
# ONE R session that loads the app (~1-1.5 GB while it runs); they run one after the other.

local({
  if (.Platform$OS.type != "windows" || R.version$arch != "x86_64") stop("Build on 64-bit Windows.")

  # ------------------------------------------------------------------------------------------- options
  args <- commandArgs(trailingOnly = TRUE)
  opt <- function(name, default = NULL) {
    hit <- grep(paste0("^--", name, "(=|$)"), args, value = TRUE)
    if (!length(hit)) return(default)
    v <- sub(paste0("^--", name, "=?"), "", hit[length(hit)])
    if (!nzchar(v)) TRUE else v
  }
  np <- function(p) normalizePath(p, winslash = "\\", mustWork = FALSE)
  shQuote <- function(x) base::shQuote(x, type = "cmd")   # double quotes for cmd/robocopy, whatever the default

  repo <- np(getwd())
  if (!file.exists(file.path(repo, "DESCRIPTION")) || !dir.exists(file.path(repo, "desktop")))
    stop("Run this from the supeRcrit package root (the folder with DESCRIPTION and desktop/).")
  desc <- read.dcf(file.path(repo, "DESCRIPTION"))
  if (desc[1, "Package"] != "supeRcrit") stop("DESCRIPTION is not supeRcrit's.")
  version <- unname(desc[1, "Version"])

  # Short default path on the package's drive: deep R package trees under a long build path can exceed
  # Windows' 260-character limit (R itself then fails to open files during the tests).
  out_dir <- np(opt("out", file.path(substr(repo, 1, 3), "supeRcrit-desktop-build")))
  sc_mode <- match.arg(opt("supercrit", "source"), c("source", "installed"))
  do_installer <- is.null(opt("no-installer"))
  do_zip <- is.null(opt("no-zip"))
  do_test <- is.null(opt("no-test"))
  do_sources <- !is.null(opt("sources"))

  cache <- file.path(out_dir, "cache")
  stage <- file.path(out_dir, "stage", "supeRcrit")
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)

  t_start <- Sys.time()
  step <- function(...) cat(sprintf("\n==> [%5.0fs] %s\n", as.numeric(difftime(Sys.time(), t_start, units = "secs")), paste0(...)))
  info <- function(...) cat("    ", ..., "\n", sep = "")

  robocopy <- function(from, to, exclude_dirs = character(), exclude_files = character()) {
    a <- c(shQuote(np(from)), shQuote(np(to)), "/E", "/NFL", "/NDL", "/NJH", "/NJS", "/NP", "/R:1", "/W:1", "/MT:8")
    if (length(exclude_dirs)) a <- c(a, "/XD", shQuote(np(exclude_dirs)))
    if (length(exclude_files)) a <- c(a, "/XF", shQuote(exclude_files))
    rc <- suppressWarnings(system2("robocopy", a, stdout = FALSE, stderr = FALSE))
    if (rc >= 8) stop(sprintf("robocopy failed (%d): %s -> %s", rc, from, to))
    invisible(rc)
  }
  dir_mb <- function(d) sum(file.info(list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE))$size, na.rm = TRUE) / 1024^2

  step("supeRcrit ", version, " desktop bundle -> ", out_dir)
  if (dir.exists(stage)) { info("removing previous stage"); unlink(stage, recursive = TRUE, force = TRUE) }
  if (dir.exists(stage)) stop("Could not delete ", stage, " (is the staged app still running?)")
  dir.create(stage, recursive = TRUE)

  # ------------------------------------------------------------------------------- package closure
  step("Resolving the R packages the app needs")
  ip <- utils::installed.packages()
  ip <- ip[!duplicated(ip[, "Package"]), , drop = FALSE]        # first hit on .libPaths() wins, like library()
  rownames(ip) <- ip[, "Package"]

  # Development-only packages: never ship (several app branches use them only under devtools::load_all).
  dev_only <- c("devtools", "pkgload", "usethis", "roxygen2", "testthat", "shinytest2", "chromote", "rsconnect",
                "remotes", "pak", "covr", "lintr", "styler", "knitr", "rmarkdown", "R.rsp", "kableExtra",
                "pkgbuild", "rcmdcheck", "profvis", "reactlog")

  split_deps <- function(x) {
    x <- x[!is.na(x)]
    if (!length(x)) return(character())
    x <- unlist(strsplit(x, ","))
    x <- trimws(sub("\\(.*\\)", "", x))
    x[nzchar(x) & x != "R"]
  }
  # 1) supeRcrit's own declared runtime deps (+ Suggests that the app uses at run time)
  roots <- c(split_deps(desc[1, intersect(c("Depends", "Imports"), colnames(desc))]),
             split_deps(desc[1, intersect("Suggests", colnames(desc))]))
  # 2) everything the app / package code calls: library(), require(), requireNamespace(), pkg::fn
  code_files <- c(list.files(file.path(repo, "inst", "shiny-app"), "\\.[Rr]$", recursive = TRUE, full.names = TRUE),
                  list.files(file.path(repo, "R"), "\\.[Rr]$", full.names = TRUE))
  code <- unlist(lapply(code_files, readLines, warn = FALSE, encoding = "UTF-8"))
  code <- code[!grepl("^\\s*#", code)]
  m1 <- regmatches(code, gregexpr("(library|require|requireNamespace)\\(\\s*[\"']?[A-Za-z][A-Za-z0-9.]*", code))
  m1 <- sub(".*\\(\\s*[\"']?", "", unlist(m1))
  m2 <- regmatches(code, gregexpr("\\b[A-Za-z][A-Za-z0-9.]*(?=:::?[A-Za-z._])", code, perl = TRUE))
  roots <- unique(c(roots, m1, unlist(m2)))
  base_pkgs <- rownames(ip)[ip[, "Priority"] %in% "base"]
  rec_pkgs <- rownames(ip)[ip[, "Priority"] %in% "recommended"]
  roots <- setdiff(roots, c(dev_only, "supeRcrit"))
  not_installed <- setdiff(roots, rownames(ip))
  # tokens that are not packages (false positives of the pkg:: scan) are expected here; report them anyway
  if (length(not_installed)) info("referenced but not installed (ignored): ", paste(sort(not_installed), collapse = ", "))
  roots <- intersect(roots, rownames(ip))
  if (!"supeRcrit" %in% rownames(ip) && sc_mode == "installed") stop("supeRcrit is not installed in this R; use --supercrit=source.")

  closure <- unique(c(roots, unlist(tools::package_dependencies(roots, db = ip, which = c("Depends", "Imports"), recursive = TRUE))))
  # supeRcrit's own Imports (in case of --supercrit=source on a machine where it is not installed)
  closure <- unique(c(closure, base_pkgs, rec_pkgs))
  leaked_dev <- intersect(closure, dev_only)
  if (length(leaked_dev)) info("NOTE: dev-only packages pulled in as hard dependencies (kept): ", paste(leaked_dev, collapse = ", "))
  missing_deps <- setdiff(closure, rownames(ip))
  if (length(missing_deps)) stop("Missing dependencies, install them first: ", paste(missing_deps, collapse = ", "))
  info(length(closure), " packages (+ supeRcrit); ", length(setdiff(closure, c(base_pkgs, rec_pkgs))), " beyond base/recommended")

  # ------------------------------------------------------------------------------------ base R copy
  step("Copying R ", as.character(getRversion()), " (without its library)")
  rhome <- np(R.home())
  # unins*.exe/.dat: R's own uninstaller and its log (it records the build PC's computer and user name).
  robocopy(rhome, file.path(stage, "R"),
           exclude_dirs = file.path(rhome, c("library", "doc\\manual", "tests")),
           exclude_files = c("Rprofile.site", "Renviron.site", "unins*.exe", "unins*.dat"))
  if (length(list.files(file.path(stage, "R"), "^unins", recursive = TRUE)))
    stop("R's uninstaller files leaked into the stage")
  # Neutral site files: the launcher points R_PROFILE / R_ENVIRON at app\empty anyway.
  dir.create(file.path(stage, "R", "library"), showWarnings = FALSE)

  step("Copying ", length(closure), " packages")
  prune <- c("doc", "html", "tests", "unitTests", "examples")   # vignettes, help html, tests: not needed to run
  for (p in sort(closure)) {
    src <- np(find.package(p, lib.loc = ip[p, "LibPath"]))
    robocopy(src, file.path(stage, "R", "library", p), exclude_dirs = file.path(src, prune))
  }

  # ----------------------------------------------------------------------------------- supeRcrit
  lib_stage <- file.path(stage, "R", "library")
  if (sc_mode == "installed") {
    step("Copying the installed supeRcrit (checking it is current)")
    sc_path <- np(find.package("supeRcrit"))
    inst_ver <- utils::packageDescription("supeRcrit")$Version
    if (!identical(inst_ver, version)) stop(sprintf("Installed supeRcrit is %s but the source is %s. Reinstall, or use --supercrit=source.", inst_ver, version))
    built <- utils::packageDescription("supeRcrit")$Built
    built_t <- as.POSIXct(sub("^[^;]*;[^;]*; *([^;]+);.*$", "\\1", built), tz = "UTC")
    src_files <- c(list.files(file.path(repo, c("R", "src", "inst")), recursive = TRUE, full.names = TRUE),
                   file.path(repo, c("DESCRIPTION", "NAMESPACE")))
    src_files <- src_files[!grepl("\\.(o|dll|so)$|Rplots\\.pdf$|config[/\\\\]user-settings", src_files)]
    newest <- max(file.info(src_files)$mtime)
    if (!is.na(built_t) && newest > built_t + 60) {
      nf <- src_files[which.max(file.info(src_files)$mtime)]
      stop(sprintf("Source is newer than the installed supeRcrit (built %s; %s changed %s).\nReinstall supeRcrit first, or build with --supercrit=source.",
                   format(built_t), sub(repo, "", nf, fixed = TRUE), format(newest)))
    }
    info("installed build ", format(built_t), " is current")
    robocopy(sc_path, file.path(lib_stage, "supeRcrit"),
             exclude_dirs = c(file.path(sc_path, c("doc", "html", "tests")), file.path(sc_path, "shiny-app", "config", "user-settings")),
             exclude_files = "Rplots.pdf")
  } else {
    # R CMD build makes a clean tarball (honours .Rbuildignore, drops src/*.o and *.dll), so the compile below
    # never reuses debug (-O0) objects that devtools::load_all leaves in src/, and src/ is left untouched.
    step("Building a clean supeRcrit tarball and installing it into the bundle (one compile job)")
    rcmd <- file.path(R.home("bin"), "R.exe")
    bdir <- file.path(cache, "supeRcrit-build"); unlink(bdir, recursive = TRUE); dir.create(bdir)
    owd <- setwd(bdir)
    rc <- tryCatch(system2(rcmd, c("CMD", "build", "--no-build-vignettes", "--no-manual", "--no-resave-data", shQuote(repo))),
                   finally = setwd(owd))
    tgz <- list.files(bdir, "^supeRcrit_.*\\.tar\\.gz$", full.names = TRUE)
    if (rc != 0 || length(tgz) != 1) stop("R CMD build failed")
    old <- Sys.getenv(c("MAKEFLAGS", "R_LIBS"), unset = NA)
    Sys.setenv(MAKEFLAGS = "-j1", R_LIBS = lib_stage)
    rc <- tryCatch(system2(rcmd, c("CMD", "INSTALL", "--no-docs", "--no-multiarch", "--no-test-load",
                                   paste0("--library=", shQuote(lib_stage)), shQuote(np(tgz)))),
                   finally = for (k in names(old)) if (is.na(old[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(old[k])))
    if (rc != 0) stop("R CMD INSTALL failed")
    unlink(file.path(lib_stage, "supeRcrit", "shiny-app", "config", "user-settings"), recursive = TRUE)
  }
  unlink(file.path(lib_stage, "supeRcrit", "shiny-app", "Rplots.pdf"))

  # Refuse an unoptimised engine: GCC records its flags in the DLL's debug info ("GNU C++17 ... -O0").
  dll <- file.path(lib_stage, "supeRcrit", "libs", "x64", "supeRcrit.dll")
  if (!file.exists(dll)) stop("supeRcrit.dll missing from the bundle")
  bytes <- readBin(dll, "raw", file.size(dll))
  prod <- vapply(grepRaw("GNU C", bytes, fixed = TRUE, all = TRUE), function(p) {
    s <- bytes[p:min(length(bytes), p + 600L)]; z <- which(s == as.raw(0L))[1]
    if (!is.na(z)) s <- s[seq_len(z - 1L)]
    tryCatch(rawToChar(s), error = function(e) "")
  }, character(1))
  last_opt <- sub("^.*(-O[0-3sgz]?)\\b.*$", "\\1", prod[grepl("-O", prod, fixed = TRUE)])
  if (any(last_opt == "-O0"))
    stop("The bundled supeRcrit.dll was compiled with -O0 (unoptimised debug objects from devtools::load_all), ",
         "which makes the C++ engines several times slower. Use --supercrit=source, or reinstall with R CMD INSTALL --preclean.")
  rm(bytes)
  info(sprintf("supeRcrit.dll: %.1f MB, %s", file.size(dll) / 1024^2,
               if (length(last_opt)) paste("compiled with", paste(unique(last_opt), collapse = "/")) else "no debug info (stripped, optimised build)"))

  # ------------------------------------------------------------------------------------------- JRE
  step("Java runtime")
  jre_opt <- opt("jre")
  jre_zip <- NULL
  jre_src <- NULL   # Adoptium source-tarball link (for --sources)
  if (!is.null(jre_opt) && dir.exists(jre_opt)) {
    robocopy(jre_opt, file.path(stage, "jre"))
  } else {
    if (!is.null(jre_opt)) jre_zip <- np(jre_opt) else {
      sha256 <- function(f) tolower(gsub("\\s", "", system2("certutil", c("-hashfile", shQuote(f), "SHA256"), stdout = TRUE)[2]))
      meta_url <- "https://api.adoptium.net/v3/assets/latest/21/hotspot?architecture=x64&image_type=jre&os=windows&vendor=eclipse"
      meta <- tryCatch(jsonlite::fromJSON(meta_url, simplifyVector = FALSE), error = function(e) NULL)
      pkg <- NULL; rel <- NULL
      for (m in meta) if (grepl("\\.zip$", m$binary$package$name)) { pkg <- m$binary$package; rel <- m$release_name; break }
      if (is.null(pkg)) {
        # Offline / API down: reuse the newest cached JRE, checked against the checksum saved with it.
        cz <- list.files(cache, "^OpenJDK21U-jre_x64_windows_hotspot_.*\\.zip$", full.names = TRUE)
        if (!length(cz)) stop("Adoptium API unreachable and no cached JRE: connect to the internet or pass --jre=PATH.")
        jre_zip <- cz[which.max(file.info(cz)$mtime)]
        sc <- paste0(jre_zip, ".sha256")
        if (file.exists(sc) && !identical(sha256(jre_zip), tolower(trimws(readLines(sc, warn = FALSE)[1]))))
          stop("Cached JRE ", basename(jre_zip), " does not match its saved checksum.")
        info("Adoptium API unreachable - using the cached ", basename(jre_zip))
      } else {
        jre_zip <- file.path(cache, pkg$name)
        if (!file.exists(jre_zip)) {
          info("downloading ", pkg$name, " (", round(pkg$size / 1024^2), " MB) ...")
          old_to <- options(timeout = max(1800, getOption("timeout"))); on.exit(options(old_to), add = TRUE)
          utils::download.file(pkg$link, jre_zip, mode = "wb", quiet = TRUE)
        }
        if (!identical(sha256(jre_zip), tolower(pkg$checksum))) { unlink(jre_zip); stop("JRE checksum mismatch; deleted the download, run again.") }
        writeLines(tolower(pkg$checksum), paste0(jre_zip, ".sha256"))
        info(rel, " (sha256 verified)")
        # The JRE's source tarball (for --sources) is only listed by the release_name endpoint.
        if (do_sources)
          jre_src <- tryCatch(jsonlite::fromJSON(sprintf(
            "https://api.adoptium.net/v3/assets/release_name/eclipse/%s?architecture=x64&image_type=jre&os=windows&project=jdk",
            utils::URLencode(rel, reserved = TRUE)), simplifyVector = FALSE)$source, error = function(e) NULL)
      }
    }
    tmp <- file.path(cache, "jre-unpack"); unlink(tmp, recursive = TRUE); dir.create(tmp)
    utils::unzip(jre_zip, exdir = tmp)
    top <- list.dirs(tmp, recursive = FALSE)
    if (length(top) != 1 || !file.exists(file.path(top, "bin", "server", "jvm.dll"))) stop("Unexpected JRE zip layout.")
    robocopy(top, file.path(stage, "jre"))
    unlink(tmp, recursive = TRUE)
  }
  if (!file.exists(file.path(stage, "jre", "bin", "server", "jvm.dll"))) stop("jre\\bin\\server\\jvm.dll missing")

  # ---------------------------------------------------------------------------------- app + launcher
  step("App entry point, launcher, notices")
  dir.create(file.path(stage, "app"))
  file.copy(file.path(repo, "desktop", "app", c("launch.R", "selftest.R")), file.path(stage, "app"))
  file.create(file.path(stage, "app", "empty"))

  csc <- file.path(Sys.getenv("WINDIR"), "Microsoft.NET", "Framework64", "v4.0.30319", "csc.exe")
  if (!file.exists(csc)) stop("C# compiler not found: ", csc)
  lsrc <- file.path(repo, "desktop", "launcher")
  ver4 <- paste(c(strsplit(version, "[.-]")[[1]], "0", "0", "0")[1:4], collapse = ".")
  vfile <- file.path(cache, "version.cs")
  writeLines(c("using System.Reflection;",
               sprintf('[assembly: AssemblyVersion("%s")]', ver4),
               sprintf('[assembly: AssemblyFileVersion("%s")]', ver4),
               sprintf('[assembly: AssemblyInformationalVersion("%s")]', version),
               sprintf('[assembly: AssemblyCopyright("%s")]', "MIT licence - see LICENSE.txt")), vfile)
  rc <- system2(csc, c("/nologo", "/target:winexe", "/platform:anycpu", "/optimize+",
                       paste0("/win32icon:", shQuote(np(file.path(lsrc, "supeRcrit.ico")))),
                       paste0("/win32manifest:", shQuote(np(file.path(lsrc, "supeRcrit.manifest")))),
                       paste0("/out:", shQuote(np(file.path(stage, "supeRcrit.exe")))),
                       "/r:System.Windows.Forms.dll", "/r:System.Drawing.dll", "/r:System.Management.dll",
                       shQuote(np(file.path(lsrc, "supeRcrit-launcher.cs"))), shQuote(np(vfile))))
  if (rc != 0) stop("Compiling the launcher failed")

  # Licence / third-party notices
  file.copy(file.path(repo, "LICENSE.md"), file.path(stage, "LICENSE.txt"))
  pk <- sort(c(closure, "supeRcrit"))
  lic <- vapply(pk, function(p) {
    d <- utils::packageDescription(p, lib.loc = lib_stage)
    sprintf("%-22s %-12s %s", p, d$Version, gsub("\\s+", " ", if (is.null(d$License)) "?" else d$License))
  }, character(1))
  jre_rel <- tryCatch(sub("^JAVA_VERSION=\"?([^\"]*)\"?$", "\\1", grep("^JAVA_VERSION=", readLines(file.path(stage, "jre", "release")), value = TRUE)),
                      error = function(e) "21")
  writeLines(c(
    "supeRcrit desktop - third-party software",
    "=========================================",
    "",
    "This application bundles unmodified copies of the following free software. Each component is",
    "distributed under its own licence; licence texts are in the folders named below.",
    "",
    sprintf("* R %s - GNU GPL-2 | GPL-3 (R\\COPYING, R\\share\\licenses). Source: https://cran.r-project.org/", getRversion()),
    sprintf("* Eclipse Temurin JRE %s - GPL-2.0 with Classpath Exception (jre\\legal). Source: https://adoptium.net/", jre_rel),
    "* The R packages below (licence as declared by each package; full texts in R\\share\\licenses or the",
    "  package folder R\\library\\<package>). Sources: https://cran.r-project.org/ (CRAN packages),",
    "  https://github.com/CDK-R/depict (depict), https://github.com/Deniz-Koseoglu/supeRcrit (supeRcrit).",
    "",
    sprintf("%-22s %-12s %s", "Package", "Version", "License"),
    lic,
    "",
    "Corresponding source code for every GPL-licensed component is available on request from the",
    "distributor of this application, and from the public sources listed above."
  ), file.path(stage, "THIRD-PARTY-NOTICES.txt"), useBytes = TRUE)

  writeLines(c(
    sprintf("supeRcrit %s for Windows", version),
    "",
    "Start: double-click supeRcrit.exe (or the Start-menu / desktop shortcut).",
    "The first start after installation can take a minute or two; later starts are faster.",
    "The app opens in its own window. Close that window to quit (or right-click the tray icon > Quit).",
    "",
    "Nothing else needs to be installed: R and Java are included in this folder.",
    "Your saved settings and calculations are kept in your user profile, not in this folder.",
    "",
    "Trouble? Right-click the tray icon > Show log file, or run:  supeRcrit.exe --selftest",
    "Logs: %LOCALAPPDATA%\\supeRcrit\\desktop\\logs"
  ), file.path(stage, "README.txt"))

  # Long paths: Windows Explorer / older tools fail above 260 characters.
  rel <- list.files(stage, recursive = TRUE, all.files = TRUE)
  longest <- max(nchar(rel))
  info(sprintf("longest relative path inside the app folder: %d chars (install root adds ~%d)", longest,
               nchar(np(file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "supeRcrit"))) + 1))
  if (longest > 170) warning("Some paths are long (", longest, " chars); deep unzip locations may exceed Windows' 260-char limit.")
  info(sprintf("app folder size: %.0f MB (%d files)", dir_mb(stage), length(rel)))

  # ------------------------------------------------------------------------------------------- tests
  run_exe <- function(...) {
    exe <- np(file.path(stage, "supeRcrit.exe"))
    # Start-Process -Wait returns the exit code of a GUI-subsystem exe.
    ps <- sprintf("$p = Start-Process -FilePath '%s' -ArgumentList '%s' -Wait -PassThru; exit $p.ExitCode",
                  gsub("'", "''", exe), paste(c(...), collapse = " "))
    system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-Command", shQuote(ps)))
  }
  latest_log <- function(pattern) {
    f <- list.files(file.path(Sys.getenv("LOCALAPPDATA"), "supeRcrit", "desktop", "logs"), pattern, full.names = TRUE)
    if (length(f)) f[which.max(file.info(f)$mtime)] else NA_character_
  }
  if (do_test) {
    step("Smoke test: start the staged app headless, then keep a real (headless browser) session open")
    rc <- run_exe("--smoke-test", "--timeout=600")
    lf <- latest_log("-smoke\\.log$")
    if (!is.na(lf)) {
      l <- readLines(lf, warn = FALSE)
      cat(paste0("    ", grep("READY|App is up|SMOKE|Session|Rejected|Error", l, value = TRUE)), sep = "\n"); cat("\n")
    }
    if (rc != 0) stop("Smoke test FAILED (exit ", rc, "). Log: ", lf)
    info("smoke test passed")

    step("Self-test (Java, chemistry, engines, worker, every app module)")
    rc <- run_exe("--selftest", "--quiet", "--timeout=900")
    lf <- latest_log("-selftest\\.log$")
    if (!is.na(lf)) { l <- readLines(lf, warn = FALSE); cat(sub("^.*\\[R\\] ", "    ", grep("\\[(PASS|FAIL|WARN)\\]|warning:", l, value = TRUE)), sep = "\n"); cat("\n") }
    if (rc != 0) stop("Self-test FAILED (exit ", rc, "). Log: ", lf)
    info("self-test passed")
  }

  # ----------------------------------------------------------------------------------------- outputs
  if (do_zip) {
    step("Portable zip")
    zip_out <- file.path(out_dir, sprintf("supeRcrit-%s-win64-portable.zip", version))
    unlink(zip_out)
    tar <- file.path(Sys.getenv("WINDIR"), "System32", "tar.exe")   # Windows' bsdtar writes .zip with -a
    rc <- system2(tar, c("-a", "-c", "-f", shQuote(np(zip_out)), "-C", shQuote(np(dirname(stage))), "supeRcrit"))
    if (rc != 0) stop("zip failed")
    info(sprintf("%s (%.0f MB)", zip_out, file.size(zip_out) / 1024^2))
  }

  if (do_installer) {
    step("Installer (Inno Setup)")
    setup <- file.path(out_dir, sprintf("supeRcrit-%s-win64-setup.exe", version))
    unlink(setup)   # never leave an older build's installer next to this build's zip
    iscc <- opt("iscc")
    if (!is.null(iscc)) {
      if (!file.exists(iscc)) stop("--iscc=", iscc, " does not exist")
    } else {
      cand <- c(file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "Inno Setup 6", "ISCC.exe"),
                file.path(Sys.getenv("ProgramFiles(x86)"), "Inno Setup 6", "ISCC.exe"),
                file.path(Sys.getenv("ProgramFiles"), "Inno Setup 6", "ISCC.exe"),
                file.path(out_dir, "tools", "InnoSetup", "ISCC.exe"))
      iscc <- cand[file.exists(cand)][1]
      if (is.na(iscc))
        stop("Inno Setup 6 not found. Install it (free: https://jrsoftware.org/isdl.php, or ",
             "`winget install JRSoftware.InnoSetup`), pass --iscc=PATH\\ISCC.exe, or build with --no-installer.")
    }
    rc <- system2(iscc, c("/Q", paste0("/DAppVersion=", version),
                          paste0("/DStageDir=", shQuote(np(stage))),
                          paste0("/DOutputDir=", shQuote(np(out_dir))),
                          paste0("/DLauncherDir=", shQuote(np(lsrc))),
                          shQuote(np(file.path(repo, "desktop", "installer", "supeRcrit.iss")))))
    if (rc != 0) stop("Inno Setup failed")
    if (!file.exists(setup) || file.info(setup)$mtime < t_start) stop("Inno Setup reported success but ", setup, " was not written")
    info(sprintf("%s (%.0f MB)", setup, file.size(setup) / 1024^2))
  }

  # ------------------------------------------------------------------------------- corresponding source
  if (do_sources) {
    step("Downloading the source code of the bundled components (--sources)")
    sdir <- file.path(out_dir, "sources"); dir.create(sdir, showWarnings = FALSE)
    old_to <- options(timeout = max(1800, getOption("timeout"))); on.exit(options(old_to), add = TRUE)
    fetch <- function(urls, dest) {
      if (file.exists(dest)) return(TRUE)
      for (u in urls) if (isTRUE(tryCatch(utils::download.file(u, dest, mode = "wb", quiet = TRUE) == 0, error = function(e) FALSE, warning = function(w) FALSE))) return(TRUE)
      unlink(dest); FALSE
    }
    got <- character(); miss <- character()
    rv <- as.character(getRversion())
    rmaj <- strsplit(rv, ".", fixed = TRUE)[[1]][1]
    f <- sprintf("R-%s.tar.gz", rv)
    if (fetch(sprintf("https://cran.r-project.org/src/base/R-%s/%s", rmaj, f), file.path(sdir, f))) got <- c(got, f) else miss <- c(miss, f)
    if (!is.null(jre_src) && !is.null(jre_src$link)) {
      if (fetch(jre_src$link, file.path(sdir, jre_src$name))) got <- c(got, jre_src$name) else miss <- c(miss, jre_src$name)
    } else miss <- c(miss, "JRE source (download it from https://adoptium.net/ for the bundled release)")
    for (p in setdiff(sort(c(closure, "supeRcrit")), base_pkgs)) {
      d <- utils::packageDescription(p, lib.loc = lib_stage)
      f <- sprintf("%s_%s.tar.gz", p, d$Version)
      urls <- if (!is.null(d$RemoteType) && d$RemoteType == "github") {
        sprintf("https://github.com/%s/%s/archive/%s.tar.gz", d$RemoteUsername, d$RemoteRepo, d$RemoteSha)
      } else if (p == "supeRcrit") {
        sprintf("https://github.com/Deniz-Koseoglu/supeRcrit/archive/refs/tags/v%s.tar.gz", d$Version)
      } else c(sprintf("https://cran.r-project.org/src/contrib/%s", f),
               sprintf("https://cran.r-project.org/src/contrib/Archive/%s/%s", p, f))
      if (fetch(urls, file.path(sdir, f))) got <- c(got, f) else miss <- c(miss, f)
    }
    writeLines(c(sprintf("Source code for supeRcrit desktop %s (%d files).", version, length(got)), "",
                 got, "", if (length(miss)) c("NOT downloaded (obtain manually):", miss)),
               file.path(sdir, "SOURCES.txt"))
    info(sprintf("%d source archives in %s (%.0f MB)%s", length(got), sdir, dir_mb(sdir),
                 if (length(miss)) sprintf("; %d missing - see SOURCES.txt", length(miss)) else ""))
  }

  step("Done.")
})
