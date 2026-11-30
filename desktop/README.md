# supeRcrit desktop (Windows)

A self-contained Windows build of the supeRcrit app for people who do not use R. A user downloads one
installer, clicks through it (no admin rights needed), and starts **supeRcrit** from the Start menu. R and
Java are bundled. Nothing else needs to be installed.

```
desktop/
  build_desktop.R            builds everything (run from the package root)
  app/launch.R               R entry point: loads the app, serves it on 127.0.0.1, stops when the window closes
  app/selftest.R             end-to-end check of a bundle (supeRcrit.exe --selftest)
  launcher/supeRcrit-launcher.cs   supeRcrit.exe source (compiled with the C# compiler built into Windows)
  launcher/supeRcrit.ico / .manifest
  installer/supeRcrit.iss    Inno Setup 6 script (per-user installer)
```

`desktop/` is excluded from the R package (`.Rbuildignore`).

## Build a release

Requirements on the build PC: Windows x64, the R version you want to ship with every app package installed
(the build script reports anything missing), internet access (first build only, to download the JRE), and
[Inno Setup 6](https://jrsoftware.org/isdl.php) for the installer. A portable Inno Setup at
`<out>\tools\InnoSetup\ISCC.exe` is also found.

```r
# from the package root:
Rscript desktop/build_desktop.R                        # builds a clean, optimised supeRcrit from this source tree
Rscript desktop/build_desktop.R --supercrit=installed  # or copy the installed supeRcrit (no compile)
```

The default build makes a clean `R CMD build` tarball and compiles it at `-O2`. `devtools::load_all`
leaves `-O0` debug objects in `src/`, and a plain `R CMD INSTALL .` quietly reuses them. The build
refuses any `supeRcrit.dll` compiled with `-O0`.

Output goes to `<drive>:\supeRcrit-desktop-build\` (`--out=` to change it; keep the path short):

| File | What it is |
|---|---|
| `supeRcrit-<ver>-win64-setup.exe` | the installer to put on the website |
| `supeRcrit-<ver>-win64-portable.zip` | no-install version: unzip, double-click `supeRcrit.exe` |
| `stage\supeRcrit\` | the unpacked app folder |
| `sources\` | only with `--sources`: source code of R, every bundled package and the JRE |

The script tests the staged app before packaging it:

* `supeRcrit.exe --smoke-test` starts the app hidden. It then opens a real session with a headless
  Edge or Chrome and keeps it for 60 s through the whole module start-up. A module that errors at
  start-up closes real sessions ("Disconnected from the server"), so this check fails the build. It was
  verified with a deliberately planted start-up error.
* `supeRcrit.exe --selftest` runs `app/selftest.R`. It checks Java, rcdk, depict, xgboost, the C++
  engine, the experimental-property DB keys and a callr worker (with its own JVM), then initialises
  every module in a mock session. Errors that only appear in the mock session are reported as `[WARN]`:
  a mock session lacks the browser's input values.

If either test fails, the build stops and prints the log path. Users can run the same self-test from the
Start menu (*supeRcrit self-test*), which helps with support.

Release checklist: bump `Version` in DESCRIPTION → reinstall supeRcrit → run the build → install the
setup.exe on a clean Windows PC or in Windows Sandbox and run *supeRcrit self-test* from the Start menu →
upload. Keep the `AppId` in `supeRcrit.iss` unchanged forever, because that is how an update finds the
existing installation.

## How it works at run time

1. `supeRcrit.exe` (single instance) starts `R\bin\x64\Rscript.exe app\launch.R` hidden. The environment
   is sanitised: `JAVA_HOME` points to the bundled JRE, no user R library or profile is used, and `PATH`
   contains only the bundle and system32. A user's own R or Java installation cannot interfere.
2. A small "Starting supeRcrit…" window is shown until `launch.R` reports `SUPERCRIT_READY`. That happens
   once app.R is sourced and httpuv is listening on a random `127.0.0.1` port, so no firewall prompt appears.
3. The app opens in a Microsoft Edge `--app` window with no address bar and its own profile. Chrome is the
   next choice and the default browser the last. A tray icon offers Open / Show log / Quit.
4. When the last app window closes, `launch.R` stops R after 20 s. The grace period means a reload does
   not kill it. The launcher then exits. Quitting from the tray kills the whole R process tree, including
   callr workers.

Logs: `%LOCALAPPDATA%\supeRcrit\desktop\logs`. User data such as saved settings and calculations stays
in R's per-user dir (`%APPDATA%\R\data\R\supeRcrit`), outside the app folder, so it survives updates and
uninstalls. `SUPERCRIT_MAX_WORKERS` is set from the PC's RAM (≈ RAM−3 GB, one worker per GB). It caps
the parallel solubility workers, each of which is a full R process with its own JVM.

## Before publishing on the website

* **Code signing.** An unsigned installer triggers SmartScreen ("Windows protected your PC" → *More info*
  → *Run anyway*). Sign `supeRcrit.exe` and the setup with an OV code-signing certificate. Azure Artifact
  Signing is not offered to publishers in Turkey. Signing shows your verified name immediately, and the
  warning fades as reputation builds. Inno Setup can sign during the build (`SignTool=` in the `.iss`).
* **Licences.** The bundle redistributes R (GPL), the Temurin JRE (GPLv2 + Classpath Exception) and the
  CRAN, GitHub and LGPL packages. `THIRD-PARTY-NOTICES.txt` lists all of them. To meet the
  "corresponding source" obligation, build once with `--sources` and offer the `sources\` folder from the
  same download page.
* **Offline use.** Everything runs offline except looking up a molecule by CAS number or name, which
  uses PubChem. A SMILES or a database entry works without internet. The few MathJax-rendered formulas in
  Cost Analysis also need internet; the help-page equations (KaTeX) are bundled.
* **Not included.** The CS25/JCOSMO LLE engine (needs a JDK + JCOSMO; it hides itself automatically),
  macOS and Linux. For Mac users, use the hosted (shinyapps.io/Posit Connect) version; see DEPLOYMENT.md.
