# supeRcrit desktop (Windows): building and releasing

A self-contained Windows build of the supeRcrit app for people who do not use R. A user downloads one
installer, clicks through it (no admin rights needed; they may choose the folder and the Start menu and
desktop shortcuts), and starts **supeRcrit** from the Start menu or the desktop. The app opens in its own
window. R and Java are bundled. Nothing else needs to be installed.

```
desktop/
  build_desktop.R            builds everything (run from the package root)
  app/launch.R               R entry point: loads the app, serves it on 127.0.0.1, stops when the window closes
  app/selftest.R             end-to-end check of a bundle (supeRcrit.exe --selftest)
  launcher/*.cs              supeRcrit.exe source (compiled with the C# compiler built into Windows), incl.
                             UpdateCheck.cs (update check) and Strings.cs (Turkish / Russian texts)
  launcher/supeRcrit.ico / .manifest
  installer/supeRcrit.iss    Inno Setup 6 script (per-user installer; all-users on request)
```

`desktop/` is excluded from the R package (`.Rbuildignore`).

## Build a release

Requirements on the build PC:

* Windows x64 and the R version you want to ship, with every app package installed (the build lists
  anything missing).
* [Rtools 4.5](https://cran.r-project.org/bin/windows/Rtools/) for the default build, which compiles supeRcrit.
* Internet access for the first build (Temurin JRE, WebView2 SDK). Later builds work offline from `<out>\cache`.
* Inno Setup 6 for the installer. The build uses the portable copy in `<out>\tools\InnoSetup\` first (6.7.4,
  the tested version), then an installed Inno Setup 6, then Inno Setup 7 (with an "untested" warning). It
  prints which one it uses.
* For a public release: a code-signing certificate (see [Code signing](#code-signing)).

```r
# from the package root:
Rscript desktop/build_desktop.R                        # builds a clean, optimised supeRcrit from this source tree
Rscript desktop/build_desktop.R --supercrit=installed  # or copy the installed supeRcrit (no compile)
```

The default build makes a clean `R CMD build` tarball and compiles it with the flags in `src/Makevars.win`
(`-O3`). `devtools::load_all` leaves `-O0` debug objects in `src/`, and a plain `R CMD INSTALL .` quietly
reuses them. The build refuses any `supeRcrit.dll` compiled with `-O0`.

Output goes to `<drive>:\supeRcrit-desktop-build\` (`--out=` to change it; keep the path short):

| File | What it is |
|---|---|
| `supeRcrit-<ver>-win64-setup.exe` | the installer to publish |
| `supeRcrit-<ver>-win64-portable.zip` | no-install version: unzip, double-click `supeRcrit.exe` |
| `supeRcrit-<ver>-packages.csv` | manifest of every bundled R package (version, build, source); also in the app as `app\packages.csv` |
| `stage\supeRcrit\` | the unpacked app folder |
| `library-<ver>\` | only with `--freeze`: the bundled packages, for rebuilding this release |
| `sources\` | only with `--sources`: source code of R, every bundled package, the JRE and supeRcrit |

Other options (full list at the top of `build_desktop.R`): `--no-installer`, `--no-zip`, `--no-test`,
`--jre=PATH`, `--iscc=PATH`, `--webview2=VER` (default 1.0.4370.26, pinned by sha256; another version also
needs `--webview2-sha256=`), `--update-url=URL|none`, `--download-url=URL`, and the signing and
reproducibility options below.

### What the build checks

* **Before the long part:** Rtools, Inno Setup, the signing certificate, `--sources` prerequisites, and the
  WebView2 SDK. The SDK `.nupkg` must match its pinned sha256, and its three DLLs must carry a valid
  Microsoft signature.
* **Source state:** the git commit is stamped into `supeRcrit.exe`, `README.txt` and the package manifest.
  If the working tree has uncommitted changes, the build warns loudly and marks the commit `+dirty`.
* **Package changes:** the new manifest is compared with the newest other `supeRcrit-*-packages.csv` in
  `<out>`. Added, removed, updated and rebuilt packages are printed.
* **Tests of the staged app**, which run on the signed files when signing is on:
  * `supeRcrit.exe --smoke-test` starts the app hidden. It then opens a real session in the same kind of
    window users get: a WebView2 app window placed off-screen, never activated and not in the taskbar.
    Without the WebView2 Runtime it uses a headless Edge or Chrome instead. The session is kept for 60 s through the
    whole module start-up. A module that errors at start-up closes real sessions ("Disconnected from the
    server"), so this check fails the build (the headless-browser version was verified with a deliberately
    planted start-up error). Then requests without the access key must be refused (HTTP 403), and the
    quit request must stop R cleanly.
  * `supeRcrit.exe --selftest` runs `app/selftest.R`. It checks Java, rcdk, depict, xgboost, the C++
    engine, the experimental-property DB keys, a callr worker (with its own JVM), *Parallel workers (no
    network port)* (callr processes, so no firewall prompt), that the user-data folder is writable, and
    *Safe user-data writes* (atomic replace with a `.bak` copy; a damaged file falls back to it). Then it
    initialises every module in a mock session. Errors that only appear in the mock session are reported
    as `[WARN]`: a mock session lacks the browser's input values.

If a test fails, the build stops and prints the log path. Users can run the same self-test from the Start
menu (*supeRcrit self-test*, created with the Start menu shortcut) or as `supeRcrit.exe --selftest`, which
helps with support.

### Reproducible rebuilds

* `--freeze` (or `--freeze=DIR`) saves the bundled packages, except base R and supeRcrit, plus the manifest
  into `<out>\library-<ver>` after a successful build. The folder must not exist yet. It also saves the
  packages supeRcrit only compiles against (`LinkingTo`, such as RcppEigen). They are not bundled in the
  app, but a rebuild needs them to compile supeRcrit.
* `--library=DIR` takes every package that is not part of R itself only from `DIR`. Base packages always come
  from R home. Recommended packages come from `DIR` if present, else from R home. The build stops if a
  package is missing from `DIR`, or if `DIR` was built for another R x.y. Use it to rebuild a release, or to
  ship a fix without silently updating 200 packages: `--library=<out>\library-<previous version>`.
* `--sources` downloads supeRcrit's own source from GitHub. It uses tag `v<ver>` if that tag is the built
  commit, otherwise the commit itself. The commit must therefore be pushed; the build stops early and
  explains how if it is not. The archives of supeRcrit and of packages installed from GitHub carry the
  short commit in their names (`supeRcrit_<ver>_<commit>.tar.gz`), because such a package can change
  without a new version number.

### Release checklist

1. Bump `Version` in DESCRIPTION and commit everything (`git status` clean).
2. Tag and push: `git tag v<ver>` then `git push origin master v<ver>`.
3. Build, signed, saving the package set and the sources:
   `Rscript desktop/build_desktop.R --freeze --sources --sign-thumbprint=<thumbprint>`. To keep the previous
   release's packages, add `--library=<out>\library-<previous version>`. Without it, the build ships what is
   installed now. Either way, read the printed package changes.
4. Test in **Windows Sandbox** (Windows 10/11 Pro: *Turn Windows features on or off* → Windows Sandbox,
   then restart). It is a clean, throw-away Windows. From the package root run
   `powershell -ExecutionPolicy Bypass -File desktop\sandbox\Test-InSandbox.ps1`. Unattended, it installs the
   published setup (`-LocalBuild`: the one in the build folder), runs the self-test and smoke test, starts
   the app, screenshots it and closes it, repeats in the app's own window if the sandbox lacked the WebView2
   Runtime, uninstalls, and smoke-tests the portable zip. Results land in `<out>\sandbox-test\run-<time>`
   (`SUMMARY.txt`, logs, screenshots). Afterwards, right-click the setup → Properties → Digital Signatures
   should show your name.
5. Publish a GitHub release `v<ver>` with the setup and the portable zip attached, and offer `sources\` from
   the same place. Do not mark it draft or pre-release. The app's update check reads GitHub's "latest
   release", so publishing it is what tells users about the new version.

Keep the `AppId` in `supeRcrit.iss` unchanged forever. It is how an update finds the existing installation.

## How it works at run time

1. `supeRcrit.exe` (single instance) starts `R\bin\x64\Rscript.exe app\launch.R` hidden. The environment
   is sanitised: `JAVA_HOME` points to the bundled JRE, no user R library or profile is used, and `PATH`
   contains only the bundle and system32. A user's own R or Java installation cannot interfere. If Windows
   is set to use a proxy (common on company networks), the launcher passes it to R as
   `HTTP_PROXY`/`HTTPS_PROXY`, so PubChem lookups work. It never overrides proxy variables the user set.
2. **supeRcrit's own window** opens at once, drawn by the Microsoft Edge WebView2 control, and shows a
   loading page ("Starting supeRcrit…") until `launch.R` reports `SUPERCRIT_READY`. That happens once
   app.R is sourced and httpuv is listening on a random `127.0.0.1` port, so no firewall prompt appears.
   The window then loads the app. Links to other sites open in the default browser. Downloads (CSV, PDF
   and other exports) ask where to save the file, in the usual *Save As* dialog.
3. The WebView2 Runtime is part of Windows 11 and is installed on Windows 10 through Windows Update/Edge.
   Only the small SDK DLLs ship next to `supeRcrit.exe`. If the runtime is missing or fails, the launcher
   falls back to browser mode: an Edge `--app` window, then Chrome, then the default browser, with a tray
   icon. `--browser` forces this. Only in browser mode does a small "Starting supeRcrit…" splash window
   show until the app is up.
4. **Access key.** Each start creates a random key. The launcher opens `http://127.0.0.1:<port>/?token=…`, and
   `launch.R` swaps the key for a cookie. Page requests and app sessions without it are refused (HTTP 403).
   Web pages in a browser and other Windows users on the same PC therefore cannot open or drive the app,
   even though it listens on a local port. It does not shield the app from programs running as the same
   Windows user: they could read the key from `%LOCALAPPDATA%\supeRcrit\desktop\port.txt` (and can read
   the user's files anyway).
5. **Quitting.** Closing the window stops R at once, through `/__supercrit/quit`. In window mode R's own
   idle stop is only a safety net, for a launcher that was killed: it fires 10 minutes after the page lost
   its connection (`SUPERCRIT_IDLE_GRACE=600`). In browser mode, R stops 20 s after the last tab closes, so
   a reload does not kill it. If the app hits an unexpected error, that session ends, but R stays
   up for 10 minutes so the user can reload. R also stops if no window connects within 15 minutes.
   Starting supeRcrit again while it runs brings the existing window to the front.
6. **Update check.** At most once a day, the launcher asks `api.github.com` whether a newer supeRcrit release
   exists. The request carries only the app version (in the User-Agent); like any web request it shows
   GitHub the PC's IP address. A newer version shows a notice with a download link. Nothing is downloaded
   or installed automatically. Switch it off in the window menu or with `SUPERCRIT_NO_UPDATE_CHECK=1`;
   builds made with `--update-url=none` never check.

Logs: `%LOCALAPPDATA%\supeRcrit\desktop\logs`. User data such as saved settings and calculations stays
in R's per-user dir (`%APPDATA%\R\data\R\supeRcrit`), outside the app folder, so it survives updates and
uninstalls. `SUPERCRIT_MAX_WORKERS` is set from the PC's RAM (≈ RAM−3 GB, one worker per GB). It caps
the parallel solubility workers, each of which is a full R process with its own JVM.

## Installing

The installer installs per user by default: no admin rights, no UAC prompt.

* **Folder.** A first install asks where to install supeRcrit; the default is
  `%LOCALAPPDATA%\Programs\supeRcrit`. *Browse…* adds `\supeRcrit` to the folder picked, so choosing
  `D:\Apps` installs into `D:\Apps\supeRcrit`. The installer explains the problem and stays on the page
  for:
  * a folder that already holds other files. supeRcrit needs a folder of its own, because the uninstaller
    deletes its `R`, `jre` and `app` folders wholesale. An empty folder or an existing supeRcrit folder is
    fine.
  * a path too long for Windows' 260-character limit. R and its packages cannot open longer paths. The
    folder path may have at most 254 − *L* characters, where *L* is the longest path inside the app folder
    (the build prints it and passes it to the installer and the launcher); for example, *L* = 131 allows
    123 characters. The installer keeps 4 characters more in reserve than the launcher, for the `.old`
    names an update gives the previous version while it replaces it.
  * per-user installs: a folder the user may not write to, such as Program Files. The message suggests
    the default folder, or asking IT for an all-users install.

  Updates skip this page and install into the existing folder.
* **Shortcuts.** Under *Additional shortcuts*: *Create a Start menu shortcut* (supeRcrit and *supeRcrit
  self-test*) and *Create a desktop shortcut*, both ticked by default. An update offers the previous
  install's choices. Unticking one during an update removes the shortcut the earlier install made.
* **Taskbar.** Windows does not let installers pin programs to the taskbar, so the installer's last page
  gives a tip instead: start supeRcrit, right-click its taskbar button, and choose *Pin to taskbar*.

### IT departments and silent installs

For a machine-wide, unattended install, run it from an administrator prompt. It then installs into
`Program Files\supeRcrit`, with shortcuts for every user of the PC:

```
supeRcrit-<ver>-win64-setup.exe /ALLUSERS /VERYSILENT /SUPPRESSMSGBOXES /LOG="C:\Temp\supeRcrit-setup.log"
```

Inno Setup's usual switches also work. `/DIR="D:\Apps\supeRcrit"` sets the folder.
`/TASKS="startmenuicon"` selects only the shortcuts listed (`startmenuicon`, `desktopicon`; `/TASKS=""`
for none). `/MERGETASKS="!desktopicon"` keeps the defaults minus one. A silent install checks the folder
just like the folder page. If it refuses the folder, it exits with code 7 and writes the reason to the log.

An all-users install outside Program Files must go into a folder that standard users cannot write to.
Setup does not change the folder's permissions, and a new folder at a drive root, such as
`D:\Apps\supeRcrit`, usually inherits *Authenticated Users: Modify*. Any user of the PC could then replace
the program files that every other user runs. Create the parent folder first and restrict it to
administrators (read and execute for users), or keep the default `Program Files\supeRcrit`.

## Code signing

**What it is.** A digital signature on `supeRcrit.exe`, its DLLs and the installer. It proves who published
them and that nobody has changed them since. It comes from a *code-signing certificate*: a certificate
authority checks that you or your company really exist, then issues a certificate in that name.

**Why it matters.** Windows treats unsigned downloads as suspicious. SmartScreen shows "Windows protected
your PC", and users must click *More info* → *Run anyway*. On Windows 11 PCs with Smart App Control
switched on, an unsigned app is blocked outright, with no override. Company PCs often block unsigned software
too. A signed app shows your verified name instead of "Unknown publisher". SmartScreen may still warn for
the first weeks, until the certificate has built a download reputation. EV certificates, which cost more,
no longer skip that period.

**What to buy.** An **OV code-signing certificate** ("Organization Validation"; sole developers can get the
individual variant). It costs roughly EUR 70–300 per year from Certum, Sectigo or SSL.com and their
resellers. Validation takes a few days (company documents, ID, a phone call). Since 2023, the private key
must live on a **USB hardware token** shipped to you, or in the vendor's **cloud signing service**. Allow
time for shipping. Microsoft's Azure Artifact Signing (formerly Trusted Signing) is not available to
publishers in Turkey.

**How to build signed.**

* *USB token* (or a cloud service that shows the certificate in Windows, such as Certum's SimplySign
  Desktop): install the token software and plug the token in. The certificate then appears in `certmgr.msc` →
  Personal → Certificates. Open it, go to Details → Thumbprint, and build with
  `--sign-thumbprint=<thumbprint>`. Spaces and invisible characters copied with it are ignored. Type the
  PIN when asked; the token software's "single logon" option avoids repeated prompts. Signing uses
  `signtool.exe` from the Windows SDK (installed on the build PC) and falls back to PowerShell without it.
* *Cloud signing tool*: `--sign-cmd="<signing command> {file}"`. The command runs once per file through
  `cmd.exe`, and `{file}` becomes the quoted file path. Take the exact command from the vendor's
  instructions. A command with quotes or several steps is easier as a small `.cmd` file, passed as
  `--sign-cmd="C:\path\sign.cmd {file}"`; inside it, `%1` is the quoted file.
* *Timestamp*: signatures are timestamped (`--timestamp-url`, default DigiCert's free server), so they stay
  valid after the certificate expires.

The build signs every `.exe` and `.dll` that its publisher has not already signed: R, the packages' DLLs,
and `supeRcrit.exe`. That is about 140 files; the JRE and Microsoft's WebView2 DLLs are already signed. It
signs before the tests and then verifies every file. Inno Setup signs the setup and the uninstaller with
the same tool. Signing rewrites the DLLs, so the packages' MD5 lists no longer match. This is harmless
because nothing checks them at run time. Without signing options, the build says clearly that it is unsigned.

**Trying it without a certificate.** Create a self-signed test certificate in PowerShell:
`New-SelfSignedCertificate -Type CodeSigningCert -Subject "CN=supeRcrit test" -CertStoreLocation Cert:\CurrentUser\My`.
Build with `--sign-thumbprint=<its thumbprint> --sign-test`. Windows does not trust such a signature, so
never publish that build. Delete the certificate afterwards in `certmgr.msc`.

## Before publishing on the website

* **Licences.** The bundle redistributes R (GPL), the Temurin JRE (GPLv2 + Classpath Exception), the
  CRAN, GitHub and LGPL packages, and the WebView2 SDK DLLs (BSD-3-Clause). `THIRD-PARTY-NOTICES.txt`
  lists all of them and includes the WebView2 licence and notices. To meet the "corresponding source"
  obligation, build with `--sources` and offer the `sources\` folder from the same download page.
* **Offline use.** Everything runs offline except looking up a molecule by CAS number or name (PubChem) and
  the daily update check. A SMILES or a database entry works without internet. The few MathJax-rendered
  formulas in Cost Analysis also need internet; the help-page equations (KaTeX) are bundled.
* **Not included.** The CS25/JCOSMO LLE engine (needs a JDK + JCOSMO; it hides itself automatically),
  macOS and Linux. For Mac users, use the hosted (shinyapps.io/Posit Connect) version.
