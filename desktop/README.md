# supeRcrit for Windows

The full supeRcrit app as a normal Windows program. It opens in its own window, and you do not need R,
Java or anything else: everything is included.

## Download

Get the latest version from the [releases page](https://github.com/Deniz-Koseoglu/supeRcrit/releases/latest),
under **Assets**:

| File | Choose it if |
|---|---|
| `supeRcrit-<version>-win64-setup.exe` | you want to install supeRcrit (recommended) |
| `supeRcrit-<version>-win64-portable.zip` | you prefer not to install: unzip it anywhere and double-click `supeRcrit.exe` |

Ignore everything else in the list, including *Source code (zip)*, *Source code (tar.gz)* and the
`sources` file. Those are for programmers and will not start the app.

**You need:** Windows 10 or 11 (64-bit) and about 700 MB of free disk space.

## Install

1. Run the setup file. You do not need administrator rights.
2. Windows may show **"Windows protected your PC"**. Click **More info**, then **Run anyway**.
3. Choose where to install it (the suggested folder is fine) and whether you want Start menu and desktop
   shortcuts.

To keep supeRcrit on the taskbar: start it, right-click its taskbar button, and choose *Pin to taskbar*.

## Use

* **Start** supeRcrit from the Start menu or the desktop shortcut. The first start after installing can
  take a few minutes while Windows scans the new files; later starts are much faster.
* **Quit** by closing the window.
* **Exports** (CSV, PDF and so on) ask where to save the file, as in any other program.
* **Your work is kept.** Saved settings and calculations are stored in your Windows user profile, not in
  the program folder, so updating or uninstalling supeRcrit does not delete them.

supeRcrit works **without internet**, with three exceptions: looking up a molecule by name or CAS number,
the display of a few formulas in Cost Analysis (the calculations themselves work offline), and the check
for new versions.

## Update

When you start supeRcrit, at most once a day, it checks whether a newer version exists and shows a
notice with a download link if so. Nothing is downloaded or installed on its own. To update, download the
new setup file and run it; it replaces the old version and keeps your data.

To switch the check off, click the supeRcrit icon at the top-left corner of the window and untick
*Check for updates automatically*.

## Uninstall

Open Windows *Settings → Apps*, find supeRcrit, and choose *Uninstall*. For the portable version, just
delete the folder.

## If something goes wrong

* **Run the self-test.** It checks every part of the app and reports what passed and what failed. If you
  chose the Start menu shortcut during setup, open the Start menu and pick *supeRcrit self-test*
  (*supeRcrit sistem testi* in Turkish, *supeRcrit — самодиагностика* in Russian).
* **The app opens in your web browser instead of its own window.** This is normal on some Windows 10 PCs
  that lack a Microsoft component the app window needs. supeRcrit works the same way, with two
  differences: exports go to your browser's Downloads folder instead of asking where to save, and a
  supeRcrit icon next to the clock lets you reopen or quit the app.
* **Reporting a problem.** Open an issue on the
  [issues page](https://github.com/Deniz-Koseoglu/supeRcrit/issues) and attach the log file. To find it,
  click the supeRcrit icon at the top-left corner of the window and choose *Show log file*. If the app
  does not start at all, paste `%LOCALAPPDATA%\supeRcrit\desktop\logs` into the File Explorer address bar
  and attach the newest file there.

## Mac and Linux

There is no desktop version for Mac or Linux. If you use R (with Java installed, which the package
needs), install the package and start the app from R:

```r
install.packages("devtools")
devtools::install_github("Deniz-Koseoglu/supeRcrit")
supeRcrit::run_app()
```

---

IT departments (installing for all users of a PC), or building supeRcrit desktop yourself? See
[DEVELOPER.md](DEVELOPER.md).
