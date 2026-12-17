// supeRcrit desktop launcher (Windows).
//
// Compiled by desktop/build_desktop.R, together with every other desktop/launcher/*.cs file and the build-generated
// BuildInfo class (version, commit, update feed), with the C# compiler that ships with Windows
// (%WINDIR%\Microsoft.NET\Framework64\v4.0.30319\csc.exe, .NET Framework 4.x). That compiler only understands
// C# 5, so: no $"..." interpolation, no ?. operator, no nameof, no expression-bodied members, no out var, no tuples,
// no local functions, no auto-property initialisers (async/await is fine).
//
// What it does (the user just double-clicks supeRcrit.exe):
//   1. single instance: a second launch brings the running app's window to the front instead of starting R again;
//   2. opens the app window AT ONCE (a WebView2 window showing "Starting supeRcrit..."), and starts the bundled R
//      (R\bin\x64\Rscript.exe app\launch.R) hidden, with a sanitised environment (bundled JRE as JAVA_HOME, no user
//      R library/profile, PATH = bundle + system32 only, the system proxy for PubChem, a random access key);
//   3. when launch.R reports SUPERCRIT_READY, the window loads http://127.0.0.1:<port>/?token=<key> (AppWindow.cs).
//      Without the WebView2 Runtime (or if it fails) the app opens in a Microsoft Edge "--app" window instead, else
//      Chrome, else the default browser, with a small start-up window and a tray icon (AppHost.cs);
//   4. lifetime: closing the window quits - the launcher asks R to stop (/__supercrit/quit), and stops the whole R
//      process tree (incl. callr workers) if R does not exit in time. In browser mode R stops by itself when the
//      last browser window has been closed, and the launcher follows.
//
// Command-line switches (for testing/support):
//   --smoke-test   start R hidden, load the app in the same kind of window users get (an off-screen WebView2 window,
//                  or headless Edge/Chrome without the runtime), keep the session 60 s, then check the quit endpoint;
//                  exit code 0 = OK (no UI shown; used by build_desktop.R)
//   --selftest     run app\selftest.R (Java/rcdk, engines, callr worker, every app module) in the same
//                  sanitised environment and show a PASS/FAIL summary; with --quiet no dialog (exit code only)
//   --browser      use the default browser instead of the app window
//   --timeout=N    seconds to wait for the app to come up (default 600)
// Environment: SUPERCRIT_LANG=en|tr|ru (launcher language), SUPERCRIT_DEVTOOLS=1 (F12 in the app window),
//              SUPERCRIT_NO_UPDATE_CHECK=1 (no automatic update check).
//
// Files: %LOCALAPPDATA%\supeRcrit\desktop\{logs\*.log, port.txt, settings.ini, update-check state, work\, webview\,
//        browser-profile\}
// (The user's saved settings/calculations are R's user-data dir, %APPDATA%\R\data\R\supeRcrit - untouched.)

using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Drawing;
using System.IO;
using System.Net;
using System.Net.Sockets;
using System.Reflection;
using System.Security.AccessControl;
using System.Security.Cryptography;
using System.Security.Principal;
using System.Text;
using System.Threading;
using System.Windows.Forms;
using Microsoft.Win32;

[assembly: AssemblyTitle("supeRcrit")]
[assembly: AssemblyProduct("supeRcrit")]
[assembly: AssemblyDescription("supeRcrit desktop launcher")]

namespace SupeRcritDesktop
{
    internal static class Launcher
    {
        // Both names are listed in the installer's AppMutex, so setup waits for a running app/self-test to close.
        const string MutexName = "Local\\supeRcrit-desktop-launcher";
        const string SelfTestMutexName = "Local\\supeRcrit-desktop-selftest";
        // The same two, visible from every Windows session (also in AppMutex): Setup/uninstall started by another
        // user, or elevated in another session, cannot see the Local\ ones. Markers only - never waited on.
        const string GlobalMutexName = "Global\\supeRcrit-desktop-launcher";
        const string GlobalSelfTestMutexName = "Global\\supeRcrit-desktop-selftest";
        static Mutex globalMarker;   // static: referenced for the whole process lifetime, so the GC never closes it

        static string installDir, dataDir, logDir, workDir, portFile, logFile;
        static StreamWriter log;
        static readonly object logLock = new object();
        static readonly object rLock = new object();   // R start vs. kill (the user may quit while R is being started)
        static volatile Process rProc;
        static int port;
        static string token;                 // per-launch access key (launch.R checks it); NEVER written to the log
        static volatile string uiMode;       // SUPERCRIT_UI for R: webview | browser | smoke (unset for the self-test)
        static bool smokeTest, forceBrowser, selfTest, quiet, wrotePortFile;
        static int timeoutSec = 600;   // first start after install is slow (antivirus scans every DLL once)
        static volatile bool quitting;

        // Set by AppHost; called on R's output-reader / exit threads (the host marshals to its UI thread).
        internal static volatile Action<string> SessionErrorHandler;
        internal static volatile Action RExitedHandler;

        internal static bool Quitting { get { return quitting; } }
        internal static void SetQuitting() { quitting = true; }

        [STAThread]
        static int Main(string[] args)
        {
            foreach (string a in args)
            {
                if (a == "--smoke-test") smokeTest = true;
                else if (a == "--selftest") selfTest = true;
                else if (a == "--quiet") quiet = true;
                else if (a == "--browser") forceBrowser = true;
                else if (a.StartsWith("--timeout="))
                {
                    // TryParse sets its out value to 0 on failure: parse into a local so a typo keeps the default.
                    int t;
                    if (int.TryParse(a.Substring(10), out t) && t > 0) timeoutSec = t;
                }
            }

            Application.EnableVisualStyles();
            Application.SetCompatibleTextRenderingDefault(false);
            // A bug in a UI event handler must not end in .NET's crash dialog with R left running: log it and go on.
            Application.SetUnhandledExceptionMode(UnhandledExceptionMode.CatchException);
            Application.ThreadException += delegate(object s, ThreadExceptionEventArgs e) { Log("Unhandled UI exception: " + e.Exception); };
            AppDomain.CurrentDomain.UnhandledException += delegate(object s, UnhandledExceptionEventArgs e)
            {
                Log("FATAL unhandled exception: " + e.ExceptionObject);
                KillR();
                CloseLog();
            };

            installDir = AppDomain.CurrentDomain.BaseDirectory.TrimEnd('\\');
            string local = Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData);
            dataDir = Path.Combine(local, "supeRcrit", "desktop");
            logDir = Path.Combine(dataDir, "logs");
            workDir = Path.Combine(dataDir, "work");
            portFile = Path.Combine(dataDir, "port.txt");

            if (selfTest) return RunSelfTest();

            if (smokeTest)
            {
                // Build-time check: never touches the live instance's mutex or port file.
                try { return RunSmokeTest(); }
                catch (Exception ex) { Log("FATAL launcher error: " + ex); KillR(); return 1; }
                finally { CloseLog(); }
            }

            bool createdNew = false, owned = false;
            Mutex mutex = null;
            try
            {
                try { mutex = new Mutex(true, MutexName, out createdNew); owned = createdNew; }
                catch (UnauthorizedAccessException) { createdNew = false; }        // held by an elevated instance
                catch (WaitHandleCannotBeOpenedException) { createdNew = false; }

                if (!createdNew)
                {
                    int r = SecondInstance(ref mutex);
                    if (r != int.MinValue) return r;
                    owned = true;   // the previous instance has gone and we took over the mutex: start normally
                }
                HoldGlobalMarker(GlobalMutexName);
                try { return Run(); }
                catch (Exception ex)
                {
                    Log("FATAL launcher error: " + ex);
                    KillR();
                    MessageBox.Show(Tr.F("supeRcrit could not start:\n\n{0}\n\nLog file:\n{1}", ex.Message, logFile),
                                    "supeRcrit", MessageBoxButtons.OK, MessageBoxIcon.Error);
                    return 1;
                }
                finally
                {
                    DeletePortFile();
                    KillR();   // normally gone already
                    CloseLog();
                }
            }
            finally
            {
                if (mutex != null)
                {
                    try { if (owned) mutex.ReleaseMutex(); } catch { }
                    mutex.Dispose();
                }
            }
        }

        // ------------------------------------------------------------------ second launch
        // A second launch while supeRcrit runs (e.g. to get a minimised or buried window back).
        // Returns the exit code to use, or int.MinValue when the old instance has gone and we now own the mutex.
        static int SecondInstance(ref Mutex mutex)
        {
            // No mutex handle: it belongs to an instance we may not open (one started as administrator), so there is
            // nothing to wait on or take over. Allow only a moment for an instance that is still setting itself up.
            bool noMutex = mutex == null;
            DateTime until = DateTime.Now.AddSeconds(noMutex ? 3 : 30);
            for (;;)
            {
                // First: maybe nobody is running any more (an instance that died leaves an abandoned mutex, and a
                // stray handle elsewhere can keep the mutex object alive unowned): then we simply take over.
                if (TryTakeMutex(mutex, 0)) return int.MinValue;

                PortInfo pi = ReadPortFile();
                // Browser mode: open another browser window. A TCP connect, not an HTTP request: httpuv accepts
                // connections on its own thread even while R is busy with a long calculation, whereas GET / would
                // wait for R. The window simply loads once R is free.
                if (pi != null && pi.Ui == "browser" && TcpUp(pi.Port, 1000))
                {
                    CloseMutex(ref mutex);
                    OpenUi(pi.Port, pi.Token);
                    return 0;
                }
                // App window (also while it is starting) / browser-mode start-up window: ask it to come forward.
                if (SignalPrimary(pi)) return 0;

                // No answer: the running instance is shutting down (it stops listening first). Wait to take over.
                if (DateTime.Now >= until) break;
                if (noMutex) Thread.Sleep(500);
                else if (TryTakeMutex(mutex, 500)) return int.MinValue;
            }
            // Close our handle first: an open handle keeps the mutex alive, so later launches would believe an
            // instance is still running (and the installer would wait for one) for as long as this box is shown.
            CloseMutex(ref mutex);
            MessageBox.Show(noMutex ? Tr.T("supeRcrit is already running, but its window could not be brought to the front (it may have been started as administrator). Switch to it from the taskbar, or close it and start supeRcrit again.")
                                    : Tr.T("supeRcrit is closing. Please try again in a few seconds."),
                            "supeRcrit", MessageBoxButtons.OK, MessageBoxIcon.Information);
            return 0;
        }

        // Creates (or opens) the session-independent marker mutex and keeps the handle until the process ends.
        // Everyone may open it for SYNCHRONIZE (all the installer needs). Best effort: any failure is ignored -
        // the launcher must start regardless, and the Local\ mutex still covers the usual same-session case.
        static void HoldGlobalMarker(string name)
        {
            if (globalMarker != null) return;
            try
            {
                MutexSecurity sec = new MutexSecurity();
                sec.AddAccessRule(new MutexAccessRule(new SecurityIdentifier(WellKnownSidType.WorldSid, null),
                                                      MutexRights.Synchronize | MutexRights.ReadPermissions, AccessControlType.Allow));
                bool created;
                globalMarker = new Mutex(false, name, out created, sec);
            }
            catch
            {
                // It exists already and may not be opened with full access (another user's or an elevated
                // instance made it): a SYNCHRONIZE handle keeps it alive for us just the same.
                try { globalMarker = Mutex.OpenExisting(name, MutexRights.Synchronize); }
                catch { globalMarker = null; }
            }
        }

        static bool TryTakeMutex(Mutex m, int ms)
        {
            if (m == null) return false;
            try { return m.WaitOne(ms); }
            catch (AbandonedMutexException) { return true; }   // previous owner exited without releasing: now ours
            catch { return false; }
        }

        static void CloseMutex(ref Mutex m)
        {
            if (m == null) return;
            try { m.Dispose(); } catch { }
            m = null;
        }

        static bool SignalPrimary(PortInfo pi)
        {
            EventWaitHandle ev;
            try { if (!EventWaitHandle.TryOpenExisting(AppHost.ActivateEventName, out ev)) return false; }
            catch { return false; }
            using (ev)
            {
                // Windows only lets the process the user just interacted with (this one) move a window to the front,
                // so hand that right to the running instance.
                Native.AllowSetForegroundWindow(pi != null && pi.Pid > 0 ? pi.Pid : Native.ASFW_ANY);
                ev.Set();
            }
            return true;
        }

        static bool TcpUp(int p, int timeoutMs)
        {
            try
            {
                using (TcpClient c = new TcpClient())
                {
                    IAsyncResult ar = c.BeginConnect(IPAddress.Loopback, p, null, null);
                    if (!ar.AsyncWaitHandle.WaitOne(timeoutMs)) return false;
                    c.EndConnect(ar);
                    return c.Connected;
                }
            }
            catch { return false; }
        }

        // ------------------------------------------------------------------ normal run
        static int Run()
        {
            OpenLog("");
            TryDelete(portFile);   // stale file from a crashed earlier run
            string problem = CheckInstallLocation();
            if (problem != null)
            {
                Log("Cannot start: " + problem);
                MessageBox.Show(problem, "supeRcrit", MessageBoxButtons.OK, MessageBoxIcon.Error);
                return 1;
            }
            SystemProxy.BeginDetect();   // runs while the window opens; R's start waits for it (at most 3 s)
            port = FreePort();
            token = NewToken();
            Log("port=" + port);

            UserSettings settings = UserSettings.Load(SettingsFile);
            bool useWebView = false;
            if (forceBrowser) Log("--browser: the app opens in the web browser.");
            else useWebView = WebViewRuntime() != null;
            uiMode = useWebView ? "webview" : "browser";

            int rc;
            using (AppHost host = new AppHost(useWebView, settings))
            {
                Application.Run(host);
                rc = host.ExitCode;
            }
            KillR();
            Log("Launcher exiting (exit code " + rc + ").");
            return rc;
        }

        // The WebView2 Runtime version, or null (then the app opens in the browser).
        static string WebViewRuntime()
        {
            try
            {
                // AvailableRuntimeVersion is never inlined, so missing SDK DLLs fail inside this try.
                string v = AppWindow.AvailableRuntimeVersion();
                if (!string.IsNullOrEmpty(v)) { Log("WebView2 Runtime " + v + "."); return v; }
                Log("WebView2 Runtime not found; the app opens in the web browser.");
            }
            catch (Exception ex) { Log("WebView2 not available (" + ex.GetType().Name + ": " + ex.Message + "); the app opens in the web browser."); }
            return null;
        }

        // Clear messages for the two classic portable-zip mistakes, before anything else happens.
        static string CheckInstallLocation()
        {
            string rscript = RscriptPath, launchR = Path.Combine(installDir, "app", "launch.R");
            if (!File.Exists(rscript) && LooksLikeInsideZip(installDir))
                return Tr.T("supeRcrit is running from inside the zip file. Please extract it first (right-click the zip file \u2192 Extract All\u2026), then open supeRcrit.exe in the extracted folder.");
            // Windows' 260-character path limit (R and its packages are not long-path aware).
            if (installDir.Length + 1 + BuildInfo.LongestRelPath > 259)
            {
                Log("Install path " + installDir.Length + " + 1 + longest relative path " + BuildInfo.LongestRelPath + " > 259 characters.");
                return Tr.T("The folder path is too long for supeRcrit. Move the supeRcrit folder to a shorter location, for example C:\\supeRcrit.");
            }
            foreach (string f in new string[] { rscript, launchR })
            {
                if (File.Exists(f)) continue;
                Log("Missing: " + f);
                return Tr.T("Some of supeRcrit's files are missing, so the installation looks incomplete. Please install supeRcrit again (or extract the zip file again).");
            }
            return null;
        }

        static bool LooksLikeInsideZip(string dir)
        {
            foreach (string seg in dir.Split('\\', '/'))
                if (seg.EndsWith(".zip", StringComparison.OrdinalIgnoreCase)) return true;   // Explorer: %TEMP%\Temp1_x.zip\...
            string full = SafeFullPath(dir) + "\\";
            foreach (string t in new string[] { Path.GetTempPath(), Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData), "Temp") })
            {
                string ft = SafeFullPath(t).TrimEnd('\\') + "\\";
                if (ft.Length > 1 && full.StartsWith(ft, StringComparison.OrdinalIgnoreCase)) return true;   // 7-Zip & co. open into %TEMP%
            }
            return false;
        }

        static string SafeFullPath(string p) { try { return Path.GetFullPath(p); } catch { return p ?? ""; } }

        static string NewToken()
        {
            byte[] b = new byte[16];
            using (RandomNumberGenerator rng = RandomNumberGenerator.Create()) rng.GetBytes(b);
            StringBuilder sb = new StringBuilder(32);
            foreach (byte x in b) sb.Append(x.ToString("x2"));
            return sb.ToString();
        }

        // ------------------------------------------------------------------ smoke test
        static int RunSmokeTest()
        {
            OpenLog("-smoke");
            string problem = CheckInstallLocation();
            if (problem != null) { Log("SMOKE FAIL: " + problem); return 1; }
            SystemProxy.BeginDetect();
            port = FreePort();
            token = NewToken();
            uiMode = "smoke";
            Log("port=" + port);
            string wv = WebViewRuntime();   // users get the WebView2 window when this is available, so test that

            StartR();
            if (!WaitForApp(null))
            {
                Log(HasExited() ? "R exited before the app came up (exit code " + RExitCodeText + ")." : "Timed out waiting for the app.");
                KillR();
                return 1;
            }
            Log("App is up at " + PublicUrl);
            int rc = wv != null ? SmokeWebView() : SmokeHeadlessBrowser();
            KillR();   // no-op when the quit check stopped R
            return rc;
        }

        // Smoke test, part 2 (WebView2): the app in a real WebView2 window - the same code path as users get - but
        // off-screen, never activated and not in the taskbar.
        static int SmokeWebView()
        {
            string udf = Path.Combine(dataDir, "smoke-webview-" + Process.GetCurrentProcess().Id);
            int rc = 1;
            ManualResetEvent abort = new ManualResetEvent(false);
            AppWindow w;
            try { w = new AppWindow(port, udf, null, true); }
            catch (Exception ex) { Log("SMOKE FAIL: could not create the WebView2 window (" + ex.GetType().Name + ": " + ex.Message + ")."); return 1; }
            try
            {
                w.WebViewFailed += delegate(string reason) { Log("SMOKE FAIL: WebView2 could not be initialised (" + reason + ")."); abort.Set(); };
                w.PageFailed += delegate(bool browser) { Log("SMOKE FAIL: the WebView2 " + (browser ? "browser" : "page") + " process failed."); abort.Set(); };
                w.Shown += delegate
                {
                    Thread t = new Thread(delegate()
                    {
                        try
                        {
                            rc = SmokeChecks("WebView2 window", abort, delegate
                            {
                                w.BeginInvoke(new MethodInvoker(delegate { w.NavigateToApp(AppUrl); }));
                            });
                        }
                        catch (Exception ex) { Log("SMOKE FAIL: " + ex.Message); rc = 1; }
                        finally { try { w.BeginInvoke(new MethodInvoker(w.CloseForExit)); } catch { } }
                    });
                    t.IsBackground = true;
                    t.Start();
                };
                Application.Run(w);
            }
            finally
            {
                try { w.Dispose(); } catch { }
                // The WebView2 browser processes exit shortly after the control; make sure, then drop the profile.
                Thread.Sleep(1000);
                KillByCommandLineToken(Path.GetFileName(udf));
                DeleteDirWithRetry(udf);
            }
            return rc;
        }

        // Smoke test, part 2 (no WebView2 Runtime): a REAL browser session (headless Edge/Chrome) must connect -
        // through launch.R's Origin/Host/access-key checks - and survive the app's whole server start-up. Any module
        // whose start-up errors closes a real session ("Disconnected from the server"), which a mock session cannot
        // reproduce.
        static int SmokeHeadlessBrowser()
        {
            string browser = FindBrowser("msedge.exe", @"Microsoft\Edge\Application\msedge.exe");
            if (browser == null) browser = FindBrowser("chrome.exe", @"Google\Chrome\Application\chrome.exe");
            if (browser == null) { Log("SMOKE WARNING: no Edge/Chrome found - real-session check skipped."); return SmokeQuit(); }
            string prof = Path.Combine(dataDir, "smoke-profile-" + Process.GetCurrentProcess().Id);
            try
            {
                return SmokeChecks("headless " + Path.GetFileNameWithoutExtension(browser), new ManualResetEvent(false), delegate
                {
                    ProcessStartInfo psi = new ProcessStartInfo(browser,
                        "--headless=new --disable-gpu --no-first-run --no-default-browser-check --disable-sync" +
                        " --user-data-dir=" + Quote(prof) + " " + AppUrl);
                    psi.UseShellExecute = false; psi.CreateNoWindow = true;
                    using (Process.Start(psi)) { }
                    Log("SMOKE: headless browser started (" + Path.GetFileName(browser) + ").");
                });
            }
            catch (Exception ex) { Log("SMOKE WARNING: could not run the browser check (" + ex.Message + ") - skipped."); return SmokeQuit(); }
            finally
            {
                // Edge may relaunch itself under a new PID, so the process we started is not reliably the
                // browser: kill every process whose command line names our unique, throw-away profile folder.
                KillByCommandLineToken(Path.GetFileName(prof));
                DeleteDirWithRetry(prof);   // the profile folder unlocks once the browser has exited
            }
        }

        // open() starts the session; then: it must connect, survive 60 s of module start-up without an app error,
        // requests without the access key must be refused, and the quit endpoint must stop R cleanly.
        static int SmokeChecks(string what, WaitHandle abort, ThreadStart open)
        {
            const int holdSec = 60;
            open();
            int i = WaitHandle.WaitAny(new WaitHandle[] { sessionOpened, sessionRejected, sessionError, rExited, abort }, 120000);
            if (i == WaitHandle.WaitTimeout) { Log("SMOKE FAIL: no " + what + " session connected within 120 s."); return 1; }
            if (i == 1) { Log("SMOKE FAIL: the app rejected the " + what + " session (see the [R] lines above)."); return 1; }
            if (i == 2) { Log("SMOKE FAIL: the app reported an error (SUPERCRIT_SESSION_ERROR above)."); return 1; }
            if (i == 3) { Log("SMOKE FAIL: R exited (exit code " + RExitCodeText + ") before a session connected."); return 1; }
            if (i == 4) return 1;   // logged by the caller
            Log("SMOKE: " + what + " session connected; keeping it open " + holdSec + " s through the module start-up...");
            int j = WaitHandle.WaitAny(new WaitHandle[] { sessionClosed, sessionError, rExited, abort }, holdSec * 1000);
            if (j == 0) { Log("SMOKE FAIL: the app closed or rejected the " + what + " session (a start-up error - see the [R] lines above)."); return 1; }
            if (j == 1) { Log("SMOKE FAIL: the app reported an error that closes the session (SUPERCRIT_SESSION_ERROR above)."); return 1; }
            if (j == 2) { Log("SMOKE FAIL: R exited during the session (exit code " + RExitCodeText + ")."); return 1; }
            if (j == 3) return 1;
            Log("SMOKE: real " + what + " session stayed connected - OK.");

            int c1 = HttpStatus("/", 30000), c2 = HttpStatus("/__supercrit/quit", 10000);
            if (c1 != 403 || c2 != 403)
            {
                Log("SMOKE FAIL: requests without the access key were not refused (page: " + StatusText(c1) + ", quit: " + StatusText(c2) + "; expected HTTP 403).");
                return 1;
            }
            Log("SMOKE: requests without the access key are refused (HTTP 403) - OK.");
            return SmokeQuit();
        }

        static int SmokeQuit()
        {
            int c = HttpStatus(QuitPath, 3000);
            if (c >= 300) { Log("SMOKE FAIL: the quit request was answered with " + StatusText(c) + "."); return 1; }
            if (c != 200) Log("SMOKE: the quit request got " + StatusText(c) + "; waiting for R anyway.");
            if (!WaitForRExit(20000)) { Log("SMOKE FAIL: R did not stop within 20 s of the quit request."); KillR(); return 1; }
            if (RExitCode != 0) { Log("SMOKE FAIL: R exited with code " + RExitCodeText + " after the quit request."); return 1; }
            Log("SMOKE: R stopped cleanly after the quit request.");
            return 0;
        }

        static void DeleteDirWithRetry(string dir)
        {
            for (int i = 0; i < 10; i++)
            {
                try { if (Directory.Exists(dir)) Directory.Delete(dir, true); return; } catch { Thread.Sleep(500); }
            }
            Log("Could not delete " + dir);
        }

        // ------------------------------------------------------------------ self test
        static int RunSelfTest()
        {
            bool first;
            // Held for the whole run: blocks a second concurrent self-test, and the installer's AppMutex lists it
            // so an update/uninstall does not run while the bundled R is in use.
            using (Mutex stMutex = new Mutex(false, SelfTestMutexName, out first))
            {
                if (!first)
                {
                    if (!quiet) MessageBox.Show(Tr.T("A supeRcrit self-test is already running."), Tr.T("supeRcrit self-test"),
                                                MessageBoxButtons.OK, MessageBoxIcon.Information);
                    return 3;
                }
                HoldGlobalMarker(GlobalSelfTestMutexName);
                try { return RunSelfTestInner(); }
                catch (Exception ex)
                {
                    KillR();
                    if (!quiet) MessageBox.Show(Tr.F("The self-test could not run:\n\n{0}", ex.Message), Tr.T("supeRcrit self-test"),
                                                MessageBoxButtons.OK, MessageBoxIcon.Error);
                    return 1;
                }
                finally { CloseLog(); }
            }
        }

        static int RunSelfTestInner()
        {
            Directory.CreateDirectory(logDir);
            Directory.CreateDirectory(workDir);
            logFile = NewLogName("-selftest");
            log = new StreamWriter(logFile, false, new UTF8Encoding(false));
            log.AutoFlush = true;
            int code = 1;
            try
            {
                SystemProxy.BeginDetect();   // runs while the splash comes up; SetupEnvironment below waits for it
                string script = Path.Combine(installDir, "app", "selftest.R");
                port = FreePort();
                ProcessStartInfo psi = new ProcessStartInfo(RscriptPath, "--no-save --no-restore " + Quote(script));
                psi.UseShellExecute = false; psi.CreateNoWindow = true;
                psi.RedirectStandardOutput = true; psi.RedirectStandardError = true;
                psi.StandardOutputEncoding = Encoding.UTF8; psi.StandardErrorEncoding = Encoding.UTF8;
                psi.WorkingDirectory = workDir;
                Process p = null;
                bool finished = false;
                Exception startError = null;
                ThreadStart run = delegate
                {
                    try
                    {
                        // Here, once the splash is up: waiting for the proxy detection (up to 3 s) before showing it would
                        // leave the user with nothing on screen to show that the click did anything.
                        SetupEnvironment(psi.EnvironmentVariables);
                        lock (rLock)
                        {
                            if (quitting) return;   // the user closed the splash meanwhile (KillR would have found no R)
                            p = new Process();
                            p.StartInfo = psi;
                            p.OutputDataReceived += delegate(object s, DataReceivedEventArgs e) { OnRLine(e.Data); };
                            p.ErrorDataReceived += delegate(object s, DataReceivedEventArgs e) { OnRLine(e.Data); };
                            p.Start();
                            rProc = p;
                            p.BeginOutputReadLine();
                            p.BeginErrorReadLine();
                        }
                        finished = p.WaitForExit(timeoutSec * 1000 * 2);
                    }
                    catch (Exception ex) { startError = ex; }
                };
                if (quiet) run();
                else WithSplash(Tr.T("Running the self-test\u2026 (this can take a minute or two)"), run);
                if (quitting) { Log("Self-test cancelled by the user."); KillR(); return 2; }
                if (startError != null) Log("Self-test could not run: " + startError);
                else if (!finished) { Log("Self-test timed out."); KillR(); }
                else { p.WaitForExit(); code = p.ExitCode; }
            }
            catch (Exception ex) { Log("Self-test could not run: " + ex); }

            Log("Self-test exit code " + code);
            if (!quiet)
            {
                StringBuilder sb = new StringBuilder();
                try
                {
                    string[] lines;
                    lock (logLock)
                        using (FileStream fs = new FileStream(logFile, FileMode.Open, FileAccess.Read, FileShare.ReadWrite))
                        using (StreamReader sr = new StreamReader(fs)) lines = sr.ReadToEnd().Split('\n');
                    foreach (string l in lines)
                    {
                        int i = l.IndexOf("[PASS]"); if (i < 0) i = l.IndexOf("[FAIL]"); if (i < 0) i = l.IndexOf("[WARN]");
                        if (i >= 0) sb.AppendLine(l.Substring(i).Trim());
                    }
                }
                catch { }
                MessageBox.Show((code == 0 ? Tr.T("All checks passed.") : Tr.T("Some checks FAILED.")) + "\n\n" + sb.ToString() +
                                "\n" + Tr.F("Log file:\n{0}", logFile),
                                Tr.T("supeRcrit self-test"), MessageBoxButtons.OK, code == 0 ? MessageBoxIcon.Information : MessageBoxIcon.Warning);
            }
            return code;
        }

        // Runs `work` on a background thread while the splash window is shown (self-test only).
        // Returns false if the user closed the splash (cancel); `quitting` is then set.
        static bool WithSplash(string text, ThreadStart work)
        {
            bool done = false;   // set by the worker just before it closes the splash itself
            using (SplashForm splash = new SplashForm())
            {
                splash.SetStatus(text);
                splash.Shown += delegate
                {
                    Thread t = new Thread(delegate()
                    {
                        try { work(); }
                        catch (Exception ex) { Log("splash worker: " + ex.Message); }
                        finally
                        {
                            done = true;
                            try { splash.BeginInvoke(new MethodInvoker(splash.Close)); } catch { }
                        }
                    });
                    t.IsBackground = true;
                    t.Start();
                };
                // Form.Close() from code also reports CloseReason.UserClosing, so use our own flag:
                // any close that the worker did not initiate is the user cancelling.
                splash.FormClosing += delegate(object s, FormClosingEventArgs e) { if (!done) quitting = true; };
                Application.Run(splash);
            }
            return !quitting;
        }

        // ------------------------------------------------------------------ environment
        static void SetupEnvironment(System.Collections.Specialized.StringDictionary env)
        {
            string jre = Path.Combine(installDir, "jre");
            string rBin = Path.Combine(installDir, "R", "bin", "x64");
            string empty = Path.Combine(installDir, "app", "empty");
            string sys = Environment.GetFolderPath(Environment.SpecialFolder.System);  // C:\Windows\System32
            string win = Environment.GetFolderPath(Environment.SpecialFolder.Windows);

            // Never let a user's own R / Java installation leak into the bundle.
            // (RHOME matters: Rscript.exe runs %RHOME%\bin\Rterm.exe instead of its own R when it is set.)
            foreach (string k in new string[] { "RHOME", "R_HOME", "R_LIBS", "R_LIBS_SITE", "R_USER", "R_PROFILE", "R_ENVIRON",
                                                "R_HISTFILE", "JAVA_HOME", "JDK_HOME", "JRE_HOME", "CLASSPATH",
                                                "_JAVA_OPTIONS", "JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS", "RSTUDIO" })
                if (env.ContainsKey(k)) env.Remove(k);

            env["R_LIBS_USER"] = Path.Combine(dataDir, "no-user-library");  // does not exist -> ignored by R
            env["R_LIBS_SITE"] = Path.Combine(dataDir, "no-site-library");
            env["R_PROFILE_USER"] = empty;
            env["R_ENVIRON_USER"] = empty;
            env["R_ENVIRON"] = empty;   // no Renviron.site
            env["R_PROFILE"] = empty;   // no Rprofile.site
            env["JAVA_HOME"] = jre;
            env["PATH"] = Path.Combine(jre, "bin", "server") + ";" + Path.Combine(jre, "bin") + ";" + rBin + ";" +
                          sys + ";" + win + ";" + Path.Combine(sys, "Wbem") + ";" + Path.Combine(sys, "WindowsPowerShell", "v1.0");
            env["SUPERCRIT_DESKTOP"] = "1";
            env["SUPERCRIT_PORT"] = port.ToString();
            env["SUPERCRIT_DESKTOP_DATA"] = dataDir;
            env["SUPERCRIT_INSTALL_DIR"] = installDir;
            if (token != null) env["SUPERCRIT_TOKEN"] = token;
            if (uiMode != null) { env["SUPERCRIT_UI"] = uiMode; Log("SUPERCRIT_UI=" + uiMode); }
            // In the app window the launcher always stops R (quit request), so R's own stop after the last session closed
            // (20 s by default, meant for browser tabs) is only a hazard there: a page that lost its session (WebView2
            // crash, app error) would find R gone before the user can press Reload. Keep R up 10 minutes instead.
            // (If the window later falls back to the browser, R keeps this longer grace: it then stops 10 minutes after
            // the last tab closed, or at once through the tray's Quit.)
            if (uiMode == "webview") env["SUPERCRIT_IDLE_GRACE"] = "600";
            // R garbles a home folder with non-ASCII letters (user "Türker" -> "T rker"), so give R the 8.3 short form.
            try
            {
                string docs = Environment.GetFolderPath(Environment.SpecialFolder.MyDocuments);
                bool ascii = true;
                foreach (char ch in docs) if (ch > 127) { ascii = false; break; }
                if (!ascii && Directory.Exists(docs))
                {
                    string sd = Native.ShortPath(docs);
                    bool sdAscii = sd != null;
                    if (sdAscii) foreach (char ch in sd) if (ch > 127) { sdAscii = false; break; }
                    if (sdAscii) { env["R_USER"] = sd; env["HOME"] = sd; Log("R_USER=" + sd + " (home path is not ASCII)."); }
                }
            }
            catch (Exception ex) { Log("Cannot shorten the home path: " + ex.Message); }
            string rTemp = SpaceFreeTempDir(env);
            if (rTemp != null) env["TMPDIR"] = rTemp;
            ApplyProxy(env);
        }

        // R refuses to start when the path of its temporary folder contains a space ("'R_TempDir' contains space").
        // It first tries the folder's 8.3 short name, but some PCs (often managed ones) keep no short names, and a
        // user name with a space then puts a space into %TEMP%. In that case R gets a folder without spaces that
        // the user can write (created if needed). Null when R's own choice is fine.
        static string SpaceFreeTempDir(System.Collections.Specialized.StringDictionary env)
        {
            string cur = null;
            foreach (string k in new string[] { "TMPDIR", "TMP", "TEMP" })   // R's order: the first existing folder
            {
                string v = env.ContainsKey(k) ? env[k] : null;
                if (!string.IsNullOrEmpty(v) && Directory.Exists(v)) { cur = v; break; }
            }
            if (cur == null || !HasSpace(cur)) return null;
            string sp = Native.ShortPath(cur);
            if (sp != null && !HasSpace(sp)) return null;   // R finds this short form by itself
            Log("The temporary folder's path contains a space and has no short form without one: " + cur);
            string sid = "user";
            try { sid = WindowsIdentity.GetCurrent().User.Value; } catch { }
            // 1. In supeRcrit's data folder (fine unless the user profile path itself has a space);
            // 2. a folder of this user's own under ProgramData (C:\ProgramData has no space), readable by this user only.
            string[] cands = { Path.Combine(dataDir, "tmp"),
                               Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.CommonApplicationData), "supeRcrit", "tmp", sid) };
            for (int i = 0; i < cands.Length; i++)
            {
                try
                {
                    string c = cands[i];
                    if (!Directory.Exists(c))
                    {
                        if (i == 0) Directory.CreateDirectory(c);
                        else CreatePrivateDir(c);
                    }
                    string s = HasSpace(c) ? Native.ShortPath(c) : c;
                    if (s == null || HasSpace(s)) continue;
                    string probe = Path.Combine(s, "supeRcrit-write-test.tmp");
                    File.WriteAllText(probe, "ok");
                    File.Delete(probe);
                    Log("R's temporary files go to " + s + " instead.");
                    return s;
                }
                catch (Exception ex) { Log("Cannot use " + cands[i] + " for R's temporary files: " + ex.Message); }
            }
            throw new Exception(Tr.F("The path of the Windows folder for temporary files contains a space, which the R calculation engine does not accept, and no folder without spaces could be created instead.\n\nTemporary folder: {0}\n\nPlease ask your IT department to set the TEMP and TMP environment variables to a folder without spaces, for example C:\\Temp.", cur));
        }

        static bool HasSpace(string s)
        {
            foreach (char c in s) if (char.IsWhiteSpace(c)) return true;
            return false;
        }

        // A folder only this user (and, as in the user's own profile, SYSTEM and the administrators) can open: R's
        // temporary files may be copies of the user's data files.
        static void CreatePrivateDir(string dir)
        {
            Directory.CreateDirectory(Path.GetDirectoryName(dir));
            InheritanceFlags inh = InheritanceFlags.ContainerInherit | InheritanceFlags.ObjectInherit;
            DirectorySecurity ds = new DirectorySecurity();
            ds.SetAccessRuleProtection(true, false);
            foreach (SecurityIdentifier who in new SecurityIdentifier[] {
                         WindowsIdentity.GetCurrent().User,
                         new SecurityIdentifier(WellKnownSidType.LocalSystemSid, null),
                         new SecurityIdentifier(WellKnownSidType.BuiltinAdministratorsSid, null) })
                ds.AddAccessRule(new FileSystemAccessRule(who, FileSystemRights.FullControl, inh, PropagationFlags.None, AccessControlType.Allow));
            Directory.CreateDirectory(dir, ds);
        }

        // R's libcurl knows nothing about the Windows proxy settings: pass the one that applies to PubChem.
        static void ApplyProxy(System.Collections.Specialized.StringDictionary env)
        {
            foreach (string k in new string[] { "HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY" })   // keys are case-insensitive here
            {
                if (env.ContainsKey(k) && !string.IsNullOrEmpty(env[k]))
                {
                    Log("Proxy: " + k + " is already set; leaving the proxy variables as they are.");
                    return;
                }
            }
            string note;
            string p = SystemProxy.Result(3000, out note);
            if (p == null) { Log("Proxy: none for PubChem (" + note + ")."); return; }
            env["HTTP_PROXY"] = p;
            env["HTTPS_PROXY"] = p;
            string np = env.ContainsKey("NO_PROXY") ? env["NO_PROXY"] : null;
            env["NO_PROXY"] = string.IsNullOrEmpty(np) ? "127.0.0.1,localhost" : np + ",127.0.0.1,localhost";
            Log("Proxy: " + SystemProxy.ForLog(p) + " (" + note + ").");
        }

        // ------------------------------------------------------------------ R process
        static string RscriptPath { get { return Path.Combine(installDir, "R", "bin", "x64", "Rscript.exe"); } }

        internal static void StartR()
        {
            string launchR = Path.Combine(installDir, "app", "launch.R");
            ProcessStartInfo psi = new ProcessStartInfo(RscriptPath, "--no-save --no-restore " + Quote(launchR));
            psi.UseShellExecute = false;
            psi.CreateNoWindow = true;
            psi.WindowStyle = ProcessWindowStyle.Hidden;
            psi.RedirectStandardOutput = true;
            psi.RedirectStandardError = true;
            psi.StandardOutputEncoding = Encoding.UTF8;
            psi.StandardErrorEncoding = Encoding.UTF8;
            psi.WorkingDirectory = workDir;
            SetupEnvironment(psi.EnvironmentVariables);   // may wait (<= 3 s) for the proxy detection

            lock (rLock)
            {
                if (quitting) return;   // the user closed the window while we were getting ready
                Process p = new Process();
                p.StartInfo = psi;
                p.EnableRaisingEvents = true;
                p.OutputDataReceived += delegate(object s, DataReceivedEventArgs e) { OnRLine(e.Data); };
                p.ErrorDataReceived += delegate(object s, DataReceivedEventArgs e) { OnRLine(e.Data); };
                p.Exited += delegate { OnRProcessExited(); };
                p.Start();
                rProc = p;
                p.BeginOutputReadLine();
                p.BeginErrorReadLine();
                Log("R started, pid=" + p.Id);
            }
        }

        static void OnRProcessExited()
        {
            // Give the output readers a moment to put R's last lines into the log (crash dialog shows its tail).
            // Not WaitForExit(): callr workers that inherited R's stdout could keep the pipe open indefinitely.
            Thread.Sleep(300);
            rExited.Set();
            Action h = RExitedHandler;
            if (h != null) { try { h(); } catch (Exception ex) { Log("RExited handler: " + ex.Message); } }
        }

        // launch.R prints these markers on stderr (unbuffered), one per line. SUPERCRIT_READY comes from inside the
        // running server loop, i.e. once the app is fully loaded AND listening. We deliberately do not poll HTTP
        // before that: every GET / makes R render the whole UI, and probes that time out while R is still loading
        // would queue up in front of the user's own first request.
        const string ReadyMarker = "SUPERCRIT_READY";
        const string SessionErrorMarker = "SUPERCRIT_SESSION_ERROR";
        static readonly ManualResetEvent readyEvent = new ManualResetEvent(false);
        static readonly ManualResetEvent sessionOpened = new ManualResetEvent(false);
        static readonly ManualResetEvent sessionClosed = new ManualResetEvent(false);
        static readonly ManualResetEvent sessionRejected = new ManualResetEvent(false);
        static readonly ManualResetEvent sessionError = new ManualResetEvent(false);
        static readonly ManualResetEvent rExited = new ManualResetEvent(false);

        static void OnRLine(string line)
        {
            if (line == null) return;
            Log("[R] " + line);
            int ei = line.IndexOf(SessionErrorMarker, StringComparison.Ordinal);
            if (ei >= 0)
            {
                sessionError.Set();
                Action<string> h = SessionErrorHandler;
                if (h != null) { try { h(line.Substring(ei + SessionErrorMarker.Length).Trim()); } catch (Exception ex) { Log("SessionError handler: " + ex.Message); } }
                return;
            }
            if (line.IndexOf(ReadyMarker, StringComparison.Ordinal) >= 0) readyEvent.Set();
            if (line.IndexOf("Session opened", StringComparison.Ordinal) >= 0) sessionOpened.Set();
            if (line.IndexOf("Session closed", StringComparison.Ordinal) >= 0) sessionClosed.Set();
            if (line.IndexOf("Rejected a session", StringComparison.Ordinal) >= 0) { sessionRejected.Set(); sessionClosed.Set(); }
        }

        // Waits for SUPERCRIT_READY, then confirms with one request. status (may be null) gets the start-up message
        // to show whenever it changes.
        internal static bool WaitForApp(Action<string> status)
        {
            DateTime start = DateTime.Now;
            string last = null;
            while (!quitting)
            {
                if (readyEvent.WaitOne(0))
                    return AppAnswers(60000);   // one confirming request; generous timeout (R may be busy for a moment)
                if (HasExited()) { Thread.Sleep(300); return readyEvent.WaitOne(0) && AppAnswers(5000); }
                double el = (DateTime.Now - start).TotalSeconds;
                if (el > timeoutSec) return false;
                if (status != null)
                {
                    string s = el < 20 ? Tr.T("Starting supeRcrit\u2026") :
                               el < 60 ? Tr.T("Starting supeRcrit\u2026 (loading the calculation engines)") :
                                         Tr.T("Still starting\u2026 The first start after installation can take a few minutes.");
                    if (s != last) { last = s; status(s); }
                }
                readyEvent.WaitOne(500);
            }
            return false;
        }

        // GET /?token=... without following the redirect: launch.R answers it with a 302 + cookie before rendering
        // anything, so this is quick. Any HTTP answer means R is serving.
        static bool AppAnswers(int timeoutMs)
        {
            int c = HttpStatus("/?token=" + token, timeoutMs);
            if (c < 0) { Log("The app did not answer (" + StatusText(c) + ")."); return false; }
            if (c != 302) Log("Note: the access-key request was answered with " + StatusText(c) + " (expected a 302 redirect).");
            return true;
        }

        // HTTP status of GET http://127.0.0.1:<port><pathAndQuery>; -1 = timed out, -2 = no connection / other error.
        static int HttpStatus(string pathAndQuery, int timeoutMs)
        {
            try
            {
                HttpWebRequest req = (HttpWebRequest)WebRequest.Create("http://127.0.0.1:" + port + pathAndQuery);
                req.Timeout = timeoutMs;
                req.ReadWriteTimeout = timeoutMs;
                req.Proxy = null;   // never route localhost through a corporate proxy
                req.AllowAutoRedirect = false;
                req.KeepAlive = false;
                req.Method = "GET";
                using (HttpWebResponse resp = (HttpWebResponse)req.GetResponse()) return (int)resp.StatusCode;
            }
            catch (WebException ex)
            {
                HttpWebResponse r = ex.Response as HttpWebResponse;
                if (r != null) { int c = (int)r.StatusCode; r.Close(); return c; }
                return ex.Status == WebExceptionStatus.Timeout ? -1 : -2;
            }
            catch { return -2; }
        }

        static string StatusText(int c) { return c == -1 ? "no reply in time" : c < 0 ? "no connection" : "HTTP " + c; }

        static string QuitPath { get { return "/__supercrit/quit?token=" + token; } }

        // Quit: ask R to stop through the quit endpoint (it ends the sessions and exits by itself), and stop the
        // whole R process tree if it is still there after 15 s.
        internal static void StopRGracefully()
        {
            if (HasExited()) return;
            int c = HttpStatus(QuitPath, 3000);
            Log("Quit request: " + StatusText(c) + ".");
            // No reply in time = R is busy with a calculation; the request waits in httpuv's queue, so give R time.
            // "No connection" usually means the reply was lost because R stopped at once and closed the connection:
            // R is on its way out, so it gets the same time (WaitForRExit returns as soon as it has gone). Only a
            // refusal (HTTP 403 etc.) means R will not stop by itself.
            int waitMs = c == 200 || c == -1 || c == -2 ? 15000 : 2000;
            if (WaitForRExit(waitMs)) { Log("R stopped by itself (exit code " + RExitCodeText + ")."); return; }
            Log("R did not stop within " + (waitMs / 1000) + " s; stopping it.");
            KillR();
        }

        static bool HasExited() { try { Process p = rProc; return p == null || p.HasExited; } catch { return true; } }
        internal static bool RHasExited { get { return HasExited(); } }
        internal static int RExitCode { get { try { return rProc.ExitCode; } catch { return int.MinValue; } } }
        internal static string RExitCodeText { get { int c = RExitCode; return c == int.MinValue ? "?" : c.ToString(); } }

        static bool WaitForRExit(int ms)
        {
            Process p = rProc;
            if (p == null) return true;
            try { return p.WaitForExit(ms); } catch { return true; }
        }

        internal static void KillR()
        {
            lock (rLock)
            {
                Process p = rProc;
                if (p == null) return;
                try
                {
                    if (!p.HasExited)
                    {
                        // /T kills the whole tree: callr background workers and any jshell/java children.
                        ProcessStartInfo k = new ProcessStartInfo(Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.System), "taskkill.exe"),
                                                                  "/PID " + p.Id + " /T /F");
                        k.UseShellExecute = false; k.CreateNoWindow = true;
                        using (Process kp = Process.Start(k)) { kp.WaitForExit(15000); }
                        if (!p.HasExited) p.Kill();
                        Log("R process tree stopped.");
                    }
                }
                catch (Exception ex) { Log("KillR: " + ex.Message); }
            }
        }

        static void KillByCommandLineToken(string tok)
        {
            for (int round = 0; round < 3; round++)   // a dying browser can still spawn a helper; sweep again
            {
                int n = 0;
                try
                {
                    string q = "SELECT ProcessId FROM Win32_Process WHERE CommandLine LIKE '%" + tok.Replace("'", "") + "%'";
                    using (System.Management.ManagementObjectSearcher s = new System.Management.ManagementObjectSearcher(q))
                        foreach (System.Management.ManagementObject o in s.Get())
                        {
                            int id = Convert.ToInt32(o["ProcessId"]);
                            if (id == Process.GetCurrentProcess().Id) continue;
                            try { Process.GetProcessById(id).Kill(); n++; } catch { }
                        }
                }
                catch (Exception ex) { Log("KillByCommandLineToken: " + ex.Message); return; }
                if (n == 0) return;
                Log("Stopped " + n + " test-browser process(es).");
                Thread.Sleep(700);
            }
        }

        static int FreePort()
        {
            TcpListener l = new TcpListener(IPAddress.Loopback, 0);
            l.Start();
            int p = ((IPEndPoint)l.LocalEndpoint).Port;
            l.Stop();
            return p;
        }

        // ------------------------------------------------------------------ app URL / browser mode
        internal static int Port { get { return port; } }
        internal static string Token { get { return token; } }
        internal static string AppUrl { get { return AppUrlFor(port, token); } }   // contains the key: never log it
        internal static string PublicUrl { get { return "http://127.0.0.1:" + port + "/"; } }   // for the log

        static string AppUrlFor(int p, string tok)
        {
            return "http://127.0.0.1:" + p + "/" + (string.IsNullOrEmpty(tok) ? "" : "?token=" + tok);
        }

        internal static void SetUiMode(string mode) { uiMode = mode; }

        // Browser mode: the app in a Microsoft Edge "--app" window, else Chrome (same switches), else the default browser.
        internal static void OpenUi(int p, string tok)
        {
            string url = AppUrlFor(p, tok);
            string edge = forceBrowser ? null : FindBrowser("msedge.exe", @"Microsoft\Edge\Application\msedge.exe");
            if (edge == null && !forceBrowser) edge = FindBrowser("chrome.exe", @"Google\Chrome\Application\chrome.exe");
            if (edge != null)
            {
                try
                {
                    string profile = Path.Combine(dataDir, "browser-profile");
                    Rectangle wa = Screen.PrimaryScreen.WorkingArea;
                    int w = Math.Min(1500, wa.Width - 40), h = Math.Min(950, wa.Height - 40);
                    string a = "--app=" + url + " --user-data-dir=" + Quote(profile) +
                               " --no-first-run --no-default-browser-check --disable-sync" +
                               " --window-size=" + w + "," + h;
                    Process.Start(new ProcessStartInfo(edge, a) { UseShellExecute = false });
                    Log("Opened app window: " + edge);
                    return;
                }
                catch (Exception ex) { Log("App-window launch failed, falling back to default browser: " + ex.Message); }
            }
            try { Process.Start(new ProcessStartInfo(url) { UseShellExecute = true }); Log("Opened default browser."); }
            catch (Exception ex)
            {
                Log("Could not open a browser: " + ex.Message);
                MessageBox.Show(Tr.F("supeRcrit is running, but no web browser could be opened.\nOpen this address in your browser:\n\n{0}", url),
                                "supeRcrit", MessageBoxButtons.OK, MessageBoxIcon.Information);
            }
        }

        // A web page outside the app (links, the update download page) in the user's default browser.
        // Only web/mail links: anything else (file:, custom protocols) could start programs.
        internal static void OpenExternal(string url)
        {
            Uri u;
            if (string.IsNullOrEmpty(url) || !Uri.TryCreate(url, UriKind.Absolute, out u) ||
                !(u.Scheme == Uri.UriSchemeHttp || u.Scheme == Uri.UriSchemeHttps || u.Scheme == Uri.UriSchemeMailto))
            {
                Log("Not opening a non-web link.");
                return;
            }
            try { Process.Start(new ProcessStartInfo(u.AbsoluteUri) { UseShellExecute = true }); }
            catch (Exception ex) { Log("Could not open the default browser: " + ex.Message); }
        }

        internal static void ShowLogFile()
        {
            try { Process.Start(new ProcessStartInfo("notepad.exe", Quote(logFile)) { UseShellExecute = true }); }
            catch (Exception ex) { Log("Could not open the log: " + ex.Message); }
        }

        static string FindBrowser(string exeName, string relPath)
        {
            List<string> c = new List<string>();
            foreach (RegistryKey root in new RegistryKey[] { Registry.CurrentUser, Registry.LocalMachine })
            {
                try
                {
                    using (RegistryKey k = root.OpenSubKey(@"SOFTWARE\Microsoft\Windows\CurrentVersion\App Paths\" + exeName))
                        if (k != null) { object v = k.GetValue(""); if (v != null) c.Add(v.ToString()); }
                }
                catch { }
            }
            string pf86 = Environment.GetFolderPath(Environment.SpecialFolder.ProgramFilesX86);
            string pf = Environment.GetFolderPath(Environment.SpecialFolder.ProgramFiles);
            string la = Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData);
            c.Add(Path.Combine(pf86, relPath));
            c.Add(Path.Combine(pf, relPath));
            c.Add(Path.Combine(la, relPath));
            foreach (string p in c)
            {
                string q = p.Trim('"');
                if (q.Length > 0 && File.Exists(q)) return q;
            }
            return null;
        }

        // ------------------------------------------------------------------ port.txt
        // %LOCALAPPDATA%\supeRcrit\desktop\port.txt, for a second launch: port, access key, launcher PID, UI mode.
        // (It lives in the user's own profile; the key only keeps OTHER users' programs and web pages out.)
        internal sealed class PortInfo { public int Port; public string Token; public int Pid; public string Ui; }

        static PortInfo ReadPortFile()
        {
            try
            {
                if (!File.Exists(portFile)) return null;
                string[] l = File.ReadAllText(portFile).Split('\n');
                int p, pid;
                if (!int.TryParse(l[0].Trim(), out p) || p <= 0 || p > 65535) return null;
                PortInfo pi = new PortInfo();
                pi.Port = p;
                pi.Token = l.Length > 1 ? l[1].Trim() : "";
                pi.Pid = l.Length > 2 && int.TryParse(l[2].Trim(), out pid) ? pid : 0;
                pi.Ui = l.Length > 3 ? l[3].Trim().ToLowerInvariant() : "browser";
                return pi;
            }
            catch { return null; }   // being written / deleted right now
        }

        internal static void WritePortFile(string ui)
        {
            if (smokeTest) return;
            try
            {
                string tmp = portFile + ".tmp";
                File.WriteAllText(tmp, port + "\r\n" + token + "\r\n" + Process.GetCurrentProcess().Id + "\r\n" + ui + "\r\n", new UTF8Encoding(false));
                if (File.Exists(portFile)) File.Replace(tmp, portFile, null);
                else File.Move(tmp, portFile);
                wrotePortFile = true;
            }
            catch (Exception ex) { Log("Could not write port.txt: " + ex.Message); }
        }

        internal static void DeletePortFile()
        {
            if (!wrotePortFile) return;
            TryDelete(portFile);
            wrotePortFile = false;
        }

        // ------------------------------------------------------------------ paths
        internal static string InstallDir { get { return installDir; } }
        internal static string DataDir { get { return dataDir; } }
        internal static string SettingsFile { get { return Path.Combine(dataDir, "settings.ini"); } }
        internal static string UpdateStateFile { get { return Path.Combine(dataDir, "update-check.txt"); } }

        // ------------------------------------------------------------------ logging
        static void OpenLog(string suffix)
        {
            Directory.CreateDirectory(logDir);
            Directory.CreateDirectory(workDir);
            PruneLogs();
            logFile = NewLogName(suffix);
            log = new StreamWriter(logFile, false, new UTF8Encoding(false));
            log.AutoFlush = true;
            Log("supeRcrit launcher " + BuildInfo.Version + " (" + BuildInfo.Commit + ") started. installDir=" + installDir + ", language=" + Tr.Lang);
        }

        static void CloseLog()
        {
            lock (logLock) { if (log != null) { try { log.Flush(); log.Dispose(); } catch { } log = null; } }
        }

        static string NewLogName(string suffix)
        {
            // The PID keeps two launches in the same second apart; the suffix stays last (build_desktop.R matches it).
            return Path.Combine(logDir, "supeRcrit-" + DateTime.Now.ToString("yyyyMMdd-HHmmss") + "-" +
                                        Process.GetCurrentProcess().Id + suffix + ".log");
        }

        internal static void Log(string s)
        {
            lock (logLock)
            {
                if (log == null) return;
                try { log.WriteLine(DateTime.Now.ToString("HH:mm:ss.fff") + "  " + s); } catch { }
            }
        }

        internal static string LogFile { get { return logFile; } }

        internal static string LogTail(int n)
        {
            try
            {
                string[] lines;
                lock (logLock)
                {
                    using (FileStream fs = new FileStream(logFile, FileMode.Open, FileAccess.Read, FileShare.ReadWrite))
                    using (StreamReader sr = new StreamReader(fs)) lines = sr.ReadToEnd().Split('\n');
                }
                int from = Math.Max(0, lines.Length - n - 1);
                return string.Join("\n", lines, from, lines.Length - from).Trim();
            }
            catch { return Tr.T("(log unavailable)"); }
        }

        static void PruneLogs()
        {
            try
            {
                string[] files = Directory.GetFiles(logDir, "supeRcrit-*.log");
                Array.Sort(files);
                for (int i = 0; i < files.Length - 15; i++) TryDelete(files[i]);
            }
            catch { }
        }

        static void TryDelete(string f) { try { if (f != null && File.Exists(f)) File.Delete(f); } catch { } }
        static string Quote(string s) { return "\"" + s + "\""; }
    }

    // -------------------------------------------------------------------- start-up window (browser mode, self-test)
    internal sealed class SplashForm : Form
    {
        readonly Label status;

        public SplashForm()
        {
            AutoScaleDimensions = new SizeF(96F, 96F);   // layout below is in 96-dpi pixels; scale with the display
            AutoScaleMode = AutoScaleMode.Dpi;
            Text = "supeRcrit";
            FormBorderStyle = FormBorderStyle.FixedDialog;
            MaximizeBox = false; MinimizeBox = true;
            StartPosition = FormStartPosition.CenterScreen;
            ClientSize = new Size(440, 150);
            BackColor = Color.White;
            try { Icon = Icon.ExtractAssociatedIcon(Application.ExecutablePath); } catch { }

            PictureBox pic = new PictureBox();
            pic.Location = new Point(20, 24); pic.Size = new Size(64, 64); pic.SizeMode = PictureBoxSizeMode.Zoom;
            try { pic.Image = new Icon(Icon, 64, 64).ToBitmap(); } catch { }
            Controls.Add(pic);

            Label title = new Label();
            title.Text = "supeRcrit"; title.Font = new Font("Segoe UI", 16f, FontStyle.Bold);
            title.ForeColor = Color.FromArgb(18, 94, 58);
            title.Location = new Point(100, 20); title.AutoSize = true;
            Controls.Add(title);

            status = new Label();
            status.Text = Tr.T("Starting supeRcrit\u2026");
            status.Font = new Font("Segoe UI", 9.5f);
            status.Location = new Point(102, 60); status.Size = new Size(320, 36);
            Controls.Add(status);

            ProgressBar bar = new ProgressBar();
            bar.Style = ProgressBarStyle.Marquee; bar.MarqueeAnimationSpeed = 30;
            bar.Location = new Point(102, 104); bar.Size = new Size(316, 14);
            Controls.Add(bar);
        }

        public void SetStatus(string s) { status.Text = s; }
    }
}
