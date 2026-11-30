// supeRcrit desktop launcher (Windows).
//
// Compiled by desktop/build_desktop.R with the C# compiler that ships with Windows
// (%WINDIR%\Microsoft.NET\Framework64\v4.0.30319\csc.exe, .NET Framework 4.x). That compiler only
// understands C# 5, so: no $"..." interpolation, no ?. operator, no nameof, no expression-bodied members.
//
// What it does (the user just double-clicks supeRcrit.exe):
//   1. single instance: a second launch re-opens the window of the running app instead of starting R again;
//   2. starts the bundled R (R\bin\x64\Rscript.exe app\launch.R) hidden, with a sanitised environment
//      (bundled JRE as JAVA_HOME, no user R library/profile, PATH = bundle + system32 only);
//   3. shows a small "Starting supeRcrit..." window while it polls http://127.0.0.1:<port>/;
//   4. opens the app in a Microsoft Edge "--app" window (no address bar; separate profile), else Chrome, else the
//      default browser; a tray icon offers Open / Show log / Quit;
//   5. lifetime: app\launch.R stops R by itself when the last browser window has been closed; the launcher
//      exits when R exits. "Quit" in the tray kills the whole R process tree (incl. callr workers).
//
// Command-line switches (for testing/support):
//   --smoke-test   start R, wait until the app answers HTTP, then shut down; exit code 0 = OK (no UI shown)
//   --selftest     run app\selftest.R (Java/rcdk, engines, callr worker, every app module) in the same
//                  sanitised environment and show a PASS/FAIL summary; with --quiet no dialog (exit code only)
//   --browser      use the default browser instead of an Edge app window
//   --timeout=N    seconds to wait for the app to come up (default 600)
//
// Files: %LOCALAPPDATA%\supeRcrit\desktop\{logs\*.log, port.txt, work\, browser-profile\}
// (The user's saved settings/calculations are R's user-data dir, %APPDATA%\R\data\R\supeRcrit - untouched.)

using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Drawing;
using System.IO;
using System.Net;
using System.Net.Sockets;
using System.Reflection;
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

        static string installDir, dataDir, logDir, workDir, portFile, logFile;
        static StreamWriter log;
        static readonly object logLock = new object();
        static Process rProc;
        static int port;
        static bool smokeTest, forceBrowser, selfTest, quiet, wrotePortFile;
        static int timeoutSec = 600;   // first start after install is slow (antivirus scans every DLL once)
        static volatile bool quitting;
        static volatile SplashForm currentSplash;

        internal static bool Quitting { get { return quitting; } }

        [STAThread]
        static int Main(string[] args)
        {
            foreach (string a in args)
            {
                if (a == "--smoke-test") smokeTest = true;
                else if (a == "--selftest") selfTest = true;
                else if (a == "--quiet") quiet = true;
                else if (a == "--browser") forceBrowser = true;
                else if (a.StartsWith("--timeout=")) int.TryParse(a.Substring(10), out timeoutSec);
            }

            Application.EnableVisualStyles();
            Application.SetCompatibleTextRenderingDefault(false);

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
                try { return Run(); }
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
                    int r = SecondInstance(mutex);
                    if (r != int.MinValue) return r;
                    owned = true;   // the previous instance has gone and we took over the mutex: start normally
                }
                try { return Run(); }
                catch (Exception ex)
                {
                    Log("FATAL launcher error: " + ex);
                    MessageBox.Show("supeRcrit could not start:\n\n" + ex.Message + "\n\nLog file:\n" + logFile,
                                    "supeRcrit", MessageBoxButtons.OK, MessageBoxIcon.Error);
                    KillR();
                    return 1;
                }
                finally
                {
                    if (wrotePortFile) TryDelete(portFile);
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

        // A second launch while supeRcrit runs (e.g. to get a minimised/closed window back).
        // Returns the exit code to use, or int.MinValue when the old instance has gone and we now own the mutex.
        static int SecondInstance(Mutex mutex)
        {
            int running = ReadPortFile();
            if (running <= 0)
            {
                // port.txt is written once the app is up, so the first instance is still starting.
                MessageBox.Show("supeRcrit is starting. Please wait a moment - its window will open by itself.",
                                "supeRcrit", MessageBoxButtons.OK, MessageBoxIcon.Information);
                return 0;
            }
            // A TCP connect, not an HTTP request: httpuv accepts connections on its own thread even while R is
            // busy with a long calculation, whereas GET / would wait for R. The window simply loads once R is free.
            if (TcpUp(running, 1000)) { OpenUi(running, false); return 0; }

            // port.txt exists but nothing listens: the running instance is shutting down. Wait to take over.
            DateTime until = DateTime.Now.AddSeconds(30);
            while (DateTime.Now < until)
            {
                if (mutex != null)
                {
                    try { if (mutex.WaitOne(500)) return int.MinValue; }
                    catch (AbandonedMutexException) { return int.MinValue; }   // previous owner exited without releasing
                }
                else Thread.Sleep(500);
                int p = ReadPortFile();
                if (p > 0 && TcpUp(p, 500)) { OpenUi(p, false); return 0; }
            }
            MessageBox.Show("supeRcrit is closing. Please try again in a few seconds.",
                            "supeRcrit", MessageBoxButtons.OK, MessageBoxIcon.Information);
            return 0;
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

        // Runs `work` on a background thread while the splash window is shown.
        // Returns false if the user closed the splash (cancel); `quitting` is then set.
        static bool WithSplash(string text, ThreadStart work)
        {
            bool done = false;   // set by the worker just before it closes the splash itself
            using (SplashForm splash = new SplashForm())
            {
                splash.SetStatus(text);
                currentSplash = splash;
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
                currentSplash = null;
            }
            return !quitting;
        }

        static void SetSplashStatus(string msg)
        {
            SplashForm s = currentSplash;
            if (s == null) return;
            try { s.BeginInvoke(new MethodInvoker(delegate { s.SetStatus(msg); })); } catch { }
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

        static int Run()
        {
            Directory.CreateDirectory(logDir);
            Directory.CreateDirectory(workDir);
            PruneLogs();
            logFile = NewLogName(smokeTest ? "-smoke" : "");
            log = new StreamWriter(logFile, false, new UTF8Encoding(false));
            log.AutoFlush = true;
            Log("supeRcrit launcher started. installDir=" + installDir);
            if (!smokeTest) TryDelete(portFile);   // stale file from a crashed earlier run

            string rscript = Path.Combine(installDir, "R", "bin", "x64", "Rscript.exe");
            string launchR = Path.Combine(installDir, "app", "launch.R");
            if (!File.Exists(rscript)) throw new FileNotFoundException("Bundled R not found (the installation looks incomplete).", rscript);
            if (!File.Exists(launchR)) throw new FileNotFoundException("app\\launch.R not found (the installation looks incomplete).", launchR);

            port = FreePort();
            Log("port=" + port);

            ProcessStartInfo psi = new ProcessStartInfo(rscript, "--no-save --no-restore " + Quote(launchR));
            psi.UseShellExecute = false;
            psi.CreateNoWindow = true;
            psi.WindowStyle = ProcessWindowStyle.Hidden;
            psi.RedirectStandardOutput = true;
            psi.RedirectStandardError = true;
            psi.StandardOutputEncoding = Encoding.UTF8;
            psi.StandardErrorEncoding = Encoding.UTF8;
            psi.WorkingDirectory = workDir;
            SetupEnvironment(psi.EnvironmentVariables);

            rProc = new Process();
            rProc.StartInfo = psi;
            rProc.EnableRaisingEvents = true;
            rProc.OutputDataReceived += delegate(object s, DataReceivedEventArgs e) { OnRLine(e.Data); };
            rProc.ErrorDataReceived += delegate(object s, DataReceivedEventArgs e) { OnRLine(e.Data); };
            rProc.Start();
            rProc.BeginOutputReadLine();
            rProc.BeginErrorReadLine();
            Log("R started, pid=" + rProc.Id);

            // ---- wait for the app (splash window unless smoke test) ----
            bool up = false;
            if (smokeTest) up = WaitForApp(true);
            else
            {
                WithSplash("Starting supeRcrit...", delegate { up = WaitForApp(false); });
                up = up && !quitting;
            }

            if (quitting) { Log("Start cancelled by the user."); KillR(); return 2; }
            if (!up)
            {
                bool exited = HasExited();
                Log(exited ? "R exited before the app came up (exit code " + SafeExitCode() + ")." : "Timed out waiting for the app.");
                KillR();
                if (smokeTest) return 1;
                MessageBox.Show("supeRcrit did not start" + (exited ? " (the R engine stopped unexpectedly)." : " in time.") +
                                "\n\nLast lines of the log:\n\n" + LogTail(12) + "\n\nFull log:\n" + logFile,
                                "supeRcrit", MessageBoxButtons.OK, MessageBoxIcon.Error);
                return 1;
            }

            Log("App is up at " + Url(port));
            if (smokeTest) { int rc = SmokeSession(); KillR(); return rc; }

            File.WriteAllText(portFile, port.ToString());
            wrotePortFile = true;
            OpenUi(port, true);

            // ---- tray icon + wait for R to exit (launch.R stops it after the last window closes) ----
            using (TrayContext ctx = new TrayContext())
            {
                Application.Run(ctx);
            }
            KillR();
            Log("Launcher exiting.");
            return 0;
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
                    if (!quiet) MessageBox.Show("A supeRcrit self-test is already running.", "supeRcrit self-test",
                                                MessageBoxButtons.OK, MessageBoxIcon.Information);
                    return 3;
                }
                try { return RunSelfTestInner(); }
                catch (Exception ex)
                {
                    if (!quiet) MessageBox.Show("The self-test could not run:\n\n" + ex.Message, "supeRcrit self-test",
                                                MessageBoxButtons.OK, MessageBoxIcon.Error);
                    KillR();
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
                string rscript = Path.Combine(installDir, "R", "bin", "x64", "Rscript.exe");
                string script = Path.Combine(installDir, "app", "selftest.R");
                port = FreePort();
                ProcessStartInfo psi = new ProcessStartInfo(rscript, "--no-save --no-restore " + Quote(script));
                psi.UseShellExecute = false; psi.CreateNoWindow = true;
                psi.RedirectStandardOutput = true; psi.RedirectStandardError = true;
                psi.StandardOutputEncoding = Encoding.UTF8; psi.StandardErrorEncoding = Encoding.UTF8;
                psi.WorkingDirectory = workDir;
                SetupEnvironment(psi.EnvironmentVariables);
                rProc = new Process();
                rProc.StartInfo = psi;
                rProc.OutputDataReceived += delegate(object s, DataReceivedEventArgs e) { OnRLine(e.Data); };
                rProc.ErrorDataReceived += delegate(object s, DataReceivedEventArgs e) { OnRLine(e.Data); };
                rProc.Start();
                rProc.BeginOutputReadLine();
                rProc.BeginErrorReadLine();
                bool finished = false;
                ThreadStart wait = delegate { finished = rProc.WaitForExit(timeoutSec * 1000 * 2); };
                if (quiet) wait();
                else WithSplash("Running the self-test... (this can take a minute or two)", wait);
                if (quitting) { Log("Self-test cancelled by the user."); KillR(); return 2; }
                if (!finished) { Log("Self-test timed out."); KillR(); }
                else { rProc.WaitForExit(); code = rProc.ExitCode; }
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
                MessageBox.Show((code == 0 ? "All checks passed.\n\n" : "Some checks FAILED.\n\n") + sb.ToString() + "\nLog file:\n" + logFile,
                                "supeRcrit self-test", MessageBoxButtons.OK, code == 0 ? MessageBoxIcon.Information : MessageBoxIcon.Warning);
            }
            return code;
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
        }

        // ------------------------------------------------------------------ app wait / UI
        // launch.R prints this marker (on stderr, unbuffered) from inside the running server loop, i.e. once the
        // app is fully loaded AND listening. We deliberately do not poll HTTP before that: every GET / makes R
        // render the whole UI, and probes that time out while R is still loading would queue up in front of the
        // user's own first request.
        const string ReadyMarker = "SUPERCRIT_READY";
        static readonly ManualResetEvent readyEvent = new ManualResetEvent(false);

        static readonly ManualResetEvent sessionOpened = new ManualResetEvent(false);
        static readonly ManualResetEvent sessionClosed = new ManualResetEvent(false);

        static void OnRLine(string line)
        {
            if (line == null) return;
            if (line.IndexOf(ReadyMarker, StringComparison.Ordinal) >= 0) readyEvent.Set();
            if (line.IndexOf("Session opened", StringComparison.Ordinal) >= 0) sessionOpened.Set();
            if (line.IndexOf("Session closed", StringComparison.Ordinal) >= 0 ||
                line.IndexOf("Rejected a session", StringComparison.Ordinal) >= 0) sessionClosed.Set();
            Log("[R] " + line);
        }

        // Smoke test, part 2: a REAL browser session (headless Edge/Chrome) must connect - through launch.R's
        // Origin/Host check - and survive the app's whole server start-up. Any module whose start-up errors
        // closes a real session ("Disconnected from the server"), which a mock session cannot reproduce.
        static int SmokeSession()
        {
            const int holdSec = 60;
            string browser = FindBrowser("msedge.exe", @"Microsoft\Edge\Application\msedge.exe");
            if (browser == null) browser = FindBrowser("chrome.exe", @"Google\Chrome\Application\chrome.exe");
            if (browser == null) { Log("SMOKE WARNING: no Edge/Chrome found - real-session check skipped."); return 0; }
            string prof = Path.Combine(dataDir, "smoke-profile-" + Process.GetCurrentProcess().Id);
            try
            {
                ProcessStartInfo psi = new ProcessStartInfo(browser,
                    "--headless=new --disable-gpu --no-first-run --no-default-browser-check --disable-sync" +
                    " --user-data-dir=" + Quote(prof) + " " + Url(port));
                psi.UseShellExecute = false; psi.CreateNoWindow = true;
                using (Process.Start(psi)) { }
                Log("SMOKE: headless browser started (" + Path.GetFileName(browser) + ").");
                if (!sessionOpened.WaitOne(120000)) { Log("SMOKE FAIL: no browser session connected within 120 s."); return 1; }
                Log("SMOKE: browser session connected; keeping it open " + holdSec + " s through the module start-up...");
                if (sessionClosed.WaitOne(holdSec * 1000))
                {
                    Log("SMOKE FAIL: the app closed or rejected the browser session (a start-up error - see the [R] lines above).");
                    return 1;
                }
                if (HasExited()) { Log("SMOKE FAIL: R exited during the session."); return 1; }
                Log("SMOKE: real browser session stayed connected - OK.");
                return 0;
            }
            catch (Exception ex) { Log("SMOKE WARNING: could not run the browser check (" + ex.Message + ") - skipped."); return 0; }
            finally
            {
                // Edge may relaunch itself under a new PID, so the process we started is not reliably the
                // browser: kill every process whose command line names our unique, throw-away profile folder.
                KillByCommandLineToken(Path.GetFileName(prof));
                for (int i = 0; i < 10; i++)   // the profile folder unlocks once the browser has exited
                {
                    try { if (Directory.Exists(prof)) Directory.Delete(prof, true); break; } catch { Thread.Sleep(500); }
                }
            }
        }

        static bool WaitForApp(bool headless)
        {
            DateTime start = DateTime.Now;
            while (!quitting)
            {
                if (readyEvent.WaitOne(0))
                    return HttpUp(port, 60000);   // one confirming request; generous timeout (first UI render)
                if (HasExited()) { Thread.Sleep(300); return readyEvent.WaitOne(0) && HttpUp(port, 5000); }
                double el = (DateTime.Now - start).TotalSeconds;
                if (el > timeoutSec) return false;
                if (!headless)
                    SetSplashStatus(el < 20 ? "Starting supeRcrit..." :
                                    el < 60 ? "Starting supeRcrit... (loading the calculation engines)" :
                                              "Still starting... the first start after installation can take a few minutes.");
                readyEvent.WaitOne(500);
            }
            return false;
        }

        static bool HttpUp(int p, int timeoutMs)
        {
            try
            {
                HttpWebRequest req = (HttpWebRequest)WebRequest.Create(Url(p));
                req.Timeout = timeoutMs;
                req.ReadWriteTimeout = timeoutMs;
                req.Proxy = null;   // never route localhost through a corporate proxy
                req.Method = "GET";
                using (HttpWebResponse resp = (HttpWebResponse)req.GetResponse())
                    return (int)resp.StatusCode == 200;
            }
            catch { return false; }
        }

        static string Url(int p) { return "http://127.0.0.1:" + p + "/"; }

        internal static void OpenUi(int p, bool firstWindow)
        {
            string url = Url(p);
            // App window: Edge, else Chrome (same Chromium switches), else the default browser.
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
                MessageBox.Show("supeRcrit is running, but no web browser could be opened.\nOpen this address in your browser:\n\n" + url,
                                "supeRcrit", MessageBoxButtons.OK, MessageBoxIcon.Information);
            }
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

        // ------------------------------------------------------------------ R process helpers
        static bool HasExited() { try { return rProc == null || rProc.HasExited; } catch { return true; } }
        static string SafeExitCode() { try { return rProc.ExitCode.ToString(); } catch { return "?"; } }

        internal static Process RProcess { get { return rProc; } }

        internal static void KillR()
        {
            if (rProc == null) return;
            try
            {
                if (!rProc.HasExited)
                {
                    // /T kills the whole tree: callr background workers and any jshell/java children.
                    ProcessStartInfo k = new ProcessStartInfo(Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.System), "taskkill.exe"),
                                                              "/PID " + rProc.Id + " /T /F");
                    k.UseShellExecute = false; k.CreateNoWindow = true;
                    using (Process kp = Process.Start(k)) { kp.WaitForExit(15000); }
                    if (!rProc.HasExited) rProc.Kill();
                    Log("R process tree stopped.");
                }
            }
            catch (Exception ex) { Log("KillR: " + ex.Message); }
        }

        internal static void Quit()
        {
            quitting = true;
            KillR();
            Application.ExitThread();
        }

        static void KillByCommandLineToken(string token)
        {
            for (int round = 0; round < 3; round++)   // a dying browser can still spawn a helper; sweep again
            {
                int n = 0;
                try
                {
                    string q = "SELECT ProcessId FROM Win32_Process WHERE CommandLine LIKE '%" + token.Replace("'", "") + "%'";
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

        static int ReadPortFile()
        {
            try { int p; if (File.Exists(portFile) && int.TryParse(File.ReadAllText(portFile).Trim(), out p)) return p; } catch { }
            return 0;
        }

        // ------------------------------------------------------------------ logging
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
            catch { return "(log unavailable)"; }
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
        internal static int Port { get { return port; } }
    }

    // -------------------------------------------------------------------- splash window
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
            status.Text = "Starting supeRcrit...";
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

    // -------------------------------------------------------------------- tray icon while running
    internal sealed class TrayContext : ApplicationContext
    {
        readonly NotifyIcon tray;
        readonly System.Windows.Forms.Timer poll;

        public TrayContext()
        {
            tray = new NotifyIcon();
            try { tray.Icon = Icon.ExtractAssociatedIcon(Application.ExecutablePath); } catch { tray.Icon = SystemIcons.Application; }
            tray.Text = "supeRcrit (running)";
            ContextMenu menu = new ContextMenu();
            menu.MenuItems.Add("Open supeRcrit", delegate { Launcher.OpenUi(Launcher.Port, false); });
            menu.MenuItems.Add("Show log file", delegate
            {
                try { Process.Start(new ProcessStartInfo("notepad.exe", "\"" + Launcher.LogFile + "\"") { UseShellExecute = true }); } catch { }
            });
            menu.MenuItems.Add("-");
            menu.MenuItems.Add("Quit supeRcrit", delegate { tray.Visible = false; Launcher.Quit(); });
            tray.ContextMenu = menu;
            tray.DoubleClick += delegate { Launcher.OpenUi(Launcher.Port, false); };
            tray.Visible = true;

            // R stops itself (launch.R) once the last app window has been closed; follow it.
            poll = new System.Windows.Forms.Timer();
            poll.Interval = 1000;
            poll.Tick += delegate
            {
                Process r = Launcher.RProcess;
                bool exited; try { exited = r == null || r.HasExited; } catch { exited = true; }
                if (exited)
                {
                    poll.Stop();
                    int code; try { code = r.ExitCode; } catch { code = int.MinValue; }
                    Launcher.Log("R exited (" + SafeCode(r) + "); closing launcher.");
                    tray.Visible = false;
                    if (code != 0 && !Launcher.Quitting)
                    {
                        // Not the normal stop after the last window closed: tell the user instead of vanishing.
                        MessageBox.Show("The supeRcrit engine stopped unexpectedly" +
                                        (code == int.MinValue ? "." : " (exit code " + code + ").") +
                                        " Unsaved work in the open window is lost; close it and start supeRcrit again.\n\n" +
                                        "Last lines of the log:\n\n" + Launcher.LogTail(12) + "\n\nFull log:\n" + Launcher.LogFile,
                                        "supeRcrit", MessageBoxButtons.OK, MessageBoxIcon.Error);
                    }
                    ExitThread();
                }
            };
            poll.Start();
        }

        static string SafeCode(Process p) { try { return "exit code " + p.ExitCode; } catch { return "exit code ?"; } }

        protected override void Dispose(bool disposing)
        {
            if (disposing) { poll.Dispose(); tray.Visible = false; tray.Dispose(); }
            base.Dispose(disposing);
        }
    }
}
