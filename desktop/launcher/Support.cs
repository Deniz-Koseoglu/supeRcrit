// Small helpers for the supeRcrit launcher: Win32 calls, the window/update settings file and the system proxy.
// C# 5 only (see supeRcrit-launcher.cs).

using System;
using System.Collections.Generic;
using System.Drawing;
using System.Globalization;
using System.IO;
using System.Net;
using System.Runtime.InteropServices;
using System.Text;
using System.Text.RegularExpressions;
using System.Threading;
using Microsoft.Win32;

namespace SupeRcritDesktop
{
    // -------------------------------------------------------------------- Win32
    internal static class Native
    {
        internal const int ASFW_ANY = -1;
        internal const int SW_RESTORE = 9;
        internal const int WM_SYSCOMMAND = 0x0112;
        internal const uint MF_STRING = 0x0, MF_UNCHECKED = 0x0, MF_BYCOMMAND = 0x0, MF_CHECKED = 0x8, MF_SEPARATOR = 0x800;
        const uint FLASHW_ALL = 3, FLASHW_TIMERNOFG = 12;

        [DllImport("user32.dll")] internal static extern bool AllowSetForegroundWindow(int dwProcessId);
        [DllImport("user32.dll")] internal static extern bool SetForegroundWindow(IntPtr hWnd);
        [DllImport("user32.dll")] internal static extern IntPtr GetForegroundWindow();
        [DllImport("user32.dll")] internal static extern bool ShowWindow(IntPtr hWnd, int nCmdShow);
        [DllImport("user32.dll")] internal static extern IntPtr GetSystemMenu(IntPtr hWnd, bool bRevert);
        [DllImport("user32.dll", CharSet = CharSet.Unicode)]
        internal static extern bool AppendMenu(IntPtr hMenu, uint uFlags, UIntPtr uIDNewItem, string lpNewItem);
        [DllImport("user32.dll")] internal static extern uint CheckMenuItem(IntPtr hMenu, uint uIDCheckItem, uint uCheck);

        // The 8.3 short form of an existing path (its long form when the volume keeps no short names), or null.
        [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
        static extern uint GetShortPathName(string longPath, StringBuilder shortPath, uint size);

        internal static string ShortPath(string path)
        {
            try
            {
                StringBuilder sb = new StringBuilder(1024);
                uint n = GetShortPathName(path, sb, (uint)sb.Capacity);
                return n > 0 && n < sb.Capacity ? sb.ToString() : null;
            }
            catch { return null; }
        }

        [StructLayout(LayoutKind.Sequential)]
        struct FLASHWINFO { public uint cbSize; public IntPtr hwnd; public uint dwFlags; public uint uCount; public uint dwTimeout; }
        [DllImport("user32.dll")] static extern bool FlashWindowEx(ref FLASHWINFO pwfi);

        // Flashes the taskbar button until the window comes to the front (used when Windows refuses to activate it).
        internal static void Flash(IntPtr hwnd)
        {
            try
            {
                FLASHWINFO f = new FLASHWINFO();
                f.cbSize = (uint)Marshal.SizeOf(typeof(FLASHWINFO));
                f.hwnd = hwnd; f.dwFlags = FLASHW_ALL | FLASHW_TIMERNOFG; f.uCount = uint.MaxValue; f.dwTimeout = 0;
                FlashWindowEx(ref f);
            }
            catch { }
        }
    }

    // -------------------------------------------------------------------- settings file
    // <dataDir>\settings.ini: window position/size, update-check preference and the update notice the user dismissed.
    // Plain key=value lines; unknown keys are ignored, so older/newer launchers can share the file.
    internal sealed class UserSettings
    {
        readonly string path;
        public Rectangle Bounds = Rectangle.Empty;   // normal (restored) window bounds in screen pixels; Empty = default
        public bool Maximized;
        public bool AutoUpdateCheck = true;
        public string DismissedVersion = "";

        UserSettings(string path) { this.path = path; }

        public static UserSettings Load(string path)
        {
            UserSettings s = new UserSettings(path);
            try
            {
                if (!File.Exists(path)) return s;
                foreach (string raw in File.ReadAllLines(path, Encoding.UTF8))
                {
                    string line = raw.Trim();
                    int eq = line.IndexOf('=');
                    if (line.StartsWith("#") || eq <= 0) continue;
                    string k = line.Substring(0, eq).Trim(), v = line.Substring(eq + 1).Trim();
                    if (k == "window")
                    {
                        string[] p = v.Split(',');
                        int x, y, w, h;
                        if (p.Length == 4 && Int(p[0], out x) && Int(p[1], out y) && Int(p[2], out w) && Int(p[3], out h) && w > 0 && h > 0)
                            s.Bounds = new Rectangle(x, y, w, h);
                    }
                    else if (k == "maximized") s.Maximized = v == "1" || v.Equals("true", StringComparison.OrdinalIgnoreCase);
                    else if (k == "autoUpdateCheck") s.AutoUpdateCheck = !(v == "0" || v.Equals("false", StringComparison.OrdinalIgnoreCase));
                    else if (k == "dismissedVersion") s.DismissedVersion = v;
                }
            }
            catch (Exception ex) { Launcher.Log("Could not read " + path + ": " + ex.Message); }
            return s;
        }

        static bool Int(string s, out int v) { return int.TryParse(s.Trim(), NumberStyles.Integer, CultureInfo.InvariantCulture, out v); }

        // Never throws: a settings file that cannot be written must not break the app.
        public void Save()
        {
            try
            {
                StringBuilder sb = new StringBuilder();
                sb.AppendLine("# supeRcrit desktop settings (written by supeRcrit.exe)");
                if (!Bounds.IsEmpty)
                    sb.AppendLine(string.Format(CultureInfo.InvariantCulture, "window={0},{1},{2},{3}", Bounds.X, Bounds.Y, Bounds.Width, Bounds.Height));
                sb.AppendLine("maximized=" + (Maximized ? "1" : "0"));
                sb.AppendLine("autoUpdateCheck=" + (AutoUpdateCheck ? "1" : "0"));
                sb.AppendLine("dismissedVersion=" + (DismissedVersion ?? "").Replace("\r", "").Replace("\n", ""));
                // Write a temp file and swap it in, so a crash or a full disk never leaves half a file behind.
                string tmp = path + ".tmp";
                File.WriteAllText(tmp, sb.ToString(), new UTF8Encoding(false));
                if (File.Exists(path)) File.Replace(tmp, path, null);
                else File.Move(tmp, path);
            }
            catch (Exception ex) { Launcher.Log("Could not save " + path + ": " + ex.Message); }
        }
    }

    // -------------------------------------------------------------------- system proxy
    // R's libcurl ignores the Windows proxy settings, so behind a corporate proxy PubChem lookups (CAS/name -> SMILES)
    // simply time out. We pass the proxy that Windows would use for PubChem to R as HTTP(S)_PROXY.
    // Detection starts as early as possible on a background thread; Result() waits for it at most until the cap.
    internal static class SystemProxy
    {
        static readonly Uri Target = new Uri("https://pubchem.ncbi.nlm.nih.gov/");
        static readonly ManualResetEvent done = new ManualResetEvent(false);
        static readonly object sync = new object();
        static DateTime started;
        static bool begun;
        static string manual, manualNote;     // from ProxyEnable/ProxyServer/ProxyOverride (instant)
        static bool needSystem;               // a PAC script or auto-detect is configured
        static string system, systemNote;     // from WebRequest.GetSystemWebProxy() (may take seconds: WPAD)
        static bool systemDone;
        static bool failed;                   // Detect() threw; systemNote says why

        public static void BeginDetect()
        {
            lock (sync) { if (begun) return; begun = true; started = DateTime.UtcNow; }
            Thread t = new Thread(Detect);
            t.IsBackground = true;
            t.Start();
        }

        static void Detect()
        {
            try
            {
                using (RegistryKey k = Registry.CurrentUser.OpenSubKey(@"Software\Microsoft\Windows\CurrentVersion\Internet Settings"))
                {
                    if (k != null)
                    {
                        object en = k.GetValue("ProxyEnable");
                        string server = k.GetValue("ProxyServer") as string;
                        string bypass = k.GetValue("ProxyOverride") as string;
                        string pac = k.GetValue("AutoConfigURL") as string;
                        bool enabled = en is int && (int)en != 0;
                        if (enabled && !string.IsNullOrEmpty(server))
                        {
                            string p = PickServer(server);
                            if (p != null && Bypassed(bypass, Target.Host)) manualNote = "manual proxy bypassed for " + Target.Host;
                            else if (p != null) { manual = p; manualNote = "manual proxy setting"; }
                        }
                        bool autoDetect = false;
                        using (RegistryKey c = k.OpenSubKey("Connections"))
                        {
                            byte[] b = c == null ? null : c.GetValue("DefaultConnectionSettings") as byte[];
                            if (b != null && b.Length > 8) autoDetect = (b[8] & 0x08) != 0;   // flags byte: 0x08 = "Automatically detect settings"
                        }
                        needSystem = !string.IsNullOrEmpty(pac) || autoDetect;
                    }
                }
                if (!needSystem) return;

                // A PAC script / WPAD: let Windows evaluate it for the PubChem URL (this honours the manual proxy and its
                // bypass list too, so its answer wins when it arrives in time).
                IWebProxy wp = WebRequest.GetSystemWebProxy();
                string res = null;
                if (wp != null && !wp.IsBypassed(Target))
                {
                    Uri p = wp.GetProxy(Target);
                    if (p != null && !(p.Host.Equals(Target.Host, StringComparison.OrdinalIgnoreCase) && p.Port == Target.Port))
                        // Always with an explicit port: libcurl assumes 1080 for a proxy without one, Windows assumes 80.
                        res = (p.Scheme == "https" ? "https" : "http") + "://" + p.Host + ":" + p.Port;
                }
                lock (sync) { system = res; systemNote = res == null ? "automatic proxy configuration: direct" : "automatic proxy configuration"; systemDone = true; }
            }
            catch (Exception ex) { lock (sync) { failed = true; systemNote = "proxy detection failed: " + ex.Message; } }
            finally { done.Set(); }
        }

        // The proxy URL R should use for PubChem, or null for a direct connection. Waits until detection is done or
        // until capMs have passed since BeginDetect() (whichever is first), then uses what is known.
        public static string Result(int capMs, out string note)
        {
            BeginDetect();
            int left = capMs - (int)(DateTime.UtcNow - started).TotalMilliseconds;
            done.WaitOne(Math.Max(0, left));
            lock (sync)
            {
                if (systemDone) { note = systemNote; return system; }
                // Support reads this note: a detection that threw must not look like a slow PAC/WPAD answer.
                if (failed) note = systemNote + "; " + (manualNote ?? "no manual proxy");
                else if (needSystem) note = "automatic proxy configuration did not answer in time; " + (manualNote ?? "no manual proxy");
                else note = manualNote ?? "no proxy configured";
                return manual;
            }
        }

        // ProxyServer is "host:port", "http://host:port" or per scheme "http=host:port;https=host:port;socks=...".
        static string PickServer(string server)
        {
            string s = server.Trim();
            if (s.IndexOf('=') >= 0)
            {
                string http = null, https = null;
                foreach (string part in s.Split(';'))
                {
                    int eq = part.IndexOf('=');
                    if (eq <= 0) continue;
                    string scheme = part.Substring(0, eq).Trim().ToLowerInvariant(), val = part.Substring(eq + 1).Trim();
                    if (val.Length == 0) continue;
                    if (scheme == "https") https = val; else if (scheme == "http") http = val;
                }
                s = https ?? http;   // socks/ftp-only settings are not usable for an https request through libcurl
                if (s == null) return null;
            }
            if (s.Length == 0) return null;
            if (s.IndexOf("://", StringComparison.Ordinal) < 0) s = "http://" + s;
            // Always with an explicit port: libcurl assumes 1080 for a proxy without one, Windows assumes 80.
            Uri u;
            if (!Uri.TryCreate(s, UriKind.Absolute, out u) || u.Host.Length == 0) return null;
            return u.Scheme + "://" + (u.UserInfo.Length > 0 ? u.UserInfo + "@" : "") + u.Host + ":" + u.Port;
        }

        // ProxyOverride: "<local>;*.example.com;10.*" (wildcards; entries may carry a scheme or a port).
        static bool Bypassed(string list, string host)
        {
            if (string.IsNullOrEmpty(list)) return false;
            foreach (string raw in list.Split(new char[] { ';', ' ', ',' }, StringSplitOptions.RemoveEmptyEntries))
            {
                string e = raw.Trim().ToLowerInvariant();
                if (e == "<local>") { if (host.IndexOf('.') < 0) return true; continue; }
                int se = e.IndexOf("://", StringComparison.Ordinal);
                if (se >= 0) e = e.Substring(se + 3);
                int colon = e.LastIndexOf(':');
                if (colon > 0 && e.IndexOf(']') < colon) e = e.Substring(0, colon);
                string re = "^" + Regex.Escape(e).Replace("\\*", ".*") + "$";
                try { if (Regex.IsMatch(host, re, RegexOptions.IgnoreCase)) return true; } catch { }
            }
            return false;
        }

        // For the log: never write a proxy password.
        public static string ForLog(string url)
        {
            if (url == null) return "";
            int at = url.LastIndexOf('@');
            if (at < 0) return url;
            int se = url.IndexOf("://", StringComparison.Ordinal);
            return (se >= 0 ? url.Substring(0, se + 3) : "") + url.Substring(at + 1);
        }
    }
}
