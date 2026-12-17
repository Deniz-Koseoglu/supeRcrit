// Localisation of the launcher's own user-visible text (dialogs, loading page, menus, info bar, errors).
// C# 5 only (see supeRcrit-launcher.cs).
//
// Every user-visible string in the launcher is written as a LITERAL argument of Tr.T("...") or Tr.F("... {0} ...", x),
// so all of them can be found with a regex such as  Tr\.[TF]\(\s*"((?:[^"\\]|\\.)*)"
// Log lines stay English on purpose (support reads them), so they never go through Tr.

using System;
using System.Collections.Generic;
using System.Globalization;

namespace SupeRcritDesktop
{
    internal static class Tr
    {
        static readonly string lang = DetectLanguage();

        // "tr", "ru" or "en". SUPERCRIT_LANG (e.g. "tr" or "ru-RU") overrides the Windows display language, which
        // makes it easy to check a translation without switching Windows' language.
        public static string Lang { get { return lang; } }

        // The translation of the EXACT English literal, or the English text itself when there is none.
        public static string T(string english)
        {
            if (english == null) return "";
            Dictionary<string, string> d = lang == "tr" ? Turkish : lang == "ru" ? Russian : null;
            string s;
            if (d != null && d.TryGetValue(english, out s) && !string.IsNullOrEmpty(s)) return s;
            return english;
        }

        // string.Format(T(englishFormat), args). A translation with broken {n} placeholders must not crash the
        // launcher, so it falls back to the English format.
        public static string F(string englishFormat, params object[] args)
        {
            try { return string.Format(T(englishFormat), args); }
            catch (FormatException) { return string.Format(englishFormat, args); }
        }

        static string DetectLanguage()
        {
            string l = null;
            try { l = Environment.GetEnvironmentVariable("SUPERCRIT_LANG"); } catch { }
            if (string.IsNullOrEmpty(l) || l.Trim().Length == 0)
            {
                try { l = CultureInfo.CurrentUICulture.TwoLetterISOLanguageName; } catch { l = "en"; }
            }
            l = l.Trim().ToLowerInvariant();
            if (l.Length > 2) l = l.Substring(0, 2);   // "tr-TR" -> "tr"
            return l == "tr" || l == "ru" ? l : "en";
        }

        // ---------------------------------------------------------------------------------------------------
        // TRANSLATOR: key every entry by the exact English literal as it is written in the Tr.T / Tr.F call in the
        // launcher sources (*.cs in this folder) - copy it character for character, including escapes such as \n,
        // … (ellipsis) and → (arrow), and {0}-style placeholders, which the translation must keep.
        // Missing entries simply show the English text. Example:
        //     { "Show log file", "Günlük dosyasını göster" },
        // A key must appear only ONCE per table: a duplicate makes the static initialiser throw, and then the
        // launcher cannot start at all.
        // This file is UTF-8 WITH BOM; keep the BOM (the in-box csc reads BOM-less files in the ANSI code page
        // unless /codepage:65001 is given). Turkish and Russian characters can be typed directly.
        //
        // Conventions used below:
        //  * Terminology follows Windows in each language, so the launcher reads like the rest of the system:
        //    TR güncelleştirme / denetle / günlük dosyası / Tümünü Ayıkla / Tamam; RU журнал / наличие обновлений /
        //    «Извлечь все…» / ОК (Cyrillic letters, as on Windows' own buttons).
        //  * Formal register: Turkish "siz" (-in, -ın imperatives, "Lütfen"), Russian "вы" (without «пожалуйста»,
        //    which Russian UI text normally omits).
        //  * The self-test is named as in the installer's shortcut (supeRcrit.iss: SelfTestTR / SelfTestRU).
        //  * Turkish suffixes go on "supeRcrit" with an apostrophe (supeRcrit'i, supeRcrit'in, supeRcrit'ten) but
        //    never on a {n} placeholder, whose last sound is unknown. Russian avoids gendered verbs after
        //    "supeRcrit" where it can ("Не удалось запустить supeRcrit").
        //  * "supeRcrit {0}" is the same in every language; it is listed anyway so that a completeness check over
        //    all Tr literals finds every key in both tables.
        // ---------------------------------------------------------------------------------------------------

        static readonly Dictionary<string, string> Turkish = new Dictionary<string, string>(StringComparer.Ordinal)
        {
            // start-up / crash messages
            { "supeRcrit could not start:\n\n{0}\n\nLog file:\n{1}", "supeRcrit başlatılamadı:\n\n{0}\n\nGünlük dosyası:\n{1}" },
            { "supeRcrit did not start (the R engine stopped unexpectedly).", "supeRcrit başlatılamadı (R motoru beklenmedik şekilde durdu)." },
            { "supeRcrit did not start in time.", "supeRcrit belirlenen süre içinde başlatılamadı." },
            { "Last lines of the log:\n\n{0}\n\nFull log:\n{1}", "Günlüğün son satırları:\n\n{0}\n\nGünlüğün tamamı:\n{1}" },
            { "The supeRcrit engine stopped unexpectedly (exit code {0}). Unsaved work in the app window is lost. Please start supeRcrit again.",
              "supeRcrit hesaplama motoru beklenmedik şekilde durdu (çıkış kodu {0}). Uygulama penceresindeki kaydedilmemiş çalışmalar kayboldu. Lütfen supeRcrit'i yeniden başlatın." },
            { "The supeRcrit calculation engine has stopped. Please start supeRcrit again.",
              "supeRcrit hesaplama motoru durdu. Lütfen supeRcrit'i yeniden başlatın." },
            { "(log unavailable)", "(günlük kullanılamıyor)" },

            // problems while the app runs (non-modal dialog with Reload / Show log file / Quit)
            { "The supeRcrit window stopped working. Reload it to continue; your inputs on this page may need to be entered again.",
              "supeRcrit penceresi çalışmayı durdurdu. Devam etmek için pencereyi yeniden yükleyin; bu sayfadaki verileri yeniden girmeniz gerekebilir." },
            { "supeRcrit ran into an error and the page lost its connection to the calculation engine. Your inputs on this page may need to be entered again.",
              "supeRcrit bir hatayla karşılaştı ve sayfanın hesaplama motoruyla bağlantısı kesildi. Bu sayfadaki verileri yeniden girmeniz gerekebilir." },
            { "Details: {0}", "Ayrıntılar: {0}" },
            { "Reload", "Yeniden yükle" },
            { "Show log file", "Günlük dosyasını göster" },
            { "Quit", "Çık" },

            // downloads (Save As dialog: file-type filter, as in Windows' own dialogs)
            { "All files", "Tüm Dosyalar" },

            // window menu / tray menu / About
            { "supeRcrit (running)", "supeRcrit (çalışıyor)" },
            { "Open supeRcrit", "supeRcrit'i aç" },
            { "Check for updates\u2026", "Güncelleştirmeleri denetle\u2026" },
            { "Check for updates automatically", "Güncelleştirmeleri otomatik olarak denetle" },
            { "About supeRcrit", "supeRcrit hakkında" },
            { "Quit supeRcrit", "supeRcrit'ten çık" },
            { "not in use (the app opens in your web browser)", "kullanılmıyor (uygulama web tarayıcınızda açılır)" },
            { "supeRcrit {0}", "supeRcrit {0}" },
            { "Build: {0}\nProgram folder: {1}\nData folder: {2}\nWebView2 runtime: {3}",
              "Derleme: {0}\nProgram klasörü: {1}\nVeri klasörü: {2}\nWebView2 çalışma zamanı: {3}" },
            { "OK", "Tamam" },

            // update check
            { "This version of supeRcrit cannot check for updates.", "supeRcrit'in bu sürümü güncelleştirmeleri denetleyemez." },
            { "supeRcrit {0} is available. You are using version {1}.", "supeRcrit {0} sürümü kullanıma sunuldu. Kullandığınız sürüm: {1}." },
            { "Download", "İndir" },
            { "Not now", "Şimdi değil" },
            { "You are using the latest version of supeRcrit ({0}).", "supeRcrit'in en son sürümünü ({0}) kullanıyorsunuz." },
            { "supeRcrit could not check for updates. Please check the internet connection and try again later.",
              "supeRcrit güncelleştirmeleri denetleyemedi. Lütfen internet bağlantınızı kontrol edip daha sonra yeniden deneyin." },
            { "supeRcrit {0} is available.", "supeRcrit {0} sürümü kullanıma sunuldu." },
            { "Click here to open the download page.", "İndirme sayfasını açmak için buraya tıklayın." },

            // launching (loading page, splash, second launch, install-location checks)
            { "Starting supeRcrit\u2026", "supeRcrit başlatılıyor\u2026" },
            { "Starting supeRcrit\u2026 (loading the calculation engines)", "supeRcrit başlatılıyor\u2026 (hesaplama motorları yükleniyor)" },
            { "Still starting\u2026 The first start after installation can take a few minutes.",
              "Hâlâ başlatılıyor\u2026 Kurulumdan sonraki ilk başlatma birkaç dakika sürebilir." },
            { "supeRcrit is closing. Please try again in a few seconds.", "supeRcrit kapatılıyor. Lütfen birkaç saniye sonra yeniden deneyin." },
            { "supeRcrit is already running, but its window could not be brought to the front (it may have been started as administrator). Switch to it from the taskbar, or close it and start supeRcrit again.",
              "supeRcrit zaten çalışıyor, ancak penceresi öne getirilemedi (yönetici olarak başlatılmış olabilir). Görev çubuğundan pencereye geçin veya supeRcrit'i kapatıp yeniden başlatın." },
            { "The path of the Windows folder for temporary files contains a space, which the R calculation engine does not accept, and no folder without spaces could be created instead.\n\nTemporary folder: {0}\n\nPlease ask your IT department to set the TEMP and TMP environment variables to a folder without spaces, for example C:\\Temp.",
              "Windows'un geçici dosyalar klasörünün yolunda boşluk var; R hesaplama motoru bunu kabul etmiyor ve onun yerine boşluk içermeyen bir klasör oluşturulamadı.\n\nGeçici klasör: {0}\n\nLütfen BT departmanınızdan TEMP ve TMP ortam değişkenlerini boşluk içermeyen bir klasöre (örneğin C:\\Temp) ayarlamasını isteyin." },
            { "supeRcrit is running from inside the zip file. Please extract it first (right-click the zip file \u2192 Extract All\u2026), then open supeRcrit.exe in the extracted folder.",
              "supeRcrit, zip dosyasının içinden çalıştırılıyor. Lütfen önce dosyaları ayıklayın (zip dosyasına sağ tıklayın \u2192 Tümünü Ayıkla\u2026), ardından ayıklanan klasördeki supeRcrit.exe dosyasını açın." },
            { "The folder path is too long for supeRcrit. Move the supeRcrit folder to a shorter location, for example C:\\supeRcrit.",
              "Klasör yolu supeRcrit için çok uzun. supeRcrit klasörünü daha kısa bir konuma (örneğin C:\\supeRcrit) taşıyın." },
            { "Some of supeRcrit's files are missing, so the installation looks incomplete. Please install supeRcrit again (or extract the zip file again).",
              "supeRcrit'in bazı dosyaları eksik; kurulum tamamlanmamış görünüyor. Lütfen supeRcrit'i yeniden yükleyin (veya zip dosyasını yeniden ayıklayın)." },
            { "supeRcrit is running, but no web browser could be opened.\nOpen this address in your browser:\n\n{0}",
              "supeRcrit çalışıyor, ancak web tarayıcısı açılamadı.\nBu adresi tarayıcınızda açın:\n\n{0}" },

            // self-test
            { "A supeRcrit self-test is already running.", "Bir supeRcrit sistem testi zaten çalışıyor." },
            { "supeRcrit self-test", "supeRcrit sistem testi" },
            { "The self-test could not run:\n\n{0}", "Sistem testi çalıştırılamadı:\n\n{0}" },
            { "Running the self-test\u2026 (this can take a minute or two)", "Sistem testi çalışıyor\u2026 (bu işlem bir iki dakika sürebilir)" },
            { "All checks passed.", "Tüm kontroller başarılı." },
            { "Some checks FAILED.", "Bazı kontroller BAŞARISIZ oldu." },
            { "Log file:\n{0}", "Günlük dosyası:\n{0}" },
        };

        static readonly Dictionary<string, string> Russian = new Dictionary<string, string>(StringComparer.Ordinal)
        {
            // start-up / crash messages
            { "supeRcrit could not start:\n\n{0}\n\nLog file:\n{1}", "Не удалось запустить supeRcrit:\n\n{0}\n\nФайл журнала:\n{1}" },
            { "supeRcrit did not start (the R engine stopped unexpectedly).", "Не удалось запустить supeRcrit (процесс R неожиданно завершился)." },
            { "supeRcrit did not start in time.", "Истекло время ожидания запуска supeRcrit." },
            { "Last lines of the log:\n\n{0}\n\nFull log:\n{1}", "Последние строки журнала:\n\n{0}\n\nПолный журнал:\n{1}" },
            { "The supeRcrit engine stopped unexpectedly (exit code {0}). Unsaved work in the app window is lost. Please start supeRcrit again.",
              "Вычислительное ядро supeRcrit неожиданно остановилось (код завершения {0}). Несохранённые данные в окне приложения потеряны. Запустите supeRcrit заново." },
            { "The supeRcrit calculation engine has stopped. Please start supeRcrit again.",
              "Вычислительное ядро supeRcrit остановлено. Запустите supeRcrit заново." },
            { "(log unavailable)", "(журнал недоступен)" },

            // problems while the app runs (non-modal dialog with Reload / Show log file / Quit)
            { "The supeRcrit window stopped working. Reload it to continue; your inputs on this page may need to be entered again.",
              "Окно supeRcrit перестало работать. Чтобы продолжить, перезагрузите его; возможно, данные на этой странице придётся ввести заново." },
            { "supeRcrit ran into an error and the page lost its connection to the calculation engine. Your inputs on this page may need to be entered again.",
              "В supeRcrit произошла ошибка, и страница потеряла связь с вычислительным ядром. Возможно, данные на этой странице придётся ввести заново." },
            { "Details: {0}", "Подробности: {0}" },
            { "Reload", "Перезагрузить" },
            { "Show log file", "Показать файл журнала" },
            { "Quit", "Выйти" },

            // downloads (Save As dialog: file-type filter, as in Windows' own dialogs)
            { "All files", "Все файлы" },

            // window menu / tray menu / About
            { "supeRcrit (running)", "supeRcrit (работает)" },
            { "Open supeRcrit", "Открыть supeRcrit" },
            { "Check for updates\u2026", "Проверить наличие обновлений\u2026" },
            { "Check for updates automatically", "Автоматически проверять наличие обновлений" },
            { "About supeRcrit", "О программе supeRcrit" },
            { "Quit supeRcrit", "Выйти из supeRcrit" },
            { "not in use (the app opens in your web browser)", "не используется (приложение открывается в веб-браузере)" },
            { "supeRcrit {0}", "supeRcrit {0}" },
            { "Build: {0}\nProgram folder: {1}\nData folder: {2}\nWebView2 runtime: {3}",
              "Сборка: {0}\nПапка программы: {1}\nПапка данных: {2}\nСреда выполнения WebView2: {3}" },
            { "OK", "ОК" },

            // update check
            { "This version of supeRcrit cannot check for updates.", "Эта версия supeRcrit не поддерживает проверку обновлений." },
            { "supeRcrit {0} is available. You are using version {1}.", "Доступна версия supeRcrit {0}. У вас установлена версия {1}." },
            { "Download", "Скачать" },
            { "Not now", "Не сейчас" },
            { "You are using the latest version of supeRcrit ({0}).", "У вас установлена последняя версия supeRcrit ({0})." },
            { "supeRcrit could not check for updates. Please check the internet connection and try again later.",
              "Не удалось проверить наличие обновлений supeRcrit. Проверьте подключение к Интернету и повторите попытку позже." },
            { "supeRcrit {0} is available.", "Доступна версия supeRcrit {0}." },
            { "Click here to open the download page.", "Щёлкните здесь, чтобы открыть страницу загрузки." },

            // launching (loading page, splash, second launch, install-location checks)
            { "Starting supeRcrit\u2026", "Запуск supeRcrit\u2026" },
            { "Starting supeRcrit\u2026 (loading the calculation engines)", "Запуск supeRcrit\u2026 (загрузка вычислительных модулей)" },
            { "Still starting\u2026 The first start after installation can take a few minutes.",
              "Запуск продолжается\u2026 Первый запуск после установки может занять несколько минут." },
            { "supeRcrit is closing. Please try again in a few seconds.", "supeRcrit завершает работу. Повторите попытку через несколько секунд." },
            { "supeRcrit is already running, but its window could not be brought to the front (it may have been started as administrator). Switch to it from the taskbar, or close it and start supeRcrit again.",
              "supeRcrit уже запущен, но его окно не удалось вывести на передний план (возможно, программа запущена от имени администратора). Переключитесь на него через панель задач или закройте его и запустите supeRcrit снова." },
            { "The path of the Windows folder for temporary files contains a space, which the R calculation engine does not accept, and no folder without spaces could be created instead.\n\nTemporary folder: {0}\n\nPlease ask your IT department to set the TEMP and TMP environment variables to a folder without spaces, for example C:\\Temp.",
              "Путь к папке Windows для временных файлов содержит пробел, который вычислительное ядро R не допускает, а создать вместо неё папку без пробелов не удалось.\n\nПапка временных файлов: {0}\n\nПопросите ИТ-отдел указать в переменных среды TEMP и TMP папку без пробелов, например C:\\Temp." },
            { "supeRcrit is running from inside the zip file. Please extract it first (right-click the zip file \u2192 Extract All\u2026), then open supeRcrit.exe in the extracted folder.",
              "supeRcrit запущен прямо из ZIP-архива. Сначала извлеките файлы (щёлкните архив правой кнопкой мыши \u2192 «Извлечь все\u2026»), затем откройте supeRcrit.exe в папке с извлечёнными файлами." },
            { "The folder path is too long for supeRcrit. Move the supeRcrit folder to a shorter location, for example C:\\supeRcrit.",
              "Путь к папке слишком длинный для supeRcrit. Переместите папку supeRcrit в место с более коротким путём, например C:\\supeRcrit." },
            { "Some of supeRcrit's files are missing, so the installation looks incomplete. Please install supeRcrit again (or extract the zip file again).",
              "Некоторые файлы supeRcrit отсутствуют \u2014 похоже, установка не завершена. Установите supeRcrit заново (или повторно извлеките файлы из ZIP-архива)." },
            { "supeRcrit is running, but no web browser could be opened.\nOpen this address in your browser:\n\n{0}",
              "supeRcrit работает, но не удалось открыть веб-браузер.\nОткройте этот адрес в браузере:\n\n{0}" },

            // self-test
            { "A supeRcrit self-test is already running.", "Самодиагностика supeRcrit уже выполняется." },
            { "supeRcrit self-test", "supeRcrit \u2014 самодиагностика" },
            { "The self-test could not run:\n\n{0}", "Не удалось выполнить самодиагностику:\n\n{0}" },
            { "Running the self-test\u2026 (this can take a minute or two)", "Выполняется самодиагностика\u2026 (это может занять одну-две минуты)" },
            { "All checks passed.", "Все проверки пройдены успешно." },
            { "Some checks FAILED.", "Некоторые проверки НЕ ПРОЙДЕНЫ." },
            { "Log file:\n{0}", "Файл журнала:\n{0}" },
        };
    }
}
