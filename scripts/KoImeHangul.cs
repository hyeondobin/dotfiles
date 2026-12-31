using System;
using System.Collections.Generic;
using System.Drawing;
using System.Runtime.InteropServices;
using System.Threading;
using System.Windows.Forms;

static class Program {
    [StructLayout(LayoutKind.Sequential)]
    struct RECT { public int Left, Top, Right, Bottom; }

    [StructLayout(LayoutKind.Sequential)]
    struct GUITHREADINFO {
        public int cbSize;
        public int flags;
        public IntPtr hwndActive;
        public IntPtr hwndFocus;
        public IntPtr hwndCapture;
        public IntPtr hwndMenuOwner;
        public IntPtr hwndMoveSize;
        public IntPtr hwndCaret;
        public RECT rcCaret;
    }

    [DllImport("user32.dll")] static extern IntPtr GetForegroundWindow();
    [DllImport("user32.dll")] static extern uint GetWindowThreadProcessId(IntPtr hWnd, IntPtr ProcessId);
    [DllImport("user32.dll")] static extern bool GetGUIThreadInfo(uint idThread, ref GUITHREADINFO lpgui);
    [DllImport("user32.dll")] static extern IntPtr GetKeyboardLayout(uint idThread);
    [DllImport("user32.dll")] static extern IntPtr SendMessage(IntPtr hWnd, uint Msg, IntPtr wParam, IntPtr lParam);
    [DllImport("imm32.dll")] static extern IntPtr ImmGetDefaultIMEWnd(IntPtr hWnd);

    const int LANG_KOREAN = 0x0412;
    const uint WM_IME_CONTROL = 0x0283;
    const int IMC_SETCONVERSIONMODE = 0x0002;
    const int IMC_SETOPENSTATUS = 0x0006;

    /// <summary>Reads the foreground window, focused control, and active keyboard language ID.</summary>
    static bool GetState(out IntPtr fg, out IntPtr target, out int lang) {
        fg = GetForegroundWindow();
        target = IntPtr.Zero;
        lang = 0;
        if (fg == IntPtr.Zero) return false;

        var gui = new GUITHREADINFO();
        gui.cbSize = Marshal.SizeOf(typeof(GUITHREADINFO));
        target = (GetGUIThreadInfo(0, ref gui) && gui.hwndFocus != IntPtr.Zero) ? gui.hwndFocus : fg;

        uint tid = GetWindowThreadProcessId(target, IntPtr.Zero);
        if (tid == 0) return false;
        lang = GetKeyboardLayout(tid).ToInt32() & 0xFFFF;
        return true;
    }

    /// <summary>Opens the Korean IME in Hangul conversion mode for the target window.</summary>
    static void SetHangul(IntPtr target) {
        IntPtr ime = ImmGetDefaultIMEWnd(target);
        if (ime == IntPtr.Zero) return;
        SendMessage(ime, WM_IME_CONTROL, (IntPtr)IMC_SETOPENSTATUS, (IntPtr)1);
        SendMessage(ime, WM_IME_CONTROL, (IntPtr)IMC_SETCONVERSIONMODE, (IntPtr)1);
    }

    [STAThread]
    static void Main() {
        bool createdNew;
        using (var mutex = new Mutex(true, "Local\\KoImeAutoHangulWatcher", out createdNew)) {
            if (!createdNew) return;

            Application.EnableVisualStyles();
            Application.SetCompatibleTextRenderingDefault(false);

            var menu = new ContextMenuStrip();
            menu.Items.Add("Exit", null, (s, e) => Application.Exit());

            var tray = new NotifyIcon {
                Icon = SystemIcons.Application,
                Text = "Korean IME Auto-Hangul",
                ContextMenuStrip = menu,
                Visible = true
            };

            var map = new Dictionary<IntPtr, int>();
            var timer = new System.Windows.Forms.Timer { Interval = 120 };
            timer.Tick += (s, e) => {
                IntPtr fg, target;
                int lang;
                if (!GetState(out fg, out target, out lang) || lang == 0) return;

                int prev;
                if (map.TryGetValue(fg, out prev) && prev != lang) {
                    if (prev != LANG_KOREAN && lang == LANG_KOREAN) {
                        // Allow Windows TSF to finish initializing the Korean IME before switching mode.
                        timer.Stop();
                        Thread.Sleep(120);
                        if (GetState(out fg, out target, out lang) && lang == LANG_KOREAN) {
                            SetHangul(target);
                        }
                        timer.Start();
                    }
                }
                if (map.Count > 500) map.Clear();
                map[fg] = lang;
            };
            timer.Start();

            Application.ApplicationExit += (s, e) => {
                timer.Stop();
                tray.Visible = false;
                tray.Dispose();
            };

            Application.Run();
        }
    }
}
