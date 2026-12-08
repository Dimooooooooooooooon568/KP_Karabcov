#ifndef NOMINMAX
#define NOMINMAX
#endif
#ifndef UNICODE
#define UNICODE
#endif
#ifndef _UNICODE
#define _UNICODE
#endif
#define _CRT_SECURE_NO_WARNINGS
#include <windows.h>
#include <algorithm>
#include <atomic>
#include <chrono>
#include <cmath>
#include <deque>
#include <fstream>
#include <mutex>
#include <random>
#include <sstream>
#include <string>
#include <thread>
#include <vector>
using std::min;
using std::max;
#include <gdiplus.h>
#include <winhttp.h>
#include <shellapi.h>

#ifdef _MSC_VER
#pragma comment(lib, "gdiplus.lib")
#pragma comment(lib, "user32.lib")
#pragma comment(lib, "gdi32.lib")
#pragma comment(lib, "winhttp.lib")
#pragma comment(lib, "shell32.lib")
#pragma comment(linker, "/SUBSYSTEM:WINDOWS")
#endif

using namespace Gdiplus;

// ---------------------------------------------------------------------------
// Модель даних і пороги
// ---------------------------------------------------------------------------
enum class Lvl { NA, OK, WARNING, CRITICAL };

// Індекси параметрів: 0 CPU load, 1 CPU temp, 2 Board temp, 3 Memory, 4..6 напруги
static const double GAUGE_MAX[4] = { 100, 110, 90, 100 };
static const double NOMINAL[3] = { 12.0, 5.0, 3.3 };

// Пороги, які користувач може змінювати (вікно налаштувань, файл hwmonitor.ini)
struct Thr { double warn[4], crit[4], vw, vc; };      // vw/vc - допустиме відхилення напруги (частка)
static Thr g_thr = { { 80, 75, 55, 80 },{ 95, 90, 70, 92 }, 0.05, 0.10 };
static std::mutex g_thMx;
static Thr defaultThr() { return Thr{ { 80, 75, 55, 80 },{ 95, 90, 70, 92 }, 0.05, 0.10 }; }
static Thr getThr() { std::lock_guard<std::mutex> lk(g_thMx); return g_thr; }
static void setThr(const Thr& t) { std::lock_guard<std::mutex> lk(g_thMx); g_thr = t; }

static const wchar_t* NAME_T[7] = {
    L"Завантаження ЦП", L"Температура ЦП", L"Температура плати", L"Завантаження пам'яті",
    L"Напруга +12 В", L"Напруга +5 В", L"Напруга +3.3 В" };
static const wchar_t* UNIT_T[7] = { L"%", L"°C", L"°C", L"%", L"В", L"В", L"В" };

static Lvl evalHigh(double v, double w, double c) {
    return v >= c ? Lvl::CRITICAL : (v >= w ? Lvl::WARNING : Lvl::OK);
}
static Lvl evalVolt(double v, double nom, double vw, double vc) {
    double d = std::fabs(v - nom) / nom;
    return d >= vc ? Lvl::CRITICAL : (d >= vw ? Lvl::WARNING : Lvl::OK);
}

struct Alert { std::wstring time, text; Lvl sev; };

struct AppState {
    double val[7];
    Lvl    st[7];
    Lvl    overall = Lvl::NA;
    std::wstring clock = L"--:--:--";
    std::deque<double> hLoad, hMem, hTemp;      // історія для графіка (-1 = немає даних)
    std::vector<Alert> alerts;                  // найновіші першими
    AppState() { for (int i = 0; i < 7; ++i) { val[i] = -1; st[i] = Lvl::NA; } }
};

static std::mutex        g_mx;
static AppState          g_state;
static std::atomic<bool> g_run{ true };
static std::atomic<bool> g_sim{ true };
static HWND              g_hwnd = nullptr;
static float             g_scale = 1.0f;
static RectF             g_toggleRect, g_clearRect, g_heatRect;   // області для кліків (логічні координати)
static std::atomic<int>  g_heatReq{ 0 };                  // запити на підвищення температури (симуляція)

static std::wstring num(double v, int p) {
    std::wostringstream o; o.setf(std::ios::fixed); o.precision(p); o << v; return o.str();
}
static std::string toUtf8(const std::wstring& w) {
    if (w.empty()) return {};
    int n = WideCharToMultiByte(CP_UTF8, 0, w.c_str(), (int)w.size(), nullptr, 0, nullptr, nullptr);
    std::string s(n, 0);
    WideCharToMultiByte(CP_UTF8, 0, w.c_str(), (int)w.size(), &s[0], n, nullptr, nullptr);
    return s;
}

static std::wstring fmtT(double v) { std::wostringstream o; o << v; return o.str(); }
static std::wstring iniPath() {
    wchar_t p[MAX_PATH]; GetModuleFileNameW(nullptr, p, MAX_PATH);
    std::wstring s = p; size_t k = s.find_last_of(L"\\/");
    return s.substr(0, k + 1) + L"hwmonitor.ini";
}
static void saveThr(const Thr& t) {
    std::wstring f = iniPath();
    for (int i = 0; i < 4; ++i) {
        WritePrivateProfileStringW(L"Thresholds", (L"Warn" + std::to_wstring(i)).c_str(), fmtT(t.warn[i]).c_str(), f.c_str());
        WritePrivateProfileStringW(L"Thresholds", (L"Crit" + std::to_wstring(i)).c_str(), fmtT(t.crit[i]).c_str(), f.c_str());
    }
    WritePrivateProfileStringW(L"Thresholds", L"VoltWarn", fmtT(t.vw).c_str(), f.c_str());
    WritePrivateProfileStringW(L"Thresholds", L"VoltCrit", fmtT(t.vc).c_str(), f.c_str());
}
static bool readIni(const std::wstring& f, const std::wstring& key, double& v) {
    wchar_t b[64] = { 0 };
    GetPrivateProfileStringW(L"Thresholds", key.c_str(), L"", b, 64, f.c_str());
    if (!b[0]) return false;
    wchar_t* e = nullptr; double x = wcstod(b, &e);
    if (e == b || *e) return false;
    v = x; return true;
}
static void loadThr() {
    Thr t = defaultThr(); std::wstring f = iniPath();
    for (int i = 0; i < 4; ++i) {
        double w, c;
        if (readIni(f, L"Warn" + std::to_wstring(i), w) && readIni(f, L"Crit" + std::to_wstring(i), c) && w > 0 && c > w) {
            t.warn[i] = w; t.crit[i] = c;
        }
    }
    double vw, vc;
    if (readIni(f, L"VoltWarn", vw) && readIni(f, L"VoltCrit", vc) && vw > 0 && vc > vw && vc < 0.5) { t.vw = vw; t.vc = vc; }
    setThr(t);
}

// ---------------------------------------------------------------------------
// Джерела даних: реальні датчики Windows та симуляція
// ---------------------------------------------------------------------------
static std::string runHidden(const std::wstring& cmdline) {
    SECURITY_ATTRIBUTES sa{ sizeof(sa), nullptr, TRUE };
    HANDLE rd = nullptr, wr = nullptr;
    if (!CreatePipe(&rd, &wr, &sa, 0)) return {};
    SetHandleInformation(rd, HANDLE_FLAG_INHERIT, 0);
    HANDLE nul = CreateFileW(L"NUL", GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE, &sa,
        OPEN_EXISTING, 0, nullptr);
    STARTUPINFOW si{}; si.cb = sizeof(si);
    si.dwFlags = STARTF_USESTDHANDLES | STARTF_USESHOWWINDOW;
    si.wShowWindow = SW_HIDE; si.hStdOutput = wr; si.hStdError = wr; si.hStdInput = nul;
    PROCESS_INFORMATION pi{};
    std::wstring c = cmdline;
    BOOL ok = CreateProcessW(nullptr, &c[0], nullptr, nullptr, TRUE, CREATE_NO_WINDOW,
        nullptr, nullptr, &si, &pi);
    CloseHandle(wr);
    std::string out;
    if (ok) {
        char buf[256]; DWORD n = 0;
        while (ReadFile(rd, buf, sizeof(buf), &n, nullptr) && n) out.append(buf, n);
        WaitForSingleObject(pi.hProcess, 3000);
        CloseHandle(pi.hProcess); CloseHandle(pi.hThread);
    }
    CloseHandle(rd);
    if (nul != INVALID_HANDLE_VALUE) CloseHandle(nul);
    return out;
}

// --- Мінімальний HTTP-клієнт (WinHTTP) і JSON-парсер для веб-сервера LibreHardwareMonitor ---
static std::string httpGet(const wchar_t* host, int port, const wchar_t* path) {
    std::string out;
    HINTERNET ses = WinHttpOpen(L"HWMonitor/1.0", WINHTTP_ACCESS_TYPE_NO_PROXY, nullptr, nullptr, 0);
    if (!ses) return out;
    WinHttpSetTimeouts(ses, 800, 800, 1500, 2500);
    if (HINTERNET con = WinHttpConnect(ses, host, (INTERNET_PORT)port, 0)) {
        if (HINTERNET req = WinHttpOpenRequest(con, L"GET", path, nullptr, WINHTTP_NO_REFERER,
            WINHTTP_DEFAULT_ACCEPT_TYPES, 0)) {
            if (WinHttpSendRequest(req, nullptr, 0, nullptr, 0, 0, 0) && WinHttpReceiveResponse(req, nullptr)) {
                for (;;) {
                    DWORD avail = 0;
                    if (!WinHttpQueryDataAvailable(req, &avail) || !avail) break;
                    std::string b(avail, '\0'); DWORD rd = 0;
                    if (!WinHttpReadData(req, &b[0], avail, &rd) || !rd) break;
                    out.append(b.data(), rd);
                }
            }
            WinHttpCloseHandle(req);
        }
        WinHttpCloseHandle(con);
    }
    WinHttpCloseHandle(ses);
    return out;
}

struct JNode { std::string text, value; std::vector<JNode> kids; };

static void jws(const std::string& s, size_t& i) { while (i < s.size() && isspace((unsigned char)s[i])) ++i; }
static std::string jstr(const std::string& s, size_t& i) {      // i вказує на відкриваючу лапку
    std::string o; ++i;
    while (i < s.size() && s[i] != '"') {
        if (s[i] == '\\' && i + 1 < s.size()) {
            ++i;
            if (s[i] == 'u') { i += 4; o += '?'; }
            else if (s[i] == 'n') o += '\n'; else o += s[i];
        }
        else o += s[i];
        ++i;
    }
    ++i;
    return o;
}
static bool jnode(const std::string& s, size_t& i, JNode& n) {
    jws(s, i);
    if (i >= s.size() || s[i] != '{') return false;
    ++i;
    while (i < s.size()) {
        jws(s, i);
        if (i >= s.size()) return false;
        if (s[i] == '}') { ++i; return true; }
        if (s[i] == ',') { ++i; continue; }
        if (s[i] != '"') return false;
        std::string key = jstr(s, i);
        jws(s, i);
        if (i >= s.size() || s[i] != ':') return false;
        ++i; jws(s, i);
        if (i >= s.size()) return false;
        if (key == "Children" && s[i] == '[') {
            ++i;
            while (i < s.size()) {
                jws(s, i);
                if (i >= s.size()) return false;
                if (s[i] == ']') { ++i; break; }
                if (s[i] == ',') { ++i; continue; }
                JNode c;
                if (!jnode(s, i, c)) return false;
                n.kids.push_back(std::move(c));
            }
        }
        else if (s[i] == '"') {
            std::string v = jstr(s, i);
            if (key == "Text") n.text = v; else if (key == "Value") n.value = v;
        }
        else {
            while (i < s.size() && s[i] != ',' && s[i] != '}') ++i;
        }
    }
    return false;
}
// "37,0 °C" -> 37.0
static bool leadingNumber(const std::string& s, double& out) {
    std::string t;
    for (char c : s) {
        if (isdigit((unsigned char)c) || c == '-' || c == '.') t += c;
        else if (c == ',') t += '.';
        else if (c == ' ' && t.empty()) continue;
        else break;
    }
    if (t.empty()) return false;
    try { out = std::stod(t); return true; }
    catch (...) { return false; }
}

class RealProvider {
    ULONGLONG pIdle = 0, pKernel = 0, pUser = 0;
    static ULONGLONG ft(const FILETIME& f) {
        return (static_cast<ULONGLONG>(f.dwHighDateTime) << 32) | f.dwLowDateTime;
    }
    static std::string lower(std::string s) {
        for (auto& c : s) c = (char)tolower((unsigned char)c);
        return s;
    }
    static bool starts(const std::string& s, const char* p) { return s.rfind(p, 0) == 0; }
    static bool has(const std::string& s, const char* p) { return s.find(p) != std::string::npos; }

    struct Acc { double cpuPkg = -1, cpuMax = -1, boardVal = -1; int boardPrio = 0; };

    // Класифікація одного датчика (спільна для веб-сервера та WMI)
    void consume(Acc& a, const std::string& type, const std::string& name, bool isCpu, bool boardHw, double v) {
        if (type == "Temperature") {
            if (v <= 0 || v >= 150) return;
            if (isCpu) {
                if (has(name, "package") || has(name, "tctl") || has(name, "tdie")) a.cpuPkg = v;
                else a.cpuMax = std::max(a.cpuMax, v);
            }
            else if (boardHw) {
                int prio = (has(name, "motherboard") || has(name, "system") || has(name, "board") || has(name, "mb")) ? 2
                    : (!has(name, "cpu") && !has(name, "core") ? 1 : 0);
                if (prio > a.boardPrio) { a.boardPrio = prio; a.boardVal = v; }
            }
        }
        else if (type == "Voltage" && boardHw) {
            int idx = -1;
            if (has(name, "12v")) idx = 0;
            else if (has(name, "5v") && !has(name, "sb")) idx = 1;
            else if (has(name, "3.3") || has(name, "3vcc") || has(name, "avcc")) idx = 2;
            if (idx >= 0 && std::fabs(v - NOMINAL[idx]) / NOMINAL[idx] < 0.25 && volts[idx] < 0) volts[idx] = v;
        }
    }
    void finish(const Acc& a) { temp = a.cpuPkg > 0 ? a.cpuPkg : a.cpuMax; board = a.boardVal; }

    // --- Веб-сервер LibreHardwareMonitor: дерево JSON (апаратура -> категорія -> датчик) ---
    void walk(const JNode& n, const std::string& hw, const std::string& cat, Acc& a, bool& any) {
        for (const JNode& k : n.kids) {
            if (!k.kids.empty()) {
                if (k.text == "Temperatures" || k.text == "Voltages") walk(k, hw, k.text, a, any);
                else walk(k, lower(k.text), "", a, any);
            }
            else if (!cat.empty()) {
                double v;
                if (!leadingNumber(k.value, v)) continue;
                any = true;
                bool isCpu = has(hw, "intel core") || has(hw, "ryzen") || has(hw, "core i") || has(hw, "xeon") ||
                    has(hw, "athlon") || has(hw, "pentium") || has(hw, "celeron") || has(hw, "threadripper");
                bool boardHw = has(hw, "nuvoton") || has(hw, "nct") || has(hw, "it8") || has(hw, "w836") ||
                    has(hw, "fintek") || has(hw, "f71") || has(hw, "embedded");
                consume(a, cat == "Temperatures" ? "Temperature" : "Voltage", lower(k.text), isCpu, boardHw, v);
            }
        }
    }
    bool readWeb() {
        std::string js = httpGet(L"127.0.0.1", 8085, L"/data.json");
        if (js.empty()) return false;
        JNode root; size_t i = 0;
        if (!jnode(js, i, root)) return false;
        Acc a; bool any = false;
        walk(root, "", "", a, any);
        if (!any) return false;
        finish(a);
        return true;
    }

    // --- WMI (запасний варіант) ---
    void parseWmi(const std::string& out) {
        const size_t np = std::string::npos;
        Acc a;
        std::istringstream is(out); std::string line;
        while (std::getline(is, line)) {
            if (!line.empty() && line.back() == '\r') line.pop_back();
            size_t p1 = line.find('|'); if (p1 == np) continue;
            size_t p2 = line.find('|', p1 + 1); if (p2 == np) continue;
            size_t p3 = line.find('|', p2 + 1); if (p3 == np) continue;
            std::string type = line.substr(0, p1);
            std::string name = lower(line.substr(p1 + 1, p2 - p1 - 1));
            std::string id = lower(line.substr(p2 + 1, p3 - p2 - 1));
            std::string vs = line.substr(p3 + 1);
            double v; if (!leadingNumber(vs, v)) continue;
            lhm = true;
            bool isCpu = starts(id, "/intelcpu/") || starts(id, "/amdcpu/");
            bool boardHw = starts(id, "/lpc/") || starts(id, "/motherboard");
            consume(a, type, name, isCpu, boardHw, v);
        }
        finish(a);
    }
public:
    double temp = -1, board = -1, volts[3] = { -1, -1, -1 };
    bool lhm = false, probed = false, fast = false;

    double cpuLoad() {
        FILETIME i, k, u;
        if (!GetSystemTimes(&i, &k, &u)) return -1;
        ULONGLONG I = ft(i), K = ft(k), U = ft(u);
        double res = -1;
        if (pKernel) {
            ULONGLONG dI = I - pIdle, dT = (K - pKernel) + (U - pUser);
            if (dT) res = 100.0 * (double)(dT - dI) / (double)dT;
        }
        pIdle = I; pKernel = K; pUser = U;
        return res;
    }
    double memLoad() {
        MEMORYSTATUSEX m{}; m.dwLength = sizeof(m);
        return GlobalMemoryStatusEx(&m) ? (double)m.dwMemoryLoad : -1;
    }
    // Порядок: веб-сервер LibreHardwareMonitor -> WMI -> термозона ACPI (як температура плати)
    void refreshSensors() {
        temp = -1; board = -1; for (double& v : volts) v = -1;
        lhm = readWeb(); fast = lhm;
        if (!lhm) {
            std::string out = runHidden(LR"PS(powershell -NoProfile -NonInteractive -ExecutionPolicy Bypass -Command "foreach($n in 'root/LibreHardwareMonitor','root/OpenHardwareMonitor'){$s=Get-CimInstance -Namespace $n -ClassName Sensor -ErrorAction SilentlyContinue; if($s){$s | Where-Object {$_.SensorType -eq 'Temperature' -or $_.SensorType -eq 'Voltage'} | ForEach-Object {$_.SensorType+'|'+$_.Name+'|'+$_.Identifier+'|'+$_.Value}; break}}")PS");
            parseWmi(out);
        }
        if (board < 0) {
            std::string r = runHidden(LR"PS(powershell -NoProfile -NonInteractive -ExecutionPolicy Bypass -Command "$t=(Get-CimInstance -ClassName Win32_PerfFormattedData_Counters_ThermalZoneInformation -ErrorAction SilentlyContinue | Select-Object -First 1).Temperature; if(-not $t){$k=(Get-CimInstance -Namespace root/wmi -ClassName MSAcpi_ThermalZoneTemperature -ErrorAction SilentlyContinue | Select-Object -First 1).CurrentTemperature; if($k){$t=$k/10}}; if($t){[math]::Round($t-273.15,1)}")PS");
            std::replace(r.begin(), r.end(), ',', '.');
            try { double t = std::stod(r); if (t > 0 && t < 150) board = t; }
            catch (...) {}
        }
        probed = true;
    }
};

class SimProvider {
    std::mt19937 rng{ std::random_device{}() };
    int tick = 0, stress = 0, sag = 0;
    double boost = 0;                               // «ручний» нагрів, поступово спадає
    double rnd(double a) { std::uniform_real_distribution<double> d(-a, a); return d(rng); }
public:
    double load = 30, ct = 48, bt = 42, mem = 58, v[3] = { 12.0, 5.0, 3.3 };
    void heat(int n) { boost += 10.0 * n; ct += 5.0 * n; bt += 3.0 * n; }
    void step() {
        ++tick;
        if (tick % 30 == 0) stress = 7;             // фаза «стрес-тесту»
        if (tick % 47 == 0) sag = 3;                // просадка напруги
        double targetLoad = stress > 0 ? 97 : 35;
        double targetBoard = stress > 0 ? 62 : 42;
        double targetMem = stress > 0 ? 95 : 58;
        if (stress > 0) --stress;
        load = std::clamp(load + (targetLoad - load) * 0.45 + rnd(5), 3.0, 100.0);
        ct = std::clamp(ct + ((38 + load * 0.57 + boost) - ct) * 0.30 + rnd(0.8), 30.0, 105.0);
        bt = std::clamp(bt + ((targetBoard + boost * 0.5) - bt) * 0.20 + rnd(0.6), 30.0, 85.0);
        boost *= 0.95; if (boost < 0.5) boost = 0;
        mem = std::clamp(mem + (targetMem - mem) * 0.25 + rnd(1.5), 20.0, 99.0);
        v[0] = 12.0 + rnd(0.08);
        if (sag == 3) v[0] = 10.7; else if (sag == 2) v[0] = 11.1; else if (sag == 1) v[0] = 11.6;
        if (sag > 0) --sag;
        v[1] = 5.0 + rnd(0.05);
        v[2] = 3.3 + rnd(0.03);
    }
};

// ---------------------------------------------------------------------------
// Потік опитування датчиків (1 раз на секунду)
// ---------------------------------------------------------------------------
static void pushHist(std::deque<double>& d, double v) {
    d.push_back(v); if (d.size() > 3600) d.pop_front();
}

static void worker() {
    SimProvider sim; RealProvider real;
    Lvl prev[7]; for (auto& p : prev) p = Lvl::NA;
    Lvl prevOverall = Lvl::NA;
    bool lastSim = g_sim; int realTick = 0; bool lhmNoted = false;

    bool csvNew = GetFileAttributesW(L"monitor_log.csv") == INVALID_FILE_ATTRIBUTES;
    std::ofstream csv("monitor_log.csv", std::ios::app), alog("alerts.log", std::ios::app);
    if (csvNew && csv) csv << "time,cpu_load,cpu_temp,board_temp,mem_load,v12,v5,v3_3\n";

    while (g_run) {
        bool useSim = g_sim;
        std::vector<Alert> fresh;
        SYSTEMTIME t; GetLocalTime(&t);
        wchar_t clk[16], date[32];
        wsprintfW(clk, L"%02d:%02d:%02d", t.wHour, t.wMinute, t.wSecond);
        wsprintfW(date, L"%04d-%02d-%02d ", t.wYear, t.wMonth, t.wDay);

        if (useSim != lastSim) {
            for (auto& p : prev) p = Lvl::NA;
            lastSim = useSim; realTick = 0; lhmNoted = false;
            fresh.push_back({ clk, useSim ? L"Режим змінено: симуляція (демо)"
                                         : L"Режим змінено: реальні датчики системи", Lvl::NA });
        }

        double val[7]; for (double& x : val) x = -1;
        int heatN = g_heatReq.exchange(0);
        if (useSim && heatN > 0) {
            sim.heat(heatN);
            fresh.push_back({ clk, L"Симуляція: температуру підвищено вручну", Lvl::NA });
        }
        if (useSim) {
            sim.step();
            val[0] = sim.load; val[1] = sim.ct; val[2] = sim.bt; val[3] = sim.mem;
            for (int i = 0; i < 3; ++i) val[4 + i] = sim.v[i];
        }
        else {
            val[0] = real.cpuLoad();
            bool doRefresh = real.fast || (realTick % 4 == 0);
            ++realTick;
            if (doRefresh) real.refreshSensors();
            val[1] = real.temp; val[2] = real.board;
            val[3] = real.memLoad();
            for (int i = 0; i < 3; ++i) val[4 + i] = real.volts[i];
            if (real.probed && !lhmNoted) {
                lhmNoted = true;
                fresh.push_back({ clk, real.lhm ? L"Знайдено LibreHardwareMonitor: підключено датчики ЦП, плати та напруги"
                                               : L"Датчики не знайдено: у LibreHardwareMonitor (від адміністратора) увімкніть Options → Remote Web Server → Run",
                                 Lvl::NA });
            }
        }

        Lvl st[7];
        Thr th = getThr();
        for (int i = 0; i < 4; ++i) st[i] = val[i] >= 0 ? evalHigh(val[i], th.warn[i], th.crit[i]) : Lvl::NA;
        for (int i = 4; i < 7; ++i) st[i] = val[i] > 0 ? evalVolt(val[i], NOMINAL[i - 4], th.vw, th.vc) : Lvl::NA;

        Lvl overall = Lvl::NA;
        for (Lvl s : st) overall = std::max(overall, s);

        for (int i = 0; i < 7; ++i) {
            if (st[i] != prev[i]) {
                std::wstring v = num(val[i], i >= 4 ? 2 : 1) + L" " + UNIT_T[i];
                if (st[i] == Lvl::CRITICAL)
                    fresh.push_back({ clk, std::wstring(NAME_T[i]) + L": " + v + L" — критичне значення!", Lvl::CRITICAL });
                else if (st[i] == Lvl::WARNING)
                    fresh.push_back({ clk, std::wstring(NAME_T[i]) + L": " + v + L" — перевищено попереджувальний поріг", Lvl::WARNING });
                else if (st[i] == Lvl::OK && (prev[i] == Lvl::WARNING || prev[i] == Lvl::CRITICAL))
                    fresh.push_back({ clk, std::wstring(NAME_T[i]) + L": " + v + L" — повернулось у норму", Lvl::OK });
                prev[i] = st[i];
            }
        }

        {
            std::lock_guard<std::mutex> lk(g_mx);
            for (int i = 0; i < 7; ++i) { g_state.val[i] = val[i]; g_state.st[i] = st[i]; }
            g_state.overall = overall;
            g_state.clock = clk;
            pushHist(g_state.hLoad, val[0]);
            pushHist(g_state.hMem, val[3]);
            pushHist(g_state.hTemp, val[1]);
            for (auto it = fresh.begin(); it != fresh.end(); ++it)
                g_state.alerts.insert(g_state.alerts.begin(), *it);
            if (g_state.alerts.size() > 100) g_state.alerts.resize(100);
        }

        // Журнали у файли
        if (csv) {
            csv << toUtf8(std::wstring(date) + clk);
            for (int i = 0; i < 7; ++i) {
                csv << ",";
                if ((i < 4 && val[i] >= 0) || (i >= 4 && val[i] > 0)) csv << toUtf8(num(val[i], 2));
            }
            csv << "\n"; csv.flush();
        }
        if (alog)
            for (auto& a : fresh)
                if (a.sev != Lvl::NA) { alog << toUtf8(std::wstring(date) + a.time + L"  " + a.text) << "\n"; alog.flush(); }

        if (g_hwnd) {
            PostMessageW(g_hwnd, WM_APP + 1, 0, 0);
            if (overall == Lvl::CRITICAL && prevOverall != Lvl::CRITICAL) {
                MessageBeep(MB_ICONEXCLAMATION);
                PostMessageW(g_hwnd, WM_APP + 2, 0, 0);
            }
        }
        prevOverall = overall;
        for (int i = 0; i < 10 && g_run; ++i) Sleep(100);
    }
}

// ---------------------------------------------------------------------------
// Малювання (GDI+)
// ---------------------------------------------------------------------------
static FontFamily* g_fam = nullptr;
static const Color BG(255, 15, 23, 42), CARD(255, 30, 41, 59), BORDER(255, 51, 65, 85),
TXT(255, 241, 245, 249), MUTED(255, 148, 163, 184), ACCENT(255, 56, 189, 248);

static Color lvlColor(Lvl s, int a = 255) {
    switch (s) {
    case Lvl::OK:       return Color(a, 34, 197, 94);
    case Lvl::WARNING:  return Color(a, 245, 158, 11);
    case Lvl::CRITICAL: return Color(a, 239, 68, 68);
    default:            return Color(a, 100, 116, 139);
    }
}
static const wchar_t* lvlText(Lvl s) {
    switch (s) {
    case Lvl::OK:       return L"У нормі";
    case Lvl::WARNING:  return L"Попередження";
    case Lvl::CRITICAL: return L"КРИТИЧНО";
    default:            return L"Немає даних";
    }
}

static void drawText(Graphics& g, const std::wstring& s, float size, bool bold, Color col, RectF r,
    StringAlignment h = StringAlignmentNear, StringAlignment v = StringAlignmentNear) {
    Font f(g_fam, size, bold ? FontStyleBold : FontStyleRegular, UnitPixel);
    SolidBrush b(col);
    StringFormat sf;
    sf.SetAlignment(h); sf.SetLineAlignment(v);
    sf.SetFormatFlags(StringFormatFlagsNoWrap);
    sf.SetTrimming(StringTrimmingEllipsisCharacter);
    g.DrawString(s.c_str(), -1, &f, r, &sf, &b);
}

static void rrPath(GraphicsPath& p, RectF r, float rad) {
    float d = rad * 2;
    p.AddArc(r.X, r.Y, d, d, 180, 90);
    p.AddArc(r.GetRight() - d, r.Y, d, d, 270, 90);
    p.AddArc(r.GetRight() - d, r.GetBottom() - d, d, d, 0, 90);
    p.AddArc(r.X, r.GetBottom() - d, d, d, 90, 90);
    p.CloseFigure();
}
static void fillRR(Graphics& g, RectF r, float rad, Color fill, const Color* border = nullptr) {
    GraphicsPath p; rrPath(p, r, rad);
    SolidBrush b(fill); g.FillPath(&b, &p);
    if (border) { Pen pen(*border, 1.0f); g.DrawPath(&pen, &p); }
}

static void drawGauge(Graphics& g, RectF r, const std::wstring& title, double val, double vmax,
    const wchar_t* unit, Lvl st, double warn, double crit, int dec, const wchar_t* naHint) {
    fillRR(g, r, 14, CARD, &BORDER);
    drawText(g, title, 14, true, MUTED, RectF(r.X + 16, r.Y + 12, r.Width - 32, 20));

    // розмір індикатора залежить від розміру картки
    float rad = std::max(40.0f, std::min(r.Width / 2 - 30, r.Height * 0.29f));
    float k = std::clamp(rad / 66.0f, 0.8f, 1.5f);
    float cx = r.X + r.Width / 2, cy = r.Y + r.Height * 0.487f;
    RectF arc(cx - rad, cy - rad, rad * 2, rad * 2);
    Pen track(Color(255, 51, 65, 85), 14 * k);
    track.SetStartCap(LineCapRound); track.SetEndCap(LineCapRound);
    g.DrawArc(&track, arc, 135.0f, 270.0f);

    bool valid = st != Lvl::NA;
    RectF vr(cx - 70 * k, cy - 30 * k, 140 * k, 44 * k);
    if (valid) {
        float frac = (float)std::clamp(val / vmax, 0.0, 1.0);
        if (frac > 0.01f) {
            Pen p(lvlColor(st), 14 * k);
            p.SetStartCap(LineCapRound); p.SetEndCap(LineCapRound);
            g.DrawArc(&p, arc, 135.0f, 270.0f * frac);
        }
        drawText(g, num(val, dec), 34 * k, true, TXT, vr, StringAlignmentCenter, StringAlignmentCenter);
        drawText(g, unit, 14 * std::min(k, 1.2f), false, MUTED, RectF(cx - 50, cy + 12 * k, 100, 20), StringAlignmentCenter);
    }
    else {
        drawText(g, L"—", 34 * k, true, MUTED, vr, StringAlignmentCenter, StringAlignmentCenter);
        drawText(g, naHint, 11 * std::min(k, 1.2f), false, MUTED, RectF(cx - 60, cy + 12 * k, 120, 20), StringAlignmentCenter);
    }
    // позначки порогів на шкалі
    Pen tick(Color(255, 148, 163, 184), 2.0f);
    for (double t : {warn, crit}) {
        if (t <= 0 || t >= vmax) continue;
        double ang = (135.0 + 270.0 * t / vmax) * 3.14159265358979 / 180.0;
        float c = (float)std::cos(ang), sn = (float)std::sin(ang);
        g.DrawLine(&tick, cx + c * (rad + 11 * k), cy + sn * (rad + 11 * k), cx + c * (rad + 17 * k), cy + sn * (rad + 17 * k));
    }
    drawText(g, lvlText(st), 15, true, lvlColor(st), RectF(r.X, r.GetBottom() - 54, r.Width, 22), StringAlignmentCenter);
    drawText(g, L"Пороги: " + fmtT(warn) + L" / " + fmtT(crit) + L" " + unit, 12, false, MUTED,
        RectF(r.X, r.GetBottom() - 30, r.Width, 18), StringAlignmentCenter);
}

static void drawVoltages(Graphics& g, RectF r, const AppState& s, const Thr& th) {
    fillRR(g, r, 14, CARD, &BORDER);
    drawText(g, L"Напруга живлення (блок живлення)", 15, true, TXT, RectF(r.X + 20, r.Y + 14, r.Width - 40, 22));
    static const wchar_t* labels[3] = { L"+12 В", L"+5 В", L"+3.3 В" };
    float x0 = r.X + 110, x1 = r.GetRight() - 130, w = x1 - x0;
    double R = th.vc * 1.5;                                   // шкала: ±1.5 від критичного відхилення
    auto xd = [&](double d) { return x0 + (float)((d + R) / (2 * R)) * w; };
    float sp = std::clamp((r.Height - 116) / 2, 36.0f, 64.0f);
    for (int k = 0; k < 3; ++k) {
        float ry = r.Y + 52 + k * sp;
        double v = s.val[4 + k]; Lvl st = s.st[4 + k];
        drawText(g, labels[k], 16, true, MUTED, RectF(r.X + 20, ry, 80, 28), StringAlignmentNear, StringAlignmentCenter);
        float by = ry + 9, bh = 10;
        struct Z { double a, b; Lvl l; } zones[5] = {
            { -R, -th.vc, Lvl::CRITICAL },{ -th.vc, -th.vw, Lvl::WARNING },{ -th.vw, th.vw, Lvl::OK },
            { th.vw, th.vc, Lvl::WARNING },{ th.vc, R, Lvl::CRITICAL } };
        for (auto& z : zones) {
            SolidBrush b(st == Lvl::NA ? Color(70, 100, 116, 139) : lvlColor(z.l, 110));
            g.FillRectangle(&b, xd(z.a), by, xd(z.b) - xd(z.a), bh);
        }
        if (st != Lvl::NA) {
            double dev = std::clamp((v - NOMINAL[k]) / NOMINAL[k], -R, R);
            float mx = xd(dev), my = by + bh / 2;
            SolidBrush kb(TXT); Pen kp(lvlColor(st), 3);
            g.FillEllipse(&kb, mx - 8, my - 8, 16.0f, 16.0f);
            g.DrawEllipse(&kp, mx - 8, my - 8, 16.0f, 16.0f);
            drawText(g, num(v, 2) + L" В", 17, true, lvlColor(st), RectF(x1 + 16, ry, 110, 28), StringAlignmentNear, StringAlignmentCenter);
        }
        else {
            drawText(g, L"н/д", 17, true, MUTED, RectF(x1 + 16, ry, 110, 28), StringAlignmentNear, StringAlignmentCenter);
        }
    }
    drawText(g, L"Зелена зона — норма (±" + fmtT(th.vw * 100) + L" %), жовта — попередження, червона — критично (±" +
        fmtT(th.vc * 100) + L" %)", 11, false, MUTED, RectF(r.X + 20, r.GetBottom() - 26, r.Width - 40, 16));
}

// Історія: останні N вимірювань, при великих N значення усереднюються (≤ 240 точок на графіку)
static const int RANGE_N[3] = { 60, 600, 3600 };
static const wchar_t* RANGE_L[3] = { L"1 хв", L"10 хв", L"1 год" };
static int g_range = 0;
static RectF g_rangeRects[3];

static void drawSeries(Graphics& g, const std::deque<double>& d, int N, Color col, float gx0, float gx1, float gy0, float gy1) {
    int total = (int)d.size(), cnt = std::min(total, N);
    if (cnt <= 0) return;
    int stride = (N + 239) / 240;
    int slots = (N + stride - 1) / stride;
    int nb = (cnt + stride - 1) / stride;
    Pen pen(col, 2.2f); pen.SetLineJoin(LineJoinRound);
    SolidBrush dot(col);
    std::vector<PointF> run;
    auto flush = [&]() {
        if (run.size() >= 2) g.DrawLines(&pen, run.data(), (INT)run.size());
        else if (run.size() == 1) g.FillEllipse(&dot, run[0].X - 2.5f, run[0].Y - 2.5f, 5.0f, 5.0f);
        run.clear();
        };
    for (int b = 0; b < nb; ++b) {
        double sum = 0; int c = 0;
        for (int j = 0; j < stride; ++j) {
            int idx = total - cnt + b * stride + j;
            if (idx >= total) break;
            if (d[idx] >= 0) { sum += d[idx]; ++c; }
        }
        if (!c) { flush(); continue; }
        double v = sum / c;
        float x = gx0 + (float)(b + (slots - nb)) / (float)std::max(1, slots - 1) * (gx1 - gx0);
        float y = gy1 - (float)std::clamp(v, 0.0, 100.0) / 100.0f * (gy1 - gy0);
        run.push_back(PointF(x, y));
    }
    flush();
}

static void drawGraph(Graphics& g, RectF r, const AppState& s) {
    fillRR(g, r, 14, CARD, &BORDER);
    drawText(g, L"Історія показників", 15, true, TXT, RectF(r.X + 20, r.Y + 14, 200, 22));
    // вибір періоду
    float sx = r.GetRight() - 20 - (3 * 46 + 2 * 6);
    for (int i = 0; i < 3; ++i) {
        RectF pr(sx + i * 52, r.Y + 13, 46, 22); g_rangeRects[i] = pr;
        bool sel = g_range == i;
        Color bc = sel ? ACCENT : BORDER;
        fillRR(g, pr, 11, sel ? Color(60, 56, 189, 248) : Color(0, 0, 0, 0), &bc);
        drawText(g, RANGE_L[i], 12, sel, sel ? ACCENT : MUTED, pr, StringAlignmentCenter, StringAlignmentCenter);
    }
    float gx0 = r.X + 56, gx1 = r.GetRight() - 24, gy0 = r.Y + 52, gy1 = r.GetBottom() - 44;
    Pen grid(Color(255, 51, 65, 85), 1.0f);
    for (int p = 0; p <= 100; p += 25) {
        float y = gy1 - p / 100.0f * (gy1 - gy0);
        g.DrawLine(&grid, gx0, y, gx1, y);
        drawText(g, std::to_wstring(p), 11, false, MUTED, RectF(r.X + 10, y - 8, 36, 16), StringAlignmentFar);
    }
    Color cLoad(255, 56, 189, 248), cMem(255, 167, 139, 250), cTemp(255, 251, 146, 60);
    int N = RANGE_N[g_range];
    drawSeries(g, s.hMem, N, cMem, gx0, gx1, gy0, gy1);
    drawSeries(g, s.hTemp, N, cTemp, gx0, gx1, gy0, gy1);
    drawSeries(g, s.hLoad, N, cLoad, gx0, gx1, gy0, gy1);

    struct L { const wchar_t* t; Color c; float w; } leg[3] = {
        { L"Завантаження ЦП, %", cLoad, 150 },{ L"Пам'ять, %", cMem, 100 },{ L"Температура ЦП, °C", cTemp, 150 } };
    float lx = gx0, ly = r.GetBottom() - 30;
    for (auto& l : leg) {
        SolidBrush b(l.c); g.FillEllipse(&b, lx, ly + 5, 9.0f, 9.0f);
        drawText(g, l.t, 12, false, MUTED, RectF(lx + 14, ly, l.w, 18));
        lx += l.w + 14;
    }
}

static void drawLog(Graphics& g, RectF r, const AppState& s) {
    fillRR(g, r, 14, CARD, &BORDER);
    drawText(g, L"Журнал подій", 15, true, TXT, RectF(r.X + 20, r.Y + 10, 300, 22));
    g_clearRect = RectF(r.GetRight() - 120, r.Y + 10, 100, 22);
    drawText(g, L"Очистити", 13, false, ACCENT, g_clearRect, StringAlignmentFar);
    if (s.alerts.empty()) {
        drawText(g, L"Подій поки немає — усі параметри в межах норми.", 13, false, MUTED,
            RectF(r.X + 20, r.Y + 46, r.Width - 40, 20));
        return;
    }
    int maxRows = std::max(1, (int)((r.Height - 40) / 16.5f));
    for (int i = 0; i < maxRows && i < (int)s.alerts.size(); ++i) {
        const Alert& a = s.alerts[i];
        float y = r.Y + 40 + i * 16.5f;
        SolidBrush b(lvlColor(a.sev)); g.FillEllipse(&b, r.X + 20, y + 4, 8.0f, 8.0f);
        drawText(g, a.time, 12, false, MUTED, RectF(r.X + 36, y, 70, 16));
        drawText(g, a.text, 12, false, a.sev == Lvl::NA ? MUTED : TXT, RectF(r.X + 106, y, r.Width - 126, 16));
    }
}

static RectF g_setRect;

static void render(Graphics& g, float W, float H, const AppState& s) {
    g.Clear(BG);
    bool sim = g_sim;
    Thr th = getThr();

    drawText(g, L"Моніторинг критичних значень системи", 25, true, TXT, RectF(24, 14, W - 520, 34));
    drawText(g, std::wstring(L"Джерело: ") + (sim ? L"симуляція (демо)" : L"датчики системи") +
        L"   •   оновлення 1 с   •   " + s.clock, 13, false, MUTED, RectF(24, 50, 540, 20));

    // перемикач режиму
    RectF tg(W - 24 - 170, 23, 170, 34); g_toggleRect = tg;
    fillRR(g, tg, 17, CARD, &BORDER);
    drawText(g, L"Симуляція", 14, true, TXT, RectF(tg.X + 16, tg.Y, 90, tg.Height), StringAlignmentNear, StringAlignmentCenter);
    RectF tr(tg.GetRight() - 14 - 44, tg.Y + 5, 44, 24);
    fillRR(g, tr, 12, sim ? ACCENT : Color(255, 71, 85, 105));
    SolidBrush knob(Color(255, 255, 255, 255));
    g.FillEllipse(&knob, sim ? tr.X + 23 : tr.X + 3, tr.Y + 3, 18.0f, 18.0f);

    // кнопка підвищення температури (працює лише в симуляції)
    RectF hb(tg.X - 16 - 250, 64, 250 + 16 + 170 - 44, 28); g_heatRect = hb;
    {
        Color oc(255, 251, 146, 60);
        if (sim) {
            fillRR(g, hb, 14, Color(45, 251, 146, 60), &oc);
            drawText(g, L"▲  Підвищити температуру", 14, true, oc, hb, StringAlignmentCenter, StringAlignmentCenter);
        }
        else {
            Color dim(255, 100, 116, 139);
            fillRR(g, hb, 14, CARD, &BORDER);
            drawText(g, L"▲  Підвищити температуру  •  лише в симуляції", 14, true, dim, hb, StringAlignmentCenter, StringAlignmentCenter);
        }
    }
    // кнопка налаштувань порогів (шестерня)
    RectF gb(W - 24 - 36, 64, 36, 28); g_setRect = gb;
    {
        fillRR(g, gb, 14, CARD, &BORDER);
        float cx = gb.X + 18, cy = gb.Y + 14;
        Pen gp(ACCENT, 2.0f);
        g.DrawEllipse(&gp, cx - 4.5f, cy - 4.5f, 9.0f, 9.0f);
        for (int i = 0; i < 8; ++i) {
            double a = i * 3.14159265358979 / 4;
            float c = (float)std::cos(a), sn = (float)std::sin(a);
            g.DrawLine(&gp, cx + c * 7, cy + sn * 7, cx + c * 10, cy + sn * 10);
        }
    }

    // загальний статус
    RectF pill(tg.X - 16 - 250, 23, 250, 34);
    Color pb = lvlColor(s.overall);
    fillRR(g, pill, 17, lvlColor(s.overall, 40), &pb);
    const wchar_t* ov = s.overall == Lvl::OK ? L"●  Усі параметри в нормі"
        : s.overall == Lvl::WARNING ? L"●  Є попередження"
        : s.overall == Lvl::CRITICAL ? L"●  КРИТИЧНИЙ СТАН" : L"●  Очікування даних";
    drawText(g, ov, 14, true, pb, pill, StringAlignmentCenter, StringAlignmentCenter);

    // чотири індикатори
    float cw = (W - 48 - 48) / 4;
    const wchar_t* titles[4] = { L"Завантаження ЦП", L"Температура ЦП", L"Температура плати", L"Пам'ять (RAM)" };
    const wchar_t* units[4] = { L"%", L"°C", L"°C", L"%" };
    const wchar_t* na[4] = { L"немає даних", L"датчик недоступний", L"датчик недоступний", L"немає даних" };

    // адаптивна розмітка: додатковий простір розподіляється між рядами
    float extra = H - 700;
    float h1 = 230 + extra * 0.45f, h2 = 190 + extra * 0.30f, h3 = 124 + extra * 0.25f;
    float y1 = 100, y2 = y1 + h1 + 16, y3 = y2 + h2 + 16;
    for (int i = 0; i < 4; ++i)
        drawGauge(g, RectF(24 + i * (cw + 16), y1, cw, h1), titles[i], s.val[i], GAUGE_MAX[i], units[i],
            s.st[i], th.warn[i], th.crit[i], 1, na[i]);

    drawVoltages(g, RectF(24, y2, cw * 2 + 16, h2), s, th);
    drawGraph(g, RectF(24 + cw * 2 + 32, y2, cw * 2 + 16, h2), s);
    drawLog(g, RectF(24, y3, W - 48, h3), s);
}

// ---------------------------------------------------------------------------
// Іконка, трей, темна смуга заголовка
// ---------------------------------------------------------------------------
static HINSTANCE g_hInst = nullptr;
static HICON g_icon = nullptr;
static NOTIFYICONDATAW g_nid;
static bool g_trayOn = false;

static HICON makeIcon() {
    Bitmap b(32, 32, PixelFormat32bppARGB);
    {
        Graphics g(&b);
        g.SetSmoothingMode(SmoothingModeAntiAlias);
        g.Clear(Color(0, 0, 0, 0));
        SolidBrush bg(Color(255, 15, 23, 42));
        g.FillEllipse(&bg, 1, 1, 30, 30);
        Pen ring(Color(255, 34, 197, 94), 4.0f);
        ring.SetStartCap(LineCapRound); ring.SetEndCap(LineCapRound);
        g.DrawArc(&ring, RectF(6, 6, 20, 20), 135.0f, 200.0f);
        Pen nd(Color(255, 241, 245, 249), 2.5f);
        nd.SetStartCap(LineCapRound); nd.SetEndCap(LineCapRound);
        g.DrawLine(&nd, 16.0f, 16.0f, 22.0f, 11.0f);
    }
    HICON h = nullptr; b.GetHICON(&h);
    return h;
}
static void trayAdd(HWND h) {
    if (g_trayOn) return;
    g_nid = NOTIFYICONDATAW{};
    g_nid.cbSize = sizeof(g_nid); g_nid.hWnd = h; g_nid.uID = 1;
    g_nid.uFlags = NIF_ICON | NIF_MESSAGE | NIF_TIP;
    g_nid.uCallbackMessage = WM_APP + 3;
    g_nid.hIcon = g_icon ? g_icon : LoadIcon(nullptr, IDI_APPLICATION);
    lstrcpynW(g_nid.szTip, L"HWMonitor — моніторинг критичних значень", sizeof(g_nid.szTip) / sizeof(wchar_t));
    Shell_NotifyIconW(NIM_ADD, &g_nid);
    g_trayOn = true;
}
static void trayRemove() { if (g_trayOn) { Shell_NotifyIconW(NIM_DELETE, &g_nid); g_trayOn = false; } }
static void trayBalloon(const std::wstring& text) {
    if (!g_trayOn) return;
    g_nid.uFlags = NIF_INFO;
    lstrcpynW(g_nid.szInfoTitle, L"HWMonitor: критичний стан!", sizeof(g_nid.szInfoTitle) / sizeof(wchar_t));
    lstrcpynW(g_nid.szInfo, text.c_str(), sizeof(g_nid.szInfo) / sizeof(wchar_t));
    g_nid.dwInfoFlags = NIIF_ERROR;
    Shell_NotifyIconW(NIM_MODIFY, &g_nid);
    g_nid.uFlags = NIF_ICON | NIF_MESSAGE | NIF_TIP;
}
static void restoreFromTray(HWND h) {
    trayRemove();
    ShowWindow(h, SW_RESTORE);
    SetForegroundWindow(h);
}
static void darkTitle(HWND h) {
    if (HMODULE dm = LoadLibraryW(L"dwmapi.dll")) {
        typedef HRESULT(WINAPI* Fn)(HWND, DWORD, LPCVOID, DWORD);
        if (Fn f = (Fn)(void*)GetProcAddress(dm, "DwmSetWindowAttribute")) {
            BOOL on = TRUE; f(h, 20, &on, sizeof(on)); f(h, 19, &on, sizeof(on));
        }
    }
}

// ---------------------------------------------------------------------------
// Вікно налаштувань порогів
// ---------------------------------------------------------------------------
static HWND g_dlg = nullptr, g_ed[10];
static HFONT g_dlgFont = nullptr;
static HBRUSH g_dlgBg = nullptr, g_editBg = nullptr;
static bool g_dlgDone = false;
static const wchar_t* ROW_L[5] = { L"Завантаження ЦП, %", L"Температура ЦП, °C", L"Температура плати, °C",
                                  L"Завантаження пам'яті, %", L"Відхилення напруги, %" };
static int S(int v) { return (int)(v * g_scale + 0.5f); }

static void fillEdits(const Thr& t) {
    for (int i = 0; i < 4; ++i) {
        SetWindowTextW(g_ed[i * 2], fmtT(t.warn[i]).c_str());
        SetWindowTextW(g_ed[i * 2 + 1], fmtT(t.crit[i]).c_str());
    }
    SetWindowTextW(g_ed[8], fmtT(t.vw * 100).c_str());
    SetWindowTextW(g_ed[9], fmtT(t.vc * 100).c_str());
}
static bool readEdit(HWND h, double& v) {
    wchar_t b[64] = { 0 }; GetWindowTextW(h, b, 64);
    std::wstring s = b; std::replace(s.begin(), s.end(), L',', L'.');
    wchar_t* e = nullptr; v = wcstod(s.c_str(), &e);
    return e != s.c_str() && *e == 0 && std::isfinite(v);
}
static bool collectThr(Thr& t, std::wstring& err) {
    for (int i = 0; i < 4; ++i) {
        double w, c;
        if (!readEdit(g_ed[i * 2], w) || !readEdit(g_ed[i * 2 + 1], c)) { err = std::wstring(ROW_L[i]) + L": введіть числа."; return false; }
        double mx = (i == 0 || i == 3) ? 100 : 150;
        if (!(w > 0 && c > w && c <= mx)) {
            err = std::wstring(ROW_L[i]) + L": має бути 0 < попередження < критично ≤ " + fmtT(mx) + L".";
            return false;
        }
        t.warn[i] = w; t.crit[i] = c;
    }
    double w, c;
    if (!readEdit(g_ed[8], w) || !readEdit(g_ed[9], c)) { err = std::wstring(ROW_L[4]) + L": введіть числа."; return false; }
    if (!(w > 0 && c > w && c <= 50)) { err = std::wstring(ROW_L[4]) + L": має бути 0 < попередження < критично ≤ 50."; return false; }
    t.vw = w / 100; t.vc = c / 100;
    return true;
}

static LRESULT CALLBACK DlgProc(HWND h, UINT m, WPARAM wp, LPARAM lp) {
    switch (m) {
    case WM_CREATE: {
        typedef HRESULT(WINAPI* ThemeFn)(HWND, LPCWSTR, LPCWSTR);
        ThemeFn setTheme = nullptr;
        if (HMODULE ux = LoadLibraryW(L"uxtheme.dll")) setTheme = (ThemeFn)(void*)GetProcAddress(ux, "SetWindowTheme");
        auto mk = [&](const wchar_t* cls, const wchar_t* txt, DWORD st, int x, int y, int w, int hh, int id) {
            HWND c = CreateWindowExW(0, cls, txt, WS_CHILD | WS_VISIBLE | st, S(x), S(y), S(w), S(hh), h,
                (HMENU)(INT_PTR)id, g_hInst, nullptr);
            SendMessageW(c, WM_SETFONT, (WPARAM)g_dlgFont, TRUE);
            if (setTheme && wcscmp(cls, L"BUTTON") == 0) setTheme(c, L"DarkMode_Explorer", nullptr);
            return c;
            };
        mk(L"STATIC", L"Параметр", 0, 24, 20, 200, 22, -1);
        mk(L"STATIC", L"Попередження", 0, 250, 20, 100, 22, -1);
        mk(L"STATIC", L"Критично", 0, 350, 20, 90, 22, -1);
        for (int i = 0; i < 5; ++i) {
            int y = 52 + i * 44;
            mk(L"STATIC", ROW_L[i], 0, 24, y + 4, 220, 22, -1);
            g_ed[i * 2] = mk(L"EDIT", L"", WS_TABSTOP | WS_BORDER | ES_AUTOHSCROLL, 250, y, 80, 26, 100 + i * 2);
            g_ed[i * 2 + 1] = mk(L"EDIT", L"", WS_TABSTOP | WS_BORDER | ES_AUTOHSCROLL, 350, y, 80, 26, 101 + i * 2);
        }
        mk(L"STATIC", L"Для температури та завантаження вкажіть значення, при якому показується попередження та критичний стан. "
            L"Для напруги вкажіть допустиме відхилення від номіналу (+12 В, +5 В, +3.3 В) у відсотках.",
            0, 24, 280, 410, 70, -1);
        mk(L"BUTTON", L"За замовчуванням", WS_TABSTOP | BS_PUSHBUTTON, 24, 370, 150, 32, 3);
        mk(L"BUTTON", L"Зберегти", WS_TABSTOP | BS_DEFPUSHBUTTON, 250, 370, 90, 32, IDOK);
        mk(L"BUTTON", L"Скасувати", WS_TABSTOP | BS_PUSHBUTTON, 350, 370, 86, 32, IDCANCEL);
        fillEdits(getThr());
        return 0;
    }
    case WM_COMMAND:
        switch (LOWORD(wp)) {
        case IDOK: {
            Thr t = defaultThr(); std::wstring err;
            if (!collectThr(t, err)) { MessageBoxW(h, err.c_str(), L"Некоректні значення", MB_OK | MB_ICONWARNING); return 0; }
            setThr(t); saveThr(t);
            g_dlgDone = true; DestroyWindow(h);
            return 0;
        }
        case IDCANCEL: g_dlgDone = true; DestroyWindow(h); return 0;
        case 3: fillEdits(defaultThr()); return 0;
        }
        break;
    case WM_CLOSE: g_dlgDone = true; DestroyWindow(h); return 0;
    case WM_ERASEBKGND: {
        RECT rc; GetClientRect(h, &rc); FillRect((HDC)wp, &rc, g_dlgBg); return 1;
    }
    case WM_CTLCOLORSTATIC:
        SetTextColor((HDC)wp, RGB(226, 232, 240)); SetBkColor((HDC)wp, RGB(30, 41, 59));
        return (LRESULT)g_dlgBg;
    case WM_CTLCOLOREDIT:
        SetTextColor((HDC)wp, RGB(241, 245, 249)); SetBkColor((HDC)wp, RGB(15, 23, 42));
        return (LRESULT)g_editBg;
    }
    return DefWindowProcW(h, m, wp, lp);
}

static void showSettings(HWND owner) {
    static bool reg = false;
    if (!reg) {
        WNDCLASSEXW wc{}; wc.cbSize = sizeof(wc);
        wc.lpfnWndProc = DlgProc; wc.hInstance = g_hInst;
        wc.hCursor = LoadCursor(nullptr, IDC_ARROW);
        wc.hIcon = g_icon; wc.lpszClassName = L"HWMSettings";
        RegisterClassExW(&wc); reg = true;
    }
    g_dlgFont = CreateFontW(-(int)(12 * g_scale + 0.5f), 0, 0, 0, FW_NORMAL, 0, 0, 0, DEFAULT_CHARSET,
        OUT_DEFAULT_PRECIS, CLIP_DEFAULT_PRECIS, CLEARTYPE_QUALITY, DEFAULT_PITCH, L"Segoe UI");
    g_dlgBg = CreateSolidBrush(RGB(30, 41, 59));
    g_editBg = CreateSolidBrush(RGB(15, 23, 42));
    g_dlgDone = false;

    DWORD style = WS_POPUP | WS_CAPTION | WS_SYSMENU;
    RECT r = { 0, 0, S(460), S(426) };
    AdjustWindowRect(&r, style, FALSE);
    int ww = r.right - r.left, wh = r.bottom - r.top;
    RECT orc; GetWindowRect(owner, &orc);
    int x = orc.left + ((orc.right - orc.left) - ww) / 2, y = orc.top + ((orc.bottom - orc.top) - wh) / 2;
    g_dlg = CreateWindowExW(WS_EX_DLGMODALFRAME, L"HWMSettings", L"Налаштування порогів", style | WS_VISIBLE,
        std::max(0, x), std::max(0, y), ww, wh, owner, nullptr, g_hInst, nullptr);
    darkTitle(g_dlg);
    EnableWindow(owner, FALSE);
    MSG msg; int gm = 1;
    while (!g_dlgDone && (gm = GetMessageW(&msg, nullptr, 0, 0)) > 0) {
        if (!IsDialogMessageW(g_dlg, &msg)) { TranslateMessage(&msg); DispatchMessageW(&msg); }
    }
    EnableWindow(owner, TRUE);
    if (gm == 0) { if (IsWindow(g_dlg)) DestroyWindow(g_dlg); PostQuitMessage((int)msg.wParam); }
    else SetForegroundWindow(owner);
    DeleteObject(g_dlgFont); DeleteObject(g_dlgBg); DeleteObject(g_editBg);
    g_dlg = nullptr;
}

// ---------------------------------------------------------------------------
// Головне вікно
// ---------------------------------------------------------------------------
static void onHeat(HWND hwnd) {
    if (g_sim) { ++g_heatReq; }
    else MessageBoxW(hwnd, L"Ця кнопка працює лише в режимі симуляції.\nУвімкніть перемикач «Симуляція» вгорі праворуч.",
        L"Попередження", MB_OK | MB_ICONWARNING);
}

static bool overButton(float x, float y) {
    if (g_toggleRect.Contains(x, y) || g_clearRect.Contains(x, y) || g_heatRect.Contains(x, y) || g_setRect.Contains(x, y)) return true;
    for (auto& rr : g_rangeRects) if (rr.Contains(x, y)) return true;
    return false;
}

static LRESULT CALLBACK WndProc(HWND hwnd, UINT msg, WPARAM wp, LPARAM lp) {
    switch (msg) {
    case WM_ERASEBKGND: return 1;
    case WM_PAINT: {
        PAINTSTRUCT ps; HDC hdc = BeginPaint(hwnd, &ps);
        RECT rc; GetClientRect(hwnd, &rc);
        int w = rc.right, h = rc.bottom;
        if (w > 0 && h > 0) {
            AppState snap;
            { std::lock_guard<std::mutex> lk(g_mx); snap = g_state; }
            Bitmap bmp(w, h, PixelFormat32bppPARGB);
            {
                Graphics g(&bmp);
                g.SetSmoothingMode(SmoothingModeAntiAlias);
                g.SetTextRenderingHint(TextRenderingHintAntiAliasGridFit);
                g.ScaleTransform(g_scale, g_scale);
                render(g, w / g_scale, h / g_scale, snap);
            }
            Graphics scr(hdc);
            scr.DrawImage(&bmp, 0, 0);
        }
        EndPaint(hwnd, &ps);
        return 0;
    }
    case WM_SIZE:
        if (wp == SIZE_MINIMIZED) { trayAdd(hwnd); ShowWindow(hwnd, SW_HIDE); return 0; }   // згортання в трей
        InvalidateRect(hwnd, nullptr, FALSE);
        return 0;
    case WM_GETMINMAXINFO: {
        // мінімальний розмір вікна = початковий: клієнтська область 1040x700 (логічних пікселів)
        RECT r = { 0, 0, (LONG)(1040 * g_scale), (LONG)(700 * g_scale) };
        AdjustWindowRect(&r, (DWORD)GetWindowLongPtrW(hwnd, GWL_STYLE), FALSE);
        MINMAXINFO* mm = (MINMAXINFO*)lp;
        mm->ptMinTrackSize.x = r.right - r.left;
        mm->ptMinTrackSize.y = r.bottom - r.top;
        return 0;
    }
    case WM_APP + 1: InvalidateRect(hwnd, nullptr, FALSE); return 0;
    case WM_APP + 2: {                                  // нове критичне значення
        if (!IsWindowVisible(hwnd)) {
            std::wstring text = L"Один із параметрів вийшов за критичний поріг. Відкрийте HWMonitor.";
            {
                std::lock_guard<std::mutex> lk(g_mx);
                if (!g_state.alerts.empty() && g_state.alerts[0].sev == Lvl::CRITICAL) text = g_state.alerts[0].text;
            }
            trayBalloon(text);
        }
        else {
            FLASHWINFO fi{ sizeof(fi), hwnd, FLASHW_ALL | FLASHW_TIMERNOFG, 5, 0 };
            FlashWindowEx(&fi);
        }
        return 0;
    }
    case WM_APP + 3:                                    // події значка в треї
        if (lp == WM_LBUTTONUP || lp == WM_LBUTTONDBLCLK) restoreFromTray(hwnd);
        else if (lp == WM_RBUTTONUP) {
            HMENU mn = CreatePopupMenu();
            AppendMenuW(mn, MF_STRING, 1001, L"Відкрити");
            AppendMenuW(mn, MF_STRING, 1002, L"Вихід");
            POINT p; GetCursorPos(&p);
            SetForegroundWindow(hwnd);
            TrackPopupMenu(mn, TPM_RIGHTBUTTON, p.x, p.y, 0, hwnd, nullptr);
            DestroyMenu(mn);
        }
        return 0;
    case WM_COMMAND:
        if (LOWORD(wp) == 1001) restoreFromTray(hwnd);
        else if (LOWORD(wp) == 1002) { trayRemove(); DestroyWindow(hwnd); }
        return 0;
    case WM_LBUTTONDOWN: {
        float x = (short)LOWORD(lp) / g_scale, y = (short)HIWORD(lp) / g_scale;
        if (g_toggleRect.Contains(x, y)) { g_sim = !g_sim; InvalidateRect(hwnd, nullptr, FALSE); }
        else if (g_heatRect.Contains(x, y)) onHeat(hwnd);
        else if (g_setRect.Contains(x, y)) { showSettings(hwnd); InvalidateRect(hwnd, nullptr, FALSE); }
        else if (g_clearRect.Contains(x, y)) {
            { std::lock_guard<std::mutex> lk(g_mx); g_state.alerts.clear(); }
            InvalidateRect(hwnd, nullptr, FALSE);
        }
        else {
            for (int i = 0; i < 3; ++i)
                if (g_rangeRects[i].Contains(x, y)) { g_range = i; InvalidateRect(hwnd, nullptr, FALSE); }
        }
        return 0;
    }
    case WM_KEYDOWN:
        if (wp == 'S') { g_sim = !g_sim; InvalidateRect(hwnd, nullptr, FALSE); }
        else if (wp == 'H') onHeat(hwnd);
        return 0;
    case WM_SETCURSOR:
        if (LOWORD(lp) == HTCLIENT) {
            POINT p; GetCursorPos(&p); ScreenToClient(hwnd, &p);
            if (overButton(p.x / g_scale, p.y / g_scale)) { SetCursor(LoadCursor(nullptr, IDC_HAND)); return TRUE; }
        }
        break;
    case WM_DESTROY: trayRemove(); PostQuitMessage(0); return 0;
    }
    return DefWindowProcW(hwnd, msg, wp, lp);
}

int WINAPI wWinMain(HINSTANCE hInst, HINSTANCE, PWSTR, int nShow) {
    g_hInst = hInst;
    SetProcessDPIAware();
    if (wcsstr(GetCommandLineW(), L"--real")) g_sim = false;
    loadThr();

    GdiplusStartupInput gin; ULONG_PTR token = 0;
    GdiplusStartup(&token, &gin, nullptr);
    { HDC dc = GetDC(nullptr); g_scale = GetDeviceCaps(dc, LOGPIXELSX) / 96.0f; ReleaseDC(nullptr, dc); }
    g_fam = new FontFamily(L"Segoe UI");
    g_icon = makeIcon();

    WNDCLASSEXW wc{}; wc.cbSize = sizeof(wc);
    wc.lpfnWndProc = WndProc; wc.hInstance = hInst;
    wc.hCursor = LoadCursor(nullptr, IDC_ARROW);
    wc.hIcon = g_icon ? g_icon : LoadIcon(nullptr, IDI_APPLICATION);
    wc.hIconSm = wc.hIcon;
    wc.lpszClassName = L"HWMonitorWnd";
    RegisterClassExW(&wc);

    DWORD style = WS_OVERLAPPEDWINDOW;   // можна змінювати розмір і розгортати на весь екран
    RECT r = { 0, 0, (LONG)(1040 * g_scale), (LONG)(700 * g_scale) };
    AdjustWindowRect(&r, style, FALSE);
    int ww = r.right - r.left, wh = r.bottom - r.top;
    int x = (GetSystemMetrics(SM_CXSCREEN) - ww) / 2, y = (GetSystemMetrics(SM_CYSCREEN) - wh) / 2;
    g_hwnd = CreateWindowExW(0, L"HWMonitorWnd", L"HWMonitor — моніторинг критичних значень", style,
        std::max(0, x), std::max(0, y), ww, wh, nullptr, nullptr, hInst, nullptr);
    darkTitle(g_hwnd);
    ShowWindow(g_hwnd, nShow);
    UpdateWindow(g_hwnd);

    std::thread th(worker);
    MSG m;
    while (GetMessageW(&m, nullptr, 0, 0) > 0) { TranslateMessage(&m); DispatchMessageW(&m); }
    g_run = false;
    th.join();

    trayRemove();
    if (g_icon) DestroyIcon(g_icon);
    delete g_fam;
    GdiplusShutdown(token);
    return 0;
}