#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <mmsystem.h>
#include <math.h>
#include <stdint.h>
#include <wchar.h>
void sound_open(void);
void sound_close(void);

enum { LW = 720, LH = 405, S = 2, W = LW * S, H = LH * S };
static HWND window;
static HDC canvas, view_dc;
static HBITMAP bitmap, old_bitmap, view_bmp, old_view_bmp;
static int view_w, view_h;
static uint32_t *pixels;
static int gdi_dirty;
static HFONT fonts[256];
static const wchar_t *font_face = L"Yu Gothic UI";
static int held, pressed, quit;
static HDC sprite_dc;
enum { SPRITE_COUNT = 13 };
static HBITMAP sprites[SPRITE_COUNT];
static BITMAP sprite_sizes[SPRITE_COUNT];
enum { FIRE = 16, CONFIRM = 64, SPACE = 512 };

static int CALLBACK check_font_proc(const LOGFONTW *lf, const TEXTMETRICW *tm, DWORD type, LPARAM lp) {
    (void)lf; (void)tm; (void)type;
    *(int *)lp = 1;
    return 0;
}

static void select_best_font(HDC dc) {
    static const wchar_t *candidates[] = { L"Yu Gothic UI", L"Meiryo UI", L"Segoe UI" };
    for (int i = 0; i < 3; ++i) {
        LOGFONTW lf = {0};
        lf.lfCharSet = DEFAULT_CHARSET;
        wcsncpy(lf.lfFaceName, candidates[i], LF_FACESIZE - 1);
        int found = 0;
        EnumFontFamiliesExW(dc, &lf, check_font_proc, (LPARAM)&found, 0);
        if (found) { font_face = candidates[i]; return; }
    }
}

static void enable_high_dpi(void) {
    HMODULE u32 = GetModuleHandleA("user32.dll");
    if (!u32) return;
    typedef BOOL (WINAPI *SetDpiCtxFn)(HANDLE);
    SetDpiCtxFn set_ctx = (SetDpiCtxFn)(void *)GetProcAddress(u32, "SetProcessDpiAwarenessContext");
    if (set_ctx && set_ctx((HANDLE)(intptr_t)-4)) return;
    typedef BOOL (WINAPI *SetDpiFn)(void);
    SetDpiFn set_dpi = (SetDpiFn)(void *)GetProcAddress(u32, "SetProcessDPIAware");
    if (set_dpi) set_dpi();
}

static unsigned query_system_dpi(void) {
    HMODULE u32 = GetModuleHandleA("user32.dll");
    if (u32) {
        typedef UINT (WINAPI *GetDpiSysFn)(void);
        GetDpiSysFn fn = (GetDpiSysFn)(void *)GetProcAddress(u32, "GetDpiForSystem");
        if (fn) { UINT d = fn(); if (d >= 96) return d; }
    }
    HDC sdc = GetDC(NULL);
    unsigned dpi = sdc ? (unsigned)GetDeviceCaps(sdc, LOGPIXELSX) : 96u;
    if (sdc) ReleaseDC(NULL, sdc);
    return dpi >= 96u ? dpi : 96u;
}

static int key_bit(WPARAM key) {
    switch (key) {
        case VK_LEFT: return 1;
        case VK_RIGHT: return 2;
        case VK_UP: return 4;
        case VK_DOWN: return 8;
        case 'Z': return FIRE;
        case VK_SPACE: return SPACE;
        case 'X': return 32;
        case 'C': return 1024;
        case '1': return 2048;
        case '2': return 4096;
        case '3': return 8192;
        case VK_RETURN: return CONFIRM;
        case 'P': return 128;
        case VK_SHIFT: return 256;
        default: return 0;
    }
}

static void present_to_dc(HWND hwnd, HDC dc) {
    RECT r;
    GetClientRect(hwnd, &r);
    int cw = r.right, ch = r.bottom;
    if (!canvas || cw <= 0 || ch <= 0) return;
    int w = cw, h = w * H / W;
    if (h > ch) { h = ch; w = h * W / H; }
    int x = (cw - w) / 2, y = (ch - h) / 2;
    if (w == W && h == H && x == 0 && y == 0) {
        BitBlt(dc, 0, 0, W, H, canvas, 0, 0, SRCCOPY);
        return;
    }
    if (!view_dc) view_dc = CreateCompatibleDC(dc);
    if (cw != view_w || ch != view_h || !view_bmp) {
        if (view_bmp) { SelectObject(view_dc, old_view_bmp); DeleteObject(view_bmp); }
        view_bmp = CreateCompatibleBitmap(dc, cw, ch);
        old_view_bmp = (HBITMAP)SelectObject(view_dc, view_bmp);
        view_w = cw; view_h = ch;
    }
    HBRUSH blk = (HBRUSH)GetStockObject(BLACK_BRUSH);
    if (y > 0) { RECT top = {0,0,cw,y}, bot = {0,y+h,cw,ch}; FillRect(view_dc,&top,blk); FillRect(view_dc,&bot,blk); }
    if (x > 0) { RECT lft = {0,y,x,y+h}, rgt = {x+w,y,cw,y+h}; FillRect(view_dc,&lft,blk); FillRect(view_dc,&rgt,blk); }
    SetStretchBltMode(view_dc, HALFTONE);
    SetBrushOrgEx(view_dc, 0, 0, NULL);
    StretchBlt(view_dc, x, y, w, h, canvas, 0, 0, W, H, SRCCOPY);
    BitBlt(dc, 0, 0, cw, ch, view_dc, 0, 0, SRCCOPY);
}

static LRESULT CALLBACK handle(HWND hwnd, UINT msg, WPARAM wp, LPARAM lp) {
    switch (msg) {
        case WM_ERASEBKGND: return 1;
        case WM_KEYDOWN:
            if (wp == VK_ESCAPE) { DestroyWindow(hwnd); return 0; }
            if (!(lp & (1L << 30))) pressed |= key_bit(wp);
            held |= key_bit(wp);
            return 0;
        case WM_KEYUP: held &= ~key_bit(wp); return 0;
        case WM_KILLFOCUS: held = pressed = 0; return 0;
        case WM_DESTROY: quit = 1; window = NULL; return 0;
        case WM_PAINT: {
            PAINTSTRUCT ps;
            HDC dc = BeginPaint(hwnd, &ps);
            present_to_dc(hwnd, dc);
            EndPaint(hwnd, &ps);
            return 0;
        }
    }
    return DefWindowProcA(hwnd, msg, wp, lp);
}

int window_open(void) {
    timeBeginPeriod(1);
    enable_high_dpi();
    HINSTANCE instance = GetModuleHandleA(NULL);
    WNDCLASSA wc = {0};
    wc.lpfnWndProc = handle;
    wc.hInstance = instance;
    wc.lpszClassName = "HashootingArcade";
    wc.hCursor = LoadCursor(NULL, IDC_ARROW);
    wc.hIcon = LoadIconA(instance, MAKEINTRESOURCEA(1));
    wc.style = CS_HREDRAW | CS_VREDRAW;
    if (!RegisterClassA(&wc)) return 0;
    unsigned dpi = query_system_dpi();
    int init_w = (int)((960u * dpi + 48u) / 96u);
    int init_h = (int)((540u * dpi + 48u) / 96u);
    RECT wa = {0};
    if (SystemParametersInfoA(SPI_GETWORKAREA, 0, &wa, 0)) {
        int max_w = (wa.right - wa.left) - 64, max_h = (wa.bottom - wa.top) - 64;
        if (init_w > max_w) { init_w = max_w; init_h = init_w * 9 / 16; }
        if (init_h > max_h) { init_h = max_h; init_w = init_h * 16 / 9; }
    }
    RECT r = {0, 0, init_w, init_h};
    AdjustWindowRect(&r, WS_OVERLAPPEDWINDOW, FALSE);
    window = CreateWindowA(wc.lpszClassName, "TIDAL ECLIPSE",
        WS_OVERLAPPEDWINDOW, CW_USEDEFAULT, CW_USEDEFAULT, r.right-r.left,
        r.bottom-r.top, NULL, NULL, instance, NULL);
    if (!window) return 0;
    HDC dc = GetDC(window);
    select_best_font(dc);
    canvas = CreateCompatibleDC(dc);
    sprite_dc = CreateCompatibleDC(dc);
    for (int i = 0; i < SPRITE_COUNT; ++i) {
        sprites[i] = LoadBitmapA(instance, MAKEINTRESOURCEA(101 + i));
        if (!sprites[i]) return 0;
        GetObject(sprites[i], sizeof(BITMAP), &sprite_sizes[i]);
    }
    BITMAPINFO bmi = {0};
    bmi.bmiHeader.biSize = sizeof(BITMAPINFOHEADER);
    bmi.bmiHeader.biWidth = W;
    bmi.bmiHeader.biHeight = -H;
    bmi.bmiHeader.biPlanes = 1;
    bmi.bmiHeader.biBitCount = 32;
    bmi.bmiHeader.biCompression = BI_RGB;
    bitmap = CreateDIBSection(dc, &bmi, DIB_RGB_COLORS, (void **)&pixels, NULL, 0);
    ReleaseDC(window, dc);
    if (!canvas || !bitmap || !pixels) return 0;
    old_bitmap = (HBITMAP)SelectObject(canvas, bitmap);
    SetBkMode(canvas, TRANSPARENT);
    sound_open();
    ShowWindow(window, SW_SHOWNORMAL);
    return 1;
}

void window_close(void) {
    sound_close();
    if (window) DestroyWindow(window);
    if (view_dc) {
        if (view_bmp) { SelectObject(view_dc, old_view_bmp); DeleteObject(view_bmp); view_bmp = NULL; }
        DeleteDC(view_dc);
        view_dc = NULL;
    }
    SelectObject(canvas, old_bitmap);
    DeleteDC(canvas);
    DeleteDC(sprite_dc);
    for (int i = 0; i < SPRITE_COUNT; ++i) DeleteObject(sprites[i]);
    DeleteObject(bitmap);
    for (int i = 0; i < 256; ++i) if (fonts[i]) { DeleteObject(fonts[i]); fonts[i] = NULL; }
    timeEndPeriod(1);
}

int window_input(void) {
    MSG msg;
    while (PeekMessageA(&msg, NULL, 0, 0, PM_REMOVE)) {
        TranslateMessage(&msg);
        DispatchMessageA(&msg);
    }
    int result = (held & (31 | 256)) | pressed;
    /* Enter fires while held, but launch/retry needs a fresh press. */
    if ((held | pressed) & (CONFIRM | SPACE)) result |= FIRE;
    if (pressed & SPACE) result |= CONFIRM;
    pressed = 0;
    return quit ? -1 : result;
}

void window_present(void) {
    if (!window) return;
    HDC dc = GetDC(window);
    present_to_dc(window, dc);
    ReleaseDC(window, dc);
}

static COLORREF rgb(int c) { return RGB(c >> 16, c >> 8, c); }

static inline uint32_t blend_rgb(uint32_t dst, uint32_t src, unsigned alpha) {
    unsigned inv = 256u - alpha;
    uint32_t rb = (((src & 0xFF00FFu) * alpha + (dst & 0xFF00FFu) * inv) >> 8) & 0xFF00FFu;
    uint32_t g  = (((src & 0x00FF00u) * alpha + (dst & 0x00FF00u) * inv) >> 8) & 0x00FF00u;
    return rb | g;
}

void shape_sprite(int id, int x, int y, int w, int h) {
    if (id < 0 || id >= SPRITE_COUNT) return;
    SelectObject(sprite_dc, sprites[id]);
    TransparentBlt(canvas, x * S, y * S, w * S, h * S, sprite_dc, 0, 0,
        sprite_sizes[id].bmWidth, sprite_sizes[id].bmHeight, RGB(255,0,255));
    gdi_dirty = 1;
}

void shape_box(int c, int lx, int ly, int lw, int lh) {
    int x = lx * S, y = ly * S, w = lw * S, h = lh * S;
    if (w <= 0 || h <= 0 || !pixels) return;
    if (gdi_dirty) { GdiFlush(); gdi_dirty = 0; }
    int x0 = x < 0 ? 0 : x, y0 = y < 0 ? 0 : y;
    int x1 = x + w > W ? W : x + w, y1 = y + h > H ? H : y + h;
    if (x0 >= x1 || y0 >= y1) return;
    uint32_t col = (uint32_t)c & 0xFFFFFFu;
    for (int py = y0; py < y1; ++py) {
        uint32_t *row = pixels + py * W;
        for (int px = x0; px < x1; ++px) row[px] = col;
    }
}

void shape_oval(int c, int lx, int ly, int lw, int lh) {
    int x = lx * S, y = ly * S, w = lw * S, h = lh * S;
    if (w <= 0 || h <= 0 || !pixels) return;
    if (gdi_dirty) { GdiFlush(); gdi_dirty = 0; }
    int y0 = y - 1 < 0 ? 0 : y - 1;
    int y1 = y + h + 1 > H ? H : y + h + 1;
    if (y0 >= y1) return;
    uint32_t col = (uint32_t)c & 0xFFFFFFu;
    double cx = x + w * 0.5, cy = y + h * 0.5;
    double rx = w * 0.5, ry = h * 0.5;
    double rx_out = rx + 0.7, ry_out = ry + 0.7;
    double rx_in  = rx > 0.7 ? rx - 0.7 : 0.0;
    double ry_in  = ry > 0.7 ? ry - 0.7 : 0.0;
    double inv_ry_out2 = 1.0 / (ry_out * ry_out);
    double inv_ry_in2  = (ry_in > 0.0) ? 1.0 / (ry_in * ry_in) : 0.0;
    double inv_rx2     = 1.0 / (rx * rx);
    double inv_ry2     = 1.0 / (ry * ry);

    for (int py = y0; py < y1; ++py) {
        double dy = (py + 0.5) - cy;
        double t_out = 1.0 - (dy * dy) * inv_ry_out2;
        if (t_out <= 0.0) continue;
        double span_out = rx_out * sqrt(t_out);
        int xo0 = (int)floor(cx - span_out);
        int xo1 = (int)ceil(cx + span_out) - 1;
        if (xo0 < 0) xo0 = 0;
        if (xo1 >= W) xo1 = W - 1;
        if (xo0 > xo1) continue;

        uint32_t *row = pixels + py * W;
        double t_in = (ry_in > 0.0) ? (1.0 - (dy * dy) * inv_ry_in2) : -1.0;
        if (t_in > 0.0) {
            double min_r = rx < ry ? rx : ry;
            double span_in = rx_in * sqrt(t_in);
            int xi0 = (int)ceil(cx - span_in - 0.5);
            int xi1 = (int)floor(cx + span_in - 0.5);
            if (xi0 < xo0) xi0 = xo0;
            if (xi1 > xo1) xi1 = xo1;
            for (int px = xo0; px < xi0; ++px) {
                double dx = (px + 0.5) - cx;
                double d2 = dx * dx * inv_rx2 + dy * dy * inv_ry2;
                double cov = 0.5 + (1.0 - d2) * (0.357 * min_r);
                if (cov > 0.0) row[px] = cov >= 1.0 ? col : blend_rgb(row[px], col, (unsigned)(cov * 256.0));
            }
            for (int px = xi0; px <= xi1; ++px) row[px] = col;
            for (int px = xi1 + 1; px <= xo1; ++px) {
                double dx = (px + 0.5) - cx;
                double d2 = dx * dx * inv_rx2 + dy * dy * inv_ry2;
                double cov = 0.5 + (1.0 - d2) * (0.357 * min_r);
                if (cov > 0.0) row[px] = cov >= 1.0 ? col : blend_rgb(row[px], col, (unsigned)(cov * 256.0));
            }
        } else {
            double min_r = rx < ry ? rx : ry;
            for (int px = xo0; px <= xo1; ++px) {
                double dx = (px + 0.5) - cx;
                double d2 = dx * dx * inv_rx2 + dy * dy * inv_ry2;
                double cov = 0.5 + (1.0 - d2) * (0.5 * min_r);
                if (cov > 0.0) row[px] = cov >= 1.0 ? col : blend_rgb(row[px], col, (unsigned)(cov * 256.0));
            }
        }
    }
}

void shape_tri(int c, int lx0, int ly0, int lx1, int ly1, int lx2, int ly2) {
    if (!pixels) return;
    int x0 = lx0 * S, y0 = ly0 * S, x1 = lx1 * S, y1 = ly1 * S, x2 = lx2 * S, y2 = ly2 * S;
    int area = (x1 - x0) * (y2 - y0) - (y1 - y0) * (x2 - x0);
    if (area == 0) return;
    if (area < 0) { int tx = x1, ty = y1; x1 = x2; y1 = y2; x2 = tx; y2 = ty; }
    if (gdi_dirty) { GdiFlush(); gdi_dirty = 0; }
    int minX = x0 < x1 ? (x0 < x2 ? x0 : x2) : (x1 < x2 ? x1 : x2);
    int maxX = x0 > x1 ? (x0 > x2 ? x0 : x2) : (x1 > x2 ? x1 : x2);
    int minY = y0 < y1 ? (y0 < y2 ? y0 : y2) : (y1 < y2 ? y1 : y2);
    int maxY = y0 > y1 ? (y0 > y2 ? y0 : y2) : (y1 > y2 ? y1 : y2);
    if (minX < 0) minX = 0;
    if (maxX >= W) maxX = W - 1;
    if (minY < 0) minY = 0;
    if (maxY >= H) maxY = H - 1;
    if (minX > maxX || minY > maxY) return;
    uint32_t col = (uint32_t)c & 0xFFFFFFu;
    int X0 = 2*x0, Y0 = 2*y0, X1 = 2*x1, Y1 = 2*y1, X2 = 2*x2, Y2 = 2*y2;
    int dy01 = Y0 - Y1, dx10 = X1 - X0;
    int dy12 = Y1 - Y2, dx21 = X2 - X1;
    int dy20 = Y2 - Y0, dx02 = X0 - X2;
    for (int py = minY; py <= maxY; ++py) {
        int qy = 2 * py + 1, qx = 2 * minX + 1;
        int e0 = dx10 * (qy - Y0) + dy01 * (qx - X0);
        int e1 = dx21 * (qy - Y1) + dy12 * (qx - X1);
        int e2 = dx02 * (qy - Y2) + dy20 * (qx - X2);
        uint32_t *row = pixels + py * W;
        for (int px = minX; px <= maxX; ++px) {
            if ((e0 | e1 | e2) >= 0) row[px] = col;
            e0 += 2 * dy01; e1 += 2 * dy12; e2 += 2 * dy20;
        }
    }
}

void shape_text(int c, int lx, int ly, int lh, const wchar_t *s) {
    int h = lh * S;
    if (h < 2 || h >= 256) return;
    if (!fonts[h]) {
        fonts[h] = CreateFontW(-h, 0, 0, 0, FW_BOLD, FALSE, FALSE, FALSE,
            DEFAULT_CHARSET, OUT_TT_PRECIS, CLIP_DEFAULT_PRECIS, ANTIALIASED_QUALITY,
            VARIABLE_PITCH | FF_SWISS, font_face);
    }
    SelectObject(canvas, fonts[h]);
    int len = (int)wcslen(s);
    int x = lx * S, y = ly * S;
    /* Subtle dark shadow improves legibility on bright backgrounds; skip when text itself is dark. */
    if (((c >> 16) & 0xFF) + ((c >> 8) & 0xFF) + (c & 0xFF) > 180) {
        SetTextColor(canvas, RGB(12, 22, 34));
        TextOutW(canvas, x + 2, y + 2, s, len);
    }
    SetTextColor(canvas, rgb(c));
    TextOutW(canvas, x, y, s, len);
    gdi_dirty = 1;
}
