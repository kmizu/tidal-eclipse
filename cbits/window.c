#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <mmsystem.h>
#include <math.h>
#include <stdint.h>
#include <wchar.h>
void sound_open(void);
void sound_close(void);

enum { W = 720, H = 405 };
static HWND window;
static HDC canvas;
static HBITMAP bitmap, old_bitmap;
static uint32_t *pixels;
static int gdi_dirty;
static HFONT fonts[64];
static int held, pressed, quit;
static HDC sprite_dc;
enum { SPRITE_COUNT = 13 };
static HBITMAP sprites[SPRITE_COUNT];
static BITMAP sprite_sizes[SPRITE_COUNT];
enum { FIRE = 16, CONFIRM = 64, SPACE = 512 };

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

static void paint(HWND hwnd, HDC dc, int clear_bars) {
    RECT r;
    GetClientRect(hwnd, &r);
    int w = r.right, h = w * H / W;
    if (h > r.bottom) { h = r.bottom; w = h * W / H; }
    int x = (r.right-w)/2, y = (r.bottom-h)/2;
    if (clear_bars) {
        HBRUSH blk = (HBRUSH)GetStockObject(BLACK_BRUSH);
        if (y > 0) { RECT top = {0,0,r.right,y}, bot = {0,y+h,r.right,r.bottom}; FillRect(dc,&top,blk); FillRect(dc,&bot,blk); }
        if (x > 0) { RECT lft = {0,y,x,y+h}, rgt = {x+w,y,r.right,y+h}; FillRect(dc,&lft,blk); FillRect(dc,&rgt,blk); }
    }
    if (canvas && w && h) {
        SetStretchBltMode(dc, COLORONCOLOR);
        StretchBlt(dc, x, y, w, h, canvas, 0, 0, W, H, SRCCOPY);
    }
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
            paint(hwnd, dc, 1);
            EndPaint(hwnd, &ps);
            return 0;
        }
    }
    return DefWindowProcA(hwnd, msg, wp, lp);
}

int window_open(void) {
    timeBeginPeriod(1);
    HINSTANCE instance = GetModuleHandleA(NULL);
    WNDCLASSA wc = {0};
    wc.lpfnWndProc = handle;
    wc.hInstance = instance;
    wc.lpszClassName = "HashootingArcade";
    wc.hCursor = LoadCursor(NULL, IDC_ARROW);
    wc.hIcon = LoadIconA(instance, MAKEINTRESOURCEA(1));
    wc.style = CS_HREDRAW | CS_VREDRAW;
    if (!RegisterClassA(&wc)) return 0;
    RECT r = {0, 0, 960, 540};
    AdjustWindowRect(&r, WS_OVERLAPPEDWINDOW, FALSE);
    window = CreateWindowA(wc.lpszClassName, "TIDAL ECLIPSE",
        WS_OVERLAPPEDWINDOW, CW_USEDEFAULT, CW_USEDEFAULT, r.right-r.left,
        r.bottom-r.top, NULL, NULL, instance, NULL);
    if (!window) return 0;
    HDC dc = GetDC(window);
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
    SelectObject(canvas, old_bitmap);
    DeleteDC(canvas);
    DeleteDC(sprite_dc);
    for (int i = 0; i < SPRITE_COUNT; ++i) DeleteObject(sprites[i]);
    DeleteObject(bitmap);
    for (int i = 0; i < 64; ++i) if (fonts[i]) DeleteObject(fonts[i]);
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
    HDC dc = GetDC(window);
    paint(window, dc, 0);
    ReleaseDC(window, dc);
}

static COLORREF rgb(int c) { return RGB(c >> 16, c >> 8, c); }

void shape_sprite(int id, int x, int y, int w, int h) {
    if (id < 0 || id >= SPRITE_COUNT) return;
    SelectObject(sprite_dc, sprites[id]);
    TransparentBlt(canvas, x, y, w, h, sprite_dc, 0, 0,
        sprite_sizes[id].bmWidth, sprite_sizes[id].bmHeight, RGB(255,0,255));
    gdi_dirty = 1;
}

void shape_box(int c, int x, int y, int w, int h) {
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

void shape_oval(int c, int x, int y, int w, int h) {
    if (w <= 0 || h <= 0 || !pixels) return;
    if (gdi_dirty) { GdiFlush(); gdi_dirty = 0; }
    int y0 = y < 0 ? 0 : y, y1 = y + h > H ? H : y + h;
    if (y0 >= y1) return;
    uint32_t col = (uint32_t)c & 0xFFFFFFu;
    int cx2 = 2 * x + w, cy2 = 2 * y + h;
    int64_t ww = (int64_t)w * w, hh = (int64_t)h * h;
    double inv_h = 1.0 / (double)h;
    for (int py = y0; py < y1; ++py) {
        int64_t dy2 = (int64_t)(2 * py + 1 - cy2);
        int64_t rem = ww * (hh - dy2 * dy2);
        if (rem < 0) continue;
        int dx2 = (int)(sqrt((double)rem) * inv_h);
        int b = cx2 + dx2;
        if (b < 1) continue;
        int x0 = cx2 - dx2 <= 1 ? 0 : (cx2 - dx2) >> 1;
        int x1 = (b - 1) >> 1;
        if (x1 >= W) x1 = W - 1;
        uint32_t *row = pixels + py * W;
        for (int px = x0; px <= x1; ++px) row[px] = col;
    }
}

void shape_tri(int c, int x0, int y0, int x1, int y1, int x2, int y2) {
    if (!pixels) return;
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

void shape_text(int c, int x, int y, int h, const wchar_t *s) {
    if (h < 1 || h >= 64) return;
    if (!fonts[h]) fonts[h] = CreateFontA(-h,0,0,0,FW_BOLD,FALSE,FALSE,FALSE,
        ANSI_CHARSET,OUT_DEFAULT_PRECIS,CLIP_DEFAULT_PRECIS,ANTIALIASED_QUALITY,
        DEFAULT_PITCH,"Trebuchet MS");
    SelectObject(canvas, fonts[h]);
    SetTextColor(canvas, rgb(c));
    TextOutW(canvas, x, y, s, (int)wcslen(s));
    gdi_dirty = 1;
}
