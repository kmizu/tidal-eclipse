#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <wchar.h>
void sound_open(void);
void sound_close(void);

enum { W = 720, H = 405 };
static HWND window;
static HDC canvas;
static HBITMAP bitmap, old_bitmap;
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

static void paint(HWND hwnd, HDC dc) {
    RECT r;
    GetClientRect(hwnd, &r);
    int w = r.right, h = w * H / W;
    if (h > r.bottom) { h = r.bottom; w = h * W / H; }
    int x = (r.right-w)/2, y = (r.bottom-h)/2;
    if (canvas && w && h)
        StretchBlt(dc, x, y, w, h, canvas, 0, 0, W, H, SRCCOPY);
}

static LRESULT CALLBACK handle(HWND hwnd, UINT msg, WPARAM wp, LPARAM lp) {
    switch (msg) {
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
            FillRect(dc, &ps.rcPaint, (HBRUSH)GetStockObject(BLACK_BRUSH));
            paint(hwnd, dc);
            EndPaint(hwnd, &ps);
            return 0;
        }
    }
    return DefWindowProcA(hwnd, msg, wp, lp);
}

int window_open(void) {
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
    bitmap = CreateCompatibleBitmap(dc, W, H);
    ReleaseDC(window, dc);
    if (!canvas || !bitmap) return 0;
    old_bitmap = (HBITMAP)SelectObject(canvas, bitmap);
    SelectObject(canvas, GetStockObject(NULL_PEN));
    SelectObject(canvas, GetStockObject(DC_BRUSH));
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
    paint(window, dc);
    ReleaseDC(window, dc);
}

static COLORREF rgb(int c) { return RGB(c >> 16, c >> 8, c); }
void shape_sprite(int id, int x, int y, int w, int h) {
    SelectObject(sprite_dc, sprites[id]);
    TransparentBlt(canvas, x, y, w, h, sprite_dc, 0, 0,
        sprite_sizes[id].bmWidth, sprite_sizes[id].bmHeight, RGB(255,0,255));
}
void shape_box(int c, int x, int y, int w, int h) {
    RECT r = {x, y, x+w, y+h};
    SetDCBrushColor(canvas, rgb(c));
    FillRect(canvas, &r, (HBRUSH)GetStockObject(DC_BRUSH));
}
void shape_oval(int c, int x, int y, int w, int h) {
    SetDCBrushColor(canvas, rgb(c));
    Ellipse(canvas, x, y, x+w, y+h);
}
void shape_tri(int c, int x, int y, int u, int v, int a, int b) {
    POINT points[3] = {{x,y},{u,v},{a,b}};
    SetDCBrushColor(canvas, rgb(c));
    Polygon(canvas, points, 3);
}
void shape_text(int c, int x, int y, int h, const wchar_t *s) {
    if (h < 1 || h >= 64) return;
    if (!fonts[h]) fonts[h] = CreateFontA(-h,0,0,0,FW_BOLD,FALSE,FALSE,FALSE,
        ANSI_CHARSET,OUT_DEFAULT_PRECIS,CLIP_DEFAULT_PRECIS,ANTIALIASED_QUALITY,
        DEFAULT_PITCH,"Trebuchet MS");
    SelectObject(canvas, fonts[h]);
    SetTextColor(canvas, rgb(c));
    TextOutW(canvas, x, y, s, (int)wcslen(s));
}
