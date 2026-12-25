/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "lge-sdl.h"
#include <assert.h>

static void check(lge_window *win, int width, int height)
{
    int w, h, pw, ph;
    cairo_t *cr = lge_begin(win, &w, &h, &pw, &ph);
    assert(cr && w == width && h == height && pw > 0 && ph > 0);
    assert(!lge_begin(win, &w, &h, &pw, &ph));
    cairo_set_source_rgb(cr, 1, 0, 0);
    cairo_paint(cr);
    assert(lge_present(win) && lge_redraw(win));
    Uint8 r, g, b;
    assert(SDL_ReadSurfacePixel(SDL_GetWindowSurface(lge_native(win)), 1, 1,
                                &r, &g, &b, NULL));
    assert(r == 255 && g == 0 && b == 0);
}

int main(void)
{
    lge_window *a = lge_open("A", 320, 240), *b = lge_open("B", 500, 280);
    assert(a && b && lge_native(a) != lge_native(b));
    check(a, 320, 240);
    check(b, 500, 280);
    lge_close(b);
    assert(SDL_SetWindowSize(lge_native(a), 400, 300));
    SDL_SyncWindow(lge_native(a));
    check(a, 400, 300);
    lge_close(a);
    return 0;
}
