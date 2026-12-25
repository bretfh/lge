/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "lge-sdl.h"

struct lge_window {
    SDL_Window *window;
    cairo_surface_t *surface;
    cairo_t *context;
};

lge_window *lge_open(const char *title, int width, int height)
{
    if (!SDL_InitSubSystem(SDL_INIT_VIDEO)) return NULL;
    lge_window *host = SDL_calloc(1, sizeof *host);
    if (host) {
        host->window = SDL_CreateWindow(title, width, height,
            SDL_WINDOW_RESIZABLE | SDL_WINDOW_HIGH_PIXEL_DENSITY);
        if (host->window && SDL_StartTextInput(host->window)) return host;
        if (host->window) SDL_DestroyWindow(host->window);
        SDL_free(host);
    }
    SDL_QuitSubSystem(SDL_INIT_VIDEO);
    return NULL;
}

void lge_close(lge_window *host)
{
    if (!host) return;
    if (host->context) cairo_destroy(host->context);
    if (host->surface) cairo_surface_destroy(host->surface);
    SDL_DestroyWindow(host->window);
    SDL_free(host);
    SDL_QuitSubSystem(SDL_INIT_VIDEO);
}

SDL_Window *lge_native(lge_window *host)
{
    return host->window;
}

cairo_t *lge_begin(lge_window *host, int *w, int *h, int *pw, int *ph)
{
    if (host->context || !SDL_GetWindowSize(host->window, w, h) ||
        !SDL_GetWindowSizeInPixels(host->window, pw, ph) ||
        *w <= 0 || *h <= 0 || *pw <= 0 || *ph <= 0) return NULL;
    cairo_surface_t *s = host->surface;
    if (!s || cairo_image_surface_get_width(s) != *pw ||
        cairo_image_surface_get_height(s) != *ph) {
        s = cairo_image_surface_create(CAIRO_FORMAT_ARGB32, *pw, *ph);
        if (cairo_surface_status(s) != CAIRO_STATUS_SUCCESS) {
            cairo_surface_destroy(s);
            return NULL;
        }
        if (host->surface) cairo_surface_destroy(host->surface);
        host->surface = s;
    }
    cairo_surface_set_device_scale(s, (double)*pw / *w, (double)*ph / *h);
    cairo_t *cr = cairo_create(s);
    if (cairo_status(cr) != CAIRO_STATUS_SUCCESS) {
        cairo_destroy(cr);
        return NULL;
    }
    host->context = cr;
    return cr;
}

bool lge_redraw(lge_window *host)
{
    cairo_surface_t *src = host->surface;
    if (!src || host->context) return false;
    SDL_Surface *dst = SDL_GetWindowSurface(host->window);
    if (!dst || dst->w != cairo_image_surface_get_width(src) ||
        dst->h != cairo_image_surface_get_height(src)) return false;
    cairo_surface_flush(src);
    if (!SDL_LockSurface(dst)) return false;
    bool ok = SDL_ConvertPixels(dst->w, dst->h, SDL_PIXELFORMAT_ARGB8888,
        cairo_image_surface_get_data(src), cairo_image_surface_get_stride(src),
        dst->format, dst->pixels, dst->pitch);
    SDL_UnlockSurface(dst);
    return ok && SDL_UpdateWindowSurface(host->window);
}

bool lge_present(lge_window *host)
{
    if (!host->context) return false;
    bool ok = cairo_status(host->context) == CAIRO_STATUS_SUCCESS;
    cairo_destroy(host->context);
    host->context = NULL;
    return ok && lge_redraw(host);
}
