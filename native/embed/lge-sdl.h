/* SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef LGE_SDL_H
#define LGE_SDL_H
#include <SDL3/SDL.h>
#include <cairo.h>

/* For applications that own the main thread and event loop. Poll SDL
   normally and route each event by window ID. Do not keep the context
   returned by begin across present, resize or destruction. */
typedef struct lge_window lge_window;
lge_window *lge_open(const char *title, int width, int height);
void lge_close(lge_window *);
SDL_Window *lge_native(lge_window *);
cairo_t *lge_begin(lge_window *, int *width, int *height, int *pw, int *ph);
bool lge_present(lge_window *);
bool lge_redraw(lge_window *);
#endif
