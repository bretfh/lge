#pragma once
#include <SDL3/SDL.h>
#ifdef LGE_SDL_GPU
#include "commands.h"
#define LGE_WINDOW_FLAGS 0
typedef SDL_GPUDevice *LgeContext;
#define lge_create_context lge_open
#define lge_swap lge_present
static inline void lge_destroy_context(LgeContext c){if(c)lge_close();}
#else
#include <GLES3/gl3.h>
#define LGE_WINDOW_FLAGS SDL_WINDOW_OPENGL
typedef SDL_GLContext LgeContext;
#define lge_create_context SDL_GL_CreateContext
#define lge_swap SDL_GL_SwapWindow
#define lge_destroy_context SDL_GL_DestroyContext
#endif
