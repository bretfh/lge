// The game and editor share the GLES graph, shaders, mesh and instance formats.
// SBCL owns all scene data. Pointers to Lisp arrays live only for one call.
#include <SDL3/SDL.h>
#include "imgui.h"
#include "backends/imgui_impl_sdl3.h"
#include "backends/imgui_impl_opengl3.h"
extern "C" {
#include "graph.h"
#include "spritevm.h"
}
#include <cstdio>
#include <cmath>
#include "studio.h"

static SDL_Window *window;
static SDL_GLContext context;
static bool testing;
float walkMouseX,walkMouseY;
static Uint64 last;
static int (*planner)(int,int,unsigned*);
static unsigned plan[321];

extern "C" {
#ifdef LGE_EMBED_FONTS
extern unsigned char _binary_DejaVuSans_ttf_start[],_binary_DejaVuSans_ttf_end[];
extern unsigned char _binary_DejaVuSans_Bold_ttf_start[],_binary_DejaVuSans_Bold_ttf_end[];
#endif
bool plan_reset(int passes){ return planner(-1,passes,plan)==0; }
int plan_slot(int pass,int mesh){ return planner(pass,mesh,plan); }
const uint32_t *render_plan(){ return plan; }
// Declarations are inline. Studio's skeleton shader accepts affine rows.
const uint8_t *embedded_asset(const char*,size_t*){return nullptr;}
const float *stage_columns(const void*,int){return nullptr;}

GLuint shader(GLenum type,const char *src){
    GLuint id=glCreateShader(type);
    glShaderSource(id,1,&src,nullptr);
    glCompileShader(id);
    GLint ok;
    glGetShaderiv(id,GL_COMPILE_STATUS,&ok);
    if(!ok){
        char log[2048]={};
        glGetShaderInfoLog(id,sizeof log,nullptr,log);
        fprintf(stderr,"Studio shader: %s\n",log);
        glDeleteShader(id);
        return 0;
    }
    return id;
}
int studio_declare(const char *frame){
    json_object *o=json_tokener_parse(frame);
    bool ok=o && graph_accept(o,0,false);
    json_object_put(o);
    return ok;
}
int studio_open(int test,int (*schedule)(int,int,unsigned*)){
    testing=test;
    planner=schedule;
    if(!SDL_Init(SDL_INIT_VIDEO))return 0;
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_PROFILE_MASK,SDL_GL_CONTEXT_PROFILE_ES);
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_MAJOR_VERSION,3);
    SDL_GL_SetAttribute(SDL_GL_DEPTH_SIZE,24);
    window=SDL_CreateWindow("LGE Studio",1440,900,SDL_WINDOW_OPENGL|SDL_WINDOW_RESIZABLE|
        SDL_WINDOW_HIGH_PIXEL_DENSITY|(testing?SDL_WINDOW_HIDDEN:0));
    if(!window)return 0;
    SDL_SetWindowMinimumSize(window,1090,640);
    context=SDL_GL_CreateContext(window);
    if(!context)return 0;
    SDL_GL_SetSwapInterval(0);
    IMGUI_CHECKVERSION();
    ImGui::CreateContext();
    auto &io=ImGui::GetIO();
    io.IniFilename=io.LogFilename=nullptr;
#ifdef LGE_EMBED_FONTS
    ImFontConfig font;
    font.FontDataOwnedByAtlas=false;
    io.Fonts->AddFontFromMemoryTTF(_binary_DejaVuSans_ttf_start,
        int(_binary_DejaVuSans_ttf_end-_binary_DejaVuSans_ttf_start),15,&font);
    io.Fonts->AddFontFromMemoryTTF(_binary_DejaVuSans_Bold_ttf_start,
        int(_binary_DejaVuSans_Bold_ttf_end-_binary_DejaVuSans_Bold_ttf_start),15,&font);
#else
    io.Fonts->AddFontFromFileTTF(FONT_DIR "DejaVuSans.ttf",15);
    io.Fonts->AddFontFromFileTTF(FONT_DIR "DejaVuSans-Bold.ttf",15);
#endif
    style();
    if(!ImGui_ImplSDL3_InitForOpenGL(window,context) || !ImGui_ImplOpenGL3_Init("#version 300 es"))return 0;
    fprintf(stderr,"LGE Studio / %s / %s\n",SDL_GetCurrentVideoDriver(),glGetString(GL_RENDERER));
    last=SDL_GetTicksNS();
    return 1;
}
const char *studio_error(){return SDL_GetError();}
void studio_close(){
    free_model();
    graph_delete();
    ImGui_ImplOpenGL3_Shutdown();
    ImGui_ImplSDL3_Shutdown();
    ImGui::DestroyContext();
    SDL_GL_DestroyContext(context);
    SDL_DestroyWindow(window);
    SDL_Quit();
}
static void event(SDL_Event &e){
    if(e.type==SDL_EVENT_MOUSE_MOTION){walkMouseX+=e.motion.xrel;walkMouseY+=e.motion.yrel;}
    ImGui_ImplSDL3_ProcessEvent(&e);
    if(e.type==SDL_EVENT_QUIT || e.type==SDL_EVENT_WINDOW_CLOSE_REQUESTED)quitRequested=true;
    if(e.type==SDL_EVENT_WINDOW_FOCUS_LOST)lostFocus=true;
}
extern "C" int studio_art_playing();
extern "C" int studio_sound_playing();
extern "C" int studio_pixel_playing();
extern "C" int studio_canvas_playing();
extern "C" int studio_walk_playing();
float studio_begin(int running){
    running |= studio_art_playing() || studio_sound_playing() || studio_pixel_playing() || studio_canvas_playing() || studio_walk_playing();
    SDL_Event e;
    walkMouseX=walkMouseY=0;
    // Sleep once tooltips and hover feedback have settled. An SDL event
    // wakes the editor immediately. No idle redraw, even on a fast display.
    static Uint64 awakeUntil=0;
    if(!testing){
        if(running)awakeUntil=SDL_GetTicksNS()+500000000;
        if(!running && !ImGui::GetIO().WantTextInput){
            bool idle=SDL_GetTicksNS()>awakeUntil;
            if(SDL_WaitEventTimeout(&e,idle?500:35)){
                event(e);awakeUntil=SDL_GetTicksNS()+500000000;
            }else if(idle)return -1;
        }
        Uint64 now=SDL_GetTicksNS();
        if(now-last<16666666) SDL_DelayNS(16666666-(now-last));
    }
    while(SDL_PollEvent(&e))event(e);
    Uint64 now=SDL_GetTicksNS();
    float dt=testing?1.f/60.f:fminf(.1f,float(now-last)/1e9f);
    last=now;
    ImGui_ImplOpenGL3_NewFrame();
    ImGui_ImplSDL3_NewFrame();
    ImGui::NewFrame();
    return dt;
}
int studio_end(const char *capture){
    ImGui::Render();
    auto scale=ImGui::GetIO().DisplayFramebufferScale;
    int w,h;
    SDL_GetWindowSizeInPixels(window,&w,&h);
    if(!w || !h)return 1;
    glDisable(GL_SCISSOR_TEST);
    glClearColor(.07f,.085f,.11f,1);
    glClear(GL_COLOR_BUFFER_BIT);
    int x=roundf(view.x*scale.x),y=roundf(view.y*scale.y);
    int vw=roundf(view.z*scale.x),vh=roundf(view.w*scale.y);
    glEnable(GL_SCISSOR_TEST);
    glScissor(x,h-y-vh,vw,vh);
    bool ok=graph_ready() && graph_draw(x,h-y-vh,vw,vh);
    glDisable(GL_SCISSOR_TEST);
    ImGui_ImplOpenGL3_RenderDrawData(ImGui::GetDrawData());
    if(*capture){
        SDL_Surface *s=SDL_CreateSurface(w,h,SDL_PIXELFORMAT_RGBA32);
        if(!s)return 0;
        glReadPixels(0,0,w,h,GL_RGBA,GL_UNSIGNED_BYTE,s->pixels);
        ok=ok && SDL_FlipSurface(s,SDL_FLIP_VERTICAL) && SDL_SavePNG(s,capture);
        SDL_DestroySurface(s);
    }
    return ok && glGetError()==GL_NO_ERROR && SDL_GL_SwapWindow(window);
}
}

// Exercise the real SDL queue and ImGui backend in a hidden test window.
extern "C" int studio_event(int kind,int code,int x,int y,const char *text){
    if(!testing)return 0;
    SDL_Event e={};
    SDL_WindowID id=SDL_GetWindowID(window);
    switch(kind){
    case 0:
        e.type=SDL_EVENT_MOUSE_MOTION;e.motion.windowID=id;e.motion.x=x;e.motion.y=y;
        break;
    case 1:case 2:
        e.type=kind==1?SDL_EVENT_MOUSE_BUTTON_DOWN:SDL_EVENT_MOUSE_BUTTON_UP;
        e.button.windowID=id;e.button.down=kind==1;e.button.button=code;e.button.x=x;e.button.y=y;
        break;
    case 3:case 4:
        e.type=kind==3?SDL_EVENT_KEY_DOWN:SDL_EVENT_KEY_UP;
        e.key.windowID=id;e.key.down=kind==3;e.key.scancode=static_cast<SDL_Scancode>(code);
        e.key.mod=x?SDL_KMOD_CTRL:SDL_KMOD_NONE;
        e.key.key=SDL_GetKeyFromScancode(e.key.scancode,e.key.mod,false);
        break;
    case 5:
        e.type=SDL_EVENT_TEXT_INPUT;e.text.windowID=id;e.text.text=text;
        // SDL consumes the caller's text during event handling.
        event(e);return 1;
    case 6:
        e.type=SDL_EVENT_WINDOW_FOCUS_LOST;e.window.windowID=id;
        break;
    case 7:
        e.type=SDL_EVENT_MOUSE_WHEEL;e.wheel.windowID=id;e.wheel.y=y;e.wheel.integer_y=y;
        break;
    default:return 0;
    }
    return SDL_PushEvent(&e);
}
