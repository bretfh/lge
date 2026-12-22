// LGE offline host. The same VM image owns the simulation and embedded resources.
#include <SDL3/SDL.h>
#include "../gpu/platform.h"
#include <stdio.h>
#include <limits.h>
#include <stdlib.h>
#include <math.h>
#include <string.h>
#include "spritevm.h"
struct resource { const char *name,*mime,*hash; int index; size_t length; };
#include "game.h"
#include "credits.h"

enum { RESET, ADVANCE, SPACE, KEY_R, POINTER, VERTICES, PROBE, ASSET, CHECK, KEY, MATRICES, HUD, LOOK, ACTION };
static SDL_Window *window;
static int count,label,w,h,vx,vy,vw,vh;
static float elapsed;
static bool testing,quit,record;
#ifndef LGE_OFFLINE_GRAPH
static GLuint program,vao,vbo;
static GLint clock_uniform;
#endif
static void require(bool ok,const char *reason){
    if(!ok){
        fprintf(stderr,"%s: %s (%s)\n",title,reason,SDL_GetError());
        exit(1);
    }
}
static void game(int op,int n,int x,int y){
    if(record && op<=POINTER){
        require(printf("%d %d %d %d\n",op,n,x,y)>0 && fflush(stdout)==0,"writing replay");
    }
    const float *state=vm_floats(op,n,x,y,4);
    require(state && state[0]>=0 && state[0]<=16384,"Miser game state");
    elapsed=state[1];
    require(state[2]>=0 && state[2]<sizeof labels/sizeof *labels,"invalid status label");
    if(count!=(int)state[0] || label!=(int)state[2] || op==RESET){
        label=(int)state[2];
        count=(int)state[0];
        char caption[512];
#ifdef LGE_OFFLINE_GRAPH
        snprintf(caption,sizeof caption,"%s  /  Offline    ·    %s",title,controls);
#else
        snprintf(caption,sizeof caption,"%s  /  Offline    ·    %d sprites    ·    %s%s%s",
                 title,count,labels[label]?labels[label]:"",labels[label]?"    ·    ":"",controls);
#endif
        SDL_SetWindowTitle(window,caption);
    }
}
static const uint8_t *bytes(const struct resource *r){
    const uint8_t *p=vm_octets(ASSET,r->index,r->length);
    require(p,"embedded asset");
    return p;
}
#ifdef LGE_AUDIO
#include "audio.inc"
#endif
#ifdef LGE_OFFLINE_GRAPH
#include "scene.inc"
GLuint shader(GLenum type,const char *src){
#else
static GLuint shader(GLenum type,const struct resource *r){
#endif
    GLuint id=glCreateShader(type);
#ifdef LGE_OFFLINE_GRAPH
    glShaderSource(id,1,&src,NULL);
#else
    GLint length=(GLint)r->length;
    const char *src=(const char *)bytes(r);
    glShaderSource(id,1,&src,&length);
#endif
    glCompileShader(id);
    GLint ok;glGetShaderiv(id,GL_COMPILE_STATUS,&ok);
    if(!ok){
        char log[2048]={0};
        glGetShaderInfoLog(id,sizeof log,NULL,log);
        require(false,log);
    }
    return id;
}
#ifndef LGE_OFFLINE_GRAPH
static void init_draw(void){
    GLuint v=shader(GL_VERTEX_SHADER,&resources[0]),f=shader(GL_FRAGMENT_SHADER,&resources[1]);
    program=glCreateProgram();
    glAttachShader(program,v);glAttachShader(program,f);glLinkProgram(program);
    glDeleteShader(v);glDeleteShader(f);
    GLint ok;glGetProgramiv(program,GL_LINK_STATUS,&ok);
    require(ok,"linking the LGE program");
    glUseProgram(program);
    glUniform2f(glGetUniformLocation(program,"u_resolution"),WIDTH,HEIGHT);
    clock_uniform=glGetUniformLocation(program,"u_time");
    glGenVertexArrays(1,&vao);glBindVertexArray(vao);
    glGenBuffers(1,&vbo);glBindBuffer(GL_ARRAY_BUFFER,vbo);
    glEnableVertexAttribArray(0);glEnableVertexAttribArray(1);
    glVertexAttribPointer(0,2,GL_FLOAT,GL_FALSE,5*sizeof(float),NULL);
    glVertexAttribPointer(1,3,GL_FLOAT,GL_FALSE,5*sizeof(float),(void*)(2*sizeof(float)));
}
#endif
static void size_window(void){
    SDL_GetWindowSizeInPixels(window,&w,&h);
    float scale=fminf((float)w/WIDTH,(float)h/HEIGHT);
    vw=(int)roundf(WIDTH*scale);vh=(int)roundf(HEIGHT*scale);
    vx=(w-vw)/2;vy=(h-vh)/2;
}
static void input(SDL_Event *e){
    switch(e->type){
    case SDL_EVENT_QUIT: quit=true;break;
    case SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED: size_window();break;
    case SDL_EVENT_KEY_DOWN:
        if(e->key.repeat)break;
#ifdef LGE_OFFLINE_GRAPH
        if(e->key.scancode==SDL_SCANCODE_ESCAPE)quit=true;
#ifdef LGE_PHYSICAL_KEYS
        else game(KEY,e->key.scancode,1,0);
        break;
    case SDL_EVENT_KEY_UP:
        game(KEY,e->key.scancode,0,0);
        break;
    case SDL_EVENT_WINDOW_FOCUS_LOST:
        game(KEY,SDL_SCANCODE_UNKNOWN,0,0);
#else
        else graph_key(e->key.scancode);
#endif
        break;
    case SDL_EVENT_MOUSE_MOTION:
        if(e->motion.state & SDL_BUTTON_RMASK)game(LOOK,(int)roundf(e->motion.xrel),0,0);
        break;
#else
        switch(e->key.scancode){
        case SDL_SCANCODE_ESCAPE: quit=true;break;
        case SDL_SCANCODE_SPACE: game(SPACE,0,0,0);break;
        case SDL_SCANCODE_R: game(KEY_R,0,0,0);break;
        default: game(KEY,e->key.scancode,1,0);break;
        }
        break;
    case SDL_EVENT_KEY_UP:
        if(e->key.scancode!=SDL_SCANCODE_SPACE && e->key.scancode!=SDL_SCANCODE_R &&
           e->key.scancode!=SDL_SCANCODE_ESCAPE)game(KEY,e->key.scancode,0,0);
        break;
#endif
    case SDL_EVENT_MOUSE_BUTTON_DOWN:
        if(e->button.button==SDL_BUTTON_LEFT && vw && vh){
            int ww,wh;SDL_GetWindowSize(window,&ww,&wh);
            if(ww<=0 || wh<=0)break;
            float x=(e->button.x*w/ww-vx)*WIDTH/vw;
            float y=(e->button.y*h/wh-vy)*HEIGHT/vh;
            if(x>=0 && y>=0 && x<WIDTH && y<HEIGHT)game(POINTER,0,(int)x,(int)y);
        }
        break;
    }
}
#ifndef LGE_OFFLINE_GRAPH
static void draw(bool check_click){
    if(vw<=0 || vh<=0)return;
    size_t floats=(size_t)count*CORNERS*5;
    const float *p=count?vm_floats(VERTICES,0,0,0,floats):NULL;
    require(!count || p,"Miser sprite expansion");
    if(check_click && check_center){
        require(count>0,"click produced no sprite");
        const float *end=p+(count-1)*30;
        require(fabsf((end[0]+end[10])/2-WIDTH/2)<1 &&
                fabsf((end[1]+end[11])/2-HEIGHT/2)<1,"click mapped to canvas center");
    }
    glBufferData(GL_ARRAY_BUFFER,floats*sizeof(float),p,GL_STREAM_DRAW);
    glViewport(vx,h-vy-vh,vw,vh);
    glClearColor(background[0],background[1],background[2],1);glClear(GL_COLOR_BUFFER_BIT);
    glUniform1f(clock_uniform,elapsed);
    glDrawArrays(GL_TRIANGLES,0,count*CORNERS);
    require(glGetError()==GL_NO_ERROR,"drawing frame");
}
#endif
static void exercise(SDL_Scancode code){
    SDL_Event e;SDL_zero(e);
    if(code){e.type=SDL_EVENT_KEY_DOWN;e.key.scancode=code;e.key.down=true;}
    else{
        int ww,wh;SDL_GetWindowSize(window,&ww,&wh);
        e.type=SDL_EVENT_MOUSE_BUTTON_DOWN;e.button.button=SDL_BUTTON_LEFT;
        e.button.x=ww/2.f;e.button.y=wh/2.f;
    }
    require(SDL_PushEvent(&e),"test input");
    while(SDL_PollEvent(&e))input(&e);
}
#ifdef LGE_OFFLINE_GRAPH
#include "scene-test.inc"
#else
static void verify(void){
    if(probe){
        const float *a=vm_floats(PROBE,0,0,0,4);
        require(a,"test trajectory");
        for(int i=0;i<4;i++)require(a[i]==reference[i],"SBCL and Miser trajectory disagree");
        fprintf(stderr,"SBCL simulation reference matched\n");
    }
    game(RESET,INITIAL,15,0);
    game(CHECK,0,0,0);
    exercise(SDL_SCANCODE_R);game(CHECK,1,0,0);
    exercise(SDL_SCANCODE_SPACE);game(CHECK,2,0,0);
    exercise(0);game(CHECK,3,0,0);
    draw(true);
    exercise(SDL_SCANCODE_SPACE);game(CHECK,4,0,0);
    for(int i=0;i<120;i++){
        game(ADVANCE,1,0,0);draw(false);
        if(i!=119)require(lge_swap(window),"test swap");
    }
    game(CHECK,5,0,0);
    require(fabsf(elapsed-120.f/RATE)<.001,"simulation clock");
    size_t n=(size_t)w*h,lit=0;
    unsigned char *pixels=calloc(n,4);require(pixels,"pixel buffer");
    glReadPixels(0,0,w,h,GL_RGBA,GL_UNSIGNED_BYTE,pixels);
    require(glGetError()==GL_NO_ERROR,"pixel readback");
    for(size_t i=0;i<n;i++){
        for(int c=0;c<3;c++){
            if(fabsf(pixels[i*4+c]-255*background[c])>4){lit++;break;}
        }
    }
    free(pixels);require(lit>0,"no sprites visible");
    fprintf(stderr,"PASS %s input, 120 frames, %d sprites, %zu lit pixels\n",title,count,lit);
}
#endif
#ifdef TEST_STUDIO
#include "studio-bench.inc"
#endif
int main(int argc,char **argv){
    if(argc==2 && !strcmp(argv[1],"--licenses")){puts(credits);return 0;}
    const size_t total=sizeof resources/sizeof *resources;
    if(argc==2 && !strcmp(argv[1],"--assets")){
        for(size_t i=0;i<total;i++){
            const struct resource *r=&resources[i];
            printf("%s\t%zu\t%s\t%s\n",r->hash,r->length,r->mime,r->name);
        }
        return 0;
    }
    if(argc==3 && !strcmp(argv[1],"--asset")){
        for(size_t i=0;i<total;i++){
            const struct resource *r=&resources[i];
            if(strcmp(argv[2],r->name))continue;
            require(init_lisp(),"embedded Miser world");
            require(fwrite(bytes(r),1,r->length,stdout)==r->length && fflush(stdout)==0,"asset output");
            return 0;
        }
        fprintf(stderr,"Unknown resource: %s\n",argv[2]);
        return 2;
    }
#ifdef TEST_STUDIO
    bool bench=argc==2 && !strcmp(argv[1],"--benchmark");
    if(bench)testing=true;
#endif
    for(int i=1;i<argc;i++){
#ifdef TEST_STUDIO
        if(bench)break;
#endif
        if(!strcmp(argv[i],"--self-test"))testing=true;
        else if(replay && !strcmp(argv[i],"--record"))record=true;
        else{fprintf(stderr,"Usage: %s [--self-test]%s or --licenses | --assets | --asset NAME\n",argv[0],replay?" [--record]":"");return 2;}
    }
    if(record && replay)puts(replay);
    require(init_lisp(),"embedded Miser world");
    require(SDL_Init(SDL_INIT_VIDEO),"SDL video");
#ifndef LGE_SDL_GPU
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_PROFILE_MASK,SDL_GL_CONTEXT_PROFILE_ES);
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_MAJOR_VERSION,3);
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_MINOR_VERSION,0);
    SDL_GL_SetAttribute(SDL_GL_DOUBLEBUFFER,1);
#endif
    window=SDL_CreateWindow(title,WIDTH,HEIGHT,LGE_WINDOW_FLAGS|SDL_WINDOW_RESIZABLE|
                             SDL_WINDOW_HIGH_PIXEL_DENSITY|(testing?SDL_WINDOW_HIDDEN:0));
    require(window,"window");
    LgeContext context=lge_create_context(window);require(context,"Creating graphics device");
    fprintf(stderr,"%s offline / %s / %s\n",title,SDL_GetCurrentVideoDriver(),glGetString(GL_RENDERER));
#ifndef LGE_SDL_GPU
    SDL_GL_SetSwapInterval(testing?0:1);
#endif
    init_draw();size_window();
#ifdef LGE_AUDIO
    init_audio();
#endif
#ifdef TEST_STUDIO
    if(bench)benchmark_scene();
    else
#endif
    if(testing)verify();
    else{
        game(RESET,INITIAL,(int)(SDL_GetPerformanceCounter()&0x3fffffff),0);
        const Uint64 step=1000000000u/RATE;
        Uint64 next=SDL_GetTicksNS();
        while(!quit){
            SDL_Event e;
            while(SDL_PollEvent(&e))input(&e);
            if(quit)break;
            Uint64 now=SDL_GetTicksNS();
            if(now<next){SDL_DelayPrecise(next-now);continue;}
            Uint64 ticks=1+(now-next)/step;
            next+=ticks*step;
            game(ADVANCE,ticks>6?6:(int)ticks,0,0);
            draw(false);require(lge_swap(window),"swap");
        }
    }
#ifdef LGE_OFFLINE_GRAPH
    graph_delete();
#ifdef LGE_AUDIO
    close_audio();
#endif
#else
    glDeleteBuffers(1,&vbo);glDeleteVertexArrays(1,&vao);glDeleteProgram(program);
#endif
    lge_destroy_context(context);SDL_DestroyWindow(window);SDL_Quit();
    return 0;
}
