// Shared canvas runtime. The simulation, drawing list and audio cues come
// from the same Lisp sources as the SBCL Studio preview.
#define _POSIX_C_SOURCE 200809L
#include <SDL3/SDL.h>
#include "../gpu/platform.h"
#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include "spritevm.h"
#include "canvas.h"
#ifdef LGE_CANVAS_TEMPLATE
#include "bundle.h"
#else
#include "assets.h"
static const CanvasLoop *loops;
#endif

static uint32_t screen[CANVAS_H*CANVAS_W];
static CanvasAudio audio;
static SDL_AudioStream *stream;
static SDL_Window *window;
static LgeContext context;
static GLuint texture,program,vao;
static int seed=1,tick;
static bool mute,quit,paused,pointer,keys[SDL_SCANCODE_COUNT];
static bool clickTap;
static int mx=CANVAS_W/2,my=CANVAS_H/2,mouse,taps;
static FILE *record;

static void require(bool ok,const char *why){
    if(!ok){
        const char *error=SDL_GetError();
        fprintf(stderr,"%s: %s%s%s\n",title,why,*error?" / ":"",error);
        exit(1);
    }
}
static void advance(int code){
    if(code<0)require(vm_floats(0,1,seed,0,4)!=NULL,"Miser reset failed");
    else {
        if(record)require(fprintf(record,"%d\n",code)>0,"Writing input trace");
        require(vm_floats(13,code,0,0,4)!=NULL,"Miser step failed");
        ++tick;
    }
    const uint8_t *ops=vm_octets(20,0,CANVAS_BYTES);
    require(ops!=NULL,"Missing canvas command stream");
    CanvasCue cue=canvas_process(screen,ops,CANVAS_BYTES,sprites,SPRITE_COUNT);
    canvas_trigger(&audio,cue,SONG_COUNT);
}
static enum { NONE, VIDEO, AUDIO, STEREO, HASHES } mode;
static void report(void){
    fprintf(mode?stderr:stdout,"seed %d tick %d rgba %016" PRIx64 "\n",seed,tick,canvas_hash(screen));
}
static void save_frame(const char *path){
    SDL_Surface *s=SDL_CreateSurfaceFrom(CANVAS_W,CANVAS_H,SDL_PIXELFORMAT_RGBA32,screen,4*CANVAS_W);
    require(s && SDL_SavePNG(s,path),"Writing PNG");
    SDL_DestroySurface(s);
    report();
}
struct capture { int tick; const char *path; };
static struct capture *shots;
static int nshots;
static void collect(void){
    if(mode==VIDEO)require(fwrite(screen,sizeof screen,1,stdout)==1,"Streaming video");
    if(mode==AUDIO || mode==STEREO){
        float samples[3200];
        for(int i=0;i<1600;i++){
            canvas_stereo(&audio,songs,loops,SONG_COUNT,samples+2*i);
            if(mode==AUDIO)samples[i]=.5f*(samples[2*i]+samples[2*i+1]);
        }
        require(fwrite(samples,mode==AUDIO?6400:12800,1,stdout)==1,"Streaming audio");
    }
    if(mode==HASHES)require(printf("%d %016" PRIx64 "\n",tick,canvas_hash(screen))>0,"Writing hashes");
    for(int i=0;i<nshots;i++)if(tick==shots[i].tick)save_frame(shots[i].path);
}
static int decimal(const char *s,int maximum){
    char *end;
    errno=0;
    long n=strtol(s,&end,10);
    if(errno || end==s || *end || n<0 || n>maximum){
        fprintf(stderr,"Bad decimal number '%s'\n",s);
        exit(2);
    }
    return (int)n;
}
static void replay(const char *path,const char *expected){
    FILE *in=!strcmp(path,"-")?stdin:fopen(path,"r");
    if(!in){perror(path);exit(2);}
    char line[128];
    collect();
    while(fgets(line,sizeof line,in)){
        size_t n=strlen(line);
        require(n<sizeof line-1,"Overlong input line");
        while(n && strchr("\r\n \t",line[n-1]))line[--n]=0;
        if(!n)continue;
        int code=decimal(line,(1<<29)-1);
        require((code&511)<CANVAS_W && ((code>>9)&511)<CANVAS_H,"Pointer outside canvas");
        advance(code);
        collect();
    }
    require(!ferror(in),"Reading input trace");
    if(in!=stdin)fclose(in);
    for(int i=0;i<nshots;i++)require(shots[i].tick<=tick,"Capture after last input");
    report();
    if(mode)require(fflush(stdout)==0,"Finishing stream");
    if(expected){
        char *end;
        errno=0;
        uint64_t want=strtoull(expected,&end,16);
        require(!errno && *expected && !*end && *expected!='-' && want==canvas_hash(screen),"Final frame hash mismatch");
    }
}

static GLuint shader(GLenum kind,const char *src){
    GLuint id=glCreateShader(kind);
    glShaderSource(id,1,&src,NULL);
    glCompileShader(id);
    GLint ok=0;
    glGetShaderiv(id,GL_COMPILE_STATUS,&ok);
    if(!ok){
        char info[512]={0};
        glGetShaderInfoLog(id,sizeof info,NULL,info);
        require(false,info);
    }
    return id;
}
static void open_display(void){
    require(SDL_Init(SDL_INIT_VIDEO),"Starting SDL");
#ifndef LGE_SDL_GPU
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_PROFILE_MASK,SDL_GL_CONTEXT_PROFILE_ES);
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_MAJOR_VERSION,3);
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_MINOR_VERSION,0);
#endif
    window=SDL_CreateWindow(title,CANVAS_W*2,CANVAS_H*2,
                            LGE_WINDOW_FLAGS|SDL_WINDOW_RESIZABLE|SDL_WINDOW_HIGH_PIXEL_DENSITY);
    require(window!=NULL,"Creating window");
    context=lge_create_context(window);
    require(context!=NULL,"Creating graphics device");
#ifndef LGE_SDL_GPU
    SDL_GL_SetSwapInterval(1);
#endif
    GLuint vertex=shader(GL_VERTEX_SHADER,
        "#version 300 es\nout vec2 uv;\nvoid main(){"
        "vec2 v=vec2((gl_VertexID<<1)&2,gl_VertexID&2);"
        "gl_Position=vec4(v*2.-1.,0.,1.);uv=vec2(v.x,1.-v.y);}");
    GLuint fragment=shader(GL_FRAGMENT_SHADER,
        "#version 300 es\nprecision highp float;\nin vec2 uv;"
        "uniform sampler2D atlas;out vec4 color;void main(){color=texture(atlas,uv);}");
    program=glCreateProgram();
    glAttachShader(program,vertex);
    glAttachShader(program,fragment);
    glLinkProgram(program);
    glDeleteShader(vertex);
    glDeleteShader(fragment);
    GLint linked=0;
    glGetProgramiv(program,GL_LINK_STATUS,&linked);
    require(linked,"Linking canvas presenter");
    glUseProgram(program);
    glGenVertexArrays(1,&vao);
    glBindVertexArray(vao);
    glGenTextures(1,&texture);
    glBindTexture(GL_TEXTURE_2D,texture);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_NEAREST);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_NEAREST);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_S,GL_CLAMP_TO_EDGE);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_T,GL_CLAMP_TO_EDGE);
    glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA8,CANVAS_W,CANVAS_H,0,GL_RGBA,GL_UNSIGNED_BYTE,NULL);
    glDisable(GL_DITHER);
    glClearColor(0,0,0,1);
}
static void open_sound(void){
    if(!mute && SDL_InitSubSystem(SDL_INIT_AUDIO)){
        SDL_AudioSpec spec={.format=SDL_AUDIO_F32,.channels=2,.freq=48000};
        stream=SDL_OpenAudioDeviceStream(SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK,&spec,NULL,NULL);
        if(stream)SDL_ResumeAudioStreamDevice(stream);
    }
    if(!mute && !stream)SDL_Log("Playing silently. %s",SDL_GetError());
}
static void close_display(void){
    if(stream)SDL_DestroyAudioStream(stream);
    glDeleteTextures(1,&texture);
    glDeleteVertexArrays(1,&vao);
    glDeleteProgram(program);
    lge_destroy_context(context);
    SDL_DestroyWindow(window);
    SDL_Quit();
}
static void pump(void){
    if(!stream)return;
    // Keep the queue short so effects stay with their game ticks.
    for(int i=0;i<8 && SDL_GetAudioStreamQueued(stream)<2048*8;i++){
        float buffer[1024];
        for(size_t j=0;j<1024;j+=2)canvas_stereo(&audio,songs,loops,SONG_COUNT,buffer+j);
        if(mute)memset(buffer,0,sizeof buffer);
        if(!SDL_PutAudioStreamData(stream,buffer,sizeof buffer))break;
    }
}
static SDL_Rect bounds(int w,int h){
    int iw=w,ih=w*CANVAS_H/CANVAS_W;
    if(ih>h){ih=h;iw=h*CANVAS_W/CANVAS_H;}
    return (SDL_Rect){(w-iw)/2,(h-ih)/2,iw,ih};
}
static void display(void){
    int w,h;
    SDL_GetWindowSizeInPixels(window,&w,&h);
    SDL_Rect r=bounds(w,h);
    if(r.w<1||r.h<1)return;
    glClear(GL_COLOR_BUFFER_BIT);
    glViewport(r.x,h-r.y-r.h,r.w,r.h);
    glTexSubImage2D(GL_TEXTURE_2D,0,0,0,CANVAS_W,CANVAS_H,GL_RGBA,GL_UNSIGNED_BYTE,screen);
    glDrawArrays(GL_TRIANGLES,0,3);
    require(glGetError()==GL_NO_ERROR && lge_swap(window),"Presenting canvas");
}
static int button(SDL_Scancode key){
    switch(key){
        case SDL_SCANCODE_UP: case SDL_SCANCODE_W:return 1;
        case SDL_SCANCODE_RIGHT: case SDL_SCANCODE_D:return 2;
        case SDL_SCANCODE_DOWN: case SDL_SCANCODE_S:return 4;
        case SDL_SCANCODE_LEFT: case SDL_SCANCODE_A:return 8;
        case SDL_SCANCODE_SPACE: case SDL_SCANCODE_RETURN: case SDL_SCANCODE_KP_ENTER:
        case SDL_SCANCODE_Z:return 16;
        case SDL_SCANCODE_LSHIFT: case SDL_SCANCODE_RSHIFT:return 32;
        case SDL_SCANCODE_X: case SDL_SCANCODE_TAB:return 64;
        case SDL_SCANCODE_ESCAPE:return 128;
        case SDL_SCANCODE_Q: case SDL_SCANCODE_C:return 256;
        case SDL_SCANCODE_E: case SDL_SCANCODE_V:return 512;
        default:return 0;
    }
}
static bool aim(float x,float y){
    int w,h;
    SDL_GetWindowSize(window,&w,&h);
    SDL_Rect r=bounds(w,h);
    x-=r.x;y-=r.y;
    if(x<0 || y<0 || x>=r.w || y>=r.h)return false;
    mx=(int)(x*CANVAS_W/r.w);my=(int)(y*CANVAS_H/r.h);
    pointer=true;
    return true;
}
static void event(SDL_Event *e){
    switch(e->type){
        case SDL_EVENT_QUIT:quit=true;break;
        case SDL_EVENT_WINDOW_FOCUS_LOST:
            memset(keys,0,sizeof keys);mouse=taps=0;clickTap=false;paused=true;
            if(stream)SDL_PauseAudioStreamDevice(stream);
            break;
        case SDL_EVENT_WINDOW_FOCUS_GAINED:
            paused=false;
            if(stream)SDL_ResumeAudioStreamDevice(stream);
            break;
        case SDL_EVENT_KEY_DOWN:
        case SDL_EVENT_KEY_UP:{
            SDL_Scancode key=e->key.scancode;
            if(e->key.repeat || (unsigned)key>=SDL_SCANCODE_COUNT)break;
            if((keys[key]=e->type==SDL_EVENT_KEY_DOWN)){
                if(button(key)){pointer=false;taps|=button(key);}
                if(key==SDL_SCANCODE_M)mute=!mute;
                if(key==SDL_SCANCODE_F11)SDL_SetWindowFullscreen(window,!(SDL_GetWindowFlags(window)&SDL_WINDOW_FULLSCREEN));
            }
            break;
        }
        case SDL_EVENT_MOUSE_MOTION:aim(e->motion.x,e->motion.y);break;
        case SDL_EVENT_MOUSE_BUTTON_DOWN:
        case SDL_EVENT_MOUSE_BUTTON_UP:{
            int bit=e->button.button==SDL_BUTTON_LEFT?16:e->button.button==SDL_BUTTON_RIGHT?32:0;
            if(e->type==SDL_EVENT_MOUSE_BUTTON_UP)mouse&=~bit;
            else if(aim(e->button.x,e->button.y)){mouse|=bit;taps|=bit;if(bit==16)clickTap=true;}
            break;
        }
    }
}
static int control(void){
    int flags=taps|mouse;
    taps=0;
    for(int i=0;i<SDL_SCANCODE_COUNT;i++)if(keys[i])flags|=button((SDL_Scancode)i);
    if(clickTap || (mouse&16) || (pointer&&!(flags&16)))flags|=1024;
    clickTap=false;
    return mx+(my<<9)+(flags<<18);
}
static void play(bool smoke,bool standby){
    open_display();
    display();
    // Keep the initial draw visible without spending ticks or opening audio.
    // Forward the wake event so a first key press or click counts in-game.
    if(smoke && standby){
        SDL_Event down;
        SDL_zero(down);
        down.type=SDL_EVENT_KEY_DOWN;
        down.key.scancode=SDL_SCANCODE_SPACE;
        require(SDL_PushEvent(&down),"Injecting standby test");
    }
    while(standby && !quit){
        SDL_Event e;
        require(SDL_WaitEvent(&e),"Waiting for input");
        event(&e);
        if(e.type==SDL_EVENT_WINDOW_EXPOSED || e.type==SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED)display();
        if((e.type==SDL_EVENT_KEY_DOWN && !e.key.repeat) || e.type==SDL_EVENT_MOUSE_BUTTON_DOWN)standby=false;
    }
    if(!quit)open_sound();
    uint64_t now=SDL_GetTicksNS(),next=now+33333333;
    while(!quit){
        SDL_Event e;
        if(paused && !smoke){
            if(SDL_WaitEventTimeout(&e,300))event(&e);
            next=SDL_GetTicksNS()+33333333;
            continue;
        }
        while(SDL_PollEvent(&e))event(&e);
        if(quit || (paused && !smoke))continue;
        now=SDL_GetTicksNS();
        if(now<next){SDL_DelayNS(next-now);continue;}
        if(now-next>100000000)next=now;
        do{
            advance(control());
            next+=33333333;
        }while(now>=next);
        pump();
        display();
        if(smoke && tick>=8){report();break;}
    }
    close_display();
}
static void usage(void){
    puts("Options: --seed N --standby --mute --record FILE --licenses --self-test\n"
         "Headless: --test FILE [--capture TICK PNG]... [--expect HEX] [--video | --audio | --audio-stereo | --hashes]");
}
int main(int argc,char **argv){
#ifdef LGE_CANVAS_TEMPLATE
    if(!load_bundle()){fprintf(stderr,"Invalid LGE Canvas bundle\n");return 1;}
#endif
    const char *trace=NULL,*output=NULL,*expected=NULL;
    bool smoke=false,fixed=false,standby=false;
    shots=calloc((size_t)argc,sizeof *shots);
    require(shots!=NULL,"Allocating captures");
    for(int i=1;i<argc;i++){
        if(!strcmp(argv[i],"--seed") && i+1<argc){seed=decimal(argv[++i],INT_MAX);fixed=true;}
        else if(!strcmp(argv[i],"--standby"))standby=true;
        else if(!mode && !strcmp(argv[i],"--video"))mode=VIDEO;
        else if(!mode && !strcmp(argv[i],"--audio"))mode=AUDIO;
        else if(!mode && !strcmp(argv[i],"--audio-stereo"))mode=STEREO;
        else if(!mode && !strcmp(argv[i],"--hashes"))mode=HASHES;
        else if(!strcmp(argv[i],"--test") && i+1<argc)trace=argv[++i];
        else if(!strcmp(argv[i],"--expect") && i+1<argc)expected=argv[++i];
        else if(!strcmp(argv[i],"--record") && i+1<argc)output=argv[++i];
        else if(!strcmp(argv[i],"--capture") && i+2<argc){
            shots[nshots].tick=decimal(argv[++i],INT_MAX);shots[nshots++].path=argv[++i];
        }else if(!strcmp(argv[i],"--mute"))mute=true;
        else if(!strcmp(argv[i],"--self-test"))smoke=true;
        else if(!strcmp(argv[i],"--licenses")){puts(credits);return 0;}
        else if(!strcmp(argv[i],"--help")){usage();return 0;}
        else{usage();return 2;}
    }
    if((trace&&(smoke||output)) || (!trace&&(nshots||expected||mode))){usage();return 2;}
    if(!trace && !smoke && !fixed)seed=1+(int)(SDL_GetPerformanceCounter()%999999);
    if(output){
        record=fopen(output,"w");
        if(!record){perror(output);return 2;}
        setvbuf(record,NULL,_IOLBF,0);
        printf("Recording seed %d\n",seed);
        fflush(stdout);
    }
    require(init_lisp(),"Loading embedded Miser image");
    advance(-1);
    if(trace)replay(trace,expected);
    else play(smoke,standby);
    if(record)require(fclose(record)==0,"Finishing input trace");
    free(shots);
    return 0;
}
