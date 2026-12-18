/* LGE native sprite and graph client. The server owns game state and shader source.
   Connect only to the chosen loopback game port. */
#include <SDL3/SDL.h>
#include <GLES3/gl3.h>
#include <libsoup/soup.h>
#include <json-c/json.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "schema.h"
#include "graph.h"
#include "sound.h"
#include "spritevm.h"

typedef struct json_object Json;
#define FIELD json_object_object_get
#define AT json_object_array_get_idx
#define LIMIT 16384

static SDL_Window *window;
static SoupWebsocketConnection *ws;
static GLuint program,buffer;
static GLint resolution,clock_loc;
static int width,height,count,draws,updates,seq,links;
static int vx,vy,vw,vh;
static float clear[3],stamp;
static bool hello,ready,testing,quit,failed,dirty,dart;
static Json *programs;
static char *selected;
static Uint64 last_scene;
static const char *shot;
static uint64_t expansion_ns;
static int first_count=-1;
static bool observed_click,orrery,stage,graph_mode;
static int port;
static int look_seq;

static void fail(const char *reason) {
    fprintf(stderr,"Native client: %s\n",reason);
    failed=quit=true;
}

static const char *str(Json *obj,const char *key) {
    Json *v=FIELD(obj,key);
    return json_object_is_type(v,json_type_string)?json_object_get_string(v):"";
}

GLuint shader(GLenum type,const char *source) {
    GLuint id=glCreateShader(type);
    GLint ok;
    glShaderSource(id,1,&source,NULL);
    glCompileShader(id);
    glGetShaderiv(id,GL_COMPILE_STATUS,&ok);
    if (!ok) {
        char log[2048]={0};
        glGetShaderInfoLog(id,sizeof log,NULL,log);
        fprintf(stderr,"Shader compile: %s\n",log);
        glDeleteShader(id);
        return 0;
    }
    return id;
}

static void link_scene(void) {
    if (!selected || !programs) return;
    for (size_t i=0;i<json_object_array_length(programs);i++) {
        Json *p=AT(programs,i);
        if (strcmp(selected,str(p,"name"))) continue;
        GLuint v=shader(GL_VERTEX_SHADER,str(p,"vertex"));
        GLuint f=shader(GL_FRAGMENT_SHADER,str(p,"fragment"));
        GLuint next=glCreateProgram();
        GLint ok=0;
        if (v && f) {
            glAttachShader(next,v); glAttachShader(next,f);
            glLinkProgram(next);
            glGetProgramiv(next,GL_LINK_STATUS,&ok);
        }
        glDeleteShader(v); glDeleteShader(f);
        if (!ok) {
            char log[2048]={0};
            glGetProgramInfoLog(next,sizeof log,NULL,log);
            fprintf(stderr,"Program %s failed: %s\n",selected,log);
            glDeleteProgram(next);
            if (!program) fail("no usable shader");
            return;
        }
        glUseProgram(next);
        if (program) glDeleteProgram(program);
        program=next;
        resolution=glGetUniformLocation(program,"u_resolution");
        clock_loc=glGetUniformLocation(program,"u_time");
        printf("LGE shader %s linked (%d)\n",selected,++links);
        dirty=true;
        return;
    }
    fail("selected shader missing");
}

static void scene(Json *obj) {
    if (!width || !program) {fail("scene before config and shader");return;}
    int n=json_object_get_int(FIELD(obj,"count"));
    if (n<0 || n>LIMIT) {fail("sprite limit exceeded");return;}
    gsize a,b;
    guchar *packed=g_base64_decode(str(obj,"packed"),&a);
    guchar *tints=g_base64_decode(str(obj,"tint"),&b);
    if (a!=8u*n || b!=4u*n) fail("invalid packed scene length");
    else if (n) {
        Uint64 start=SDL_GetTicksNS();
        const float *data=vertices(packed,tints,n,width,height,dart);
        expansion_ns+=SDL_GetTicksNS()-start;
        if (!data) fail("Miser expansion failed");
        else {
            glBindBuffer(GL_ARRAY_BUFFER,buffer);
            glBufferData(GL_ARRAY_BUFFER,n*(dart?15:30)*sizeof(float),data,GL_STREAM_DRAW);
            if (testing && !dart && n>first_count && first_count>0) {
                const float *last=data+(n-1)*30;
                float x=(last[0]+last[10])*.5f, y=(last[1]+last[11])*.5f;
                if (fabsf(x-width*.5f)<20 && fabsf(y-height*.5f)<20) observed_click=true;
            }
        }
    }
    g_free(packed); g_free(tints);
    if (failed) return;
    if (first_count<0) first_count=n;
    if (!updates || count!=n) {
        char title[160];
        snprintf(title,sizeof title,"LGE native   /   %s   /   %d sprites     ·     Click add   Space gravity   R shuffle   Esc quit",selected,n);
        SDL_SetWindowTitle(window,title);
        printf("Scene %dx%d, %d sprites\n",width,height,n);
    }
    count=n; stamp=(float)json_object_get_double(FIELD(obj,"time"));
    updates++; last_scene=SDL_GetTicks(); dirty=true;
}

static void receive(SoupWebsocketConnection *conn,gint kind,GBytes *bytes,gpointer unused) {
    (void)unused;
    if (quit) return;
    if (kind!=SOUP_WEBSOCKET_DATA_TEXT) {fail("expected an LGE JSON frame");return;}
    gsize len;
    const char *data=g_bytes_get_data(bytes,&len);
    struct json_tokener *reader=json_tokener_new();
    Json *o=json_tokener_parse_ex(reader,data,(int)len);
    json_tokener_free(reader);
    if (!json_object_is_type(o,json_type_object)) {json_object_put(o);fail("invalid frame");return;}
    const char *type=str(o,"type");
    if (!strcmp(type,"welcome")) {
        int64_t schema=json_object_get_int64(FIELD(o,"schema"));
        if (hello || schema!=LGE_SCHEMA) fail("incompatible LGE schema, rebuild the native client");
        else {
            char reply[96];
            snprintf(reply,sizeof reply,"{\"type\":\"hello\",\"schema\":%u}",LGE_SCHEMA);
            soup_websocket_connection_send_text(conn,reply);
            hello=true;
            printf("Handshake schema %u\n",LGE_SCHEMA);
        }
    } else if (!strcmp(type,"fault")) fail(str(o,"detail"));
    else if (!hello) fail("expected welcome");
    else if (graph_mode) {
        if(orrery)sound_accept(o,port);
        if (!graph_accept(o,port,stage)) fail("cannot apply render frame");
        if (graph_ready() && (!stage || pose_uploads)) {
            width=canvas_w;height=canvas_h;
            last_scene=SDL_GetTicks();updates++;dirty=true;
        }
    }
    else if (!strcmp(type,"shaders")) {
        Json *list=FIELD(o,"programs");
        if (!json_object_is_type(list,json_type_array)) fail("invalid program list");
        else {
            json_object_put(programs);
            programs=json_object_get(list);
            link_scene();
        }
    } else if (!strcmp(type,"config")) {
        width=json_object_get_int(FIELD(o,"width"));height=json_object_get_int(FIELD(o,"height"));
        Json *rgb=FIELD(o,"clear");
        if (width<=0 || height<=0 || width>16384 || height>16384 ||
            !json_object_is_type(rgb,json_type_array) || json_object_array_length(rgb)<3)
            fail("invalid sprite config");
        else {
            for(int i=0;i<3;i++)clear[i]=(float)json_object_get_double(AT(rgb,i));
            bool next_dart=!strcmp(str(o,"shape"),"dart");
            if (next_dart!=dart) count=0;
            dart=next_dart;
            g_free(selected); selected=g_strdup(str(o,"program"));
            link_scene();
        }
    } else if (!strcmp(type,"scene")) scene(o);
    json_object_put(o);
}

static void disconnected(SoupWebsocketConnection *conn,gpointer unused) {
    (void)unused;
    if (quit) return;
    unsigned code=soup_websocket_connection_get_close_code(conn);
    if (!testing && draws && (code==SOUP_WEBSOCKET_CLOSE_NORMAL ||
                              code==SOUP_WEBSOCKET_CLOSE_GOING_AWAY ||
                              code==SOUP_WEBSOCKET_CLOSE_NO_STATUS)) {
        quit=true;
        return;
    }
    fprintf(stderr,"WebSocket close code %u\n",code);
    fail("server disconnected");
}

static void connected(GObject *session,GAsyncResult *result,gpointer unused) {
    (void)unused;
    GError *err=NULL;
    ws=soup_session_websocket_connect_finish(SOUP_SESSION(session),result,&err);
    if (!ws) {fail(err->message);g_error_free(err);return;}
    g_signal_connect(ws,"message",G_CALLBACK(receive),NULL);
    g_signal_connect(ws,"closed",G_CALLBACK(disconnected),NULL);
    soup_websocket_connection_set_max_incoming_payload_size(ws,1024*1024);
}

static void act(const char *name,bool down,float x,float y) {
    if (!ready || !ws || soup_websocket_connection_get_state(ws)!=SOUP_WEBSOCKET_STATE_OPEN) return;
    Json *o=json_object_new_object();
    json_object_object_add(o,"type",json_object_new_string("act"));
    json_object_object_add(o,"name",json_object_new_string(name));
    const char *action=graph_action(name);
    if (action) json_object_object_add(o,"action",json_object_new_string(action));
    json_object_object_add(o,"down",json_object_new_boolean(down));
    json_object_object_add(o,"seq",json_object_new_int(++seq));
    json_object_object_add(o,"x",json_object_new_double(x));
    json_object_object_add(o,"y",json_object_new_double(y));
    soup_websocket_connection_send_text(ws,json_object_to_json_string_ext(o,JSON_C_TO_STRING_PLAIN));
    json_object_put(o);
}

static void turn(float dx,float dy) {
    if (!ready || !ws || soup_websocket_connection_get_state(ws)!=SOUP_WEBSOCKET_STATE_OPEN)return;
    Json *o=json_object_new_object();
    json_object_object_add(o,"type",json_object_new_string("look"));
    json_object_object_add(o,"dx",json_object_new_double(dx));
    json_object_object_add(o,"dy",json_object_new_double(dy));
    json_object_object_add(o,"buttons",json_object_new_int(2));
    json_object_object_add(o,"seq",json_object_new_int(++look_seq));
    soup_websocket_connection_send_text(ws,json_object_to_json_string_ext(o,JSON_C_TO_STRING_PLAIN));
    json_object_put(o);
}

static void input(SDL_Event *e) {
    switch(e->type) {
    case SDL_EVENT_QUIT: quit=true;break;
    case SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED:
    case SDL_EVENT_WINDOW_EXPOSED:dirty=true;break;
    case SDL_EVENT_KEY_DOWN:
    case SDL_EVENT_KEY_UP:
        if (e->key.repeat) break;
        switch(e->key.scancode) {
        case SDL_SCANCODE_ESCAPE: quit=true;break;
        case SDL_SCANCODE_SPACE: act("Space",e->key.down,0,0);break;
        case SDL_SCANCODE_LEFT: act("ArrowLeft",e->key.down,0,0);break;
        case SDL_SCANCODE_RIGHT: act("ArrowRight",e->key.down,0,0);break;
        case SDL_SCANCODE_UP: act("ArrowUp",e->key.down,0,0);break;
        case SDL_SCANCODE_DOWN: act("ArrowDown",e->key.down,0,0);break;
        default:
            if(e->key.scancode>=SDL_SCANCODE_A && e->key.scancode<=SDL_SCANCODE_Z){
                char code[]="KeyA";
                code[3]+=(e->key.scancode-SDL_SCANCODE_A);
                act(code,e->key.down,0,0);
            }
            break;
        }
        break;
    case SDL_EVENT_MOUSE_MOTION:
        if (graph_mode && (e->motion.state & SDL_BUTTON_RMASK))turn(e->motion.xrel,e->motion.yrel);
        break;
    case SDL_EVENT_MOUSE_BUTTON_DOWN:
    case SDL_EVENT_MOUSE_BUTTON_UP:
        if (e->button.button==SDL_BUTTON_LEFT && vw && vh) {
            int w,h,pw,ph;
            SDL_GetWindowSize(window,&w,&h);
            SDL_GetWindowSizeInPixels(window,&pw,&ph);
            if (w<=0 || h<=0) break;
            float x=(e->button.x*pw/w-vx)*width/vw;
            float y=(e->button.y*ph/h-vy)*height/vh;
            if (x>=0 && y>=0 && x<width && y<height) act("pointer",e->button.down,x,y);
        }
    }
}

static void inject(SDL_Scancode key) {
    SDL_Event e; SDL_zero(e);
    for(int down=1;down>=0;down--) {
        if (key) {
            e.type=down?SDL_EVENT_KEY_DOWN:SDL_EVENT_KEY_UP;
            e.key.windowID=SDL_GetWindowID(window);e.key.down=down;e.key.scancode=key;e.key.repeat=false;
            e.key.key=SDL_GetKeyFromScancode(key,0,false);
        } else {
            int w,h;
            SDL_GetWindowSize(window,&w,&h);
            e.type=down?SDL_EVENT_MOUSE_BUTTON_DOWN:SDL_EVENT_MOUSE_BUTTON_UP;
            e.button.windowID=SDL_GetWindowID(window);e.button.button=SDL_BUTTON_LEFT;e.button.down=down;
            e.button.x=w*.5f;e.button.y=h*.5f;
            if(graph_mode){ // Orrery More or Stage Arm, in offscreen target coordinates
                int pw,ph;SDL_GetWindowSizeInPixels(window,&pw,&ph);
                e.button.x=(vx+vw*(stage?92.f:68.f)/640)*w/pw;
                e.button.y=(vy+vh*138.f/360)*h/ph;
            }
        }
        if (!SDL_PushEvent(&e)) fail(SDL_GetError());
    }
}

static void check_pixels(int w,int h) {
    size_t size=(size_t)w*h;
    unsigned char *pixels=g_malloc(4*size);
    glReadPixels(0,0,w,h,GL_RGBA,GL_UNSIGNED_BYTE,pixels);
    int lit=0,cyan=0;
    for(size_t i=0;i<size;i++) {
        if(pixels[4*i]>35 || pixels[4*i+2]>35)lit++;
        if(pixels[4*i]<3 && pixels[4*i+1]>252 && pixels[4*i+2]>252)cyan++;
    }
    // Stage's upper arm is above the moving cubes, clear of the HUD and
    // menu. Compare two samples here before sending any camera input.
    if(stage && draws<=16){
        static unsigned char *first;
        static int initial_w,initial_h;
        if(!first){
            first=g_memdup2(pixels,4*size);initial_w=w;initial_h=h;
        }else{
            int changed=0;
            if(w==initial_w && h==initial_h && view_changes==1){
                for(int y=vy+vh*54/100;y<vy+vh*75/100;y++)
                    for(int x=vx+vw*32/100;x<vx+vw*68/100;x++){
                        size_t i=4*((size_t)y*w+x);
                        if(memcmp(first+i,pixels+i,3))changed++;
                    }
            }
            g_clear_pointer(&first,g_free);
            printf("Stage upper arm: %d changed pixels with fixed camera\n",changed);
            if(changed<100)fail("Stage arm did not move");
        }
    }
    if (testing && !graph_mode) {
        printf("Shader readback %d: %d cyan pixels\n",links,cyan);
        if (draws==30 && (links!=2 || cyan<150)) fail("live shader replacement");
        if (draws==75 && (links!=3 || cyan)) fail("original shader restoration");
        shot=draws==30?"output/miser/test/live.png":"output/miser/test/frame.png";
    }
    printf("OpenGL readback: %d colored pixels\n",lit);
    if (lit<150) fail("empty framebuffer");
    if (shot) {
        SDL_Surface *s=SDL_CreateSurfaceFrom(w,h,SDL_PIXELFORMAT_RGBA32,pixels,w*4);
        if (!s || !SDL_FlipSurface(s,SDL_FLIP_VERTICAL) || !SDL_SavePNG(s,shot)) fail(SDL_GetError());
        SDL_DestroySurface(s);
    }
    g_free(pixels);
}

static void render(void) {
    int w,h;
    SDL_GetWindowSizeInPixels(window,&w,&h);
    if (w<=0 || h<=0 || !updates) return;
    float scale=fminf((float)w/width,(float)h/height);
    vw=(int)roundf(width*scale);vh=(int)roundf(height*scale);
    vx=(w-vw)/2;vy=(h-vh)/2;
    if (graph_mode) {
        if(!graph_draw(vx,h-vy-vh,vw,vh)){fail("render pass failed");return;}
        if(testing && stage && draws==16){
            shot="output/miser/test/stage-wave.png";
            check_pixels(w,h);
        }
        if(testing && (draws==4 || draws==42)) {
            shot=stage?(draws==4?"output/miser/test/stage.png":"output/miser/test/stage-moved.png"):draws==4?"output/miser/test/orrery.png":"output/miser/test/orrery-moved.png";
            check_pixels(w,h);
        }
    } else {
    glViewport(vx,h-vy-vh,vw,vh);
    glClearColor(clear[0],clear[1],clear[2],1);glClear(GL_COLOR_BUFFER_BIT);
    glUniform2f(resolution,width,height);glUniform1f(clock_loc,stamp);
    glDrawArrays(GL_TRIANGLES,0,count*(dart?3:6));
    if (testing && (draws==30 || draws==75))check_pixels(w,h);
    }
    if (glGetError()!=GL_NO_ERROR) {fail("GL error");return;}
    if (!SDL_GL_SwapWindow(window)) {fail(SDL_GetError());return;}
    dirty=false;draws++;
    if (!ready) {
        soup_websocket_connection_send_text(ws,"{\"type\":\"ready\",\"frames\":1}");
        ready=true;
    }
    if (testing && graph_mode) {
        if(draws==(stage?18:6))inject(SDL_SCANCODE_W);
        if(draws==(stage?22:12))inject(SDL_SCANCODE_Q);
        if(draws==(stage?26:18)){
            SDL_Event e;SDL_zero(e);
            e.type=SDL_EVENT_MOUSE_MOTION;e.motion.state=SDL_BUTTON_RMASK;e.motion.xrel=135;
            e.motion.windowID=SDL_GetWindowID(window);SDL_PushEvent(&e);
        }
        if(draws==(stage?31:25))inject(0);
        if(draws==50)inject(stage?0:SDL_SCANCODE_SPACE);
        if(draws>=60){
            printf("Graph: %d passes, %d world instances, %d camera matrices, %d look events\n",
                   pass_count,world_count,view_changes,look_seq);
            if(stage){
                printf("Stage: %d layers, %d pose uploads, %d shader sets\n",array_layers,pose_uploads,shader_sets);
                if(array_layers!=32 || pose_uploads<20 || pass_count!=7 || world_count!=3 ||
                   view_changes<4 || !look_seq || shader_sets<2)fail("Stage input or render verification");
                else quit=true;
                return;
            }
            printf("WAV test: %d clips, %d plays\n",clips_loaded,plays);
            if(clips_loaded!=3 || plays==0)fail("Orrery sound check");
            if(shader_sets<2 || pass_count!=6 || world_count!=129 || view_changes<4 || !look_seq)fail("Orrery input verification");
            else quit=true;
        }
    } else if (testing) {
        if (draws==3) inject(SDL_SCANCODE_R);
        if (draws==10) inject(SDL_SCANCODE_SPACE);
        if (draws==15) inject(0);
        if (draws==45) inject(SDL_SCANCODE_SPACE);
        if (draws>=90) {
            if (!observed_click || count!=first_count+1 || seq!=8) fail("server input check");
            else quit=true;
        }
    }
}

int main(int argc,char **argv) {
    setvbuf(stdout,NULL,_IOLBF,0);
    if ((argc!=3 && argc!=4) || (argc==4 && strcmp(argv[3],"--test"))) {
        fprintf(stderr,"Usage: %s PORT bounce|orrery|stage [--test]\n",argv[0]);
        return 2;
    }
    char *end;
    long requested=strtol(argv[1],&end,10);
    if (*end || requested<1 || requested>65535) {fprintf(stderr,"Invalid port\n");return 2;}
    port=(int)requested;
    testing=argc==4;
    orrery=!strcmp(argv[2],"orrery");
    stage=!strcmp(argv[2],"stage");
    if (!orrery && !stage && strcmp(argv[2],"bounce"))return 2;
    if (!init_lisp()) {fail("cannot boot embedded Miser world");return 1;}
    if (testing)SDL_SetHint(SDL_HINT_AUDIO_DRIVER,"dummy");
    if (!SDL_Init(SDL_INIT_VIDEO)) {fail(SDL_GetError());return 1;}
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_PROFILE_MASK,SDL_GL_CONTEXT_PROFILE_ES);
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_MAJOR_VERSION,3);
    SDL_GL_SetAttribute(SDL_GL_CONTEXT_MINOR_VERSION,0);
    SDL_GL_SetAttribute(SDL_GL_DOUBLEBUFFER,1);
    graph_mode=orrery || stage;
    const char *title=stage?"LGE native  /  Stage    ·    Right drag to orbit    W/S zoom    Q/E height    Esc quit":orrery?"LGE native  /  Orrery    ·    Right drag to orbit    W/S zoom    Q/E height    Space pause    Esc quit":"LGE native";
    window=SDL_CreateWindow(title,graph_mode?1280:960,graph_mode?720:540,SDL_WINDOW_OPENGL|SDL_WINDOW_RESIZABLE|
                            SDL_WINDOW_HIGH_PIXEL_DENSITY|(testing?SDL_WINDOW_HIDDEN:0));
    if (!window) {fail(SDL_GetError());return 1;}
    SDL_GLContext context=SDL_GL_CreateContext(window);
    if (!context) {fail(SDL_GetError());return 1;}
    printf("SDL3 %s / %s / %s\n",SDL_GetCurrentVideoDriver(),glGetString(GL_VERSION),glGetString(GL_RENDERER));
    SDL_GL_SetSwapInterval(testing?0:1);
    GLuint vao;
    glGenVertexArrays(1,&vao);glBindVertexArray(vao);
    glGenBuffers(1,&buffer);glBindBuffer(GL_ARRAY_BUFFER,buffer);
    glEnableVertexAttribArray(0);glEnableVertexAttribArray(1);
    glVertexAttribPointer(0,2,GL_FLOAT,GL_FALSE,5*sizeof(float),NULL);
    glVertexAttribPointer(1,3,GL_FLOAT,GL_FALSE,5*sizeof(float),(const void *)(2*sizeof(float)));
    SoupSession *session=soup_session_new();
    soup_session_set_proxy_resolver(session,NULL);
    char endpoint[64];
    snprintf(endpoint,sizeof endpoint,"ws://127.0.0.1:%d/",port);
    SoupMessage *request=soup_message_new("GET",endpoint);
    soup_message_set_flags(request,SOUP_MESSAGE_NO_REDIRECT);
    soup_session_websocket_connect_async(session,request,NULL,NULL,G_PRIORITY_DEFAULT,NULL,connected,NULL);
    const Uint64 started=SDL_GetTicks();
    last_scene=started;
    while (!quit) {
        for(int i=0;i<12 && !quit && g_main_context_iteration(NULL,FALSE);i++) {}
        SDL_Event e;
        while (SDL_PollEvent(&e)) input(&e);
        if (!quit && dirty && updates) render();
        Uint64 now=SDL_GetTicks();
        if ((!ready && now-last_scene>10000) || (testing && now-started>15000)) fail("scene timeout");
        if (!quit) SDL_Delay(2);
    }
    if (graph_mode) printf("%s: %d frames, %d updates, %d actions\n",failed?"FAIL":testing?"PASS":"Closed",draws,updates,seq);
    else printf("%s: %d frames, %d scenes, %d actions, %.1f us/scene in Miser\n",
           failed?"FAIL":testing?"PASS":"Closed",draws,updates,seq,
           updates?(double)expansion_ns/(1000.0*updates):0);
    if (ws && soup_websocket_connection_get_state(ws)==SOUP_WEBSOCKET_STATE_OPEN)
        soup_websocket_connection_close(ws,SOUP_WEBSOCKET_CLOSE_NORMAL,NULL);
    g_clear_object(&ws);g_object_unref(request);g_object_unref(session);
    json_object_put(programs);g_free(selected);
    sound_delete();
    graph_delete();
    glDeleteBuffers(1,&buffer);glDeleteVertexArrays(1,&vao);glDeleteProgram(program);
    SDL_GL_DestroyContext(context);SDL_DestroyWindow(window);SDL_Quit();
    return failed?1:0;
}
