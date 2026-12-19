// Read-only inspection view. The trusted project owns simulation and route data.
extern "C" GLuint shader(GLenum,const char *);
extern float walkMouseX,walkMouseY;
static bool selectWalk=false;
namespace walking {
struct Part { GLuint vao,vbo,ibo,material; int count,floats; float x,y,z,radius; };
static std::vector<Part> parts;
static void closeStream();
static GLuint fbo,depth,image,program,atlas;
static int visible=-10,keys;
static float dx,dy;
static bool running,following,dirty,hasLayers;
static std::string line,location;
static float camera[5],sky[3]={.58,.66,.70};
static const char *vs=R"(#version 300 es
layout(location=0) in vec3 position;
layout(location=1) in vec2 uv;
layout(location=2) in vec3 normal;
layout(location=3) in float layer;
uniform vec3 eye;
uniform vec2 angles;
out vec3 worldPos,worldNormal;
out vec3 sampleAt;
out float light;
void main(){
    vec3 d=position-eye;
    vec2 c=cos(angles), s=sin(angles);
    vec3 right=vec3(c.x,0.,-s.x), fwd=vec3(-s.x*c.y,s.y,-c.x*c.y);
    float z=dot(d,fwd);
    gl_Position=vec4(dot(d,right)*.8,dot(d,cross(right,fwd))*1.6,z*1.0008-.1,z);
    worldPos=position;worldNormal=normal;
    sampleAt=vec3(uv,layer);
    light=.89+.36*dot(normal,vec3(.36,.8,-.48));
})";
static const char *fsrc=R"(#version 300 es
precision highp float;
uniform highp sampler2DArray materials;
in vec3 sampleAt;
in float light;
out vec4 color;
void main(){
    vec4 texel=texture(materials,sampleAt);
    if(texel.a<.22)discard;
    float haze=smoothstep(8.,100.,1./gl_FragCoord.w);
    color=vec4(mix(texel.rgb*light,vec3(.58,.66,.70),haze),1.);
})";
static bool init(){
    GLuint v=shader(GL_VERTEX_SHADER,vs),f=shader(GL_FRAGMENT_SHADER,fsrc);
    if(!v||!f){glDeleteShader(v);glDeleteShader(f);return false;}
    program=glCreateProgram();
    glAttachShader(program,v);glAttachShader(program,f);glLinkProgram(program);
    glDeleteShader(v);glDeleteShader(f);
    GLint ok;glGetProgramiv(program,GL_LINK_STATUS,&ok);
    if(!ok)return false;
    glGenFramebuffers(1,&fbo);glBindFramebuffer(GL_FRAMEBUFFER,fbo);
    glGenTextures(1,&image);glBindTexture(GL_TEXTURE_2D,image);
    glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA8,960,480,0,GL_RGBA,GL_UNSIGNED_BYTE,nullptr);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR);
    glFramebufferTexture2D(GL_FRAMEBUFFER,GL_COLOR_ATTACHMENT0,GL_TEXTURE_2D,image,0);
    glGenRenderbuffers(1,&depth);glBindRenderbuffer(GL_RENDERBUFFER,depth);
    glRenderbufferStorage(GL_RENDERBUFFER,GL_DEPTH_COMPONENT24,960,480);
    glFramebufferRenderbuffer(GL_FRAMEBUFFER,GL_DEPTH_ATTACHMENT,GL_RENDERBUFFER,depth);
    bool complete=glCheckFramebufferStatus(GL_FRAMEBUFFER)==GL_FRAMEBUFFER_COMPLETE;
    glBindFramebuffer(GL_FRAMEBUFFER,0);glBindRenderbuffer(GL_RENDERBUFFER,0);
    return complete;
}
static void clearScene(){
    for(auto &p:parts){
        glDeleteProgram(p.material);
        glDeleteBuffers(1,&p.vbo);glDeleteBuffers(1,&p.ibo);glDeleteVertexArrays(1,&p.vao);
    }
    parts.clear();glDeleteTextures(1,&atlas);atlas=0;
    hasLayers=running=following=false;dirty=true;line.clear();location.clear();
}
}
#include "walk-motion.inc"
static void freeWalk(){
    motion::reset();
    using namespace walking;
    closeStream();clearScene();glDeleteTextures(1,&image);glDeleteRenderbuffers(1,&depth);
    glDeleteFramebuffers(1,&fbo);glDeleteProgram(program);
    program=fbo=depth=image=0;visible=-10;selectWalk=false;
}
static void walkTab(){
    using namespace walking;
    if(!image && !init()){freeWalk();TextUnformatted("Walk framebuffer unavailable");return;}
    visible=GetFrameCount();keys=0;dx=dy=0;
    if(Button("Restart"))keys|=256;
    SameLine();if(Button("Next route"))keys|=512;
    SameLine();if(Button(following?"Pause":"Follow route"))keys|=1024;
    SameLine();if(Button("Save trace"))keys|=2048;
    if(!motion::controls.empty()){
        SameLine();if(Button(motion::open?"Hide motion":"Motion"))motion::open=!motion::open;
    }
    SameLine();TextColored(muted,motion::controls.empty()?"WASD move   Shift run   E use   Drag or arrows to look"
        :"WASD move   Shift run   C crouch   E use   Drag or arrows to look");
    if(hasLayers){SameLine();TextColored(mint,"F light");}
    TextColored(mint,"%s",line.c_str());
    TextUnformatted(location.c_str());
    const auto size=GetContentRegionAvail();
    const float panel=motion::open?std::min(size.x*.46f,302.f):0.f;
    float width=std::max(2.f,std::min(size.x-(panel?panel+GetStyle().ItemSpacing.x:0),2.f*(size.y-4)));
    if(!panel)SetCursorPosX(GetCursorPosX()+(size.x-width)*.5f);
    Image((ImTextureID)(intptr_t)image,{width,width*.5f},{0,1},{1,0});
    bool onImage=IsItemHovered();
    if(panel){SameLine();motion::panel(panel);}
    if(!lostFocus && IsWindowFocused(ImGuiFocusedFlags_ChildWindows) && !GetIO().WantTextInput && !GetIO().KeyCtrl){
        if(IsKeyDown(ImGuiKey_W))keys|=1;
        if(IsKeyDown(ImGuiKey_S))keys|=2;
        if(IsKeyDown(ImGuiKey_A))keys|=4;
        if(IsKeyDown(ImGuiKey_D))keys|=8;
        if(GetIO().KeyShift)keys|=16;
        if(down(ImGuiKey_E))keys|=32;
        if(!motion::controls.empty() && IsKeyDown(ImGuiKey_C))keys|=64;
        if(hasLayers && down(ImGuiKey_F))keys|=128;
        dx=1.6f*GetIO().DeltaTime*(IsKeyDown(ImGuiKey_LeftArrow)-IsKeyDown(ImGuiKey_RightArrow));
        dy=1.3f*GetIO().DeltaTime*(IsKeyDown(ImGuiKey_UpArrow)-IsKeyDown(ImGuiKey_DownArrow));
        if(onImage && IsMouseDown(0)){
            dx-=.004f*GetIO().MouseDelta.x;dy-=.004f*GetIO().MouseDelta.y;
        }
    }
}
extern "C" int studio_walk_playing(){
    using namespace walking;
    return visible==GetFrameCount() && (running || keys || dx || dy);
}
extern "C" int studio_walk_input(float *turn,float *pitch){
    using namespace walking;
    if(visible!=GetFrameCount())return -1;
    *turn=dx;*pitch=dy;
    return keys|(atlas?0:4096);
}
extern "C" int studio_walk_atlas(const void *rgba,int size,int layers){
    using namespace walking;
    clearScene();glActiveTexture(GL_TEXTURE0);
    glGenTextures(1,&atlas);glBindTexture(GL_TEXTURE_2D_ARRAY,atlas);
    glTexImage3D(GL_TEXTURE_2D_ARRAY,0,GL_RGBA8,size,size,layers,0,GL_RGBA,GL_UNSIGNED_BYTE,rgba);
    glGenerateMipmap(GL_TEXTURE_2D_ARRAY);
    return glGetError()==GL_NO_ERROR;
}
extern "C" int studio_walk_mesh(const float *v,int n,int stride,int layer,const unsigned *indices,int countIndices){
    using namespace walking;
    Part p{};
    float lo[3]={v[0],v[1],v[2]},hi[3]={v[0],v[1],v[2]};
    for(int i=0;i<n;i+=stride)for(int j=0;j<3;j++){
        lo[j]=std::min(lo[j],v[i+j]);hi[j]=std::max(hi[j],v[i+j]);
    }
    for(int i=0;i<countIndices;i++)if(indices[i]>=unsigned(n/stride))return 0;
    p.x=(lo[0]+hi[0])/2;p.y=(lo[1]+hi[1])/2;p.z=(lo[2]+hi[2])/2;
    p.radius=std::hypot(p.x-lo[0],p.y-lo[1],p.z-lo[2]);p.count=countIndices;p.floats=n;
    glGenVertexArrays(1,&p.vao);glBindVertexArray(p.vao);
    glGenBuffers(1,&p.vbo);glBindBuffer(GL_ARRAY_BUFFER,p.vbo);
    glBufferData(GL_ARRAY_BUFFER,n*sizeof(float),v,GL_STATIC_DRAW);
    glGenBuffers(1,&p.ibo);glBindBuffer(GL_ELEMENT_ARRAY_BUFFER,p.ibo);
    glBufferData(GL_ELEMENT_ARRAY_BUFFER,countIndices*sizeof(unsigned),indices,GL_STATIC_DRAW);
    const int sizes[]={3,2,3,1},offsets[]={0,3,5,layer};
    for(int i=0;i<4;i++){
        glEnableVertexAttribArray(i);
        glVertexAttribPointer(i,sizes[i],GL_FLOAT,GL_FALSE,stride*4,(void*)(intptr_t)(offsets[i]*4));
    }
    glBindVertexArray(0);glBindBuffer(GL_ARRAY_BUFFER,0);parts.push_back(p);dirty=true;
    return glGetError()==GL_NO_ERROR?int(parts.size()):0;
}
// Small moving props stay inside their original culling sphere plus the
// maximum displacement supplied by the adapter.
extern "C" int studio_walk_update(int id,const float *v,int n,float radius){
    using namespace walking;
    if(id<1 || size_t(id)>parts.size())return 0;
    auto &p=parts[id-1];
    if(n!=p.floats)return 0;
    p.radius=std::max(p.radius,radius);
    glBindBuffer(GL_ARRAY_BUFFER,p.vbo);
    glBufferSubData(GL_ARRAY_BUFFER,0,n*sizeof(float),v);
    glBindBuffer(GL_ARRAY_BUFFER,0);dirty=true;
    return glGetError()==GL_NO_ERROR;
}
// Additional project meshes with three vec3 attributes. Only trusted
// adapters can supply shader source. The camera matches walking::vs.
extern "C" int studio_walk_material(int id,const char *vsText,const char *fsText){
    using namespace walking;
    if(id<1 || size_t(id)>parts.size())return 0;
    auto &p=parts[id-1];
    GLuint v=shader(GL_VERTEX_SHADER,vsText),f=shader(GL_FRAGMENT_SHADER,fsText);
    if(!v||!f){glDeleteShader(v);glDeleteShader(f);return 0;}
    GLuint prog=glCreateProgram();
    glAttachShader(prog,v);glAttachShader(prog,f);glLinkProgram(prog);
    glDeleteShader(v);glDeleteShader(f);
    GLint ok;glGetProgramiv(prog,GL_LINK_STATUS,&ok);
    if(!ok){glDeleteProgram(prog);return 0;}
    glDeleteProgram(p.material);p.material=prog;
    glBindVertexArray(p.vao);glBindBuffer(GL_ARRAY_BUFFER,p.vbo);
    for(int i=0;i<3;i++)glVertexAttribPointer(i,3,GL_FLOAT,GL_FALSE,36,(void*)(intptr_t)(i*12));
    glDisableVertexAttribArray(3);
    glBindVertexArray(0);glBindBuffer(GL_ARRAY_BUFFER,0);
    hasLayers=dirty=true;return 1;
}
extern "C" int studio_walk_parameter(int id,const char *name,int n,float a,float b,float c,float d){
    using namespace walking;
    if(id<1 || size_t(id)>parts.size())return 0;
    GLuint prog=parts[id-1].material;
    if(!prog)return 0;
    GLint loc=glGetUniformLocation(prog,name);
    if(loc<0)return 0;
    glUseProgram(prog);
    if(n==1)glUniform1f(loc,a);
    else glUniform4f(loc,a,b,c,d);
    glUseProgram(0);dirty=true;return 1;
}
extern "C" void studio_walk_view(float x,float y,float z,float yaw,float pitch,
                                  int playing,const char *title,const char *detail){
    using namespace walking;
    line=title;location=detail;running=playing;following=playing==1;
    float next[]={x,y,z,yaw,pitch};
    if(!dirty && !memcmp(camera,next,sizeof next))return;
    dirty=false;memcpy(camera,next,sizeof next);
    glBindFramebuffer(GL_FRAMEBUFFER,fbo);glViewport(0,0,960,480);
    glDisable(GL_SCISSOR_TEST);glDisable(GL_BLEND);glDisable(GL_CULL_FACE);
    glEnable(GL_DEPTH_TEST);glDepthMask(GL_TRUE);glDepthFunc(GL_LESS);
    glClearColor(sky[0],sky[1],sky[2],1);glClear(GL_COLOR_BUFFER_BIT|GL_DEPTH_BUFFER_BIT);
    glUseProgram(program);glActiveTexture(GL_TEXTURE0);glBindTexture(GL_TEXTURE_2D_ARRAY,atlas);
    glUniform3f(glGetUniformLocation(program,"eye"),x,y,z);
    glUniform2f(glGetUniformLocation(program,"angles"),yaw,pitch);
    for(auto &p:parts){
        float d=(x-p.x)*sin(yaw)*cos(pitch)+(p.y-y)*sin(pitch)+(z-p.z)*cos(yaw)*cos(pitch);
        if(p.material){
            float c=cosf(yaw),s=sinf(yaw),a=cosf(pitch),b=sinf(pitch);
            float m[]={c,s*b,s*a,0, 0,a,-b,0, -s,c*b,c*a,0, 0,0,0,1};
            for(int i=0;i<3;i++)m[i+12]=-(x*m[i]+y*m[i+4]+z*m[i+8]);
            const float proj[]={.8,0,0,0, 0,1.6,0,0, 0,0,-1.0008,-1, 0,0,-.1,0};
            glUseProgram(p.material);
            glUniform3f(glGetUniformLocation(p.material,"u_eye"),x,y,z);
            glUniformMatrix4fv(glGetUniformLocation(p.material,"u_camera"),1,GL_FALSE,m);
            glUniformMatrix4fv(glGetUniformLocation(p.material,"u_projection"),1,GL_FALSE,proj);
        }else if(d+p.radius<0 || d-p.radius>125)continue;
        glBindVertexArray(p.vao);glDrawElements(GL_TRIANGLES,p.count,GL_UNSIGNED_INT,nullptr);
        if(p.material)glUseProgram(program);
    }
    glBindVertexArray(0);glUseProgram(0);glBindFramebuffer(GL_FRAMEBUFFER,0);
}
// Immersive preview of a trusted walkthrough. No code or paths enter from JSON.
namespace walking {
static SDL_AudioStream *stream;
static bool silent=false,muted=false,paused=false,inspect=false;
static std::string prompt,inventory,ending,subtitle;
static float pulse;
static void closeStream(){
    if(stream)SDL_DestroyAudioStream(stream);
    stream=nullptr;
    paused=inspect=muted=silent=false;prompt.clear();inventory.clear();ending.clear();subtitle.clear();
    sky[0]=.58;sky[1]=.66;sky[2]=.70;
}
static void label(ImDrawList *draw,V centre,float size,const char *text,ImU32 color,bool heavy=false){
    auto font=GetIO().Fonts->Fonts[heavy?1:0];
    auto w=font->CalcTextSizeA(size,10000,0,text).x;
    V p(centre.x-w/2,centre.y-size/2);
    draw->AddText(font,size,{p.x+1,p.y+2},IM_COL32(0,0,0,220),text);
    draw->AddText(font,size,p,color,text);
}
static void stage(const char *title){
    using namespace walking;
    visible=GetFrameCount();keys=0;dx=dy=0;
    auto &io=GetIO();
    auto size=io.DisplaySize;
    auto draw=GetBackgroundDrawList();
    draw->AddRectFilled({0,0},size,IM_COL32(4,6,8,255));
    if(!image && !init()){freeWalk();return;}
    auto window=SDL_GetWindowFromID((SDL_WindowID)(uintptr_t)GetMainViewport()->PlatformHandle);
    if(lostFocus)paused=true;
    if(down(ImGuiKey_Escape))paused=!paused;
    if(down(ImGuiKey_M)){muted=!muted;if(stream)SDL_ClearAudioStream(stream);}
    if(down(ImGuiKey_F3))inspect=!inspect;
    if(down(ImGuiKey_F2))keys|=2048;
    if(down(ImGuiKey_F5)){keys|=256;paused=false;if(stream)SDL_ClearAudioStream(stream);}
    if(paused && down(ImGuiKey_Q))quitRequested=true;
    bool play=!paused && ending.empty();
    if(window && SDL_GetWindowRelativeMouseMode(window)!=play)
        SDL_SetWindowRelativeMouseMode(window,play);
    if(play){
        if(IsKeyDown(ImGuiKey_W))keys|=1;
        if(IsKeyDown(ImGuiKey_S))keys|=2;
        if(IsKeyDown(ImGuiKey_A))keys|=4;
        if(IsKeyDown(ImGuiKey_D))keys|=8;
        if(io.KeyShift)keys|=16;
        if(down(ImGuiKey_E)||IsMouseClicked(0))keys|=32;
        if(down(ImGuiKey_F))keys|=64;
        dx=1.9f*io.DeltaTime*(IsKeyDown(ImGuiKey_LeftArrow)-IsKeyDown(ImGuiKey_RightArrow));
        dy=1.4f*io.DeltaTime*(IsKeyDown(ImGuiKey_UpArrow)-IsKeyDown(ImGuiKey_DownArrow));
        dx-=.0028f*walkMouseX;dy-=.0028f*walkMouseY;
    }
    if(paused){keys|=128;running=false;}
    else if(play)SetMouseCursor(ImGuiMouseCursor_None);
    const float cx=size.x*.5f,cy=size.y*.5f,r=std::min(cx,2*cy);
    const float top=cy-r*.5f,bottom=cy+r*.5f;
    draw->AddImage((ImTextureID)(intptr_t)image,{cx-r,top},{cx+r,bottom},{0,1},{1,0});
    auto paper=IM_COL32(239,237,224,255),brass=IM_COL32(244,190,114,255);
    if(!paused && ending.empty()){
        draw->AddCircleFilled({cx,cy},1.7f,IM_COL32(249,243,217,190));
        if(pulse>.01f)draw->AddCircle({cx,cy},9+3*pulse,IM_COL32(246,174,99,int(pulse*215)),28,1.6f);
        if(!prompt.empty()){
            float span=CalcTextSize(prompt.c_str()).x*.7f+20;
            draw->AddRectFilled({cx-span,bottom-80},{cx+span,bottom-39},IM_COL32(4,9,11,185),3);
            label(draw,{cx,bottom-60},18,prompt.c_str(),paper);
        }
        if(!inventory.empty())label(draw,{cx,bottom+21>size.y-10?bottom-19:bottom+21},15,inventory.c_str(),brass,true);
    }else{
        draw->AddRectFilled({0,0},size,IM_COL32(1,5,9,paused?180:132));
        label(draw,{cx,cy-94},15,title,brass,true);
        label(draw,{cx,cy-35},39,paused?"Paused":ending.c_str(),paper,true);
        label(draw,{cx,cy+28},19,paused?"W A S D   Move     Shift   Run     Mouse   Look     E   Use     F   Light":subtitle.c_str(),paper);
        label(draw,{cx,cy+90},15,paused?"Esc   Resume     F2   Save trace     F3   Inspect     F5   Restart     M   Sound     Q   Quit":"F5   Begin again      /      Esc   Menu",brass);
    }
    if(inspect || num(model,"error")){
        draw->AddRectFilled({12,14},{size.x-12,83},IM_COL32(5,10,12,220),3);
        draw->AddText({26,26},brass,line.c_str());
        draw->AddText({26,51},paper,num(model,"error")?str(model,"status"):location.c_str());
    }
    if(muted||silent)draw->AddText({size.x-168,size.y-26},paper,muted?"Sound off    M":"Audio unavailable");
}
}
extern "C" int studio_walk_audio(const float *buffer,int frames){
    using namespace walking;
    if(paused||silent)return 0;
    if(!stream){
        SDL_AudioSpec spec{SDL_AUDIO_F32,2,48000};
        if(SDL_InitSubSystem(SDL_INIT_AUDIO))
            stream=SDL_OpenAudioDeviceStream(SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK,&spec,nullptr,nullptr);
        if(!stream || !SDL_ResumeAudioStreamDevice(stream)){silent=true;return 0;}
    }
    // Keep consuming the mixer while muted. Pending cues must not all
    // arrive on the frame in which audio is enabled again.
    static const float zeros[8192]={};
    if(frames<0 || frames>4096)return 0;
    if(walking::muted)buffer=zeros;
    if(frames && !SDL_PutAudioStreamData(stream,buffer,frames*8)){silent=true;return 0;}
    return std::max(0,4096-SDL_GetAudioStreamQueued(stream)/8);
}
extern "C" void studio_walk_overlay(const char *verb,const char *item,const char *outcome,const char *detail,float meter){
    using namespace walking;
    prompt=verb;inventory=item;ending=outcome;subtitle=detail;pulse=std::clamp(meter,0.f,1.f);
}
extern "C" int studio_walk_shader(const char *source){
    using namespace walking;
    GLuint v=shader(GL_VERTEX_SHADER,vs),f=shader(GL_FRAGMENT_SHADER,source);
    if(!v||!f){glDeleteShader(v);glDeleteShader(f);return 0;}
    GLuint id=glCreateProgram();
    glAttachShader(id,v);glAttachShader(id,f);glLinkProgram(id);
    glDeleteShader(v);glDeleteShader(f);
    GLint ok;glGetProgramiv(id,GL_LINK_STATUS,&ok);
    if(!ok){
        char log[1024]={};glGetProgramInfoLog(id,sizeof log,nullptr,log);
        fprintf(stderr,"Walk shader link %s\n",log);glDeleteProgram(id);return 0;
    }
    glDeleteProgram(program);program=id;dirty=true;
    return 1;
}
extern "C" void studio_walk_uniform(const char *name,float a,float b,float c,float d){
    using namespace walking;
    if(!strcmp(name,"sky")){sky[0]=a;sky[1]=b;sky[2]=c;}
    glUseProgram(program);glUniform4f(glGetUniformLocation(program,name),a,b,c,d);
    glUseProgram(0);dirty=true;
}
