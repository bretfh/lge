// Read-only inspection view. The trusted project owns simulation and route data.
extern "C" GLuint shader(GLenum,const char *);
static bool selectWalk=false;
namespace walking {
struct Part { GLuint vao,vbo,ibo; int count,floats; float x,y,z,radius; };
static std::vector<Part> parts;
static GLuint fbo,depth,image,program,atlas;
static int visible=-10,keys;
static float dx,dy;
static bool running,dirty;
static std::string line,location;
static float camera[5];
static const char *vs=R"(#version 300 es
layout(location=0) in vec3 position;
layout(location=1) in vec2 uv;
layout(location=2) in vec3 normal;
layout(location=3) in float layer;
uniform vec3 eye;
uniform vec2 angles;
out vec3 sampleAt;
out float light;
void main(){
    vec3 d=position-eye;
    vec2 c=cos(angles), s=sin(angles);
    vec3 right=vec3(c.x,0.,-s.x), fwd=vec3(-s.x*c.y,s.y,-c.x*c.y);
    float z=dot(d,fwd);
    gl_Position=vec4(dot(d,right)*.8,dot(d,cross(right,fwd))*1.6,z*1.0008-.1,z);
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
        glDeleteBuffers(1,&p.vbo);glDeleteBuffers(1,&p.ibo);glDeleteVertexArrays(1,&p.vao);
    }
    parts.clear();glDeleteTextures(1,&atlas);atlas=0;
    running=false;dirty=true;line.clear();location.clear();
}
}
static void freeWalk(){
    using namespace walking;
    clearScene();glDeleteTextures(1,&image);glDeleteRenderbuffers(1,&depth);
    glDeleteFramebuffers(1,&fbo);glDeleteProgram(program);
    program=fbo=depth=image=0;visible=-10;selectWalk=false;
}
static void walkTab(){
    using namespace walking;
    if(!image && !init()){freeWalk();TextUnformatted("Walk framebuffer unavailable");return;}
    visible=GetFrameCount();keys=0;dx=dy=0;
    if(Button("Restart"))keys|=256;
    SameLine();if(Button("Next route"))keys|=512;
    SameLine();if(Button(running?"Pause":"Follow route"))keys|=1024;
    SameLine();if(Button("Save trace"))keys|=2048;
    SameLine();TextColored(muted,"WASD move   Shift run   E use   Drag or arrows to look");
    TextColored(mint,"%s",line.c_str());
    TextUnformatted(location.c_str());
    const auto size=GetContentRegionAvail();
    float width=std::max(2.f,std::min(size.x,2.f*(size.y-4)));
    SetCursorPosX(GetCursorPosX()+(size.x-width)*.5f);
    Image((ImTextureID)(intptr_t)image,{width,width*.5f},{0,1},{1,0});
    if(!lostFocus && IsWindowFocused() && !GetIO().WantTextInput && !GetIO().KeyCtrl){
        if(IsKeyDown(ImGuiKey_W))keys|=1;
        if(IsKeyDown(ImGuiKey_S))keys|=2;
        if(IsKeyDown(ImGuiKey_A))keys|=4;
        if(IsKeyDown(ImGuiKey_D))keys|=8;
        if(GetIO().KeyShift)keys|=16;
        if(down(ImGuiKey_E))keys|=32;
        dx=1.6f*GetIO().DeltaTime*(IsKeyDown(ImGuiKey_LeftArrow)-IsKeyDown(ImGuiKey_RightArrow));
        dy=1.3f*GetIO().DeltaTime*(IsKeyDown(ImGuiKey_UpArrow)-IsKeyDown(ImGuiKey_DownArrow));
        if(IsItemHovered() && IsMouseDown(0)){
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
extern "C" void studio_walk_view(float x,float y,float z,float yaw,float pitch,
                                  int playing,const char *title,const char *detail){
    using namespace walking;
    line=title;location=detail;running=playing;
    float next[]={x,y,z,yaw,pitch};
    if(!dirty && !memcmp(camera,next,sizeof next))return;
    dirty=false;memcpy(camera,next,sizeof next);
    glBindFramebuffer(GL_FRAMEBUFFER,fbo);glViewport(0,0,960,480);
    glDisable(GL_SCISSOR_TEST);glDisable(GL_BLEND);glDisable(GL_CULL_FACE);
    glEnable(GL_DEPTH_TEST);glDepthMask(GL_TRUE);glDepthFunc(GL_LESS);
    glClearColor(.58,.66,.70,1);glClear(GL_COLOR_BUFFER_BIT|GL_DEPTH_BUFFER_BIT);
    glUseProgram(program);glActiveTexture(GL_TEXTURE0);glBindTexture(GL_TEXTURE_2D_ARRAY,atlas);
    glUniform3f(glGetUniformLocation(program,"eye"),x,y,z);
    glUniform2f(glGetUniformLocation(program,"angles"),yaw,pitch);
    for(auto &p:parts){
        float d=(x-p.x)*sin(yaw)*cos(pitch)+(p.y-y)*sin(pitch)+(z-p.z)*cos(yaw)*cos(pitch);
        if(d+p.radius<0 || d-p.radius>125)continue;
        glBindVertexArray(p.vao);glDrawElements(GL_TRIANGLES,p.count,GL_UNSIGNED_INT,nullptr);
    }
    glBindVertexArray(0);glUseProgram(0);glBindFramebuffer(GL_FRAMEBUFFER,0);
}
