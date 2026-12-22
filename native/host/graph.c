/* JSON resources and native commands for LGE's ordered render graph.
   Live and packaged games use the same declarations and draw plan. */
#define _POSIX_C_SOURCE 200809L
#include "graph.h"
#include "../gpu/platform.h"
#include "spritevm.h"
#include <stdlib.h>
#ifdef LGE_OFFLINE_GRAPH
#include "../offline/decode.h"
#else
#include <glib.h>
#include <libsoup/soup.h>
#define scoped_bytes g_autofree guchar *
#define decode_bytes g_base64_decode
#endif
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <math.h>
typedef struct json_object Json;
#define get json_object_object_get
#define at json_object_array_get_idx
#define eq(a,b) (strcmp((a),(b))==0)
#define check(c) do { if (!(c)) { fprintf(stderr,"Graph: %s at line %d\n",#c,__LINE__);return false; } } while(0)
static int number(Json *o,const char *k){return json_object_get_int(get(o,k));}
static const char *text(Json *o,const char *k){
    Json *v=get(o,k);
    return json_object_is_type(v,json_type_string)?json_object_get_string(v):"";
}
static int len(Json *v){return json_object_is_type(v,json_type_array)?(int)json_object_array_length(v):0;}
static int index_of(Json *a,const char *name){
    for(int i=0;i<len(a);i++)if(eq(text(at(a,i),"name"),name))return i;
    return -1;
}
static void hold(Json **where,Json *obj){
    json_object_get(obj);json_object_put(*where);*where=obj;
}

int array_layers,pose_uploads;
int canvas_w,canvas_h,view_changes,world_count,pass_count,shader_sets;
static Json *passes,*layouts,*targets,*programs,*keys;
static GLuint progs[64],blank;
static float camera[16],projection[16];
typedef struct { GLuint fbo,colour,depth;int w,h; } Target;
typedef struct { char *name;GLuint id;GLenum target;int joints,rows; } Texture;
typedef struct { char *name,*layout;GLuint verts,indices;int tris;size_t bytes; } Mesh;
typedef struct { Json *frame;GLuint vao,rows;int instances,mesh; } Draw;
static Target outputs[16];
static Texture textures[32];
static Mesh meshes[256];
static Draw slots[256];
static int nmesh,ntex,nslot;

const char *graph_action(const char *code){
    for(int i=0;i<len(keys);i++)if(eq(text(at(keys,i),"key"),code))return text(at(keys,i),"action");
    return NULL;
}
static bool load_shaders(Json *list){
    check(len(list)>0 && len(list)<=64);
    GLuint fresh[64]={0};
    for(int i=0;i<len(list);i++){
        Json *o=at(list,i);
        GLuint v=shader(GL_VERTEX_SHADER,text(o,"vertex"));
        GLuint f=shader(GL_FRAGMENT_SHADER,text(o,"fragment"));
        GLint ok=0;
        if(v && f){
            fresh[i]=glCreateProgram();
            glAttachShader(fresh[i],v);glAttachShader(fresh[i],f);
            glLinkProgram(fresh[i]);glGetProgramiv(fresh[i],GL_LINK_STATUS,&ok);
        }
        glDeleteShader(v);glDeleteShader(f);
        if(!ok){
            char log[2048]={0};
            if(fresh[i])glGetProgramInfoLog(fresh[i],sizeof log,NULL,log);
            fprintf(stderr,"Rejected shader %s: %s\n",text(o,"name"),log);
            for(int j=0;j<=i;j++)glDeleteProgram(fresh[j]);
            return programs!=NULL;
        }
    }
    for(int i=0;i<len(programs);i++)glDeleteProgram(progs[i]);
    memcpy(progs,fresh,sizeof fresh);hold(&programs,list);shader_sets++;
    printf("Linked %d programs from LGE\n",len(list));
    return true;
}
static void dispose_targets(void){
    for(int i=0;i<len(targets);i++){
        Target *t=outputs+i;
        glDeleteFramebuffers(1,&t->fbo);glDeleteTextures(1,&t->colour);
        glDeleteRenderbuffers(1,&t->depth);
        *t=(Target){0};
    }
}
static void sampling(GLenum target,GLenum min,GLenum mag){
    glTexParameteri(target,GL_TEXTURE_MIN_FILTER,min);
    glTexParameteri(target,GL_TEXTURE_MAG_FILTER,mag);
    glTexParameteri(target,GL_TEXTURE_WRAP_S,GL_CLAMP_TO_EDGE);
    glTexParameteri(target,GL_TEXTURE_WRAP_T,GL_CLAMP_TO_EDGE);
}
static bool load_targets(Json *list){
    check(len(list)>0 && len(list)<=16);
    dispose_targets();hold(&targets,list);canvas_w=canvas_h=0;
    for(int i=0;i<len(list);i++){
        Json *o=at(list,i);Target *t=outputs+i;
        t->w=number(o,"width");t->h=number(o,"height");
        check(t->w>0 && t->w<=4096 && t->h>0 && t->h<=4096);
        if(number(o,"screen")){canvas_w=t->w;canvas_h=t->h;continue;}
        check(eq(text(o,"colour"),"RGBA8"));
        glGenFramebuffers(1,&t->fbo);glBindFramebuffer(GL_FRAMEBUFFER,t->fbo);
        glGenTextures(1,&t->colour);glBindTexture(GL_TEXTURE_2D,t->colour);
        glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA8,t->w,t->h,0,GL_RGBA,GL_UNSIGNED_BYTE,NULL);
        sampling(GL_TEXTURE_2D,GL_NEAREST,GL_NEAREST);
        glFramebufferTexture2D(GL_FRAMEBUFFER,GL_COLOR_ATTACHMENT0,GL_TEXTURE_2D,t->colour,0);
        if(number(o,"depth")){
            glGenRenderbuffers(1,&t->depth);glBindRenderbuffer(GL_RENDERBUFFER,t->depth);
            glRenderbufferStorage(GL_RENDERBUFFER,GL_DEPTH_COMPONENT24,t->w,t->h);
            glFramebufferRenderbuffer(GL_FRAMEBUFFER,GL_DEPTH_ATTACHMENT,GL_RENDERBUFFER,t->depth);
        }
        check(glCheckFramebufferStatus(GL_FRAMEBUFFER)==GL_FRAMEBUFFER_COMPLETE);
    }
    glBindFramebuffer(GL_FRAMEBUFFER,0);
    return canvas_w>0;
}
#include "texture.inc"
static Json *layout(const char *name){
    int i=index_of(layouts,name);
    return i>=0?at(layouts,i):NULL;
}
static bool attributes(Json *l,int base,int divisor){
    Json *fields=get(l,"fields");int stride=number(l,"stride");
    check(stride>0 && stride<=2048 && len(fields)>0);
    for(int i=0;i<len(fields);i++){
        Json *f=at(fields,i);int loc=base+number(f,"location");
        int n=number(f,"components"),off=number(f,"offset");
        GLenum type=eq(text(f,"type"),"FLOAT")?GL_FLOAT:GL_UNSIGNED_BYTE;
        check(type==GL_FLOAT || eq(text(f,"type"),"UNSIGNED_BYTE"));
        check(loc>=0 && loc<16 && n>=1 && n<=4 && off>=0 && off<=stride-n*(type==GL_FLOAT?4:1));
        glEnableVertexAttribArray(loc);
        if(number(f,"integer"))glVertexAttribIPointer(loc,n,type,stride,(void*)(intptr_t)off);
        else glVertexAttribPointer(loc,n,type,number(f,"normalise"),stride,(void*)(intptr_t)off);
        glVertexAttribDivisor(loc,divisor);
    }
    return true;
}
static bool configure_draw(Draw *d){
    Mesh *m=meshes+d->mesh;
    Json *base=layout(m->layout),*inst=layout(text(d->frame,"layout"));
    check(base && (inst || d->instances<0));
    if(d->vao)glDeleteVertexArrays(1,&d->vao);
    glGenVertexArrays(1,&d->vao);glBindVertexArray(d->vao);
    glBindBuffer(GL_ELEMENT_ARRAY_BUFFER,m->indices);
    glBindBuffer(GL_ARRAY_BUFFER,m->verts);check(attributes(base,0,0));
    if(d->instances<0)return true;
    glBindBuffer(GL_ARRAY_BUFFER,d->rows);
    return attributes(inst,len(get(base,"fields")),1);
}
static bool load_mesh(Json *o,int port){
    int i=0;const char *name=text(o,"name");
    for(;i<nmesh;i++)if(eq(meshes[i].name,name))break;
    check(i<256);
    Mesh *m=meshes+i;
    Json *l=layout(text(o,"layout"));
    check(l && number(l,"stride")>0);
    int stride=number(l,"stride");
    size_t a,b;
    scoped_bytes decoded_v=NULL;
    scoped_bytes decoded_idx=NULL;
    const uint8_t *v,*idx;
    const char *path=text(o,"url");
#ifdef LGE_OFFLINE_GRAPH
    (void)port;
#else
    g_autoptr(GBytes) payload=NULL;
#endif
    if(*path){
        // LGE bulk meshes begin with three uint32 indices per triangle.
        // Finish both GL uploads before the next call into the moving VM.
        size_t size=0;
        check(!strncmp(path,"/asset/mesh/",12) && number(o,"tris")>0);
#ifdef LGE_OFFLINE_GRAPH
        idx=embedded_asset(path,&size);
#else
        payload=fetch_asset(port,path,0);
        check(payload);
        idx=g_bytes_get_data(payload,&size);
#endif
        b=12u*(size_t)number(o,"tris");
        check(idx && b<size);
        v=idx+b;a=size-b;
    }else
    {
        v=decoded_v=decode_bytes(text(o,"verts"),&a);
        idx=decoded_idx=decode_bytes(text(o,"indices"),&b);
    }
    check(a && a%stride==0 && b && b==12u*(size_t)number(o,"tris"));
    for(size_t j=0;j<b;j+=4){
        uint32_t k;memcpy(&k,idx+j,4);check(k<a/stride);
    }
    if(i==nmesh){
        m->name=strdup(name);glGenBuffers(1,&m->verts);glGenBuffers(1,&m->indices);nmesh++;
    }
    free(m->layout);m->layout=strdup(text(o,"layout"));m->tris=number(o,"tris");m->bytes=a;
    glBindVertexArray(blank);
    glBindBuffer(GL_ARRAY_BUFFER,m->verts);glBufferData(GL_ARRAY_BUFFER,a,v,GL_STATIC_DRAW);
    glBindBuffer(GL_ELEMENT_ARRAY_BUFFER,m->indices);glBufferData(GL_ELEMENT_ARRAY_BUFFER,b,idx,GL_STATIC_DRAW);
    for(int j=0;j<nslot;j++)if(slots[j].mesh==i)check(configure_draw(slots+j));
    printf("Mesh %s, %d indexed triangles\n",name,m->tris);
    return true;
}
static bool load_draw(Json *o){
    int pass=index_of(passes,text(o,"pass")),mi=0;
    for(;mi<nmesh;mi++)if(eq(meshes[mi].name,text(o,"mesh")))break;
    check(pass>=0 && mi<nmesh);
    int n=-1; // Absent instances means draw once. Zero means draw nothing.
    size_t size=0;
    scoped_bytes data=NULL;
    if(*text(o,"layout")){
        Json *l=layout(text(o,"layout"));check(l);
        int stride=number(l,"stride");
        n=number(o,"instances");
        check(n>=0 && n<=65536 && stride>0 && stride<=2048);
        data=decode_bytes(text(o,"data"),&size);
        check(size==(size_t)n*stride);
    }else check(!number(o,"instances") && !*text(o,"data"));
    int id=plan_slot(pass,mi);check(id>=0 && id<256);
    Draw *d=slots+id;
    bool rebuild=!d->frame || !eq(text(d->frame,"layout"),text(o,"layout"));
    if(id==nslot){glGenBuffers(1,&d->rows);nslot++;}
    d->mesh=mi;d->instances=n;hold(&d->frame,o);
    if(n>=0){glBindBuffer(GL_ARRAY_BUFFER,d->rows);glBufferData(GL_ARRAY_BUFFER,size,data,GL_STREAM_DRAW);}
    if(rebuild)check(configure_draw(d));
    if(eq(text(o,"pass"),"world"))world_count=n;
    return true;
}
static void clear_draws(void){
    for(int i=0;i<nslot;i++){
        Draw *d=slots+i;
        glDeleteVertexArrays(1,&d->vao);glDeleteBuffers(1,&d->rows);
        json_object_put(d->frame);*d=(Draw){0};
    }
    nslot=0;
}
static bool load_graph(Json *o){
    Json *list=get(o,"passes");
    check(plan_reset(len(list)));
    if(!blank)glGenVertexArrays(1,&blank);
    Json *saved[256];int n=nslot;
    for(int i=0;i<n;i++)saved[i]=json_object_get(slots[i].frame);
    clear_draws();
    hold(&passes,list);hold(&layouts,get(o,"layouts"));
    pass_count=len(passes);
    bool ok=load_targets(get(o,"targets"));
    for(int i=0;i<n;i++){
        if(ok && index_of(passes,text(saved[i],"pass"))>=0)ok=load_draw(saved[i]);
        json_object_put(saved[i]);
    }
    printf("Graph: %d passes, %d targets, canvas %dx%d\n",pass_count,len(targets),canvas_w,canvas_h);
    return ok;
}
#ifdef LGE_OFFLINE_GRAPH
bool graph_view(const float *matrices){
    for(int i=0;i<32;i++)check(isfinite(matrices[i]));
    if(memcmp(camera,matrices,sizeof camera))view_changes++;
    memcpy(camera,matrices,sizeof camera);
    memcpy(projection,matrices+16,sizeof projection);
    return true;
}
bool graph_rows(const char *pass,const char *mesh,const void *data,size_t size){
    for(int i=0;i<nslot;i++){
        Draw *d=slots+i;
        if(!eq(text(d->frame,"pass"),pass) || !eq(meshes[d->mesh].name,mesh))continue;
        Json *l=layout(text(d->frame,"layout"));
        check(l && d->instances>=0);
        int stride=number(l,"stride");
        check(stride>0 && size%stride==0 && size/stride<=65536);
        int n=(int)(size/stride);
        glBindBuffer(GL_ARRAY_BUFFER,d->rows);
        if(n!=d->instances)glBufferData(GL_ARRAY_BUFFER,size,data,GL_STREAM_DRAW);
        else if(n)glBufferSubData(GL_ARRAY_BUFFER,0,size,data);
        d->instances=n;
        if(eq(pass,"world"))world_count=n;
        return glGetError()==GL_NO_ERROR;
    }
    return false;
}
#endif
static bool matrix(const char *value,float *out){
    size_t n;scoped_bytes data=decode_bytes(value,&n);
    check(n==64);memcpy(out,data,n);
    for(int i=0;i<16;i++)check(isfinite(out[i]));
    return true;
}
bool graph_accept(Json *o,int port,bool stage){
    const char *kind=text(o,"type");
    if(eq(kind,"shaders"))return load_shaders(get(o,"programs"));
    if(eq(kind,"render"))return load_graph(o);
    if(eq(kind,"texture"))return texture(o,port);
    if(eq(kind,"skeleton"))return skeleton(o);
    if(eq(kind,"pose"))return pose(o,stage);
    if(eq(kind,"mesh"))return load_mesh(o,port);
    if(eq(kind,"draws"))return load_draw(o);
    if(eq(kind,"keymap"))hold(&keys,get(o,"keys"));
    if(eq(kind,"view")){
        float previous[16];memcpy(previous,camera,sizeof previous);
        check(matrix(text(o,"camera"),camera));
        check(matrix(text(o,"projection"),projection));
        if(memcmp(camera,previous,sizeof previous))view_changes++;
    }
    return true;
}
bool graph_ready(void){return nslot && pass_count && programs && view_changes;}
static void bind_sampler(GLuint prog,const char *name,GLenum target,GLuint id,int *unit){
    GLint loc=glGetUniformLocation(prog,name);
    if(loc<0)return;
    glActiveTexture(GL_TEXTURE0+*unit);glBindTexture(target,id);
    glUniform1i(loc,(*unit)++);
}
static bool start_pass(Json *p,int x,int y,int w,int h,float seconds){
    int t=index_of(targets,text(p,"target")),k=index_of(programs,text(p,"program"));
    check(t>=0 && k>=0);
    Target *out=outputs+t;GLuint prog=progs[k];
    glBindFramebuffer(GL_FRAMEBUFFER,out->fbo);
    if(out->fbo)glViewport(0,0,out->w,out->h);
    else glViewport(x,y,w,h);
    if(number(p,"depth-test")){
        glEnable(GL_DEPTH_TEST);glDepthFunc(eq(text(p,"depth-func"),"LEQUAL")?GL_LEQUAL:GL_LESS);
    }else glDisable(GL_DEPTH_TEST);
    if(*text(p,"cull")){
        glEnable(GL_CULL_FACE);glCullFace(eq(text(p,"cull"),"FRONT")?GL_FRONT:GL_BACK);
        glFrontFace(eq(text(p,"winding"),"CW")?GL_CW:GL_CCW);
    }else glDisable(GL_CULL_FACE);
    Json *blend=get(p,"blend");
    if(len(blend)==2){
        check(eq(json_object_get_string(at(blend,0)),"SRC_ALPHA") &&
              eq(json_object_get_string(at(blend,1)),"ONE_MINUS_SRC_ALPHA"));
        glEnable(GL_BLEND);glBlendFunc(GL_SRC_ALPHA,GL_ONE_MINUS_SRC_ALPHA);
    }else glDisable(GL_BLEND);
    Json *mask=get(p,"clear-mask"),*rgba=get(p,"clear");GLbitfield bits=0;
    for(int i=0;i<len(mask);i++){
        const char *s=json_object_get_string(at(mask,i));
        if(eq(s,"COLOR_BUFFER_BIT"))bits|=GL_COLOR_BUFFER_BIT;
        if(eq(s,"DEPTH_BUFFER_BIT"))bits|=GL_DEPTH_BUFFER_BIT;
    }
    if(bits){
        if(len(rgba)==4){
            float colour[4];
            for(int j=0;j<4;j++)colour[j]=json_object_get_double(at(rgba,j));
            glClearColor(colour[0],colour[1],colour[2],colour[3]);
        }
        glDepthMask(GL_TRUE);glClear(bits);
    }
    glDepthMask(number(p,"depth-write")?GL_TRUE:GL_FALSE);
    glUseProgram(prog);
    glUniform1f(glGetUniformLocation(prog,"u_time"),seconds);
    glUniformMatrix4fv(glGetUniformLocation(prog,"u_camera"),1,GL_FALSE,camera);
    glUniformMatrix4fv(glGetUniformLocation(prog,"u_projection"),1,GL_FALSE,projection);
    glUniform2f(glGetUniformLocation(prog,"u_resolution"),out->w,out->h);
    int unit=0;
    for(int i=0;i<len(targets);i++)if(i!=t && outputs[i].colour){
        char name[128];snprintf(name,sizeof name,"u_%s",text(at(targets,i),"name"));
        bind_sampler(prog,name,GL_TEXTURE_2D,outputs[i].colour,&unit);
    }
    Json *refs=get(p,"textures");
    for(int i=0;i<len(refs);i++){
        Json *ref=at(refs,i);int j=0;
        for(;j<ntex;j++)if(eq(textures[j].name,text(ref,"texture")))break;
        check(j<ntex);
        bind_sampler(prog,text(ref,"uniform"),textures[j].target,textures[j].id,&unit);
    }
    if(eq(text(p,"kind"),"fullscreen")){
        glBindVertexArray(blank);glDrawArrays(GL_TRIANGLES,0,3);
    }else check(eq(text(p,"kind"),"draws"));
    return true;
}
bool graph_draw(int x,int y,int width,int height){
#ifdef LGE_OFFLINE_GRAPH
    return graph_draw_at(x,y,width,height,0.f);
#else
    static gint64 epoch;
    gint64 now=g_get_monotonic_time();
    if(!epoch)epoch=now;
    return graph_draw_at(x,y,width,height,(float)(now-epoch)/1000000.f);
#endif
}
bool graph_draw_at(int x,int y,int width,int height,float seconds){
    const uint32_t *plan=render_plan();
    check(plan && plan[0]<=320);
    for(unsigned i=1;i<=plan[0];i++){
        uint32_t cmd=plan[i];
        if(cmd & 0x80000000u){
            unsigned pass=cmd & 0x7fffffffu;
            check(pass<(unsigned)pass_count);
            check(start_pass(at(passes,pass),x,y,width,height,seconds));
        }else{
            check(cmd<(unsigned)nslot);
            Draw *d=slots+cmd;
            glBindVertexArray(d->vao);
            int count=meshes[d->mesh].tris*3;
            if(d->instances<0)glDrawElements(GL_TRIANGLES,count,GL_UNSIGNED_INT,0);
            else glDrawElementsInstanced(GL_TRIANGLES,count,GL_UNSIGNED_INT,0,d->instances);
        }
    }
    glBindFramebuffer(GL_FRAMEBUFFER,0);
    check(glGetError()==GL_NO_ERROR);
    return true;
}
void graph_delete(void){
    clear_draws();dispose_targets();
    for(int i=0;i<len(programs);i++)glDeleteProgram(progs[i]);
    for(int i=0;i<nmesh;i++){
        glDeleteBuffers(1,&meshes[i].verts);glDeleteBuffers(1,&meshes[i].indices);
        free(meshes[i].name);free(meshes[i].layout);
    }
    for(int i=0;i<ntex;i++){glDeleteTextures(1,&textures[i].id);free(textures[i].name);}
    glDeleteVertexArrays(1,&blank);
    json_object_put(passes);json_object_put(layouts);json_object_put(targets);
    json_object_put(programs);json_object_put(keys);
    // A second Studio window in this image starts with a new GL context.
    passes=layouts=targets=programs=keys=NULL;
    nmesh=ntex=0;blank=0;
    memset(meshes,0,sizeof meshes);
    memset(textures,0,sizeof textures);
    memset(progs,0,sizeof progs);
}
