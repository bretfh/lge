/* Inline base64 levels or one concatenated asset on the same game port.
   Validate the expected byte count for every mip before giving it to GL. */
#ifndef LGE_OFFLINE_GRAPH
static GBytes *fetch_asset(int port,const char *path,size_t expected){
    if(!g_str_has_prefix(path,expected?"/asset/texture/":"/asset/mesh/") || strstr(path,".."))return NULL;
    g_autofree char *url=g_strdup_printf("http://127.0.0.1:%d%s",port,path);
    g_autoptr(SoupSession) http=soup_session_new();
    soup_session_set_proxy_resolver(http,NULL);
    soup_session_set_timeout(http,5);
    g_autoptr(SoupMessage) req=soup_message_new("GET",url);
    if(!req)return NULL;
    soup_message_set_flags(req,SOUP_MESSAGE_NO_REDIRECT);
    g_autoptr(GInputStream) stream=soup_session_send(http,req,NULL,NULL);
    if(!stream || soup_message_get_status(req)!=200)return NULL;
    if(!expected){
        goffset length=soup_message_headers_get_content_length(soup_message_get_response_headers(req));
        if(length<=0 || length>64*1024*1024)return NULL;
        expected=(size_t)length;
    }
    g_autofree guchar *buf=g_malloc(expected+1);
    gsize read=0;
    if(!g_input_stream_read_all(stream,buf,expected+1,&read,NULL,NULL) || read!=expected)return NULL;
    return g_bytes_new_take(g_steal_pointer(&buf),read);
}
#endif
static Texture *find_texture(const char *name,GLenum target){
    int i=0;
    for(;i<ntex;i++)if(eq(textures[i].name,name))break;
    if(i==ntex){
        if(i>=32 || !*name)return NULL;
        textures[i].name=strdup(name);ntex++;
    }
    Texture *t=textures+i;
    if(t->target!=target){
        glDeleteTextures(1,&t->id);glGenTextures(1,&t->id);
        t->target=target;t->rows=0;
    }
    return t;
}
static int at_least_one(int n){return n>0?n:1;}
static bool texture(Json *o,int port){
    const char *name=text(o,"name"),*path=text(o,"url");
    Json *levels=get(o,"levels");
    int w=number(o,"width"),h=number(o,"height"),layers=number(o,"layers");
    bool array=eq(text(o,"kind"),"TEXTURE_2D_ARRAY"),red=eq(text(o,"internal"),"R8");
    check(array || eq(text(o,"kind"),"TEXTURE_2D"));
    check(eq(text(o,"element"),"UNSIGNED_BYTE") && (red || eq(text(o,"internal"),"RGBA8")));
    check(w>0 && h>0 && w<=4096 && h<=4096 && len(levels)>0 && len(levels)<=13);
    check(layers>0 && layers<=(array?256:1));
    size_t sizes[13],total=0;
    for(int l=0;l<len(levels);l++){
        sizes[l]=(size_t)at_least_one(w>>l)*at_least_one(h>>l)*layers*(red?1:4);
        total+=sizes[l];
        check(total<=64u*1024*1024);
        if(*path)check(json_object_get_int64(at(levels,l))==(int64_t)sizes[l]);
        else check(json_object_is_type(at(levels,l),json_type_string));
    }
#ifdef LGE_OFFLINE_GRAPH
    size_t length=0;
    const uint8_t *src=*path?embedded_asset(path,&length):NULL;
    if(*path)check(src && length==total);
    const char *source="embedded";
#else
    const char *source="HTTP";
    g_autoptr(GBytes) bytes=NULL;
    const guchar *src=NULL;
    if(*path){
        bytes=fetch_asset(port,path,total);check(bytes);
        src=g_bytes_get_data(bytes,NULL);
    }
#endif
    GLenum target=array?GL_TEXTURE_2D_ARRAY:GL_TEXTURE_2D;
    Texture *t=find_texture(name,target);check(t);
    t->rows=0;
    glBindTexture(target,t->id);glPixelStorei(GL_UNPACK_ALIGNMENT,1);
    for(int l=0;l<len(levels);l++){
        scoped_bytes decoded=NULL;
        const uint8_t *pixels=src;
        if(src)src+=sizes[l];
        else{
            size_t n;
            pixels=decoded=decode_bytes(json_object_get_string(at(levels,l)),&n);
            check(n==sizes[l]);
        }
        GLenum internal=red?GL_R8:GL_RGBA8,format=red?GL_RED:GL_RGBA;
        if(array)glTexImage3D(target,l,internal,w,h,layers,0,format,GL_UNSIGNED_BYTE,pixels);
        else glTexImage2D(target,l,internal,w,h,0,format,GL_UNSIGNED_BYTE,pixels);
        w=at_least_one(w/2);h=at_least_one(h/2);
    }
    glTexParameteri(target,GL_TEXTURE_MAX_LEVEL,len(levels)-1);
    bool linear=eq(text(o,"mag-filter"),"LINEAR");
    GLenum min=eq(text(o,"min-filter"),"LINEAR_MIPMAP_LINEAR")?GL_LINEAR_MIPMAP_LINEAR:
               len(levels)>1?GL_NEAREST_MIPMAP_LINEAR:(linear?GL_LINEAR:GL_NEAREST);
    sampling(target,min,linear?GL_LINEAR:GL_NEAREST);
    check(glGetError()==GL_NO_ERROR);
    if(array)array_layers=layers;
    printf("Texture %s, %d layers, %d levels, %zu bytes (%s)\n",name,layers,len(levels),total,*path?source:"inline");
    return true;
}
static bool skeleton(Json *o){
    const char *name=text(o,"name");
    int n=number(o,"joints");
    check(*name && n>0 && n<=1024);
    char key[256];check(strlen(name)<sizeof key-8);
    snprintf(key,sizeof key,"palette:%s",name);
    Texture *t=find_texture(key,GL_TEXTURE_2D);check(t);
    t->joints=n;
    printf("Skeleton %s, %d joints\n",name,n);
    return true;
}
static bool upload_palette(Texture *t,int n,int width,const float *pixels){
    glBindTexture(GL_TEXTURE_2D,t->id);
    if(t->rows!=n){
        glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA32F,width,n,0,GL_RGBA,GL_FLOAT,pixels);
        glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAX_LEVEL,0);
        sampling(GL_TEXTURE_2D,GL_NEAREST,GL_NEAREST);
        t->rows=n;
    }else glTexSubImage2D(GL_TEXTURE_2D,0,0,0,width,n,GL_RGBA,GL_FLOAT,pixels);
    check(glGetError()==GL_NO_ERROR);
    pose_uploads++;
    return true;
}
#ifdef LGE_OFFLINE_GRAPH
bool graph_palette(const char *name,int n,const float *pixels,bool affine){
    for(int i=0;i<ntex;i++){
        Texture *t=textures+i;
        if(!eq(name,t->name))continue;
        check(t->target==GL_TEXTURE_2D && t->joints==n && n>0);
        for(int j=0;j<n*16;j++)check(isfinite(pixels[j]));
        if(!affine)return upload_palette(t,n,4,pixels);
        // Studio fetches three affine rows per joint, like wire/pose:pack-palette.
        static float rows[1024*12];
        check(n<=1024);
        for(int j=0;j<n;j++)for(int r=0;r<3;r++)for(int c=0;c<4;c++)
            rows[12*j+4*r+c]=pixels[16*j+4*c+r];
        return upload_palette(t,n,3,rows);
    }
    return false;
}
#endif
static bool pose(Json *o,bool legacy_columns){
    char key[256];check(strlen(text(o,"skeleton"))<sizeof key-8);
    snprintf(key,sizeof key,"palette:%s",text(o,"skeleton"));
    int i=0,n=number(o,"joints");
    for(;i<ntex;i++)if(eq(textures[i].name,key))break;
    size_t size;
    scoped_bytes data=decode_bytes(text(o,"palette"),&size);
    if(i==ntex || n<=0 || n!=textures[i].joints || size!=n*12u*sizeof(float)){
        fprintf(stderr,"Ignoring inconsistent pose for %s\n",key);
        return true;
    }
    Texture *t=textures+i;
    check(t->target==GL_TEXTURE_2D);
    const float *pixels=(const float*)data;
    for(int j=0;j<n*12;j++)if(!isfinite(pixels[j]))return true;
    int width=legacy_columns?4:3;
    if(legacy_columns){pixels=stage_columns(data,n);check(pixels);}
    return upload_palette(t,n,width,pixels);
}
