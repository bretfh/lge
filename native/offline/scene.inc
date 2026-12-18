// Packaged scenes use LGE's graph renderer with no transport or file server.
// A VM pointer is borrowed only until the next call into Miser.
#include "graph.h"
static const struct resource *resource(const char *name){
    for(size_t i=0;i<sizeof resources/sizeof *resources;i++)
        if(!strcmp(resources[i].name,name))return resources+i;
    require(false,name);
    return NULL;
}
const uint8_t *embedded_asset(const char *path,size_t *length){
    if(strncmp(path,"/asset/",7))return NULL;
    const char *name=path+7,*end=strrchr(name,'/');
    if(!end)return NULL;
    for(size_t i=0;i<sizeof resources/sizeof *resources;i++){
        const struct resource *r=resources+i;
        if(strlen(r->name)==(size_t)(end-name) &&
           !memcmp(r->name,name,end-name) && !strcmp(r->hash,end+1)){
            *length=r->length;
            return bytes(r);
        }
    }
    return NULL;
}
static void apply_frames(const char *name){
    const struct resource *r=resource(name);
    struct json_tokener *parser=json_tokener_new();
    require(parser && r->length<INT_MAX,"frame parser");
    struct json_object *list=json_tokener_parse_ex(parser,(const char*)bytes(r),(int)r->length);
    require(json_tokener_get_error(parser)==json_tokener_success &&
            json_object_is_type(list,json_type_array),"invalid packaged declarations");
    json_tokener_free(parser);
    for(size_t i=0;i<json_object_array_length(list);i++)
        require(graph_accept(json_object_array_get_idx(list,i),0,true),name);
    json_object_put(list);
}

static int menu=-1;
static void init_draw(void){
    apply_frames("lge/graph.json");
    require(canvas_w==WIDTH && canvas_h==HEIGHT,"canvas dimensions");
}
#ifndef LGE_PHYSICAL_KEYS
static void graph_key(SDL_Scancode key){
    char code[]="KeyA";
    const char *key_name=NULL;
    if(key>=SDL_SCANCODE_A && key<=SDL_SCANCODE_Z){
        code[3]+=key-SDL_SCANCODE_A;
        key_name=code;
    }else switch(key){
        case SDL_SCANCODE_SPACE: key_name="Space";break;
        case SDL_SCANCODE_LEFT: key_name="ArrowLeft";break;
        case SDL_SCANCODE_RIGHT: key_name="ArrowRight";break;
        case SDL_SCANCODE_UP: key_name="ArrowUp";break;
        case SDL_SCANCODE_DOWN: key_name="ArrowDown";break;
        default: return;
    }
    const char *action=graph_action(key_name);
    if(action)for(int i=0;actions[i];i++)if(!strcmp(action,actions[i])){
        game(ACTION,i,0,0);
        break;
    }
}

#endif
static void draw(bool unused){
    if(vw<=0 || vh<=0)return;
    if(menu_count && menu!=count){
        require(count>=0 && count<menu_count,"unknown menu page");
        char name[32];
        snprintf(name,sizeof name,"lge/menu-%d",count);
        apply_frames(name);
        menu=count;
    }
    for(int i=0;streams[i].pass;i++){
        const struct stream *s=&streams[i];
        size_t length=0;
        const void *data=vm_rows(i,s->floats,&length);
        require(data && graph_rows(s->pass,s->mesh,data,length),s->pass);
    }
    size_t length=32;
    for(int i=0;palettes[i].name;i++)length+=16*palettes[i].joints;
    const float *frame=vm_floats(MATRICES,0,0,0,length);
    require(frame && graph_view(frame),"camera matrices");
    frame+=32;
    for(int i=0;palettes[i].name;i++){
        require(graph_palette(palettes[i].name,palettes[i].joints,frame,palettes[i].affine),"joint palette");
        frame+=16*palettes[i].joints;
    }
    require(graph_ready() && graph_draw(vx,h-vy-vh,vw,vh),"scene passes");
#ifdef LGE_AUDIO
    play_events();
#endif
}
