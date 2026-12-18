/* Local WAV one-shots used by Orrery. Clip requests only go to the game's
   loopback port. A missing audio device must not prevent rendering. */
#include "sound.h"
#include <SDL3/SDL.h>
#include <libsoup/soup.h>
#include <stdio.h>
#include <string.h>
typedef struct json_object Json;
#define field json_object_object_get
#define at json_object_array_get_idx
#define VOICES 8
#define TAKES 8
typedef struct {Uint8 *data;Uint32 len;SDL_AudioSpec spec;} Clip;
static Clip clips[TAKES];
static SDL_AudioStream *voices[VOICES];
static GHashTable *sources;
static float volume=1,master=1,bus=1;
static int interval,next;
static char *sound,*channel;
int clips_loaded,plays;
static const char *str(Json *o,const char *key){
    Json *j=field(o,key);
    return json_object_is_type(j,json_type_string)?json_object_get_string(j):"";
}
static double gain(Json *o){
    Json *v=field(o,"gain");
    return json_object_is_type(v,json_type_double)||json_object_is_type(v,json_type_int)?
        json_object_get_double(v):1;
}
void sound_delete(void){
    for(int i=0;i<VOICES;i++){
        if(voices[i])SDL_DestroyAudioStream(voices[i]);
        voices[i]=NULL;
    }
    for(int i=0;i<clips_loaded;i++)SDL_free(clips[i].data);
    clips_loaded=0;g_clear_pointer(&sources,g_hash_table_destroy);
    g_clear_pointer(&sound,g_free);g_clear_pointer(&channel,g_free);
}
static void load_bank(Json *o,int port){
    sound_delete();
    Json *paths=field(o,"clips");
    if(!json_object_is_type(paths,json_type_array))return;
    if(!SDL_WasInit(SDL_INIT_AUDIO) && !SDL_InitSubSystem(SDL_INIT_AUDIO)){
        fprintf(stderr,"Audio disabled: %s\n",SDL_GetError());return;
    }
    sound=g_strdup(str(o,"name"));channel=g_strdup(str(o,"bus"));
    interval=json_object_get_int(field(o,"interval"));volume=gain(o);
    sources=g_hash_table_new_full(g_str_hash,g_str_equal,g_free,g_free);
    SoupSession *http=soup_session_new();
    soup_session_set_proxy_resolver(http,NULL);soup_session_set_timeout(http,2);
    for(size_t i=0;i<json_object_array_length(paths) && i<TAKES;i++){
        const char *path=json_object_get_string(at(paths,i));
        if(!path || !g_str_has_prefix(path,"/asset/sound/"))continue;
        g_autofree char *url=g_strdup_printf("http://127.0.0.1:%d%s",port,path);
        g_autoptr(SoupMessage) req=soup_message_new("GET",url);
        if(!req)continue;
        soup_message_set_flags(req,SOUP_MESSAGE_NO_REDIRECT);
        g_autoptr(GBytes) wav=soup_session_send_and_read(http,req,NULL,NULL);
        if(!wav || soup_message_get_status(req)!=200 || g_bytes_get_size(wav)>1024*1024)continue;
        SDL_IOStream *src=SDL_IOFromConstMem(g_bytes_get_data(wav,NULL),g_bytes_get_size(wav));
        Clip *c=clips+clips_loaded;
        if(src && SDL_LoadWAV_IO(src,true,&c->spec,&c->data,&c->len))clips_loaded++;
    }
    g_object_unref(http);
    printf("SDL3 %s: loaded %d WAV clips for %s\n",SDL_GetCurrentAudioDriver(),clips_loaded,sound);
}
void sound_accept(Json *o,int port){
    const char *type=str(o,"type");
    if(!strcmp(type,"sounds")){
        Json *table=field(o,"table");
        if(json_object_is_type(table,json_type_array) && json_object_array_length(table))
            load_bank(at(table,0),port);
        else sound_delete();
    }else if(!strcmp(type,"mix")){
        if(!strcmp(str(o,"bus"),"master"))master=gain(o);
        if(channel && !strcmp(str(o,"bus"),channel))bus=gain(o);
    }else if(!strcmp(type,"play") && clips_loaded && !strcmp(str(o,"name"),sound)){
        const char *source=str(o,"source");
        Uint64 now=SDL_GetTicks(),*last=g_hash_table_lookup(sources,source);
        if(last && interval>0 && now-*last<(Uint64)interval)return;
        if(!last){
            if(g_hash_table_size(sources)>=1024)g_hash_table_remove_all(sources);
            last=g_new(Uint64,1);g_hash_table_insert(sources,g_strdup(source),last);
        }
        *last=now;
        Clip *c=clips+(next++%clips_loaded);
        for(int i=0;i<VOICES;i++){
            if(!voices[i]){
                voices[i]=SDL_OpenAudioDeviceStream(SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK,&c->spec,NULL,NULL);
                if(!voices[i] || !SDL_ResumeAudioStreamDevice(voices[i])){
                    fprintf(stderr,"Sound unavailable: %s\n",SDL_GetError());return;
                }
            }
            SDL_AudioStream *v=voices[i];
            if(SDL_GetAudioStreamQueued(v)!=0)continue;
            SDL_SetAudioStreamFormat(v,&c->spec,NULL);
            SDL_SetAudioStreamGain(v,CLAMP(master*volume*bus*gain(o),0,1));
            if(SDL_PutAudioStreamData(v,c->data,c->len))plays++;
            return;
        }
    }
}
