/* Local WAV one-shots. Clip requests only go to the game's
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
typedef struct {
    Clip clips[TAKES];
    GHashTable *sources;
    float volume,bus;
    int interval,count;
    unsigned next;
    char *name,*channel;
} Bank;
static Bank banks[128];
static int bank_count;
static SDL_AudioStream *voices[VOICES];
static float master=1;
int clips_loaded,plays;
bool sound_test;
static SDL_AtomicInt peak;
float sound_peak(void){return SDL_GetAtomicInt(&peak)/1000000.f;}
/* Measure actual converted samples in tests, then silence every output. */
static void SDLCALL meter(void *data,const SDL_AudioSpec *spec,float *pcm,int bytes){
    (void)data;(void)spec;
    float p=0;
    for(int i=0;i<bytes/(int)sizeof(float);i++)p=SDL_max(p,SDL_fabsf(pcm[i]));
    if(p>sound_peak())SDL_SetAtomicInt(&peak,(int)(p*1000000));
    SDL_memset(pcm,0,bytes);
}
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
    for(int i=0;i<bank_count;i++){
        Bank *b=&banks[i];
        for(int j=0;j<b->count;j++)SDL_free(b->clips[j].data);
        g_hash_table_destroy(b->sources);
        g_free(b->name);g_free(b->channel);
        *b=(Bank){0};
    }
    bank_count=clips_loaded=0;
}
static void load_bank(Json *o,int port){
    Json *paths=field(o,"clips");
    if(!json_object_is_type(paths,json_type_array))return;
    if(!SDL_WasInit(SDL_INIT_AUDIO) && !SDL_InitSubSystem(SDL_INIT_AUDIO)){
        fprintf(stderr,"Audio disabled: %s\n",SDL_GetError());return;
    }
    Bank *b=&banks[bank_count++];
    b->name=g_strdup(str(o,"name"));b->channel=g_strdup(str(o,"bus"));
    b->interval=json_object_get_int(field(o,"interval"));b->volume=gain(o);b->bus=1;
    b->sources=g_hash_table_new_full(g_str_hash,g_str_equal,g_free,g_free);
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
        Clip *c=&b->clips[b->count];
        if(src && SDL_LoadWAV_IO(src,true,&c->spec,&c->data,&c->len)){clips_loaded++;b->count++;}
    }
    g_object_unref(http);
    printf("SDL3 %s: loaded %d WAV clips for %s\n",SDL_GetCurrentAudioDriver(),b->count,b->name);
}
void sound_accept(Json *o,int port){
    const char *type=str(o,"type");
    if(!strcmp(type,"sounds")){
        Json *table=field(o,"table");
        sound_delete();
        if(json_object_is_type(table,json_type_array))
            for(size_t i=0;i<json_object_array_length(table) && i<G_N_ELEMENTS(banks);i++)
                load_bank(at(table,i),port);
    }else if(!strcmp(type,"mix")){
        if(!strcmp(str(o,"bus"),"master"))master=gain(o);
        for(int i=0;i<bank_count;i++)
            if(!strcmp(str(o,"bus"),banks[i].channel))banks[i].bus=gain(o);
    }else if(!strcmp(type,"play") && clips_loaded){
        Bank *b=NULL;
        for(int i=0;i<bank_count;i++)
            if(!strcmp(str(o,"name"),banks[i].name)){b=&banks[i];break;}
        if(!b || !b->count)return;
        GHashTable *sources=b->sources;
        const char *source=str(o,"source");
        Uint64 now=SDL_GetTicks(),*last=g_hash_table_lookup(sources,source);
        if(last && b->interval>0 && now-*last<(Uint64)b->interval)return;
        if(!last){
            if(g_hash_table_size(sources)>=1024)g_hash_table_remove_all(sources);
            last=g_new(Uint64,1);g_hash_table_insert(sources,g_strdup(source),last);
        }
        *last=now;
        Clip *c=&b->clips[b->next++%b->count];
        for(int i=0;i<VOICES;i++){
            if(!voices[i]){
                voices[i]=SDL_OpenAudioDeviceStream(SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK,&c->spec,NULL,NULL);
                if(!voices[i] ||
                   (sound_test && !SDL_SetAudioPostmixCallback(SDL_GetAudioStreamDevice(voices[i]),meter,NULL)) ||
                   !SDL_ResumeAudioStreamDevice(voices[i])){
                    fprintf(stderr,"Sound unavailable: %s\n",SDL_GetError());
                    if(voices[i])SDL_DestroyAudioStream(voices[i]);
                    voices[i]=NULL;
                    return;
                }
            }
            SDL_AudioStream *v=voices[i];
            if(SDL_GetAudioStreamQueued(v)!=0)continue;
            /* Each clip is a complete stream. Without an end marker the
               resampler retains a few input frames waiting for more data,
               so GetAudioStreamQueued never lets us reuse this voice. */
            if(!SDL_SetAudioStreamFormat(v,&c->spec,NULL) ||
               !SDL_SetAudioStreamGain(v,CLAMP(master*b->volume*b->bus*gain(o),0,1)) ||
               !SDL_PutAudioStreamData(v,c->data,c->len) ||
               !SDL_FlushAudioStream(v)){
                fprintf(stderr,"Cannot play %s: %s\n",b->name,SDL_GetError());
                SDL_ClearAudioStream(v);
                return;
            }
            plays++;
            return;
        }
    }
}
