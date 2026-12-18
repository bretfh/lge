// The SDL device owns the mix thread. It never sees a pointer into the Lisp heap.
#define NCLIPS (sizeof clip_ids/sizeof *clip_ids)
#define NBANKS (sizeof banks/sizeof *banks)
#define NVOICES 16
static struct {SDL_AudioSpec format; Uint8 *samples; Uint32 size;} clips[NCLIPS];
static unsigned next_take[NBANKS],plays,blocked;
static struct {Uint32 bank,source; Uint64 until;} recent[256];
static unsigned cursor;
static SDL_AudioStream *voices[NVOICES];
static SDL_AudioDeviceID device;
static SDL_AudioSpec output_format;
static SDL_AtomicInt signal_seen;

static void SDLCALL listen_to_mix(void *data,const SDL_AudioSpec *spec,float *samples,int len){
    if(SDL_GetAtomicInt(&signal_seen))return;
    for(int i=0;i<len/(int)sizeof(float);i++){
        if(fabsf(samples[i])>0.0001f){
            SDL_SetAtomicInt(&signal_seen,1);
            break;
        }
    }
}
static void close_audio(void){
    if(device)SDL_CloseAudioDevice(device);
    for(int i=0;i<NVOICES;i++)if(voices[i])SDL_DestroyAudioStream(voices[i]);
    for(size_t i=0;i<NCLIPS;i++)SDL_free(clips[i].samples);
}
static void init_audio(void){
    for(size_t i=0;i<NCLIPS;i++){
        const struct resource *r=&resources[clip_ids[i]];
        SDL_IOStream *in=SDL_IOFromConstMem(bytes(r),r->length);
        require(in && SDL_LoadWAV_IO(in,true,&clips[i].format,&clips[i].samples,&clips[i].size)
                && clips[i].size && clips[i].size<=INT_MAX,r->name);
    }
    if(testing)SDL_SetHintWithPriority(SDL_HINT_AUDIO_DRIVER,"dummy",SDL_HINT_OVERRIDE);
    if(SDL_InitSubSystem(SDL_INIT_AUDIO))
        device=SDL_OpenAudioDevice(SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK,NULL);
    if(!device || !SDL_GetAudioDeviceFormat(device,&output_format,NULL)){
        fprintf(stderr,"Audio unavailable, continuing silently: %s\n",SDL_GetError());
        if(device)SDL_CloseAudioDevice(device);
        device=0;
        require(!testing,"self-test audio device");
        return;
    }
    if(testing)require(SDL_SetAudioPostmixCallback(device,listen_to_mix,NULL),"postmix probe");
    fprintf(stderr,"SDL audio %s, %zu embedded WAVs, %d Hz\n",
            SDL_GetCurrentAudioDriver(),NCLIPS,output_format.freq);
}
static void play_one(Uint32 bank,Uint32 source,Uint64 now){
    require(bank<NBANKS,"sound bank");
    const struct bank *b=banks+bank;
    if(b->interval){
        for(size_t i=0;i<sizeof recent/sizeof *recent;i++){
            if(recent[i].bank==bank && recent[i].source==source && recent[i].until>now){
                blocked++;return;
            }
        }
    }
    for(int i=0;i<NVOICES;i++){
        if(voices[i] && SDL_GetAudioStreamQueued(voices[i]))continue;
        size_t clip=b->start+next_take[bank]%b->count;
        SDL_AudioSpec *format=&clips[clip].format;
        if(!voices[i]){
            voices[i]=SDL_CreateAudioStream(format,&output_format);
            if(!voices[i] || !SDL_BindAudioStream(device,voices[i])){
                if(voices[i])SDL_DestroyAudioStream(voices[i]);
                voices[i]=NULL;
                break;
            }
        }
        SDL_AudioStream *v=voices[i];
        if(!SDL_SetAudioStreamFormat(v,format,NULL) ||
           !SDL_SetAudioStreamGain(v,fminf(1.0f,b->gain)) ||
           !SDL_PutAudioStreamData(v,clips[clip].samples,(int)clips[clip].size) ||
           !SDL_FlushAudioStream(v))break;
        if(b->interval){
            unsigned k=cursor++%256;
            recent[k].bank=bank;recent[k].source=source;recent[k].until=now+b->interval;
        }
        next_take[bank]++;plays++;
        return;
    }
}
static void play_events(void){
    const uint32_t *events=vm_events();
    require(events,"sound events");
    if(!device)return;
    Uint64 now=SDL_GetTicks();
    for(unsigned i=0;i<events[0];i++){
        uint32_t bank=events[2*i+1],source=events[2*i+2];
        if(bank==UINT32_MAX){
            for(int j=0;j<NVOICES;j++)if(voices[j])SDL_ClearAudioStream(voices[j]);
        }else play_one(bank,source,now);
    }
}
