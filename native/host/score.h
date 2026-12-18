// Shared deterministic Studio / game voice bank. Mono 48 kHz, MIDI pitches,
// sixteen beats per pattern. The caller chooses when to play or crossfade.
#pragma once
#include <math.h>
#include <stdint.h>
typedef struct { int voice,gain,notes[32]; } LgePart;
typedef struct { int bpm,count; LgePart parts[12]; } LgeScore;
typedef struct { float hz,volume,noise; int age,voice; } LgeVoice;
typedef struct { LgeVoice tones[64]; unsigned next,rng; int step,left; } LgeSynth;

static inline void lge_note(LgeSynth *s,int key,int voice,int gain){
    if(key<=0 || !gain)return;
    LgeVoice *v=&s->tones[s->next++%64];
    v->hz=440*exp2f((key-69)/12.f);
    v->volume=gain*.00125f;v->age=0;v->voice=voice;v->noise=0;
}
static inline float lge_sample(LgeSynth *s,const LgeScore *song,unsigned mute){
    if(song && s->left--<=0){
        for(int i=0;i<song->count;i++)if(!(mute&(1u<<i))){
            const LgePart *p=&song->parts[i];
            lge_note(s,p->notes[s->step],p->voice,p->gain);
        }
        s->step=(s->step+1)%32;s->left=1440000/song->bpm-1;
    }
    s->rng=1664525u*s->rng+1013904223u;
    float n=(int32_t)s->rng/2147483648.f,a=0;
    for(int i=0;i<64;i++){
        LgeVoice *v=&s->tones[i];
        if(!v->volume)continue;
        float t=v->age++/48000.f;
        float u=t*6.2831853f*v->hz,y;
        v->noise+=.12f*(n-v->noise);
        switch(v->voice){
        case 0: y=(sinf(u)+.29f*sinf(u*2.77f)+.13f*sinf(4.06f*u))*expf(-3.3f*t);break;
        case 1: y=(.62f*sinf(u)+.38f*sinf(1.006f*u)+.25f*sinf(2*u))*fminf(1,t*5)*expf(-1.5f*t);break;
        case 2: y=(sinf(u)+.35f*sinf(2*u)+.14f*sinf(3*u))*expf(-4*t);break;
        case 3: y=(1.5f*sinf(u+8*(1-expf(-65*t)))+.55f*n*expf(-92*t))*expf(-14*t);break;
        case 4: y=(n-v->noise)*expf(-24*t);break;
        default:y=(sinf(u+.14f*sinf(t*32))+v->noise*.3f)*fminf(1,t*14)*expf(-3*t);
        }
        a+=y*v->volume*fminf(1,t*430);
        if(t>(v->voice==1?3.5f:v->voice==3||v->voice==4?.5f:1.85f))v->volume=0;
    }
    return a/(1.f+fabsf(a));
}
