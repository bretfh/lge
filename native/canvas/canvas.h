// LGE Studio and the offline player composite the same bytecode into one
// opaque black-backed RGBA32 surface. No SDL, allocation, VM or global state.
#ifndef LGE_CANVAS_H
#define LGE_CANVAS_H
#include <stdint.h>
#include <stddef.h>
#include <string.h>
#include "../host/score.h"

enum { CANVAS_W=480, CANVAS_H=270, CANVAS_BYTES=65536 };
typedef struct { int w,h,n,fps; const uint32_t *pixels; } CanvasSprite;
typedef struct { int voice,midi,gain; } CanvasNote;
typedef struct { int song,voice,midi,gain; unsigned prior; CanvasNote notes[63]; } CanvasCue;
typedef struct { const int16_t *pcm; unsigned frames; } CanvasLoop;
typedef struct { LgeSynth music,effects; int track; unsigned position; } CanvasAudio;

static inline uint64_t canvas_hash(const uint32_t *pixels){
    uint64_t hash=UINT64_C(14695981039346656037);
    const uint8_t *p=(const uint8_t *)pixels;
    for(size_t i=0;i<CANVAS_W*CANVAS_H*4;i++)hash=(hash^p[i])*UINT64_C(1099511628211);
    return hash;
}

// Five columns, seven strokes. High bit of the five-bit row is the left edge.
static inline const uint8_t *canvas_glyph(unsigned ch){
    static const uint8_t rows[][7]={
        {0,0,0,0,0,0,0},       // space
        {4,4,4,4,4,0,4},       // !
        {10,10,10,0,0,0,0},    // "
        {10,10,31,10,31,10,10},
        {4,15,20,14,5,30,4},
        {24,25,2,4,8,19,3},
        {12,18,20,8,21,18,13},
        {4,4,8,0,0,0,0},
        {2,4,8,8,8,4,2},
        {8,4,2,2,2,4,8},
        {0,21,14,31,14,21,0},
        {0,4,4,31,4,4,0},
        {0,0,0,0,0,4,8},
        {0,0,0,31,0,0,0},
        {0,0,0,0,0,6,6},
        {1,1,2,4,8,16,16},
        {14,17,19,21,25,17,14}, // 0
        {4,12,4,4,4,4,14},
        {14,17,1,2,4,8,31},
        {30,1,1,14,1,1,30},
        {2,6,10,18,31,2,2},
        {31,16,16,30,1,1,30},
        {6,8,16,30,17,17,14},
        {31,1,2,4,8,8,8},
        {14,17,17,14,17,17,14},
        {14,17,17,15,1,2,12},
        {0,0,4,0,0,4,0},
        {0,0,4,0,0,4,8},
        {1,2,4,8,4,2,1},
        {0,0,31,0,31,0,0},
        {16,8,4,2,4,8,16},
        {14,17,1,2,4,0,4},
        {14,17,23,21,23,16,14},
        {14,17,17,31,17,17,17}, // A
        {30,17,17,30,17,17,30},
        {15,16,16,16,16,16,15},
        {28,18,17,17,17,18,28},
        {31,16,16,30,16,16,31},
        {31,16,16,30,16,16,16},
        {15,16,16,23,17,17,15},
        {17,17,17,31,17,17,17},
        {14,4,4,4,4,4,14},
        {7,2,2,2,2,18,12},
        {17,18,20,24,20,18,17},
        {16,16,16,16,16,16,31},
        {17,27,21,21,17,17,17},
        {17,25,25,21,19,19,17},
        {14,17,17,17,17,17,14},
        {30,17,17,30,16,16,16},
        {14,17,17,17,21,18,13},
        {30,17,17,30,20,18,17},
        {15,16,16,14,1,1,30},
        {31,4,4,4,4,4,4},
        {17,17,17,17,17,17,14},
        {17,17,17,17,17,10,4},
        {17,17,17,21,21,27,17},
        {17,17,10,4,10,17,17},
        {17,17,10,4,4,4,4},
        {31,1,2,4,8,16,31},    // Z
        {14,8,8,8,8,8,14},     // [
        {16,16,8,4,2,1,1},
        {14,2,2,2,2,2,14},
        {4,10,17,0,0,0,0},
        {0,0,0,0,0,0,31},
        {8,4,2,0,0,0,0},
        {3,4,4,8,4,4,3},       // {
        {4,4,4,4,4,4,4},
        {24,4,4,2,4,4,24},
        {0,0,9,21,18,0,0}
    };
    if(ch>='a' && ch<='z')ch-='a'-'A';
    if(ch<32 || ch>126)ch='?';
    return rows[ch-32-(ch>='{'?26:0)];
}

static inline int canvas_word(const uint8_t *p){
    return p[0]+256*(p[1]<128?p[1]:p[1]-256);
}
static inline uint32_t canvas_color(const uint8_t *p){
    return p[0]|(uint32_t)p[1]<<8|(uint32_t)p[2]<<16|(uint32_t)p[3]<<24;
}
static inline uint32_t canvas_blend(uint32_t old,uint32_t color){
    unsigned a=color>>24;
    if(!a)return old;
    if(a==255)return color;
    uint32_t result=0xff000000u;
    for(int shift=0;shift<24;shift+=8)
        result|=((((old>>shift)&255)*(255-a)+((color>>shift)&255)*a+127)/255)<<shift;
    return result;
}
static inline void canvas_rect(uint32_t *pixels,int x,int y,int w,int h,uint32_t color){
    if(w<=0 || h<=0 || !(color>>24))return;
    int r=x+w, b=y+h;
    if(x<0)x=0;
    if(y<0)y=0;
    if(r>CANVAS_W)r=CANVAS_W;
    if(b>CANVAS_H)b=CANVAS_H;
    if(x>=r || y>=b)return;
    for(int j=y;j<b;j++){
        uint32_t *line=pixels+j*CANVAS_W;
        if(color>>24==255){for(int i=x;i<r;i++)line[i]=color;}
        else for(int i=x;i<r;i++)line[i]=canvas_blend(line[i],color);
    }
}
static inline void canvas_line(uint32_t *pixels,int x,int y,int u,int v,uint32_t color){
    if((x<0 && u<0)||(y<0 && v<0)||(x>=CANVAS_W && u>=CANVAS_W)||(y>=CANVAS_H && v>=CANVAS_H))return;
    int sx=x<u?1:-1,sy=y<v?1:-1,dx=(u-x)*sx,dy=(y-v)*sy,err=dx+dy;
    for(;;){
        if((unsigned)x<CANVAS_W && (unsigned)y<CANVAS_H){
            uint32_t *p=pixels+x+y*CANVAS_W;
            *p=canvas_blend(*p,color);
        }
        if(x==u && y==v)return;
        int twice=2*err;
        if(twice>=dy){err+=dy;x+=sx;}
        if(twice<=dx){err+=dx;y+=sy;}
    }
}
static inline void canvas_text(uint32_t *pixels,int x,int y,int scale,uint32_t color,
                               const uint8_t *s,int n){
    if(scale<1)return;
    int start=x;
    for(int i=0;i<n;i++){
        if(s[i]=='\n'){x=start;y+=8*scale;continue;}
        const uint8_t *g=canvas_glyph(s[i]);
        if(x<CANVAS_W && y<CANVAS_H)
            for(int j=0;j<7;j++)for(int k=0;k<5;k++)if(g[j]&(16>>k))
                canvas_rect(pixels,x+k*scale,y+j*scale,scale,scale,color);
        x+=6*scale;
    }
}
static inline void canvas_sprite(uint32_t *pixels,int x,int y,const CanvasSprite *s,int frame,int scale,int flip){
    if(frame<0 || scale<1 || !s->pixels || s->w<=0 || s->h<=0 || s->n<=0)return;
    int64_t right=x+(int64_t)s->w*scale,bottom=y+(int64_t)s->h*scale;
    int r=right>CANVAS_W?CANVAS_W:(int)right,b=bottom>CANVAS_H?CANVAS_H:(int)bottom;
    if(r<=0 || b<=0 || x>=r || y>=b)return;
    const uint32_t *base=s->pixels+(size_t)(frame%s->n)*s->h*s->w;
    for(int j=y<0?0:y;j<b;j++){
        int t=(j-y)/scale;
        const uint32_t *source=base+(size_t)((flip&2)?s->h-1-t:t)*s->w;
        uint32_t *dest=pixels+j*CANVAS_W;
        for(int i=x<0?0:x;i<r;i++){
            int u=(i-x)/scale;
            dest[i]=canvas_blend(dest[i],source[(flip&1)?s->w-1-u:u]);
        }
    }
}

// Unknown or truncated commands stop decoding at the last complete op.
// Sound-only scans use the same framing and never touch the pixel buffer.
static inline CanvasCue canvas_process(uint32_t *pixels,const uint8_t *ops,int length,
                                      const CanvasSprite *sprites,int count){
    CanvasCue cue; memset(&cue,0,sizeof cue);cue.song=-2;
    if(pixels)for(int i=0;i<CANVAS_W*CANVAS_H;i++)pixels[i]=0xff000000u;
    if(!ops)return cue;
    while(length>0){
        int op=*ops++;
        --length;
        if(op<1 || op>5)return cue;
        int size=op==5?8:12;
        if(op==4){
            if(length<11)return cue;
            size=11+ops[10];
        }
        if(length<size)return cue;
        if(op==5){
            if(cue.midi>0 && cue.prior<63){
                CanvasNote *n=&cue.notes[cue.prior++];
                n->voice=cue.voice;n->midi=cue.midi;n->gain=cue.gain;
            }
            cue.song=canvas_word(ops);cue.voice=canvas_word(ops+2);
            cue.midi=canvas_word(ops+4);cue.gain=canvas_word(ops+6);
        }else if(pixels){
            int x=canvas_word(ops),y=canvas_word(ops+2),k=canvas_word(ops+4);
            if(op==1)canvas_rect(pixels,x,y,k,canvas_word(ops+6),canvas_color(ops+8));
            if(op==2)canvas_line(pixels,x,y,k,canvas_word(ops+6),canvas_color(ops+8));
            if(op==3 && sprites && k>=0 && k<count)
                canvas_sprite(pixels,x,y,&sprites[k],canvas_word(ops+6),canvas_word(ops+8),canvas_word(ops+10));
            if(op==4)canvas_text(pixels,x,y,k,canvas_color(ops+6),ops+11,ops[10]);
        }
        ops+=size;length-=size;
    }
    return cue;
}
static inline void canvas_draw(uint32_t *pixels,const uint8_t *ops,int length,
                               const CanvasSprite *sprites,int count){
    canvas_process(pixels,ops,length,sprites,count);
}
static inline CanvasCue canvas_cue(const uint8_t *ops,int length){
    return canvas_process(NULL,ops,length,NULL,0);
}
static inline void canvas_note(CanvasAudio *a,int voice,int midi,int gain){
    if(midi>0 && midi<=127 && voice>=0 && voice<6 && gain>0)
        lge_note(&a->effects,midi,voice,gain>100?100:gain);
}
static inline void canvas_trigger(CanvasAudio *a,CanvasCue c,int count){
    if(c.song>=-1 && c.song<count && a->track!=c.song+1){
        a->track=c.song+1;a->position=0;
        memset(&a->music,0,sizeof a->music);
    }
    for(unsigned i=0;i<c.prior && i<63;i++){
        CanvasNote n=c.notes[i];canvas_note(a,n.voice,n.midi,n.gain);
    }
    canvas_note(a,c.voice,c.midi,c.gain);
}
static inline float canvas_sample(CanvasAudio *a,const LgeScore *scores,int count){
    const LgeScore *song=(a->track>0 && a->track<=count && scores)?scores+a->track-1:NULL;
    float music=0,effect=0;
    if(song && song->bpm>0 && song->count>=0 && song->count<=12)music=lge_sample(&a->music,song,0);
    if(a->effects.next)effect=lge_sample(&a->effects,NULL,0);
    return .76f*music+.8f*effect;
}
// Both Studio and the stripped SDL player consume this same stereo mix.
static inline void canvas_stereo(CanvasAudio *a,const LgeScore *scores,const CanvasLoop *loops,
                                 int count,float *out){
    const CanvasLoop *loop=loops && a->track>0 && a->track<=count ? loops+a->track-1 : NULL;
    if(loop && loop->frames){
        if(a->position>=loop->frames)a->position=0;
        const int16_t *p=loop->pcm+2*a->position++;
        float fx=a->effects.next?.8f*lge_sample(&a->effects,NULL,0):0;
        for(int i=0;i<2;i++)out[i]=fx+p[i]*(.76f/32768.f);
    }else{
        out[0]=out[1]=canvas_sample(a,scores,count);
    }
    for(int i=0;i<2;i++)out[i]=fminf(1.f,fmaxf(-1.f,out[i]));
}
#endif
