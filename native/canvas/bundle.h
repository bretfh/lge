// Linux x86-64 Canvas template. The Studio writer appends an aligned
// Miser image, assets, then two little-endian offsets and the format tag.
// Views into the immutable mapping stay valid across VM garbage collections.
#pragma once
#include <sys/mman.h>
#include <sys/stat.h>
#include <fcntl.h>
#include <unistd.h>

uint64_t canvas_image_start;
static CanvasSprite sprites[256];
static LgeScore songs[32];
static CanvasLoop loops[32];
static int SPRITE_COUNT,SONG_COUNT;
static const char *title,*credits;

typedef struct {const uint8_t *p;size_t left;} Bundle;
static const void *take_bytes(Bundle *in,size_t size){
    if(size>in->left)return NULL;
    const void *p=in->p;
    in->p+=size;in->left-=size;
    return p;
}
static int take_word(Bundle *in){
    const void *p=take_bytes(in,4);
    int n=-1;
    if(p)memcpy(&n,p,4);
    return n;
}
static const char *take_string(Bundle *in){
    int n=take_word(in);
    if(n<1 || n>1048576 || n%4)return NULL;
    const char *s=take_bytes(in,(size_t)n);
    return s && !s[n-1]?s:NULL;
}
static bool load_bundle(void){
    struct stat st;
    int fd=open("/proc/self/exe",O_RDONLY);
    if(fd<0)return false;
    if(fstat(fd,&st) || st.st_size<24){close(fd);return false;}
    size_t size=(size_t)st.st_size;
    const uint8_t *base=mmap(NULL,size,PROT_READ,MAP_PRIVATE,fd,0);
    close(fd);
    if(base==MAP_FAILED || memcmp(base+size-8,"LGECAN01",8))return false;
    uint64_t start;
    memcpy(&canvas_image_start,base+size-24,8);
    memcpy(&start,base+size-16,8);
    if(canvas_image_start%8 || canvas_image_start>=start || start%4 || start>size-24)return false;
    Bundle b={base+start,size-24-start};
    title=take_string(&b);credits=take_string(&b);
    SPRITE_COUNT=take_word(&b);SONG_COUNT=take_word(&b);
    if(!title || !credits || SPRITE_COUNT<0 || SPRITE_COUNT>256 || SONG_COUNT<0 || SONG_COUNT>32)return false;
    for(int i=0;i<SPRITE_COUNT;i++){
        CanvasSprite *s=sprites+i;
        s->w=take_word(&b);s->h=take_word(&b);s->n=take_word(&b);s->fps=take_word(&b);
        if(s->w<1||s->w>160||s->h<1||s->h>128||s->n<1||s->n>32||s->fps<1||s->fps>60)return false;
        s->pixels=take_bytes(&b,4u*s->w*s->h*s->n);
        if(!s->pixels)return false;
    }
    for(int i=0;i<SONG_COUNT;i++){
        LgeScore *song=songs+i;
        song->bpm=take_word(&b);song->count=take_word(&b);
        if(song->bpm<40||song->bpm>240||song->count<1||song->count>12)return false;
        for(int j=0;j<song->count;j++){
            LgePart *p=song->parts+j;
            p->voice=take_word(&b);p->gain=take_word(&b);
            if(p->voice<0||p->voice>5||p->gain<0||p->gain>100)return false;
            for(int k=0;k<32;k++){
                int key=take_word(&b);
                if(key && (key<24||key>96))return false;
                p->notes[k]=key;
            }
        }
        unsigned n=(unsigned)take_word(&b);
        if(n){
            if(n!=32u*(1440000u/song->bpm))return false;
            loops[i].frames=n;loops[i].pcm=take_bytes(&b,n*4u);
            if(!loops[i].pcm)return false;
        }
    }
    return b.left==0;
}
