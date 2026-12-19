// Compile as C for the player and C++ for Studio. This needs no SDL or VM.
#include "canvas.h"
#include <assert.h>
#include <stdio.h>

static uint32_t storage[CANVAS_W*CANVAS_H+2];
static uint32_t *pixels=storage+1;
static const uint32_t texels[]={0,1,2,3,0xff010203,0xff142536,0xff445566,0xffaabbcc};
static const CanvasSprite sheet[]={{2,2,2,8,texels}};

int main(void){
    // Negative origin, signed line coordinates, layered alpha, flipped frame
    // and two cues. No operation beyond the terminator may run.
    const uint8_t stream[]={
        1,255,255,255,255,3,0,3,0, 255,0,0,255,
        1,0,0,0,0,1,0,1,0, 0,0,255,128,
        2,255,255,3,0,5,0,3,0, 10,20,30,255,
        5,1,0,0,0,0,0,0,0,
        3,10,0,4,0,0,0,3,0,2,0,3,0,
        4,0,0,10,0,1,0,255,255,255,255,3,'a','\n','A',
        5,255,255,4,0,61,0,70,0,0,
        1,0,0,0,0,1,0,1,0, 0,0,0,255
    };
    storage[0]=42;storage[CANVAS_W*CANVAS_H+1]=73;
    for(int n=0;n<=(int)sizeof stream;n++){
        canvas_draw(pixels,stream,n,sheet,1);
        CanvasCue cue=canvas_cue(stream,n);
        if(n<39+9)assert(cue.song==-2);
        assert(storage[0]==42 && storage[CANVAS_W*CANVAS_H+1]==73);
    }
    assert(pixels[0]==0xff80007f && pixels[1]==0xff0000ff && pixels[2]==0xff000000);
    assert(pixels[3*CANVAS_W]==0xff1e140a && pixels[3*CANVAS_W+5]==0xff1e140a);
    assert(pixels[4*CANVAS_W+10]==texels[7] && pixels[5*CANVAS_W+11]==texels[7]);
    assert(pixels[7*CANVAS_W+13]==texels[4] && pixels[7*CANVAS_W+14]==0xff000000);
    assert(pixels[10*CANVAS_W+1]==0xffffffff && pixels[18*CANVAS_W+1]==0xffffffff);
    for(int i=33;i<127;i++){
        const uint8_t *g=canvas_glyph(i);
        unsigned bits=0;
        for(int y=0;y<7;y++){assert(g[y]<32);bits|=g[y];}
        assert(bits);
    }
    CanvasCue last=canvas_cue(stream,sizeof stream);
    assert(last.song==-1 && last.voice==4 && last.midi==61 && last.gain==70);
    CanvasAudio a;
    memset(&a,0,sizeof a);
    const LgeScore score={90,1,{{1,50,{62}}}};
    CanvasCue start={0,0,0,0,0,{{0,0,0}}};
    canvas_trigger(&a,start,1);
    canvas_sample(&a,&score,1);
    canvas_trigger(&a,start,1);
    assert(a.track==1 && a.music.step==1);
    canvas_trigger(&a,last,1);
    assert(a.track==0 && a.effects.next==1);
    float power=0;
    for(int i=0;i<512;i++)power+=fabsf(canvas_sample(&a,&score,1));
    assert(power>0);
    const uint8_t chord[]={5,0,0,1,0,60,0,70,0, 5,0,0,2,0,50,0,90,0,0};
    canvas_trigger(&a,canvas_cue(chord,sizeof chord),1);
    assert(a.effects.next==3);
    memset(&a.effects,0,sizeof a.effects);
    const int16_t pcm[]={1000,-1000,2000,-2000};
    CanvasLoop loop={pcm,2};
    float pair[2];
    canvas_stereo(&a,&score,&loop,1,pair);
    assert(pair[0]>0 && pair[0]==-pair[1]);
    float first=pair[0];
    canvas_trigger(&a,start,1);
    canvas_stereo(&a,&score,&loop,1,pair);
    assert(pair[0]==2*first);
    canvas_stereo(&a,&score,&loop,1,pair);
    assert(pair[0]==first);
    puts("Canvas clipping, blending, animation, font, partial input and sound passed.");
    return 0;
}
