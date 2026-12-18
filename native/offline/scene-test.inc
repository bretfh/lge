#if defined(TEST_STAGE) || defined(TEST_ORRERY)
static void press(int x,int y){
    SDL_Event e;SDL_zero(e);
    int ww,wh;SDL_GetWindowSize(window,&ww,&wh);
    e.type=SDL_EVENT_MOUSE_BUTTON_DOWN;e.button.button=SDL_BUTTON_LEFT;
    e.button.x=(vx+x*(float)vw/WIDTH)*ww/w;
    e.button.y=(vy+y*(float)vh/HEIGHT)*wh/h;
    input(&e);
}
#endif
static unsigned char *capture(void){
    unsigned char *pixels=malloc((size_t)w*h*4);
    require(pixels,"pixel buffer");
    glReadPixels(0,0,w,h,GL_RGBA,GL_UNSIGNED_BYTE,pixels);
    require(glGetError()==GL_NO_ERROR,"pixel readback");
    return pixels;
}
static int changed(const unsigned char *a,const unsigned char *b,int x0,int y0,int x1,int y1){
    int n=0;
    for(int y=h*y0/100;y<h*y1/100;y++)
        for(int x=w*x0/100;x<w*x1/100;x++){
            size_t p=4*((size_t)y*w+x);
            if(memcmp(a+p,b+p,3))n++;
        }
    return n;
}
static void save_frame(void){
    const char *path=getenv("LGE_TEST_FRAME");
    if(!path || !*path)return;
    unsigned char *now=capture();
    SDL_Surface *s=SDL_CreateSurfaceFrom(w,h,SDL_PIXELFORMAT_RGBA32,now,4*w);
    require(s && SDL_FlipSurface(s,SDL_FLIP_VERTICAL) && SDL_SavePNG(s,path),"capture");
    SDL_DestroySurface(s);free(now);
}
#if defined(TEST_STAGE)
#include "stage-test.inc"
#elif defined(TEST_ORRERY)
#include "orrery-test.inc"
#elif defined(TEST_STUDIO)
#include "studio-test.inc"
#else
static void verify(void){
    game(RESET,INITIAL,1,0);
    for(int i=0;i<120;i++){
        game(ADVANCE,1,0,0);
        draw(false);
        require(SDL_GL_SwapWindow(window),"graph swap");
    }
    fprintf(stderr,"PASS 120 ticks, %d passes\n",pass_count);
}
#endif
