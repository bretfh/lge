// Hidden, fixed-rate playback. Measure this process including driver threads.
// One busy CPU core is 100%. RSS includes shared mappings and driver memory.
#include <unistd.h>
#include <time.h>

static double resident_mib(void){
    FILE *in=fopen("/proc/self/statm","r");
    unsigned long pages=0;
    require(in && fscanf(in,"%*u %lu",&pages)==1,"read process memory");
    fclose(in);
    return (double)pages*sysconf(_SC_PAGESIZE)/1048576.;
}
static void bench_frame(int mode,int tick){
    // In Courtyard this alternates between the two switches, clear of walls.
    const int interval=mode==2?30:60;
    if(mode && tick%interval==0){
        bool right=(tick/interval)%2==0;
        game(KEY,right?SDL_SCANCODE_A:SDL_SCANCODE_D,0,0);
        game(KEY,right?SDL_SCANCODE_D:SDL_SCANCODE_A,1,0);
    }
    if(mode==2 && tick%interval==15)game(KEY,SDL_SCANCODE_UNKNOWN,0,0);
    game(ADVANCE,1,0,0);
    draw(false);
    require(SDL_GL_SwapWindow(window),"benchmark swap");
}
static void benchmark_scene(void){
    const char *names[]={"idle","continuous","start-stop"};
    for(int mode=0;mode<3;mode++){
        game(RESET,INITIAL,1,0);
        // Exercise this workload before measuring, then start from spawn.
        for(int i=0;i<60;i++)bench_frame(mode,i);
        game(RESET,INITIAL,1,0);
        glFinish();
        const int frames=300;
        const Uint64 start=SDL_GetTicksNS();
        const clock_t cpu=clock();
        double rss=0,peak=0;
        int late=0;
        for(int i=0;i<frames;i++){
            SDL_Event event;
            while(SDL_PollEvent(&event))if(event.type==SDL_EVENT_QUIT)return;
            bench_frame(mode,i);
            if(i%30==29){
                double sample=resident_mib();
                rss+=sample;
                if(sample>peak)peak=sample;
            }
            Uint64 deadline=start+1000000000ULL*(i+1)/RATE;
            Uint64 now=SDL_GetTicksNS();
            if(now<deadline)SDL_DelayPrecise(deadline-now);
            else late++;
        }
        glFinish();
        double wall=(SDL_GetTicksNS()-start)/1e9;
        double seconds=(double)(clock()-cpu)/CLOCKS_PER_SEC;
        fprintf(stderr,"BENCH %s %dx%d %d frames %.2f fps %.2f%% CPU %.3f ms CPU/frame "
                       "%.1f MiB mean RSS %.1f MiB max sampled RSS %d late submissions\n",
                names[mode],w,h,frames,frames/wall,100*seconds/wall,1000*seconds/frames,
                rss/(frames/30),peak,late);
    }
}
