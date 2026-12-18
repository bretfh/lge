static void verify(void){
    game(RESET,INITIAL,15,0);
    draw(false);
    require(world_count==65 && pass_count==6 && menu==3 && NCLIPS==3,"initial scene");
    unsigned char *first=capture();
    for(int i=1;i<=120;i++){
        game(ADVANCE,1,0,0);draw(false);
        if(i==40){
            unsigned char *later=capture();
            require(changed(first,later,30,10,95,80)>1000,"orbiting bodies");
            free(later);save_frame();
        }
        require(SDL_GL_SwapWindow(window),"orbit swap");
    }
    free(first);
    for(int i=0;i<100 && !SDL_GetAtomicInt(&signal_seen);i++)SDL_Delay(5);
    require(plays==4 && SDL_GetAtomicInt(&signal_seen),"four crossings with non-silent mixed audio");
    fprintf(stderr,"PASS %u natural chimes through SDL postmix, %zu WAV takes\n",plays,NCLIPS);
    exercise(SDL_SCANCODE_SPACE);draw(false);require(menu==2,"pause");
    press(183,235);draw(false);require(menu==0,"sound off");
    press(75,235);draw(false);require(menu==1,"resume");
    for(int i=0;i<20;i++){game(ADVANCE,6,0,0);draw(false);}
    require(plays==4,"no chimes while muted");
    exercise(SDL_SCANCODE_M);draw(false);require(menu==3 && plays==5,"sound on");
    unsigned before=plays;
    Uint64 now=SDL_GetTicks();
    play_one(0,700,now);play_one(0,700,now+1);play_one(0,701,now+1);
    require(plays==before+2 && blocked==1,"per-source throttle");
    press(138,276);draw(false);require(world_count==129,"grow");
    for(int i=0;i<3;i++){press(138,276);draw(false);}
    require(world_count==513,"maximum population");
    for(int i=0;i<9;i++){press(65,276);draw(false);}
    require(world_count==5,"minimum population");
    int views=view_changes;
    exercise(SDL_SCANCODE_W);draw(false);
    exercise(SDL_SCANCODE_Q);draw(false);
    SDL_Event e;SDL_zero(e);
    e.type=SDL_EVENT_MOUSE_MOTION;e.motion.state=SDL_BUTTON_RMASK;e.motion.xrel=135;
    input(&e);draw(false);
    require(view_changes==views+3,"camera controls");
    fprintf(stderr,"PASS Orrery 6 passes, 5..513 instances, all menu buttons, camera and sound throttle\n");
}
