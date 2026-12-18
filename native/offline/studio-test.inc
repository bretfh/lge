// Test the public SDL input path too, including both ways a held key ends.
// A valid project may have no player or switches, or spawn against a wall.
static void verify(void){
    game(RESET,INITIAL,1,0);
    draw(false);
    int figures=0;
    while(palettes[figures].name)figures++;
    require(pass_count==(figures?4:2) && pose_uploads==figures,"Studio graph");
    unsigned char *first=capture();
    exercise(SDL_SCANCODE_E);
    for(int i=0;i<60;i++){
        game(ADVANCE,1,0,0);draw(false);
        require(SDL_GL_SwapWindow(window),"scene swap");
    }
    draw(false);
    unsigned char *used=capture();
    int interaction=changed(first,used,0,0,100,100);
    free(used);
    if(figures<=1)exercise(SDL_SCANCODE_DOWN);
    if(figures==1){
        // Capture the crossing with the gate raised and the avatar in motion.
        exercise(SDL_SCANCODE_D);
        game(ADVANCE,25,0,0);
    }
    draw(false);save_frame();
    exercise(SDL_SCANCODE_R);
    draw(false);
    unsigned char *again=capture();
    require(!changed(first,again,0,0,100,100),"restart restores scene");
    free(again);
    int movement=0;
    for(int i=0;i<2;i++){
        exercise(SDL_SCANCODE_R);
        exercise(SDL_SCANCODE_W);
        game(ADVANCE,15,0,0);draw(false);
        unsigned char *moved=capture();
        movement=changed(first,moved,0,0,100,100);
        SDL_Event e;SDL_zero(e);
        e.type=i?SDL_EVENT_WINDOW_FOCUS_LOST:SDL_EVENT_KEY_UP;
        if(!i)e.key.scancode=SDL_SCANCODE_W;
        input(&e);
        game(ADVANCE,15,0,0);draw(false);
        unsigned char *still=capture();
        if(figures){
            // Compare the same animation instant with a known 15-tick walk.
            free(moved);
            exercise(SDL_SCANCODE_R);
            exercise(SDL_SCANCODE_W);
            game(ADVANCE,15,0,0);
            game(KEY,SDL_SCANCODE_W,0,0);
            game(ADVANCE,15,0,0);draw(false);
            moved=capture();
        }
        require(!changed(moved,still,0,0,100,100),"stuck movement key");
        free(moved);free(still);
    }
    free(first);
    int before=view_changes;
    SDL_Event drag;SDL_zero(drag);
    drag.type=SDL_EVENT_MOUSE_MOTION;drag.motion.state=SDL_BUTTON_RMASK;drag.motion.xrel=100;
    input(&drag);draw(false);
    require(view_changes==before+1,"orbit view");
    fprintf(stderr,"PASS Studio restart, key release, focus loss, orbit, %d pixels changed after E, %d after W\n",
            interaction,movement);
}
