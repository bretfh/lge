static void verify(void){
    game(RESET,INITIAL,1,0);
    draw(false);
    require(menu==3 && array_layers==32 && pass_count==7 && world_count==3,"scene setup");
    press(80,276);draw(false);require(menu==2,"orbit off");
    unsigned char *first=capture();
    int views=view_changes;
    for(int i=1;i<=120;i++){
        game(ADVANCE,1,0,0);
        draw(false);
        if(i==6)save_frame();
        if(i==14){
            unsigned char *now=capture();
            int arm=changed(first,now,32,54,68,75),clock=changed(first,now,0,90,25,95);
            require(views==view_changes && arm>100 && clock>5,"fixed-camera wave and clock");
            fprintf(stderr,"Arm %d pixels, clock %d pixels changed with fixed camera\n",arm,clock);
            press(195,276);draw(false);require(menu==0,"arm off");
            unsigned char *off=capture();
            require(changed(now,off,10,59,23,65)>15,"menu caption");
            require(changed(now,off,32,54,68,75)>100,"arm toggle");
            free(off);free(now);
        }
        if(i==28){
            press(195,276);draw(false);require(menu==2,"arm on");
            exercise(SDL_SCANCODE_W);draw(false);
            exercise(SDL_SCANCODE_Q);draw(false);
            SDL_Event e;SDL_zero(e);
            e.type=SDL_EVENT_MOUSE_MOTION;e.motion.state=SDL_BUTTON_RMASK;e.motion.xrel=135;
            input(&e);draw(false);
            require(view_changes==views+3,"zoom, height and right-drag controls");
            press(80,276);draw(false);require(menu==3,"orbit on");
        }
        require(SDL_GL_SwapWindow(window),"Stage swap");
    }
    free(first);
    require(view_changes>views+80 && pose_uploads>=120 && fabsf(elapsed-4.0f)<0.001f,"Stage clock and orbit");
    fprintf(stderr,"PASS Stage 120 ticks, %d passes, %d texture layers, %d poses, %d views, both menu buttons\n",
            pass_count,array_layers,pose_uploads,view_changes);
}
