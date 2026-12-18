// Every data edit passes back through the same revision check and undo path.
static Json *namedEntry(const char *name){
    Json *entry=json_object_new_object();
    json_object_object_add(entry,"name",json_object_new_string(name));return entry;
}
static int chooseEntry(const char *id,Json *list,int i,float width){
    int n=int(count(list));i=std::clamp(i,0,n);
    SetNextItemWidth(width);
    if(BeginCombo(id,i<n?str(at(list,i),"name"):"+ New")){
        for(int j=0;j<=n;j++){
            PushID(j);
            if(Selectable(j<n?str(at(list,j),"name"):"+ New",i==j))i=j;
            PopID();
        }
        EndCombo();
    }
    return i;
}
static void effectTab(Json *data){
    static int i=0,old=-1,rev=-1,voice=0,note=60,gain=70;
    static char name[128];
    auto list=get(data,"effects");
    i=chooseEntry("##sound-effect",list,i,206);
    if(old!=i||rev!=num(data,"serial")){
        old=i;rev=num(data,"serial");*name=0;
        if(i<int(count(list))){
            auto fx=at(list,i);
            voice=num(fx,"voice");gain=num(fx,"gain");note=num(fx,"midi");
            snprintf(name,sizeof name,"%s",str(fx,"name"));
        }
    }
    SameLine();SetNextItemWidth(210);InputTextWithHint("##name","Event name",name,sizeof name);
    SameLine();BeginDisabled(!*name);
    if(Button("Save effect")){
        auto obj=namedEntry(name);
        json_object_object_add(obj,"voice",json_object_new_int(voice));
        json_object_object_add(obj,"midi",json_object_new_int(note));
        json_object_object_add(obj,"gain",json_object_new_int(gain));
        preview::edit("effect",i,obj);
    }
    EndDisabled();Separator();
    SetNextItemWidth(256);Combo("Instrument",&voice,"Glass\0Strings\0Reed bass\0Drum\0Brush\0Breath\0");
    SliderInt("Pitch",&note,24,96,"%d",ImGuiSliderFlags_AlwaysClamp);
    SliderInt("Level",&gain,0,100,"%d",ImGuiSliderFlags_AlwaysClamp);
    if(Button("Audition")&&openSound()){lge_note(&synthesizer,note,voice,gain);tailSamples=144000;}
    SameLine();TextColored(muted,"Use (effect \"%s\") in the game update.",name);
    soundPump();
}
static void stageTab(Json *data){
    using namespace preview;
    static int i=0,old=-1,rev=-1,w=12,h=8,size=32,layer=0,brush=0;
    static char name[128];
    static bool painting=false,grid=true,isolate=false;
    static std::vector<std::vector<std::string>> rows;
    static std::vector<std::pair<char,std::string>> brushes;
    auto list=get(data,"stages"),bank=get(data,"sprites");
    refresh(data);
    i=chooseEntry("##stage",list,i,180);
    bool fresh=i==int(count(list));
    if(old!=i||rev!=serial){
        if(old!=i)layer=brush=0;
        old=i;rev=serial;painting=false;
        *name=0;rows.clear();brushes.clear();
        if(!fresh){
            auto stage=at(list,i),layers=get(stage,"layers"),tools=get(stage,"brushes");
            size=num(stage,"size");snprintf(name,sizeof name,"%s",str(stage,"name"));
            for(size_t l=0;l<count(layers);l++){
                rows.emplace_back();auto r=at(layers,l);
                for(size_t y=0;y<count(r);y++)rows.back().emplace_back(json_object_get_string(at(r,y)));
            }
            for(size_t j=0;j<count(tools);j++)
                brushes.emplace_back(str(at(tools,j),"key")[0],str(at(tools,j),"sprite"));
            w=int(rows[0][0].size());h=int(rows[0].size());
            layer=std::min(layer,int(rows.size())-1);brush=std::max(0,std::min(brush,int(count(bank))-1));
        }
    }
    auto save=[&](){
        auto obj=namedEntry(name),layers=json_object_new_array(),tools=json_object_new_array();
        json_object_object_add(obj,"size",json_object_new_int(size));
        for(auto &l:rows){
            auto r=json_object_new_array();
            for(auto &s:l)json_object_array_add(r,json_object_new_string(s.c_str()));
            json_object_array_add(layers,r);
        }
        for(auto &b:brushes){
            auto item=json_object_new_object();
            json_object_object_add(item,"key",json_object_new_string_len(&b.first,1));
            json_object_object_add(item,"sprite",json_object_new_string(b.second.c_str()));
            json_object_array_add(tools,item);
        }
        json_object_object_add(obj,"layers",layers);json_object_object_add(obj,"brushes",tools);
        edit("stage",i,obj);
    };
    SameLine();SetNextItemWidth(180);InputTextWithHint("##name","Stage name",name,sizeof name);
    if(fresh){
        SliderInt("Columns",&w,1,60,"%d",ImGuiSliderFlags_AlwaysClamp);
        SliderInt("Rows",&h,1,33,"%d",ImGuiSliderFlags_AlwaysClamp);
        SliderInt("Grid pixels",&size,2,128,"%d",ImGuiSliderFlags_AlwaysClamp);
        BeginDisabled(!*name);
        if(Button("Create stage")){rows={{std::vector<std::string>(h,std::string(w,'.'))}};save();}
        EndDisabled();return;
    }
    SameLine();if(Button("Rename")&&*name)save();
    SameLine();Checkbox("Grid",&grid);SameLine();Checkbox("Solo layer",&isolate);
    SameLine();Text("%d x %d    /    %d px",w,h,size);
    BeginChild("brushes",{185,-1},ImGuiChildFlags_Borders);
    heading("LAYERS");
    for(int j=0;j<int(rows.size());j++){
        std::string label="Layer "+std::to_string(j+1);
        if(Selectable(label.c_str(),layer==j))layer=j;
    }
    if(rows.size()<8&&Button("+ Layer")){rows.emplace_back(h,std::string(w,'.'));save();}
    Separator();heading("SPRITE BRUSH");
    if(!count(bank))TextWrapped("Draw a sprite on the Pixels tab first.");
    for(int j=0;j<int(count(bank));j++){
        std::string s=str(at(bank,j),"name"),label=s;
        for(auto &b:brushes)if(b.second==s)label=std::string(1,b.first)+"   "+s;
        PushID(j);if(Selectable(label.c_str(),brush==j))brush=j;PopID();
    }
    EndChild();SameLine();
    BeginChild("canvas");
    TextColored(muted,"Drag to paint    /    Right drag erases    /    Top left is the stage origin");
    float z=std::min(GetContentRegionAvail().x/w,(GetContentRegionAvail().y-7)/h);
    if(z<1){EndChild();return;}
    auto origin=GetCursorScreenPos();
    InvisibleButton("##map",{w*z,h*z},ImGuiButtonFlags_MouseButtonLeft|ImGuiButtonFlags_MouseButtonRight);
    if(IsItemActive()&&IsItemHovered()&&count(bank)){
        int c=std::clamp(int((GetIO().MousePos.x-origin.x)/z),0,w-1);
        int r=std::clamp(int((GetIO().MousePos.y-origin.y)/z),0,h-1);
        char tile='.';
        if(!IsMouseDown(1)){
            std::string s=str(at(bank,brush),"name");
            for(auto &b:brushes)if(b.second==s)tile=b.first;
            if(tile=='.'){
                for(char ch:std::string("0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz#@~*^+%$!")){
                    if(std::none_of(brushes.begin(),brushes.end(),[&](auto &b){return b.first==ch;})){
                        tile=ch;brushes.emplace_back(ch,s);break;
                    }
                }
            }
        }
        if((tile!='.'||IsMouseDown(1))&&rows[layer][r][c]!=tile){rows[layer][r][c]=tile;painting=true;}
    }
    if(painting&&!IsMouseDown(0)&&!IsMouseDown(1)){painting=false;save();}
    auto d=GetWindowDrawList();
    d->AddRectFilled(origin,{origin.x+w*z,origin.y+h*z},IM_COL32(13,17,27,255));
    // One composited texture, even for a large map with dense art.
    // Drawing every colored run as ImGui geometry overflows its 16-bit indices.
    int width=std::min(w*size,2048),height=std::min(h*size,2048);
    static std::vector<uint32_t> raster;
    raster.assign(width*height,0);
    int ids[128];std::fill_n(ids,128,-1);
    for(auto &b:brushes)for(int j=0;j<int(count(bank));j++)
        if(b.second==str(at(bank,j),"name"))ids[int(b.first)]=j;
    for(int l=0;l<int(rows.size());l++)if(!isolate||layer==l)
        for(int r=0;r<h;r++)for(int c=0;c<w;c++){
            int idx=ids[int(rows[l][r][c])];
            if(idx<0)continue;
            auto &a=sprites[idx];
            int left=c*width/w,top=r*height/h;
            int xmax=std::min(width,left+(a.w*width+w*size-1)/(w*size));
            int ymax=std::min(height,top+(a.h*height+h*size-1)/(h*size));
            for(int y=top;y<ymax;y++)for(int x=left;x<xmax;x++){
                int u=(x-left)*w*size/width,v=(y-top)*h*size/height;
                auto rgb=a.pixels[v*a.w+u];
                if(rgb)raster[y*width+x]=rgb;
            }
        }
    if(!tex[2])glGenTextures(1,&tex[2]);
    glBindTexture(GL_TEXTURE_2D,tex[2]);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_NEAREST);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_NEAREST);
    glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA,width,height,0,GL_RGBA,GL_UNSIGNED_BYTE,raster.data());
    d->AddImage(ImTextureID(tex[2]),origin,{origin.x+w*z,origin.y+h*z});
    if(grid){
        for(int j=0;j<=w;j++)d->AddLine({origin.x+j*z,origin.y},{origin.x+j*z,origin.y+h*z},0x4affffff);
        for(int j=0;j<=h;j++)d->AddLine({origin.x,origin.y+j*z},{origin.x+w*z,origin.y+j*z},0x4affffff);
    }
    EndChild();
}
static void gameTab(Json *data){
    using namespace preview;
    visible=GetFrameCount();input=-1;
    static char source[131072],name[128],buildName[49]="my-game";
    static std::string loadedScript,loadedName,loadedFile;
    static int codeIndex=0,old=-1,revision=-1,alternative=0;
    static bool code=false,mouseMode=false;
    static int startFrame=-1;
    static char trace[1024]="inputs.txt";
    static int taps=0,last=-1;
    if(Button(code?"Preview":"Edit Lisp")){code=!code;playing=false;}
    auto list=get(data,"scripts");
    SameLine();TextColored(muted,"Game scripts have full local access. Run or export only trusted code.");
    if(code){
        codeIndex=chooseEntry("##script",list,codeIndex,195);
        auto item=at(list,codeIndex);
        if(old!=codeIndex||loadedFile!=str(data,"file")||
           (revision!=num(data,"serial") && (loadedScript!=str(item,"source")||loadedName!=str(item,"name")))){
            old=codeIndex;revision=num(data,"serial");
            loadedScript=str(item,"source");loadedName=str(item,"name");loadedFile=str(data,"file");
            snprintf(source,sizeof source,"%s",item?str(item,"source"):"(defun boot (seed) (declare (ignore seed)))\n(defun update ())\n(defun draw () (text \"HELLO\" 18 24 #xffffff 2))\n");
            snprintf(name,sizeof name,"%s",item?str(item,"name"):"");
        }
        SameLine();SetNextItemWidth(170);InputTextWithHint("##name","Script name",name,sizeof name);
        SameLine();BeginDisabled(!*name);
        if(Button("Save script")){
            auto obj=namedEntry(name);
            json_object_object_add(obj,"source",json_object_new_string(source));
            edit("script",codeIndex,obj);
        }
        EndDisabled();SameLine();BeginDisabled(!ready);if(Button("Apply saved code live"))execute("apply");EndDisabled();
        SameLine();BeginDisabled(codeIndex==0||codeIndex==int(count(list)));
        if(Button("Earlier")){send("workshop","earlier");number("index",codeIndex--);}
        EndDisabled();
        if(loadedName!=name||loadedScript!=source)
            TextColored(mint,"Draft    /    Save script before switching scripts, applying or exporting.");
        else TextColored(muted,"30 Hz    /    480 x 270    /    (boot seed)   (update)   (draw)    /    Scripts load in list order");
        InputTextMultiline("##game-source",source,sizeof source,{-1,-1},ImGuiInputTextFlags_AllowTabInput);
        return;
    }
    SetNextItemWidth(95);InputInt("Seed",&seed,0);
    SameLine();BeginDisabled(!count(list));
    if(Button(ready?"Restart":"Run trusted Lisp")){execute("run",seed);startFrame=GetFrameCount()+1;}
    EndDisabled();SameLine();BeginDisabled(!ready);
    if(Button(playing?"Pause":"Play")){playing=!playing;replaying=false;}
    SameLine();BeginDisabled(!end||playing);
    if(Button("Replay")){if(tick==end)execute("seek",0);playing=replaying=true;}
    EndDisabled();
    SameLine();if(Button("Step")){playing=replaying=false;execute("step");}
    SameLine();if(Button("Stop"))execute("stop");
    EndDisabled();SameLine();SetNextItemWidth(138);InputText("##build",buildName,sizeof buildName);
    SameLine();BeginDisabled(!count(list)||num(model,"building"));
    if(Button(num(model,"building")?"Building...":"Export trusted game"))send("canvas-export",nullptr,buildName);
    EndDisabled();SameLine();TextColored(mint,"%s",str(get(model,"export"),"state"));
    if(GetFrameCount()==startFrame && ready)playing=true;
    if(!ready){TextWrapped("Create sprites and stages, then save your game in Edit Lisp. The editor uses SBCL and the export uses Miser.");return;}
    int cursor=tick;
    if(!playing){
        SetNextItemWidth(260);
        if(SliderInt("##seek",&cursor,0,end,"%d",ImGuiSliderFlags_AlwaysClamp))execute("seek",cursor);
        SameLine();Text("Frame %d / %d",tick,end);
        SameLine();SetNextItemWidth(122);
        if(BeginCombo("##pick","Input")){
            static const char *keys[]={"No buttons","Up","Right","Down","Left","Enter","Shift","X","Escape","Q","E"};
            for(int k=0;k<11;k++)if(Selectable(keys[k]))alternative=k?(1<<(17+k)):0;
            EndCombo();
        }
        SameLine();SetNextItemWidth(112);InputInt("##input",&alternative,0);
        SameLine();BeginDisabled(!tick);if(Button("Branch input"))execute("replace",alternative);EndDisabled();
        if(compare){
            SameLine();if(Button("Restore"))execute("restore");
            SameLine();Text("Orig. %d",referenceTick);
        }
        SetNextItemWidth(300);
        InputTextWithHint("##trace","Recording relative to project folder",trace,sizeof trace);
        SameLine();if(Button("Load recording")&&!action){
            send("canvas","import");
            json_object_object_add(action,"path",json_object_new_string(trace));
        }
        SameLine();TextColored(muted,compare?"Left: edited    /    Right: original":"Use the seed from --record. Replaces timeline.");
    }else TextColored(muted,"Frame %d   /   Arrows or WASD    Space    Shift    X    Q    E    /    F7 pauses",tick);
    if(down(ImGuiKey_F7))playing=!playing;
    float w=std::min(960.f,std::min(GetContentRegionAvail().x,(GetContentRegionAvail().y-4)*480.f/270.f));
    if(compare&&!playing)w=std::min(w,(GetContentRegionAvail().x-10)*.5f);
    if(w<8)return;
    SetCursorPosX(GetCursorPosX()+std::max(0.f,(GetContentRegionAvail().x-(compare&&!playing?2*w+7:w))*.5f));
    auto origin=GetCursorScreenPos();
    Image(ImTextureID(tex[0]),{w,w*270/480});
    if(compare&&!playing){SameLine();Image(ImTextureID(tex[1]),{w,w*270/480});}
    if(!playing||lostFocus||GetIO().WantTextInput){playing=false;taps=0;return;}
    if(replaying){input=-2;return;}
    auto m=GetIO().MousePos;
    int x=std::clamp(int((m.x-origin.x)*480/w),0,479),y=std::clamp(int((m.y-origin.y)*480/w),0,269);
    if(IsItemHovered()&&(GetIO().MouseDelta.x||GetIO().MouseDelta.y))mouseMode=true;
    if(tick!=last){last=tick;taps=0;}
    int flags=0;
    auto held=[&](ImGuiKey k,int mask){
        if(IsKeyDown(k)){flags|=mask;mouseMode=false;}
        if(down(k))taps|=mask;
    };
    held(ImGuiKey_UpArrow,1);held(ImGuiKey_RightArrow,2);held(ImGuiKey_DownArrow,4);held(ImGuiKey_LeftArrow,8);
    held(ImGuiKey_W,1);held(ImGuiKey_D,2);held(ImGuiKey_S,4);held(ImGuiKey_A,8);
    held(ImGuiKey_Space,16);held(ImGuiKey_Enter,16);held(ImGuiKey_LeftShift,32);held(ImGuiKey_X,64);
    held(ImGuiKey_RightShift,32);held(ImGuiKey_Z,16);held(ImGuiKey_KeypadEnter,16);
    held(ImGuiKey_C,256);held(ImGuiKey_V,512);held(ImGuiKey_Tab,64);
    held(ImGuiKey_Escape,128);held(ImGuiKey_Q,256);held(ImGuiKey_E,512);
    if(IsItemHovered())for(int i=0;i<2;i++)if(IsMouseDown(i)){
        mouseMode=true;flags|=16<<i;if(IsMouseClicked(i))taps|=16<<i;
    }
    if(mouseMode)flags|=1024;
    input=x+(y<<9)+((flags|taps)<<18);

}
