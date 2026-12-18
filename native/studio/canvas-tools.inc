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
    EndDisabled();
    SameLine();if(Button("+ New")){i=int(count(list));old=-1;return;}
    Separator();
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
    SameLine();if(Button("+ New")){i=int(count(list));old=-1;return;}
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
    SameLine();Text("%dx%d / %d",w,h,size);
    SameLine();if(Button("Duplicate")){
        std::string base=str(at(list,i),"name"),next;
        for(int suffix=2;;suffix++){
            next=base+" "+std::to_string(suffix);
            bool taken=false;
            for(size_t k=0;k<count(list);k++)if(next==str(at(list,k),"name"))taken=true;
            if(!taken)break;
        }
        snprintf(name,sizeof name,"%s",next.c_str());i=int(count(list));save();return;
    }
    BeginChild("brushes",{185,-1},ImGuiChildFlags_Borders);
    heading("LAYERS");
    for(int j=0;j<int(rows.size());j++){
        std::string label="Layer "+std::to_string(j+1);
        if(Selectable(label.c_str(),layer==j,ImGuiSelectableFlags_NoAutoClosePopups))layer=j;
    }
    if(rows.size()<8&&Button("+ Layer")){rows.emplace_back(h,std::string(w,'.'));save();}
    Separator();heading("SPRITE BRUSH");
    if(!count(bank))TextWrapped("Draw a sprite on the Pixels tab first.");
    for(int j=0;j<int(count(bank));j++){
        std::string s=str(at(bank,j),"name"),label=s;
        for(auto &b:brushes)if(b.second==s)label=std::string(1,b.first)+"   "+s;
        PushID(j);if(Selectable(label.c_str(),brush==j,ImGuiSelectableFlags_NoAutoClosePopups))brush=j;PopID();
    }
    EndChild();SameLine();
    BeginChild("canvas");
    static char newKey[2]={};
    static bool bucket=false;
    auto selectedBrush=[&](){
        for(auto &b:brushes)if(b.second==str(at(bank,brush),"name"))return b.first;
        return '.';
    };
    char current=selectedBrush();
    SetNextItemWidth(33);
    InputTextWithHint("##key","ID",newKey,sizeof newKey);
    SameLine();
    bool allowed=*newKey && count(bank) &&
        strchr("0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz#@~*^+%$!",*newKey)
        && std::none_of(brushes.begin(),brushes.end(),[&](auto &b){return b.first==*newKey;});
    BeginDisabled(!allowed);
    if(Button("Assign key")){
        if(current=='.')brushes.emplace_back(*newKey,str(at(bank,brush),"name"));
        else{
            for(auto &b:brushes)if(b.first==current)b.first=*newKey;
            for(auto &l:rows)for(auto &s:l)std::replace(s.begin(),s.end(),current,*newKey);
        }
        *newKey=0;save();
    }
    EndDisabled();
    hint("Use one unused letter, digit or symbol. Reassigning a brush updates all its layers. Update script references separately.");
    SameLine();
    TextColored(mint,"Key   %c",current);
    SameLine();Checkbox("Flood fill",&bucket);
    SameLine();
    TextColored(muted,"Drag to paint   /   Right drag erases");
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
        if((tile!='.'||IsMouseDown(1))&&rows[layer][r][c]!=tile&&(!bucket||!painting)){
            auto &map=rows[layer];
            char original=map[r][c];
            map[r][c]=tile;painting=true;
            if(bucket){
                std::vector<int> pending={r*w+c};
                while(!pending.empty()){
                    int here=pending.back();pending.pop_back();
                    auto visit=[&](int x,int y){
                        if(x>=0&&x<w&&y>=0&&y<h&&map[y][x]==original){
                            map[y][x]=tile;pending.push_back(y*w+x);
                        }
                    };
                    visit(here%w-1,here/w);visit(here%w+1,here/w);
                    visit(here%w,here/w-1);visit(here%w,here/w+1);
                }
            }
        }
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
// InputText cursor positions are UTF-8 byte offsets. The callback runs only
// while focused, so keep the search request until focus has moved back.
struct ScriptSearch {
    char query[120]={};
    int line=1,col=1,next=0,jump=0;
    bool pending=false,miss=false;
    static int update(ImGuiInputTextCallbackData *d){
        auto &s=*static_cast<ScriptSearch*>(d->UserData);
        if(s.pending){
            s.pending=s.miss=false;
            int offset=0,length=0;
            if(s.jump>0){
                for(int n=1;n<s.jump;n++){
                    auto p=strchr(d->Buf+offset,'\n');
                    if(!p){offset=d->BufTextLen;break;}
                    offset=int(p-d->Buf)+1;
                }
                s.jump=0;
            }else if(*s.query){
                auto p=strstr(d->Buf+std::min(s.next,d->BufTextLen),s.query);
                if(!p)p=strstr(d->Buf,s.query);
                if(!p)s.miss=true;
                else {offset=int(p-d->Buf);length=int(strlen(s.query));s.next=offset+length;}
            }
            if(!s.miss){
                d->SelectionStart=offset;
                d->CursorPos=d->SelectionEnd=offset+length;
            }
        }
        s.line=s.col=1;
        for(int i=0;i<d->CursorPos;i++)
            if(d->Buf[i]=='\n'){s.line++;s.col=1;}
            else if((d->Buf[i]&0xc0)!=0x80)s.col++;
        return 0;
    }
};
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
    static bool clicked=false;
    BeginDisabled(draft);
    if(Button(code?"Preview":"Edit Lisp")){code=!code;playing=false;}
    EndDisabled();
    auto list=get(data,"scripts");
    SameLine();TextColored(muted,"Game scripts have full local access. Run or export only trusted code.");
    if(code){
        static ScriptSearch search;
        static int lineNumber=1;
        bool &changed=draft;
        auto dirty=[&](){return loadedName!=name || loadedScript!=source;};
        bool switchProject=loadedFile!=str(data,"file");
        BeginDisabled(changed&&!switchProject);
        codeIndex=chooseEntry("##script",list,codeIndex,170);
        SameLine();if(Button("+ New"))codeIndex=int(count(list));
        EndDisabled();
        auto item=at(list,codeIndex);
        if(old!=codeIndex||switchProject||
           (revision!=num(data,"serial") && (!changed ||
             (name==std::string(str(item,"name")) && source==std::string(str(item,"source")))))){
            old=codeIndex;revision=num(data,"serial");loadedFile=str(data,"file");
            loadedName=str(item,"name");
            loadedScript=item?str(item,"source"):"(defun boot (seed) (declare (ignore seed)))\n(defun update ())\n(defun draw () (text \"HELLO\" 18 24 #xffffff 2))\n";
            snprintf(source,sizeof source,"%s",loadedScript.c_str());
            snprintf(name,sizeof name,"%s",loadedName.c_str());
            search={};changed=false;
        }
        SameLine();SetNextItemWidth(157);InputTextWithHint("##name","Script name",name,sizeof name);
        SameLine();BeginDisabled(!*name);
        bool conflict=changed && item && (loadedName!=str(item,"name") || loadedScript!=str(item,"source"));
        BeginDisabled(conflict);
        if(Button("Save script") || (*name&&!conflict&&GetIO().KeyCtrl&&down(ImGuiKey_S))){
            auto obj=namedEntry(name);
            json_object_object_add(obj,"source",json_object_new_string(source));
            edit("script",codeIndex,obj);
        }
        EndDisabled();EndDisabled();
        SameLine();BeginDisabled(!ready||changed);
        if(Button("Apply saved code live"))execute("apply");
        EndDisabled();
        SameLine();BeginDisabled(changed||codeIndex==0||codeIndex==int(count(list)));
        if(Button("Earlier")){send("workshop","earlier");number("index",codeIndex--);}
        EndDisabled();
        SameLine();BeginDisabled(!changed);
        if(Button("Revert"))OpenPopup("Discard script draft?");
        EndDisabled();
        if(BeginPopupModal("Discard script draft?",nullptr,ImGuiWindowFlags_AlwaysAutoResize)){
            TextUnformatted("Restore the last saved script and lose these edits?");
            if(Button("Keep editing"))CloseCurrentPopup();
            SameLine();if(Button("Discard draft")){changed=false;old=-1;CloseCurrentPopup();}
            EndPopup();
        }
        if(GetIO().KeyCtrl&&down(ImGuiKey_F))SetKeyboardFocusHere();
        SetNextItemWidth(175);
        if(InputTextWithHint("##find","Find   Ctrl+F",search.query,sizeof search.query))search.next=0;
        SameLine();if(Button("Find next") || down(ImGuiKey_F3))search.pending=true;
        SameLine();SetNextItemWidth(63);InputInt("##line",&lineNumber,0);
        SameLine();if(Button("Go to line")){search.jump=std::max(1,lineNumber);search.pending=true;}
        SameLine();if(Button("Check syntax")&&!action){send("canvas","syntax");put("text",source);}
        SameLine();Text("Ln %d  Col %d",search.line,search.col);
        SameLine();TextColored(changed?mint:muted,"%s",conflict?"Changed on disk. Copy draft, then revert.":
            search.miss?"No match":changed?"Draft   /   Ctrl+S to save":"Saved   /   30 Hz   /   480 x 270");
        static bool focusRequested=false;
        if(search.pending&&!focusRequested)SetKeyboardFocusHere();
        focusRequested=search.pending;
        PushID(codeIndex);
        InputTextMultiline("##game-source",source,sizeof source,{-1,-1},
            (search.pending?0:ImGuiInputTextFlags_AllowTabInput)|ImGuiInputTextFlags_CallbackAlways,ScriptSearch::update,&search);
        PopID();
        changed=dirty();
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
        SameLine();BeginDisabled(!end);
        if(Button("Save recording"))execute("save-recording");
        EndDisabled();
        hint("Save all inputs, including any branch, to a fresh file in output/recordings. The seed is in the filename.");
        SameLine();TextColored(muted,compare?"Left: edited    /    Right: original":"Use the seed from --record. Replaces timeline.");
        static char watch[101]="*tick*";
        SetNextItemWidth(166);InputText("##watch",watch,sizeof watch);
        SameLine();if(Button("Inspect")&&!action){send("canvas","inspect");put("name",watch);}
        SameLine();TextColored(muted,"Inspect a game variable at the current frame");
    }else TextColored(muted,"Frame %d   /   Arrows or WASD    Space    Shift    X    Q    E    /    F7 pauses",tick);
    if(down(ImGuiKey_F7))playing=!playing;
    float w=std::min(960.f,std::min(GetContentRegionAvail().x,(GetContentRegionAvail().y-4)*480.f/270.f));
    if(compare&&!playing)w=std::min(w,(GetContentRegionAvail().x-10)*.5f);
    if(w<8)return;
    SetCursorPosX(GetCursorPosX()+std::max(0.f,(GetContentRegionAvail().x-(compare&&!playing?2*w+7:w))*.5f));
    auto origin=GetCursorScreenPos();
    Image(ImTextureID(tex[0]),{w,w*270/480});
    if(compare&&!playing){SameLine();Image(ImTextureID(tex[1]),{w,w*270/480});}
    if(!playing||lostFocus||GetIO().WantTextInput){playing=false;taps=0;clicked=false;return;}
    if(replaying){input=-2;return;}
    auto m=GetIO().MousePos;
    int x=std::clamp(int((m.x-origin.x)*480/w),0,479),y=std::clamp(int((m.y-origin.y)*480/w),0,269);
    if(IsItemHovered()&&(GetIO().MouseDelta.x||GetIO().MouseDelta.y))mouseMode=true;
    if(tick!=last){last=tick;taps=0;clicked=false;}
    int flags=0;
    auto held=[&](ImGuiKey k,int mask){
        if(IsKeyDown(k))flags|=mask;
        if(down(k)){taps|=mask;mouseMode=false;}
    };
    held(ImGuiKey_UpArrow,1);held(ImGuiKey_RightArrow,2);held(ImGuiKey_DownArrow,4);held(ImGuiKey_LeftArrow,8);
    held(ImGuiKey_W,1);held(ImGuiKey_D,2);held(ImGuiKey_S,4);held(ImGuiKey_A,8);
    held(ImGuiKey_Space,16);held(ImGuiKey_Enter,16);held(ImGuiKey_LeftShift,32);held(ImGuiKey_X,64);
    held(ImGuiKey_RightShift,32);held(ImGuiKey_Z,16);held(ImGuiKey_KeypadEnter,16);
    held(ImGuiKey_C,256);held(ImGuiKey_V,512);held(ImGuiKey_Tab,64);
    held(ImGuiKey_Escape,128);held(ImGuiKey_Q,256);held(ImGuiKey_E,512);
    if(IsItemHovered())for(int i=0;i<2;i++)if(IsMouseDown(i)){
        mouseMode=true;flags|=16<<i;if(!i)clicked=true;if(IsMouseClicked(i))taps|=16<<i;
    }
    // Motion between a Space press and the simulation tick must not convert it to a click.
    if(clicked || (mouseMode&&!((flags|taps)&16)))flags|=1024;
    input=x+(y<<9)+((flags|taps)<<18);

}
