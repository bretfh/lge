#include "../host/score.h"
#include <SDL3/SDL.h>

static bool workshopVisible=false;
static SDL_AudioStream *audition=nullptr;
static std::vector<int16_t> frozen[32];
extern "C" void studio_bind_loop(int index,const void *data,int bytes){
    if(index<0){for(auto &pcm:frozen)pcm.clear();return;}
    if(index>=32 || bytes<=0 || bytes%4)return;
    frozen[index].resize(bytes/2);
    memcpy(frozen[index].data(),data,bytes);
}
static LgeSynth synthesizer{};
static LgeScore arrangement{};
static unsigned silence=0;
static int solo=-1,soundIndex=0;
static bool looping=false;
static int tailSamples=0;
static std::string soundError;
static SDL_AudioStream *rendered=nullptr;
static int cueSerial=0;
static bool awaitingCue=false;
extern "C" int studio_sound_playing(){return looping || tailSamples>0 || rendered;}
static void stopStudioSound(){
    awaitingCue=false;
    if(rendered){SDL_DestroyAudioStream(rendered);rendered=nullptr;}
    if(studio_sound_playing() && audition)SDL_ClearAudioStream(audition);
    looping=false;tailSamples=0;synthesizer={};
}
static void freeStudioSound(){
    stopStudioSound();
    if(audition)SDL_DestroyAudioStream(audition);
    audition=nullptr;
}
static bool openSound(){
    if(rendered || awaitingCue)stopStudioSound();
    if(audition)return true;
    SDL_AudioSpec fmt{};fmt.format=SDL_AUDIO_F32;fmt.freq=48000;fmt.channels=1;
    if(SDL_InitSubSystem(SDL_INIT_AUDIO))
        audition=SDL_OpenAudioDeviceStream(SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK,&fmt,nullptr,nullptr);
    if(!audition || !SDL_ResumeAudioStreamDevice(audition)){
        soundError=SDL_GetError();freeStudioSound();return false;
    }
    soundError.clear();return true;
}
static void playPcm(const SDL_AudioSpec &spec,const void *pcm,int size){
    soundError.clear();
    if(SDL_InitSubSystem(SDL_INIT_AUDIO))
        rendered=SDL_OpenAudioDeviceStream(SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK,&spec,nullptr,nullptr);
    if(!rendered || !SDL_PutAudioStreamData(rendered,pcm,int(size)) ||
       !SDL_FlushAudioStream(rendered) || !SDL_ResumeAudioStreamDevice(rendered)){
        soundError=SDL_GetError();stopStudioSound();
    }
}
extern "C" void studio_cue_result(int serial,const void *data,int len,const char *problem){
    if(!awaitingCue || serial!=cueSerial)return;
    awaitingCue=false;
    if(*problem){soundError=problem;return;}
    SDL_AudioSpec spec{};Uint8 *pcm=nullptr;Uint32 size=0;
    if(!SDL_LoadWAV_IO(SDL_IOFromConstMem(data,len),true,&spec,&pcm,&size)){
        soundError=SDL_GetError();return;
    }
    playPcm(spec,pcm,int(size));
    SDL_free(pcm);
}
static void soundPump(){
    if(rendered){
        if(SDL_GetAudioStreamQueued(rendered)<=0)stopStudioSound();
        return;
    }
    if(!audition || !studio_sound_playing())return;
    for(int i=0;i<7 && SDL_GetAudioStreamQueued(audition)<12288;i++){
        float buffer[512];
        for(float &sample:buffer)
            sample=lge_sample(&synthesizer,looping?&arrangement:nullptr,solo<0?silence:~(1u<<solo));
        if(!SDL_PutAudioStreamData(audition,buffer,sizeof buffer)){
            soundError=SDL_GetError();stopStudioSound();break;
        }
        tailSamples=std::max(0,tailSamples-512);
    }
}
static void workEdit(const char *key,int index=0,int part=0,int value=0,int step=0){
    if(action)return;
    send("workshop",key);number("index",index);number("part",part);
    number("value",value);number("step",step);
}
static bool newName(const char *label,const char *key){
    static char names[2][129]={};
    char *name=names[eq(key,"group")?0:1];
    PushID(key);SetNextItemWidth(185);
    InputTextWithHint("##new","Name",name,129);
    SameLine();BeginDisabled(!*name);
    bool add=Button(label);
    if(add && !action){send("workshop",key,name);*name=0;}
    EndDisabled();PopID();
    return add;
}
// A dialog owns its text and numeric draft. One Save yields one undo record.
struct WorkshopForm {
    char name[513]={},note[4096]={};
    int lo=-1000,hi=1000,value=0;
    void load(Json *row){
        snprintf(name,sizeof name,"%s",row?str(row,"name"):"");
        snprintf(note,sizeof note,"%s",row?str(row,"note"):"");
        lo=row?num(row,"min"):-1000;
        hi=row?num(row,"max"):1000;
        value=row?num(row,"value"):0;
    }
};
static bool workForm(const char *title,const char *key,Json *row,int index,int part=0){
    static WorkshopForm draft;
    bool fields=eq(key,"parameter") || eq(key,"edit-parameter");
    bool notes=fields || eq(key,"edit-group");
    SetNextWindowSize({488,0},ImGuiCond_Always);
    if(!BeginPopupModal(title,nullptr,ImGuiWindowFlags_AlwaysAutoResize))return false;
    if(IsWindowAppearing()){draft.load(row);SetKeyboardFocusHere();}
    SetNextItemWidth(357);
    InputText("Name",draft.name,sizeof draft.name,ImGuiInputTextFlags_AutoSelectAll);
    if(fields){
        SetNextItemWidth(357);InputInt("Minimum",&draft.lo);
        SetNextItemWidth(357);InputInt("Maximum",&draft.hi);
        SetNextItemWidth(357);InputInt(row?"Value":"Initial value",&draft.value);
    }
    if(notes)InputTextMultiline("Note",draft.note,sizeof draft.note,{357,74});
    bool range=!fields || (-1000000<=draft.lo && draft.lo<=draft.value &&
                           draft.value<=draft.hi && draft.hi<=1000000);
    if(!range)TextWrapped("Keep the value within the range and the limits between -1000000 and 1000000.");
    bool nameOk=*draft.name && SDL_utf8strlen(draft.name)<=128;
    if(*draft.name && !nameOk)TextWrapped("Use at most 128 characters for the name.");
    BeginDisabled(!nameOk || !range);
    bool save=Button("Save",{110,0}) && !action;
    EndDisabled();
    if(save){
        send("workshop",key,draft.name);number("index",index);number("part",part);
        if(notes)put("note",draft.note);
        if(fields){
            number("min",draft.lo);number("max",draft.hi);number("initial",draft.value);
        }
        CloseCurrentPopup();
    }
    SameLine();if(Button("Cancel") || down(ImGuiKey_Escape))CloseCurrentPopup();
    EndPopup();
    return save;
}
// Keep the tentative value through the mouse-up frame. A drag is one undo.
static bool workSlider(const char *label,int *value,int low,int high){
    static ImGuiID editing=0;
    static int draft=0;
    auto id=GetID(label);
    if(id==editing)*value=draft;
    if(SliderInt(label,value,low,high,"%d",ImGuiSliderFlags_AlwaysClamp)){
        editing=id;draft=*value;
    }
    bool done=IsItemDeactivatedAfterEdit();
    if(editing==id && (done || !IsItemActive()))editing=0;
    return done;
}
static void tunePanel(Json *groups){
    static int chosen=0;
    if(newName("Add group","group")){chosen=int(count(groups));return;}
    if(!count(groups)){
        TextWrapped("Group settings by encounter, ability or creature. A project adapter can read these values during preview and export.");return;
    }
    chosen=std::clamp(chosen,0,int(count(groups))-1);
    BeginChild("bank",{230,0},ImGuiChildFlags_Borders);
    for(int i=0;i<int(count(groups));i++){
        PushID(i);if(Selectable(str(at(groups,i),"name"),chosen==i,ImGuiSelectableFlags_NoAutoClosePopups))chosen=i;
        hint(str(at(groups,i),"name"));PopID();
    }
    EndChild();SameLine();BeginChild("fields",{-1,0},ImGuiChildFlags_Borders);
    auto group=at(groups,chosen),fields=get(group,"fields");
    PushID(chosen);
    if(Button("Edit group"))OpenPopup("Group details");
    workForm("Group details","edit-group",group,chosen);
    SameLine();
    if(Button("Add parameter"))OpenPopup("New parameter");
    workForm("New parameter","parameter",nullptr,chosen);
    SameLine();TextColored(mint,"%s",str(group,"name"));
    if(*str(group,"note"))TextWrapped("%s",str(group,"note"));
    Separator();
    for(int i=0;i<int(count(fields));i++){
        PushID(i);auto f=at(fields,i);int value=num(f,"value");
        if(Button("Edit"))OpenPopup("Parameter details");
        workForm("Parameter details","edit-parameter",f,chosen,i);
        SameLine();SetNextItemWidth(GetContentRegionAvail().x*.5f);
        if(workSlider("##value",&value,num(f,"min"),num(f,"max")))workEdit("tune",chosen,i,value);
        SameLine();TextUnformatted(str(f,"name"));hint(str(f,"name"));
        if(*str(f,"note")){
            PushStyleColor(ImGuiCol_Text,muted);TextWrapped("%s",str(f,"note"));PopStyleColor();
        }
        Separator();PopID();
    }
    PopID();EndChild();
}
static void readSong(Json *track){
    auto parts=get(track,"parts");
    arrangement.bpm=num(track,"bpm");arrangement.count=int(count(parts));
    for(int i=0;i<arrangement.count;i++){
        auto part=at(parts,i);auto &p=arrangement.parts[i];
        p.gain=num(part,"gain");p.voice=num(part,"voice");
        for(int j=0;j<32;j++)p.notes[j]=json_object_get_int(at(get(part,"notes"),j));
    }
}
static void soundPanel(Json *tracks){
    static int revision=-1;
    int current=num(get(model,"workshop"),"serial");
    if(current!=revision && (rendered || awaitingCue))stopStudioSound();
    revision=current;
    static int part=0,pitch=60;
    static const char *voices[]={"Glass","Strings","Reed bass","Drum","Brush","Breath"};
    static const char *names[]={"C","C#","D","D#","E","F","F#","G","G#","A","A#","B"};
    if(newName("New cue","track")){
        stopStudioSound();part=0;solo=-1;silence=0;soundIndex=int(count(tracks));return;
    }
    if(!count(tracks)){TextWrapped("Create a 32-step cue. Layer instruments, set tempo and audition the mix.");return;}
    SameLine();soundIndex=std::clamp(soundIndex,0,int(count(tracks))-1);
    SetNextItemWidth(230);
    if(BeginCombo("##cue",str(at(tracks,soundIndex),"name"))){
        for(int i=0;i<int(count(tracks));i++){
            PushID(i);
            if(Selectable(str(at(tracks,i),"name"),i==soundIndex)){
                stopStudioSound();soundIndex=i;part=0;solo=-1;silence=0;
            }
            PopID();
        }
        EndCombo();
    }
    auto track=at(tracks,soundIndex);readSong(track);
    SameLine();
    if(Button(looping?"Stop":"Play loop")){
        bool was=looping;stopStudioSound();
        if(!was)looping=openSound();
    }
    SameLine();int bpm=arrangement.bpm;
    SetNextItemWidth(145);if(workSlider("BPM",&bpm,40,240))workEdit("bpm",soundIndex,0,bpm);
    SameLine();if(Button("Rename cue"))OpenPopup("Cue name");
    workForm("Cue name","rename-track",track,soundIndex);
    if(!soundError.empty())TextWrapped("%s",soundError.c_str());
    Spacing();heading("MIXER");Separator();
    part=std::clamp(part,0,arrangement.count-1);
    bool scroll=arrangement.count>5;
    if(scroll)BeginChild("##mixer",{0,5*GetFrameHeightWithSpacing()});
    for(int i=0;i<arrangement.count;i++){
        PushID(i);auto &p=arrangement.parts[i];
        auto label=str(at(get(track,"parts"),i),"name");
        V point=GetCursorScreenPos();
        if(Selectable("##part",part==i,ImGuiSelectableFlags_NoAutoClosePopups,{144,23}))part=i;
        PushClipRect(point,{point.x+144,point.y+23},true);
        GetWindowDrawList()->AddText({point.x,point.y+3},GetColorU32(ImGuiCol_Text),label);
        PopClipRect();hint(label);
        SameLine();if(CheckboxFlags("Mute",&silence,1u<<i))solo=-1;
        SameLine();bool only=solo==i;if(Checkbox("Solo",&only))solo=only?i:-1;
        SameLine();int v=p.voice;SetNextItemWidth(138);
        if(Combo("##voice",&v,voices,6))workEdit("voice",soundIndex,i,v);
        SameLine();int g=p.gain;SetNextItemWidth(155);
        if(workSlider("Level",&g,0,100))workEdit("gain",soundIndex,i,g);
        SameLine();auto d=GetWindowDrawList();auto xy=GetCursorScreenPos();
        for(int j=0;j<32;j++){
            V a(xy.x+j*7,xy.y+5);
            d->AddRectFilled(a,{a.x+5,a.y+14},GetColorU32(looping&&j==(synthesizer.step+31)%32?
                  C(1,.75,.34,1):p.notes[j]?mint:stroke));
        }
        Dummy({224,20});PopID();
    }
    if(scroll)EndChild();
    auto selected=at(get(track,"parts"),part);
    Separator();Spacing();
    auto name=str(selected,"name");
    auto p0=GetCursorScreenPos();
    float widthName=std::min(300.f,CalcTextSize(name).x);
    PushClipRect(p0,{p0.x+widthName,p0.y+GetTextLineHeight()},true);
    GetWindowDrawList()->AddText(p0,GetColorU32(mint),name);
    PopClipRect();
    Dummy({widthName,GetTextLineHeight()});hint(name);
    SameLine();SetNextItemWidth(215);SliderInt("MIDI pitch",&pitch,24,96,"%d",ImGuiSliderFlags_AlwaysClamp);
    SameLine();Text("%s%d",names[pitch%12],pitch/12-1);
    auto &p=arrangement.parts[part];
    SameLine();if(Button("Listen") && openSound()){
        lge_note(&synthesizer,pitch,p.voice,p.gain);tailSamples=144000;
    }
    TextColored(muted,"Each cell is an eighth note. Click to set or clear a pitch. Right-click to sample it.");
    PushStyleVar(ImGuiStyleVar_ItemSpacing,{3,5});
    float width=(GetContentRegionAvail().x-46)/16;
    for(int j=0;j<32;j++){
        int m=p.notes[j];char title[16]="-";
        if(m)snprintf(title,sizeof title,"%s%d",names[m%12],m/12-1);
        PushID(j);if(j%16)SameLine();
        PushStyleColor(ImGuiCol_Button,looping&&j==(synthesizer.step+31)%32?C(.65,.35,.1,1):m?C(.11,.42,.39,1):j%4?stroke:active);
        if(Button(title,{width,38})){
            workEdit("note",soundIndex,part,m==pitch?0:pitch,j);
            if(m!=pitch && !looping && openSound()){
                lge_note(&synthesizer,pitch,p.voice,p.gain);tailSamples=144000;
            }
        }
        if(IsItemClicked(ImGuiMouseButton_Right) && m)pitch=m;
        PopStyleColor();PopID();
    }
    PopStyleVar();
    Separator();
    BeginDisabled(arrangement.count>=12);
    if(Button("Add part"))OpenPopup("New part");
    EndDisabled();
    if(workForm("New part","add-part",nullptr,soundIndex))part=arrangement.count;
    SameLine();if(Button("Rename part"))OpenPopup("Part name");
    workForm("Part name","rename-part",selected,soundIndex,part);
    SameLine();BeginDisabled(arrangement.count==1);
    if(Button("Remove part"))OpenPopup("Remove part?");
    EndDisabled();
    if(BeginPopupModal("Remove part?",nullptr,ImGuiWindowFlags_AlwaysAutoResize)){
        Text("Remove part %d and all 32 steps?",part+1);
        TextColored(mint,"%s",name);
        if(Button("Cancel",{108,0}) || down(ImGuiKey_Escape))CloseCurrentPopup();
        SetItemDefaultFocus();SameLine();
        if(Button("Remove",{108,0})){
            stopStudioSound();solo=-1;silence=0;
            workEdit("remove-part",soundIndex,part);
            CloseCurrentPopup();
        }
        EndPopup();
    }
    SameLine();TextColored(muted,"%d / 12 parts",arrangement.count);
    const bool canRender=num(model,"canRender"),saved=*str(track,"loop");
    if(rendered || awaitingCue){
        SameLine();
        if(Button(rendered?"Stop preview":"Cancel preview"))stopStudioSound();
    }else if(canRender){
        SameLine();BeginDisabled(num(model,"renderingCue"));
        if(Button(str(model,"cueRenderer")) && !action){
            stopStudioSound();soundError.clear();awaitingCue=true;
            send("audition-cue");number("serial",++cueSerial);number("index",soundIndex);
            number("mute",solo<0?silence:4095u^(1u<<solo));
        }
        hint("Listen once with current solo and mute settings.");
        SameLine();
        if(Button(num(model,"renderingCue")?"Rendering...":"Freeze for game") && !action){
            stopStudioSound();soundError.clear();
            send("audition-cue","freeze");number("index",soundIndex);
        }
        hint("Save all parts as one stereo loop for Game and export. Solo and mute are ignored.");
        EndDisabled();
    }
    if(canRender){
        Spacing();
        auto knob=[](Json *song,const char *key,const char *label,int fallback){
            int value=get(song,key)?num(song,key):fallback;
            SetNextItemWidth(155);
            if(workSlider(label,&value,0,100))workEdit(key,soundIndex,0,value);
        };
        knob(track,"room","Room",27);SameLine();knob(track,"echo","Echo",23);
        SameLine();knob(track,"width","Width",100);
    }else if(*str(model,"cueRenderer")){
        TextWrapped("Install scsynth for SuperCollider preview and freeze. Native sound and saved loops work offline.");
    }
    if(saved){
        auto &pcm=frozen[soundIndex];
        BeginDisabled(pcm.empty());
        if(Button("Play frozen")){
            stopStudioSound();
            SDL_AudioSpec spec{SDL_AUDIO_S16LE,2,48000};
            playPcm(spec,pcm.data(),int(pcm.size()*2));
        }
        EndDisabled();SameLine();
        if(Button("Use native"))workEdit("unfreeze",soundIndex);
        SameLine();
        if(pcm.empty())TextUnformatted("Missing loop. Restore audio/objects or use native.");
        else TextColored(mint,"Frozen stereo  %.2f MiB    Editing the music returns to native.",pcm.size()/524288.);
    }
    soundPump();
}
static bool addingArt=false;
static void addArt(){
    static char name[120],path[1024],note[512];
    static int frames=1,cols=1,fps=8;
    InputTextWithHint("Name","Subject",name,sizeof name);
    InputTextWithHint("File","Relative PNG, BMP or RGBA inside this project",path,sizeof path);
    InputTextWithHint("Direction","Pose, materials or creative intent",note,sizeof note);
    SetNextItemWidth(180);InputInt("Frames",&frames);SameLine();
    SetNextItemWidth(180);InputInt("Columns",&cols);SameLine();
    SetNextItemWidth(180);InputInt("FPS",&fps);
    BeginDisabled(!*name || !*path || frames<1 || cols<1 || fps<1);
    if(Button("Add reference")){
        send("workshop","art",path);put("name",name);put("note",note);
        number("frames",frames);number("columns",cols);number("fps",fps);
        addingArt=false;
    }
    EndDisabled();SameLine();if(Button("Cancel"))addingArt=false;
}
#include "canvas.inc"
#include "walk.inc"
static bool selectGame=false;
static bool canvasProject(){
    auto a=get(get(model,"workshop"),"scripts");return a && count(a);
}
static void workshopPanel(){
    auto data=get(model,"workshop");
    BeginDisabled(!num(data,"undo"));if(Button("Undo##work"))send("workshop","undo");EndDisabled();
    SameLine();BeginDisabled(!num(data,"redo"));if(Button("Redo##work"))send("workshop","redo");EndDisabled();
    SameLine();if(Button("Reload##workshop"))send("workshop","reload");
    hint("Reload from disk and reset workshop history");
    SameLine();TextColored(muted,"Workshop data   /   %s",num(data,"live")?"Live project":"Project data");
    hint(str(data,"file"));
    if(*str(data,"error")){TextWrapped("%s",str(data,"error"));return;}
    if(num(model,"error"))TextColored(C(1,.61,.54,1),"%s",str(model,"status"));
    if(BeginTabBar("tools")){
        if(num(model,"walk") && BeginTabItem("Walk",nullptr,selectWalk?ImGuiTabItemFlags_SetSelected:0)){
            walkTab();selectWalk=false;EndTabItem();
        }
        if(BeginTabItem("Art direction")){
            if(addingArt)addArt();
            else{
                if(Button("Add reference"))addingArt=true;
                studioArt(get(data,"art"));
            }
            EndTabItem();
        }
        if(BeginTabItem("Sound")){
            workshopVisible=true;soundPanel(get(data,"tracks"));EndTabItem();
        }
        if(BeginTabItem("Game systems")){
            tunePanel(get(data,"groups"));EndTabItem();
        }
        if(BeginTabItem("Replay")){
            studioTake(get(model,"take"));EndTabItem();
        }
        if(BeginTabItem("Pixels")){pixelTab(data);EndTabItem();}
        if(BeginTabItem("Stages")){stageTab(data);EndTabItem();}
        if(BeginTabItem("Effects")){
            if(rendered || awaitingCue)stopStudioSound();
            workshopVisible=true;effectTab(data);EndTabItem();}
        if(BeginTabItem("Game",nullptr,selectGame?ImGuiTabItemFlags_SetSelected:0)){gameTab(data);EndTabItem();}
        selectGame=false;
        EndTabBar();
    }
}
