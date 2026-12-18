#include "../host/score.h"
#include <SDL3/SDL.h>

static bool workshopVisible=false;
static SDL_AudioStream *audition=nullptr;
static LgeSynth synthesizer{};
static LgeScore arrangement{};
static unsigned silence=0;
static int solo=-1,soundIndex=0;
static bool looping=false;
static int tailSamples=0;
static std::string soundError;
extern "C" int studio_sound_playing(){return looping || tailSamples>0;}
static void stopStudioSound(){
    if(studio_sound_playing() && audition)SDL_ClearAudioStream(audition);
    looping=false;tailSamples=0;synthesizer={};
}
static void freeStudioSound(){
    stopStudioSound();
    if(audition)SDL_DestroyAudioStream(audition);
    audition=nullptr;
}
static bool openSound(){
    if(audition)return true;
    SDL_AudioSpec fmt{};fmt.format=SDL_AUDIO_F32;fmt.freq=48000;fmt.channels=1;
    if(SDL_InitSubSystem(SDL_INIT_AUDIO))
        audition=SDL_OpenAudioDeviceStream(SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK,&fmt,nullptr,nullptr);
    if(!audition || !SDL_ResumeAudioStreamDevice(audition)){
        soundError=SDL_GetError();freeStudioSound();return false;
    }
    soundError.clear();return true;
}
static void soundPump(){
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
static void newName(const char *label,const char *key,int index=0){
    static char names[3][112]={};
    char *name=names[eq(key,"group")?0:eq(key,"track")?1:2];
    PushID(key);SetNextItemWidth(185);
    InputTextWithHint("##new","Name",name,112);
    SameLine();BeginDisabled(!*name);
    if(Button(label)){send("workshop",key,name);number("index",index);*name=0;}
    EndDisabled();PopID();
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
    newName("Add group","group");
    if(!count(groups)){
        TextWrapped("Group settings by encounter, ability or creature. A project adapter can read these values during preview and export.");return;
    }
    chosen=std::clamp(chosen,0,int(count(groups))-1);
    BeginChild("bank",{230,0},ImGuiChildFlags_Borders);
    for(int i=0;i<int(count(groups));i++){
        PushID(i);if(Selectable(str(at(groups,i),"name"),chosen==i))chosen=i;PopID();
    }
    EndChild();SameLine();BeginChild("fields",{-1,0},ImGuiChildFlags_Borders);
    auto group=at(groups,chosen),fields=get(group,"fields");
    TextColored(mint,"%s",str(group,"name"));TextWrapped("%s",str(group,"note"));Separator();
    PushID(chosen);
    for(int i=0;i<int(count(fields));i++){
        PushID(i);auto f=at(fields,i);int value=num(f,"value");
        SetNextItemWidth(GetContentRegionAvail().x*.5f);
        if(workSlider(str(f,"name"),&value,num(f,"min"),num(f,"max")))workEdit("tune",chosen,i,value);
        if(*str(f,"note"))TextColored(muted,"%s",str(f,"note"));
        PopID();
    }
    PopID();Spacing();newName("Add parameter","parameter",chosen);EndChild();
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
    static int part=0,pitch=60;
    static const char *voices[]={"Glass","Strings","Reed bass","Drum","Brush","Breath"};
    static const char *names[]={"C","C#","D","D#","E","F","F#","G","G#","A","A#","B"};
    newName("New cue","track");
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
    if(!soundError.empty())TextWrapped("%s",soundError.c_str());
    Spacing();heading("MIXER");Separator();
    part=std::clamp(part,0,arrangement.count-1);
    for(int i=0;i<arrangement.count;i++){
        PushID(i);auto &p=arrangement.parts[i];
        if(Selectable(str(at(get(track,"parts"),i),"name"),part==i,0,{144,23}))part=i;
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
    Separator();Spacing();TextColored(mint,"%s",str(at(get(track,"parts"),part),"name"));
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
    PopStyleVar();soundPump();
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
        if(BeginTabItem("Effects")){workshopVisible=true;effectTab(data);EndTabItem();}
        if(BeginTabItem("Game",nullptr,selectGame?ImGuiTabItemFlags_SetSelected:0)){gameTab(data);EndTabItem();}
        selectGame=false;
        EndTabBar();
    }
}
