// Native presentation only. Commands, validation and undo belong to Studio.
#include "imgui.h"
#include "studio.h"
#include <json-c/json.h>
#include <algorithm>
#include <cmath>
#include <cstring>
#include <string>
using namespace ImGui;
using Json=json_object;
using V=ImVec2;
using C=ImVec4;
// Jzon represents absent optional fields (Lisp NIL) as JSON false.
static Json *get(Json *o,const char *key){
    auto v=json_object_object_get(o,key);
    return json_object_is_type(v,json_type_boolean) && !json_object_get_boolean(v) ? nullptr : v;
}
static auto at=json_object_array_get_idx;
static auto count=json_object_array_length;
static const char *str(Json *o,const char *k){
    auto s=json_object_get_string(get(o,k));
    return s?s:"";
}
static int num(Json *o,const char *k){return json_object_get_int(get(o,k));}
static bool eq(const char *a,const char *b){return !strcmp(a,b);}
ImVec4 view;
bool quitRequested,lostFocus;
static Json *model,*action;
static void freeStudioArt();
static void freePixel();
static void freeCanvas();
static void freeStudioSound();
static void freeWalk();
void free_model(){freeWalk();freePixel();freeCanvas();freeStudioArt();freeStudioSound();json_object_put(model);model=nullptr;}
static std::string response;
static const C mint(.40f,.89f,.76f,1),ink(.06f,.13f,.14f,1),muted(.60f,.68f,.77f,1);
static const C panel(.109f,.132f,.17f,1),stroke(.18f,.215f,.27f,1),active(.14f,.30f,.31f,1);
static constexpr float top=58,left=234,right=288,bottom=33,tools=48;
static int dragging=-1;
static bool down(ImGuiKey k){return IsKeyPressed(k,false);}
static void put(const char *key,const char *value){json_object_object_add(action,key,json_object_new_string(value));}
static void number(const char *key,double value){json_object_object_add(action,key,json_object_new_double(value));}
static void send(const char *op,const char *key=nullptr,const char *value=nullptr){
    if(action)return;
    action=json_object_new_object();
    put("op",op);
    if(key)put("key",key);
    if(value)put("value",value);
}
static void bold(float size=15){PushFont(GetIO().Fonts->Fonts[1],size);}
static void heading(const char *s){
    bold(13);TextColored(muted,"%s",s);PopFont();
}
static void hint(const char *s){
    if(*s && IsItemHovered(ImGuiHoveredFlags_DelayShort))SetTooltip("%s",s);
}
void style(){
    StyleColorsDark();
    auto &s=GetStyle();
    s.WindowPadding={15,14};s.FramePadding={9,6};s.ItemSpacing={7,7};
    s.ScrollbarSize=9;s.WindowBorderSize=0;s.FrameRounding=5;s.PopupRounding=6;
    auto c=s.Colors;
    c[ImGuiCol_WindowBg]=panel;c[ImGuiCol_PopupBg]=panel;
    c[ImGuiCol_Border]=c[ImGuiCol_Separator]=stroke;
    c[ImGuiCol_Text]=C(.88,.91,.95,1);c[ImGuiCol_TextDisabled]=muted;
    c[ImGuiCol_FrameBg]=C(.068,.086,.115,1);
    c[ImGuiCol_FrameBgHovered]=c[ImGuiCol_Button]=C(.17,.205,.26,1);
    c[ImGuiCol_ButtonHovered]=c[ImGuiCol_HeaderHovered]=C(.22,.29,.36,1);
    c[ImGuiCol_Header]=c[ImGuiCol_FrameBgActive]=active;
    c[ImGuiCol_HeaderActive]=c[ImGuiCol_ButtonActive]=C(.13,.41,.41,1);
    c[ImGuiCol_CheckMark]=c[ImGuiCol_SliderGrab]=mint;
}
static void pane(const char *id,float x,float y,float w,float h,bool fixed=false){
    SetNextWindowPos({x,y});SetNextWindowSize({w,h});
    Begin(id,nullptr,ImGuiWindowFlags_NoDecoration|ImGuiWindowFlags_NoMove|ImGuiWindowFlags_NoSavedSettings|
          (fixed?ImGuiWindowFlags_NoScrollWithMouse:ImGuiWindowFlags_AlwaysVerticalScrollbar));
}
static bool button(const char *label,const char *op,const char *tip="",int level=0){
    if(level){
        PushStyleColor(ImGuiCol_Button,level==2?mint:active);
        PushStyleColor(ImGuiCol_Text,level==2?ink:mint);
        PushStyleColor(ImGuiCol_ButtonHovered,level==2?C(.51,.96,.84,1):C(.22,.39,.40,1));
    }
    bool hit=Button(label);
    if(level)PopStyleColor(3);
    if(hit)send(op);
    hint(tip);
    return hit;
}
#include "art.inc"
#include "take.inc"
#include "pixel.inc"
#include "workshop.inc"
#include "workspace.inc"
static void header(float w,bool run,bool pause){
    pane("top",0,0,w,top-1,true);
    auto d=GetWindowDrawList();
    for(int i=0;i<3;i++){
        float y=20+6*i;
        d->AddLine({16,y},{29,y+6},GetColorU32(mint),3);
        d->AddLine({29,y+6},{42,y},GetColorU32(mint),3);
    }
    SetCursorPos({51,17});bold(17);TextUnformatted("LGE Studio");PopFont();
    SetCursorPos({157,15});
    BeginDisabled(run);
    if(Button("Projects"))startFiles(0);
    hint("Open, create or save a copy");
    EndDisabled();
    SetCursorPos({left+12,19});
    float play=w*.5f-(run?72:125);
    PushClipRect({left,0},{play-10,top},true);
    TextColored(muted,"%s%s",num(model,"dirty")?"*  ":"",str(model,"project"));
    PopClipRect();
    hint(str(model,"path"));
    SetCursorPos({play,15});
    if(run){
        button(" Stop  F8 ","stop");SameLine();
        button(pause?" Resume ":" Pause ","pause","Space");
        if(pause){SameLine();button("Step","step");}
    }else{
        if(canvasProject()){
            if(Button("Game    F6")){selectGame=true;pending=Workshop;}
        }else button("  Play   F6  ","run","Play the entry scene",2);
        SameLine();
        button("Test scene","test","Play the open scene");SameLine();
        if(Button("Lisp"))pending=Lisp;
        SameLine();
        if(Button(num(model,"building")?"Building...":"Export"))pending=Export;
    }
    SetCursorPos({w-right+14,15});
    BeginDisabled(run || !num(model,"undo"));button("Undo","undo","Ctrl+Z");EndDisabled();
    SameLine();BeginDisabled(run || !num(model,"redo"));button("Redo","redo","Ctrl+Shift+Z");EndDisabled();
    SameLine();BeginDisabled(run);button("Save   Ctrl+S","save",str(model,"path"));EndDisabled();
    End();
}
static void toolbar(bool run){
    PushStyleVar(ImGuiStyleVar_WindowPadding,V(10,10));
    pane("tools",view.x,top,view.z,tools-1,true);
    if(run){
        TextColored(mint,"PLAY");SameLine();TextUnformatted("   WASD   Move      E   Use      Space   Pause      F8   Stop");
    }else{
        const char *t=str(model,"tool");
        button("Select","select","Q",eq(t,"select"));SameLine();
        button("Move","move","W",eq(t,"move"));SameLine();
        button("Rotate","rotate","R",eq(t,"rotate"));SameLine();
        if(num(model,"rig")){button("Pose","pose","P",eq(t,"pose"));SameLine();}
        button("Snap","snap","Quarter units / 15 degrees",num(model,"snap"));
        SameLine();if(Button("Workshop"))pending=Workshop;
        hint("Art, sound, game rules and playtest recordings    /    Ctrl+W");
        if(num(model,"walk")){SameLine();if(Button("Walk")){selectWalk=true;pending=Workshop;}}
        SameLine(view.z-202);
        button("Frame","frame","F");SameLine();button("Top","top");SameLine();button("Home","home");
    }
    End();PopStyleVar();
}
static bool choice(Json *entry,const char *op){
    if(Selectable(str(entry,"label"),num(entry,"active"))){
        send(op,str(entry,"id"));return true;
    }
    return false;
}
static void tree(float height,bool run){
    pane("tree",0,top,left-1,height,true);
    heading("SCENE");Spacing();
    BeginDisabled(run);
    SetNextItemWidth(-1);
    if(BeginCombo("##scene",str(model,"scene"))){
        Json *a=get(model,"scenes");
        for(size_t i=0;i<count(a);i++){PushID((int)i);choice(at(a,i),"open");PopID();}
        EndCombo();
    }
    if(Button("+ Add child",{-1,0}))OpenPopup("new child");
    if(BeginPopup("new child")){
        auto generators=get(model,"generators");
        if(count(generators)){
            heading("GENERATE MESH");
            for(size_t i=0;i<count(generators);i++){
                auto op=at(generators,i);
                if(Selectable(str(op,"label")))send("generate",str(op,"id"));
            }
            Separator();
        }
        Json *a=get(model,"kinds");
        for(size_t i=0;i<count(a);i++){PushID((int)i);choice(at(a,i),"child");PopID();}
        EndPopup();
    }
    Spacing();Separator();
    BeginChild("hierarchy",{0,0});
    static std::string lastSelection;
    bool reveal=lastSelection!=str(model,"selection");
    lastSelection=str(model,"selection");
    Json *a=get(model,"tree");
    for(size_t i=0;i<count(a);i++){
        auto n=at(a,i);
        PushID(str(n,"id"));
        float indent=std::min(90,num(n,"depth")*15);
        V pos=GetCursorScreenPos();
        bool activeRow=num(n,"active");
        if(Selectable("##row",activeRow,0,{0,21}))send("choose",str(n,"id"));
        if(reveal && activeRow && !IsItemVisible())SetScrollHereY(.5f);
        auto d=GetWindowDrawList();
        V p(pos.x+indent+12,pos.y+10);
        auto color=GetColorU32(activeRow?mint:muted);
        if(num(n,"branch")){
            bool folded=num(n,"fold");
            if(folded)d->AddTriangleFilled({p.x-3,p.y-5},{p.x+3,p.y},{p.x-3,p.y+5},color);
            else d->AddTriangleFilled({p.x-5,p.y-3},{p.x+5,p.y-3},{p.x,p.y+3},color);
            if(IsItemHovered() && IsMouseClicked(0) && GetIO().MousePos.x<p.x+9)send("fold",str(n,"id"));
        }else if(num(n,"instance")){
            d->AddQuad({p.x,p.y-5},{p.x+5,p.y},{p.x,p.y+5},{p.x-5,p.y},GetColorU32(mint),1.5f);
        }else d->AddRect({p.x-4,p.y-4},{p.x+4,p.y+4},color,1,0,1.5f);
        d->AddText({p.x+15,p.y-8},GetColorU32(activeRow?mint:GetStyleColorVec4(ImGuiCol_Text)),str(n,"label"));
        PopID();
    }
    EndChild();EndDisabled();End();
}
static void property(Json *row){
    auto key=str(row,"key");
    PushID(key);
    AlignTextToFramePadding();TextUnformatted(str(row,"label"));hint(str(row,"tip"));
    SameLine(97);
    SetNextItemWidth(-33);
    auto choices=get(row,"choices");
    if(choices){
        if(BeginCombo("##value",str(row,"display"))){
            for(size_t j=0;j<count(choices);j++){
                auto item=at(choices,j);
                PushID((int)j);
                if(Selectable(str(item,"label"),num(item,"active")))
                    send(*str(row,"op")?str(row,"op"):"property",key,str(item,"id"));
                if(num(item,"active"))SetItemDefaultFocus();
                PopID();
            }
            EndCombo();
        }
    }else{
        char text[512];
        snprintf(text,sizeof text,"%s",str(row,"value"));
        if(InputText("##value",text,sizeof text,ImGuiInputTextFlags_AutoSelectAll|ImGuiInputTextFlags_EnterReturnsTrue))
            send(eq(key,"name")?"name":"property",key,text);
        hint("Press Enter to apply, Escape to cancel");
    }
    if(num(row,"local")){
        SameLine();
        if(Button("↶",{26,0}))send("revert",key);
        hint("Restore inherited value");
    }
    PopID();
}
#include "pose.inc"

static void inspector(float x,float h,bool run){
    pane("details",x,top,right,h);
    heading("INSPECTOR");Spacing();
    if(run){
        bold(18);TextUnformatted(num(model,"pause")?"Paused":"Play session");PopFont();
        TextWrapped("Changes during play are discarded when you stop.");
        if(num(model,"pause")){
            button("Previous","previous");SameLine();button("Latest","latest");
        }
    }else{
        PushID(str(model,"selection"));
        bold(18);TextUnformatted(str(model,"node"));PopFont();
        if(auto pose=get(model,"pose")){
            Spacing();poseInspector(pose);PopID();End();return;
        }
        TextColored(mint,"%s",str(model,"kind"));
        if(*str(model,"source") && Button("Edit shared scene"))send("open",str(model,"source"));
        if(auto mesh=get(model,"mesh")){
            Spacing();heading("SHARED MESH");
            TextWrapped("%s   /   %d triangles",str(mesh,"operation"),num(mesh,"triangles"));
            TextWrapped("Shared by %d instance%s. Edits apply to all.",num(mesh,"uses"),num(mesh,"uses")==1?"":"s");
            auto fields=get(mesh,"fields");
            for(size_t i=0;i<count(fields);i++){
                auto row=at(fields,i);
                char val[64];snprintf(val,sizeof val,"%s",str(row,"value"));
                PushID(str(row,"key"));
                TextUnformatted(str(row,"label"));hint(str(row,"tip"));SameLine(158);SetNextItemWidth(-1);
                if(InputText("##parameter",val,sizeof val,ImGuiInputTextFlags_AutoSelectAll|ImGuiInputTextFlags_EnterReturnsTrue))
                    send("parameter",str(row,"key"),val);
                PopID();
            }
            if(num(mesh,"available"))button(num(mesh,"same")?"Rebuild mesh":"Migrate and rebuild","rebuild");
            else TextWrapped("Baked mesh. Connect its provider to edit the recipe.");
        }
        Json *a=get(model,"properties");
        for(size_t i=0;i<count(a);i++){
            if(i==1 || i==5){Spacing();Separator();Spacing();heading(i==1?"TRANSFORM":"PROPERTIES");}
            property(at(a,i));
        }
        Json *links=get(model,"links");
        if(count(links)){
            Spacing();Separator();Spacing();heading("CONNECTIONS");
            for(size_t i=0;i<count(links);i++)property(at(links,i));
        }
        if(num(model,"child")){
            Spacing();Separator();Spacing();button("Duplicate","copy","Ctrl+D");SameLine();
            button("Remove","remove","Remove branch / Ctrl+Z to undo");
        }
        PopID();
    }
    End();
}
static const char *gizmo(){
    auto axes=get(model,"axes");
    if(!axes)return nullptr;
    auto d=GetBackgroundDrawList();
    d->PushClipRect({view.x,view.y},{view.x+view.z,view.y+view.w});
    const char *hit=nullptr;
    for(size_t i=0;i<count(axes);i++){
        auto a=at(axes,i);
        auto val=[a](const char *key){return float(json_object_get_double(get(a,key)));};
        V p(view.x+(.5f+val("x"))*view.z,view.y+view.w/2+val("y")*view.z);
        float dx=val("dx"),dy=val("dy"),len=hypotf(dx,dy);
        if(len<.08f)continue;
        dx/=len;dy/=len;
        auto pt=[=](float u,float v){return V(p.x+dx*u-dy*v,p.y+dy*u+dx*v);};
        V m=GetIO().MousePos;
        float x=m.x-p.x,y=m.y-p.y,u=dx*x+dy*y;
        auto axis=str(a,"axis");
        bool hot=u>6 && u<65 && fabsf(dx*y-dy*x)<7;
        if(hot)hit=axis;
        ImU32 col=hot?IM_COL32_WHITE:eq(axis,"x")?IM_COL32(255,106,97,255):
                 eq(axis,"y")?IM_COL32(112,243,166,255):IM_COL32(97,174,255,255);
        d->AddLine(p,pt(50,0),IM_COL32(0,0,0,120),5);
        d->AddLine(p,pt(50,0),col,3);
        d->AddTriangleFilled(pt(48,-5),pt(48,5),pt(62,0),col);
        d->AddText(pt(65,0),col,axis);
    }
    d->PopClipRect();
    return hit;
}
static void viewport(bool run){
    auto &io=GetIO();
    V m=io.MousePos;
    float x=(m.x-view.x)/view.z-.5f,y=(m.y-view.y-view.w*.5f)/view.z;
    bool inside=fabsf(x)<.5f && fabsf(y)*view.z<view.w*.5f;
    if(auto pose=get(model,"pose"))skeleton(pose,inside && !io.WantCaptureMouse,x,y);
    const char *axis=gizmo();
    if(lostFocus || down(ImGuiKey_Escape)){
        if(dragging>=0){send("cancel");dragging=-1;reaching=false;}
        else if(run && !lostFocus)send("stop");
        else if(auto p=get(model,"pose");p && num(p,"playing"))send("preview-clip");
        return;
    }
    if(dragging>=0){
        bool finished=!IsMouseDown(dragging);
        if(finished || io.MouseDelta.x || io.MouseDelta.y){
            send(reaching?(finished?"pose-end":"pose-preview"):(finished?"release":"drag"));number("x",x);number("y",y);
        }
        if(finished){dragging=-1;reaching=false;}
        return;
    }
    if(run || !inside || io.WantCaptureMouse || action)return;
    for(int b=0;b<3;b++)if(IsMouseClicked(b)){
        dragging=b;send("press");number("x",x);number("y",y);
        json_object_object_add(action,"button",json_object_new_int(b==0?0:3-b));
        if(axis && !b)put("axis",axis);
        return;
    }
    if(io.MouseWheel){send("zoom");number("by",-100*io.MouseWheel);}
}
static void shortcuts(bool run){
    if(IsAnyItemActive() || GetIO().WantTextInput || IsPopupOpen("",ImGuiPopupFlags_AnyPopupId)
       || dragging>=0 || lostFocus)return;
    if(run){
        if(down(ImGuiKey_F8))send("stop");
        if(down(ImGuiKey_Space))send("pause");
        if(down(ImGuiKey_E) && !num(model,"pause"))send("use");
    }else if(GetIO().KeyCtrl){
        if(down(ImGuiKey_Z))send(GetIO().KeyShift?"redo":"undo");
        if(down(ImGuiKey_Y))send("redo");
        if(down(ImGuiKey_S)){
            if(GetIO().KeyShift)startFiles(2);
            else send("save");
        }
        if(down(ImGuiKey_O))startFiles(0);
        if(down(ImGuiKey_N))startFiles(1);
        if(down(ImGuiKey_L))pending=Lisp;
        if(down(ImGuiKey_B))pending=Export;
        if(down(ImGuiKey_W))pending=Workshop;
        if(down(ImGuiKey_D))send("copy");
    }else{
        if(down(ImGuiKey_F6)){if(canvasProject()){selectGame=true;pending=Workshop;}else send("run");}
        if(num(model,"rig") && down(ImGuiKey_P))send("pose");
        if(get(model,"pose") && down(ImGuiKey_Space))send("preview-clip");
        if(down(ImGuiKey_Q))send("select");
        if(down(ImGuiKey_W))send("move");
        if(down(ImGuiKey_R))send("rotate");
        if(down(ImGuiKey_F))send("frame");
        if(down(ImGuiKey_Home))send("home");
        if(down(ImGuiKey_Delete))send("remove");
    }
}
extern "C" int studio_keys(){
    if(GetIO().WantTextInput || lostFocus || IsPopupOpen("",ImGuiPopupFlags_AnyPopupId))return 0;
    return IsKeyDown(ImGuiKey_W)+2*IsKeyDown(ImGuiKey_A)+4*IsKeyDown(ImGuiKey_S)+8*IsKeyDown(ImGuiKey_D);
}
extern "C" float studio_aspect(){return view.z/view.w;}
extern "C" const char *studio_ui(const char *state,int poseOnly){
    if(poseOnly){
        json_object_object_add(model,"pose",json_tokener_parse(state));
    }else if(*state){
        json_object_put(model);
        model=json_tokener_parse(state);
    }
    auto size=GetIO().DisplaySize;
    float w=std::max(size.x,1090.f),h=std::max(size.y,640.f);
    bool run=num(model,"run");
    auto pose=get(model,"pose");
    view={left,top+tools,w-left-right-1,h-top-tools-bottom-(pose?95:0)};
    if(num(model,"walk") && *str(model,"presentation")){
        walking::stage(str(model,"presentation"));
    }else{
        if(pose)timeline(pose);
        header(w,run,num(model,"pause"));
        tree(h-top-bottom,run);
        inspector(w-right,h-top-bottom,run);
        toolbar(run);
        PushStyleVar(ImGuiStyleVar_WindowPadding,V(14,8));
        pane("status",0,h-bottom+1,w,bottom-1,true);
        TextColored(num(model,"error")?C(1,.56,.49,1):muted,"%s",str(model,"status"));
        hint(str(model,"status"));
        if(!run && CalcTextSize(str(model,"status")).x<w-525){
            SameLine(w-495);
            TextColored(muted,pose?"Space   Play clip      F   Frame      W   Move":"Right drag   Orbit      Middle drag   Pan      Wheel   Zoom");
        }
        End();PopStyleVar();
        if(!IsPopupOpen("",ImGuiPopupFlags_AnyPopupId)){
            viewport(run);
            shortcuts(run);
        }else if(pose)skeleton(pose,false,0,0);
        workshopVisible=false;
        workspacePanels();
        if(!workshopVisible)stopStudioSound();
    }
    if(quitRequested){
        if(num(model,"dirty")||preview::draft)OpenPopup("Unsaved changes");
        else send("quit");
        quitRequested=false;
    }
    if(BeginPopupModal("Unsaved changes",nullptr,ImGuiWindowFlags_AlwaysAutoResize)){
        TextUnformatted("Keep editing or close without saving your changes?");
        if(Button("Keep editing") || down(ImGuiKey_Escape))CloseCurrentPopup();
        SameLine();
        if(Button("Discard and close"))send("quit");
        EndPopup();
    }
    lostFocus=false;
    response=action?json_object_to_json_string(action):"";
    json_object_put(action);action=nullptr;
    return response.c_str();
}
