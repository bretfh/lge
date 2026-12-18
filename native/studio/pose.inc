// Joint indices are scoped to the current rig. Lisp supplies the projected
// points, interpolated local rotations, and the available reach chains.
static float component(Json *v,int i){return float(json_object_get_double(at(v,i)));}
static const char *label(Json *v,int i){return json_object_get_string(at(v,i));}
static void indexCommand(const char *op,int i){
    send(op,nullptr,std::to_string(i).c_str());
}
static void poseMenu(const char *title,const char *op,Json *items,int selected,bool none){
    PushID(op);
    AlignTextToFramePadding();TextUnformatted(title);SameLine(82);SetNextItemWidth(-1);
    if(BeginCombo("##items",selected<0?"None":label(items,selected))){
        for(int i=none?-1:0;i<(int)count(items);i++){
            PushID(i);
            if(Selectable(i<0?"None":label(items,i),selected==i))indexCommand(op,i);
            if(selected==i)SetItemDefaultFocus();
            PopID();
        }
        EndCombo();
    }
    PopID();
}

static const ImU32 axisColors[]={IM_COL32(255,132,123,255),IM_COL32(131,232,167,255),IM_COL32(105,170,255,255)};
static void rotationCommand(const char *op,float *v){
    if(action)return;
    send(op);
    number("x",v[0]);number("y",v[1]);number("z",v[2]);
}

static void poseInspector(Json *p){
    auto names=get(p,"names"),review=get(p,"review");
    int joint=num(p,"joint"),parent=int(component(get(p,"parents"),joint));
    auto props=get(model,"properties");
    for(size_t i=0;i<count(props);i++)if(eq(str(at(props,i),"key"),"clip"))property(at(props,i));
    Spacing();Separator();Spacing();
    heading("SKELETON");
    poseMenu("Joint","joint",names,joint,false);
    TextColored(muted,"Parent     %s",parent<0?"Root":label(names,parent));
    Spacing();Separator();Spacing();
    heading("LOCAL ROTATION");
    TextColored(muted,"Drag to key  /  Ctrl-click to type");
    BeginDisabled(num(p,"original") || num(p,"playing"));
    // Escape may arrive a frame before ImGui deactivates the drag.
    static bool cancelled[3];
    float v[3];
    for(int i=0;i<3;i++)v[i]=component(get(p,"rotation"),i);
    for(int i=0;i<3;i++){
        PushID(i);
        AlignTextToFramePadding();TextColored(ColorConvertU32ToFloat4(axisColors[i]),"%c","XYZ"[i]);
        SameLine(45);SetNextItemWidth(-1);
        bool changed=DragFloat("##angle",v+i,.5f,-180,180,"%.2f°",ImGuiSliderFlags_AlwaysClamp);
        if(IsItemActivated())cancelled[i]=false;
        if((IsItemActive() || IsItemDeactivated()) && (lostFocus || down(ImGuiKey_Escape))){
            cancelled[i]=true;send("cancel-property");
        }
        if(!cancelled[i]){
            if(IsItemDeactivatedAfterEdit())rotationCommand("key",v);
            else if(changed)rotationCommand("preview-key",v);
        }
        PopID();
    }
    if(Button(num(p,"keyed")?"Update key":"Add key"))rotationCommand("key",v);
    SameLine();BeginDisabled(!num(p,"keyed"));button("Delete key","unkey");EndDisabled();
    auto elbows=get(p,"elbows");
    if(elbows && count(elbows)){
        Spacing();Separator();Spacing();heading("WRIST REACH");
        int bend=num(p,"bend");
        const char *name=bend<0?"Choose elbow":label(names,bend);
        SetNextItemWidth(-1);
        if(BeginCombo("##bend",name)){
            if(Selectable("None",bend<0))send("bend",nullptr,"");
            for(size_t i=0;i<count(elbows);i++){
                auto entry=at(elbows,i);
                int k=int(component(entry,0));
                PushID(k);
                if(Selectable(label(entry,1),k==bend))indexCommand("bend",k);
                PopID();
            }
            EndCombo();
        }
        TextWrapped("%s",bend<0?"Select the wrist, then Ctrl-click its elbow.":"Drag the ring to reach or the diamond to bend. Esc cancels.");
    }
    EndDisabled();
    Spacing();Separator();Spacing();heading("MESH REVIEW");
    poseMenu("Part","part",get(p,"parts"),int(component(review,0)),true);
    poseMenu("Weights","weights",names,int(component(review,1)),true);
    if(component(review,0)>=0)button(component(review,2)?"Show all parts":"Isolate part","isolate");
}

static void tempoCommand(float rate,bool preview=false){
    if(action)return;
    send(preview?"preview-tempo":"tempo");
    number("value",round(std::clamp(rate,0.f,8.f)*100)/100.);
}

static void tempoControl(Json *p){
    float rate=float(json_object_get_double(get(p,"rate")));
    AlignTextToFramePadding();TextUnformatted("Tempo");
    SameLine();BeginDisabled(rate<=0);
    if(Button("-",{26,0}))tempoCommand(rate-.25f);
    EndDisabled();SameLine();SetNextItemWidth(77);
    static bool cancelled;
    bool changed=DragFloat("##tempo",&rate,.01f,0,8,"%.2f×",ImGuiSliderFlags_AlwaysClamp);
    if(IsItemActivated())cancelled=false;
    if((IsItemActive() || IsItemDeactivated()) && (lostFocus || down(ImGuiKey_Escape))){
        cancelled=true;
        send(lostFocus && num(p,"playing")?"preview-clip":"cancel-tempo");
    }
    if(!cancelled){
        if(IsItemDeactivatedAfterEdit())tempoCommand(rate);
        else if(changed)tempoCommand(rate,true);
    }
    hint("Drag or Ctrl-click to type. Changes the figure's saved Rate. 0 holds the pose.");
    SameLine();BeginDisabled(rate>=8);
    if(Button("+",{26,0}))tempoCommand(rate+.25f);
    EndDisabled();SameLine();
    if(Button("1×"))tempoCommand(1);
    hint("Reset playback to source speed");
}

static bool scrubbing;
static void timeline(Json *p){
    pane("timeline",view.x,view.y+view.w+1,view.z,94,true);
    bool playing=num(p,"playing"),source=num(p,"original");
    button(playing?"Stop clip":"Play clip","preview-clip","Preview without editing the starting phase",playing);
    SameLine();button(source?"Original":"Corrected","compare","Compare source and edited poses",source);
    bool showTime=view.z>=650;
    float controls=view.z-(showTime?432:268);
    if(controls>235){
        SameLine();AlignTextToFramePadding();
        V clipStart=GetCursorScreenPos();
        PushClipRect(clipStart,{view.x+controls-8,clipStart.y+GetFrameHeight()},true);
        TextColored(mint,"%s",str(p,"clip"));
        PopClipRect();
    }
    SameLine(controls);tempoControl(p);
    if(showTime){SameLine(view.z-158);TextColored(muted,"%s",str(p,"time"));}
    auto d=GetWindowDrawList();
    auto markers=get(p,"keys");
    V start=GetCursorScreenPos();float span=GetContentRegionAvail().x;
    InvisibleButton("##track",{span,34});
    auto pos=[=](float phase){return start.x+7+phase*(span-14);};
    float y=start.y+17;
    float phase=float(json_object_get_double(get(p,"phase")));
    d->AddLine({pos(0),y},{pos(1),y},GetColorU32(stroke),4);
    d->AddLine({pos(0),y},{pos(phase),y},GetColorU32(mint),3);
    for(int i=0;i<=20;i++){
        float x=pos(i/20.f);
        d->AddLine({x,y-5},{x,y-(i%5?8:12)},GetColorU32(muted));
    }
    float pointer=GetIO().MousePos.x;
    double value=std::clamp((pointer-pos(0))/(span-14),0.f,1.f);
    float nearest=7;
    for(size_t i=0;i<count(markers);i++){
        float x=pos(component(markers,i)),dist=fabsf(pointer-x);
        if(dist<nearest){
            nearest=dist;
            value=json_object_get_double(at(markers,i));
        }
        d->AddQuadFilled({x,y-7},{x+7,y},{x,y+7},{x-7,y},IM_COL32(255,195,91,255));
    }
    d->AddLine({pos(phase),y-15},{pos(phase),y+15},IM_COL32_WHITE,2);
    if(IsItemActivated())scrubbing=true;
    if(scrubbing){
        if(lostFocus || down(ImGuiKey_Escape)){
            scrubbing=false;send("cancel-property");
        }else if(!action){
            bool end=!IsMouseDown(0);
            if(end || IsMouseClicked(0) || GetIO().MouseDelta.x){
                send(end?"jump":"scrub");
                number(end?"key":"value",value);
            }
            if(end)scrubbing=false;
        }
    }
    End();
}

static bool reaching;
static V screenPoint(Json *point){
    return {view.x+(.5f+component(point,0))*view.z,view.y+view.w*.5f+component(point,1)*view.z};
}
static void skeleton(Json *p,bool hover,float x,float y){
    auto points=get(p,"points"),parents=get(p,"parents"),names=get(p,"names");
    auto where=[points](int i){return screenPoint(at(points,i));};
    int joint=num(p,"joint"),bend=num(p,"bend"),hot=-1;
    auto d=GetBackgroundDrawList();
    d->PushClipRect({view.x,view.y},{view.x+view.z,view.y+view.w});
    V m=GetIO().MousePos;
    float nearest=8;
    auto distance=[m](V v){return hypotf(m.x-v.x,m.y-v.y);};
    for(int i=0;i<(int)count(points);i++){
        V a=where(i);
        int parent=int(component(parents,i));
        if(parent>=0){
            d->AddLine(a,where(parent),IM_COL32(8,20,29,210),4);
            d->AddLine(a,where(parent),GetColorU32(i==joint?mint:C(.84,.91,1,.9)),1.6f);
        }
        float dist=distance(a);
        if(hover && dist<nearest){hot=i;nearest=dist;}
    }
    for(int i=0;i<(int)count(points);i++){
        bool selected=i==joint || i==hot;
        d->AddCircleFilled(where(i),selected?6:4,IM_COL32(9,27,34,235));
        d->AddCircleFilled(where(i),selected?4:2.5f,selected?GetColorU32(mint):IM_COL32(212,232,243,255));
    }
    V w=where(joint);
    const char *handle=nullptr;
    if(bend>=0){
        auto axes=get(p,"handles");
        for(size_t i=0;i<count(axes);i++){
            auto a=at(axes,i);
            float dx=component(a,1),dy=component(a,2),len=hypotf(dx,dy);
            dx/=len;dy/=len;
            auto pt=[=](float u,float v){return V(w.x+dx*u-dy*v,w.y+dy*u+dx*v);};
            float u=dx*(m.x-w.x)+dy*(m.y-w.y),v=dx*(m.y-w.y)-dy*(m.x-w.x);
            bool hit=u>14 && u<70 && fabsf(v)<7;
            auto axis=label(a,0);
            if(hit)handle=axis;
            auto col=hit?IM_COL32_WHITE:axisColors[*axis-'x'];
            d->AddLine(pt(15,0),pt(55,0),col,3);
            d->AddTriangleFilled(pt(55,-6),pt(55,6),pt(68,0),col);
        }
        V e=where(bend);
        d->AddQuadFilled({e.x,e.y-13},{e.x+13,e.y},{e.x,e.y+13},{e.x-13,e.y},IM_COL32(8,20,29,230));
        d->AddQuadFilled({e.x,e.y-10},{e.x+10,e.y},{e.x,e.y+10},{e.x-10,e.y},IM_COL32(255,193,83,255));
        if(distance(e)<12)handle="pole";
        if(distance(w)<14)handle="wrist";
        if(auto goal=get(p,"goal")){
            V g=screenPoint(goal);
            auto col=num(p,"limited")?IM_COL32(255,92,88,255):IM_COL32_WHITE;
            d->AddCircle(g,6,col,0,2);
        }
    }
    d->AddCircle(w,bend>=0?12:9,GetColorU32(mint),0,2.5f);
    d->PopClipRect();
    if(!hover || dragging>=0 || action)return;
    if(hot>=0 && !handle)SetTooltip("%s",label(names,hot));
    if(!IsMouseClicked(0))return;
    if(handle && !GetIO().KeyCtrl && !num(p,"playing")){
        reaching=true;dragging=0;send("pose-start");put("handle",handle);
        number("x",x);number("y",y);
    }else if(hot>=0)indexCommand(GetIO().KeyCtrl && num(p,"reach") && !num(p,"original")?"pick-bend":"joint",hot);
}
