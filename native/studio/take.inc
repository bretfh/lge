// Replay runs stay in Lisp. Playback advances only while this tab is visible.
// At 4 Hz the next step arrives before the SDL host's idle sleep threshold.
static void takeValue(const char *value){
    if(!*value)TextDisabled("-");
    else {
        PushTextWrapPos(0.f);
        TextUnformatted(value);
        PopTextWrapPos();
    }
}

static void studioTake(Json *take){
    static int frame=-1,lastTick=-1;
    static double next=0;
    static bool playing=false,compare=false,changesOnly=false;
    static std::string lastRun;
    static char replacement[4096];
    if(frame+1!=GetFrameCount())playing=false;
    frame=GetFrameCount();
    auto info=get(take,"info"),reference=get(take,"reference");
    const char *error=str(take,"error");
    if(*error){
        playing=false;
        if(!num(model,"error")){
            PushStyleColor(ImGuiCol_Text,C(1,.66f,.48f,1));
            TextWrapped("%s",error);
            PopStyleColor();
        }
    }
    if(!num(take,"available")){
        heading("REPLAY");
        TextWrapped("This project has no replay scenario. Register a trusted :take hook to inspect a recording.");
        return;
    }
    if(!info){
        heading("REPLAY");
        TextWrapped("Build the project scenario to inspect its decisions and try alternate inputs in isolation.");
        if(Button("Build replay"))send("take","build");
        return;
    }
    int tick=num(info,"tick"),end=num(info,"steps"),first=num(take,"first");
    bool branch=num(take,"branch"),capture=eq(str(info,"capability"),"capture");
    const char *input=str(take,"input");
    if(lastRun!=str(info,"run") || lastTick!=tick){
        if(lastRun!=str(info,"run")){
            compare=reference!=nullptr;
            playing=false;
            lastRun=str(info,"run");
        }
        lastTick=tick;
        if(strlen(input)<sizeof replacement)strcpy(replacement,input);
        else *replacement=0;
    }
    auto seek=[&](int pos){
        if(!action){send("take","seek");number("tick",pos);}
        playing=false;
    };
    auto command=[&](const char *label,const char *key,bool enabled=true){
        BeginDisabled(!enabled);
        if(Button(label)){playing=false;send("take",key);}
        EndDisabled();
    };
    if(tick==end || lostFocus)playing=false;
    command("Rebuild","build");
    hint("Run the latest project scenario. Compare it with the previous unmodified recording.");
    SameLine();bold();TextColored(mint,"%s",str(info,"scenario"));PopFont();
    SameLine();TextColored(muted,"Seed %s   /   %s   /   %s",str(info,"seed"),str(info,"build"),str(info,"capability"));
    hint(str(info,"revision"));
    if(*str(info,"fallback"))TextWrapped("%s",str(info,"fallback"));

    command("Rewind","rewind",tick>0);
    SameLine();command("Back","back",tick>0);
    SameLine();
    if(Button(playing?"Pause":" Play ",{65,0})){
        playing=!playing;
        if(playing && tick==end)send("take","rewind");
        next=GetTime()+.25;
    }
    hint("Play four recorded steps per second");
    SameLine();command("Step","step",tick<end);
    SameLine();command("End","end",tick<end);
    SameLine();SetNextItemWidth(-110);
    int pos=tick;
    if(SliderInt("##replay-tick",&pos,0,end,"%d",ImGuiSliderFlags_AlwaysClamp))seek(pos);
    SameLine();Text("%d / %d",tick,end);

    if(reference){
        if(RadioButton("Last step",!compare))compare=false;
        SameLine();
        if(RadioButton(branch?"Compare original":"Compare previous build",compare))compare=true;
        hint(str(reference,"revision"));
        SameLine();
        if(first>end)TextColored(muted,"Latest ends early. Previous length %d",num(reference,"steps"));
        else if(first>0){
            if(Button(("First difference at "+std::to_string(first)).c_str())){
                compare=true;
                seek(first);
            }
            hint("First changed observation, step duration or recording length");
        }else TextColored(mint,"Identical outcomes");
        if(branch){SameLine();command("Restore original","restore");}
    }
    if(!capture){
        BeginDisabled(!tick);
        auto presets=get(take,"presets");
        if(count(presets)){
            SetNextItemWidth(135);
            if(BeginCombo("##suggestions","Try input")){
                playing=false;
                for(size_t i=0;i<count(presets);++i){
                    const char *option=json_object_get_string(at(presets,i));
                    PushID(int(i));
                    BeginDisabled(strlen(option)>=sizeof replacement);
                    if(Selectable(option,eq(option,replacement)))strcpy(replacement,option);
                    EndDisabled();PopID();
                }
                EndCombo();
            }
            SameLine();
        }
        SetNextItemWidth(-154);
        InputTextWithHint("##replacement","Replacement input as JSON",replacement,sizeof replacement);
        if(IsItemActive())playing=false;
        SameLine();
        BeginDisabled(!*replacement || eq(input,replacement));
        if(Button(branch?"Update branch":"Try branch",{150,0})){
            playing=false;
            send("take","branch",replacement);
        }
        EndDisabled();
        hint("Replace this step, then replay all subsequent inputs. The original is retained.");
        EndDisabled();
    }else TextDisabled("Read-only capture    /    No simulation adapter");
    Separator();
    float width=std::max(160.f,GetContentRegionAvail().x*.25f);
    BeginChild("events",{width,0},ImGuiChildFlags_Borders);
    heading("RECORDED INPUT");
    auto steps=get(take,"steps");
    for(size_t i=0;i<count(steps);i++){
        auto row=at(steps,i);
        int n=num(row,"tick");
        std::string label=std::to_string(n)+"    "+str(row,"input");
        PushID(n);
        if(Selectable(label.c_str(),n==tick))seek(n);
        hint(str(row,"input"));PopID();
    }
    EndChild();
    SameLine();
    BeginChild("inspector",{0,0},ImGuiChildFlags_Borders);
    heading("CONSEQUENCES");SameLine();
    Checkbox("Changes only",&changesOnly);
    if(tick==0)TextWrapped("At the start of the recording. Step forward to inspect the first input.");
    else if(BeginTable("diff",3,ImGuiTableFlags_RowBg|ImGuiTableFlags_BordersInnerV|ImGuiTableFlags_ScrollY)){
        TableSetupScrollFreeze(0,1);
        TableSetupColumn("Field",ImGuiTableColumnFlags_WidthStretch,.8f);
        TableSetupColumn(compare?(branch?"Original":"Previous build"):"Before");
        TableSetupColumn(compare?(branch?"Branch":"Latest build"):"After");
        TableHeadersRow();
        auto rows=get(take,compare?"comparison":"change");
        int shown=0;
        for(size_t i=0;i<count(rows);i++){
            auto row=at(rows,i);
            bool changed=num(row,"changed");
            if(changesOnly && !changed)continue;
            shown++;
            TableNextRow();
            TableNextColumn();takeValue(str(row,"field"));
            TableNextColumn();takeValue(str(row,"before"));
            TableNextColumn();
            if(changed)PushStyleColor(ImGuiCol_Text,mint);
            takeValue(str(row,"after"));
            if(changed)PopStyleColor();
        }
        if(!shown){TableNextRow();TableNextColumn();TextDisabled("No changes");}
        EndTable();
    }
    EndChild();
    if(playing && !action && GetTime()>=next){
        send("take","step");
        next=GetTime()+.25;
    }
}
