// Local file navigation never evaluates project contents. Lisp validates
// and installs a selected document before acknowledging a project switch.
#include <filesystem>
#include <vector>
namespace fs=std::filesystem;
enum Panel { NoneOpen, Projects, Export, Lisp, Workshop };
static Panel pending;
static int fileMode,openedAt;
static bool discardDraft;
static char pathText[4096],projectName[128],gameName[49]="my-game";
static fs::path folder;
static std::vector<fs::path> directories,documents;
static std::string scanError;

static void browse(const fs::path &path){
    directories.clear();documents.clear();scanError.clear();
    std::error_code ec;
    folder=path.lexically_normal();
    fs::directory_iterator it(folder,ec);
    while(!ec && it!=fs::directory_iterator()){
        auto name=it->path().filename();
        if(name.string().front()!='.'){
            std::error_code error;
            if(it->is_directory(error))directories.push_back(name);
            else if(name.extension()==".json" && name.stem().extension()!=".workshop" && it->is_regular_file(error))documents.push_back(name);
        }
        it.increment(ec);
    }
    if(ec)scanError=ec.message();
    std::sort(directories.begin(),directories.end());
    std::sort(documents.begin(),documents.end());
}
static void pathInput(const fs::path &p){
    snprintf(pathText,sizeof pathText,"%s",p.c_str());
    discardDraft=false;
}
static void startFiles(int mode){
    fileMode=mode;pending=Projects;
}
static void recoveryPanel(){
    static std::string selected;
    static bool confirmed;
    static int lastFrame=-1;
    if(lastFrame+1!=GetFrameCount()){selected.clear();confirmed=false;}
    lastFrame=GetFrameCount();
    heading("WORKSHOP RECOVERY");
    TextWrapped("Recover art, sounds, stages, tuning and scripts together. Scene edits stay unchanged. Recovery stops preview and never runs scripts.");
    if(Button("Refresh history")){selected.clear();confirmed=false;send("review-recovery");}
    Json *review=get(model,"recovery");
    if(!review){
        selected.clear();confirmed=false;
        if(!num(model,"error")){SameLine();TextColored(mint,"%s",str(model,"status"));}
        return;
    }
    SameLine();TextColored(muted,"%s",str(review,"file"));
    auto options=get(review,"options");
    BeginChild("versions",{-1,254},ImGuiChildFlags_Borders);
    if(!count(options))TextWrapped("No earlier valid revisions yet. Studio keeps the last eight distinct Workshop saves.");
    for(size_t i=0;i<count(options);i++){
        auto row=at(options,i);
        PushID(int(i));
        if(Selectable(str(row,"label"),selected==str(row,"id"),ImGuiSelectableFlags_NoAutoClosePopups)){
            selected=str(row,"id");confirmed=false;
        }
        hint(str(row,"id"));PopID();
    }
    EndChild();
    BeginDisabled(selected.empty());
    Checkbox("Replace the current Workshop and keep its previous contents in history",&confirmed);
    BeginDisabled(!confirmed);
    if(Button("Recover selected revision",{236,34})){
        send("restore-workshop",selected.c_str());selected.clear();confirmed=false;
    }
    EndDisabled();EndDisabled();
}
static void projectPanel(){
    static const char *modes[]={"Open","New project","Save as","Recover"};
    static const char *actions[]={"load-project","new-project","save-as"};
    PushID("mode");
    for(int i=0;i<4;i++){
        if(i)SameLine();
        if(RadioButton(modes[i],fileMode==i)){
            fileMode=i;
            if(i==3)send("review-recovery");
            pathInput(fileMode?folder/"project.json":folder);
        }
    }
    PopID();
    SameLine();TextColored(muted," /  %s",str(model,"project"));
    Spacing();
    if(fileMode==3){recoveryPanel();return;}
    if(fileMode==1){
        SetNextItemWidth(-1);
        InputTextWithHint("##title","Project name",projectName,sizeof projectName);
    }
    SetNextItemWidth(-1);
    if(InputTextWithHint("##path","Absolute path to project.json",pathText,sizeof pathText))discardDraft=false;
    Spacing();
    if(Button("Up"))browse(folder.parent_path());
    SameLine();if(Button("Home"))browse(str(model,"home"));
    SameLine();if(Button("Current"))browse(fs::path(str(model,"path")).parent_path());
    SameLine();if(Button("Refresh"))browse(folder);
    SameLine();TextColored(muted,"%s",folder.c_str());
    hint(folder.c_str());
    float h=GetContentRegionAvail().y-115;
    BeginChild("directory",{440,h},ImGuiChildFlags_Borders);
    fs::path next;
    if(!scanError.empty())TextWrapped("%s",scanError.c_str());
    for(auto &name:directories){
        if(Selectable((name.string()+"/").c_str(),false,ImGuiSelectableFlags_NoAutoClosePopups))next=folder/name;
    }
    for(auto &name:documents){
        if(Selectable(name.c_str(),folder/name==pathText,ImGuiSelectableFlags_NoAutoClosePopups))pathInput(folder/name);
    }
    if(documents.empty() && directories.empty())TextColored(muted,"No projects in this folder");
    EndChild();
    if(!next.empty()){
        browse(next);
        pathInput(fileMode?folder/"project.json":folder);
    }
    SameLine();
    BeginChild("recent",{-1,h},ImGuiChildFlags_Borders);
    heading("RECENT PROJECTS");
    auto recent=get(model,"recent");
    if(!count(recent))TextWrapped("Projects appear here after opening or saving.");
    for(size_t i=0;i<count(recent);i++){
        fs::path p=json_object_get_string(at(recent,i));
        PushID(int(i));
        if(Selectable(p.filename().c_str(),false,ImGuiSelectableFlags_NoAutoClosePopups)){
            fileMode=0;browse(p.parent_path());pathInput(p);
        }
        hint(p.c_str());
        TextColored(muted,"%s",p.parent_path().filename().c_str());
        Separator();PopID();
    }
    EndChild();
    bool confirm=fileMode!=2 && num(model,"dirty");
    if(confirm)Checkbox("Discard unsaved changes after the new project is ready",&discardDraft);
    else TextColored(muted,"%s",fileMode==2?"Copy the project and Workshop. External art reference files stay in place.":fileMode?"Choose a new .json file. Existing files are protected.":"Opening a project starts a fresh undo history.");
    BeginDisabled((confirm && !discardDraft) || !*pathText || (fileMode==1 && !*projectName));
    if(Button(modes[fileMode],{155,30})){
        send(actions[fileMode],nullptr,pathText);
        put("name",projectName);
        if(discardDraft)put("discard","yes");
    }
    EndDisabled();
    SameLine();if(Button("Cancel",{90,30}))CloseCurrentPopup();
}
static void exportPanel(){
    heading("MISER  /  OFFLINE GAME");
    Spacing();
    TextWrapped("Build the saved entry scene and its assets for Linux x86-64. You can keep editing while the build runs.");
    Spacing();TextColored(muted,"Project");TextWrapped("%s",str(model,"path"));
    Spacing();
    SetNextItemWidth(305);InputText("Game name",gameName,sizeof gameName);
    const bool bundled=canvasProject() && num(model,"canvasKit");
    const bool portable=bundled && num(model,"portable");
    if(bundled)TextColored(mint,"Miser and SDL included   /   Frozen loops travel with your game");
    if(!bundled && !num(model,"builder")){
        static char engine[4096];
        Spacing();TextWrapped("Building requires Guix, Make and a trusted LGE checkout. Studio runs build scripts from this directory.");
        SetNextItemWidth(-172);
        InputTextWithHint("##engine","Absolute path to LGE",engine,sizeof engine);
        SameLine();if(Button("Use build tools"))send("engine",nullptr,engine);
    }
    if(num(model,"dirty")){
        button("Save project","save");SameLine();TextColored(muted,"Save before building.");
    }
    BeginDisabled(num(model,"building") || num(model,"dirty") || (!bundled && !num(model,"builder")));
    if(canvasProject()){
        TextWrapped("This project includes Lisp scripts. Building runs local code. Only export games you trust.");
        if(Button("Build trusted game",{182,32}))send("canvas-export",nullptr,gameName);
    }else if(Button("Build game",{145,32}))send("export",nullptr,gameName);
    EndDisabled();
    Spacing();Separator();Spacing();
    if(!get(model,"export")){
        heading("BUILD OUTPUT");
        TextWrapped("Each build gets a new folder containing the project snapshot, build log and standalone players.");
        BulletText("Linux x86-64    /    offline game with embedded assets");
        if(!portable)BulletText("Guix    /    run directly from this window after building");
    }
    if(auto job=get(model,"export")){
        TextColored(mint,"%s    /    %s",str(job,"state"),str(job,"project"));
        TextWrapped("%s",str(job,"folder"));
        if(Button("Copy directory"))SetClipboardText(str(job,"folder"));
        SameLine();if(Button("Copy log path"))SetClipboardText(str(job,"log"));
        if(eq(str(job,"state"),"Ready")){
            Spacing();
            TextWrapped("%s-linux-x86_64    /    glibc 2.38+, EGL and GLES 3",str(job,"game"));
            if(!num(job,"portable"))TextWrapped("%s-guix    /    for this Guix store",str(job,"game"));
            Spacing();BeginDisabled(num(model,"player"));
            button(num(job,"portable")?"Run Linux build":"Run Guix build","play-export");EndDisabled();
        }
    }
}
static void lispPanel(){
    static char input[8192]="(list (selected *work*) (length (nodes)))",query[160]="instantiate";
    static int selected=0;
    TextColored(muted,"Local SBCL   /   Full access to the editor process. Run only trusted forms.");
    InputTextMultiline("##form",input,sizeof input,{-1,92},ImGuiInputTextFlags_AllowTabInput);
    if(Button("Evaluate") || (GetIO().KeyCtrl && down(ImGuiKey_Enter)))send("evaluate",nullptr,input);
    SameLine();TextColored(muted,"Ctrl+Enter    /    (act \"undo\")    /    (act \"property\" \"key\" \"x\" \"value\" 2)");
    BeginChild("results",{-1,95},ImGuiChildFlags_Borders);
    TextWrapped("%s",str(model,"console"));EndChild();
    Spacing();heading("LISP API AND STUDIO OPERATIONS");
    SetNextItemWidth(-102);
    bool search=InputText("##search",query,sizeof query,ImGuiInputTextFlags_EnterReturnsTrue);
    SameLine();
    if(Button("Search") || search){
        selected=0;send("help",nullptr,query);
    }
    auto a=get(model,"help");
    BeginChild("symbols",{310,-45},ImGuiChildFlags_Borders,ImGuiWindowFlags_HorizontalScrollbar);
    for(int i=0;i<int(count(a));i++){
        PushID(i);
        if(Selectable(str(at(a,i),"name"),i==selected,ImGuiSelectableFlags_NoAutoClosePopups))selected=i;
        PopID();
    }
    EndChild();SameLine();
    BeginChild("docs",{-1,-45},ImGuiChildFlags_Borders);
    if(selected<int(count(a))){
        auto entry=at(a,selected);
        TextColored(mint,"%s",str(entry,"type"));
        TextWrapped("%s",str(entry,"name"));
        TextWrapped("%s",str(entry,"signature"));
        Spacing();TextWrapped("%s",str(entry,"doc"));
    }else TextWrapped("Search for a Lisp symbol, operation or keyword.");
    EndChild();
}
static void workspacePanels(){
    static const char *titles[]={"","Projects","Export game","Live Lisp","Production workshop"};
    if(pending){
        if(pending==Projects){
            openedAt=num(model,"sequence");
            auto path=fs::path(str(model,"path"));
            browse(path.parent_path());
            pathInput(fileMode?folder/"project.json":path);
            snprintf(projectName,sizeof projectName,"Untitled");
        }
        OpenPopup(titles[pending]);
        pending=NoneOpen;
    }
    for(int i=Projects;i<=Workshop;i++){
        if(!IsPopupOpen(titles[i]))continue;
        bool open=true;
        SetNextWindowSize({i==Workshop?std::min(1040.f,GetIO().DisplaySize.x-24):835.f,std::min(i==Workshop?730.f:i==Export?540.f:650.f,GetIO().DisplaySize.y-24)});
        SetNextWindowPos(GetMainViewport()->GetCenter(),ImGuiCond_Appearing,{.5,.5});
        if(BeginPopupModal(titles[i],i==Workshop&&preview::draft?nullptr:&open,ImGuiWindowFlags_NoResize|ImGuiWindowFlags_NoSavedSettings)){
            if(down(ImGuiKey_Escape) && !GetIO().WantTextInput && !(i==Workshop && (preview::playing||preview::draft)))CloseCurrentPopup();
            if(i==Projects){
                if(openedAt!=num(model,"sequence"))CloseCurrentPopup();
                projectPanel();
            }else if(i==Export)exportPanel();
            else if(i==Workshop)workshopPanel();
            else lispPanel();
            if(num(model,"error")){
                PushStyleColor(ImGuiCol_Text,C(1,.62,.5,1));
                TextWrapped("%s",str(model,"status"));PopStyleColor();
            }
            EndPopup();
        }
    }
}
