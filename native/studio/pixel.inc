// Studio sprite authoring. The workshop owns the document and undo history.
// Keep one mutable draft while drawing. Submit the whole stroke on release.
#include <GLES3/gl3.h>
#include <array>
#include <sstream>
#include <vector>

namespace pixel {
constexpr int maxW=160,maxH=128,maxFrames=32,cols=6;
constexpr char letters[]="0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
using Frame=std::vector<std::string>;
using Colors=std::vector<ImU32>;

struct Sprite {
    std::string name;
    int fps=8;
    Colors colors;
    std::vector<Frame> frames;
    int w()const{return int(frames.front().front().size());}
    int h()const{return int(frames.front().size());}
    int length()const{return int(frames.size());}
};

static int indexOf(char ch){
    auto p=ch?strchr(letters,ch):nullptr;
    return p?int(p-letters):-1;
}
static std::string hex(ImU32 v){
    char value[8];
    snprintf(value,sizeof value,"#%02X%02X%02X",(v>>IM_COL32_R_SHIFT)&255,
             (v>>IM_COL32_G_SHIFT)&255,(v>>IM_COL32_B_SHIFT)&255);
    return value;
}
static bool parseColor(const std::string &s,Colors &colors){
    if(s.size()!=7 || s[0]!='#' || strspn(s.c_str()+1,"0123456789ABCDEFabcdef")!=6)return false;
    unsigned rgb=unsigned(SDL_strtoul(s.c_str()+1,nullptr,16));
    colors.push_back(IM_COL32(rgb>>16,(rgb>>8)&255,rgb&255,255));
    return true;
}
static Colors starter(){
    Colors colors;
    for(auto value:{"#131B32","#35446B","#677BB4","#BAD5FD","#FFFADE","#FFCD66",
                    "#F07745","#BF415F","#7D385D","#16585C","#3AA78D","#86F1B5"})
        parseColor(value,colors);
    return colors;
}
static Sprite readSprite(Json *obj){
    Sprite s;
    s.name=str(obj,"name");s.fps=num(obj,"fps");
    auto p=get(obj,"palette"),f=get(obj,"frames");
    for(size_t j=0;j<count(p);j++)parseColor(json_object_get_string(at(p,j)),s.colors);
    for(size_t j=0;j<count(f);j++){
        Frame rows;
        auto frame=at(f,j);
        for(size_t k=0;k<count(frame);k++)rows.emplace_back(json_object_get_string(at(frame,k)));
        s.frames.emplace_back(std::move(rows));
    }
    return s;
}
static void submit(const Sprite &s,int index){
    if(action)return;
    Json *obj=json_object_new_object(),*colors=json_object_new_array(),*frames=json_object_new_array();
    json_object_object_add(obj,"name",json_object_new_string(s.name.c_str()));
    json_object_object_add(obj,"fps",json_object_new_int(s.fps));
    json_object_object_add(obj,"palette",colors);
    json_object_object_add(obj,"frames",frames);
    for(auto v:s.colors)json_object_array_add(colors,json_object_new_string(hex(v).c_str()));
    for(auto &rows:s.frames){
        Json *f=json_object_new_array();
        for(auto &row:rows)json_object_array_add(f,json_object_new_string(row.c_str()));
        json_object_array_add(frames,f);
    }
    send("workshop","sprite",json_object_to_json_string_ext(obj,JSON_C_TO_STRING_PLAIN));
    number("index",index);
    json_object_put(obj);
}
static std::string text(const Sprite &s){
    std::ostringstream out;
    out<<'@'<<s.name<<'\n'<<'!'<<s.fps<<'\n';
    for(auto v:s.colors)out<<hex(v)<<' ';
    out<<'\n';
    for(auto &frame:s.frames){
        out<<'\n';
        for(auto &row:frame)out<<row<<'\n';
    }
    return out.str();
}
// Parse only the text being edited. The workshop validates it again on save.
static std::string parse(std::string source,Sprite &s){
    std::istringstream in(source);
    std::string row;
    bool split=true;
    size_t width=0;
    while(std::getline(in,row)){
        if(!row.empty() && row.back()=='\r')row.pop_back();
        if(row.empty()){split=true;continue;}
        if(s.frames.empty() && row[0]=='@'){
            s.name=row.substr(1);
            continue;
        }
        if(s.frames.empty() && row[0]=='!'){
            if(row.size()<2 || row.size()>3 || row.find_first_not_of("0123456789",1)!=std::string::npos)
                return "Enter ! followed by 1 to 60.";
            s.fps=atoi(row.c_str()+1);
            if(s.fps<1 || s.fps>60)return "Use 1 to 60 fps.";
            continue;
        }
        if(s.frames.empty() && row[0]=='#'){
            std::istringstream line(row);
            for(std::string token;line>>token;){
                if(s.colors.size()>=36 || !parseColor(token,s.colors))
                    return "Use up to 36 colors, each written as #RRGGBB.";
            }
            continue;
        }
        if(s.colors.empty())s.colors=starter();
        if(split){
            if(s.frames.size()>=maxFrames)return "Use at most 32 frames.";
            s.frames.emplace_back();split=false;
        }
        if(!width)width=row.size();
        if(width>maxW || s.frames.back().size()>=maxH)return "Maximum size is 160 x 128.";
        if(row.size()!=width)return "Every row must have the same width.";
        for(char ch:row){
            if(ch!='.' && size_t(indexOf(ch))>=s.colors.size())
                return "Unknown color. Use . for transparency and 0 to 9, then A to Z.";
        }
        s.frames.back().push_back(row);
    }
    if(s.name.empty())return "Give your sprite a name after @.";
    if(s.frames.empty())return "Paste at least one row.";
    for(auto &f:s.frames)if(int(f.size())!=s.h())return "Every frame must have the same height.";
    return {};
}

// One texture covers all frames. Direct ImGui pixel quads exceed ES3's 16-bit
// draw-list limit on a full 160 x 128 canvas with onion skinning.
struct Atlas {
    GLuint id=0;
    bool stale=true;
    void update(const Sprite &s){
        if(!stale)return;
        int w=s.w()*cols,h=s.h()*cols;
        std::vector<ImU32> data(size_t(w)*h);
        for(int i=0;i<s.length();i++)
            for(int y=0;y<s.h();y++)for(int x=0;x<s.w();x++){
                int n=indexOf(s.frames[i][y][x]);
                if(n>=0)data[(i/cols*s.h()+y)*w+i%cols*s.w()+x]=s.colors[n];
            }
        GLint old=0,row=0,align=0;
        glGetIntegerv(GL_TEXTURE_BINDING_2D,&old);
        glGetIntegerv(GL_UNPACK_ROW_LENGTH,&row);
        glGetIntegerv(GL_UNPACK_ALIGNMENT,&align);
        if(!id)glGenTextures(1,&id);
        glBindTexture(GL_TEXTURE_2D,id);
        glPixelStorei(GL_UNPACK_ROW_LENGTH,0);
        glPixelStorei(GL_UNPACK_ALIGNMENT,1);
        glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_NEAREST);
        glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_NEAREST);
        glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA8,w,h,0,GL_RGBA,GL_UNSIGNED_BYTE,data.data());
        glPixelStorei(GL_UNPACK_ROW_LENGTH,row);
        glPixelStorei(GL_UNPACK_ALIGNMENT,align);
        glBindTexture(GL_TEXTURE_2D,old);
        stale=false;
    }
    void draw(int i,V a,V b,int alpha=255){
        float x=float(i%cols),y=float(i/cols);
        GetWindowDrawList()->AddImage(ImTextureID(id),a,b,{x/cols,y/cols},
                                      {(x+1)/cols,(y+1)/cols},IM_COL32(255,255,255,alpha));
    }
};

enum Tool{Pencil,Line,Fill,Pick,Erase};
struct Editor {
    Sprite sprite;
    Atlas atlas;
    int index=0,serial=-1,frame=0,color=4,tool=Pencil;
    int zoom=0,lastDraw=-1,mode=0;
    V pan={};
    bool onion=false,grid=true,playing=false,stroke=false,dirty=false;
    int x=0,y=0;
    char brush='.';
    std::string file;
    char name[401]={};
    Frame original;
    double next=0;
    void fit(){pan=V();zoom=0;}
    void select(int i){
        index=i;frame=0;serial=-1;stroke=false;
        playing=false;fit();
    }
    void load(Json *item,int revision){
        if(serial==revision)return;
        sprite=readSprite(item);
        serial=revision;stroke=false;dirty=false;atlas.stale=true;
        frame=std::clamp(frame,0,sprite.length()-1);
        color=std::clamp(color,0,int(sprite.colors.size())-1);
        snprintf(name,sizeof name,"%s",sprite.name.c_str());
    }
    void save(){submit(sprite,index);serial=-1;}
};
static Editor ed;
static char rows[32*128*164+1024]={};
static bool focus=false;

static void create(bool paste,Json *items,int index){
    static int width=24,height=24;
    static char name[401]="";
    static Sprite parsed;
    static std::string problem;
    bool initial=focus;
    if(initial){
        if(paste){rows[0]=0;problem="Paste at least one row.";parsed={};}
        else name[0]=0;
    }
    int existing=-1;
    for(int i=0;i<index;i++)
        if(eq(str(at(items,i),"name"),paste?parsed.name.c_str():name))existing=i;
    BeginDisabled(paste?!problem.empty():(!*name || existing>=0));
    bool add=Button(paste && existing>=0?"Replace":"Add sprite",{108,0});
    EndDisabled();SameLine();
    if(Button("Cancel")){ed.mode=0;ed.serial=-1;return;}
    SameLine();
    if(paste){
        TextColored(muted,"Blank line between frames    /    . transparent    /    0-9 and A-Z palette");
        BeginChild("##paste",{GetContentRegionAvail().x*.69f,0});
        if(initial)SetKeyboardFocusHere();
        if(InputTextMultiline("##rows",rows,sizeof rows,{-1,-1})){
            parsed=Sprite{};
            parsed.name="Sprite "+std::to_string(index+1);
            problem=parse(rows,parsed);
            ed.atlas.stale=true;
        }
        EndChild();SameLine();
        BeginChild("##preview");
        heading("PASTE ROWS");
        TextWrapped("Optional first lines set name, speed and palette. Without them you get the starter colors.");
        TextColored(mint,"@Firefly\n!8\n#172031 #FFCF56\n\n.0.\n010\n.0.");
        Separator();
        if(problem.empty()){
            if(existing>=0)TextColored(C(1,.77,.46,1),"Same name. Replace existing sprite.");
            TextColored(mint,"%d x %d    /    %d frames",parsed.w(),parsed.h(),parsed.length());
            TextWrapped("%s",parsed.name.c_str());
            ed.atlas.update(parsed);
            V a=GetCursorScreenPos();
            float k=std::min(GetContentRegionAvail().x/parsed.w(),GetContentRegionAvail().y/parsed.h());
            if(k>0)ed.atlas.draw(0,a,{a.x+k*parsed.w(),a.y+k*parsed.h()});
        }else TextWrapped("%s",problem.c_str());
        EndChild();
    }else{
        TextColored(muted,"Create a transparent frame. Add colors and frames as you draw.");
        if(initial)SetKeyboardFocusHere();
        SetNextItemWidth(263);InputTextWithHint("##name","Sprite name",name,sizeof name);
        if(existing>=0)TextColored(C(1,.77,.46,1),"Choose a unique name.");
        SetNextItemWidth(263);SliderInt("Width",&width,1,maxW,"%d px",ImGuiSliderFlags_AlwaysClamp);
        SetNextItemWidth(263);SliderInt("Height",&height,1,maxH,"%d px",ImGuiSliderFlags_AlwaysClamp);
        TextDisabled("Ctrl-click either slider to type a number.");
    }
    focus=false;
    if(add){
        if(paste){
            if(!problem.empty())return;
            if(existing>=0)index=existing;
            submit(parsed,index);
        }
        else{
            if(!*name)return;
            Sprite s;
            s.name=name;s.colors=starter();
            s.frames.emplace_back(height,std::string(width,'.'));
            submit(s,index);
        }
        ed.mode=0;ed.select(index);
    }
}

static void putPixel(int x,int y,char ch){
    auto &value=ed.sprite.frames[ed.frame][y][x];
    if(value!=ch){value=ch;ed.atlas.stale=ed.dirty=true;}
}
static void line(int ax,int ay,int bx,int by){
    int dx=abs(bx-ax),sx=ax<bx?1:-1,dy=-abs(by-ay),sy=ay<by?1:-1,err=dx+dy;
    for(;;){
        putPixel(ax,ay,ed.brush);
        if(ax==bx && ay==by)break;
        int e=2*err;
        if(e>=dy){err+=dy;ax+=sx;}
        if(e<=dx){err+=dx;ay+=sy;}
    }
}
static void fill(int x,int y){
    auto &s=ed.sprite;
    auto &frame=s.frames[ed.frame];
    char prev=frame[y][x];
    if(prev==ed.brush)return;
    std::vector<int> stack;
    auto visit=[&](int xx,int yy){
        if(xx>=0 && yy>=0 && xx<s.w() && yy<s.h() && frame[yy][xx]==prev){
            putPixel(xx,yy,ed.brush);
            stack.push_back(yy*s.w()+xx);
        }
    };
    visit(x,y);
    while(!stack.empty()){
        int p=stack.back();stack.pop_back();
        x=p%s.w();y=p/s.w();
        visit(x-1,y);visit(x+1,y);visit(x,y-1);visit(x,y+1);
    }
}
static void paint(int x,int y,bool inside){
    auto &frame=ed.sprite.frames[ed.frame];
    if(inside && (IsItemClicked() || IsItemClicked(ImGuiMouseButton_Right))){
        ed.playing=false;
        bool erase=IsItemClicked(ImGuiMouseButton_Right) || ed.tool==Erase;
        if(!erase && (ed.tool==Pick || GetIO().KeyAlt)){
            int n=indexOf(frame[y][x]);
            if(n>=0){ed.color=n;ed.tool=Pencil;}
            else ed.tool=Erase;
            return;
        }
        ed.brush=erase?'.':letters[ed.color];
        ed.dirty=false;
        if(ed.tool==Fill){
            fill(x,y);
            if(ed.dirty)ed.save();
            return;
        }
        ed.x=x;ed.y=y;ed.stroke=true;
        if(ed.tool==Line)ed.original=frame;
    }
    if(!ed.stroke)return;
    if(IsItemActive()){
        if(ed.tool==Line){frame=ed.original;ed.atlas.stale=true;}
        line(ed.x,ed.y,x,y);
        if(ed.tool!=Line){ed.x=x;ed.y=y;}
    }else{
        ed.stroke=false;
        if(ed.dirty && (ed.tool!=Line || frame!=ed.original))ed.save();
        ed.original.clear();
    }
}
static void canvas(float height){
    auto &s=ed.sprite;
    V p=GetCursorScreenPos(),size(std::max(64.f,GetContentRegionAvail().x),height);
    V q(p.x+size.x,p.y+size.y);
    InvisibleButton("##canvas",size,ImGuiButtonFlags_MouseButtonLeft|
                    ImGuiButtonFlags_MouseButtonRight|ImGuiButtonFlags_MouseButtonMiddle);
    int fit=std::max(1,int(std::min((size.x-12)/s.w(),(size.y-12)/s.h())));
    int z=ed.zoom?ed.zoom:fit;
    auto &io=GetIO();
    if(IsItemHovered()){
        SetItemKeyOwner(ImGuiKey_MouseWheelY);
        if(io.MouseWheel){
            int step=io.MouseWheel>0?1:-1;
            int next=std::clamp(z+step*std::max(1,z/6),1,512);
            ed.pan.x+=(io.MousePos.x-p.x-size.x*.5f-ed.pan.x)*(1.f-float(next)/z);
            ed.pan.y+=(io.MousePos.y-p.y-size.y*.5f-ed.pan.y)*(1.f-float(next)/z);
            z=ed.zoom=next;
        }
    }
    if(IsItemActive() && IsMouseDragging(ImGuiMouseButton_Middle)){
        ed.pan.x+=io.MouseDelta.x;ed.pan.y+=io.MouseDelta.y;
    }
    float dx=std::max(0.f,(z*s.w()-size.x)*.5f+8);
    float dy=std::max(0.f,(z*s.h()-size.y)*.5f+8);
    ed.pan.x=std::clamp(ed.pan.x,-dx,dx);
    ed.pan.y=std::clamp(ed.pan.y,-dy,dy);
    V a(roundf(p.x+(size.x-z*s.w())*.5f+ed.pan.x),
        roundf(p.y+(size.y-z*s.h())*.5f+ed.pan.y));
    V b(a.x+z*s.w(),a.y+z*s.h());
    int x=-1,y=-1;
    if(IsMousePosValid()){
        x=int(std::floor((io.MousePos.x-a.x)/z));
        y=int(std::floor((io.MousePos.y-a.y)/z));
    }
    bool inside=IsItemHovered() && x>=0 && x<s.w() && y>=0 && y<s.h();
    paint(std::clamp(x,0,s.w()-1),std::clamp(y,0,s.h()-1),inside);
    auto d=GetWindowDrawList();
    d->PushClipRect(p,q,true);
    d->AddRectFilled(p,q,IM_COL32(12,16,23,255),5);
    d->PushClipRect(a,b,true);
    d->AddRectFilled(a,b,IM_COL32(49,56,67,255));
    const float tile=std::max(12,z);
    int iy=std::max(0,int((p.y-a.y)/tile));
    int ix=std::max(0,int((p.x-a.x)/tile));
    for(int j=iy;a.y+j*tile<std::min(q.y,b.y);j++)
        for(int i=ix+(j+ix)%2;a.x+i*tile<std::min(q.x,b.x);i+=2)
            d->AddRectFilled({a.x+i*tile,a.y+j*tile},{a.x+(i+1)*tile,a.y+(j+1)*tile},IM_COL32(60,68,81,255));
    ed.atlas.update(s);
    if(ed.onion && !ed.playing && s.length()>1)ed.atlas.draw((ed.frame+s.length()-1)%s.length(),a,b,82);
    ed.atlas.draw(ed.frame,a,b);
    if(ed.grid && z>=6){
        for(int i=1;i<s.w();i++)d->AddLine({a.x+i*z,a.y},{a.x+i*z,b.y},IM_COL32(0,0,0,60));
        for(int i=1;i<s.h();i++)d->AddLine({a.x,a.y+i*z},{b.x,a.y+i*z},IM_COL32(0,0,0,60));
    }
    if(inside){
        V u(a.x+z*x,a.y+z*y),v(u.x+z,u.y+z);
        d->AddRect(u,v,IM_COL32_BLACK,0,0,3);
        d->AddRect(u,v,IM_COL32_WHITE);
    }
    d->PopClipRect();
    d->PopClipRect();
    TextColored(muted,"%d x %d    /    %dx    /    Wheel zoom    /    Middle drag to pan    /    Right erase",s.w(),s.h(),z);
    if(inside){SameLine();TextColored(mint,"  %d, %d",x,y);}
}

static void palette(){
    auto &s=ed.sprite;
    heading("PALETTE");Separator();
    for(int i=0;i<int(s.colors.size());i++){
        PushID(i);
        if(i%6)SameLine();
        auto color=ColorConvertU32ToFloat4(s.colors[i]);
        if(ColorButton("##chip",color,ImGuiColorEditFlags_NoDragDrop|ImGuiColorEditFlags_NoTooltip,{29,29})){
            ed.color=i;
            if(ed.tool==Erase || ed.tool==Pick)ed.tool=Pencil;
        }
        if(IsItemHovered())SetTooltip("%c    %s",letters[i],hex(s.colors[i]).c_str());
        V a=GetItemRectMin(),b=GetItemRectMax();
        auto d=GetWindowDrawList();
        if(ed.color==i)d->AddRect({a.x-2,a.y-2},{b.x+2,b.y+2},GetColorU32(mint),6,0,2);
        char label[]={letters[i],0};
        d->AddText({a.x+10,a.y+6},color.x*.3f+color.y*.6f+color.z*.1f>.54f?IM_COL32_BLACK:IM_COL32_WHITE,label);
        PopID();
    }
    Spacing();
    BeginDisabled(s.colors.size()>=36);
    if(Button("+ Color")){
        ed.color=int(s.colors.size());s.colors.push_back(IM_COL32_WHITE);ed.save();
    }
    EndDisabled();SameLine();TextColored(muted,"%zu / 36",s.colors.size());
    auto color=ColorConvertU32ToFloat4(s.colors[ed.color]);
    TextColored(mint,"Ink %c    %s",letters[ed.color],hex(s.colors[ed.color]).c_str());
    SetNextItemWidth(207);
    if(ColorPicker3("##ink",&color.x,ImGuiColorEditFlags_NoSidePreview|ImGuiColorEditFlags_NoSmallPreview|
                    ImGuiColorEditFlags_DisplayHex)){
        s.colors[ed.color]=ColorConvertFloat4ToU32(color);
        ed.dirty=true;ed.atlas.stale=true;
    }
    if(IsItemDeactivatedAfterEdit() && ed.dirty)ed.save();
}

static void timeline(){
    auto &s=ed.sprite;
    int n=s.length();
    BeginDisabled(n>=maxFrames);
    bool clone=Button("Clone");SameLine();bool blank=Button("Blank");
    EndDisabled();SameLine();
    BeginDisabled(n==1);bool remove=Button("Delete frame");EndDisabled();
    SameLine();TextColored(muted,"Frame %d / %d",ed.frame+1,n);
    if(clone || blank || remove){
        ed.playing=false;
        if(remove){
            s.frames.erase(s.frames.begin()+ed.frame);
            ed.frame=std::min(ed.frame,n-2);
        }else{
            Frame next=clone?s.frames[ed.frame]:Frame(s.h(),std::string(s.w(),'.'));
            s.frames.insert(s.frames.begin()+ed.frame+1,std::move(next));
            ++ed.frame;
        }
        ed.save();
        return;
    }
    BeginChild("##frames",{0,68},0,ImGuiWindowFlags_HorizontalScrollbar);
    for(int i=0;i<n;i++){
        if(i)SameLine();
        PushID(i);
        if(InvisibleButton("##thumb",{60,49})){ed.frame=i;ed.playing=false;}
        auto d=GetWindowDrawList();
        auto a=GetItemRectMin(),b=GetItemRectMax();
        d->AddRectFilled(a,b,GetColorU32(i==ed.frame?active:ink),4);
        float z=std::min(52.f/s.w(),41.f/s.h());
        float x=roundf(a.x+30-z*s.w()/2),y=roundf(a.y+24-z*s.h()/2);
        ed.atlas.draw(i,{x,y},{x+z*s.w(),y+z*s.h()});
        d->AddRect(a,b,GetColorU32(i==ed.frame || IsItemHovered()?mint:stroke),4,0,2);
        if(IsItemHovered())SetTooltip("Frame %d",i+1);
        PopID();
    }
    EndChild();
}

static void render(Json *workshop){
    Json *items=get(workshop,"sprites");
    int n=items?int(count(items)):0;
    if(ed.file!=str(workshop,"file")){
        ed.file=str(workshop,"file");
        ed.select(0);ed.mode=0;
    }
    if(ed.mode){create(ed.mode==2,items,n);return;}
    if(Button("New sprite",{108,0})){ed.mode=1;focus=true;ed.playing=false;}
    SameLine();
    if(Button("Paste rows",{114,0})){ed.mode=2;focus=true;ed.playing=false;ed.serial=-1;}
    if(!n){
        Spacing();heading("SPRITE EDITOR");
        TextWrapped("Draw with indexed colors and animate up to 32 frames. Make a blank sprite or paste a hand-drawn grid.");
        return;
    }
    if(ed.index>=n)ed.select(n-1);
    SameLine();
    SetNextItemWidth(215);
    if(BeginCombo("##sprite",str(at(items,ed.index),"name"))){
        for(int i=0;i<n;i++){
            PushID(i);
            if(Selectable(str(at(items,i),"name"),ed.index==i))ed.select(i);
            PopID();
        }
        EndCombo();
    }
    ed.load(at(items,ed.index),num(workshop,"serial"));
    auto &s=ed.sprite;
    SameLine();
    if(Button("Copy rows"))SetClipboardText(text(s).c_str());
    hint("Copy the full sprite, including palette and animation, to the clipboard");
    SameLine();
    BeginDisabled(s.length()==1);
    if(Button(ed.playing?"Pause":"Play",{70,0})){
        ed.playing=!ed.playing;ed.next=GetTime()+1./s.fps;
    }
    EndDisabled();
    if(s.length()==1)ed.playing=false;
    if(ed.playing && GetTime()>=ed.next){
        ed.next=std::max(ed.next+1./s.fps,GetTime());
        ed.frame=(ed.frame+1)%s.length();
    }
    ed.lastDraw=GetFrameCount();
    SameLine();SetNextItemWidth(147);
    SliderInt("##fps",&s.fps,1,60,"%d fps",ImGuiSliderFlags_AlwaysClamp);
    if(IsItemDeactivatedAfterEdit())ed.save();
    Separator();
    BeginChild("##draw",{std::max(450.f,GetContentRegionAvail().x-240),0},0,ImGuiWindowFlags_NoScrollWithMouse);
    const char *tools[]={"Pencil","Line","Fill","Pick","Erase"};
    for(int i=0;i<5;i++){
        if(i)SameLine();
        if(i==ed.tool)PushStyleColor(ImGuiCol_Button,active);
        bool hit=Button(tools[i]);
        if(i==ed.tool)PopStyleColor();
        if(hit)ed.tool=i;
    }
    SameLine();Checkbox("Grid",&ed.grid);
    SameLine();Checkbox("Onion",&ed.onion);
    hint("Show the previous frame beneath the current one");
    SameLine();if(Button("Fit"))ed.fit();
    canvas(std::max(95.f,GetContentRegionAvail().y-138));
    timeline();
    EndChild();SameLine();
    BeginChild("##inkpane");
    SetNextItemWidth(209);
    InputText("##name",ed.name,sizeof ed.name);
    if(IsItemDeactivatedAfterEdit()){
        if(*ed.name){s.name=ed.name;ed.save();}
        else snprintf(ed.name,sizeof ed.name,"%s",s.name.c_str());
    }
    palette();
    EndChild();
}
} // namespace pixel

static void pixelTab(Json *workshop){
    PushID("pixels");
    pixel::render(workshop);
    PopID();
}
static void freePixel(){
    if(pixel::ed.atlas.id)glDeleteTextures(1,&pixel::ed.atlas.id);
    pixel::ed=pixel::Editor{};
}
extern "C" int studio_pixel_playing(){
    return pixel::ed.playing && GetCurrentContext() && pixel::ed.lastDraw==GetFrameCount();
}
