// Image references come from trusted Studio hooks. No project file is evaluated here.
#include <SDL3/SDL.h>
#include <GLES3/gl3.h>
#include <sys/stat.h>
#include <array>
#include <memory>
#include <unordered_map>
#include <vector>

namespace art {
struct Texture {
    GLuint id=0;
    int w=0,h=0,seen=-1,filter=0;
    std::string error;
    std::vector<ImU32> pigments;
    void release(){
        if(id)glDeleteTextures(1,&id);
        id=0;
    }
};
struct Board {
    int selected=0,pinned=-1,background=0,lastDraw=-1;
    bool playing=true,moving=false,linear=false,reload=false,whole=false;
    float zoom=0,speed=1;
    double phase=0;
    V pan={};
    std::string selection,pin;
    std::unordered_map<std::string,Texture> textures;
    void clear(){
        for(auto &pair:textures)pair.second.release();
        textures.clear();
    }
    void fit(){zoom=0;pan=V();}
};
static Board board;

static bool array(Json *x){return json_object_is_type(x,json_type_array);}
static const char *name(Json *item){return *str(item,"name")?str(item,"name"):"Untitled";}
static int integer(Json *item,const char *key,int fallback){
    return get(item,key)?num(item,key):fallback;
}
static std::string identity(Json *item){
    return std::string(str(item,"path"))+"\n"+name(item)+"\n"+std::to_string(num(item,"start"));
}

// Estimate a fallback palette from occupied pixels in a bounded sample.
// Keep exact colors, grouping nearby shades to avoid repeated swatches.
static void sample(Texture &tex,const Uint8 *rgba){
    struct Bin {int hits=0;ImU32 color=0;};
    std::array<Bin,512> bins{};
    for(int i=0;i<tex.w*tex.h;i+=1+tex.w*tex.h/32768){
        auto p=rgba+4*i;
        if(p[3]<128)continue;
        auto &bin=bins[((p[0]>>5)<<6)|((p[1]>>5)<<3)|(p[2]>>5)];
        ++bin.hits;
        bin.color=IM_COL32(p[0],p[1],p[2],255);
    }
    std::partial_sort(bins.begin(),bins.begin()+12,bins.end(),[](auto a,auto b){return a.hits>b.hits;});
    for(int i=0;i<12 && bins[i].hits;i++)tex.pigments.push_back(bins[i].color);
}

static void load(Texture &tex,Json *item){
    auto path=str(item,"path");
    if(path[0]!='/'){tex.error="Supply an absolute artwork path.";return;}
    struct stat info={};
    if(stat(path,&info) || !S_ISREG(info.st_mode)){tex.error="File missing or unreadable.";return;}
    if(info.st_size<1 || info.st_size>96*1024*1024){tex.error="Empty file or over 96 MiB.";return;}
    auto valid=[](int w,int h){return w>0 && h>0 && w<=4096 && h<=4096;};
    using Surface=std::unique_ptr<SDL_Surface,decltype(&SDL_DestroySurface)>;
    Surface image(nullptr,SDL_DestroySurface);
    std::vector<Uint8> bytes;
    const Uint8 *rgba=nullptr;
    const char *extension=strrchr(path,'.');
    if(extension && SDL_strcasecmp(extension,".rgba")==0){
        int w=num(item,"width"),h=num(item,"height");
        if(!w && !h)w=h=int(std::sqrt(info.st_size/4.0));
        if(!valid(w,h) || 4*w*h!=info.st_size){tex.error="Set width and height of the full RGBA sheet.";return;}
        bytes.resize(size_t(info.st_size));
        SDL_IOStream *io=SDL_IOFromFile(path,"rb");
        if(!io){tex.error=SDL_GetError();return;}
        size_t n=SDL_ReadIO(io,bytes.data(),bytes.size());
        SDL_CloseIO(io);
        if(n!=bytes.size()){tex.error="Incomplete RGBA data.";return;}
        tex.w=w;tex.h=h;rgba=bytes.data();
    }else{
#if SDL_VERSION_ATLEAST(3,4,0)
        image.reset(SDL_LoadSurface(path));
#else
        image.reset(SDL_LoadBMP(path));
#endif
        if(!image){tex.error=SDL_GetError();return;}
        if(!valid(image->w,image->h)){tex.error="Maximum preview size is 4096 by 4096.";return;}
        if(image->format!=SDL_PIXELFORMAT_RGBA32)
            image.reset(SDL_ConvertSurface(image.get(),SDL_PIXELFORMAT_RGBA32));
        if(!image){tex.error=SDL_GetError();return;}
        if(image->pitch!=image->w*4){tex.error="Unexpected image stride.";return;}
        tex.w=image->w;tex.h=image->h;rgba=static_cast<const Uint8*>(image->pixels);
    }
    sample(tex,rgba);
    GLint old=0,alignment=0,row=0;
    glGetIntegerv(GL_TEXTURE_BINDING_2D,&old);
    glGetIntegerv(GL_UNPACK_ALIGNMENT,&alignment);
    glGetIntegerv(GL_UNPACK_ROW_LENGTH,&row);
    glGenTextures(1,&tex.id);
    glBindTexture(GL_TEXTURE_2D,tex.id);
    glPixelStorei(GL_UNPACK_ALIGNMENT,1);glPixelStorei(GL_UNPACK_ROW_LENGTH,0);
    glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA8,tex.w,tex.h,0,GL_RGBA,GL_UNSIGNED_BYTE,rgba);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_S,GL_CLAMP_TO_EDGE);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_T,GL_CLAMP_TO_EDGE);
    glPixelStorei(GL_UNPACK_ALIGNMENT,alignment);glPixelStorei(GL_UNPACK_ROW_LENGTH,row);
    glBindTexture(GL_TEXTURE_2D,old);
    if(glGetError()!=GL_NO_ERROR){tex.release();tex.error="GPU texture upload failed.";}
}
static Texture &texture(Json *item){
    auto key=std::string(str(item,"path"))+"\n"+std::to_string(num(item,"width"))+
             "x"+std::to_string(num(item,"height"));
    auto &tex=board.textures[key];
    if(tex.seen<0)load(tex,item);
    tex.seen=GetFrameCount();
    GLint f=board.linear?GL_LINEAR:GL_NEAREST;
    if(tex.id && tex.filter!=f){
        GLint old=0;glGetIntegerv(GL_TEXTURE_BINDING_2D,&old);
        glBindTexture(GL_TEXTURE_2D,tex.id);
        glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,f);
        glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,f);
        glBindTexture(GL_TEXTURE_2D,old);tex.filter=f;
    }
    return tex;
}
struct Clip {
    Texture &tex;
    int frames=1,start=0,columns=1,rows=1,w=0,h=0;
    float fps=8;
    std::string error;
    explicit Clip(Json *item):tex(texture(item)){
        if(!tex.id){error=tex.error;return;}
        int n=integer(item,"frames",1),first=num(item,"start");
        int cols=integer(item,"columns",n);
        if(n<1 || n>65536 || first<0 || first>16777216 || cols<1 || cols>tex.w){
            error="Check frame count, first frame and columns.";return;
        }
        int lines=integer(item,"rows",(first+n+cols-1)/cols);
        if(lines<1 || lines>tex.h || first+n>cols*lines || tex.w%cols || tex.h%lines){
            error="Frame grid must evenly divide the source image and contain every frame.";return;
        }
        start=first;frames=n;columns=cols;rows=lines;w=tex.w/cols;h=tex.h/lines;
        if(get(item,"fps"))fps=std::clamp(float(json_object_get_double(get(item,"fps"))),.1f,120.f);
    }
    void draw(V org,V area,double phase,bool full,bool thumb=false)const{
        if(!error.empty())return;
        const int cw=full?tex.w:w,ch=full?tex.h:h;
        int cell=full?0:start+std::clamp(int(phase*frames),0,frames-1);
        float u=(cell%columns)*cw,v=(cell/columns)*ch;
        float inset=board.linear&&!full?.5f:0;
        V uv0((u+inset)/tex.w,(v+inset)/tex.h),uv1((u+cw-inset)/tex.w,(v+ch-inset)/tex.h);
        float scale=std::min(area.x/cw,area.y/ch);
        if(!thumb && board.zoom>0)scale=board.zoom;
        else if(!thumb && !board.linear && scale>=1)scale=std::floor(scale);
        V a(::round(org.x+(area.x-cw*scale)*.5f),::round(org.y+(area.y-ch*scale)*.5f));
        if(!thumb){
            a.x+=std::clamp(board.pan.x,-std::max(0.f,cw*scale-area.x)*.5f,std::max(0.f,cw*scale-area.x)*.5f);
            a.y+=std::clamp(board.pan.y,-std::max(0.f,ch*scale-area.y)*.5f,std::max(0.f,ch*scale-area.y)*.5f);
        }
        GetWindowDrawList()->AddImage(ImTextureID(tex.id),a,{a.x+cw*scale,a.y+ch*scale},uv0,uv1);
    }
};

static Json *itemAt(Json *items,int i){
    if(i<0 || size_t(i)>=count(items))return nullptr;
    Json *x=at(items,i);
    return json_object_is_type(x,json_type_object)?x:nullptr;
}
static void choose(int index,Json *item){
    board.selected=index;board.selection=identity(item);
    board.fit();board.phase=0;board.whole=false;
}
static void library(Json *items){
    BeginChild("##references",{196,0});
    AlignTextToFramePadding();
    TextColored(muted,"ART  /  %zu",count(items));
    SameLine(116);
    if(Button("Reload"))board.reload=true;
    hint("Read the image files again");
    Separator();
    BeginChild("##images");
    ImGuiListClipper list;
    list.Begin(int(count(items)),48+GetStyle().ItemSpacing.y);
    while(list.Step()){
        for(int i=list.DisplayStart;i<list.DisplayEnd;i++){
            auto item=itemAt(items,i);
            Clip clip(item);
            PushID(i);
            V p=GetCursorScreenPos();
            if(Selectable("##ref",board.selected==i,0,{0,48}))choose(i,item);
            hint(str(item,"path"));
            auto d=GetWindowDrawList();
            d->AddRectFilled({p.x+3,p.y+3},{p.x+45,p.y+45},IM_COL32(14,17,24,255),4);
            clip.draw({p.x+4,p.y+4},{40,40},0,false,true);
            char subtitle[64];
            if(!clip.error.empty())SDL_snprintf(subtitle,sizeof subtitle,"Check source");
            else if(clip.frames>1)SDL_snprintf(subtitle,sizeof subtitle,"%d frames",clip.frames);
            else SDL_snprintf(subtitle,sizeof subtitle,"%d x %d",clip.w,clip.h);
            d->AddText({p.x+54,p.y+6},GetColorU32(ImGuiCol_Text),name(item));
            d->AddText({p.x+54,p.y+26},GetColorU32(i==board.pinned?mint:muted),
                       i==board.pinned?"Reference A":subtitle);
            PopID();
        }
    }
    EndChild();
    EndChild();
}

static void toolbar(const Clip &clip){
    if(Button("Fit"))board.fit();
    hint("Double-click the preview to fit");
    SameLine();
    if(Button("1:1")){board.fit();board.zoom=1;}
    hint("One screen pixel per source pixel");
    SameLine();
    int mode=board.linear?1:0;
    SetNextItemWidth(98);
    if(Combo("##filter",&mode,"Pixel\0Linear\0"))board.linear=mode==1;
    SameLine();
    SetNextItemWidth(108);
    Combo("##matte",&board.background,"Checks\0Light\0Dark\0");
    SameLine();
    BeginDisabled(clip.columns*clip.rows<=1);
    if(Checkbox("Sheet",&board.whole))board.fit();
    EndDisabled();
    SameLine();
    if(Button(board.pinned<0?"Pin A":"Unpin A")){
        if(board.pinned<0){board.pinned=board.selected;board.pin=board.selection;}
        else {board.pinned=-1;board.pin.clear();}
        board.fit();
    }
    hint("Pin this image as A, then select a second image to compare");
    SameLine();
    if(board.zoom>0)TextColored(mint,"%.0f%%",100*board.zoom);
    else TextColored(muted,"Auto");
}

static void canvas(const char *letter,Json *item,const Clip &clip,V size){
    auto d=GetWindowDrawList();
    V top=GetCursorScreenPos(),p(top.x,top.y+27),end(top.x+size.x,top.y+size.y);
    const bool full=board.whole;
    int w=full?clip.tex.w:clip.w,h=full?clip.tex.h:clip.h;
    InvisibleButton(letter,size);
    bool hovering=IsItemHovered();
    if(hovering && clip.error.empty()){
        SetItemKeyOwner(ImGuiKey_MouseWheelY);
        if(IsMouseDoubleClicked(ImGuiMouseButton_Left))board.fit();
        if(GetIO().MouseWheel){
            float z=board.zoom;
            if(z<=0){
                z=std::min((size.x-8)/w,(size.y-35)/h);
                if(!board.linear && z>=1)z=std::floor(z);
            }
            board.zoom=std::clamp(z*std::pow(1.25f,GetIO().MouseWheel),.03f,64.f);
        }
    }
    if(IsItemActive() && IsMouseDragging(ImGuiMouseButton_Left)){
        board.pan.x+=GetIO().MouseDelta.x;board.pan.y+=GetIO().MouseDelta.y;
        SetMouseCursor(ImGuiMouseCursor_ResizeAll);
    }
    d->AddRectFilled(top,end,IM_COL32(11,15,21,255),5);
    d->AddText({top.x+9,top.y+6},GetColorU32(mint),letter);
    char dims[64];
    SDL_snprintf(dims,sizeof dims,"%d x %d",w,h);
    float rightEdge=end.x-10-CalcTextSize(dims).x;
    if(clip.error.empty())d->AddText({rightEdge,top.y+6},GetColorU32(muted),dims);
    d->PushClipRect(top,{rightEdge-6,p.y},true);
    d->AddText({top.x+31,top.y+6},GetColorU32(ImGuiCol_Text),name(item));
    d->PopClipRect();
    d->PushClipRect(p,end,true);
    if(clip.error.empty()){
        if(board.background==1)d->AddRectFilled(p,end,IM_COL32(230,229,221,255));
        else if(!board.background){
            d->AddRectFilled(p,end,IM_COL32(41,48,58,255));
            for(int y=0;p.y+y*16<end.y;y++){
                for(float x=p.x+16*(y%2);x<end.x;x+=32)
                    d->AddRectFilled({x,p.y+y*16},{x+16,p.y+y*16+16},IM_COL32(53,62,74,255));
            }
        }
        clip.draw({p.x+4,p.y+4},{size.x-8,size.y-35},board.phase,full);
    }else{
        d->AddText(nullptr,0,{p.x+14,p.y+18},IM_COL32(255,168,127,255),
                   clip.error.c_str(),nullptr,size.x-28);
    }
    d->PopClipRect();
    d->AddRect(top,end,GetColorU32(hovering?mint:stroke),5);
}
static void playback(const Clip &clip){
    if(clip.frames<2 || board.whole){
        TextColored(muted,"Scroll to zoom    /    Drag to pan    /    Double-click to fit");
        return;
    }
    if(Button(board.playing?"Pause":"Play",{68,0}))board.playing=!board.playing;
    int frame=1+int(board.phase*clip.frames);
    SameLine();
    bool change=false;
    if(Button("<")){frame=frame==1?clip.frames:frame-1;change=true;}
    SameLine();
    if(Button(">")){frame=frame==clip.frames?1:frame+1;change=true;}
    SameLine();
    char fmt[40];
    SDL_snprintf(fmt,sizeof fmt,"%%d / %d",clip.frames);
    SetNextItemWidth(std::max(88.f,GetContentRegionAvail().x-214));
    if(SliderInt("##Frame",&frame,1,clip.frames,fmt,ImGuiSliderFlags_AlwaysClamp))change=true;
    if(change){
        board.playing=false;
        board.phase=(frame-.5)/clip.frames;
    }
    SameLine();SetNextItemWidth(98);
    SliderFloat("##Speed",&board.speed,.25f,3.f,"%.2fx",ImGuiSliderFlags_AlwaysClamp);
    SameLine();TextColored(muted,"%.1f fps",board.speed*clip.fps);
}

// A declared palette is authoritative. A sample is labeled distinctly.
static bool swatch(Json *entry,ImU32 &out){
    const char *s=json_object_get_string(entry);
    if(!s || *s!='#' || strlen(s)!=7 || strspn(s+1,"0123456789ABCDEFabcdef")!=6)return false;
    unsigned long rgb=SDL_strtoul(s+1,nullptr,16);
    out=IM_COL32(rgb>>16,(rgb>>8)&255,rgb&255,255);
    return true;
}
static void details(Json *item,const Clip &clip){
    BeginChild("##direction");
    Json *colors=get(item,"palette");
    bool specified=array(colors) && count(colors)>0;
    size_t n=specified?count(colors):clip.tex.pigments.size();
    heading(specified?"PALETTE":"SAMPLED");
    if(!n){SameLine();TextDisabled("No opaque colors");}
    for(size_t i=0;i<n;i++){
        ImU32 color;
        if(specified){if(!swatch(at(colors,i),color))continue;}
        else color=clip.tex.pigments[i];
        if(GetItemRectMax().x-GetWindowPos().x+34<GetWindowWidth())SameLine();
        char hex[12];
        SDL_snprintf(hex,sizeof hex,"#%02X%02X%02X",(color>>IM_COL32_R_SHIFT)&255,
                     (color>>IM_COL32_G_SHIFT)&255,(color>>IM_COL32_B_SHIFT)&255);
        PushID(int(i));
        if(ColorButton("##sample",ColorConvertU32ToFloat4(color),
                       ImGuiColorEditFlags_NoTooltip|ImGuiColorEditFlags_NoDragDrop,{22,22}))
            SetClipboardText(hex);
        if(IsItemHovered())SetTooltip("%s   Click to copy",hex);
        PopID();
    }
    if(*str(item,"note"))TextWrapped("%s",str(item,"note"));
    if(SmallButton("Copy path"))SetClipboardText(str(item,"path"));
    SameLine();TextDisabled("%s",str(item,"path"));
    hint(str(item,"path"));
    EndChild();
}

static void render(Json *items){
    board.moving=false;
    if(!array(items) || !count(items)){
        board.clear();board=Board{};
        heading("ART DIRECTION");
        TextWrapped("Add a PNG, BMP or RGBA image to the project art list to preview it here.");
        return;
    }
    int frame=GetFrameCount();
    // Never discard textures from a draw list still awaiting submission.
    if(board.reload){board.clear();board.reload=false;}
    for(auto i=board.textures.begin();i!=board.textures.end();){
        if(i->second.seen<frame-1){i->second.release();i=board.textures.erase(i);}
        else ++i;
    }
    if(!itemAt(items,board.pinned) || identity(itemAt(items,board.pinned))!=board.pin)board.pinned=-1;
    if(size_t(board.selected)>=count(items))board.selected=0;
    if(board.selection!=identity(itemAt(items,board.selected)))
        choose(board.selected,itemAt(items,board.selected));
    library(items);
    SameLine();
    BeginChild("##inspection",{},0,ImGuiWindowFlags_NoScrollWithMouse);
    Json *item=itemAt(items,board.selected);
    Clip clip(item);
    toolbar(clip);
    float height=std::max(138.f,GetContentRegionAvail().y-140.f);
    Json *pin=board.selected==board.pinned?nullptr:itemAt(items,board.pinned);
    // Both views use the same normalized time so different length cycles stay in step.
    Clip reference(pin?pin:item);
    const auto &master=clip.frames>1?clip:reference;
    board.moving=board.playing && !board.whole && master.frames>1;
    if(board.moving && frame==board.lastDraw+1)
        board.phase=std::fmod(board.phase+GetIO().DeltaTime*master.fps*board.speed/master.frames,1.);
    board.lastDraw=frame;
    if(pin){
        canvas("A",pin,reference,{(GetContentRegionAvail().x-GetStyle().ItemSpacing.x)/2,height});
        SameLine();
    }
    canvas(pin?"B":"A",item,clip,{GetContentRegionAvail().x,height});
    playback(master);
    Separator();
    details(item,clip);
    EndChild();
}
} // namespace art

static void studioArt(Json *items){art::render(items);}
static void freeStudioArt(){art::board.clear();art::board=art::Board{};}
extern "C" int studio_art_playing(){
    return art::board.moving && GetCurrentContext() && art::board.lastDraw==GetFrameCount();
}
