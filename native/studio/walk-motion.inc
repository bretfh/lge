// Project-supplied controls and posed line segments in metres. The project
// owns the rig, edits and persistence. No paths or commands cross this API.
namespace motion {
struct Dial { std::string label; float value,lo,hi; };
struct Segment { float x,y,z,u,v,w; int side; };
static std::vector<Dial> controls;
static std::vector<Segment> pose;
static std::string clip,detail;
static bool open=false,sideView=false;
static int action=0;
static void reset(){
    controls.clear();pose.clear();clip.clear();detail.clear();
    action=0;open=sideView=false;
}
static void panel(float width){
    BeginChild("Walk motion",{width,0},true);
    TextColored(mint,"MOTION");SameLine();TextUnformatted(clip.c_str());
    float span=GetContentRegionAvail().x;
    auto p=GetCursorScreenPos();
    float h=std::clamp(GetContentRegionAvail().y-94-GetFrameHeightWithSpacing()*float(controls.size()),120.f,250.f);
    InvisibleButton("Pose view",{span,h});
    if(IsItemClicked())sideView=!sideView;
    auto draw=GetWindowDrawList();
    draw->PushClipRect(p,{p.x+span,p.y+h},true);
    draw->AddRectFilled(p,{p.x+span,p.y+h},IM_COL32(12,21,29,255),4);
    auto project=[&](float x,float y,float z){
        float scale=(h-20)/2.f;
        return V{p.x+span*.5f+scale*(sideView?-z:.88f*x-.47f*z),
                 p.y+h-12-scale*y};
    };
    for(int i=0;i<=4;i++){
        auto q=project(0,i*.5f,0);
        draw->AddLine({p.x,q.y},{p.x+span,q.y},IM_COL32(49,66,78,200));
    }
    for(auto &s:pose){
        V a=project(s.x,s.y,s.z),b=project(s.u,s.v,s.w);
        ImU32 color=s.side<0?IM_COL32(105,228,201,255):s.side>0?IM_COL32(255,187,115,255):IM_COL32(213,225,238,255);
        draw->AddLine(a,b,color,3.6f);draw->AddCircleFilled(b,3,color);
    }
    draw->AddText({p.x+6,p.y+4},IM_COL32(153,177,189,255),sideView?"Side":"Rear 3/4");
    draw->PopClipRect();
    if(IsItemHovered())SetTooltip("Click to change the rig view");
    TextUnformatted(detail.c_str());
    for(auto &c:controls){
        SetNextItemWidth(span*.51f);
        SliderFloat(c.label.c_str(),&c.value,c.lo,c.hi,"%.2f",ImGuiSliderFlags_AlwaysClamp);
    }
    if(Button("Reset"))action=1;
    SameLine();if(Button("Compare"))action=2;
    SameLine();if(Button("Export"))action=3;
    EndChild();
}
}
extern "C" int studio_motion_begin(const char *clip,const char *detail,int n){
    motion::clip=clip;motion::detail=detail;motion::pose.clear();
    int result=motion::action;motion::action=0;
    motion::controls.resize(n);
    return result;
}
extern "C" float studio_motion_control(int i,const char *label,float value,float lo,float hi,int refresh){
    auto &c=motion::controls.at(i);
    if(refresh||c.label!=label)c={label,value,lo,hi};
    if(c.value!=c.value)c.value=value;
    return c.value=std::clamp(c.value,lo,hi);
}
extern "C" void studio_motion_line(float x,float y,float z,float u,float v,float w,int side){
    motion::pose.push_back({x,y,z,u,v,w,side});
}
extern "C" int studio_motion_open(){return motion::open;}
