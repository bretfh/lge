#include "../canvas/canvas.h"
namespace preview {
static int serial=-1;
static std::string owner;
static std::vector<std::vector<uint32_t>> artwork;
static std::vector<CanvasSprite> sprites;
static std::vector<LgeScore> songs;
static CanvasAudio sound{};
static int tick=0,end=0,input=-1,visible=-10;
static bool draft=false,playing=false,ready=false,compare=false,replaying=false;
static int seed=1,referenceTick=-1;
static GLuint tex[3]={};
static uint32_t pixels[CANVAS_W*CANVAS_H];
static void upload(int i){
    if(!tex[i])glGenTextures(1,&tex[i]);
    glBindTexture(GL_TEXTURE_2D,tex[i]);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_NEAREST);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_NEAREST);
    glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA,CANVAS_W,CANVAS_H,0,GL_RGBA,GL_UNSIGNED_BYTE,pixels);
}
static void refresh(Json *doc){
    if(serial==num(doc,"serial") && owner==str(doc,"file"))return;
    serial=num(doc,"serial");owner=str(doc,"file");
    sprites.clear();artwork.clear();songs.clear();
    auto list=get(doc,"sprites");
    for(size_t i=0;i<count(list);i++){
        auto a=pixel::readSprite(at(list,i));
        artwork.emplace_back();
        auto &buf=artwork.back();
        for(auto &frame:a.frames)for(auto &row:frame)for(char ch:row)
            buf.push_back(ch=='.'?0:a.colors[pixel::indexOf(ch)]);
        sprites.push_back({a.w(),a.h(),a.length(),a.fps,buf.data()});
    }
    auto tracks=get(doc,"tracks");
    auto saved=arrangement;
    for(size_t i=0;i<count(tracks);i++){readSong(at(tracks,i));songs.push_back(arrangement);}
    arrangement=saved;
}
static void execute(const char *key,int value=0){
    if(!action){send("canvas",key);number("value",value);}
}
static void edit(const char *kind,int i,Json *obj){
    if(!action){send("workshop",kind,json_object_to_json_string_ext(obj,JSON_C_TO_STRING_PLAIN));number("index",i);}
    json_object_put(obj);
}
}
extern "C" uint64_t studio_canvas_hash(){return canvas_hash(preview::pixels);}
extern "C" void studio_canvas_clear_branch(){preview::compare=false;}
extern "C" int studio_canvas_playing(){return preview::playing;}
extern "C" int studio_canvas_input(){
    using namespace preview;
    if(visible!=GetFrameCount()){playing=false;input=-1;}
    return input;
}
extern "C" void studio_canvas_seed(int n){preview::seed=n;}
extern "C" void studio_canvas_reset(){
    using namespace preview;
    ready=playing=compare=replaying=false;input=-1;tick=end=0;sound={};
}
extern "C" void studio_canvas_frame(const uint8_t *ops,int len,int n,int total,int slot,int audio){
    using namespace preview;
    auto doc=get(model,"workshop");
    if(!doc||!get(doc,"sprites"))return;
    refresh(doc);
    auto cue=canvas_process(pixels,ops,len,sprites.data(),int(sprites.size()));
    upload(slot);
    if(slot==1){compare=true;referenceTick=n;return;}
    tick=n;end=total;ready=true;
    if(replaying && tick>=end){replaying=playing=false;input=-1;}
    if(audio && openSound()){
        canvas_trigger(&sound,cue,int(songs.size()));
        if(SDL_GetAudioStreamQueued(audition)<19200){
            float samples[1600];
            for(float &v:samples)v=canvas_sample(&sound,songs.data(),int(songs.size()));
            SDL_PutAudioStreamData(audition,samples,sizeof samples);
        }
    }
}
static void freeCanvas(){
    studio_canvas_reset();
    glDeleteTextures(3,preview::tex);memset(preview::tex,0,sizeof preview::tex);
    preview::serial=-1;
}
static void effectTab(Json*);
static void stageTab(Json*);
static void gameTab(Json*);
#include "canvas-tools.inc"
