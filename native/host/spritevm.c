#include "spritevm.h"
#include "miser.h"
#include <string.h>

static struct thread owner;

bool init_lisp(void) {
    static char name[]="/proc/self/exe";
    static char *args[]={name,NULL};
    if (os_check_platform()) return false;
    vm_init();
    vm.argc=vm.first_argument=1;
    vm.argv=args;
    long file=os_open(name,MISER_OPEN_INPUT);
    if (file<0) return false;
    int64_t end=os_file_size(file);
#ifdef LGE_CANVAS_TEMPLATE
    extern uint64_t canvas_image_start;
    int bad=end<=0 || canvas_image_start>=(uint64_t)end || image_load(file,name,canvas_image_start);
#else
    int bad=end<IMAGE_BYTES || image_load(file,name,end-IMAGE_BYTES);
#endif
    os_close(file);
    if (bad || thread_init(&owner,16UL<<20)) return false;
    if (vm_call(&owner,vm.roots[MISER_ROOT_INITIAL_FUNCTION],0,NULL)!=VM_RETURNED)
        return false;
    // Store the returned Lisp entry point in a traced root so it can move.
    vm.roots[MISER_ROOT_INITIAL_FUNCTION]=owner.acc;
    return true;
}

static void *invoke(int op,int n,int w,int h,unsigned tag,size_t size) {
    value a[]={make_fixnum(op),make_fixnum(n),make_fixnum(w),make_fixnum(h)};
    if (vm_call(&owner,vm.roots[MISER_ROOT_INITIAL_FUNCTION],4,a)!=VM_RETURNED)
        return NULL;
    value v=owner.acc;
    if (!is_type(v,tag) || header_info(word_load(obj(v)))<size) return NULL;
    return obj(v)+1;
}

const float *vertices(const uint8_t *packed,const uint8_t *tint,
                      int n,int w,int h,bool dart) {
    // Never retain a pointer across a VM allocation. One upload per array,
    // one call to the original Lisp %expand regardless of body count.
    void *p=invoke(0,n,w,h,MISER_WIDETAG_U16_VECTOR,4u*n);
    if (!p) return NULL;
    memcpy(p,packed,8u*n);
    p=invoke(1,n,w,h,MISER_WIDETAG_U32_VECTOR,n);
    if (!p) return NULL;
    memcpy(p,tint,4u*n);
    return invoke(dart?3:2,n,w,h,MISER_WIDETAG_SINGLE_FLOAT_VECTOR,(dart?15u:30u)*n);
}

// The packaged player reserves operations 0..13 for game and input calls.
#ifdef LGE_OFFLINE_GRAPH
#define PLAN_BASE 14
#else
#define PLAN_BASE 4
#endif
bool plan_reset(int passes) {
    return passes>0 && passes<=64 && invoke(PLAN_BASE+0,passes,0,0,MISER_WIDETAG_U32_VECTOR,1);
}
int plan_slot(int pass,int mesh) {
    uint32_t *reply=invoke(PLAN_BASE+1,pass,mesh,0,MISER_WIDETAG_U32_VECTOR,1);
    return reply && *reply<256 ? (int)*reply : -1;
}
const uint32_t *render_plan(void) {
    return invoke(PLAN_BASE+2,0,0,0,MISER_WIDETAG_U32_VECTOR,321);
}

const float *stage_columns(const void *rows,int joints) {
    void *p=invoke(7,joints,0,0,MISER_WIDETAG_SINGLE_FLOAT_VECTOR,12u*joints);
    if(!p)return NULL;
    memcpy(p,rows,12u*joints*sizeof(float));
    return invoke(8,joints,0,0,MISER_WIDETAG_SINGLE_FLOAT_VECTOR,16u*joints);
}

const float *vm_floats(int op,int n,int x,int y,size_t minimum){
    return invoke(op,n,x,y,MISER_WIDETAG_SINGLE_FLOAT_VECTOR,minimum);
}

const uint8_t *vm_octets(int op,int index,size_t length){
    return invoke(op,index,0,0,MISER_WIDETAG_U8_VECTOR,length);
}

const void *vm_rows(int slot,bool floats,size_t *bytes){
    unsigned tag=floats?MISER_WIDETAG_SINGLE_FLOAT_VECTOR:MISER_WIDETAG_U8_VECTOR;
    void *p=invoke(11,slot,0,0,tag,0);
    if(p)*bytes=header_info(word_load(obj(owner.acc)))*(floats?sizeof(float):1);
    return p;
}
const uint32_t *vm_events(void){
    uint32_t *p=invoke(17,0,0,0,MISER_WIDETAG_U32_VECTOR,1);
    if(!p || *p>64 || header_info(word_load(obj(owner.acc)))!=1+2*(*p))return NULL;
    return p;
}
