#ifndef LGE_SPRITEVM_H
#define LGE_SPRITEVM_H
#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>
bool init_lisp(void);
/* Result valid until the next invocation. Inputs are little-endian wire bytes. */
const float *vertices(const uint8_t *packed, const uint8_t *tint,
                      int count, int width, int height, bool dart);
bool plan_reset(int passes);
int plan_slot(int pass, int mesh);
const uint32_t *render_plan(void);
const float *stage_columns(const void *rows, int joints);
const float *vm_floats(int op,int n,int x,int y,size_t minimum);
const uint8_t *vm_octets(int op,int index,size_t length);
const void *vm_rows(int slot,bool floats,size_t *bytes);
const uint32_t *vm_events(void);
#endif
