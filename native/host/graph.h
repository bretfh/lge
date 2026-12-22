#pragma once
#include <stdbool.h>
#include <stdint.h>
#include <json-c/json.h>
uint32_t shader(uint32_t type,const char *source);
bool graph_accept(struct json_object *frame,int port,bool stage);
bool graph_ready(void);
bool graph_draw(int x,int y,int width,int height);
bool graph_draw_at(int x,int y,int width,int height,float seconds);
const char *graph_action(const char *code);
void graph_delete(void);
extern int array_layers,pose_uploads;
extern int canvas_w, canvas_h, view_changes, world_count, pass_count, shader_sets;

#ifdef LGE_OFFLINE_GRAPH
const uint8_t *embedded_asset(const char *path,size_t *length);
bool graph_palette(const char *name,int n,const float *pixels,bool affine);
bool graph_rows(const char *pass,const char *mesh,const void *data,size_t size);
bool graph_view(const float *matrices);
#endif
