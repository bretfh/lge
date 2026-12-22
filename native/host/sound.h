#pragma once
#include <json-c/json.h>
#include <stdbool.h>
void sound_accept(struct json_object *frame,int port);
void sound_delete(void);
extern int clips_loaded,plays;
extern bool sound_test;
float sound_peak(void);
