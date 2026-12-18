// Only the small inline rows, meshes and font use base64. The large array
// texture is already an octet vector in the game image.
#pragma once
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
static inline void release_bytes(uint8_t **p){free(*p);}
#define scoped_bytes __attribute__((cleanup(release_bytes))) uint8_t *
static uint8_t *decode_bytes(const char *s,size_t *size){
    static const char alphabet[]="ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    size_t len=strlen(s);
    *size=0;
    if(!len || len%4)return NULL;
    size_t end=len-(s[len-1]=='=')-(s[len-2]=='=');
    uint8_t *out=malloc(len/4*3);
    if(!out)return NULL;
    unsigned bits=0,word=0;
    size_t n=0;
    for(size_t i=0;i<end;i++){
        const char *digit=strchr(alphabet,s[i]);
        if(!digit){free(out);return NULL;}
        word=(word<<6)|(unsigned)(digit-alphabet);
        bits+=6;
        if(bits>=8){
            bits-=8;
            out[n++]=(uint8_t)(word>>bits);
        }
    }
    *size=n;
    return out;
}
