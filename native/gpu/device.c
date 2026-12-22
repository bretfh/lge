// SDL GPU backend for FFI-free Miser players. Studio uses native/application/.
#include <SDL3/SDL.h>
#include "commands.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
typedef SDL_GPUTexture *Image;
typedef SDL_GPUDevice *Device;
typedef SDL_GPUTextureFormat Format;
static const Format rgba = SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM;
static const Format depthFormat = SDL_GPU_TEXTUREFORMAT_D32_FLOAT;
typedef struct {
    Image image;
    int w, h, layers, levels, limit;
    GLenum min, mag;
    Format format;
} Texture;
typedef struct {
    GLuint color, depth;
} Target;
typedef struct {
    SDL_GPUBuffer *data;
    Uint32 capacity;
} Buffer;
typedef struct {
    GLuint buffer;
    Uint32 stride, offset;
    SDL_GPUVertexElementFormat format;
    bool enabled, instances;
} Attribute;
typedef struct {
    GLuint index;
    Attribute fields[16];
} Layout;
typedef struct {
    GLenum kind;
    char *source;
} Shader;
typedef struct {
    SDL_GPUShader *shader;
    Uint8 *uniforms;
    Uint32 size, count;
    int units[16];
    bool arrays[16];
} Stage;
typedef struct {
    char *name;
    int offset[2];
} Field;
typedef struct {
    SDL_GPUVertexBufferDescription desc[16];
    SDL_GPUVertexAttribute attributes[16];
    Uint32 buffers, attributes_used;
    GLenum winding, cull, depthFn;
    bool blend, depth, write, test, culling;
} PipelineKey;
typedef struct Pipeline {
    PipelineKey key;
    SDL_GPUGraphicsPipeline *handle;
    struct Pipeline *next;
} Pipeline;
typedef struct {
    Stage stages[2];
    char *src[2], error[512];
    Field *fields;
    int count;
    Pipeline *pipelines;
    bool linked;
} Program;
typedef struct Sampler {
    GLenum min, mag;
    int limit;
    SDL_GPUSampler *handle;
    struct Sampler *next;
} Sampler;
#ifndef LGE_BAKED
typedef struct {
    char *vs, *fs;
    Uint8 *bytes;
    size_t size;
} Binary;
#endif
// Names are local to each resource class. Zero is the default binding.
typedef struct {
    void **items;
    GLuint capacity, first;
} Pool;
static struct {
    Device dev;
    SDL_Window *window;
    bool offscreen, metal;
    SDL_GPUCommandBuffer *cmd;
    SDL_GPURenderPass *pass;
    SDL_FColor clear;
    SDL_Rect viewport, scissor;
    GLuint fbo, renderbuffer, vao, array, program;
    int unit;
    GLuint bound[32][2];
    GLenum error, depthFn, winding, cull;
    bool blend, depthTest, depthWrite, culling, clip;
    Pool targets, textures, depths, buffers, layouts, shaders, programs;
    Sampler *samplers;
#ifndef LGE_BAKED
    Binary cache[64];
    unsigned cursor;
#endif
} g;

static void fail(const char *what) {
    if (!g.error)
        fprintf(stderr, "LGE GPU %s: %s\n", what, SDL_GetError());
    g.error = 1;
}
static GLuint reserve(Pool *pool, size_t size) {
    GLuint id = pool->first;
    while (id < pool->capacity && pool->items[id])
        ++id;
    if (id == pool->capacity) {
        GLuint cap = id ? id * 2 : 16;
        void **items = cap > id ? SDL_realloc(pool->items, (size_t)cap * sizeof(*items)) : NULL;
        if (!items) {
            fail("resource table");
            return 0;
        }
        memset(items + id, 0, (cap - id) * sizeof(*items));
        pool->items = items;
        pool->capacity = cap;
    }
    pool->items[id] = SDL_calloc(1, size);
    if (!pool->items[id]) {
        fail("resource allocation");
        return 0;
    }
    pool->first = id + 1;
    return id;
}
static void recycle(Pool *pool, GLuint id) {
    SDL_free(pool->items[id]);
    pool->items[id] = NULL;
    if (id < pool->first)
        pool->first = id;
}
static void *lookup(Pool *pool, GLuint id) {
    if (id < pool->capacity && pool->items[id])
        return pool->items[id];
    fail("invalid resource name");
    return pool->items[0];
}
static void destroy(Program *p) {
    while (p->pipelines) {
        Pipeline *node = p->pipelines;
        p->pipelines = node->next;
        SDL_ReleaseGPUGraphicsPipeline(g.dev, node->handle);
        SDL_free(node);
    }
    for (int i = 0; i < 2; ++i) {
        if (p->stages[i].shader)
            SDL_ReleaseGPUShader(g.dev, p->stages[i].shader);
        SDL_free(p->stages[i].uniforms);
        SDL_free(p->src[i]);
    }
    for (int i = 0; i < p->count; i++)
        SDL_free(p->fields[i].name);
    SDL_free(p->fields);
}
#ifndef LGE_BAKED
static void freeBinary(Binary *b) {
    SDL_free(b->vs);
    SDL_free(b->fs);
    SDL_free(b->bytes);
}
#endif
static Target *framebuffer(GLuint id) { return lookup(&g.targets, id); }
static Texture *texture(GLuint id) { return lookup(&g.textures, id); }
static Texture *depth(GLuint id) { return lookup(&g.depths, id); }
static Buffer *buffer(GLuint id) { return lookup(&g.buffers, id); }
static Layout *layout(GLuint id) { return lookup(&g.layouts, id); }
static Shader *shader(GLuint id) { return lookup(&g.shaders, id); }
static Program *program(GLuint id) { return lookup(&g.programs, id); }
static void endPass(void) {
    if (g.pass) {
        SDL_EndGPURenderPass(g.pass);
        g.pass = NULL;
    }
}
static SDL_GPUCommandBuffer *commands(void) {
    if (!g.cmd)
        g.cmd = SDL_AcquireGPUCommandBuffer(g.dev);
    return g.cmd;
}
static bool submit(void) {
    endPass();
    SDL_GPUCommandBuffer *cmd = g.cmd;
    g.cmd = NULL;
    return !cmd || SDL_SubmitGPUCommandBuffer(cmd);
}
static void release(Texture *t) {
    if (t->image) {
        endPass();
        SDL_ReleaseGPUTexture(g.dev, t->image);
        t->image = NULL;
    }
}
static void allocate(Texture *t, int w, int h, int layers, int levels, Format format,
                     SDL_GPUTextureUsageFlags usage, bool array) {
    if (t->image && w == t->w && h == t->h && t->layers == layers && t->levels == levels &&
        format == t->format)
        return;
    release(t);
    SDL_GPUTextureCreateInfo info = {0};
    info.type = array ? SDL_GPU_TEXTURETYPE_2D_ARRAY : SDL_GPU_TEXTURETYPE_2D;
    info.format = format;
    info.usage = usage;
    info.width = t->w = w;
    info.height = t->h = h;
    info.layer_count_or_depth = t->layers = layers;
    info.num_levels = t->levels = levels;
    t->format = format;
    t->image = SDL_CreateGPUTexture(g.dev, &info);
    if (!t->image)
        fail("create texture");
}
static Texture *output(void) {
    if (!g.fbo) {
        int w = 0, h = 0;
        SDL_GetWindowSizeInPixels(g.window, &w, &h);
        w = SDL_max(w, 1);
        h = SDL_max(h, 1);
        allocate(texture(0), w, h, 1, 1, rgba,
                 SDL_GPU_TEXTUREUSAGE_COLOR_TARGET | SDL_GPU_TEXTUREUSAGE_SAMPLER, false);
        allocate(depth(0), w, h, 1, 1, depthFormat, SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET, false);
    }
    return texture(framebuffer(g.fbo)->color);
}
static Image depthImage(void) {
    GLuint id = framebuffer(g.fbo)->depth;
    return !g.fbo || id ? depth(id)->image : NULL;
}
static void beginPass(unsigned mask) {
    if (g.pass && !mask)
        return;
    endPass();
    SDL_GPUColorTargetInfo col = {0};
    col.texture = output()->image;
    col.load_op = mask & GL_COLOR_BUFFER_BIT ? SDL_GPU_LOADOP_CLEAR : SDL_GPU_LOADOP_LOAD;
    col.clear_color = g.clear;
    col.store_op = SDL_GPU_STOREOP_STORE;
    SDL_GPUDepthStencilTargetInfo depth = {0};
    depth.texture = depthImage();
    depth.clear_depth = 1;
    depth.store_op = SDL_GPU_STOREOP_STORE;
    depth.load_op = mask & GL_DEPTH_BUFFER_BIT ? SDL_GPU_LOADOP_CLEAR : SDL_GPU_LOADOP_LOAD;
    g.pass = SDL_BeginGPURenderPass(commands(), &col, 1, depth.texture ? &depth : NULL);
    if (!g.pass)
        fail("render pass");
}
static SDL_GPUTransferBuffer *transfer(Uint32 bytes, SDL_GPUTransferBufferUsage usage) {
    SDL_GPUTransferBufferCreateInfo info = {0};
    info.usage = usage;
    info.size = bytes;
    SDL_GPUTransferBuffer *buf = SDL_CreateGPUTransferBuffer(g.dev, &info);
    if (!buf)
        fail("create transfer buffer");
    return buf;
}
static SDL_GPUTransferBuffer *stageData(const void *data, size_t size) {
    endPass();
    SDL_GPUTransferBuffer *buf = transfer(size, SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD);
    if (buf) {
        void *ptr = SDL_MapGPUTransferBuffer(g.dev, buf, false);
        if (!ptr) {
            fail("map upload");
            SDL_ReleaseGPUTransferBuffer(g.dev, buf);
            return NULL;
        }
        memcpy(ptr, data, size);
        SDL_UnmapGPUTransferBuffer(g.dev, buf);
    }
    return buf;
}
static void download(Image image, int x, int y, int w, int h, void *pixels) {
    endPass();
    SDL_GPUTransferBuffer *buf = transfer(w * h * 4, SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD);
    if (!buf)
        return;
    SDL_GPUTextureRegion src = {0};
    src.texture = image;
    src.x = x;
    src.y = y;
    src.w = w;
    src.h = h;
    src.d = 1;
    SDL_GPUTextureTransferInfo dst = {0};
    dst.transfer_buffer = buf;
    SDL_GPUCopyPass *copy = SDL_BeginGPUCopyPass(commands());
    SDL_DownloadFromGPUTexture(copy, &src, &dst);
    SDL_EndGPUCopyPass(copy);
    SDL_GPUFence *fence = SDL_SubmitGPUCommandBufferAndAcquireFence(g.cmd);
    g.cmd = NULL;
    if (fence && SDL_WaitForGPUFences(g.dev, true, &fence, 1)) {
        void *data = SDL_MapGPUTransferBuffer(g.dev, buf, false);
        if (data) {
            memcpy(pixels, data, w * h * 4);
            SDL_UnmapGPUTransferBuffer(g.dev, buf);
        } else
            fail("readback");
    } else
        fail("wait for readback");
    if (fence)
        SDL_ReleaseGPUFence(g.dev, fence);
    SDL_ReleaseGPUTransferBuffer(g.dev, buf);
}
static void blit(Image a, Image b, int w, int h, bool flip) {
    SDL_GPUBlitInfo info = {0};
    info.source.texture = a;
    info.destination.texture = b;
    info.source.w = info.destination.w = w;
    info.source.h = info.destination.h = h;
    info.load_op = SDL_GPU_LOADOP_DONT_CARE;
    info.flip_mode = flip ? SDL_FLIP_VERTICAL : SDL_FLIP_NONE;
    SDL_BlitGPUTexture(commands(), &info);
}

static void dispose(Pool *pool, GLuint id) {
    if (pool == &g.programs)
        destroy(program(id));
    if (pool == &g.shaders)
        SDL_free(shader(id)->source);
    if (pool == &g.buffers && buffer(id)->data)
        SDL_ReleaseGPUBuffer(g.dev, buffer(id)->data);
    if (pool == &g.textures)
        release(texture(id));
    if (pool == &g.depths)
        release(depth(id));
    recycle(pool, id);
}
static void discard(Pool *pool, GLuint id) {
    if (id && id < pool->capacity && pool->items[id])
        dispose(pool, id);
}
static void clearPool(Pool *pool) {
    for (GLuint i = 0; i < pool->capacity; i++)
        if (pool->items[i])
            dispose(pool, i);
    SDL_free(pool->items);
}
Device lge_open(SDL_Window *window) {
    g.window = window;
    g.offscreen = !strcmp(SDL_GetCurrentVideoDriver(), "offscreen");
#ifdef __APPLE__
    g.metal = true;
#endif
    g.dev = SDL_CreateGPUDevice(g.metal ? (SDL_GPU_SHADERFORMAT_MSL | SDL_GPU_SHADERFORMAT_METALLIB)
                                        : SDL_GPU_SHADERFORMAT_SPIRV,
                                SDL_getenv("LGE_GPU_DEBUG") != NULL, g.metal ? "metal" : "vulkan");
    if (!g.dev)
        return NULL;
    if (!g.offscreen && !SDL_ClaimWindowForGPUDevice(g.dev, window)) {
        SDL_DestroyGPUDevice(g.dev);
        g.dev = NULL;
        return NULL;
    }
    g.depthFn = GL_LESS;
    g.winding = GL_CCW;
    g.cull = GL_BACK;
    g.depthWrite = true;
    reserve(&g.targets, sizeof(Target));
    if (!g.targets.first) {
        lge_close();
        return NULL;
    }
    reserve(&g.textures, sizeof(Texture));
    if (!g.textures.first) {
        lge_close();
        return NULL;
    }
    reserve(&g.depths, sizeof(Texture));
    if (!g.depths.first) {
        lge_close();
        return NULL;
    }
    reserve(&g.buffers, sizeof(Buffer));
    if (!g.buffers.first) {
        lge_close();
        return NULL;
    }
    reserve(&g.layouts, sizeof(Layout));
    if (!g.layouts.first) {
        lge_close();
        return NULL;
    }
    reserve(&g.shaders, sizeof(Shader));
    if (!g.shaders.first) {
        lge_close();
        return NULL;
    }
    reserve(&g.programs, sizeof(Program));
    if (!g.programs.first) {
        lge_close();
        return NULL;
    }
    return g.dev;
}
bool lge_present(SDL_Window *window) {
    endPass();
    if (!g.offscreen) {
        Texture *src = output();
        Image swap = NULL;
        Uint32 w, h;
        if (!SDL_WaitAndAcquireGPUSwapchainTexture(commands(), window, &swap, &w, &h)) {
            fail("acquire swapchain");
        } else if (swap && w == (unsigned)(src->w) && h == (unsigned)(src->h))
            blit(src->image, swap, w, h, true);
    }
    return submit() && !g.error;
}
void lge_close(void) {
    if (!g.dev)
        return;
    submit();
    SDL_WaitForGPUIdle(g.dev);
    clearPool(&g.programs);
    clearPool(&g.shaders);
    clearPool(&g.layouts);
    clearPool(&g.buffers);
    clearPool(&g.depths);
    clearPool(&g.textures);
    clearPool(&g.targets);

    while (g.samplers) {
        Sampler *s = g.samplers;
        g.samplers = s->next;
        SDL_ReleaseGPUSampler(g.dev, s->handle);
        SDL_free(s);
    }
#ifndef LGE_BAKED
    for (unsigned i = 0; i < SDL_arraysize(g.cache); ++i)
        freeBinary(&g.cache[i]);
#endif
    if (!g.offscreen)
        SDL_ReleaseWindowFromGPUDevice(g.dev, g.window);
    SDL_DestroyGPUDevice(g.dev);
    memset(&g, 0, sizeof g);
}
const GLubyte *glGetString(GLenum key) {
    const char *name = key == GL_VERSION
                           ? SDL_GetGPUDeviceDriver(g.dev)
                           : SDL_GetStringProperty(SDL_GetGPUDeviceProperties(g.dev),
                                                   SDL_PROP_GPU_DEVICE_NAME_STRING, "SDL GPU");
    return (const GLubyte *)name;
}
void glFinish(void) {
    submit();
    SDL_WaitForGPUIdle(g.dev);
}
void glReadPixels(int x, int y, int w, int h, GLenum ignored_format, GLenum ignored_type, void *ptr) {
    Texture *t = output();
    if (x < 0 || y < 0 || w < 1 || h < 1 || x > t->w - w || y > t->h - h) {
        fail("readback bounds");
        return;
    }
    download(t->image, x, y, w, h, ptr);
}
GLenum glGetError(void) {
    GLenum error = g.error;
    g.error = 0;
    return error;
}
void glClearColor(float r, float green, float b, float a) { g.clear = (SDL_FColor){r, green, b, a}; }
void glClear(unsigned mask) { beginPass(mask); }
void glViewport(int x, int y, int w, int h) { g.viewport = (SDL_Rect){x, y, w, h}; }
void glScissor(int x, int y, int w, int h) { g.scissor = (SDL_Rect){x, y, w, h}; }
void glEnable(GLenum key) {
    if (key == GL_BLEND)
        g.blend = true;
    if (key == GL_CULL_FACE)
        g.culling = true;
    if (key == GL_DEPTH_TEST)
        g.depthTest = true;
    if (key == GL_SCISSOR_TEST)
        g.clip = true;
}
void glDisable(GLenum key) {
    if (key == GL_BLEND)
        g.blend = false;
    if (key == GL_CULL_FACE)
        g.culling = false;
    if (key == GL_DEPTH_TEST)
        g.depthTest = false;
    if (key == GL_SCISSOR_TEST)
        g.clip = false;
}
void glDepthMask(GLboolean on) { g.depthWrite = on; }
void glDepthFunc(GLenum f) { g.depthFn = f; }
void glFrontFace(GLenum f) { g.winding = f; }
void glCullFace(GLenum f) { g.cull = f; }
void glBlendFunc(GLenum a, GLenum b) {
    if (a != GL_SRC_ALPHA || b != GL_ONE_MINUS_SRC_ALPHA)
        fail("blend");
}
void glGenFramebuffers(int n, GLuint *out) {
    for (int i = 0; i < n; i++) {
        out[i] = reserve(&g.targets, sizeof(Target));
    }
}
void glDeleteFramebuffers(int n, const GLuint *ids) {
    for (int i = 0; i < n; i++) {
        GLuint id = ids[i];
        if (!id)
            continue;
        if (g.fbo == id)
            g.fbo = 0;
        discard(&g.targets, id);
    }
}
void glGenTextures(int n, GLuint *out) {
    for (int i = 0; i < n; i++) {
        out[i] = reserve(&g.textures, sizeof(Texture));
        texture(out[i])->min = texture(out[i])->mag = GL_LINEAR;
    }
}
void glDeleteTextures(int n, const GLuint *ids) {
    for (int i = 0; i < n; i++) {
        GLuint id = ids[i];
        if (!id)
            continue;
        for (int j = 0; j < 32; j++)
            for (int k = 0; k < 2; k++)
                if (g.bound[j][k] == id)
                    g.bound[j][k] = 0;
        discard(&g.textures, id);
    }
}
void glGenRenderbuffers(int n, GLuint *out) {
    for (int i = 0; i < n; i++) {
        out[i] = reserve(&g.depths, sizeof(Texture));
    }
}
void glDeleteRenderbuffers(int n, const GLuint *ids) {
    for (int i = 0; i < n; i++) {
        GLuint id = ids[i];
        if (!id)
            continue;
        if (g.renderbuffer == id)
            g.renderbuffer = 0;
        discard(&g.depths, id);
    }
}
void glGenBuffers(int n, GLuint *out) {
    for (int i = 0; i < n; i++) {
        out[i] = reserve(&g.buffers, sizeof(Buffer));
    }
}
void glDeleteBuffers(int n, const GLuint *ids) {
    for (int i = 0; i < n; i++) {
        GLuint id = ids[i];
        if (!id)
            continue;
        if (g.array == id)
            g.array = 0;
        discard(&g.buffers, id);
    }
}
void glGenVertexArrays(int n, GLuint *out) {
    for (int i = 0; i < n; i++) {
        out[i] = reserve(&g.layouts, sizeof(Layout));
    }
}
void glDeleteVertexArrays(int n, const GLuint *ids) {
    for (int i = 0; i < n; i++) {
        GLuint id = ids[i];
        if (!id)
            continue;
        if (g.vao == id)
            g.vao = 0;
        discard(&g.layouts, id);
    }
}
void glBindFramebuffer(GLenum ignored_target, GLuint id) {
    endPass();
    g.fbo = id;
}
void glBindRenderbuffer(GLenum ignored_target, GLuint id) { g.renderbuffer = id; }
void glFramebufferTexture2D(GLenum ignored_target, GLenum ignored_attachment, GLenum ignored_textarget,
                            GLuint id, int ignored_level) {
    framebuffer(g.fbo)->color = id;
}
void glFramebufferRenderbuffer(GLenum ignored_target, GLenum ignored_attachment,
                               GLenum ignored_renderbuffertarget, GLuint id) {
    framebuffer(g.fbo)->depth = id;
}
void glRenderbufferStorage(GLenum ignored_target, GLenum ignored_internalformat, int w, int h) {
    allocate(depth(g.renderbuffer), w, h, 1, 1, depthFormat, SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET,
             false);
}
GLenum glCheckFramebufferStatus(GLenum ignored_target) {
    return output()->image ? GL_FRAMEBUFFER_COMPLETE : 0;
}
void glActiveTexture(GLenum slot) {
    if (slot < GL_TEXTURE0 || slot >= GL_TEXTURE0 + 32) {
        fail("texture slot");
        return;
    }
    g.unit = slot - GL_TEXTURE0;
}
static GLuint *binding(GLenum target) { return &g.bound[g.unit][target == GL_TEXTURE_2D_ARRAY]; }
void glBindTexture(GLenum target, GLuint id) { *binding(target) = id; }
void glGetIntegerv(GLenum key, int *v) {
    *v = key == GL_TEXTURE_BINDING_2D ? *binding(GL_TEXTURE_2D) : key == GL_UNPACK_ALIGNMENT ? 1 : 0;
}
void glPixelStorei(GLenum key, int value) {
    if (key == GL_UNPACK_ROW_LENGTH && value)
        fail("non-contiguous upload");
}
void glTexParameteri(GLenum target, GLenum key, int value) {
    Texture *t = texture(*binding(target));
    if (key == GL_TEXTURE_MIN_FILTER)
        t->min = value;
    if (key == GL_TEXTURE_MAG_FILTER)
        t->mag = value;
    if (key == GL_TEXTURE_MAX_LEVEL)
        t->limit = value;
}
void glTexImage3D(GLenum target, int level, int internal, int w, int h, int layers, int ignored_border,
                  GLenum ignored_format, GLenum ignored_type, const void *pixels) {
    Texture *t = texture(*binding(target));
    bool array = target == GL_TEXTURE_2D_ARRAY;
    Format fmt = internal == GL_R8        ? SDL_GPU_TEXTUREFORMAT_R8_UNORM
                 : internal == GL_RGBA32F ? SDL_GPU_TEXTUREFORMAT_R32G32B32A32_FLOAT
                                          : rgba;
    if (level == 0) {
        int levels = 1;
        if (pixels && fmt != SDL_GPU_TEXTUREFORMAT_R32G32B32A32_FLOAT)
            for (int d = SDL_max(w, h); d > 1; d >>= 1)
                ++levels;
        allocate(t, w, h, layers, levels, fmt,
                 SDL_GPU_TEXTUREUSAGE_SAMPLER |
                     (!pixels || array ? SDL_GPU_TEXTUREUSAGE_COLOR_TARGET : 0),
                 array);
    }
    if (!pixels || !t->image)
        return;
    if (level >= t->levels) {
        fail("invalid mip");
        return;
    }
    size_t stride = (size_t)(w)*h * (internal == GL_R8 ? 1 : internal == GL_RGBA32F ? 16 : 4);
    SDL_GPUTransferBuffer *buf = stageData(pixels, stride * layers);
    if (!buf)
        return;
    SDL_GPUCopyPass *copy = SDL_BeginGPUCopyPass(commands());
    for (int i = 0; i < layers; i++) {
        SDL_GPUTextureTransferInfo src = {0};
        src.transfer_buffer = buf;
        src.offset = i * stride;
        SDL_GPUTextureRegion dst = {0};
        dst.texture = t->image;
        dst.mip_level = level;
        dst.layer = i;
        dst.w = w;
        dst.h = h;
        dst.d = 1;
        SDL_UploadToGPUTexture(copy, &src, &dst, level == 0 && i == 0);
    }
    SDL_EndGPUCopyPass(copy);
    SDL_ReleaseGPUTransferBuffer(g.dev, buf);
}
void glTexImage2D(GLenum t, int l, int f, int w, int h, int b, GLenum fmt, GLenum type, const void *p) {
    glTexImage3D(t, l, f, w, h, 1, b, fmt, type, p);
}
void glTexSubImage2D(GLenum t, int l, int x, int y, int w, int h, GLenum f, GLenum ty, const void *p) {
    if (x || y) {
        fail("partial image");
        return;
    }
    glTexImage2D(t, l, ty == GL_FLOAT ? GL_RGBA32F : GL_RGBA8, w, h, 0, f, ty, p);
}
void glGenerateMipmap(GLenum target) {
    endPass();
    Texture *t = texture(*binding(target));
    t->limit = t->levels - 1;
    if (t->levels > 1)
        SDL_GenerateMipmapsForGPUTexture(commands(), t->image);
}
void glBindVertexArray(GLuint id) { g.vao = id; }
static GLuint *slot(GLenum target) {
    return target == GL_ARRAY_BUFFER ? &g.array : &layout(g.vao)->index;
}
void glBindBuffer(GLenum target, GLuint id) { *slot(target) = id; }
void glBufferSubData(GLenum target, GLintptr offset, GLsizeiptr size, const void *data) {
    Buffer *b = buffer(*slot(target));
    if (!size)
        return;
    if (!b->data || offset < 0 || size < 0 || offset > b->capacity || size > b->capacity - offset) {
        fail("buffer bounds");
        return;
    }
    SDL_GPUTransferBuffer *buf = stageData(data, size);
    if (!buf)
        return;
    SDL_GPUTransferBufferLocation src = {buf, 0};
    SDL_GPUBufferRegion dst = {b->data, (Uint32)(offset), (Uint32)(size)};
    SDL_GPUCopyPass *copy = SDL_BeginGPUCopyPass(commands());
    SDL_UploadToGPUBuffer(copy, &src, &dst, offset == 0);
    SDL_EndGPUCopyPass(copy);
    SDL_ReleaseGPUTransferBuffer(g.dev, buf);
}
void glBufferData(GLenum target, GLsizeiptr size, const void *data, GLenum ignored_usage) {
    Buffer *b = buffer(*slot(target));
    if (size < 0 || size > UINT32_MAX) {
        fail("buffer size");
        return;
    }
    if (size > b->capacity) {
        endPass();
        if (b->data)
            SDL_ReleaseGPUBuffer(g.dev, b->data);
        SDL_GPUBufferCreateInfo info = {0};
        info.usage = target == GL_ARRAY_BUFFER ? SDL_GPU_BUFFERUSAGE_VERTEX : SDL_GPU_BUFFERUSAGE_INDEX;
        info.size = b->capacity = size;
        b->data = SDL_CreateGPUBuffer(g.dev, &info);
        if (!b->data) {
            fail("buffer");
            return;
        }
    }
    if (data)
        glBufferSubData(target, 0, size, data);
}
static Attribute *attr(GLuint i) {
    static Attribute invalid;
    if (i >= 16) {
        fail("attribute index");
        return &invalid;
    }
    return &layout(g.vao)->fields[i];
}
void glEnableVertexAttribArray(GLuint i) { attr(i)->enabled = true; }
void glDisableVertexAttribArray(GLuint i) { attr(i)->enabled = false; }
void glVertexAttribDivisor(GLuint i, GLuint n) { attr(i)->instances = n != 0; }
void glVertexAttribPointer(GLuint i, int n, GLenum type, GLboolean norm, int stride,
                           const void *offset) {
    Attribute *a = attr(i);
    a->buffer = g.array;
    a->stride = stride;
    a->offset = (uintptr_t)(offset);
    if (type == GL_FLOAT)
        a->format = (SDL_GPUVertexElementFormat)(SDL_GPU_VERTEXELEMENTFORMAT_FLOAT + n - 1);
    // SDL has no byte3. Stage pads each RGB triple to four bytes.
    else if (n == 4 || (n == 3 && a->offset + 4 <= a->stride))
        a->format = norm ? SDL_GPU_VERTEXELEMENTFORMAT_UBYTE4_NORM : SDL_GPU_VERTEXELEMENTFORMAT_UBYTE4;
    else if (n == 2)
        a->format = norm ? SDL_GPU_VERTEXELEMENTFORMAT_UBYTE2_NORM : SDL_GPU_VERTEXELEMENTFORMAT_UBYTE2;
    else
        fail("byte attribute width");
}
void glVertexAttribIPointer(GLuint i, int n, GLenum type, int stride, const void *offset) {
    glVertexAttribPointer(i, n, type, false, stride, offset);
}
GLuint glCreateShader(GLenum kind) {
    GLuint id = reserve(&g.shaders, sizeof(Shader));
    if (id)
        shader(id)->kind = kind;
    return id;
}
void glShaderSource(GLuint id, int n, const char *const *text, const int *lengths) {
    char **src = &shader(id)->source;
    size_t total = 0;
    for (int i = 0; i < n; i++) {
        size_t len = lengths && lengths[i] >= 0 ? (size_t)lengths[i] : strlen(text[i]);
        if (len >= SIZE_MAX - total) {
            fail("shader length");
            return;
        }
        total += len;
    }
    char *result = SDL_malloc(total + 1);
    if (!result) {
        fail("shader source");
        return;
    }
    size_t pos = 0;
    for (int i = 0; i < n; i++) {
        size_t len = lengths && lengths[i] >= 0 ? (size_t)lengths[i] : strlen(text[i]);
        memcpy(result + pos, text[i], len);
        pos += len;
    }
    result[pos] = 0;
    SDL_free(*src);
    *src = result;
}
// Stages are compiled together at link so varyings match by name.
void glCompileShader(GLuint id) {}
void glGetShaderiv(GLuint id, GLenum key, int *ok) {
    const char *src = shader(id)->source;
    *ok = src && *src;
}
void glGetShaderInfoLog(GLuint id, int n, int *len, char *log) {
    if (len)
        *len = 0;
    if (n)
        *log = 0;
}
void glDeleteShader(GLuint id) { discard(&g.shaders, id); }
GLuint glCreateProgram(void) { return reserve(&g.programs, sizeof(Program)); }
void glAttachShader(GLuint id, GLuint sh) {
    Shader *s = shader(sh);
    char **src = &program(id)->src[s->kind == GL_FRAGMENT_SHADER];
    SDL_free(*src);
    *src = s->source ? SDL_strdup(s->source) : NULL;
}
static const Uint8 *compile(Program *p, size_t *length) {
#ifdef LGE_BAKED
#include "programs.inc"
    SDL_strlcpy(p->error, "Shader absent from player package", sizeof p->error);
    return NULL;
#else
    for (unsigned i = 0; i < SDL_arraysize(g.cache); i++) {
        Binary *b = &g.cache[i];
        if (b->vs && b->fs && !strcmp(b->vs, p->src[0]) && !strcmp(b->fs, p->src[1])) {
            *length = b->size;
            return b->bytes;
        }
    }
    const char *path = SDL_getenv("LGE_GPU_COMPILER");
    if (!path) {
        SDL_strlcpy(p->error, "Set LGE_GPU_COMPILER to the shader compiler path", sizeof p->error);
        return NULL;
    }
    const char *args[] = {"python3", "-I", "-B", path, g.metal ? "metal" : "vulkan", NULL};
    char *request = NULL;
    int size = SDL_asprintf(&request, "%zu %zu\n%s%s", strlen(p->src[0]), strlen(p->src[1]), p->src[0],
                            p->src[1]);
    if (size < 0)
        return NULL;
    SDL_Process *process = SDL_CreateProcess(args, true);
    if (!process) {
        SDL_free(request);
        SDL_strlcpy(p->error, SDL_GetError(), sizeof p->error);
        return NULL;
    }
    SDL_IOStream *in = SDL_GetProcessInput(process);
    size_t sent = 0;
    while (in && sent < (size_t)size) {
        size_t n = SDL_WriteIO(in, request + sent, size - sent);
        if (!n && SDL_GetIOStatus(in) != SDL_IO_STATUS_NOT_READY)
            break;
        if (!n)
            SDL_Delay(1);
        sent += n;
    }
    SDL_free(request);
    int status = -1;
    Uint8 *out = SDL_ReadProcess(process, length, &status);
    SDL_DestroyProcess(process);
    if (!out || status != 0 || !*length || sent != (size_t)size) {
        SDL_free(out);
        SDL_strlcpy(p->error, "Shader compiler failed. Check compiler output and LGE_GPU_COMPILER.",
                    sizeof p->error);
        return NULL;
    }
    Binary *b = &g.cache[g.cursor++ % SDL_arraysize(g.cache)];
    freeBinary(b);
    *b = (Binary){SDL_strdup(p->src[0]), SDL_strdup(p->src[1]), out, *length};
    return out;
#endif
}
int glGetUniformLocation(GLuint id, const char *name) {
    Program *p = program(id);
    for (int i = 0; i < p->count; i++)
        if (!strcmp(p->fields[i].name, name))
            return i;
    return -1;
}
// One line of reflection metadata, followed by an exact byte count of shader code.
static bool readLine(const Uint8 **cursor, const Uint8 *end, char *line, size_t size) {
    const Uint8 *eol = memchr(*cursor, '\n', end - *cursor);
    if (!eol || (size_t)(eol - *cursor) >= size)
        return false;
    memcpy(line, *cursor, eol - *cursor);
    line[eol - *cursor] = 0;
    *cursor = eol + 1;
    return true;
}
void glLinkProgram(GLuint id) {
    Program *p = program(id);
    if (p->linked || p->error[0])
        return;
    SDL_strlcpy(p->error, "Missing shader source", sizeof p->error);
    if (!p->src[0] || !p->src[1])
        return;
    size_t len = 0;
    const Uint8 *cursor = compile(p, &len);
    if (!cursor)
        return;
    const Uint8 *end = cursor + len;
    SDL_strlcpy(p->error, "Invalid shader compiler result", sizeof p->error);
    for (int i = 0; i < 2; i++) {
        Stage *s = &p->stages[i];
        char line[1024], name[960];
        int bytes, uniforms, units, n;
        if (!readLine(&cursor, end, line, sizeof line) ||
            sscanf(line, "%9d %9d %9d %9d", &bytes, &uniforms, &units, &n) != 4 || bytes < 1 ||
            bytes > 16777216 || units < 0 || units > 16 || uniforms < 0 || uniforms > 16384 || n < 0 ||
            n > 4096)
            return;
        s->size = uniforms;
        s->count = units;
        if (uniforms && !(s->uniforms = SDL_calloc(uniforms, 1)))
            return;
        if (n) {
            Field *fields = SDL_realloc(p->fields, (p->count + n) * sizeof(Field));
            if (!fields)
                return;
            p->fields = fields;
        }
        for (int j = 0; j < n; j++) {
            int location, array;
            if (!readLine(&cursor, end, line, sizeof line) ||
                sscanf(line, "%959s %9d %9d", name, &location, &array) != 3 || location < -units ||
                location >= uniforms)
                return;
            if (location < 0)
                s->arrays[-location - 1] = array;
            int index = glGetUniformLocation(id, name);
            if (index < 0) {
                char *copy = SDL_strdup(name);
                if (!copy)
                    return;
                index = p->count++;
                p->fields[index] = (Field){copy, {-17, -17}};
            }
            p->fields[index].offset[i] = location;
        }
        if (end - cursor < bytes)
            return;
        Uint8 *code = SDL_malloc(bytes + 1);
        if (!code)
            return;
        memcpy(code, cursor, bytes);
        code[bytes] = 0;
        cursor += bytes;
        SDL_GPUShaderCreateInfo info = {0};
        info.code = code;
        info.code_size = bytes;
        info.entrypoint = g.metal ? "main0" : "main";
        info.format = g.metal ? SDL_GPU_SHADERFORMAT_MSL : SDL_GPU_SHADERFORMAT_SPIRV;
        info.stage = i ? SDL_GPU_SHADERSTAGE_FRAGMENT : SDL_GPU_SHADERSTAGE_VERTEX;
        info.num_uniform_buffers = uniforms ? 1 : 0;
        info.num_samplers = units;
        s->shader = SDL_CreateGPUShader(g.dev, &info);
        SDL_free(code);
        if (!s->shader) {
            SDL_strlcpy(p->error, SDL_GetError(), sizeof p->error);
            return;
        }
    }
    p->error[0] = 0;
    p->linked = true;
}
void glGetProgramInfoLog(GLuint id, int n, int *len, char *log) {
    if (n > 0)
        SDL_strlcpy(log, program(id)->error, n);
    if (len)
        *len = n > 0 ? (int)strlen(log) : 0;
}
void glGetProgramiv(GLuint id, GLenum key, int *ok) { *ok = program(id)->linked; }
void glUseProgram(GLuint id) { g.program = id; }
void glDeleteProgram(GLuint id) {
    if (g.program == id)
        g.program = 0;
    endPass();
    discard(&g.programs, id);
}
static void uniform(int index, const void *data, size_t bytes) {
    Program *p = program(g.program);
    if (index < 0 || index >= p->count)
        return;
    for (int i = 0; i < 2; i++) {
        Stage *s = &p->stages[i];
        int loc = p->fields[index].offset[i];
        if (loc == -17)
            continue;
        if (loc < 0)
            memcpy(&s->units[-loc - 1], data, sizeof(int));
        else if (loc + bytes <= s->size)
            memcpy(s->uniforms + loc, data, bytes);
    }
}
void glUniform1i(int i, int a) { uniform(i, &a, 4); }
void glUniform1f(int i, float a) { uniform(i, &a, 4); }
void glUniform2f(int i, float a, float b) {
    float v[] = {a, b};
    uniform(i, v, sizeof v);
}
void glUniform3f(int i, float a, float b, float c) {
    float v[] = {a, b, c};
    uniform(i, v, sizeof v);
}
void glUniform4f(int i, float a, float b, float c, float d) {
    float v[] = {a, b, c, d};
    uniform(i, v, sizeof v);
}
void glUniformMatrix4fv(int i, int n, GLboolean ignored_transpose, const float *v) {
    uniform(i, v, n * 64);
}

static SDL_GPUSampler *sampler(Texture *t) {
    for (Sampler *s = g.samplers; s; s = s->next)
        if (s->min == t->min && s->mag == t->mag && s->limit == t->limit)
            return s->handle;
    SDL_GPUSamplerCreateInfo info = {0};
    info.min_filter = t->min == GL_LINEAR || t->min == GL_LINEAR_MIPMAP_LINEAR ? SDL_GPU_FILTER_LINEAR
                                                                               : SDL_GPU_FILTER_NEAREST;
    info.mag_filter = t->mag == GL_LINEAR ? SDL_GPU_FILTER_LINEAR : SDL_GPU_FILTER_NEAREST;
    info.address_mode_u = info.address_mode_v = info.address_mode_w =
        SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE;
    info.mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_LINEAR;
    info.max_lod = t->limit;

    Sampler *s = SDL_malloc(sizeof *s);
    if (!s) {
        fail("sampler memory");
        return NULL;
    }
    *s = (Sampler){t->min, t->mag, t->limit, SDL_CreateGPUSampler(g.dev, &info), g.samplers};
    if (!s->handle) {
        SDL_free(s);
        fail("sampler");
        return NULL;
    }
    g.samplers = s;
    return s->handle;
}
static void draw(int count, int instances, bool indexed, int first) {
    if (count <= 0 || instances <= 0)
        return;
    Program *p = program(g.program);
    if (!p->linked) {
        fail("missing program");
        return;
    }
    beginPass(0);
    if (!g.pass)
        return;
    Layout *l = layout(g.vao);
    PipelineKey key;
    memset(&key, 0, sizeof key);
    SDL_GPUVertexBufferDescription *desc = key.desc;
    SDL_GPUVertexAttribute *attributes = key.attributes;
    SDL_GPUBufferBinding bindings[16] = {0};
    Uint32 n = 0, b = 0;
    for (unsigned i = 0; i < 16; i++) {
        Attribute *a = &l->fields[i];
        if (!a->enabled)
            continue;
        SDL_GPUBuffer *data = buffer(a->buffer)->data;
        if (!data) {
            fail("unbound vertex buffer");
            return;
        }
        unsigned slot = 0;
        while (slot < b && bindings[slot].buffer != data)
            slot++;
        if (slot == b) {
            desc[b].slot = b;
            desc[b].pitch = a->stride;
            desc[b].input_rate =
                a->instances ? SDL_GPU_VERTEXINPUTRATE_INSTANCE : SDL_GPU_VERTEXINPUTRATE_VERTEX;
            bindings[b++].buffer = data;
        }
        attributes[n++] = (SDL_GPUVertexAttribute){i, slot, a->format, a->offset};
    }
    SDL_GPUGraphicsPipelineCreateInfo info = {0};
    info.vertex_shader = p->stages[0].shader;
    info.fragment_shader = p->stages[1].shader;
    SDL_GPURasterizerState *r = &info.rasterizer_state;
    r->enable_depth_clip = true;
    r->cull_mode = !g.culling           ? SDL_GPU_CULLMODE_NONE
                   : g.cull == GL_FRONT ? SDL_GPU_CULLMODE_FRONT
                                        : SDL_GPU_CULLMODE_BACK;
    r->front_face =
        g.winding == GL_CCW ? SDL_GPU_FRONTFACE_CLOCKWISE : SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE;
    SDL_GPUDepthStencilState *d = &info.depth_stencil_state;
    d->enable_depth_test = g.depthTest && depthImage();
    d->enable_depth_write = d->enable_depth_test && g.depthWrite;
    d->compare_op = g.depthFn == GL_LESS ? SDL_GPU_COMPAREOP_LESS : SDL_GPU_COMPAREOP_LESS_OR_EQUAL;
    SDL_GPUColorTargetDescription target = {0};
    target.format = rgba;
    SDL_GPUColorTargetBlendState *blend = &target.blend_state;
    blend->enable_blend = g.blend;
    blend->src_color_blendfactor = blend->src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA;
    blend->dst_color_blendfactor = blend->dst_alpha_blendfactor =
        SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA;
    blend->color_blend_op = blend->alpha_blend_op = SDL_GPU_BLENDOP_ADD;
    info.target_info.has_depth_stencil_target = depthImage() != NULL;
    info.target_info.depth_stencil_format = depthFormat;
    // Only layout and render state enter the cache. Buffer identities may change every frame.

    key.buffers = b;
    key.attributes_used = n;
    key.winding = g.winding;
    key.cull = g.cull;
    key.depthFn = g.depthFn;
    key.blend = g.blend;
    key.depth = info.target_info.has_depth_stencil_target;
    key.write = g.depthWrite;
    key.test = g.depthTest;
    key.culling = g.culling;
    Pipeline *node = p->pipelines;
    while (node && memcmp(&node->key, &key, sizeof key))
        node = node->next;
    if (!node) {
        info.vertex_input_state = (SDL_GPUVertexInputState){desc, b, attributes, n};
        info.target_info.color_target_descriptions = &target;
        info.target_info.num_color_targets = 1;
        node = SDL_malloc(sizeof *node);
        if (!node) {
            fail("pipeline memory");
            return;
        }
        node->handle = SDL_CreateGPUGraphicsPipeline(g.dev, &info);
        if (!node->handle) {
            SDL_free(node);
            fail("pipeline");
            return;
        }
        memcpy(&node->key, &key, sizeof key);
        node->next = p->pipelines;
        p->pipelines = node;
    }
    SDL_Rect v = g.viewport;
    SDL_GPUViewport vp = {(float)(v.x), (float)(v.y), (float)(v.w), (float)(v.h), 0, 1};
    SDL_SetGPUViewport(g.pass, &vp);
    Texture *t = texture(framebuffer(g.fbo)->color);
    SDL_Rect rect = {0, 0, t->w, t->h};
    if (g.clip && !SDL_GetRectIntersection(&rect, &g.scissor, &rect))
        return;
    SDL_SetGPUScissor(g.pass, &rect);
    SDL_BindGPUGraphicsPipeline(g.pass, node->handle);
    if (b)
        SDL_BindGPUVertexBuffers(g.pass, 0, bindings, b);
    for (int i = 0; i < 2; i++) {
        Stage *s = &p->stages[i];
        if (s->size) {
            (i ? SDL_PushGPUFragmentUniformData : SDL_PushGPUVertexUniformData)(g.cmd, 0, s->uniforms,
                                                                                s->size);
        }
        if (!s->count)
            continue;
        SDL_GPUTextureSamplerBinding slots[16] = {0};
        for (size_t j = 0; j < s->count; j++) {
            int k = s->units[j];
            if (k < 0 || k >= 32) {
                fail("sampler unit");
                return;
            }
            GLuint *u = g.bound[k];
            Texture *tex = texture(u[s->arrays[j]]);
            if (!tex->image || tex->image == t->image) {
                fail("missing sampled texture");
                return;
            }
            slots[j] = (SDL_GPUTextureSamplerBinding){tex->image, sampler(tex)};
            if (!slots[j].sampler)
                return;
        }
        (i ? SDL_BindGPUFragmentSamplers : SDL_BindGPUVertexSamplers)(g.pass, 0, slots, s->count);
    }
    if (indexed) {
        SDL_GPUBufferBinding index = {buffer(l->index)->data, 0};
        if (!index.buffer) {
            fail("index buffer");
            return;
        }
        SDL_BindGPUIndexBuffer(g.pass, &index, SDL_GPU_INDEXELEMENTSIZE_32BIT);
        SDL_DrawGPUIndexedPrimitives(g.pass, count, instances, first, 0, 0);
    } else
        SDL_DrawGPUPrimitives(g.pass, count, instances, first, 0);
}
void glDrawArrays(GLenum ignored_mode, int first, int n) { draw(n, 1, false, first); }
void glDrawElements(GLenum ignored_mode, int n, GLenum ignored_type, const void *ptr) {
    draw(n, 1, true, (uintptr_t)(ptr) / 4);
}
void glDrawElementsInstanced(GLenum ignored_mode, int n, GLenum ignored_type, const void *ptr,
                             int instances) {
    draw(n, instances, true, (uintptr_t)(ptr) / 4);
}
