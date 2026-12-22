#pragma once
/* The operations used by the native player.
   Keep these names private to the renderer. No GL loader or context. */
#include <stddef.h>
#include <stdint.h>
#include <stdbool.h>
typedef unsigned GLuint, GLenum, GLbitfield;
typedef int GLint, GLsizei;
typedef unsigned char GLboolean, GLubyte;
typedef char GLchar;
typedef float GLfloat;
typedef ptrdiff_t GLsizeiptr, GLintptr;
#define GL_ARRAY_BUFFER 0x8892
#define GL_BACK 0x0405
#define GL_BLEND 0x0BE2
#define GL_CCW 0x0901
#define GL_CLAMP_TO_EDGE 0x812F
#define GL_COLOR_ATTACHMENT0 0x8CE0
#define GL_COLOR_BUFFER_BIT 0x00004000
#define GL_COMPILE_STATUS 0x8B81
#define GL_CULL_FACE 0x0B44
#define GL_CW 0x0900
#define GL_DEPTH_ATTACHMENT 0x8D00
#define GL_DEPTH_BUFFER_BIT 0x00000100
#define GL_DEPTH_COMPONENT24 0x81A6
#define GL_DEPTH_TEST 0x0B71
#define GL_DITHER 0x0BD0
#define GL_ELEMENT_ARRAY_BUFFER 0x8893
#define GL_FALSE 0
#define GL_FLOAT 0x1406
#define GL_FRAGMENT_SHADER 0x8B30
#define GL_FRAMEBUFFER 0x8D40
#define GL_FRAMEBUFFER_COMPLETE 0x8CD5
#define GL_FRONT 0x0404
#define GL_LEQUAL 0x0203
#define GL_LESS 0x0201
#define GL_LINEAR 0x2601
#define GL_LINEAR_MIPMAP_LINEAR 0x2703
#define GL_LINK_STATUS 0x8B82
#define GL_NEAREST 0x2600
#define GL_NEAREST_MIPMAP_LINEAR 0x2702
#define GL_NO_ERROR 0
#define GL_ONE_MINUS_SRC_ALPHA 0x0303
#define GL_R8 0x8229
#define GL_RED 0x1903
#define GL_RENDERBUFFER 0x8D41
#define GL_RENDERER 0x1F01
#define GL_RGBA 0x1908
#define GL_RGBA32F 0x8814
#define GL_RGBA8 0x8058
#define GL_SCISSOR_TEST 0x0C11
#define GL_SRC_ALPHA 0x0302
#define GL_STATIC_DRAW 0x88E4
#define GL_STREAM_DRAW 0x88E0
#define GL_TEXTURE0 0x84C0
#define GL_TEXTURE_2D 0x0DE1
#define GL_TEXTURE_2D_ARRAY 0x8C1A
#define GL_TEXTURE_BINDING_2D 0x8069
#define GL_TEXTURE_MAG_FILTER 0x2800
#define GL_TEXTURE_MAX_LEVEL 0x813D
#define GL_TEXTURE_MIN_FILTER 0x2801
#define GL_TEXTURE_WRAP_S 0x2802
#define GL_TEXTURE_WRAP_T 0x2803
#define GL_TRIANGLES 0x0004
#define GL_TRUE 1
#define GL_UNPACK_ALIGNMENT 0x0CF5
#define GL_UNPACK_ROW_LENGTH 0x0CF2
#define GL_UNSIGNED_BYTE 0x1401
#define GL_UNSIGNED_INT 0x1405
#define GL_VERSION 0x1F02
#define GL_VERTEX_SHADER 0x8B31
#define glActiveTexture lge_ActiveTexture
void glActiveTexture (GLenum texture);
#define glAttachShader lge_AttachShader
void glAttachShader (GLuint program, GLuint shader);
#define glBindBuffer lge_BindBuffer
void glBindBuffer (GLenum target, GLuint buffer);
#define glBindFramebuffer lge_BindFramebuffer
void glBindFramebuffer (GLenum target, GLuint framebuffer);
#define glBindRenderbuffer lge_BindRenderbuffer
void glBindRenderbuffer (GLenum target, GLuint renderbuffer);
#define glBindTexture lge_BindTexture
void glBindTexture (GLenum target, GLuint texture);
#define glBindVertexArray lge_BindVertexArray
void glBindVertexArray (GLuint array);
#define glBlendFunc lge_BlendFunc
void glBlendFunc (GLenum sfactor, GLenum dfactor);
#define glBufferData lge_BufferData
void glBufferData (GLenum target, GLsizeiptr size, const void *data, GLenum usage);
#define glBufferSubData lge_BufferSubData
void glBufferSubData (GLenum target, GLintptr offset, GLsizeiptr size, const void *data);
#define glCheckFramebufferStatus lge_CheckFramebufferStatus
GLenum glCheckFramebufferStatus (GLenum target);
#define glClear lge_Clear
void glClear (GLbitfield mask);
#define glClearColor lge_ClearColor
void glClearColor (GLfloat red, GLfloat green, GLfloat blue, GLfloat alpha);
#define glCompileShader lge_CompileShader
void glCompileShader (GLuint shader);
#define glCreateProgram lge_CreateProgram
GLuint glCreateProgram (void);
#define glCreateShader lge_CreateShader
GLuint glCreateShader (GLenum type);
#define glCullFace lge_CullFace
void glCullFace (GLenum mode);
#define glDeleteBuffers lge_DeleteBuffers
void glDeleteBuffers (GLsizei n, const GLuint *buffers);
#define glDeleteFramebuffers lge_DeleteFramebuffers
void glDeleteFramebuffers (GLsizei n, const GLuint *framebuffers);
#define glDeleteProgram lge_DeleteProgram
void glDeleteProgram (GLuint program);
#define glDeleteRenderbuffers lge_DeleteRenderbuffers
void glDeleteRenderbuffers (GLsizei n, const GLuint *renderbuffers);
#define glDeleteShader lge_DeleteShader
void glDeleteShader (GLuint shader);
#define glDeleteTextures lge_DeleteTextures
void glDeleteTextures (GLsizei n, const GLuint *textures);
#define glDeleteVertexArrays lge_DeleteVertexArrays
void glDeleteVertexArrays (GLsizei n, const GLuint *arrays);
#define glDepthFunc lge_DepthFunc
void glDepthFunc (GLenum func);
#define glDepthMask lge_DepthMask
void glDepthMask (GLboolean flag);
#define glDisable lge_Disable
void glDisable (GLenum cap);
#define glDisableVertexAttribArray lge_DisableVertexAttribArray
void glDisableVertexAttribArray (GLuint index);
#define glDrawArrays lge_DrawArrays
void glDrawArrays (GLenum mode, GLint first, GLsizei count);
#define glDrawElements lge_DrawElements
void glDrawElements (GLenum mode, GLsizei count, GLenum type, const void *indices);
#define glDrawElementsInstanced lge_DrawElementsInstanced
void glDrawElementsInstanced (GLenum mode, GLsizei count, GLenum type, const void *indices, GLsizei instancecount);
#define glEnable lge_Enable
void glEnable (GLenum cap);
#define glEnableVertexAttribArray lge_EnableVertexAttribArray
void glEnableVertexAttribArray (GLuint index);
#define glFinish lge_Finish
void glFinish (void);
#define glFramebufferRenderbuffer lge_FramebufferRenderbuffer
void glFramebufferRenderbuffer (GLenum target, GLenum attachment, GLenum renderbuffertarget, GLuint renderbuffer);
#define glFramebufferTexture2D lge_FramebufferTexture2D
void glFramebufferTexture2D (GLenum target, GLenum attachment, GLenum textarget, GLuint texture, GLint level);
#define glFrontFace lge_FrontFace
void glFrontFace (GLenum mode);
#define glGenBuffers lge_GenBuffers
void glGenBuffers (GLsizei n, GLuint *buffers);
#define glGenFramebuffers lge_GenFramebuffers
void glGenFramebuffers (GLsizei n, GLuint *framebuffers);
#define glGenRenderbuffers lge_GenRenderbuffers
void glGenRenderbuffers (GLsizei n, GLuint *renderbuffers);
#define glGenTextures lge_GenTextures
void glGenTextures (GLsizei n, GLuint *textures);
#define glGenVertexArrays lge_GenVertexArrays
void glGenVertexArrays (GLsizei n, GLuint *arrays);
#define glGenerateMipmap lge_GenerateMipmap
void glGenerateMipmap (GLenum target);
#define glGetError lge_GetError
GLenum glGetError (void);
#define glGetIntegerv lge_GetIntegerv
void glGetIntegerv (GLenum pname, GLint *data);
#define glGetProgramInfoLog lge_GetProgramInfoLog
void glGetProgramInfoLog (GLuint program, GLsizei bufSize, GLsizei *length, GLchar *infoLog);
#define glGetProgramiv lge_GetProgramiv
void glGetProgramiv (GLuint program, GLenum pname, GLint *params);
#define glGetShaderInfoLog lge_GetShaderInfoLog
void glGetShaderInfoLog (GLuint shader, GLsizei bufSize, GLsizei *length, GLchar *infoLog);
#define glGetShaderiv lge_GetShaderiv
void glGetShaderiv (GLuint shader, GLenum pname, GLint *params);
#define glGetString lge_GetString
const GLubyte *glGetString (GLenum name);
#define glGetUniformLocation lge_GetUniformLocation
GLint glGetUniformLocation (GLuint program, const GLchar *name);
#define glLinkProgram lge_LinkProgram
void glLinkProgram (GLuint program);
#define glPixelStorei lge_PixelStorei
void glPixelStorei (GLenum pname, GLint param);
#define glReadPixels lge_ReadPixels
void glReadPixels (GLint x, GLint y, GLsizei width, GLsizei height, GLenum format, GLenum type, void *pixels);
#define glRenderbufferStorage lge_RenderbufferStorage
void glRenderbufferStorage (GLenum target, GLenum internalformat, GLsizei width, GLsizei height);
#define glScissor lge_Scissor
void glScissor (GLint x, GLint y, GLsizei width, GLsizei height);
#define glShaderSource lge_ShaderSource
void glShaderSource (GLuint shader, GLsizei count, const GLchar *const*string, const GLint *length);
#define glTexImage2D lge_TexImage2D
void glTexImage2D (GLenum target, GLint level, GLint internalformat, GLsizei width, GLsizei height, GLint border, GLenum format, GLenum type, const void *pixels);
#define glTexImage3D lge_TexImage3D
void glTexImage3D (GLenum target, GLint level, GLint internalformat, GLsizei width, GLsizei height, GLsizei depth, GLint border, GLenum format, GLenum type, const void *pixels);
#define glTexParameteri lge_TexParameteri
void glTexParameteri (GLenum target, GLenum pname, GLint param);
#define glTexSubImage2D lge_TexSubImage2D
void glTexSubImage2D (GLenum target, GLint level, GLint xoffset, GLint yoffset, GLsizei width, GLsizei height, GLenum format, GLenum type, const void *pixels);
#define glUniform1f lge_Uniform1f
void glUniform1f (GLint location, GLfloat v0);
#define glUniform1i lge_Uniform1i
void glUniform1i (GLint location, GLint v0);
#define glUniform2f lge_Uniform2f
void glUniform2f (GLint location, GLfloat v0, GLfloat v1);
#define glUniform3f lge_Uniform3f
void glUniform3f (GLint location, GLfloat v0, GLfloat v1, GLfloat v2);
#define glUniform4f lge_Uniform4f
void glUniform4f (GLint location, GLfloat v0, GLfloat v1, GLfloat v2, GLfloat v3);
#define glUniformMatrix4fv lge_UniformMatrix4fv
void glUniformMatrix4fv (GLint location, GLsizei count, GLboolean transpose, const GLfloat *value);
#define glUseProgram lge_UseProgram
void glUseProgram (GLuint program);
#define glVertexAttribDivisor lge_VertexAttribDivisor
void glVertexAttribDivisor (GLuint index, GLuint divisor);
#define glVertexAttribIPointer lge_VertexAttribIPointer
void glVertexAttribIPointer (GLuint index, GLint size, GLenum type, GLsizei stride, const void *pointer);
#define glVertexAttribPointer lge_VertexAttribPointer
void glVertexAttribPointer (GLuint index, GLint size, GLenum type, GLboolean normalized, GLsizei stride, const void *pointer);
#define glViewport lge_Viewport
void glViewport (GLint x, GLint y, GLsizei width, GLsizei height);
struct SDL_Window;
struct SDL_GPUDevice;
struct SDL_GPUDevice *lge_open(struct SDL_Window *);
bool lge_present(struct SDL_Window *);
void lge_close(void);
