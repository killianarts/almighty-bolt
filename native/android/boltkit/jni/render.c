/* What the library says to draw, drawn with OpenGL ES 3.0: the pipeline of
 * src/render/gl/rect-pipeline.lisp, with the same shader (bolt_glsl_source) and textures. */

#include <EGL/egl.h>
#include <EGL/eglext.h>
#include <GLES3/gl3.h>
#include <android/log.h>
#include <stdlib.h>
#include <string.h>

#include "boltkit.h"

#define LOGE(...) __android_log_print(ANDROID_LOG_ERROR, "BoltKit", __VA_ARGS__)
#define MAX_RUNS 4096

typedef struct {
  int first, count, x, y, width, height, backdrop;
} Run;

static EGLDisplay display;
static EGLConfig config;
static EGLContext context;
static EGLSurface offscreen, onscreen; /* onscreen only while there is a window */

static GLuint program, vertices, buffer, glyphs, images, glyph_places, image_places;
/* A copy of the frame so far, which a backdrop blur reads, the framebuffer it is copied through,
 * and the size it has. */
static GLuint backdrop, backdrop_target;
static EGLint backdrop_wide, backdrop_high;
static GLint viewport_at, frame_scale_at;
static uint8_t *instances;

static Run runs[MAX_RUNS];
static int run_count;
static float points_wide, points_high, frame_scale;
static int clear;
static uint32_t clear_color;

static GLuint compile(GLenum stage, const char *source) {
  GLuint shader = glCreateShader(stage);
  GLint done = 0;
  glShaderSource(shader, 1, &source, NULL);
  glCompileShader(shader);
  glGetShaderiv(shader, GL_COMPILE_STATUS, &done);
  if (!done) {
    char log[1024] = "";
    glGetShaderInfoLog(shader, sizeof log, NULL, log);
    LOGE("the shader did not compile: %s", log);
  }
  return shader;
}

static GLuint texture(int unit, GLenum format, int width, int height, GLint filter) {
  GLuint name = 0;
  glGenTextures(1, &name);
  glActiveTexture(GL_TEXTURE0 + (GLenum)unit);
  glBindTexture(GL_TEXTURE_2D, name);
  glTexStorage2D(GL_TEXTURE_2D, 1, format, width, height);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, filter);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, filter);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
  return name;
}

static void set_up(void) {
  GLuint vertex = compile(GL_VERTEX_SHADER, bolt_glsl_source(0));
  GLuint fragment = compile(GL_FRAGMENT_SHADER, bolt_glsl_source(1));
  GLint done = 0;
  program = glCreateProgram();
  glAttachShader(program, vertex);
  glAttachShader(program, fragment);
  glLinkProgram(program);
  glDeleteShader(vertex);
  glDeleteShader(fragment);
  glGetProgramiv(program, GL_LINK_STATUS, &done);
  if (!done) {
    char log[1024] = "";
    glGetProgramInfoLog(program, sizeof log, NULL, log);
    LOGE("the shader did not link: %s", log);
  }
  glUseProgram(program);
  viewport_at = glGetUniformLocation(program, "viewport");
  frame_scale_at = glGetUniformLocation(program, "frame_scale");
  glUniform1f(glGetUniformLocation(program, "image_inv_size"), 1.0f / BOLT_IMAGE_ATLAS_SIZE);
  glUniform1i(glGetUniformLocation(program, "atlas"), 0);
  glUniform1i(glGetUniformLocation(program, "images"), 1);
  glUniform1i(glGetUniformLocation(program, "glyph_uvs"), 2);
  glUniform1i(glGetUniformLocation(program, "image_uvs"), 3);
  glUniform1i(glGetUniformLocation(program, "backdrop"), 4);

  glPixelStorei(GL_UNPACK_ALIGNMENT, 1);
  glyphs = texture(0, GL_R8, BOLT_GLYPH_ATLAS_SIZE, BOLT_GLYPH_ATLAS_SIZE, GL_NEAREST);
  images = texture(1, GL_RGBA8, BOLT_IMAGE_ATLAS_SIZE, BOLT_IMAGE_ATLAS_SIZE, GL_LINEAR);
  glyph_places = texture(2, GL_RGBA32F, BOLT_TABLE_WIDTH,
                         (BOLT_GLYPH_CAPACITY + BOLT_TABLE_WIDTH - 1) / BOLT_TABLE_WIDTH,
                         GL_NEAREST);
  image_places = texture(3, GL_RGBA32F, BOLT_TABLE_WIDTH,
                         (BOLT_IMAGE_CAPACITY + BOLT_TABLE_WIDTH - 1) / BOLT_TABLE_WIDTH,
                         GL_NEAREST);

  glGenFramebuffers(1, &backdrop_target);
  glGenTextures(1, &backdrop);
  glActiveTexture(GL_TEXTURE4);
  glBindTexture(GL_TEXTURE_2D, backdrop);
  /* Between its smaller copies, which a wide blur reads. */
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR_MIPMAP_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);

  glGenVertexArrays(1, &vertices);
  glBindVertexArray(vertices);
  glGenBuffers(1, &buffer);
  glBindBuffer(GL_ARRAY_BUFFER, buffer);
  GLuint i;
  for (i = 0; i < 5; i++) {
    glEnableVertexAttribArray(i);
    glVertexAttribDivisor(i, 1);
  }
  glEnable(GL_BLEND);
  glBlendFunc(GL_ONE, GL_ONE_MINUS_SRC_ALPHA);
}

static int create_context(void) {
  static const EGLint wanted[] = {EGL_RENDERABLE_TYPE, EGL_OPENGL_ES3_BIT_KHR,
                                  EGL_SURFACE_TYPE,    EGL_WINDOW_BIT | EGL_PBUFFER_BIT,
                                  EGL_RED_SIZE,        8,
                                  EGL_GREEN_SIZE,      8,
                                  EGL_BLUE_SIZE,       8,
                                  EGL_NONE};
  static const EGLint version[] = {EGL_CONTEXT_CLIENT_VERSION, 3, EGL_NONE};
  static const EGLint small[] = {EGL_WIDTH, 1, EGL_HEIGHT, 1, EGL_NONE};
  EGLint count = 0;

  display = eglGetDisplay(EGL_DEFAULT_DISPLAY);
  if (!eglInitialize(display, NULL, NULL) ||
      !eglChooseConfig(display, wanted, &config, 1, &count) || !count) {
    LOGE("no OpenGL ES 3 here: %#x", eglGetError());
    return 0;
  }
  context = eglCreateContext(display, config, EGL_NO_CONTEXT, version);
  offscreen = eglCreatePbufferSurface(display, config, small);
  if (context == EGL_NO_CONTEXT || !eglMakeCurrent(display, offscreen, offscreen, context)) {
    LOGE("no context: %#x", eglGetError());
    return 0;
  }
  instances = malloc((size_t)BOLT_INSTANCE_CAPACITY * BOLT_INSTANCE_BYTES);
  set_up();
  return 1;
}

int render_current(void) {
  if (!context)
    return create_context();
  EGLSurface surface = onscreen ? onscreen : offscreen;
  if (eglGetCurrentContext() == context && eglGetCurrentSurface(EGL_DRAW) == surface)
    return 1;
  return eglMakeCurrent(display, surface, surface, context);
}

void render_set_window(ANativeWindow *window) {
  if (!render_current())
    return;
  if (onscreen) {
    eglMakeCurrent(display, offscreen, offscreen, context);
    eglDestroySurface(display, onscreen);
    onscreen = EGL_NO_SURFACE;
  }
  if (window) {
    onscreen = eglCreateWindowSurface(display, config, window, NULL);
    if (onscreen == EGL_NO_SURFACE)
      LOGE("no surface: %#x", eglGetError());
    else
      render_current();
  }
}

void *render_instances(void) {
  render_current();
  return instances;
}

/* The box of place `index`, in the table texture bound to `unit`, as parts of an atlas `size` wide. */
static void place(int unit, GLuint table, int index, int x, int y, int width, int height,
                  float size) {
  float box[4] = {x / size, y / size, (x + width) / size, (y + height) / size};
  glActiveTexture(GL_TEXTURE0 + (GLenum)unit);
  glBindTexture(GL_TEXTURE_2D, table);
  glTexSubImage2D(GL_TEXTURE_2D, 0, index % BOLT_TABLE_WIDTH, index / BOLT_TABLE_WIDTH, 1, 1,
                  GL_RGBA, GL_FLOAT, box);
}

void render_glyph(const uint8_t *bitmap, int index, int x, int y, int width, int height) {
  if (!render_current() || !bitmap)
    return;
  glActiveTexture(GL_TEXTURE0);
  glBindTexture(GL_TEXTURE_2D, glyphs);
  glTexSubImage2D(GL_TEXTURE_2D, 0, x, y, width, height, GL_RED, GL_UNSIGNED_BYTE, bitmap);
  place(2, glyph_places, index, x, y, width, height, BOLT_GLYPH_ATLAS_SIZE);
}

void render_image(const uint8_t *pixels, int index, int x, int y, int width, int height) {
  if (!render_current())
    return;
  glActiveTexture(GL_TEXTURE1);
  glBindTexture(GL_TEXTURE_2D, images);
  glTexSubImage2D(GL_TEXTURE_2D, 0, x, y, width, height, GL_RGBA, GL_UNSIGNED_BYTE, pixels);
  place(3, image_places, index, x, y, width, height, BOLT_IMAGE_ATLAS_SIZE);
}

void render_begin(float width, float height, float scale, int cleared, uint32_t color) {
  points_wide = width;
  points_high = height;
  frame_scale = scale;
  clear = cleared;
  clear_color = color;
  run_count = 0;
}

void render_run(int first, int count, int x, int y, int width, int height, int copy) {
  if (run_count < MAX_RUNS && count > 0 && width > 0 && height > 0)
    runs[run_count++] = (Run){first, count, x, y, width, height, copy};
}

/* The frame drawn so far, `wide` by `high`, in the texture that a blur reads, with its mipmaps. */
static void copy_backdrop(EGLint wide, EGLint high) {
  glActiveTexture(GL_TEXTURE4);
  glBindTexture(GL_TEXTURE_2D, backdrop);
  glBindFramebuffer(GL_DRAW_FRAMEBUFFER, backdrop_target);
  if (wide != backdrop_wide || high != backdrop_high) {
    glTexImage2D(GL_TEXTURE_2D, 0, GL_RGB8, wide, high, 0, GL_RGB, GL_UNSIGNED_BYTE, NULL);
    glFramebufferTexture2D(GL_DRAW_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, backdrop, 0);
    backdrop_wide = wide;
    backdrop_high = high;
  }
  /* A blit, not glCopyTexImage2D, which the emulator fills with black from a window. It is cut to
   * the scissor, so there is none for it. */
  glDisable(GL_SCISSOR_TEST);
  glBlitFramebuffer(0, 0, wide, high, 0, 0, wide, high, GL_COLOR_BUFFER_BIT, GL_NEAREST);
  glEnable(GL_SCISSOR_TEST);
  glBindFramebuffer(GL_DRAW_FRAMEBUFFER, 0);
  glGenerateMipmap(GL_TEXTURE_2D);
}

void render_end(int count) {
  EGLint wide = 0, high = 0;
  int i;

  if (!onscreen || !render_current())
    return;
  eglQuerySurface(display, onscreen, EGL_WIDTH, &wide);
  eglQuerySurface(display, onscreen, EGL_HEIGHT, &high);
  glViewport(0, 0, wide, high);
  glDisable(GL_SCISSOR_TEST);
  if (clear)
    glClearColor(((clear_color >> 24) & 255) / 255.0f, ((clear_color >> 16) & 255) / 255.0f,
                 ((clear_color >> 8) & 255) / 255.0f, (clear_color & 255) / 255.0f);
  else
    glClearColor(0, 0, 0, 0);
  glClear(GL_COLOR_BUFFER_BIT);

  glUseProgram(program);
  glUniform2f(viewport_at, points_wide, points_high);
  glUniform1f(frame_scale_at, frame_scale);
  glBindVertexArray(vertices);
  glBindBuffer(GL_ARRAY_BUFFER, buffer);
  glBufferData(GL_ARRAY_BUFFER, (GLsizeiptr)count * BOLT_INSTANCE_BYTES, instances,
               GL_STREAM_DRAW);
  glEnable(GL_SCISSOR_TEST);
  for (i = 0; i < run_count; i++) {
    Run run = runs[i];
    if (run.backdrop)
      copy_backdrop(wide, high);
    /* OpenGL ES 3.0 cannot start drawing at an instance, so the buffer is read from there. */
    const char *at = (const char *)0 + (size_t)run.first * BOLT_INSTANCE_BYTES;
    glVertexAttribPointer(0, 4, GL_FLOAT, GL_FALSE, BOLT_INSTANCE_BYTES, at);
    glVertexAttribPointer(1, 1, GL_FLOAT, GL_FALSE, BOLT_INSTANCE_BYTES, at + 16);
    glVertexAttribIPointer(2, 1, GL_UNSIGNED_INT, BOLT_INSTANCE_BYTES, at + 20);
    glVertexAttribIPointer(3, 1, GL_UNSIGNED_INT, BOLT_INSTANCE_BYTES, at + 24);
    glVertexAttribPointer(4, 1, GL_FLOAT, GL_FALSE, BOLT_INSTANCE_BYTES, at + 28);
    glScissor(run.x, high - run.y - run.height, run.width, run.height);
    glDrawArraysInstanced(GL_TRIANGLE_STRIP, 0, 4, run.count);
  }
  if (!eglSwapBuffers(display, onscreen))
    LOGE("the frame was not shown: %#x", eglGetError());
}
