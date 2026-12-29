/* almighty-bolt on a phone: what a native shell (Swift or Objective-C on iOS, Kotlin through JNI on
 * Android) calls, and what it has to provide.
 *
 * The library is Common Lisp, compiled ahead of time by ECL and linked into the app. The shell owns
 * the window, the thread and the run loop, and draws what the library says; the library owns the
 * app: what is on the screen, what a finger does to it, what the screen reader reads.
 *
 * Everything is to be called on the system's main thread. Sizes and places are in points (density-
 * independent pixels on Android) from the top left unless they say pixels. Offsets into text count
 * UTF-16 units, as UITextInput and InputConnection do; strings are UTF-8.
 *
 * One window at a time. */

#ifndef BOLT_MOBILE_H
#define BOLT_MOBILE_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* --- what the shell draws into --- */

#define BOLT_GLYPH_ATLAS_SIZE 1024 /* pixels square, one byte of coverage each */
#define BOLT_GLYPH_CAPACITY 4096   /* places in the glyph table */
#define BOLT_IMAGE_ATLAS_SIZE 2048 /* pixels square, premultiplied RGBA */
#define BOLT_IMAGE_CAPACITY 1024   /* places in the image table */
#define BOLT_TABLE_WIDTH 1024      /* places in a row of GLSL's table textures */
#define BOLT_INSTANCE_CAPACITY 65536
#define BOLT_INSTANCE_BYTES 32 /* float x, y, width, height, parameter; u32 colour, kind; float extra */

/* --- what the shell provides --- */

/* A string laid out as one line. The arrays are the shell's, and need only last until its next
 * call to shape. */
typedef struct bolt_line {
  int glyph_count;
  const int *glyphs;   /* the glyph's number in its font */
  const int *fonts;    /* the font it is in: another where the line's font lacks the character */
  const float *xs;     /* how far right of the line's start */
  const float *ys;     /* how far above its baseline */
  int caret_count;     /* the string's UTF-16 units, and one */
  const float *carets; /* how far along the caret is before each unit, and after the last */
  float width, ascent, descent;
} bolt_line;

/* What something that takes text holds, for the software keyboard. */
typedef struct bolt_text_input {
  int keyboard;   /* 0 default, 1 email, 2 number, 3 phone, 4 url, 5 decimal */
  int return_key; /* 0 default, 1 done, 2 go, 3 next, 4 search, 5 send */
  int secure, autocorrect;
  const char *text;
  int selection_start, selection_end;
  int revision; /* name it in bolt_host_text_edit */
  float caret_x, caret_y, caret_width, caret_height;
} bolt_text_input;

typedef struct bolt_callbacks {
  /* Nanoseconds on the clock that bolt_host_frame is stamped with. May be NULL. Any thread. */
  uint64_t (*now_ns)(void *userdata);
  /* Frames are wanted: run the display link until bolt_host_frame says no more are. Any thread. */
  void (*request_frame)(void *userdata);

  /* Text. A font is a number from 0; "System" and "System Mono" name the system's own. */
  int (*font_open)(void *userdata, const char *name, float size, int weight, float tracking);
  void (*font_metrics)(void *userdata, int font, float *ascent, float *descent);
  const bolt_line *(*shape)(void *userdata, int font, const char *string);
  /* Where the line that begins at `start` ends, if no wider than `width`. */
  int (*line_break)(void *userdata, int font, const char *string, int start, float width);
  /* A glyph's bitmap at `scale` pixels a point: its size (0 if it marks nothing), and how far right
   * of the pen and above the baseline its top left is, all in pixels. */
  void (*glyph_bounds)(void *userdata, int font, int glyph, float scale, int *width, int *height,
                       int *bearing_x, int *bearing_y);
  /* Draw it into the glyph texture there, and keep that box as place `index`. */
  void (*glyph_draw)(void *userdata, int font, int glyph, float scale, int index, int x, int y,
                     int width, int height);
  void (*glyphs_reset)(void *userdata);

  /* Images: copy the premultiplied RGBA pixels into the image texture and keep the box. */
  void (*image_draw)(void *userdata, int index, int x, int y, int width, int height,
                     const uint8_t *pixels);
  void (*images_reset)(void *userdata);

  /* A frame. `instances` is BOLT_INSTANCE_CAPACITY times BOLT_INSTANCE_BYTES, written before
   * frame_begin; each run is drawn cut to its rectangle, in pixels. A run with `backdrop` starts
   * with a blur of what is under it: what has been drawn so far is copied first into the texture
   * the shader's `backdrop` reads, with its smaller copies (mipmaps). */
  void *(*instances)(void *userdata);
  void (*frame_begin)(void *userdata, float width, float height, float scale, int clear,
                      uint32_t clear_color /* 0xRRGGBBAA */);
  void (*draw_run)(void *userdata, int first, int count, int x, int y, int width, int height,
                   int backdrop);
  void (*frame_end)(void *userdata, int count);

  /* The system. */
  void (*haptic)(void *userdata, int kind); /* 0 selection, 1 light, 2 medium, 3 heavy,
                                               4 success, 5 warning, 6 error */
  const char *(*clipboard_get)(void *userdata); /* NULL if it holds no text */
  void (*clipboard_set)(void *userdata, const char *string);
  /* What the system shows over the app, modally. Each with a `token` is answered, once, with
   * bolt_host_answer. */
  /* `types`: the extensions allowed, spaces between. Answer: the path of the file. */
  void (*choose_file)(void *userdata, int token, int save, const char *types, const char *name);
  /* Answer: the path of a copy of the picture. */
  void (*choose_photo)(void *userdata, int token);
  void (*share)(void *userdata, const char *text, const char *url); /* either may be "" */
  /* `buttons` a line each; `destructive` the number of the one to mark, or -1. Answer: the number of
   * the button pressed, in digits. */
  void (*alert)(void *userdata, int token, const char *title, const char *message,
                const char *buttons, int destructive);
  /* The date to show, or zeros for today. Answer: "2026-12-29". */
  void (*pick_date)(void *userdata, int token, int year, int month, int day);
  /* Show `url` until it redirects to an address of `scheme`. Answer: that address. */
  void (*web_sign_in)(void *userdata, int token, const char *url, const char *scheme);
  void (*text_input)(void *userdata, const bolt_text_input *input); /* NULL: hide the keyboard */
  void (*announce)(void *userdata, const char *string);
  void (*accessibility_changed)(void *userdata); /* ask again with bolt_a11y_sync */

  /* The app's files. */
  /* The picture in the file at `path`: its size in pixels and, in `pixels`, premultiplied sRGB
   * RGBA, row by row from the top, turned the way the file says it is to be seen (EXIF). The pixels
   * are the shell's, and need only last until its next call here. Returns 0 if it cannot be
   * read. */
  int (*image_read)(void *userdata, const char *path, int *width, int *height,
                    const uint8_t **pixels);
  /* Make the fonts in the file at `path` ones that font_open finds by their families' names.
   * Returns those names, a line each, which need last only until the next call here, or NULL if the
   * file cannot be read as fonts. */
  const char *(*font_register)(void *userdata, const char *path);
} bolt_callbacks;

/* --- what the shell calls --- */

typedef int bolt_host; /* 0 is none */

/* Start the Lisp. Once, before anything else. Returns 0 if it could not. */
int bolt_runtime_init(int argc, char **argv);
void bolt_runtime_shutdown(void);

/* For a build being worked on, called now and then: load the .lisp files in `directory`, in their
 * names' order, delete them, and, if any loaded, make the open app again with what its session-let
 * keeps. Returns how many loaded, or -1. Whoever can write there can run any code in the app, so
 * turn it on only in a build of your own, on a directory only you write to. */
int bolt_dev_reload(const char *directory);

/* Where the files an app carries are, which bolt:resource names them from: on iOS the app bundle's
 * resources, on Android the directory the package's assets were unpacked into. After
 * bolt_runtime_init and before bolt_host_create. */
void bolt_set_resource_directory(const char *directory);

/* Open the app registered as `app_name`, drawn at `scale` pixels a point. The callbacks are copied. */
bolt_host bolt_host_create(const char *app_name, const bolt_callbacks *callbacks, void *userdata,
                           float scale);
void bolt_host_destroy(bolt_host host);

void bolt_host_resize(bolt_host host, float width, float height, float scale);
/* The safe area, and how much of the bottom the keyboard covers: as it moves, each step. */
void bolt_host_set_insets(bolt_host host, float top, float right, float bottom, float left,
                          float keyboard);
void bolt_host_set_traits(bolt_host host, int dark, float font_scale, int reduced_motion,
                          int high_contrast);

/* phase: 0 began, 1 moved, 2 ended, 3 cancelled. pointer_kind: 0 touch, 1 mouse, 2 stylus.
 * `id` names the finger while it is down, and is not negative. */
void bolt_host_touch(bolt_host host, int phase, int id, float x, float y, int pointer_kind,
                     float pressure);
/* A hardware keyboard's key: its character, or AppKit's code point for one that has none (0xF700 up,
 * and so on; src/event.lisp). modifiers: 1 shift, 2 control, 4 alt, 8 super. */
void bolt_host_key(bolt_host host, int down, uint32_t key, int modifiers);
/* Text typed where the caret is. */
void bolt_host_text(bolt_host host, const char *string);
/* `string` in place of start..end of the text at `revision`, and the selection after. Dropped if the
 * field's text has changed since. */
void bolt_host_text_edit(bolt_host host, int revision, int start, int end, const char *string,
                         int selection_start, int selection_end);
/* What an input method is composing. kind: 0 changed, 1 committed. */
void bolt_host_composition(bolt_host host, int kind, const char *string, int selection_start,
                           int selection_length);
/* The system's back gesture. phase: 0 began, 1 changed, 2 committed, 3 cancelled. edge: 0 left,
 * 1 right. */
void bolt_host_back_gesture(bolt_host host, int phase, float progress, int edge);
/* Whether the frame last made would take the back gesture. Where it would not, the shell is to leave
 * the gesture to the system (Android: unregister its callback, so that the system shows where back
 * leads). */
int bolt_host_takes_back(bolt_host host);
/* 0 foreground, 1 background, 2 inactive, 3 memory warning, 4 terminate. */
void bolt_host_lifecycle(bolt_host host, int state);
/* The answer to what was shown with `token`, or NULL if the person cancelled. */
void bolt_host_answer(bolt_host host, int token, const char *answer);

/* Make and draw a frame, for the display's time `timestamp_ns` (0 to use now_ns). Returns 1 if
 * another is wanted, 0 if the display link can stop. */
int bolt_host_frame(bolt_host host, uint64_t timestamp_ns);
/* The Metal Shading Language source of the shader that draws the instances, for an iOS shell to
 * compile: vertex function rect_vertex, fragment function rect_fragment, buffers 0 (instances), 1
 * (viewport in points, scale, 1 / image texture size), 2 and 3 (a float4 of left, top, right, bottom
 * texture coordinates per glyph place and per image place), textures 0 (glyphs, R8) and 1 (images,
 * RGBA8), blended as premultiplied "source over". */
const char *bolt_msl_source(void);

/* The same shader in GLSL ES 3.00, for an Android shell: stage 0 the vertex shader, 1 the fragment
 * shader. Attributes at locations 0 (vec4 rect), 1 (float parameter), 2 (uint colour), 3 (uint
 * kind) and 4 (float extra), one of each an instance; uniforms viewport, frame_scale,
 * image_inv_size, and the samplers atlas, images, glyph_uvs and image_uvs, the last two RGBA32F
 * textures BOLT_TABLE_WIDTH wide of a box for each place. */
const char *bolt_glsl_source(int stage);

/* A hash of what the last frame drew, for tests. */
uint64_t bolt_host_frame_hash(bolt_host host);

/* --- the screen reader --- */

typedef struct bolt_a11y_node {
  int id;     /* the same for the same thing from frame to frame */
  int parent; /* 0 for none */
  const char *role;
  const char *label;
  const char *value;
  int flags; /* 1 enabled, 2 focused, 4 selected, 8 expanded, 16 collapsed, 32 read out when it
                changes */
  float x, y, width, height;
  const char *identifier; /* the widget's :id, or "" */
} bolt_a11y_node;

/* Read the screen: returns how many nodes there are, parents before their children. */
int bolt_a11y_sync(bolt_host host);
/* Node `index` of the last sync; its strings last until the next. Returns 0 if there is none. */
int bolt_a11y_item(bolt_host host, int index, bolt_a11y_node *node);
/* action: 0 press, 1 expand, 2 collapse, 3 open its menu, 4 increment, 5 decrement, 6 set its text
 * to `string`. Returns 1 if it was done. */
int bolt_a11y_perform(bolt_host host, int id, int action, const char *string);

#ifdef __cplusplus
}
#endif

#endif
