/* What the files of the Android shell share. */

#ifndef BOLTKIT_H
#define BOLTKIT_H

#include <android/native_window.h>
#include <stdint.h>

#include "bolt_mobile.h"

/* --- text.c: the system's fonts, laid out by HarfBuzz and drawn by FreeType --- */

/* Make the fonts in the file at `path` ones that text_font_open finds; their families, a line each,
 * or NULL. */
const char *text_font_register(const char *path);
int text_font_open(const char *name, float size, int weight, float tracking);
void text_font_metrics(int font, float *ascent, float *descent);
const bolt_line *text_shape(int font, const char *string);
int text_line_break(int font, const char *string, int start, float width);
void text_glyph_bounds(int font, int glyph, float scale, int *width, int *height, int *bearing_x,
                       int *bearing_y);
/* The glyph's coverage, a byte a pixel, top row first, in a buffer that lasts until the next call;
 * NULL if there is nothing to copy. */
const uint8_t *text_glyph_rasterize(int font, int glyph, float scale, int width, int height);

/* --- render.c: OpenGL ES 3 --- */

/* Draw into `window`, or into nothing if it is NULL. */
void render_set_window(ANativeWindow *window);
/* Make the context current. Returns 0 if there is none to be had. */
int render_current(void);
void *render_instances(void);
void render_glyph(const uint8_t *bitmap, int index, int x, int y, int width, int height);
void render_image(const uint8_t *pixels, int index, int x, int y, int width, int height);
void render_begin(float width, float height, float scale, int clear, uint32_t color);
void render_run(int first, int count, int x, int y, int width, int height, int backdrop);
void render_end(int count);

#endif
