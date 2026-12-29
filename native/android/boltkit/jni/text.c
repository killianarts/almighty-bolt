/* Text on Android. The system says which font file draws what (AFontMatcher, with its fallbacks for
 * scripts and emoji); HarfBuzz lays a line out; ICU, from the system too, says which way each part
 * runs and where a line may break; FreeType draws a glyph's coverage, and HarfBuzz's rasterizer a
 * color glyph's, which FreeType cannot. A font file of the app's own is not one the system can be
 * told of, so those are kept here, and asked for before the system's. */

#include <android/font.h>
#include <android/font_matcher.h>
#include <android/log.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>

#include <hb-ot.h>
#include <hb-raster.h>
#include <hb.h>

#include <ft2build.h>
#include FT_FREETYPE_H
#include FT_BBOX_H
#include FT_MULTIPLE_MASTERS_H
#include FT_OUTLINE_H

#include <unicode/ubidi.h>
#include <unicode/ubrk.h>

#include "boltkit.h"

/* Empty pixels kept round a glyph, as +glyph-padding+ in src/text/common.lisp. */
#define PADDING 2
#define WEIGHT_TAG HB_TAG('w', 'g', 'h', 't')

#define LOGE(...) __android_log_print(ANDROID_LOG_ERROR, "BoltKit", __VA_ARGS__)

/* A face of a font file, at one weight if the file holds many. */
typedef struct {
  char *path;
  int index;
  float weight; /* on the wght axis, or 0 if it has none */
  hb_font_t *hb;
  float upem;
  FT_Face ft;
  int color;
} Typeface;

/* What the library knows by a number. */
typedef struct {
  int typeface;
  float size, tracking;
  int weight;
  int own;         /* the typeface is from a file of the app's, which lacks what it lacks */
  char family[64]; /* where to look for what the typeface lacks */
} Font;

/* A face of a font file of the app's own, under the family it names. */
typedef struct {
  char *family, *path;
  int index;
  float weight, width;
  int italic, variable; /* variable: any weight it is asked for */
} Face;

static Typeface *typefaces;
static int typeface_count, typeface_room;
static Font *fonts;
static int font_count, font_room;
static Face *faces;
static int face_count, face_room;
static FT_Library freetype;
static AFontMatcher *matcher;

/* --- memory --- */

static void *grow(void *items, int *room, int needed, size_t size) {
  if (needed <= *room)
    return items;
  int to = *room ? *room : 16;
  while (to < needed)
    to *= 2;
  items = realloc(items, (size_t)to * size);
  if (!items)
    abort();
  *room = to;
  return items;
}

/* --- fonts --- */

/* The face `index` of the file at `path`, at `weight`. `font`, if it is the system's, says what
 * its other axes are to be. */
static int open_typeface(const char *path, int index, int weight, const AFont *font) {
  hb_blob_t *blob;
  hb_face_t *face;
  hb_ot_var_axis_info_t axis;
  float along = 0;
  int i;

  for (i = 0; i < typeface_count; i++)
    if (typefaces[i].index == index && !strcmp(typefaces[i].path, path) &&
        (typefaces[i].weight == 0 || typefaces[i].weight == (float)weight))
      return i;

  blob = hb_blob_create_from_file_or_fail(path);
  if (!blob) {
    LOGE("cannot read the font %s", path);
    return -1;
  }
  face = hb_face_create(blob, (unsigned)index);
  hb_blob_destroy(blob);
  if (hb_ot_var_find_axis_info(face, WEIGHT_TAG, &axis))
    along = (float)weight;

  typefaces = grow(typefaces, &typeface_room, typeface_count + 1, sizeof *typefaces);
  Typeface *t = &typefaces[typeface_count];
  memset(t, 0, sizeof *t);
  t->path = strdup(path);
  t->index = index;
  t->weight = along;
  t->upem = (float)hb_face_get_upem(face);
  t->color = hb_ot_color_has_paint(face) || hb_ot_color_has_layers(face);
  t->hb = hb_font_create(face);
  hb_face_destroy(face);

  /* The axes the system says, and the weight asked for. */
  size_t axes = font ? AFont_getAxisCount(font) : 0;
  hb_variation_t variations[16];
  unsigned count = 0;
  for (i = 0; i < (int)axes && count < 15; i++) {
    hb_tag_t tag = AFont_getAxisTag(font, (uint32_t)i);
    if (tag != WEIGHT_TAG)
      variations[count++] = (hb_variation_t){tag, AFont_getAxisValue(font, (uint32_t)i)};
  }
  if (along != 0)
    variations[count++] = (hb_variation_t){WEIGHT_TAG, along};
  hb_font_set_variations(t->hb, variations, count);

  if (!freetype)
    FT_Init_FreeType(&freetype);
  if (FT_New_Face(freetype, path, index, &t->ft))
    t->ft = NULL;
  if (t->ft && FT_HAS_MULTIPLE_MASTERS(t->ft) && count) {
    FT_MM_Var *mm;
    if (!FT_Get_MM_Var(t->ft, &mm)) {
      FT_Fixed at[32];
      unsigned n = mm->num_axis < 32 ? mm->num_axis : 32, a, v;
      for (a = 0; a < n; a++) {
        at[a] = mm->axis[a].def;
        for (v = 0; v < count; v++)
          if (variations[v].tag == mm->axis[a].tag) {
            FT_Fixed value = (FT_Fixed)lroundf(variations[v].value * 65536.0f);
            at[a] = value < mm->axis[a].minimum   ? mm->axis[a].minimum
                    : value > mm->axis[a].maximum ? mm->axis[a].maximum
                                                  : value;
          }
      }
      FT_Set_Var_Design_Coordinates(t->ft, n, at);
      FT_Done_MM_Var(freetype, mm);
    }
  }
  return typeface_count++;
}

static int number_of_font(int typeface, float size, float tracking, int weight,
                          const char *family, int own) {
  int i;
  for (i = 0; i < font_count; i++)
    if (fonts[i].typeface == typeface && fonts[i].size == size && fonts[i].tracking == tracking &&
        fonts[i].weight == weight && fonts[i].own == own && !strcmp(fonts[i].family, family))
      return i;
  fonts = grow(fonts, &font_room, font_count + 1, sizeof *fonts);
  Font *f = &fonts[font_count];
  f->typeface = typeface;
  f->size = size;
  f->tracking = tracking;
  f->weight = weight;
  f->own = own;
  strlcpy(f->family, family, sizeof f->family);
  return font_count++;
}

/* The system's font for the start of `text`, and in `run` how much of it that font covers. */
static int match(const char *family, int weight, const uint16_t *text, int length, int *run) {
  if (!matcher)
    matcher = AFontMatcher_create();
  AFontMatcher_setStyle(matcher, (uint16_t)weight, false);
  uint32_t covered = 0;
  AFont *font = AFontMatcher_match(matcher, family, text, (uint32_t)length, &covered);
  int typeface = open_typeface(AFont_getFontFilePath(font), (int)AFont_getCollectionIndex(font),
                               weight, font);
  AFont_close(font);
  if (run)
    *run = covered ? (int)covered : length;
  return typeface;
}

/* The families Android names, for the names a theme may give. Any other name is asked for as it
 * is, and the system gives its own where it has no such family. */
static const char *family_of(const char *name) {
  if (!strcasecmp(name, "System"))
    return "sans-serif";
  if (strcasestr(name, "mono") || !strcasecmp(name, "Courier") || !strcasecmp(name, "Menlo") ||
      !strcasecmp(name, "Monaco"))
    return "monospace";
  if (strcasestr(name, "times") || !strcasecmp(name, "Georgia"))
    return "serif";
  return name;
}

/* The family the face is in, as a font is asked for by. */
static int family_name(hb_face_t *face, char *name, unsigned room) {
  static const hb_ot_name_id_t ids[] = {HB_OT_NAME_ID_TYPOGRAPHIC_FAMILY,
                                        HB_OT_NAME_ID_FONT_FAMILY};
  int i;
  for (i = 0; i < 2; i++) {
    unsigned length = room;
    if (hb_ot_name_get_utf8(face, ids[i], hb_language_from_string("en", -1), &length, name))
      return 1;
  }
  return 0;
}

static void keep_face(const char *family, const char *path, int index, hb_face_t *face) {
  hb_font_t *font = hb_font_create(face);
  hb_ot_var_axis_info_t axis;
  int i;
  for (i = 0; i < face_count; i++)
    if (faces[i].index == index && !strcmp(faces[i].path, path))
      break;
  if (i == face_count) {
    faces = grow(faces, &face_room, face_count + 1, sizeof *faces);
    faces[i] = (Face){strdup(family), strdup(path), index, 0, 0, 0, 0};
    face_count++;
  }
  faces[i].weight = hb_style_get_value(font, HB_STYLE_TAG_WEIGHT);
  faces[i].width = hb_style_get_value(font, HB_STYLE_TAG_WIDTH);
  faces[i].italic = hb_style_get_value(font, HB_STYLE_TAG_ITALIC) != 0 ||
                    hb_style_get_value(font, HB_STYLE_TAG_SLANT_ANGLE) != 0;
  faces[i].variable = hb_ot_var_find_axis_info(face, WEIGHT_TAG, &axis);
  hb_font_destroy(font);
}

const char *text_font_register(const char *path) {
  static char *names;
  static int room;
  int length = 0;
  hb_blob_t *blob = hb_blob_create_from_file_or_fail(path);
  if (!blob)
    return NULL;
  unsigned i, count = hb_face_count(blob);
  for (i = 0; i < count; i++) {
    char family[128];
    hb_face_t *face = hb_face_create(blob, i);
    if (hb_face_get_glyph_count(face) && family_name(face, family, sizeof family)) {
      keep_face(family, path, (int)i, face);
      /* Each family once: the list is of lines. */
      const char *at = length ? strstr(names, family) : NULL;
      size_t size = strlen(family);
      if (!at || (at != names && at[-1] != '\n') || (at[size] && at[size] != '\n')) {
        names = grow(names, &room, length + (int)size + 2, 1);
        if (length)
          names[length++] = '\n';
        memcpy(names + length, family, size + 1);
        length += (int)size;
      }
    }
    hb_face_destroy(face);
  }
  hb_blob_destroy(blob);
  return length ? names : NULL;
}

/* The app's own face of the family `name`: an upright one if there is one, then the nearest in
 * width, then in weight. -1 if the app has no such family. */
static int own_face(const char *name, int weight) {
  float nearest = 0;
  int i, best = -1;
  for (i = 0; i < face_count; i++) {
    if (strcasecmp(faces[i].family, name))
      continue;
    float distance = 100000.0f * faces[i].italic + 100.0f * fabsf(faces[i].width - 100) +
                     (faces[i].variable ? 0 : fabsf(faces[i].weight - weight));
    if (best < 0 || distance < nearest) {
      best = i;
      nearest = distance;
    }
  }
  return best;
}

int text_font_open(const char *name, float size, int weight, float tracking) {
  static const uint16_t a = 'a';
  const char *family = family_of(name);
  int own = own_face(name, weight);
  if (own >= 0) {
    int typeface = open_typeface(faces[own].path, faces[own].index, weight, NULL);
    if (typeface >= 0)
      return number_of_font(typeface, size, tracking, weight, family, 1);
  }
  int typeface = match(family, weight, &a, 1, NULL);
  return number_of_font(typeface < 0 ? 0 : typeface, size, tracking, weight, family, 0);
}

static void extents(int font, float *ascent, float *descent) {
  const Font *f = &fonts[font];
  const Typeface *t = &typefaces[f->typeface];
  hb_font_extents_t e;
  hb_font_get_h_extents(t->hb, &e);
  *ascent = e.ascender * f->size / t->upem;
  *descent = -e.descender * f->size / t->upem;
}

void text_font_metrics(int font, float *ascent, float *descent) {
  extents(font, ascent, descent);
}

/* --- a line --- */

typedef struct {
  int start, length, font;
  hb_script_t script;
} Item;

static struct {
  uint16_t *text, *shaped; /* the string, and it with what draws nothing made spaces */
  float *carets, *advances;
  uint8_t *grapheme; /* true where a grapheme begins */
  int units, unit_room;
  int *glyphs, *fonts;
  float *xs, *ys;
  int glyph_count, glyph_room;
  Item *items;
  int item_count, item_room;
  bolt_line line;
} out;

static int terminator(uint16_t c) {
  return c == '\n' || c == '\r' || c == 0x2028 || c == 0x2029;
}

/* `string`, which is UTF-8, as UTF-16 in out.text. */
static void decode(const char *string) {
  size_t bytes = strlen(string);
  if ((int)bytes + 1 > out.unit_room) {
    out.unit_room = (int)bytes + 64;
    out.text = realloc(out.text, (size_t)out.unit_room * sizeof *out.text);
    out.shaped = realloc(out.shaped, (size_t)out.unit_room * sizeof *out.shaped);
    out.carets = realloc(out.carets, (size_t)(out.unit_room + 1) * sizeof *out.carets);
    out.advances = realloc(out.advances, (size_t)out.unit_room * sizeof *out.advances);
    out.grapheme = realloc(out.grapheme, (size_t)out.unit_room + 1);
  }
  const uint8_t *p = (const uint8_t *)string, *end = p + bytes;
  int n = 0;
  while (p < end) {
    uint32_t c = *p++;
    int more = c >= 0xF0 ? 3 : c >= 0xE0 ? 2 : c >= 0xC0 ? 1 : 0;
    if (c >= 0x80 && !more)
      c = 0xFFFD;
    else if (more) {
      c &= 0x3Fu >> more;
      while (more && p < end && (*p & 0xC0) == 0x80) {
        c = c << 6 | (*p++ & 0x3F);
        more--;
      }
      if (more)
        c = 0xFFFD;
    }
    if (c > 0xFFFF) {
      c -= 0x10000;
      out.text[n++] = (uint16_t)(0xD800 + (c >> 10));
      out.text[n++] = (uint16_t)(0xDC00 + (c & 0x3FF));
    } else
      out.text[n++] = (uint16_t)c;
  }
  out.units = n;
}

static uint32_t codepoint_at(const uint16_t *text, int length, int *i) {
  uint32_t c = text[(*i)++];
  if (c >= 0xD800 && c < 0xDC00 && *i < length && text[*i] >= 0xDC00 && text[*i] < 0xE000)
    c = 0x10000 + ((c - 0xD800) << 10) + (text[(*i)++] - 0xDC00);
  return c;
}

static void add_item(int start, int length, int font, hb_script_t script) {
  out.items = grow(out.items, &out.item_room, out.item_count + 1, sizeof *out.items);
  out.items[out.item_count++] = (Item){start, length, font, script};
}

/* How many units from `at` on are graphemes that `t` can all draw (`has`) or all cannot. */
static int stretch(const Typeface *t, int at, int end, int *has) {
  int i = at;
  while (i < end) {
    int next = i;
    uint32_t c = codepoint_at(out.shaped, end, &next);
    hb_codepoint_t glyph;
    if (i == at)
      *has = hb_font_get_nominal_glyph(t->hb, c, &glyph);
    else if (out.grapheme[i] && hb_font_get_nominal_glyph(t->hb, c, &glyph) != *has)
      break;
    i = next;
  }
  return i - at;
}

/* The stretches of start..end that one font draws in one script, in the order they are read. */
static void itemize(int font, int start, int end) {
  const Font primary = fonts[font]; /* `fonts` may move as fallbacks are added */
  hb_unicode_funcs_t *unicode = hb_unicode_funcs_get_default();
  int at = start;
  while (at < end) {
    /* The app's own font draws what it has; the system is asked for the rest of the line. */
    int has = 0, length = end - at;
    if (primary.own)
      length = stretch(&typefaces[primary.typeface], at, end, &has);
    int stop = at + length, face = font;
    if (!has) {
      int run = 0;
      int typeface = match(primary.family, primary.weight, out.shaped + at, length, &run);
      if (run > 0 && run < length)
        stop = at + run;
      if (typeface >= 0)
        face = number_of_font(typeface, primary.size, primary.tracking, primary.weight,
                              primary.family, 0);
    }
    hb_script_t script = HB_SCRIPT_COMMON;
    int from = at, i = at;
    while (i < stop) {
      int here = i;
      uint32_t c = codepoint_at(out.shaped, stop, &i);
      hb_script_t s = hb_unicode_script(unicode, c);
      if (s == HB_SCRIPT_COMMON || s == HB_SCRIPT_INHERITED)
        continue;
      if (script == HB_SCRIPT_COMMON)
        script = s;
      else if (s != script) {
        add_item(from, here - from, face, script);
        from = here;
        script = s;
      }
    }
    add_item(from, stop - from, face, script);
    at = stop;
  }
}

static void add_glyph(int glyph, int font, float x, float y) {
  if (out.glyph_count + 1 > out.glyph_room) {
    out.glyph_room = out.glyph_room ? out.glyph_room * 2 : 256;
    out.glyphs = realloc(out.glyphs, (size_t)out.glyph_room * sizeof *out.glyphs);
    out.fonts = realloc(out.fonts, (size_t)out.glyph_room * sizeof *out.fonts);
    out.xs = realloc(out.xs, (size_t)out.glyph_room * sizeof *out.xs);
    out.ys = realloc(out.ys, (size_t)out.glyph_room * sizeof *out.ys);
  }
  out.glyphs[out.glyph_count] = glyph;
  out.fonts[out.glyph_count] = font;
  out.xs[out.glyph_count] = x;
  out.ys[out.glyph_count] = y;
  out.glyph_count++;
}

/* Where the caret is before each unit of cs..ce, which is drawn from x0 to x1: shared among its
 * graphemes (a ligature has several). */
static void place_carets(int cs, int ce, float x0, float x1, int rtl) {
  int i, graphemes = 1, k = 0;
  for (i = cs + 1; i < ce; i++)
    graphemes += out.grapheme[i];
  for (i = cs; i < ce; i++) {
    if (i > cs && out.grapheme[i])
      k++;
    float along = (x1 - x0) * k / graphemes;
    out.carets[i] = rtl ? x1 - along : x0 + along;
    out.advances[i] = i == cs ? x1 - x0 : 0;
  }
  if (ce == out.units)
    out.carets[ce] = rtl ? x0 : x1;
}

static void shape_item(hb_buffer_t *buffer, const Item *item, int rtl, float *pen) {
  const Font *f = &fonts[item->font];
  const Typeface *t = &typefaces[f->typeface];
  float scale = f->size / t->upem;
  static const hb_feature_t unligated[] = {
      {HB_TAG('l', 'i', 'g', 'a'), 0, 0, (unsigned)-1},
      {HB_TAG('c', 'l', 'i', 'g'), 0, 0, (unsigned)-1}};

  hb_buffer_reset(buffer);
  hb_buffer_add_utf16(buffer, out.shaped, out.units, (unsigned)item->start, item->length);
  hb_buffer_set_direction(buffer, rtl ? HB_DIRECTION_RTL : HB_DIRECTION_LTR);
  hb_buffer_set_script(buffer, item->script);
  hb_buffer_set_language(buffer, hb_language_get_default());
  hb_shape(t->hb, buffer, unligated, f->tracking != 0 ? 2 : 0);

  unsigned count, i = 0;
  const hb_glyph_info_t *info = hb_buffer_get_glyph_infos(buffer, &count);
  const hb_glyph_position_t *position = hb_buffer_get_glyph_positions(buffer, &count);
  /* Where the cluster before in the buffer began: right to left, that is where this one ends. */
  int previous = item->start + item->length;
  while (i < count) {
    int cluster = (int)info[i].cluster;
    int silent = terminator(out.text[cluster]);
    float x0 = *pen;
    while (i < count && (int)info[i].cluster == cluster) {
      if (!silent) {
        add_glyph((int)info[i].codepoint, item->font, *pen + position[i].x_offset * scale,
                  position[i].y_offset * scale);
        *pen += position[i].x_advance * scale;
      }
      i++;
    }
    if (!silent)
      *pen += f->tracking;
    int end = rtl ? previous
                  : i < count ? (int)info[i].cluster : item->start + item->length;
    place_carets(cluster, end, x0, *pen, rtl);
    previous = cluster;
  }
}

static void graphemes(void) {
  UErrorCode status = U_ZERO_ERROR;
  memset(out.grapheme, 0, (size_t)out.units + 1);
  UBreakIterator *it = ubrk_open(UBRK_CHARACTER, NULL, out.text, out.units, &status);
  if (U_FAILURE(status))
    return;
  int32_t at;
  for (at = ubrk_first(it); at != UBRK_DONE; at = ubrk_next(it))
    out.grapheme[at] = 1;
  ubrk_close(it);
}

const bolt_line *text_shape(int font, const char *string) {
  static hb_buffer_t *buffer;
  static UBiDi *bidi;
  float pen = 0, ascent = 0, descent = 0;
  int i;

  if (!buffer)
    buffer = hb_buffer_create();
  if (!bidi)
    bidi = ubidi_open();
  decode(string);
  for (i = 0; i < out.units; i++)
    out.shaped[i] = terminator(out.text[i]) || out.text[i] == '\t' ? ' ' : out.text[i];
  out.glyph_count = 0;
  graphemes();
  extents(font, &ascent, &descent);

  if (out.units) {
    UErrorCode status = U_ZERO_ERROR;
    ubidi_setPara(bidi, out.text, out.units, UBIDI_DEFAULT_LTR, NULL, &status);
    int runs = U_FAILURE(status) ? 0 : ubidi_countRuns(bidi, &status);
    int r;
    for (r = 0; r < runs; r++) {
      int32_t start = 0, length = 0;
      int rtl = ubidi_getVisualRun(bidi, r, &start, &length) == UBIDI_RTL;
      out.item_count = 0;
      itemize(font, start, start + length);
      /* Right to left, what is read last is leftmost. */
      for (i = 0; i < out.item_count; i++) {
        const Item item = out.items[rtl ? out.item_count - 1 - i : i];
        float a, d;
        shape_item(buffer, &item, rtl, &pen);
        extents(item.font, &a, &d);
        ascent = a > ascent ? a : ascent;
        descent = d > descent ? d : descent;
      }
    }
  } else
    out.carets[0] = 0;

  out.line = (bolt_line){.glyph_count = out.glyph_count,
                         .glyphs = out.glyphs,
                         .fonts = out.fonts,
                         .xs = out.xs,
                         .ys = out.ys,
                         .caret_count = out.units + 1,
                         .carets = out.carets,
                         .width = pen,
                         .ascent = ascent,
                         .descent = descent};
  return &out.line;
}

/* The width of start..end without the spaces at its end. */
static float width_of(int start, int end) {
  float width = 0;
  int i;
  while (end > start && (out.text[end - 1] == ' ' || out.text[end - 1] == '\t' ||
                         terminator(out.text[end - 1])))
    end--;
  for (i = start; i < end; i++)
    width += out.advances[i];
  return width;
}

int text_line_break(int font, const char *string, int start, float width) {
  UErrorCode status = U_ZERO_ERROR;
  int best = 0, i;
  text_shape(font, string);
  if (start >= out.units)
    return out.units;
  UBreakIterator *it = ubrk_open(UBRK_LINE, NULL, out.text, out.units, &status);
  if (U_SUCCESS(status)) {
    int32_t at;
    for (at = ubrk_following(it, start); at != UBRK_DONE; at = ubrk_next(it)) {
      if (width_of(start, at) > width + 0.01f)
        break;
      best = at;
    }
    ubrk_close(it);
  }
  if (best)
    return best;
  /* A word wider than the line is broken between graphemes, and a line has at least one. */
  for (i = start + 1; i <= out.units; i++)
    if (i == out.units || out.grapheme[i]) {
      if (best && width_of(start, i) > width + 0.01f)
        break;
      best = i;
    }
  return best;
}

/* --- a glyph's coverage --- */

/* True if the glyph is drawn in colors, of which the coverage is all that is kept. */
static int painted(const Typeface *t, int glyph) {
  hb_face_t *face = hb_font_get_face(t->hb);
  unsigned layers = 0;
  if (!t->color)
    return 0;
  if (hb_ot_color_glyph_has_paint(face, (hb_codepoint_t)glyph))
    return 1;
  layers = hb_ot_color_glyph_get_layers(face, (hb_codepoint_t)glyph, 0, NULL, NULL);
  return layers > 0;
}

/* The outline of `glyph` at `pixels` a point of the em, loaded in the face's slot. */
static int load_outline(const Typeface *t, int glyph, float pixels) {
  return t->ft && !FT_Set_Char_Size(t->ft, 0, (FT_F26Dot6)lroundf(pixels * 64), 72, 72) &&
         !FT_Load_Glyph(t->ft, (FT_UInt)glyph, FT_LOAD_NO_HINTING | FT_LOAD_NO_BITMAP) &&
         t->ft->glyph->format == FT_GLYPH_FORMAT_OUTLINE;
}

void text_glyph_bounds(int font, int glyph, float scale, int *width, int *height, int *bearing_x,
                       int *bearing_y) {
  const Font *f = &fonts[font];
  const Typeface *t = &typefaces[f->typeface];
  float pixels = f->size * scale;
  float x0, y0, x1, y1;

  *width = *height = *bearing_x = *bearing_y = 0;
  if (painted(t, glyph)) {
    hb_glyph_extents_t e;
    if (!hb_font_get_glyph_extents(t->hb, (hb_codepoint_t)glyph, &e))
      return;
    x0 = e.x_bearing * pixels / t->upem;
    x1 = (e.x_bearing + e.width) * pixels / t->upem;
    y1 = e.y_bearing * pixels / t->upem;
    y0 = (e.y_bearing + e.height) * pixels / t->upem;
  } else {
    FT_BBox box;
    if (!load_outline(t, glyph, pixels) || !t->ft->glyph->outline.n_points ||
        FT_Outline_Get_BBox(&t->ft->glyph->outline, &box))
      return;
    x0 = box.xMin / 64.0f;
    x1 = box.xMax / 64.0f;
    y0 = box.yMin / 64.0f;
    y1 = box.yMax / 64.0f;
  }
  if (x1 <= x0 || y1 <= y0)
    return;
  /* The bitmap's edges, in whole pixels from the origin (y up): the ink's box rounded outwards,
   * and a margin. The origin stays on a whole pixel. */
  int left = (int)floorf(x0) - PADDING, bottom = (int)floorf(y0) - PADDING;
  int right = (int)ceilf(x1) + PADDING, top = (int)ceilf(y1) + PADDING;
  *width = right - left;
  *height = top - bottom;
  *bearing_x = left;
  *bearing_y = top;
}

const uint8_t *text_glyph_rasterize(int font, int glyph, float scale, int width, int height) {
  static uint8_t *bitmap;
  static int room;
  int w, h, left, top;

  text_glyph_bounds(font, glyph, scale, &w, &h, &left, &top);
  if (width <= 0 || height <= 0)
    return NULL;
  bitmap = grow(bitmap, &room, width * height, 1);
  memset(bitmap, 0, (size_t)width * (size_t)height);

  const Font *f = &fonts[font];
  const Typeface *t = &typefaces[f->typeface];
  float pixels = f->size * scale;
  if (painted(t, glyph)) {
    static hb_raster_paint_t *paint;
    if (!paint)
      paint = hb_raster_paint_create_or_fail();
    float s = pixels / t->upem;
    /* The image's rows go up from its bottom edge. */
    hb_raster_extents_t box = {left, top - height, (unsigned)width, (unsigned)height, 0};
    hb_raster_paint_set_transform(paint, s, 0, 0, s, 0, 0);
    hb_raster_paint_set_extents(paint, &box);
    hb_raster_paint_set_foreground(paint, HB_COLOR(0, 0, 0, 255));
    if (!hb_raster_paint_glyph_or_fail(paint, t->hb, (hb_codepoint_t)glyph))
      return bitmap;
    hb_raster_image_t *image = hb_raster_paint_render(paint);
    if (!image)
      return bitmap;
    hb_raster_extents_t got;
    hb_raster_image_get_extents(image, &got);
    const uint8_t *from = hb_raster_image_get_buffer(image);
    int x, y;
    for (y = 0; y < height && y < (int)got.height; y++)
      for (x = 0; x < width && x < (int)got.width; x++)
        bitmap[(height - 1 - y) * width + x] = from[y * (int)got.stride + 4 * x + 3];
    hb_raster_paint_recycle_image(paint, image);
  } else if (load_outline(t, glyph, pixels)) {
    FT_Outline *outline = &t->ft->glyph->outline;
    FT_Bitmap target = {0};
    target.rows = (unsigned)height;
    target.width = (unsigned)width;
    target.pitch = width;
    target.buffer = bitmap;
    target.num_grays = 256;
    target.pixel_mode = FT_PIXEL_MODE_GRAY;
    FT_Outline_Translate(outline, -left * 64, -(top - height) * 64);
    FT_Outline_Get_Bitmap(freetype, outline, &target);
  }
  return bitmap;
}
