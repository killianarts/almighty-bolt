/* A phone's shell with no phone, in C, that does what a script says through bolt_mobile.h and writes
 * down what it saw. It is t/support/fake-native.lisp and t/support/mobile-driver.lisp over again:
 * make test-mobile runs the same scripts through both, this one against the library compiled by ECL
 * and that one against it on SBCL, and the two must write the same lines.
 *
 *   harness SCRIPT... */

#include <math.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "bolt_mobile.h"

#define MAX_TEXT 4096
#define MAX_FONTS 64

/* --- the shell --- */

static uint64_t now = 1000000000;
static struct { int weight; float tracking; } fonts[MAX_FONTS];
static int font_count;
static uint8_t *instances;
static uint32_t checksum;
static int instance_count, run_count;
static char clipboard[MAX_TEXT];
static int has_clipboard;
static int revision, file_token;

static char *log_text;
static size_t log_length, log_room;

static void note(const char *format, ...) {
  va_list arguments;
  char line[MAX_TEXT + 256];
  int length;
  va_start(arguments, format);
  length = vsnprintf(line, sizeof line - 1, format, arguments);
  va_end(arguments);
  if (length > (int)sizeof line - 2)
    length = sizeof line - 2;
  line[length] = '\n';
  line[length + 1] = 0;
  if (log_length + length + 2 > log_room) {
    log_room = 2 * (log_length + length + 2);
    log_text = realloc(log_text, log_room);
  }
  memcpy(log_text + log_length, line, length + 2);
  log_length += length + 1;
}

/* The character at *at, and *at moved past it. */
static uint32_t next_character(const char **at) {
  const uint8_t *s = (const uint8_t *)*at;
  uint32_t c = s[0];
  int more = c >= 0xF0 ? 3 : c >= 0xE0 ? 2 : c >= 0xC0 ? 1 : 0, i;
  if (more)
    c &= 0x3F >> more;
  for (i = 1; i <= more; i++)
    c = (c << 6) | (s[i] & 0x3F);
  *at += 1 + more;
  return c;
}

static int units(uint32_t character) { return character > 0xFFFF ? 2 : 1; }

/* The UTF-16 units of a string. */
static int utf16_length(const char *string) {
  int length = 0;
  while (*string)
    length += units(next_character(&string));
  return length;
}

static float advance(int font) {
  return (fonts[font].weight >= 600 ? 9.0f : 8.0f) + fonts[font].tracking;
}

static uint64_t now_ns(void *u) { (void)u; return now; }
static void request_frame(void *u) { (void)u; }

static int font_open(void *u, const char *name, float size, int weight, float tracking) {
  (void)u; (void)name; (void)size;
  if (font_count == MAX_FONTS)
    return 0;
  fonts[font_count].weight = weight;
  fonts[font_count].tracking = tracking;
  return font_count++;
}

static void font_metrics(void *u, int font, float *ascent, float *descent) {
  (void)u; (void)font;
  *ascent = 10;
  *descent = 4;
}

static const bolt_line *shape(void *u, int font, const char *string) {
  static bolt_line line;
  static int glyphs[MAX_TEXT], faces[MAX_TEXT];
  static float xs[MAX_TEXT], ys[MAX_TEXT], carets[2 * MAX_TEXT + 1];
  int count = 0, unit = 0, i;
  float wide = advance(font);
  (void)u;
  while (*string && count < MAX_TEXT) {
    uint32_t c = next_character(&string);
    glyphs[count] = c;
    faces[count] = font;
    xs[count] = count * wide;
    ys[count] = 0;
    for (i = 0; i < units(c); i++)
      carets[unit++] = count * wide;
    count++;
  }
  carets[unit] = count * wide;
  line.glyph_count = count;
  line.glyphs = glyphs;
  line.fonts = faces;
  line.xs = xs;
  line.ys = ys;
  line.caret_count = unit + 1;
  line.carets = carets;
  line.width = count * wide;
  line.ascent = 10;
  line.descent = 4;
  return &line;
}

static int line_break(void *u, int font, const char *string, int start, float width) {
  int unit = 0, taken = 0;
  float wide = advance(font);
  (void)u;
  while (*string) {
    uint32_t c = next_character(&string);
    if (unit >= start) {
      if (taken > 0 && (taken + 1) * wide > width)
        break;
      taken++;
    }
    unit += units(c);
  }
  return unit;
}

static void glyph_bounds(void *u, int font, int glyph, float scale, int *width, int *height,
                         int *bearing_x, int *bearing_y) {
  (void)u;
  if (glyph == 32) {
    *width = *height = *bearing_x = *bearing_y = 0;
    return;
  }
  *width = lrintf(advance(font) * scale);
  *height = lrintf(14 * scale);
  *bearing_x = 0;
  *bearing_y = lrintf(10 * scale);
}

static void glyph_draw(void *u, int font, int glyph, float scale, int index, int x, int y, int width,
                       int height) {
  (void)u; (void)font; (void)glyph; (void)scale; (void)index;
  (void)x; (void)y; (void)width; (void)height;
}

static void glyphs_reset(void *u) { (void)u; note("glyphs reset"); }

static void image_draw(void *u, int index, int x, int y, int width, int height,
                       const uint8_t *pixels) {
  (void)u; (void)pixels;
  note("image %d %d,%d %dx%d", index, x, y, width, height);
}

static void images_reset(void *u) { (void)u; }

static void *instance_memory(void *u) { (void)u; return instances; }

/* Take the 32 bits of a number into the checksum, by FNV-1a. */
static void mix(uint32_t number) {
  int i;
  for (i = 0; i < 4; i++)
    checksum = (checksum ^ ((number >> (8 * i)) & 0xFF)) * 16777619u;
}

static void frame_begin(void *u, float width, float height, float scale, int clear,
                        uint32_t clear_color) {
  (void)u; (void)width; (void)height; (void)scale;
  run_count = 0;
  checksum = 2166136261u;
  mix(clear ? clear_color : 0);
}

static void draw_run(void *u, int first, int count, int x, int y, int width, int height,
                     int backdrop) {
  (void)u;
  run_count++;
  mix(first); mix(count); mix(x); mix(y); mix(width); mix(height); mix(backdrop);
}

static void frame_end(void *u, int count) {
  int i;
  (void)u;
  instance_count = count;
  for (i = 0; i < 8 * count; i++) {
    uint32_t word;
    memcpy(&word, instances + 4 * i, 4);
    mix(word);
  }
}

static void haptic(void *u, int kind) {
  static const char *kinds[] = {"selection", "light", "medium", "heavy",
                                "success", "warning", "error"};
  (void)u;
  note("haptic %s", kinds[kind]);
}

static const char *clipboard_get(void *u) { (void)u; return has_clipboard ? clipboard : NULL; }

static void clipboard_set(void *u, const char *string) {
  (void)u;
  note("clipboard set %s", string);
  snprintf(clipboard, sizeof clipboard, "%s", string);
  has_clipboard = 1;
}

static void choose_file(void *u, int token, int save, const char *types, const char *name) {
  (void)u; (void)types; (void)name;
  file_token = token;
  note("choose-file %d %s", token, save ? "save" : "open");
}

static void choose_photo(void *u, int token) {
  (void)u;
  file_token = token;
  note("photo %d", token);
}

static void share(void *u, const char *text, const char *url) {
  (void)u;
  note("share text=%s url=%s", text, url);
}

static void alert(void *u, int token, const char *title, const char *message, const char *buttons,
                  int destructive) {
  char joined[MAX_TEXT];
  char *at;
  (void)u;
  file_token = token;
  snprintf(joined, sizeof joined, "%s", buttons);
  for (at = joined; *at; at++)
    if (*at == '\n')
      *at = '|';
  note("alert %d title=%s message=%s destructive=%d buttons=%s", token, title, message, destructive,
       joined);
}

static void pick_date(void *u, int token, int year, int month, int day) {
  (void)u;
  file_token = token;
  note("pick-date %d on %d %d %d", token, year, month, day);
}

static void web_sign_in(void *u, int token, const char *url, const char *scheme) {
  (void)u;
  file_token = token;
  note("web-sign-in %d url=%s scheme=%s", token, url, scheme);
}

static void text_input(void *u, const bolt_text_input *input) {
  static const char *keyboards[] = {"default", "email", "number", "phone", "url", "decimal"};
  static const char *returns[] = {"default", "done", "go", "next", "search", "send"};
  (void)u;
  if (!input) {
    note("keyboard hide");
    return;
  }
  revision = input->revision;
  note("keyboard show %s %s secure=%d autocorrect=%d rev=%d sel=%d,%d caret=%ld,%ld,%ld,%ld text=%s",
       keyboards[input->keyboard], returns[input->return_key], input->secure, input->autocorrect,
       input->revision, input->selection_start, input->selection_end, lrintf(input->caret_x),
       lrintf(input->caret_y), lrintf(input->caret_width), lrintf(input->caret_height), input->text);
}

static void announce(void *u, const char *string) { (void)u; note("announce %s", string); }
static void accessibility_changed(void *u) { (void)u; note("a11y changed"); }

/* The name of the file at `path`, without its directory. */
static const char *file_name(const char *path) {
  const char *slash = strrchr(path, '/');
  return slash ? slash + 1 : path;
}

/* A PNG's size from its header, and pixels of one color. */
static int image_read(void *u, const char *path, int *width, int *height, const uint8_t **pixels) {
  static uint8_t *bytes;
  uint8_t header[24];
  size_t count;
  FILE *in = fopen(path, "rb");
  (void)u;
  if (!in)
    return 0;
  count = fread(header, 1, sizeof header, in);
  fclose(in);
  if (count != sizeof header || memcmp(header + 1, "PNG", 3))
    return 0;
  *width = header[16] << 24 | header[17] << 16 | header[18] << 8 | header[19];
  *height = header[20] << 24 | header[21] << 16 | header[22] << 8 | header[23];
  bytes = realloc(bytes, (size_t)4 * *width * *height);
  memset(bytes, 128, (size_t)4 * *width * *height);
  *pixels = bytes;
  note("image-read %s %dx%d", file_name(path), *width, *height);
  return 1;
}

/* Any file is taken for a font, whose family is the file's name. */
static const char *font_register(void *u, const char *path) {
  static char family[MAX_TEXT];
  char *dot;
  (void)u;
  note("font-register %s", file_name(path));
  snprintf(family, sizeof family, "%s", file_name(path));
  dot = strrchr(family, '.');
  if (dot)
    *dot = 0;
  return family;
}

static const bolt_callbacks callbacks = {
    .now_ns = now_ns, .request_frame = request_frame, .font_open = font_open,
    .font_metrics = font_metrics, .shape = shape, .line_break = line_break,
    .glyph_bounds = glyph_bounds, .glyph_draw = glyph_draw, .glyphs_reset = glyphs_reset,
    .image_draw = image_draw, .images_reset = images_reset, .instances = instance_memory,
    .frame_begin = frame_begin, .draw_run = draw_run, .frame_end = frame_end, .haptic = haptic,
    .clipboard_get = clipboard_get, .clipboard_set = clipboard_set, .choose_file = choose_file,
    .choose_photo = choose_photo, .share = share, .alert = alert, .pick_date = pick_date,
    .web_sign_in = web_sign_in,
    .text_input = text_input, .announce = announce,
    .accessibility_changed = accessibility_changed, .image_read = image_read,
    .font_register = font_register};

/* --- the script --- */

static bolt_host host;

/* Where `push` copies what `reload` is to load. */
static char pushed[] = "/tmp/bolt-push-XXXXXX";

static void push(const char *path) {
  const char *name = strrchr(path, '/');
  char to[1024], buffer[4096];
  size_t length;
  FILE *in = fopen(path, "r"), *out;
  snprintf(to, sizeof to, "%s/%s", pushed, name ? name + 1 : path);
  out = fopen(to, "w");
  if (!in || !out) {
    fprintf(stderr, "harness: cannot push %s\n", path);
    exit(1);
  }
  while ((length = fread(buffer, 1, sizeof buffer, in)) > 0)
    fwrite(buffer, 1, length, out);
  fclose(in);
  fclose(out);
}

static void fail(const char *what, const char *which) {
  fflush(stdout);
  fprintf(stderr, "harness: %s: %s\n", what, which);
  exit(1);
}

static void report(void) {
  if (log_length) {
    fwrite(log_text, 1, log_length, stdout);
    log_length = 0;
  }
}

static void frames(void) {
  int count = 0;
  for (;;) {
    now += 16666667;
    count++;
    if (!(bolt_host_frame(host, now) == 1 && count < 120))
      break;
  }
  printf("frame n=%d hash=%llu instances=%d runs=%d checksum=%u\n", count,
         (unsigned long long)bolt_host_frame_hash(host), instance_count, run_count, checksum);
}

static bolt_a11y_node find_item(const char *label) {
  bolt_a11y_node node;
  int count = bolt_a11y_sync(host), i;
  for (i = 0; i < count; i++) {
    bolt_a11y_item(host, i, &node);
    if (!strncmp(label, "role:", 5) ? !strcmp(label + 5, node.role)
                                    : !strcmp(label, node.label) || !strcmp(label, node.value))
      return node;
  }
  fail("nothing on the screen is called", label);
  return node;
}

static void dump(void) {
  bolt_a11y_node node;
  int count = bolt_a11y_sync(host), i;
  for (i = 0; i < count; i++) {
    bolt_a11y_item(host, i, &node);
    printf("item %d in %d %s label=%s value=%s flags=%d at %ld,%ld %ldx%ld id=%s\n", node.id,
           node.parent, node.role, node.label, node.value, node.flags, lrintf(node.x),
           lrintf(node.y), lrintf(node.width), lrintf(node.height), node.identifier);
  }
}

/* What follows the first `count` words of `line`. */
static const char *after(const char *line, int count) {
  while (count-- > 0) {
    const char *space = strchr(line, ' ');
    if (!space)
      return line + strlen(line);
    line = space + 1;
  }
  return line;
}

static void command(const char *line) {
  char name[32] = "", word[32] = "";
  int a = 0, b = 0, c = 0, d = 0, e = 0;
  sscanf(line, "%31s %31s", name, word);
  printf("> %s\n", line);
  if (!strcmp(name, "create")) {
    sscanf(line, "%*s %*s %d %d %d", &a, &b, &c);
    host = bolt_host_create(word, &callbacks, NULL, c);
    printf("host %d\n", host);
    bolt_host_resize(host, a, b, c);
  } else if (!strcmp(name, "resources")) {
    bolt_set_resource_directory(after(line, 1));
  } else if (!strcmp(name, "try")) {
    printf("host %d\n", bolt_host_create(word, &callbacks, NULL, 2));
  } else if (!strcmp(name, "stale")) {
    sscanf(line, "%*s %d %d", &a, &b);
    bolt_host_text_edit(host, revision - 1, a, b, after(line, 3), 0, 0);
  } else if (!strcmp(name, "frame")) {
    frames();
  } else if (!strcmp(name, "dump")) {
    dump();
  } else if (!strcmp(name, "tap")) {
    bolt_a11y_node node = find_item(after(line, 1));
    float x = node.x + node.width / 2, y = node.y + node.height / 2;
    bolt_host_touch(host, 0, 1, x, y, 0, 1);
    bolt_host_touch(host, 2, 1, x, y, 0, 0);
  } else if (!strcmp(name, "press")) {
    bolt_a11y_node node = find_item(after(line, 1));
    printf("pressed %d\n", bolt_a11y_perform(host, node.id, 0, ""));
  } else if (!strcmp(name, "text")) {
    bolt_host_text(host, after(line, 1));
  } else if (!strcmp(name, "edit")) {
    const char *text = after(line, 3);
    sscanf(line, "%*s %d %d", &a, &b);
    bolt_host_text_edit(host, revision, a, b, text, a + utf16_length(text), a + utf16_length(text));
  } else if (!strcmp(name, "key")) {
    uint32_t code = !strcmp(word, "return") ? 13 : 8;
    bolt_host_key(host, 1, code, 0);
    bolt_host_key(host, 0, code, 0);
  } else if (!strcmp(name, "insets")) {
    sscanf(line, "%*s %d %d %d %d %d", &a, &b, &c, &d, &e);
    bolt_host_set_insets(host, a, b, c, d, e);
  } else if (!strcmp(name, "traits")) {
    sscanf(line, "%*s %*s %d", &a);
    bolt_host_set_traits(host, !strcmp(word, "dark"), a / 100.0f, 0, 0);
  } else if (!strcmp(name, "takes-back")) {
    printf("takes-back %d\n", bolt_host_takes_back(host));
  } else if (!strcmp(name, "back")) {
    bolt_host_back_gesture(host, 2, 1, 0);
  } else if (!strcmp(name, "compose") || !strcmp(name, "commit")) {
    const char *text = after(line, 1);
    bolt_host_composition(host, !strcmp(name, "commit"), text, utf16_length(text), 0);
  } else if (!strcmp(name, "compose-at")) {
    sscanf(line, "%*s %d", &a);
    bolt_host_composition(host, 0, after(line, 2), a, 0);
  } else if (!strcmp(name, "chord")) {
#ifdef __APPLE__
    int shortcut = 8;                   /* Command */
#else
    int shortcut = 2;                   /* Control */
#endif
    bolt_host_key(host, 1, word[0], shortcut);
    bolt_host_key(host, 0, word[0], shortcut);
  } else if (!strcmp(name, "set")) {
    char value[32] = "";
    bolt_a11y_node node = find_item(word);
    sscanf(line, "%*s %*s %31s", value);
    printf("set %d\n", bolt_a11y_perform(host, node.id, 6, value));
  } else if (!strcmp(name, "cancel")) {
    bolt_a11y_node node = find_item(after(line, 1));
    float x = node.x + node.width / 2, y = node.y + node.height / 2;
    bolt_host_touch(host, 0, 1, x, y, 0, 1);
    bolt_host_touch(host, 3, 1, x, y, 0, 0);
  } else if (!strcmp(name, "chosen")) {
    bolt_host_answer(host, file_token, after(line, 1));
  } else if (!strcmp(name, "cancelled")) {
    bolt_host_answer(host, file_token, NULL);
  } else if (!strcmp(name, "resize")) {
    sscanf(line, "%*s %d %d %d", &a, &b, &c);
    bolt_host_resize(host, a, b, c);
  } else if (!strcmp(name, "push")) {
    push(after(line, 1));
  } else if (!strcmp(name, "reload")) {
    printf("reload %d\n", bolt_dev_reload(pushed));
  } else if (!strcmp(name, "destroy")) {
    bolt_host_destroy(host);
  } else if (!strcmp(name, "lifecycle")) {
    static const char *states[] = {"foreground", "background", "inactive", "memory-warning",
                                   "terminate"};
    for (a = 0; a < 5 && strcmp(states[a], word); a++)
      ;
    bolt_host_lifecycle(host, a);
  } else {
    fail("no such command", name);
  }
  report();
}

int main(int argc, char **argv) {
  int i;
  instances = calloc(BOLT_INSTANCE_CAPACITY, BOLT_INSTANCE_BYTES);
  if (!bolt_runtime_init(argc, argv))
    fail("the Lisp did not start", "");
  if (!mkdtemp(pushed))
    fail("no directory to push to", pushed);
  for (i = 1; i < argc; i++) {
    char line[MAX_TEXT];
    FILE *script = fopen(argv[i], "r");
    if (!script)
      fail("no script", argv[i]);
    font_count = 0;
    has_clipboard = 0;
    revision = 0;
    file_token = 0;
    log_length = 0;
    now = 1000000000;
    while (fgets(line, sizeof line, script)) {
      line[strcspn(line, "\n")] = 0;
      if (line[0])
        command(line);
    }
    fclose(script);
    bolt_runtime_shutdown();
  }
  return 0;
}
