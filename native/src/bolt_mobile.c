/* native/include/bolt_mobile.h, on ECL: each function calls its Lisp one in
 * src/mobile/c-api.lisp, which the static library holds. */

#include <stdlib.h>
#include <string.h>
#include <ecl/ecl.h>

#include "bolt_internal.h"

/* The init function of the static library that native/build.lisp makes. */
extern void init_bolt_app(cl_object);

/* The Lisp functions called, each looked up once at the start: a touch and a frame are not to
 * run the reader. */
#define FUNCTIONS(X) \
  X(runtime_shutdown, "almighty-bolt/mobile/c-api:runtime-shutdown") \
  X(runtime_init, "almighty-bolt/mobile/c-api:runtime-init") \
  X(host_create, "almighty-bolt/mobile/c-api:host-create") \
  X(host_destroy, "almighty-bolt/mobile/c-api:host-destroy") \
  X(host_resize, "almighty-bolt/mobile/c-api:host-resize") \
  X(host_insets, "almighty-bolt/mobile/c-api:host-insets") \
  X(host_traits, "almighty-bolt/mobile/c-api:host-traits") \
  X(host_touch, "almighty-bolt/mobile/c-api:host-touch") \
  X(host_key, "almighty-bolt/mobile/c-api:host-key") \
  X(host_text, "almighty-bolt/mobile/c-api:host-text") \
  X(host_text_edit, "almighty-bolt/mobile/c-api:host-text-edit") \
  X(host_composition, "almighty-bolt/mobile/c-api:host-composition") \
  X(host_back, "almighty-bolt/mobile/c-api:host-back") \
  X(host_lifecycle, "almighty-bolt/mobile/c-api:host-lifecycle") \
  X(host_answer, "almighty-bolt/mobile/c-api:host-answer") \
  X(dev_reload, "almighty-bolt/mobile/c-api:dev-reload") \
  X(set_resources, "almighty-bolt/mobile/c-api:set-resource-directory") \
  X(host_frame, "almighty-bolt/mobile/c-api:host-frame") \
  X(msl_source, "almighty-bolt/mobile/c-api:msl-source") \
  X(takes_back, "almighty-bolt/mobile/c-api:takes-back") \
  X(glsl_source, "almighty-bolt/mobile/c-api:glsl-source") \
  X(frame_hash, "almighty-bolt/mobile/c-api:frame-hash") \
  X(a11y_sync, "almighty-bolt/mobile/c-api:a11y-sync") \
  X(a11y_item, "almighty-bolt/mobile/c-api:a11y-item") \
  X(a11y_perform, "almighty-bolt/mobile/c-api:a11y-perform") \
  X(decode, "almighty-bolt/mobile/native-c:decode") \
  X(encode, "almighty-bolt/mobile/native-c:encode") \
  X(make_c_native, "almighty-bolt/mobile/native-c:make-c-native")

#define DECLARE(id, name) static cl_object fn_##id;
FUNCTIONS(DECLARE)
#define LOOK_UP(id, name) fn_##id = ecl_read_from_cstring(name);

/* A Lisp string from UTF-8. */
static cl_object lisp_string(const char *text) {
  size_t length = text ? strlen(text) : 0;
  cl_object octets = ecl_alloc_simple_vector(length, ecl_aet_b8);
  if (length)
    memcpy(octets->vector.self.b8, text, length);
  return cl_funcall(2, fn_decode, octets);
}

/* A copy of a Lisp string as UTF-8, the caller's to free. */
static char *c_string(cl_object string) {
  cl_object octets =
      cl_funcall(2, fn_encode, string);
  return strdup((const char *)octets->vector.self.b8);
}

#define F(x) ecl_make_single_float(x)
#define I(x) ecl_make_fixnum(x)

int bolt_runtime_init(int argc, char **argv) {
  static int booted = 0;
  if (!booted) {
    ecl_set_option(ECL_OPT_TRAP_SIGINT, 0);
#ifdef __ANDROID__
    /* Java's runtime lives on these: it reads a segmentation fault as a null pointer, for one. */
    ecl_set_option(ECL_OPT_TRAP_SIGSEGV, 0);
    ecl_set_option(ECL_OPT_TRAP_SIGBUS, 0);
    ecl_set_option(ECL_OPT_TRAP_SIGFPE, 0);
    ecl_set_option(ECL_OPT_TRAP_SIGILL, 0);
    ecl_set_option(ECL_OPT_TRAP_SIGPIPE, 0);
#endif
    cl_boot(argc, argv);
    ecl_init_module(NULL, init_bolt_app);
    FUNCTIONS(LOOK_UP)
    booted = 1;
  }
  return 1;
}

static bolt_host open_host = 0;
static int node_count = 0;
static bolt_a11y_node *nodes = NULL;

static void free_nodes(void) {
  int i;
  for (i = 0; i < node_count; i++) {
    free((char *)nodes[i].role);
    free((char *)nodes[i].label);
    free((char *)nodes[i].value);
    free((char *)nodes[i].identifier);
  }
  free(nodes);
  nodes = NULL;
  node_count = 0;
}

void bolt_runtime_shutdown(void) {
  cl_funcall(1, fn_runtime_shutdown);
  free_nodes();
  open_host = 0;
}

void bolt_set_resource_directory(const char *directory) {
  cl_funcall(2, fn_set_resources, lisp_string(directory));
}

bolt_host bolt_host_create(const char *app_name, const bolt_callbacks *callbacks, void *userdata,
                           float scale) {
  cl_object handle;
  if (open_host)
    return 0;
  bolt_shell = *callbacks;
  bolt_userdata = userdata;
  cl_funcall(2, fn_runtime_init,
             cl_funcall(1, fn_make_c_native));
  handle = cl_funcall(3, fn_host_create, lisp_string(app_name), F(scale));
  open_host = ecl_to_int(handle);
  return open_host;
}

void bolt_host_destroy(bolt_host host) {
  cl_funcall(2, fn_host_destroy, I(host));
  free_nodes();
  if (host == open_host)
    open_host = 0;
}

void bolt_host_resize(bolt_host host, float width, float height, float scale) {
  cl_funcall(5, fn_host_resize, I(host), F(width), F(height), F(scale));
}

void bolt_host_set_insets(bolt_host host, float top, float right, float bottom, float left,
                          float keyboard) {
  cl_funcall(7, fn_host_insets, I(host), F(top), F(right), F(bottom), F(left), F(keyboard));
}

void bolt_host_set_traits(bolt_host host, int dark, float font_scale, int reduced_motion,
                          int high_contrast) {
  cl_funcall(6, fn_host_traits, I(host), I(dark != 0), F(font_scale), I(reduced_motion != 0),
             I(high_contrast != 0));
}

void bolt_host_touch(bolt_host host, int phase, int id, float x, float y, int pointer_kind,
                     float pressure) {
  cl_funcall(8, fn_host_touch, I(host), I(phase), I(id), F(x), F(y), I(pointer_kind),
             F(pressure));
}

void bolt_host_key(bolt_host host, int down, uint32_t key, int modifiers) {
  cl_funcall(5, fn_host_key, I(host), I(down ? 0 : 1), I(key), I(modifiers));
}

void bolt_host_text(bolt_host host, const char *string) {
  cl_funcall(3, fn_host_text, I(host), lisp_string(string));
}

void bolt_host_text_edit(bolt_host host, int revision, int start, int end, const char *string,
                         int selection_start, int selection_end) {
  cl_funcall(8, fn_host_text_edit, I(host), I(revision), I(start), I(end), lisp_string(string),
             I(selection_start), I(selection_end));
}

void bolt_host_composition(bolt_host host, int kind, const char *string, int selection_start,
                           int selection_length) {
  cl_funcall(6, fn_host_composition, I(host), I(kind), lisp_string(string),
             I(selection_start), I(selection_length));
}

void bolt_host_back_gesture(bolt_host host, int phase, float progress, int edge) {
  cl_funcall(5, fn_host_back, I(host), I(phase), F(progress), I(edge));
}

void bolt_host_lifecycle(bolt_host host, int state) {
  cl_funcall(3, fn_host_lifecycle, I(host), I(state));
  if (state == 4 && host == open_host) {
    free_nodes();
    open_host = 0;
  }
}

void bolt_host_answer(bolt_host host, int token, const char *answer) {
  cl_funcall(4, fn_host_answer, I(host), I(token), lisp_string(answer));
}

int bolt_host_frame(bolt_host host, uint64_t timestamp_ns) {
  return ecl_to_int(
      cl_funcall(3, fn_host_frame, I(host), ecl_make_uint64_t(timestamp_ns)));
}

const char *bolt_msl_source(void) {
  static const char *source = NULL;
  if (!source)
    source = c_string(cl_funcall(1, fn_msl_source));
  return source;
}

int bolt_host_takes_back(bolt_host host) {
  return ecl_to_int(cl_funcall(2, fn_takes_back, I(host)));
}

const char *bolt_glsl_source(int stage) {
  static const char *sources[2] = {NULL, NULL};
  stage = stage != 0;
  if (!sources[stage])
    sources[stage] = c_string(cl_funcall(2, fn_glsl_source, I(stage)));
  return sources[stage];
}

uint64_t bolt_host_frame_hash(bolt_host host) {
  return ecl_to_uint64_t(cl_funcall(2, fn_frame_hash, I(host)));
}

int bolt_a11y_sync(bolt_host host) {
  int i, k;
  free_nodes();
  node_count = ecl_to_int(cl_funcall(2, fn_a11y_sync, I(host)));
  nodes = calloc(node_count ? node_count : 1, sizeof *nodes);
  for (i = 0; i < node_count; i++) {
    cl_object item = cl_funcall(3, fn_a11y_item, I(host), I(i));
    bolt_a11y_node *node = &nodes[i];
    float *place[4] = {&node->x, &node->y, &node->width, &node->height};
    if (Null(item)) {
      node_count = i;
      break;
    }
    node->id = ecl_to_int(ecl_aref1(item, 0));
    node->parent = ecl_to_int(ecl_aref1(item, 1));
    node->role = c_string(ecl_aref1(item, 2));
    node->label = c_string(ecl_aref1(item, 3));
    node->value = c_string(ecl_aref1(item, 4));
    node->flags = ecl_to_int(ecl_aref1(item, 5));
    for (k = 0; k < 4; k++)
      *place[k] = ecl_to_float(ecl_aref1(item, 6 + k));
    node->identifier = c_string(ecl_aref1(item, 10));
  }
  return node_count;
}

int bolt_a11y_item(bolt_host host, int index, bolt_a11y_node *node) {
  (void)host;
  if (index < 0 || index >= node_count)
    return 0;
  *node = nodes[index];
  return 1;
}

int bolt_a11y_perform(bolt_host host, int id, int action, const char *string) {
  return ecl_to_int(
      cl_funcall(5, fn_a11y_perform, I(host), I(id), I(action), lisp_string(string)));
}

int bolt_dev_reload(const char *directory) {
  return ecl_to_int(cl_funcall(2, fn_dev_reload, lisp_string(directory)));
}
