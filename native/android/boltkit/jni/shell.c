/* BoltKit's native half on Android: what the library asks of a shell (bolt_callbacks), the frames,
 * which AChoreographer times, and the calls the Kotlin view makes (BoltNative). Everything is on
 * the main thread, except that the library may ask for a frame from any. Strings cross to Java as
 * UTF-8 bytes: JNI's own are not quite UTF-8. */

#include <android/choreographer.h>
#include <android/data_space.h>
#include <android/imagedecoder.h>
#include <android/log.h>
#include <android/looper.h>
#include <android/native_window_jni.h>
#include <fcntl.h>
#include <jni.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/eventfd.h>
#include <time.h>
#include <unistd.h>

#include "boltkit.h"

#define LOG(...) __android_log_print(ANDROID_LOG_INFO, "BoltKit", __VA_ARGS__)

static JavaVM *vm;
static jclass node_class;
static jmethodID node_new;

static struct {
  jmethodID haptic, clipboard_text, set_clipboard, choose_file, choose_photo, share, alert, pick_date,
      web_sign_in, text_input, no_text_input,
      announce, accessibility_changed, takes_back;
} on;

static jobject view; /* the one BoltView, a global reference */
static bolt_host host;
static ANativeWindow *window;
static AChoreographer *choreographer;
static pid_t main_thread;
static int wake = -1;
static int posted, resumed = 1, taking_back;
static jlong frames;

static JNIEnv *env(void) {
  JNIEnv *e = NULL;
  (*vm)->GetEnv(vm, (void **)&e, JNI_VERSION_1_6);
  return e;
}

/* --- strings --- */

static jbyteArray bytes_of(JNIEnv *e, const char *string) {
  jsize length = (jsize)strlen(string);
  jbyteArray bytes = (*e)->NewByteArray(e, length);
  (*e)->SetByteArrayRegion(e, bytes, 0, length, (const jbyte *)string);
  return bytes;
}

/* The caller's to free; NULL for none. */
static char *string_of(JNIEnv *e, jbyteArray bytes) {
  if (!bytes)
    return NULL;
  jsize length = (*e)->GetArrayLength(e, bytes);
  char *string = malloc((size_t)length + 1);
  (*e)->GetByteArrayRegion(e, bytes, 0, length, (jbyte *)string);
  string[length] = 0;
  return string;
}

/* --- upcalls --- */

/* Room for what a call into Java makes, and a clean slate after it. */
static JNIEnv *enter(void) {
  JNIEnv *e = env();
  return view && e && !(*e)->PushLocalFrame(e, 16) ? e : NULL;
}

static void leave(JNIEnv *e) {
  if ((*e)->ExceptionCheck(e)) {
    (*e)->ExceptionDescribe(e);
    (*e)->ExceptionClear(e);
  }
  (*e)->PopLocalFrame(e, NULL);
}

/* --- frames --- */

static void post(void);

static void tell_takes_back(void) {
  int takes = host && bolt_host_takes_back(host);
  if (takes == taking_back)
    return;
  JNIEnv *e = enter();
  if (!e)
    return;
  taking_back = takes;
  (*e)->CallVoidMethod(e, view, on.takes_back, (jboolean)takes);
  leave(e);
}

static int make_frame(uint64_t time) {
  if (!host || !window || !render_current())
    return 0;
  frames++;
  int again = bolt_host_frame(host, time);
  tell_takes_back();
  return again;
}

static void frame(int64_t time, void *data) {
  posted = 0;
  if (make_frame((uint64_t)time))
    post();
}

static void post(void) {
  if (!posted && resumed) {
    posted = 1;
    AChoreographer_postFrameCallback64(choreographer, frame, NULL);
  }
}

static int woken(int fd, int events, void *data) {
  uint64_t count;
  if (read(fd, &count, sizeof count) > 0)
    post();
  return 1;
}

/* --- what the library asks --- */

static uint64_t now_ns(void *userdata) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (uint64_t)t.tv_sec * 1000000000u + (uint64_t)t.tv_nsec;
}

static void request_frame(void *userdata) {
  if (gettid() == main_thread)
    post();
  else {
    uint64_t one = 1;
    if (write(wake, &one, sizeof one) < 0)
      LOG("a frame could not be asked for");
  }
}

static int font_open(void *userdata, const char *name, float size, int weight, float tracking) {
  return text_font_open(name, size, weight, tracking);
}

static void font_metrics(void *userdata, int font, float *ascent, float *descent) {
  text_font_metrics(font, ascent, descent);
}

static const bolt_line *shape(void *userdata, int font, const char *string) {
  return text_shape(font, string);
}

static int line_break(void *userdata, int font, const char *string, int start, float width) {
  return text_line_break(font, string, start, width);
}

static void glyph_bounds(void *userdata, int font, int glyph, float scale, int *width, int *height,
                         int *bearing_x, int *bearing_y) {
  text_glyph_bounds(font, glyph, scale, width, height, bearing_x, bearing_y);
}

static void glyph_draw(void *userdata, int font, int glyph, float scale, int index, int x, int y,
                       int width, int height) {
  render_glyph(text_glyph_rasterize(font, glyph, scale, width, height), index, x, y, width,
               height);
}

static void reset(void *userdata) {
  /* OpenGL keeps a texture's contents until what was drawn with them is. */
}

static void image_draw(void *userdata, int index, int x, int y, int width, int height,
                       const uint8_t *pixels) {
  render_image(pixels, index, x, y, width, height);
}

static void *instances(void *userdata) { return render_instances(); }

static void frame_begin(void *userdata, float width, float height, float scale, int clear,
                        uint32_t color) {
  render_begin(width, height, scale, clear, color);
}

static void draw_run(void *userdata, int first, int count, int x, int y, int width, int height,
                     int backdrop) {
  render_run(first, count, x, y, width, height, backdrop);
}

static void frame_end(void *userdata, int count) { render_end(count); }

static void haptic(void *userdata, int kind) {
  JNIEnv *e = enter();
  if (!e)
    return;
  (*e)->CallVoidMethod(e, view, on.haptic, (jint)kind);
  leave(e);
}

static const char *clipboard_get(void *userdata) {
  static char *text;
  JNIEnv *e = enter();
  if (!e)
    return NULL;
  free(text);
  text = string_of(e, (jbyteArray)(*e)->CallObjectMethod(e, view, on.clipboard_text));
  leave(e);
  return text;
}

static void clipboard_set(void *userdata, const char *string) {
  JNIEnv *e = enter();
  if (!e)
    return;
  (*e)->CallVoidMethod(e, view, on.set_clipboard, bytes_of(e, string));
  leave(e);
}

static void choose_file(void *userdata, int token, int save, const char *types, const char *name) {
  JNIEnv *e = enter();
  if (!e)
    return;
  (*e)->CallVoidMethod(e, view, on.choose_file, (jint)token, (jboolean)(save != 0),
                       bytes_of(e, types), bytes_of(e, name));
  leave(e);
}

static void choose_photo(void *userdata, int token) {
  JNIEnv *e = enter();
  if (!e)
    return;
  (*e)->CallVoidMethod(e, view, on.choose_photo, (jint)token);
  leave(e);
}

static void share(void *userdata, const char *text, const char *url) {
  JNIEnv *e = enter();
  if (!e)
    return;
  (*e)->CallVoidMethod(e, view, on.share, bytes_of(e, text), bytes_of(e, url));
  leave(e);
}

static void alert(void *userdata, int token, const char *title, const char *message,
                  const char *buttons, int destructive) {
  JNIEnv *e = enter();
  if (!e)
    return;
  (*e)->CallVoidMethod(e, view, on.alert, (jint)token, bytes_of(e, title), bytes_of(e, message),
                       bytes_of(e, buttons), (jint)destructive);
  leave(e);
}

static void pick_date(void *userdata, int token, int year, int month, int day) {
  JNIEnv *e = enter();
  if (!e)
    return;
  (*e)->CallVoidMethod(e, view, on.pick_date, (jint)token, (jint)year, (jint)month, (jint)day);
  leave(e);
}

static void web_sign_in(void *userdata, int token, const char *url, const char *scheme) {
  JNIEnv *e = enter();
  if (!e)
    return;
  (*e)->CallVoidMethod(e, view, on.web_sign_in, (jint)token, bytes_of(e, url), bytes_of(e, scheme));
  leave(e);
}

static void text_input(void *userdata, const bolt_text_input *input) {
  JNIEnv *e = enter();
  if (!e)
    return;
  if (input)
    (*e)->CallVoidMethod(e, view, on.text_input, (jint)input->keyboard, (jint)input->return_key,
                         (jboolean)(input->secure != 0), (jboolean)(input->autocorrect != 0),
                         bytes_of(e, input->text), (jint)input->selection_start,
                         (jint)input->selection_end, (jint)input->revision, (jfloat)input->caret_x,
                         (jfloat)input->caret_y, (jfloat)input->caret_width,
                         (jfloat)input->caret_height);
  else
    (*e)->CallVoidMethod(e, view, on.no_text_input);
  leave(e);
}

static void announce(void *userdata, const char *string) {
  JNIEnv *e = enter();
  if (!e)
    return;
  (*e)->CallVoidMethod(e, view, on.announce, bytes_of(e, string));
  leave(e);
}

static void accessibility_changed(void *userdata) {
  JNIEnv *e = enter();
  if (!e)
    return;
  (*e)->CallVoidMethod(e, view, on.accessibility_changed);
  leave(e);
}

/* The system decodes the picture, turned as the file says it is to be seen. */
static int image_read(void *userdata, const char *path, int *width, int *height,
                      const uint8_t **pixels) {
  static uint8_t *bytes;
  AImageDecoder *decoder;
  int done = 0;
  int file = open(path, O_RDONLY | O_CLOEXEC);
  if (file < 0)
    return 0;
  if (AImageDecoder_createFromFd(file, &decoder) == ANDROID_IMAGE_DECODER_SUCCESS) {
    const AImageDecoderHeaderInfo *info = AImageDecoder_getHeaderInfo(decoder);
    int wide = AImageDecoderHeaderInfo_getWidth(info);
    int high = AImageDecoderHeaderInfo_getHeight(info);
    AImageDecoder_setAndroidBitmapFormat(decoder, ANDROID_BITMAP_FORMAT_RGBA_8888);
    AImageDecoder_setDataSpace(decoder, ADATASPACE_SRGB);
    size_t row = (size_t)wide * 4;
    free(bytes);
    bytes = malloc(row * (size_t)high);
    /* Premultiplied unless asked otherwise. */
    if (bytes && AImageDecoder_decodeImage(decoder, bytes, row, row * (size_t)high) ==
                     ANDROID_IMAGE_DECODER_SUCCESS) {
      *width = wide;
      *height = high;
      *pixels = bytes;
      done = 1;
    }
    AImageDecoder_delete(decoder);
  }
  close(file);
  return done;
}

static const char *font_register(void *userdata, const char *path) {
  return text_font_register(path);
}

static const bolt_callbacks callbacks = {
    .now_ns = now_ns,
    .request_frame = request_frame,
    .font_open = font_open,
    .font_metrics = font_metrics,
    .shape = shape,
    .line_break = line_break,
    .glyph_bounds = glyph_bounds,
    .glyph_draw = glyph_draw,
    .glyphs_reset = reset,
    .image_draw = image_draw,
    .images_reset = reset,
    .instances = instances,
    .frame_begin = frame_begin,
    .draw_run = draw_run,
    .frame_end = frame_end,
    .haptic = haptic,
    .clipboard_get = clipboard_get,
    .clipboard_set = clipboard_set,
    .choose_file = choose_file,
    .choose_photo = choose_photo,
    .share = share,
    .alert = alert,
    .pick_date = pick_date,
    .web_sign_in = web_sign_in,
    .text_input = text_input,
    .announce = announce,
    .accessibility_changed = accessibility_changed,
    .image_read = image_read,
    .font_register = font_register};

/* --- the Lisp's output, which Android would drop --- */

static void *read_output(void *from) {
  FILE *stream = fdopen((int)(intptr_t)from, "r");
  char line[1024];
  while (stream && fgets(line, sizeof line, stream))
    __android_log_write(ANDROID_LOG_INFO, "BoltKit", line);
  return NULL;
}

static void log_output(void) {
  int ends[2];
  pthread_t thread;
  if (pipe(ends))
    return;
  dup2(ends[1], 1);
  dup2(ends[1], 2);
  setvbuf(stdout, NULL, _IOLBF, 0);
  setvbuf(stderr, NULL, _IONBF, 0);
  pthread_create(&thread, NULL, read_output, (void *)(intptr_t)ends[0]);
  pthread_detach(thread);
}

/* --- what the view calls --- */

static void start(JNIEnv *e, jobject self, jbyteArray home, jbyteArray temporary) {
  static char *argv[] = {"boltkit", NULL};
  static int started;
  if (started)
    return;
  started = 1;
  char *directory = string_of(e, home), *scratch = string_of(e, temporary);
  setenv("HOME", directory, 1);
  setenv("TMPDIR", scratch, 1);
  free(directory);
  free(scratch);
  log_output();
  main_thread = gettid();
  choreographer = AChoreographer_getInstance();
  wake = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
  ALooper_addFd(ALooper_forThread(), wake, ALOOPER_POLL_CALLBACK, ALOOPER_EVENT_INPUT, woken,
                NULL);
  bolt_runtime_init(1, argv);
}

static void resources(JNIEnv *e, jobject self, jbyteArray directory) {
  char *path = string_of(e, directory);
  bolt_set_resource_directory(path ? path : "");
  free(path);
}

static void forget(JNIEnv *e) {
  if (host)
    bolt_host_destroy(host);
  host = 0;
  if (view)
    (*e)->DeleteGlobalRef(e, view);
  view = NULL;
  taking_back = 0;
}

static jint create(JNIEnv *e, jobject self, jobject new_view, jbyteArray app, jfloat scale) {
  forget(e); /* one window at a time */
  view = (*e)->NewGlobalRef(e, new_view);
  char *name = string_of(e, app);
  render_current();
  host = bolt_host_create(name, &callbacks, NULL, scale);
  if (!host)
    LOG("could not open %s", name);
  free(name);
  return host;
}

static void destroy(JNIEnv *e, jobject self, jint which) {
  if (which && which == host)
    forget(e);
}

static void surface(JNIEnv *e, jobject self, jobject given) {
  render_set_window(NULL);
  if (window)
    ANativeWindow_release(window);
  window = given ? ANativeWindow_fromSurface(e, given) : NULL;
  render_set_window(window);
  if (window)
    post();
}

static void draw(JNIEnv *e, jobject self) {
  if (make_frame(0))
    post();
}

static void resize(JNIEnv *e, jobject self, jint which, jfloat width, jfloat height,
                   jfloat scale) {
  bolt_host_resize(which, width, height, scale);
}

static void insets(JNIEnv *e, jobject self, jint which, jfloat top, jfloat right, jfloat bottom,
                   jfloat left, jfloat keyboard) {
  bolt_host_set_insets(which, top, right, bottom, left, keyboard);
}

static void traits(JNIEnv *e, jobject self, jint which, jboolean dark, jfloat font_scale,
                   jboolean reduced_motion, jboolean high_contrast) {
  bolt_host_set_traits(which, dark, font_scale, reduced_motion, high_contrast);
}

static void touch(JNIEnv *e, jobject self, jint which, jint phase, jint id, jfloat x, jfloat y,
                  jint kind, jfloat pressure) {
  bolt_host_touch(which, phase, id, x, y, kind, pressure);
}

static void key(JNIEnv *e, jobject self, jint which, jboolean down, jint code, jint modifiers) {
  bolt_host_key(which, down, (uint32_t)code, modifiers);
}

static void typed(JNIEnv *e, jobject self, jint which, jbyteArray bytes) {
  char *string = string_of(e, bytes);
  bolt_host_text(which, string);
  free(string);
}

static void text_edit(JNIEnv *e, jobject self, jint which, jint revision, jint from, jint to,
                      jbyteArray bytes, jint selection_start, jint selection_end) {
  char *string = string_of(e, bytes);
  bolt_host_text_edit(which, revision, from, to, string, selection_start, selection_end);
  free(string);
}

static void composition(JNIEnv *e, jobject self, jint which, jint kind, jbyteArray bytes,
                        jint selection_start, jint selection_length) {
  char *string = string_of(e, bytes);
  bolt_host_composition(which, kind, string, selection_start, selection_length);
  free(string);
}

static void back(JNIEnv *e, jobject self, jint which, jint phase, jfloat progress, jint edge) {
  bolt_host_back_gesture(which, phase, progress, edge);
}

static void lifecycle(JNIEnv *e, jobject self, jint which, jint state) {
  bolt_host_lifecycle(which, state);
  if (state == 0) {
    resumed = 1;
    post();
  } else if (state == 1)
    resumed = 0;
}

static void answered(JNIEnv *e, jobject self, jint which, jint token, jbyteArray answer) {
  char *string = string_of(e, answer);
  bolt_host_answer(which, token, string);
  free(string);
}

static jint dev_reload(JNIEnv *e, jobject self, jbyteArray directory) {
  char *string = string_of(e, directory);
  int loaded = string ? bolt_dev_reload(string) : -1;
  free(string);
  return loaded;
}

static jlong frame_count(JNIEnv *e, jobject self) { return frames; }

static jobjectArray nodes(JNIEnv *e, jobject self, jint which) {
  int count = bolt_a11y_sync(which), i;
  jobjectArray array = (*e)->NewObjectArray(e, count, node_class, NULL);
  for (i = 0; i < count; i++) {
    bolt_a11y_node n;
    if (!bolt_a11y_item(which, i, &n) || (*e)->PushLocalFrame(e, 8))
      continue;
    jobject node = (*e)->NewObject(e, node_class, node_new, n.id, n.parent, bytes_of(e, n.role),
                                   bytes_of(e, n.label), bytes_of(e, n.value), n.flags, n.x, n.y,
                                   n.width, n.height);
    (*e)->SetObjectArrayElement(e, array, i, node);
    (*e)->PopLocalFrame(e, NULL);
  }
  return array;
}

static jboolean perform(JNIEnv *e, jobject self, jint which, jint id, jint action,
                        jbyteArray bytes) {
  char *string = string_of(e, bytes);
  int done = bolt_a11y_perform(which, id, action, string ? string : "");
  free(string);
  return done != 0;
}

JNIEXPORT jint JNI_OnLoad(JavaVM *machine, void *reserved) {
  static const JNINativeMethod methods[] = {
      {"start", "([B[B)V", start},
      {"resources", "([B)V", resources},
      {"create", "(Lcom/almightylisp/bolt/BoltView;[BF)I", create},
      {"destroy", "(I)V", destroy},
      {"surface", "(Landroid/view/Surface;)V", surface},
      {"draw", "()V", draw},
      {"resize", "(IFFF)V", resize},
      {"insets", "(IFFFFF)V", insets},
      {"traits", "(IZFZZ)V", traits},
      {"touch", "(IIIFFIF)V", touch},
      {"key", "(IZII)V", key},
      {"text", "(I[B)V", typed},
      {"textEdit", "(IIII[BII)V", text_edit},
      {"composition", "(II[BII)V", composition},
      {"back", "(IIFI)V", back},
      {"lifecycle", "(II)V", lifecycle},
      {"answer", "(II[B)V", answered},
      {"devReload", "([B)I", dev_reload},
      {"frameCount", "()J", frame_count},
      {"nodes", "(I)[Lcom/almightylisp/bolt/BoltNode;", nodes},
      {"perform", "(III[B)Z", perform},
  };
  JNIEnv *e;
  vm = machine;
  if ((*vm)->GetEnv(vm, (void **)&e, JNI_VERSION_1_6))
    return -1;
  jclass native = (*e)->FindClass(e, "com/almightylisp/bolt/BoltNative");
  jclass node = (*e)->FindClass(e, "com/almightylisp/bolt/BoltNode");
  jclass bolt_view = (*e)->FindClass(e, "com/almightylisp/bolt/BoltView");
  if (!native || !node || !bolt_view ||
      (*e)->RegisterNatives(e, native, methods, sizeof methods / sizeof *methods))
    return -1;
  node_class = (*e)->NewGlobalRef(e, node);
  node_new = (*e)->GetMethodID(e, node, "<init>", "(II[B[B[BIFFFF)V");
  on.haptic = (*e)->GetMethodID(e, bolt_view, "onHaptic", "(I)V");
  on.clipboard_text = (*e)->GetMethodID(e, bolt_view, "clipboardText", "()[B");
  on.set_clipboard = (*e)->GetMethodID(e, bolt_view, "setClipboard", "([B)V");
  on.choose_file = (*e)->GetMethodID(e, bolt_view, "chooseFile", "(IZ[B[B)V");
  on.choose_photo = (*e)->GetMethodID(e, bolt_view, "choosePhoto", "(I)V");
  on.share = (*e)->GetMethodID(e, bolt_view, "share", "([B[B)V");
  on.alert = (*e)->GetMethodID(e, bolt_view, "alert", "(I[B[B[BI)V");
  on.pick_date = (*e)->GetMethodID(e, bolt_view, "pickDate", "(IIII)V");
  on.web_sign_in = (*e)->GetMethodID(e, bolt_view, "webSignIn", "(I[B[B)V");
  on.text_input = (*e)->GetMethodID(e, bolt_view, "onTextInput", "(IIZZ[BIIIFFFF)V");
  on.no_text_input = (*e)->GetMethodID(e, bolt_view, "onNoTextInput", "()V");
  on.announce = (*e)->GetMethodID(e, bolt_view, "onAnnounce", "([B)V");
  on.accessibility_changed = (*e)->GetMethodID(e, bolt_view, "onAccessibilityChanged", "()V");
  on.takes_back = (*e)->GetMethodID(e, bolt_view, "onTakesBack", "(Z)V");
  return JNI_VERSION_1_6;
}
