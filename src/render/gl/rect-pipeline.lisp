(defpackage #:almighty-bolt/render/gl/rect-pipeline
  (:use #:cl)
  (:local-nicknames (#:device #:almighty-bolt/render/gl/device)
                    (#:shader-math #:almighty-bolt/render/shader-math)
                    (#:clock #:almighty-bolt/clock))
  (:export #:+vertex-source+
           #:+fragment-source+
           #:pipeline
           #:make-pipeline
           #:release-pipeline
           #:pipeline-program
           #:pipeline-viewport-location
           #:pipeline-scale-location
           #:pipeline-image-inverse-location
           #:pipeline-shader-compile-ns
           #:pipeline-states-ns))

(in-package #:almighty-bolt/render/gl/rect-pipeline)

;;; The pipeline that draws rectangles, rounded rectangles, strokes, shadows, glyphs and images: the
;;; Metal one (src/render/metal/rect-pipeline.lisp) in GLSL, line for line, so that all draw the same
;;; pixels. Every command is one instance of a four-vertex strip, read from a vertex buffer of the
;;; instances that src/render/instances.lisp writes; the vertex shader places the quad and the
;;; fragment shader covers it by the shape's signed distance, or reads the glyph or image atlas.
;;; Colours are premultiplied by coverage and blended with "source over". The shared math is written
;;; with HLSL's and Metal's names, which the preamble gives GLSL.

;; The lines that say which GLSL this is: the desktop's here. OpenGL ES 3.0 takes the same shaders
;; after "#version 300 es" and a default precision for float and int (not tried yet).
(defparameter +header+
  "#version 330 core
")

(defparameter +preamble+
  "#define float2 vec2
#define float4 vec4
#define lerp mix
#define atan2(y, x) atan(y, x)
#define fmod(a, b) ((a) - (b) * trunc((a) / (b)))
#define packed packed_bits   // a word GLSL keeps for itself
")

(defparameter +vertex-source+
  (concatenate 'string +header+ +preamble+
               (format nil "#define TABLE_WIDTH ~d~%" device:+table-width+)
               "
layout(location = 0) in vec4 rect;          // x, y, width, height in points, from the top left
layout(location = 1) in float parameter;    // the corner radius in points, or the index in an atlas
layout(location = 2) in uint color;         // red, green, blue, alpha: a byte each, red in the high byte
layout(location = 3) in uint kind;          // as the Metal shader says
layout(location = 4) in float extra;        // a shadow's blur; a dashed stroke's dash and gap; or 0

uniform vec2 viewport;               // the size of the drawing area in points
uniform float frame_scale;           // pixels per point
uniform float image_inv_size;        // 1.0 / image atlas width (and height) in texels
uniform highp sampler2D glyph_uvs;   // tables of boxes: entry i at (i % TABLE_WIDTH, i / TABLE_WIDTH)
uniform highp sampler2D image_uvs;

out vec2 v_local;                    // offset from the shape's centre, in points
out vec2 v_uv;                       // texture coordinates, for a glyph or an image
flat out vec4 v_uv_box;              // an image's own box in its atlas
flat out vec2 v_half_size;
flat out float v_radius;
flat out float v_extra;
flat out float v_scale;
flat out vec4 v_color;
flat out uint v_kind;

vec4 entry(highp sampler2D table, int i) {
  return texelFetch(table, ivec2(i % TABLE_WIDTH, i / TABLE_WIDTH), 0);
}

void main() {
  bool glyph = kind == 2u || kind == 5u || kind == 6u;
  bool image = kind == 8u || kind == 9u;
  vec2 corner = vec2(float(gl_VertexID & 1), float(gl_VertexID >> 1));
  vec2 half_size = rect.zw * 0.5;
  float margin = (glyph || image) ? 0.0 : 1.0 / frame_scale;
  if (kind == 7u) margin += 1.5 * extra;
  vec2 local = (corner * 2.0 - 1.0) * (half_size + margin);
  vec2 p = rect.xy + half_size + local;
  uint c = color;
  gl_Position = vec4(p.x / viewport.x * 2.0 - 1.0, 1.0 - p.y / viewport.y * 2.0, 0.0, 1.0);
  v_local = local;
  v_uv = vec2(0.0, 0.0);
  v_uv_box = vec4(0.0, 0.0, 0.0, 0.0);
  if (glyph) {
    vec4 uvs = entry(glyph_uvs, int(parameter));
    vec2 along = kind == 5u ? vec2(1.0 - corner.y, corner.x)
               : kind == 6u ? vec2(corner.y, 1.0 - corner.x)
               : corner;
    v_uv = lerp(uvs.xy, uvs.zw, along);
  }
  if (image) {
    vec4 uvs = entry(image_uvs, int(parameter));
    float half_texel = 0.5 * image_inv_size;
    v_uv = lerp(uvs.xy, uvs.zw, corner);
    v_uv_box = vec4(uvs.xy + half_texel, uvs.zw - half_texel);
  }
  v_half_size = half_size;
  v_radius = (glyph || image) ? 0.0 : min(parameter, min(half_size.x, half_size.y));
  v_extra = extra;
  v_scale = frame_scale;
  v_color = vec4(float((c >> 24) & 255u), float((c >> 16) & 255u),
                 float((c >> 8) & 255u), float(c & 255u)) / 255.0;
  v_kind = kind;
}
")
  "The GLSL source of the vertex shader of the rectangle, glyph and image pipeline.")

(defparameter +fragment-source+
  (concatenate 'string +header+ +preamble+
               (shader-math:shader-math-source)
               "

uniform sampler2D atlas;
uniform sampler2D images;

in vec2 v_local;
in vec2 v_uv;
flat in vec4 v_uv_box;
flat in vec2 v_half_size;
flat in float v_radius;
flat in float v_extra;
flat in float v_scale;
flat in vec4 v_color;
flat in uint v_kind;

out vec4 fragment;

void main() {
  vec4 col = v_color;
  float coverage;
  if (v_kind == 0u) {
    vec2 q = abs(v_local) - v_half_size;
    coverage = clamp(0.5 - max(q.x, q.y) * v_scale, 0.0, 1.0);
  } else if (v_kind == 2u || v_kind == 5u || v_kind == 6u) {
    coverage = textureLod(atlas, v_uv, 0.0).r;
  } else if (v_kind == 8u || v_kind == 9u) {
    vec2 uv = clamp(v_uv, v_uv_box.xy, v_uv_box.zw);
    vec4 texel = textureLod(images, uv, 0.0);
    if (v_kind == 8u) { fragment = texel * v_color.a; return; }
    coverage = texel.a;
  } else if (v_kind == 7u && v_extra * v_scale >= 1.0) {
    coverage = clamp(shadow_coverage(v_local, v_half_size, v_extra * 0.5, v_radius), 0.0, 1.0);
  } else {
    vec2 q = abs(v_local) - (v_half_size - v_radius);
    float d = length(max(q, 0.0)) + min(max(q.x, q.y), 0.0) - v_radius;
    if (v_kind > 16u) {
      float w = float(v_kind - 16u) * 0.25;
      d = abs(d + w * 0.5) - w * 0.5;
    }
    coverage = clamp(0.5 - d * v_scale, 0.0, 1.0);
    if (v_kind > 16u && v_extra > 0.0) {
      uint packed = uint(v_extra + 0.5);
      float dash = float(packed & 4095u) * 0.25;
      float gap = float(packed >> 12u) * 0.25;
      float period = dash + gap;
      float m = fmod(edge_position(v_local, v_half_size, v_radius), period);
      float inside = max(min(m, dash - m), m - period);
      coverage *= clamp(0.5 + inside * v_scale, 0.0, 1.0);
    } else if (v_kind == 10u) {
      float t = clamp((v_local.y + v_half_size.y) / max(v_half_size.y * 2.0, 0.0001), 0.0, 1.0);
      col = lerp(col, unpack_extra_color(v_extra), t);
    } else if (v_kind == 11u) {
      float py = max(v_local.y + v_half_size.y, 0.0);
      float m = fmod(py, 2.0);
      float inside = max(min(m, 1.0 - m), m - 2.0);
      float stripe = clamp(0.5 + inside * v_scale, 0.0, 1.0);
      col = lerp(col, unpack_extra_color(v_extra), stripe);
    } else if (v_kind == 12u) {
      float diag = max(v_local.x + v_half_size.x + v_local.y + v_half_size.y, 0.0);
      float wave = 0.5 + 0.5 * cos(diag * 0.45);
      col = lerp(col, unpack_extra_color(v_extra), wave);
    } else if (v_kind == 13u) {
      float px = floor(max(v_local.x + v_half_size.x, 0.0));
      float py = floor(max(v_local.y + v_half_size.y, 0.0));
      float chk = fmod(px + py, 2.0);
      col = lerp(col, unpack_extra_color(v_extra), chk);
    } else if (v_kind == 14u) {
      float px = floor(max(v_local.x + v_half_size.x, 0.0));
      float py = floor(max(v_local.y + v_half_size.y, 0.0));
      float speck = (fmod(px, 4.0) < 0.5 && fmod(py, 4.0) < 0.5) ? 1.0 : 0.0;
      col = lerp(col, unpack_extra_color(v_extra), speck);
    } else if (v_kind == 15u) {
      float px = floor(max(v_local.x + v_half_size.x, 0.0));
      float py = floor(max(v_local.y + v_half_size.y, 0.0));
      float grid = (fmod(px, 8.0) < 0.5 || fmod(py, 8.0) < 0.5) ? 1.0 : 0.0;
      col = lerp(col, unpack_extra_color(v_extra), grid);
    }
  }
  float alpha = col.a * coverage;
  fragment = vec4(col.rgb * alpha, alpha);
}
")
  "The GLSL source of the fragment shader.")

(defconstant +gl-vertex-shader+ #x8B31)
(defconstant +gl-fragment-shader+ #x8B30)
(defconstant +gl-compile-status+ #x8B81)
(defconstant +gl-link-status+ #x8B82)

(defstruct (pipeline (:constructor %make-pipeline))
  (program 0 :read-only t)
  (viewport-location 0 :type fixnum :read-only t)
  (scale-location 0 :type fixnum :read-only t)
  (image-inverse-location 0 :type fixnum :read-only t)
  (shader-compile-ns 0 :read-only t)
  (states-ns 0 :read-only t))

(defun status (getter object name)
  (cffi:with-foreign-object (value :int)
    (funcall getter object name value)
    (cffi:mem-ref value :int)))

(defun info-log (getter object)
  (cffi:with-foreign-object (log :char 8192)
    (setf (cffi:mem-ref log :char) 0)
    (funcall getter object 8192 (cffi:null-pointer) log)
    (cffi:foreign-string-to-lisp log)))

(defun compile-shader (kind source)
  (let ((shader (device:gl-create-shader kind)))
    (cffi:with-foreign-string (text source :encoding :utf-8)
      (cffi:with-foreign-object (strings :pointer)
        (setf (cffi:mem-ref strings :pointer) text)
        (device:gl-shader-source shader 1 strings (cffi:null-pointer))))
    (device:gl-compile-shader shader)
    (when (zerop (status #'device:gl-get-shaderiv shader +gl-compile-status+))
      (error "A shader did not compile:~%~a" (info-log #'device:gl-get-shader-info-log shader)))
    shader))

(defun uniform (program name)
  (device:gl-get-uniform-location program name))

(defun make-pipeline (device)
  "Compile the shaders on DEVICE and link them into the program the renderer draws with."
  (device:with-device (device)
    (let* ((start (clock:now-ns))
           (vertex (compile-shader +gl-vertex-shader+ +vertex-source+))
           (fragment (compile-shader +gl-fragment-shader+ +fragment-source+))
           (compiled (clock:now-ns))
           (program (device:gl-create-program)))
      (device:gl-attach-shader program vertex)
      (device:gl-attach-shader program fragment)
      (device:gl-link-program program)
      (device:gl-delete-shader vertex)
      (device:gl-delete-shader fragment)
      (when (zerop (status #'device:gl-get-programiv program +gl-link-status+))
        (error "The shaders did not link:~%~a" (info-log #'device:gl-get-program-info-log program)))
      ;; The textures are always in the same units: the glyphs, the images, and the boxes of each.
      (device:gl-use-program program)
      (loop :for name :in '("atlas" "images" "glyph_uvs" "image_uvs")
            :for unit :from 0
            :do (device:gl-uniform1i (uniform program name) unit))
      (%make-pipeline :program program
                      :viewport-location (uniform program "viewport")
                      :scale-location (uniform program "frame_scale")
                      :image-inverse-location (uniform program "image_inv_size")
                      :shader-compile-ns (- compiled start)
                      :states-ns (- (clock:now-ns) compiled)))))

(defun release-pipeline (pipeline)
  (device:gl-delete-program (pipeline-program pipeline))
  nil)
