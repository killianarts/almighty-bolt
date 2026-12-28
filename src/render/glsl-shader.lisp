(defpackage #:almighty-bolt/render/glsl-shader
  (:use #:cl)
  (:local-nicknames (#:shader-math #:almighty-bolt/render/shader-math))
  (:export #:+table-width+
           #:shader-source))

(in-package #:almighty-bolt/render/glsl-shader)

;;; The shader of the OpenGL pipelines: Linux's (gl/rect-pipeline.lisp) and, through
;;; bolt_glsl_source in native/include/bolt_mobile.h, Android's. It is the Metal shader
;;; (metal-shader.lisp) in GLSL, line for line, so that all draw the same pixels. Every command is
;;; one instance of a four-vertex strip, read from a vertex buffer of the instances that
;;; src/render/instances.lisp writes; the vertex shader places the quad and the fragment shader
;;; covers it by the shape's signed distance, or reads the glyph or image atlas. Colours are
;;; premultiplied by coverage and blended with "source over". The shared math is written with HLSL's
;;; and Metal's names, which the preamble gives GLSL.

(defconstant +table-width+ 1024
  "The entries in a row of the textures that hold each glyph's and image's box.")

(defparameter +preamble+
  "#define float2 vec2
#define float4 vec4
#define lerp mix
#define atan2(y, x) atan(y, x)
#define fmod(a, b) ((a) - (b) * trunc((a) / (b)))
#define packed packed_bits   // a word GLSL keeps for itself
")

(defparameter +vertex-body+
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

(defparameter +fragment-body+
  "

uniform sampler2D atlas;
uniform sampler2D images;
uniform sampler2D backdrop;          // a copy of the frame so far, with its smaller copies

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
    } else if (v_kind == 16u) {
      vec2 size = vec2(textureSize(backdrop, 0));
      vec2 at = gl_FragCoord.xy / size;
      float sigma = max(v_extra * 0.5 * v_scale, 1.0);
      float lod = log2(sigma);
      vec3 sum = vec3(0.0);
      float total = 0.0;
      for (int i = -2; i <= 2; i++) {
        for (int j = -2; j <= 2; j++) {
          float weight = exp(-0.5 * float(i * i + j * j));
          sum += weight * textureLod(backdrop, at + vec2(float(i), float(j)) * sigma / size, lod).rgb;
          total += weight;
        }
      }
      col = vec4(lerp(sum / total, col.rgb, col.a), 1.0);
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

(defun shader-source (stage es)
  "The source of STAGE, :VERTEX or :FRAGMENT, for OpenGL 3.3, or with ES for OpenGL ES 3.0."
  (concatenate 'string
               (if es
                   (format nil "#version 300 es~%precision highp float;~%precision highp int;~%")
                   (format nil "#version 330 core~%"))
               +preamble+
               (ecase stage
                 (:vertex
                  (concatenate 'string (format nil "#define TABLE_WIDTH ~d~%" +table-width+)
                               +vertex-body+))
                 (:fragment
                  (concatenate 'string (shader-math:shader-math-source) +fragment-body+)))))
