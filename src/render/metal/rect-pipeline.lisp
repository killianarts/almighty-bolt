(defpackage #:almighty-bolt/render/metal/rect-pipeline
  (:use #:cl)
  (:local-nicknames (#:objc #:almighty-bolt/platform/macos/objc)
                    (#:device #:almighty-bolt/render/metal/device)
                    (#:shader-math #:almighty-bolt/render/shader-math)
                    (#:clock #:almighty-bolt/clock))
  (:export #:+shader-source+
           #:make-rect-pipeline))

(in-package #:almighty-bolt/render/metal/rect-pipeline)

;;; The pipeline that draws rectangles, rounded rectangles, glyphs and images. Every
;;; command is one instance of a four-vertex strip. For a shape the vertex shader
;;; places the quad one pixel larger than the shape all round and the fragment
;;; shader covers the shape by its signed distance, so that edges and corners are
;;; antialiased and a plain rectangle is a rounded one with radius zero. For a
;;; glyph the quad is its bitmap, and the fragment shader reads the coverage from
;;; the glyph atlas; for an image the quad is where it is drawn, and the colour is
;;; read from the image atlas. Colours are premultiplied by coverage and blended with
;;; "source over". The instances are as src/render/instances.lisp writes them.

(defparameter +shader-source+
  (concatenate 'string
               "#include <metal_stdlib>
using namespace metal;

struct Instance {
  float4 rect;      // x, y, width, height in points, from the top left
  float parameter;  // the corner radius in points, or a glyph's index in the atlas
  uint color;       // red, green, blue, alpha: a byte each, red in the high byte
  uint kind;        // 0 rectangle, 1 rounded rectangle, 2 glyph, 5 and 6 a glyph turned up or
                    // down, 7 a shadow, 8 an image, 9 an image tinted, 10 vertical gradient,
                    // 11 horizontal pinstripe, 12 diagonal wave stripe, 13 checkerboard stipple,
                    // 16 + quarter points a stroke
  float extra;      // a shadow's blur in points; a dashed stroke's dash and gap in quarter
                    // points, twelve bits each, the dash low; a packed 24-bit RGBA6 colour for
                    // kinds 10, 11, 12 and 13; 0 for the rest
};

struct Frame {
  float2 viewport;       // the size of the drawing area in points
  float scale;           // pixels per point
  float image_inv_size;  // 1.0 / image atlas width (and height) in texels
};

struct VertexOut {
  float4 position [[position]];
  float2 local;                    // offset from the shape's centre, in points
  float2 uv;                       // texture coordinates, for a glyph or an image
  float4 uv_box [[flat]];          // an image's own box in its atlas, inset by half a texel
  float2 half_size [[flat]];
  float radius [[flat]];
  float extra [[flat]];
  float scale [[flat]];
  half4 color [[flat]];
  uint kind [[flat]];
};

vertex VertexOut rect_vertex(uint vertex_id [[vertex_id]],
                             uint instance_id [[instance_id]],
                             constant Instance *instances [[buffer(0)]],
                             constant Frame &frame [[buffer(1)]],
                             constant float4 *glyph_uvs [[buffer(2)]],
                             constant float4 *image_uvs [[buffer(3)]]) {
  Instance inst = instances[instance_id];
  bool glyph = inst.kind == 2u || inst.kind == 5u || inst.kind == 6u;
  bool image = inst.kind == 8u || inst.kind == 9u;
  float2 corner = float2(float(vertex_id & 1), float(vertex_id >> 1));
  float2 half_size = inst.rect.zw * 0.5;
  // A shape gets one more pixel all round for its antialiased edge; a glyph's
  // bitmap already has its own margin, and an image is its rectangle; a shadow reaches three
  // standard deviations, a blur and a half, past its rectangle.
  float margin = (glyph || image) ? 0.0 : 1.0 / frame.scale;
  if (inst.kind == 7u) margin += 1.5 * inst.extra;
  float2 local = (corner * 2.0 - 1.0) * (half_size + margin);
  float2 point = inst.rect.xy + half_size + local;
  uint c = inst.color;
  VertexOut out;
  out.position = float4(point.x / frame.viewport.x * 2.0 - 1.0,
                        1.0 - point.y / frame.viewport.y * 2.0, 0.0, 1.0);
  out.local = local;
  out.uv = float2(0.0);
  out.uv_box = float4(0.0);
  if (glyph) {
    float4 uvs = glyph_uvs[uint(inst.parameter)];   // left, top, right, bottom
    // A turned glyph's quad is its bitmap turned a quarter: up (to the left), the bitmap's top
    // is the quad's left and its left the quad's bottom; down, its top is the right and its
    // left the top.
    float2 along = inst.kind == 5u ? float2(1.0 - corner.y, corner.x)
                 : inst.kind == 6u ? float2(corner.y, 1.0 - corner.x)
                 : corner;
    out.uv = mix(uvs.xy, uvs.zw, along);
  }
  if (image) {
    float4 uvs = image_uvs[uint(inst.parameter)];   // left, top, right, bottom
    float half_texel = 0.5 * frame.image_inv_size;
    out.uv = mix(uvs.xy, uvs.zw, corner);
    out.uv_box = float4(uvs.xy + half_texel, uvs.zw - half_texel);
  }
  out.half_size = half_size;
  out.radius = (glyph || image) ? 0.0 : min(inst.parameter, min(half_size.x, half_size.y));
  out.extra = inst.extra;
  out.scale = frame.scale;
  out.color = half4(half((c >> 24) & 255u), half((c >> 16) & 255u),
                    half((c >> 8) & 255u), half(c & 255u)) / half(255.0);
  out.kind = inst.kind;
  return out;
}

"
               (shader-math:shader-math-source :qualifier "static ")
               "

fragment float4 rect_fragment(VertexOut in [[stage_in]],
                              texture2d<float> atlas [[texture(0)]],
                              texture2d<float> images [[texture(1)]]) {
  float4 col = float4(in.color);
  float coverage;
  if (in.kind == 0u) {
    // Plain axis-aligned rectangle: box distance needs no sqrt.
    float2 q = abs(in.local) - in.half_size;
    coverage = clamp(0.5 - max(q.x, q.y) * in.scale, 0.0, 1.0);
  } else if (in.kind == 2u || in.kind == 5u || in.kind == 6u) {
    // The atlas is at device resolution, so sample it texel for pixel.
    constexpr sampler nearest(coord::normalized, filter::nearest, address::clamp_to_edge);
    coverage = atlas.sample(nearest, in.uv, level(0.0)).r;
  } else if (in.kind == 8u || in.kind == 9u) {
    // An image is filtered, drawn at any size, and kept half a texel inside its own box, so that
    // the filter never reaches the image beside it. Its pixels are premultiplied already.
    constexpr sampler smooth(coord::normalized, filter::linear, address::clamp_to_edge);
    float2 uv = clamp(in.uv, in.uv_box.xy, in.uv_box.zw);
    float4 texel = images.sample(smooth, uv, level(0.0));
    if (in.kind == 8u) return texel * col.a;
    coverage = texel.a;
  } else if (in.kind == 7u && in.extra * in.scale >= 1.0) {
    // The standard deviation is half the blur, as design tools have it.
    coverage = clamp(shadow_coverage(in.local, in.half_size, in.extra * 0.5, in.radius), 0.0, 1.0);
  } else {
    // Signed distance to a rounded box: negative inside, zero on the edge. A shadow
    // blurred by less than a pixel is drawn as its box.
    float2 q = abs(in.local) - (in.half_size - in.radius);
    float d = length(max(q, 0.0)) + min(max(q.x, q.y), 0.0) - in.radius;
    // A stroke is the band of width W just inside the edge: -W <= d <= 0.
    if (in.kind > 16u) {
      float w = float(in.kind - 16u) * 0.25;
      d = abs(d + w * 0.5) - w * 0.5;
    }
    coverage = clamp(0.5 - d * in.scale, 0.0, 1.0);
    // A dashed stroke: on for the dash and off for the gap, by how far round the edge the point
    // is, antialiased at each end of a dash.
    if (in.kind > 16u && in.extra > 0.0) {
      uint packed = uint(in.extra + 0.5);
      float dash = float(packed & 4095u) * 0.25;
      float gap = float(packed >> 12) * 0.25;
      float period = dash + gap;
      float m = fmod(edge_position(in.local, in.half_size, in.radius), period);
      float inside = max(min(m, dash - m), m - period);
      coverage *= clamp(0.5 + inside * in.scale, 0.0, 1.0);
    } else if (in.kind == 10u) {
      float t = clamp((in.local.y + in.half_size.y) / max(in.half_size.y * 2.0, 0.0001), 0.0, 1.0);
      col = mix(col, unpack_extra_color(in.extra), t);
    } else if (in.kind == 11u) {
      float py = max(in.local.y + in.half_size.y, 0.0);
      float m = fmod(py, 2.0);
      float inside = max(min(m, 1.0 - m), m - 2.0);
      float stripe = clamp(0.5 + inside * in.scale, 0.0, 1.0);
      col = mix(col, unpack_extra_color(in.extra), stripe);
    } else if (in.kind == 12u) {
      float diag = max(in.local.x + in.half_size.x + in.local.y + in.half_size.y, 0.0);
      float wave = 0.5 + 0.5 * cos(diag * 0.45);
      col = mix(col, unpack_extra_color(in.extra), wave);
    } else if (in.kind == 13u) {
      float px = floor(max(in.local.x + in.half_size.x, 0.0));
      float py = floor(max(in.local.y + in.half_size.y, 0.0));
      float chk = fmod(px + py, 2.0);
      col = mix(col, unpack_extra_color(in.extra), chk);
    } else if (in.kind == 14u) {
      float px = floor(max(in.local.x + in.half_size.x, 0.0));
      float py = floor(max(in.local.y + in.half_size.y, 0.0));
      float dot = (fmod(px, 4.0) < 0.5 && fmod(py, 4.0) < 0.5) ? 1.0 : 0.0;
      col = mix(col, unpack_extra_color(in.extra), dot);
    } else if (in.kind == 15u) {
      float px = floor(max(in.local.x + in.half_size.x, 0.0));
      float py = floor(max(in.local.y + in.half_size.y, 0.0));
      float grid = (fmod(px, 8.0) < 0.5 || fmod(py, 8.0) < 0.5) ? 1.0 : 0.0;
      col = mix(col, unpack_extra_color(in.extra), grid);
    }
  }
  float alpha = col.a * coverage;
  return float4(col.rgb * alpha, alpha);
}
")
  "The Metal Shading Language source of the rectangle and glyph pipeline.")

(defconstant +blend-one+ 1)
(defconstant +blend-one-minus-source-alpha+ 5)

(defun make-rect-pipeline (device pixel-format)
  "Compile the shaders and make the pipeline state for drawing into textures of
PIXEL-FORMAT. Returns the state and, for measuring, the nanoseconds the shader
compiler and the pipeline took, as three values."
  (let* ((start (clock:now-ns))
         (library (device:compile-library device +shader-source+))
         (compiled (clock:now-ns))
         (vertex (device:make-function library "rect_vertex"))
         (fragment (device:make-function library "rect_fragment"))
         (descriptor (objc:msg-send :id (objc:msg-send :id (objc:objc-class "MTLRenderPipelineDescriptor")
                                                       "alloc")
                                    "init"))
         (attachment (objc:msg-send :id (objc:msg-send :id descriptor "colorAttachments")
                                    "objectAtIndexedSubscript:" (:ulong 0))))
    (objc:msg-send :void descriptor "setVertexFunction:" (:id vertex))
    (objc:msg-send :void descriptor "setFragmentFunction:" (:id fragment))
    (objc:msg-send :void attachment "setPixelFormat:" (:ulong pixel-format))
    (objc:msg-send :void attachment "setBlendingEnabled:" (:bool t))
    (objc:msg-send :void attachment "setSourceRGBBlendFactor:" (:ulong +blend-one+))
    (objc:msg-send :void attachment "setDestinationRGBBlendFactor:"
                   (:ulong +blend-one-minus-source-alpha+))
    (objc:msg-send :void attachment "setSourceAlphaBlendFactor:" (:ulong +blend-one+))
    (objc:msg-send :void attachment "setDestinationAlphaBlendFactor:"
                   (:ulong +blend-one-minus-source-alpha+))
    (let ((state (device:make-pipeline-state device descriptor)))
      (values state (- compiled start) (- (clock:now-ns) compiled)))))
