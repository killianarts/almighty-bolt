(defpackage #:almighty-bolt/render/d3d11/rect-pipeline
  (:use #:cl)
  (:local-nicknames (#:com #:almighty-bolt/platform/windows/com)
                    (#:device #:almighty-bolt/render/d3d11/device)
                    (#:shader-math #:almighty-bolt/render/shader-math)
                    (#:clock #:almighty-bolt/clock))
  (:export #:+shader-source+
           #:pipeline
           #:make-pipeline
           #:release-pipeline
           #:pipeline-vertex-shader
           #:pipeline-pixel-shader
           #:pipeline-input-layout
           #:pipeline-blend-state
           #:pipeline-rasterizer-state
           #:pipeline-nearest-sampler
           #:pipeline-smooth-sampler
           #:pipeline-shader-compile-ns
           #:pipeline-states-ns))

(in-package #:almighty-bolt/render/d3d11/rect-pipeline)

;;; The pipeline that draws rectangles, rounded rectangles, strokes, shadows, glyphs and images: the
;;; Metal one (src/render/metal/rect-pipeline.lisp) in HLSL, line for line, so that both draw the same
;;; pixels. Every command is one instance of a four-vertex strip, read from a vertex buffer of the
;;; instances that src/render/instances.lisp writes; the vertex shader places the quad and the pixel
;;; shader covers it by the shape's signed distance, or reads the glyph or image atlas. Colours are
;;; premultiplied by coverage and blended with "source over". The shaders are compiled when the
;;; pipeline is made, with d3dcompiler_47, which every Windows since 10 has, for shader model 4, which
;;; every Direct3D 11 device runs.

(defparameter +shader-source+
  (concatenate 'string
               "struct Instance {
  float4 rect : RECT;            // x, y, width, height in points, from the top left
  float parameter : PARAMETER;   // the corner radius in points, or the index in an atlas
  uint color : COLOR;            // red, green, blue, alpha: a byte each, red in the high byte
  uint kind : KIND;              // as the Metal shader says
  float extra : EXTRA;           // a shadow's blur; a dashed stroke's dash and gap; or 0
};

cbuffer Frame : register(b0) {
  float2 viewport;               // the size of the drawing area in points
  float frame_scale;             // pixels per point
  float image_inv_size;          // 1.0 / image atlas width (and height) in texels
};

Buffer<float4> glyph_uvs : register(t2);
Buffer<float4> image_uvs : register(t3);
Texture2D<float> atlas : register(t0);
Texture2D<float4> images : register(t1);
Texture2D<float4> backdrop : register(t4);   // a copy of the frame so far, with its smaller copies
SamplerState nearest : register(s0);
SamplerState smooth : register(s1);

struct VertexOut {
  float4 position : SV_Position;
  float2 local : LOCAL;                          // offset from the shape's centre, in points
  float2 uv : UV;                                // texture coordinates, for a glyph or an image
  nointerpolation float4 uv_box : UVBOX;         // an image's own box in its atlas
  nointerpolation float2 half_size : HALFSIZE;
  nointerpolation float radius : RADIUS;
  nointerpolation float extra : EXTRA;
  nointerpolation float scale : SCALE;
  nointerpolation float4 color : COLOR;
  nointerpolation uint kind : KIND;
};

VertexOut rect_vertex(Instance inst, uint vertex_id : SV_VertexID) {
  bool glyph = inst.kind == 2u || inst.kind == 5u || inst.kind == 6u;
  bool image = inst.kind == 8u || inst.kind == 9u;
  float2 corner = float2(float(vertex_id & 1u), float(vertex_id >> 1u));
  float2 half_size = inst.rect.zw * 0.5;
  float margin = (glyph || image) ? 0.0 : 1.0 / frame_scale;
  if (inst.kind == 7u) margin += 1.5 * inst.extra;
  float2 local = (corner * 2.0 - 1.0) * (half_size + margin);
  float2 p = inst.rect.xy + half_size + local;
  uint c = inst.color;
  VertexOut o;
  o.position = float4(p.x / viewport.x * 2.0 - 1.0, 1.0 - p.y / viewport.y * 2.0, 0.0, 1.0);
  o.local = local;
  o.uv = float2(0.0, 0.0);
  o.uv_box = float4(0.0, 0.0, 0.0, 0.0);
  if (glyph) {
    float4 uvs = glyph_uvs[uint(inst.parameter)];
    float2 along = inst.kind == 5u ? float2(1.0 - corner.y, corner.x)
                 : inst.kind == 6u ? float2(corner.y, 1.0 - corner.x)
                 : corner;
    o.uv = lerp(uvs.xy, uvs.zw, along);
  }
  if (image) {
    float4 uvs = image_uvs[uint(inst.parameter)];
    float half_texel = 0.5 * image_inv_size;
    o.uv = lerp(uvs.xy, uvs.zw, corner);
    o.uv_box = float4(uvs.xy + half_texel, uvs.zw - half_texel);
  }
  o.half_size = half_size;
  o.radius = (glyph || image) ? 0.0 : min(inst.parameter, min(half_size.x, half_size.y));
  o.extra = inst.extra;
  o.scale = frame_scale;
  o.color = float4(float((c >> 24) & 255u), float((c >> 16) & 255u),
                   float((c >> 8) & 255u), float(c & 255u)) / 255.0;
  o.kind = inst.kind;
  return o;
}

"
               (shader-math:shader-math-source :unroll "[unroll] ")
               "

float4 rect_fragment(VertexOut i) : SV_Target {
  float4 col = i.color;
  float coverage;
  if (i.kind == 0u) {
    float2 q = abs(i.local) - i.half_size;
    coverage = clamp(0.5 - max(q.x, q.y) * i.scale, 0.0, 1.0);
  } else if (i.kind == 2u || i.kind == 5u || i.kind == 6u) {
    coverage = atlas.SampleLevel(nearest, i.uv, 0.0);
  } else if (i.kind == 8u || i.kind == 9u) {
    float2 uv = clamp(i.uv, i.uv_box.xy, i.uv_box.zw);
    float4 texel = images.SampleLevel(smooth, uv, 0.0);
    if (i.kind == 8u) return texel * i.color.a;
    coverage = texel.a;
  } else if (i.kind == 7u && i.extra * i.scale >= 1.0) {
    coverage = clamp(shadow_coverage(i.local, i.half_size, i.extra * 0.5, i.radius), 0.0, 1.0);
  } else {
    float2 q = abs(i.local) - (i.half_size - i.radius);
    float d = length(max(q, 0.0)) + min(max(q.x, q.y), 0.0) - i.radius;
    if (i.kind > 16u) {
      float w = float(i.kind - 16u) * 0.25;
      d = abs(d + w * 0.5) - w * 0.5;
    }
    coverage = clamp(0.5 - d * i.scale, 0.0, 1.0);
    if (i.kind > 16u && i.extra > 0.0) {
      uint packed = uint(i.extra + 0.5);
      float dash = float(packed & 4095u) * 0.25;
      float gap = float(packed >> 12u) * 0.25;
      float period = dash + gap;
      float m = fmod(edge_position(i.local, i.half_size, i.radius), period);
      float inside = max(min(m, dash - m), m - period);
      coverage *= clamp(0.5 + inside * i.scale, 0.0, 1.0);
    } else if (i.kind == 10u) {
      float t = clamp((i.local.y + i.half_size.y) / max(i.half_size.y * 2.0, 0.0001), 0.0, 1.0);
      col = lerp(col, unpack_extra_color(i.extra), t);
    } else if (i.kind == 11u) {
      float py = max(i.local.y + i.half_size.y, 0.0);
      float m = fmod(py, 2.0);
      float inside = max(min(m, 1.0 - m), m - 2.0);
      float stripe = clamp(0.5 + inside * i.scale, 0.0, 1.0);
      col = lerp(col, unpack_extra_color(i.extra), stripe);
    } else if (i.kind == 12u) {
      float diag = max(i.local.x + i.half_size.x + i.local.y + i.half_size.y, 0.0);
      float wave = 0.5 + 0.5 * cos(diag * 0.45);
      col = lerp(col, unpack_extra_color(i.extra), wave);
    } else if (i.kind == 13u) {
      float px = floor(max(i.local.x + i.half_size.x, 0.0));
      float py = floor(max(i.local.y + i.half_size.y, 0.0));
      float chk = fmod(px + py, 2.0);
      col = lerp(col, unpack_extra_color(i.extra), chk);
    } else if (i.kind == 14u) {
      float px = floor(max(i.local.x + i.half_size.x, 0.0));
      float py = floor(max(i.local.y + i.half_size.y, 0.0));
      float dot = (fmod(px, 4.0) < 0.5 && fmod(py, 4.0) < 0.5) ? 1.0 : 0.0;
      col = lerp(col, unpack_extra_color(i.extra), dot);
    } else if (i.kind == 16u) {
      float2 size;
      backdrop.GetDimensions(size.x, size.y);
      float2 at = i.position.xy / size;
      float sigma = max(i.extra * 0.5 * i.scale, 1.0);
      float lod = log2(sigma);
      float3 sum = float3(0.0, 0.0, 0.0);
      float total = 0.0;
      [unroll] for (int x = -2; x <= 2; x++) {
        [unroll] for (int y = -2; y <= 2; y++) {
          float weight = exp(-0.5 * float(x * x + y * y));
          sum += weight * backdrop.SampleLevel(smooth, at + float2(x, y) * sigma / size, lod).rgb;
          total += weight;
        }
      }
      col = float4(lerp(sum / total, col.rgb, col.a), 1.0);
    } else if (i.kind == 15u) {
      float px = floor(max(i.local.x + i.half_size.x, 0.0));
      float py = floor(max(i.local.y + i.half_size.y, 0.0));
      float grid = (fmod(px, 8.0) < 0.5 || fmod(py, 8.0) < 0.5) ? 1.0 : 0.0;
      col = lerp(col, unpack_extra_color(i.extra), grid);
    }
  }
  float alpha = col.a * coverage;
  return float4(col.rgb * alpha, alpha);
}
")
  "The HLSL source of the rectangle, glyph and image pipeline.")

;;; --- the methods used (d3d11.h, d3dcommon.h) ---

(defconstant +device-create-input-layout+ 11)
(defconstant +device-create-vertex-shader+ 12)
(defconstant +device-create-pixel-shader+ 15)
(defconstant +device-create-blend-state+ 20)
(defconstant +device-create-rasterizer-state+ 22)
(defconstant +device-create-sampler-state+ 23)
(defconstant +blob-get-buffer-pointer+ 3)
(defconstant +blob-get-buffer-size+ 4)

(defconstant +compile-enable-strictness+ #x800)
(defconstant +compile-optimization-level-3+ #x8000)
(defconstant +format-r32-float+ #x29)
(defconstant +format-r32-uint+ #x2a)
(defconstant +input-per-instance-data+ 1)
(defconstant +blend-one+ 2)
(defconstant +blend-inv-src-alpha+ 6)
(defconstant +blend-op-add+ 1)
(defconstant +color-write-enable-all+ #xF)
(defconstant +fill-solid+ 3)
(defconstant +cull-none+ 1)
(defconstant +filter-min-mag-mip-point+ 0)
(defconstant +filter-min-mag-mip-linear+ #x15)
(defconstant +texture-address-clamp+ 3)
(defconstant +comparison-never+ 1)

(cffi:define-foreign-library d3dcompiler (:windows "d3dcompiler_47.dll"))
(cffi:use-foreign-library d3dcompiler)

(cffi:defcstruct input-element-desc
  (semantic-name :pointer)
  (semantic-index :uint32)
  (format :uint32)
  (input-slot :uint32)
  (aligned-byte-offset :uint32)
  (input-slot-class :uint32)
  (instance-data-step-rate :uint32))

(cffi:defcstruct render-target-blend-desc
  (blend-enable :int32)
  (src-blend :uint32)
  (dest-blend :uint32)
  (blend-op :uint32)
  (src-blend-alpha :uint32)
  (dest-blend-alpha :uint32)
  (blend-op-alpha :uint32)
  (render-target-write-mask :uint8))

(cffi:defcstruct blend-desc
  (alpha-to-coverage-enable :int32)
  (independent-blend-enable :int32)
  (render-target (:struct render-target-blend-desc) :count 8))

(cffi:defcstruct rasterizer-desc
  (fill-mode :uint32)
  (cull-mode :uint32)
  (front-counter-clockwise :int32)
  (depth-bias :int32)
  (depth-bias-clamp :float)
  (slope-scaled-depth-bias :float)
  (depth-clip-enable :int32)
  (scissor-enable :int32)
  (multisample-enable :int32)
  (antialiased-line-enable :int32))

(cffi:defcstruct sampler-desc
  (filter :uint32)
  (address-u :uint32)
  (address-v :uint32)
  (address-w :uint32)
  (mip-lod-bias :float)
  (max-anisotropy :uint32)
  (comparison-func :uint32)
  (border-color :float :count 4)
  (min-lod :float)
  (max-lod :float))

(defstruct (pipeline (:constructor %make-pipeline))
  (vertex-shader nil :read-only t)
  (pixel-shader nil :read-only t)
  (input-layout nil :read-only t)
  (blend-state nil :read-only t)
  (rasterizer-state nil :read-only t)
  (nearest-sampler nil :read-only t)
  (smooth-sampler nil :read-only t)
  (shader-compile-ns 0 :read-only t)
  (states-ns 0 :read-only t))

(defun compile-shader (entry target)
  "The bytecode of the function ENTRY of the shader source, compiled for TARGET (vs_4_0, ps_4_0), as
a blob that the caller releases; an error with the compiler's messages if it does not compile."
  (cffi:with-foreign-string ((source length) +shader-source+ :encoding :utf-8 :null-terminated-p nil)
    (com:with-out-pointer (code)
      (com:with-out-pointer (errors)
        (let ((hresult (cffi:foreign-funcall "D3DCompile"
                                             :pointer source :size length :string "rect-pipeline.hlsl"
                                             :pointer (cffi:null-pointer) :pointer (cffi:null-pointer)
                                             :string entry :string target
                                             :uint32 (logior +compile-enable-strictness+
                                                             +compile-optimization-level-3+)
                                             :uint32 0 :pointer code :pointer errors
                                             :int32))
              (messages (cffi:mem-ref errors :pointer)))
          (unwind-protect
               (when (minusp hresult)
                 (error "The shader ~a did not compile (HRESULT #x~8,'0x)~@[:~%~a~]" entry
                        (ldb (byte 32 0) hresult)
                        (unless (cffi:null-pointer-p messages)
                          (cffi:foreign-string-to-lisp
                           (com:com-call messages +blob-get-buffer-pointer+ :pointer)))))
            (com:release messages))
          (cffi:mem-ref code :pointer))))))

(defmacro with-blob-bytes ((pointer size blob) &body body)
  `(let ((,pointer (com:com-call ,blob +blob-get-buffer-pointer+ :pointer))
         (,size (com:com-call ,blob +blob-get-buffer-size+ :size)))
     ,@body))

(defun create (device index what &rest arguments)
  "Call the device's creating method in slot INDEX with ARGUMENTS (pointers) and an out pointer, and
return what it made."
  (com:with-out-pointer (out)
    (com:check-hresult
     (ecase (length arguments)
       (1 (com:com-call (device:device-object device) index :int32 :pointer (first arguments) :pointer out)))
     what)
    (cffi:mem-ref out :pointer)))

(defun make-shader (device blob index what)
  (with-blob-bytes (bytes size blob)
    (com:with-out-pointer (out)
      (com:check-hresult (com:com-call (device:device-object device) index :int32
                                       :pointer bytes :size size :pointer (cffi:null-pointer) :pointer out)
                         what)
      (cffi:mem-ref out :pointer))))

(defun make-input-layout (device vertex-blob)
  "The layout of an instance, as src/render/instances.lisp writes it, one element a field, each read
once an instance."
  (let ((elements `(("RECT" ,device:+format-r32g32b32a32-float+ 0) ("PARAMETER" ,+format-r32-float+ 16)
                    ("COLOR" ,+format-r32-uint+ 20) ("KIND" ,+format-r32-uint+ 24)
                    ("EXTRA" ,+format-r32-float+ 28))))
    (cffi:with-foreign-object (descs '(:struct input-element-desc) (length elements))
      (let ((names (mapcar (lambda (element) (cffi:foreign-string-alloc (first element))) elements)))
        (unwind-protect
             (progn
               (loop :for (nil format offset) :in elements
                     :for name :in names
                     :for i :from 0
                     :do (let ((desc (cffi:mem-aptr descs '(:struct input-element-desc) i)))
                           (setf (cffi:foreign-slot-value desc '(:struct input-element-desc) 'semantic-name) name
                                 (cffi:foreign-slot-value desc '(:struct input-element-desc) 'semantic-index) 0
                                 (cffi:foreign-slot-value desc '(:struct input-element-desc) 'format) format
                                 (cffi:foreign-slot-value desc '(:struct input-element-desc) 'input-slot) 0
                                 (cffi:foreign-slot-value desc '(:struct input-element-desc) 'aligned-byte-offset)
                                 offset
                                 (cffi:foreign-slot-value desc '(:struct input-element-desc) 'input-slot-class)
                                 +input-per-instance-data+
                                 (cffi:foreign-slot-value desc '(:struct input-element-desc) 'instance-data-step-rate)
                                 1)))
               (with-blob-bytes (bytes size vertex-blob)
                 (com:with-out-pointer (out)
                   (com:check-hresult (com:com-call (device:device-object device) +device-create-input-layout+
                                                    :int32 :pointer descs :uint32 (length elements)
                                                    :pointer bytes :size size :pointer out)
                                      "ID3D11Device::CreateInputLayout")
                   (cffi:mem-ref out :pointer))))
          (mapc #'cffi:foreign-string-free names))))))

(defun make-blend-state (device)
  "Source over, for colours premultiplied by alpha: the destination is kept as far as the source is
transparent."
  (cffi:with-foreign-object (desc '(:struct blend-desc))
    (dotimes (i (cffi:foreign-type-size '(:struct blend-desc)))
      (setf (cffi:mem-aref desc :uint8 i) 0))
    (let ((target (cffi:foreign-slot-pointer desc '(:struct blend-desc) 'render-target)))
      (flet ((field (name value)
               (setf (cffi:foreign-slot-value target '(:struct render-target-blend-desc) name) value)))
        (field 'blend-enable 1)
        (field 'src-blend +blend-one+)
        (field 'dest-blend +blend-inv-src-alpha+)
        (field 'blend-op +blend-op-add+)
        (field 'src-blend-alpha +blend-one+)
        (field 'dest-blend-alpha +blend-inv-src-alpha+)
        (field 'blend-op-alpha +blend-op-add+)
        (field 'render-target-write-mask +color-write-enable-all+)))
    (create device +device-create-blend-state+ "ID3D11Device::CreateBlendState" desc)))

(defun make-rasterizer-state (device)
  "Triangles filled, both faces, clipped to the scissor rectangle, which is the whole target when
nothing clips."
  (cffi:with-foreign-object (desc '(:struct rasterizer-desc))
    (flet ((field (name value) (setf (cffi:foreign-slot-value desc '(:struct rasterizer-desc) name) value)))
      (field 'fill-mode +fill-solid+)
      (field 'cull-mode +cull-none+)
      (field 'front-counter-clockwise 0)
      (field 'depth-bias 0)
      (field 'depth-bias-clamp 0f0)
      (field 'slope-scaled-depth-bias 0f0)
      (field 'depth-clip-enable 1)
      (field 'scissor-enable 1)
      (field 'multisample-enable 0)
      (field 'antialiased-line-enable 0))
    (create device +device-create-rasterizer-state+ "ID3D11Device::CreateRasterizerState" desc)))

(defun make-sampler (device filter)
  (cffi:with-foreign-object (desc '(:struct sampler-desc))
    (flet ((field (name value) (setf (cffi:foreign-slot-value desc '(:struct sampler-desc) name) value)))
      (field 'filter filter)
      (field 'address-u +texture-address-clamp+)
      (field 'address-v +texture-address-clamp+)
      (field 'address-w +texture-address-clamp+)
      (field 'mip-lod-bias 0f0)
      (field 'max-anisotropy 1)
      (field 'comparison-func +comparison-never+)
      (field 'min-lod 0f0)
      ;; D3D11_FLOAT32_MAX: a backdrop blur reads the smaller copies of the frame.
      (field 'max-lod 3.402823466f38))
    (let ((border (cffi:foreign-slot-pointer desc '(:struct sampler-desc) 'border-color)))
      (dotimes (i 4) (setf (cffi:mem-aref border :float i) 0f0)))
    (create device +device-create-sampler-state+ "ID3D11Device::CreateSamplerState" desc)))

(defun make-pipeline (device)
  "Compile the shaders and make the states the renderer draws with on DEVICE."
  (let* ((start (clock:now-ns))
         (vertex-blob (compile-shader "rect_vertex" "vs_4_0"))
         (pixel-blob (compile-shader "rect_fragment" "ps_4_0"))
         (compiled (clock:now-ns)))
    (unwind-protect
         (let ((vertex (make-shader device vertex-blob +device-create-vertex-shader+
                                    "ID3D11Device::CreateVertexShader"))
               (pixel (make-shader device pixel-blob +device-create-pixel-shader+
                                   "ID3D11Device::CreatePixelShader"))
               (layout (make-input-layout device vertex-blob))
               (blend (make-blend-state device))
               (rasterizer (make-rasterizer-state device))
               (nearest (make-sampler device +filter-min-mag-mip-point+))
               (smooth (make-sampler device +filter-min-mag-mip-linear+)))
           (%make-pipeline :vertex-shader vertex :pixel-shader pixel :input-layout layout
                           :blend-state blend :rasterizer-state rasterizer
                           :nearest-sampler nearest :smooth-sampler smooth
                           :shader-compile-ns (- compiled start)
                           :states-ns (- (clock:now-ns) compiled)))
      (com:release vertex-blob)
      (com:release pixel-blob))))

(defun release-pipeline (pipeline)
  (mapc #'com:release (list (pipeline-vertex-shader pipeline) (pipeline-pixel-shader pipeline)
                            (pipeline-input-layout pipeline) (pipeline-blend-state pipeline)
                            (pipeline-rasterizer-state pipeline) (pipeline-nearest-sampler pipeline)
                            (pipeline-smooth-sampler pipeline)))
  nil)
