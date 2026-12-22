(defpackage #:almighty-bolt/render/shader-math
  (:use #:cl)
  (:export #:shader-math-source))

(in-package #:almighty-bolt/render/shader-math)

;;; Shared analytical shadow blur and rounded-box perimeter math compiled into both the Metal (MSL)
;;; and Direct3D 11 (HLSL) rect pipelines so both backends draw identical pixels.

(defun shader-math-source (&key (qualifier "") (unroll ""))
  "Return the shared MSL/HLSL math helper source (gaussian, erf2, shadow_across, shadow_coverage,
edge_position). QUALIFIER is prepended to function signatures (e.g. \"static \" for MSL) and UNROLL
is prepended to the 4-step shadow loop (e.g. \"[unroll] \" for HLSL)."
  (format nil
          "// A Gaussian blur of a rounded box, after Evan Wallace: exact across x by the error function, and
// summed in four steps down y over the three standard deviations either way.
~afloat gaussian(float x, float sigma) {
  return exp(-(x * x) / (2.0 * sigma * sigma)) / (2.5066282746 * sigma);
}

~afloat2 erf2(float2 x) {
  float2 s = sign(x), a = abs(x);
  x = 1.0 + (0.278393 + (0.230389 + 0.078108 * (a * a)) * a) * a;
  x *= x;
  return s - s / (x * x);
}

~afloat shadow_across(float x, float y, float sigma, float corner, float2 half_size) {
  float delta = min(half_size.y - corner - abs(y), 0.0);
  float curved = half_size.x - corner + sqrt(max(0.0, corner * corner - delta * delta));
  float2 integral = 0.5 + 0.5 * erf2((x + float2(-curved, curved)) * (0.7071067812 / sigma));
  return integral.y - integral.x;
}

~afloat shadow_coverage(float2 p, float2 half_size, float sigma, float corner) {
  float low = p.y - half_size.y;
  float high = p.y + half_size.y;
  float start = clamp(-3.0 * sigma, low, high);
  float end = clamp(3.0 * sigma, low, high);
  float step = (end - start) / 4.0;
  float y = start + step * 0.5;
  float value = 0.0;
  ~afor (int i = 0; i < 4; i++) {
    value += shadow_across(p.x, p.y - y, sigma, corner, half_size) * gaussian(y, sigma) * step;
    y += step;
  }
  return value;
}

// How far round the edge of a rounded box, of HALF_SIZE and corners of RADIUS about the origin, the
// place nearest P is: clockwise from the left end of the top side, along the sides and the arcs.
~afloat edge_position(float2 p, float2 half_size, float radius) {
  float cx = half_size.x - radius, cy = half_size.y - radius;
  float arc = 1.5707963268 * radius;
  float2 a = abs(p);
  bool side;      // on a straight side rather than a corner
  bool across;    // the top or the bottom side, rather than the left or the right
  if (a.x <= cx && a.y <= cy) {
    side = true;
    across = (half_size.y - a.y) <= (half_size.x - a.x);
  } else if (a.x <= cx) {
    side = true; across = true;
  } else if (a.y <= cy) {
    side = true; across = false;
  } else {
    side = false; across = false;
  }
  if (side) {
    if (across && p.y < 0.0) return p.x + cx;
    if (!across && p.x > 0.0) return 2.0 * cx + arc + (p.y + cy);
    if (across) return 2.0 * cx + 2.0 * arc + 2.0 * cy + (cx - p.x);
    return 4.0 * cx + 3.0 * arc + 2.0 * cy + (cy - p.y);
  }
  float2 v = p - float2(p.x > 0.0 ? cx : -cx, p.y > 0.0 ? cy : -cy);
  if (p.x > 0.0 && p.y < 0.0) return 2.0 * cx + radius * atan2(v.x, -v.y);
  if (p.x > 0.0) return 2.0 * cx + arc + 2.0 * cy + radius * atan2(v.y, v.x);
  if (p.y > 0.0) return 4.0 * cx + 2.0 * arc + 2.0 * cy + radius * atan2(-v.x, v.y);
  return 4.0 * cx + 3.0 * arc + 4.0 * cy + radius * atan2(-v.y, -v.x);
}

// Unpack a secondary RGBA colour stored as a 24-bit integer (6 bits per channel) in extra.
~afloat4 unpack_extra_color(float extra) {
  uint packed = uint(extra);
  return float4(float((packed >> 18u) & 63u),
                float((packed >> 12u) & 63u),
                float((packed >> 6u) & 63u),
                float(packed & 63u)) / 63.0;
}"
          qualifier qualifier qualifier qualifier unroll qualifier qualifier))
