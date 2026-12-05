#version 450
// SPDX-License-Identifier: GPL-3.0-or-later
// 16 texture samples and 128 iterations of sin, exp2 and fract.
layout(set = 0, binding = 2) uniform sampler2D tex;
layout(location = 0) out vec4 o;
void main() {
  vec2 uv = gl_FragCoord.xy / 1024.0;
  vec4 acc = vec4(0.0);
  for (int i = 0; i < 16; i++) acc += texture(tex, uv + vec2(float(i) * 0.013, float(i) * 0.007));
  float a = acc.x, b = acc.y;
  for (int i = 0; i < 128; i++) { a = sin(a * 1.3 + b); b = exp2(fract(b * 0.7)) * a; }
  o = vec4(a, b, acc.z, 0.5);
}
