#version 450
// SPDX-License-Identifier: GPL-3.0-or-later
// 4 texture samples and 32 dependent FMAs.
layout(set = 0, binding = 2) uniform sampler2D tex;
layout(location = 0) out vec4 o;
void main() {
  vec2 uv = gl_FragCoord.xy / 1024.0;
  vec4 acc = vec4(0.0);
  for (int i = 0; i < 4; i++) acc += texture(tex, uv + vec2(float(i) * 0.013));
  float a = acc.x, b = acc.y;
  for (int i = 0; i < 16; i++) { a = fma(a, b, 0.37); b = fma(b, a, -0.21); }
  o = vec4(a, b, acc.z, 0.5);
}
