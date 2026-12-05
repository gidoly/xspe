#version 450
// SPDX-License-Identifier: GPL-3.0-or-later
// A grid of triangles: each cell has one triangle over its lower-left half.
layout(push_constant) uniform PC { uint per_row; float cell; float z; float pad; } pc;
void main() {
  uint t = uint(gl_VertexIndex) / 3u, v = uint(gl_VertexIndex) % 3u;
  vec2 cellpos = vec2(float(t % pc.per_row), float(t / pc.per_row));
  vec2 o = vec2(v == 1u ? 1.0 : 0.0, v == 2u ? 1.0 : 0.0);
  gl_Position = vec4((cellpos + o) * pc.cell - 1.0, pc.z, 1.0);
}
