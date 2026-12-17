// SPDX-License-Identifier: GPL-3.0-or-later
// Copyright 2026 the ScarletNX contributors
// The surfaces of tests/present/mxdetile.lisp through ScarletNX's block linear shader ([SCARLETNX]
// src/nx/gpu/texture/blocklinear.glsl, run on the CPU through its tests/glsl/glsl.hpp), for the test
// maxwell_detile_scarletnx: each surface deswizzled whole, the first row-bytes of each row digested (FNV-1a) as
// mxdetile.lisp digests the rows xspe's detile shader made. dtref.cmake compares the lines with the golden file's.
#include <cstdint>
#include <cstdio>
#include <vector>
#include "glsl.hpp"

namespace blocklinear_shader {
using namespace glsl;
struct Mover : Invocation {
    uint runs, rows, lin_runs, y0, gob_y0, z0, bh, hmask, bd, dmask, bsh, block_row, slab, bl_bias, lin_bias, to_bl;
    uvec4 tail_mask;
    uint native;
    const uvec4* src;
    uvec4* dst;
#include "nx/gpu/texture/blocklinear.glsl"
};
} // namespace blocklinear_shader
using blocklinear_shader::Mover;

// mxdetile.lisp's SRC-BYTE
static uint32_t src_byte(uint32_t o) { return (uint32_t)((uint32_t)((o + 1) * 2654435761u) >> 13) & 255; }

static void one(const char* label, uint32_t w, uint32_t h, uint32_t d, uint32_t tb, uint32_t bh, uint32_t bd) {
    uint32_t row_bytes = w * tb, runs = (row_bytes + 15) / 16;
    uint64_t block_row = (uint64_t)((row_bytes + 63) >> 6) << (9 + bh + bd);
    uint64_t slab = (((((uint64_t)h + 7) >> 3) + (1u << bh) - 1) >> bh) * block_row;
    uint64_t size = ((d + (1u << bd) - 1) >> bd) * slab;
    std::vector<glsl::uvec4> bl(size / 16), lin((size_t)runs * h * d);
    uint8_t* b = (uint8_t*)bl.data();
    for (uint64_t o = 0; o < size; o++) b[o] = (uint8_t)src_byte((uint32_t)o);
    glsl::dispatch<Mover>(glsl::uvec3((runs + 7) / 8, (h + 7) >> 3, d), glsl::uvec3(32, 2, 1), [&](Mover& m) {
        m.runs = runs, m.rows = h, m.lin_runs = runs, m.y0 = 0, m.gob_y0 = 0, m.z0 = 0, m.bh = bh;
        m.hmask = (1u << bh) - 1, m.bd = bd, m.dmask = (1u << bd) - 1, m.bsh = 5 + bh + bd;
        m.block_row = (uint32_t)(block_row / 16), m.slab = (uint32_t)(slab / 16), m.to_bl = 0, m.native = 0;
        m.bl_bias = 0, m.lin_bias = 0, m.src = bl.data(), m.dst = lin.data();
        for (uint32_t c = 0; c < 4; c++) {
            uint32_t tail = row_bytes % 16;
            uint32_t bytes = !tail ? 4 : tail > 4 * c ? tail - 4 * c : 0;
            m.tail_mask[c] = bytes >= 4 ? ~0u : (1u << (bytes * 8)) - 1;
        }
    });
    const uint8_t* l = (const uint8_t*)lin.data();
    uint32_t digest = 0x811C9DC5u;
    for (uint32_t z = 0; z < d; z++)
        for (uint32_t y = 0; y < h; y++)
            for (uint32_t x = 0; x < row_bytes; x++)
                digest = (digest ^ l[((uint64_t)z * h + y) * runs * 16 + x]) * 0x01000193u;
    std::printf("%s bytes %u digest %08X\n", label, row_bytes * h * d, digest);
}

int main() {
    one("case A", 64, 40, 1, 4, 2, 0);
    one("case B", 50, 20, 3, 1, 1, 1);
    return 0;
}
