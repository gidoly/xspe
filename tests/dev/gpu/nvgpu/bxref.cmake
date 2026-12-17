# SPDX-License-Identifier: GPL-3.0-or-later
# The block linear uploads and copies against ScarletNX's: bxref.c builds in ScarletNX's inline-to-memory engine and
# bl_offset from the checkout's src/nx/gpu/gpu.c, the decode of a copy engine launch from src/nx/gpu/maxwell/dma.c,
# its CPU reference tests/support/dma_ref.c as the renderer's copy, and the cases of blcopy.lisp. Its lines must be
# the lines of GOLDEN (maxwell_blcopy's output) before "kit:".
# cmake "-DCC=compiler;flags" -DSRC=bxref.c -DLISP=blcopy.lisp -DSCARLETNX=<checkout> -DOUT=<dir> -DGOLDEN=...
#   -P bxref.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
# a file's lines from each head to the first line that is "}" alone (a #define or typedef head: its line; a head's
# ";" splits it, so a typedef is named without it)
function(take file out)
    file(READ ${file} src)
    set(part "")
    foreach(head IN LISTS ARGN)
        if(head STREQUAL "")
            continue()
        endif()
        string(FIND "${src}" "${head}" at)
        if(at LESS 0)
            message(FATAL_ERROR "${file} has no ${head}")
        endif()
        string(SUBSTRING "${src}" ${at} -1 fn)
        if(head MATCHES "^(#define|typedef )")
            string(FIND "${fn}" "\n" end)
            math(EXPR end "${end} + 1")
        else()
            string(FIND "${fn}" "\n}\n" end)
            math(EXPR end "${end} + 3")
        endif()
        string(SUBSTRING "${fn}" 0 ${end} fn)
        string(APPEND part "${fn}")
    endforeach()
    file(WRITE ${out} "${part}")
endfunction()
take(${SCARLETNX}/src/nx/gpu/gpu.c ${OUT}/gpu_part.inc
     "static u64 bl_x(u32 x, u32 bh, u32 bd) {"
     "static u64 bl_yz(u32 y, u32 z, u32 wb, u32 h, u32 bh, u32 bd) {"
     "u64 bl_offset(u32 x_bytes, u32 y, u32 z, u32 width_bytes, u32 height, u32 bh_log2, u32 bd_log2) {"
     "#define I2M_MAX "
     "void i2m_launch(GpuChannel* ch, u32* regs, int base) {"
     "static void upload_linear(const GpuI2m* t) {"
     "static void i2m_block_span(const GpuUploadRegs* u, u64* lo, u64* hi) {"
     "static void upload_block_linear(const GpuI2m* t) {"
     "void gpu_i2m_block_now(const GpuI2m* t) {"
     "void i2m_data(GpuChannel* ch, u32 v) {")
take(${SCARLETNX}/src/nx/gpu/maxwell/dma.c ${OUT}/dma_part.inc
     "typedef GpuDmaSide DmaSide"
     "typedef GpuDmaOp DmaOp"
     "static void dma_operand(DmaSide* s, const u32* r, u64 addr, int bl, u32 pitch, u32 params, u32 elem) {"
     "static void dma_remap(const u32* r, DmaOp* o) {"
     "static void dma_kind_sides(DmaOp* o, int say) {"
     "static void dma_decode_launch(const u32* r, u32 v, DmaOp* o, int say) {")
# engines_int.h's GPU_VA_UPPER_MASK and gpu_packed_va, which dma.c reads its addresses with (engines_int.h needs a
# build's generated settings)
file(STRINGS ${SCARLETNX}/src/nx/gpu/maxwell/engines_int.h va REGEX "GPU_VA_UPPER_MASK")
list(JOIN va "\n" va)
file(READ ${OUT}/dma_part.inc part)
file(WRITE ${OUT}/dma_part.inc "${va}\n${part}")
# the cases: from ";;; the cases {" to ";;; }", each (case-of #xADDR WORDS (SUB #xMETHOD V...)...) as ADDR, WORDS,
# then SUB, METHOD, V for each value (METHOD counting up, but LOAD_INLINE_DATA, #x6D), then END
file(READ ${LISP} lisp)
string(FIND "${lisp}" ";;; the cases {" at)
string(FIND "${lisp}" ";;; }" end)
if(at LESS 0 OR end LESS at)
    message(FATAL_ERROR "${LISP} has no cases")
endif()
math(EXPR len "${end} - ${at}")
string(SUBSTRING "${lisp}" ${at} ${len} lisp)
string(REGEX REPLACE ";[^\n]*" "" lisp "${lisp}")
string(REGEX MATCHALL "\\(case-of #x[0-9A-Fa-f]+ [0-9]+|\\([0-9] #x[0-9A-Fa-f]+[^()]*\\)" toks "${lisp}")
set(inc "")
set(first 1)
foreach(t IN LISTS toks)
    if(t MATCHES "^\\(case-of #x([0-9A-Fa-f]+) ([0-9]+)")
        if(NOT first)
            string(APPEND inc "END,\n")
        endif()
        set(first 0)
        string(APPEND inc "0x${CMAKE_MATCH_1}, ${CMAKE_MATCH_2},\n")
        continue()
    endif()
    string(REGEX MATCHALL "#x[0-9A-Fa-f]+|[0-9]+" vs "${t}")
    list(POP_FRONT vs sub m)
    string(REPLACE "#x" "" m "${m}")
    math(EXPR m "0x${m}")
    foreach(v IN LISTS vs)
        string(REPLACE "#x" "0x" v "${v}")
        string(APPEND inc "${sub}, ${m}, ${v},\n")
        if(NOT m EQUAL 109)
            math(EXPR m "${m} + 1")
        endif()
    endforeach()
endforeach()
string(APPEND inc "END,\n")
file(WRITE ${OUT}/cases.inc "${inc}")
execute_process(COMMAND ${CC} -std=c2x -I${SCARLETNX}/src -I${SCARLETNX}/tests -I${OUT} -o ${OUT}/bxref ${SRC}
                        ${SCARLETNX}/tests/support/dma_ref.c RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "bxref.c does not build on ${SCARLETNX}")
endif()
execute_process(COMMAND ${OUT}/bxref OUTPUT_FILE ${OUT}/bxref.out RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "bxref failed")
endif()
# the golden's lines before "kit:"
file(STRINGS ${GOLDEN} lines)
set(want "")
foreach(l IN LISTS lines)
    if(l STREQUAL "kit:")
        break()
    endif()
    string(APPEND want "${l}\n")
endforeach()
file(WRITE ${OUT}/want.out "${want}")
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/bxref.out ${OUT}/want.out RESULT_VARIABLE d)
if(NOT d EQUAL 0)
    message(FATAL_ERROR "ScarletNX's uploads and copies differ: diff ${OUT}/bxref.out ${OUT}/want.out")
endif()
message("PASS: ScarletNX's uploads and copies give the lines of maxwell_blcopy.out before kit:")
