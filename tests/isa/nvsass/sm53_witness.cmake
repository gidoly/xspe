# SPDX-License-Identifier: GPL-3.0-or-later
# sm53_witness: sm53_witness.c, built with the C compiler, checks the SM53 fields of src/isa/nvsass/gen/sm53-enc.lisp that
# ScarletNX's Sail does not read against Mesa's GM107 emitter and envytools' GM107 disassembler (both MIT, facts
# only; docs/refs.md [MESAGM107] and [ENVYGM107] name the commits read).
# cmake "-DCC=compiler;flags" -DSRC=sm53_witness.c -DENC=enc.lisp -DMESA=<checkout> -DENVY=<checkout> -DOUT=<dir>
#   -P sm53_sm53_witness.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -o ${OUT}/witness ${SRC} RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "sm53_witness.c does not build")
endif()
execute_process(COMMAND ${OUT}/witness ${ENC}
    ${MESA}/src/gallium/drivers/nouveau/codegen/nv50_ir_emit_gm107.cpp ${ENVY}/envydis/gm107.c
    RESULT_VARIABLE rc OUTPUT_VARIABLE out)
message("${out}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the SM53 fields differ from Mesa's or envytools' places")
endif()
