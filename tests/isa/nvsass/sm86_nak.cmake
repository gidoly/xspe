# SPDX-License-Identifier: GPL-3.0-or-later
# sm86_enc_nak: nak.c, built with the C compiler, checks the SM86 fields of src/isa/nvsass/gen/sm86-enc.lisp against
# Mesa's NAK SM70 encoder (MIT, facts only; docs/refs.md [NAK] names the commit read).
# cmake "-DCC=compiler;flags" -DSRC=nak.c -DENC=enc.lisp -DMESA=<checkout> -DOUT=<dir> -P nak.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -o ${OUT}/nak ${SRC} RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "nak.c does not build")
endif()
execute_process(COMMAND ${OUT}/nak ${ENC} ${MESA}/src/nouveau/compiler/nak/sm70_encode.rs
    RESULT_VARIABLE rc OUTPUT_VARIABLE out)
message("${out}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the SM86 fields differ from NAK's places")
endif()
