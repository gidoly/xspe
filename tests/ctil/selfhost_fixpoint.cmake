# SPDX-License-Identifier: GPL-3.0-or-later
# Byte-identical self-hosting fixed-point verification (ctil_selfhost_fixpoint):
#   1. ctil_selfhost (stage 1, zero btil) lowers all 12 ctilcore Lisp files -> stage2.c
#   2. CC -std=c99 -Wall -Wextra -Werror -O2 compiles stage2.c + selfhost_cli.c -> ctil_selfhost_stage2
#   3. ctil_selfhost_stage2 lowers all 12 ctilcore Lisp files -> stage3.c
#   4. Assert stage1.c == stage2.c == stage3.c byte-for-byte!
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
string(REPLACE "|" ";" SOURCES "${SOURCES}")

set(stage2_c "${OUT}/ctil_selfhost_stage2.c")
set(stage3_c "${OUT}/ctil_selfhost_stage3.c")
set(stage2_exe "${OUT}/ctil_selfhost_stage2${CMAKE_EXECUTABLE_SUFFIX}")

execute_process(COMMAND "${SELFHOST}" --prelude "${PRELUDE}" --clsyms "${CLSYMS}" --core-stub
        --emit-engine "${stage2_c}" ${SOURCES}
    OUTPUT_VARIABLE s2o ERROR_VARIABLE s2e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil_selfhost_fixpoint: stage1->stage2 failed (${rc}):\n${s2o}\n${s2e}")
endif()

set(link_flags)
if(MSVC)
    set(cc_flags /W4 /O2 /Fe:${stage2_exe})
    list(APPEND link_flags /link /STACK:8388608)
else()
    set(cc_flags -std=c99 -Wall -Wextra -Werror -O2 -o ${stage2_exe})
    if(WIN32)
        list(APPEND link_flags -Wl,--stack,8388608)
    endif()
endif()
execute_process(COMMAND ${CC} ${cc_flags}
        "-DCTIL_PRELUDE=\"${PRELUDE}\"" "-DCTIL_CLSYMS=\"${CLSYMS}\"" "-DCTIL_CORE_STUB=\"${CORE_STUB}\""
        "${stage2_c}" "${CLI_C}" ${link_flags}
    OUTPUT_VARIABLE co ERROR_VARIABLE ce RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil_selfhost_fixpoint: stage2 compile failed (${rc}):\n${co}\n${ce}")
endif()

execute_process(COMMAND "${stage2_exe}" --prelude "${PRELUDE}" --clsyms "${CLSYMS}" --core-stub
        --emit-engine "${stage3_c}" ${SOURCES}
    OUTPUT_VARIABLE s3o ERROR_VARIABLE s3e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil_selfhost_fixpoint: stage2->stage3 failed (${rc}):\n${s3o}\n${s3e}")
endif()

execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files "${stage2_c}" "${stage3_c}" RESULT_VARIABLE diff23)
if(NOT diff23 EQUAL 0)
    message(FATAL_ERROR "ctil_selfhost_fixpoint: stage2.c and stage3.c differ!")
endif()

execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files "${STAGE1_C}" "${stage2_c}" RESULT_VARIABLE diff12)
if(NOT diff12 EQUAL 0)
    message(FATAL_ERROR "ctil_selfhost_fixpoint: stage1.c and stage2.c differ!")
endif()

message(STATUS "PASS: ctil_selfhost stage1 == stage2 == stage3 byte-identical fixed point")
