# SPDX-License-Identifier: GPL-3.0-or-later
# Lower tests/isa/spirv/optc.lisp via ctil --emit to C99, compile with -std=c99 -Wall -Wextra -Werror,
# link against the host OS resolute, and verify runtime execution.
include(${CMAKE_CURRENT_LIST_DIR}/../../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
if(WIN32)
    set(plat_res win32)
    set(plat_inc -I${RT}/unix -I${RT}/win32)
    set(plat_src ${RT}/win32/win32.c)
    set(plat_libs -lpthread)
    set(out_bin ${OUT}/optc.exe)
else()
    set(plat_res unix)
    set(plat_inc -I${RT}/unix)
    set(plat_src ${RT}/unix/unix.c ${RT}/unix/media.c)
    set(plat_libs -lm -pthread)
    set(out_bin ${OUT}/optc)
endif()
execute_process(COMMAND ${CTIL} --emit ${OUT}/optc.c -R ${plat_res} ${ctil_prefix} ${INPUT}
    OUTPUT_VARIABLE emit_out ERROR_VARIABLE emit_err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed (${rc}): ${emit_err}${emit_out}")
endif()
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
        -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter -Wno-unused-function
        -Wno-unused-but-set-variable ${cc_prefix}
        -I${RT}/common ${plat_inc} ${OUT}/optc.c ${plat_src}
        ${plat_libs} -o ${out_bin}
    OUTPUT_VARIABLE cc_out ERROR_VARIABLE cc_err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling optc.c failed (${rc}): ${cc_err}${cc_out}")
endif()
execute_process(COMMAND ${out_bin} OUTPUT_VARIABLE run_out ERROR_VARIABLE run_err RESULT_VARIABLE rc)
string(REPLACE "\r\n" "\n" run_out "${run_out}")
if(NOT rc EQUAL 0 OR NOT run_out STREQUAL "spirv_opt_c ok\n")
    message(FATAL_ERROR "optc (${rc}): '${run_out}' '${run_err}'")
endif()
