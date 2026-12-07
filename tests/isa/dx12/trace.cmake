# Lower the DX12 emitter via ctil --emit, compile C99 with dx12trace resolute, and compare trace output.
# SPDX-License-Identifier: GPL-3.0-or-later

file(MAKE_DIRECTORY "${OUT}")
include(${CMAKE_CURRENT_LIST_DIR}/../../goldcmp.cmake)

set(ctil_prefix)
set(cc_prefix)
if(PREFIX)
    set(ctil_prefix --prefix ${PREFIX})
    set(cc_prefix -DCTIL_PREFIX=${PREFIX})
endif()

if(WIN32)
    set(rt_os win32)
    set(rt_srcs ${RT}/win32/win32.c)
    set(rt_inc -I${RT}/common -I${RT}/win32 -I${RT}/unix -I${OUT})
    set(rt_libs)
else()
    set(rt_os unix)
    set(rt_srcs ${RT}/unix/unix.c)
    set(rt_inc -I${RT}/common -I${RT}/unix -I${OUT})
    set(rt_libs -lm -pthread)
endif()

execute_process(COMMAND ${CTIL} --eval ${LISP} ${TRACEH}
    OUTPUT_FILE ${OUT}/dx12trace.h ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil (traceh) failed (${rc}): ${err}")
endif()

execute_process(COMMAND ${CTIL} --eval ${LISP} ${TRACEC}
    OUTPUT_FILE ${OUT}/trace.c ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil (tracec) failed (${rc}): ${err}")
endif()

execute_process(COMMAND ${CTIL} --emit ${OUT}/emit.c -R ${rt_os},dx12trace ${ctil_prefix} ${LISP} ${EMIT}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed (${rc}): ${err}")
endif()

set(trace_exe ${OUT}/emit${CMAKE_EXECUTABLE_SUFFIX})
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
        -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter
        -Wno-unused-function -Wno-unused-but-set-variable
        ${cc_prefix} ${rt_inc}
        ${OUT}/emit.c ${OUT}/trace.c ${rt_srcs} ${rt_libs} -o ${trace_exe}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "C compiler failed (${rc}): ${err}")
endif()

execute_process(COMMAND ${trace_exe} OUTPUT_VARIABLE c_out ERROR_VARIABLE c_err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "dx12_trace executable failed (${rc}): ${c_out}${c_err}")
endif()

golden_check("${c_out}${c_err}" "${EXPECTED}")
