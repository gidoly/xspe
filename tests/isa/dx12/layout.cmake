# SPDX-License-Identifier: GPL-3.0-or-later
# Lisp layout of every Direct3D 12 struct against cc and real <directx/d3d12.h>.
#   cmake -DCTIL=... -DCC=... -DDXINC=<dir with directx/d3d12.h> -DINPUT="files" -DOUT=dir -P layout.cmake
file(MAKE_DIRECTORY "${OUT}")
execute_process(COMMAND ${CTIL} --eval ${INPUT}
    OUTPUT_FILE "${OUT}/layout.c" ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil failed (${rc}): ${err}")
endif()

set(dx_inc_flags "-I${DXINC}")
if(NOT WIN32 AND EXISTS "${DXINC}/wsl/stubs")
    list(APPEND dx_inc_flags "-I${DXINC}/wsl/stubs")
endif()

execute_process(COMMAND ${CC} -std=c11 -Wall -Wextra -Werror ${dx_inc_flags}
        "${OUT}/layout.c" -o "${OUT}/layout"
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling Direct3D 12 layout checks failed: ${err}")
endif()
execute_process(COMMAND "${OUT}/layout" OUTPUT_VARIABLE out RESULT_VARIABLE rc)
message(STATUS "${out}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "Direct3D 12 Lisp layouts differ from C compiler:\n${out}")
endif()
