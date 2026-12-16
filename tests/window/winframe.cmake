# SPDX-License-Identifier: GPL-3.0-or-later
# winframe.cmake - compile and run tests/window/winframe.c on Windows with -std=c99 -Wall -Wextra -Werror
# in win_raw (live DXGI + D3DKMT + mock modes/refusal) or win_gdi (named refusal).
# cmake -DCC=... -DRT=<resolute dir> -DT=<tests/window> -DOUT=dir -DHOST=win_raw|win_gdi -P winframe.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT}/${HOST})
set(defs -DCTIL_PREFIX=t_ "-DCTIL_WINDOW_HOST=\"${HOST}\"" -DCTIL_WIN_N=1 -DCTIL_WINDOW_WIN
    -DCTIL_WINDOW_NO_VULKAN -DKIT_MODEL_WINDOW_DYNAMIC=1)
if(HOST STREQUAL "win_raw")
    list(APPEND defs -DCTIL_WINDOW_WIN_RAW)
elseif(HOST STREQUAL "win_gdi")
    list(APPEND defs -DCTIL_WINDOW_GDI)
else()
    message(FATAL_ERROR "winframe.cmake: HOST=${HOST}: win_raw or win_gdi")
endif()
set(exe ${OUT}/${HOST}/winframe.exe)
execute_process(COMMAND ${CC} -std=c99 -O1 -Wall -Wextra -Werror ${defs} -I${RT}/common -I${RT}/window
        ${T}/winframe.c ${RT}/window/window.c ${RT}/window/winwin.c -luser32 -lgdi32 -o ${exe}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "winframe.c on ${HOST}: ${err}")
endif()
execute_process(COMMAND ${exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
message("${out}${err}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "winframe on ${HOST}: exit ${rc}")
endif()
