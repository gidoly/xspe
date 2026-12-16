# SPDX-License-Identifier: GPL-3.0-or-later
# dx12present.cmake - compile and run tests/hostisa/dx12present.c in dynamic, baked-floor, and win_gdi modes.
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})

set(common_defs -DCTIL_PREFIX=t "-DCTIL_ENV_PREFIX=\"KIT_\"" -DCTIL_WIN_N=1 -DCTIL_WINDOW_WIN
    -DCTIL_WINDOW_NO_VULKAN -DCTIL_WAIT_NATIVE "-DCTIL_HOSTISA_TABLE=\"framekit.h\"")
set(common_incs -I${CMAKE_CURRENT_LIST_DIR} -I${RT}/common -I${RT}/win32 -I${RT}/dx12 -I${RT}/window)
set(common_srcs ${T}/dx12present.c ${RT}/window/window.c ${RT}/window/winwin.c ${RT}/dx12/dx12.c ${RT}/dx12/present.c)
set(common_libs -ld3d12 -ldxgi -ldxguid -luser32 -lgdi32)

foreach(variant dynamic baked_floor win_gdi)
    set(vdefs ${common_defs} "-DTEST_VARIANT=\"${variant}\"")
    if(variant STREQUAL "dynamic")
        list(APPEND vdefs -DCTIL_WINDOW_WIN_RAW "-DCTIL_WINDOW_HOST=\"win_raw\"")
    elseif(variant STREQUAL "baked_floor")
        list(APPEND vdefs -DCTIL_WINDOW_WIN_RAW "-DCTIL_WINDOW_HOST=\"win_raw\"" -DTEST_BAKED_FLOOR
            -DHOSTISA_DX12_PRESENT=2 -DHOSTISA_DX12_TEARING=2 -DHOSTISA_DX12_ANCHOR=3 -DHOSTISA_DX12_WAIT=2)
    else()
        list(APPEND vdefs -DCTIL_WINDOW_GDI "-DCTIL_WINDOW_HOST=\"win_gdi\"")
    endif()
    set(exe ${OUT}/dx12present_${variant}.exe)
    execute_process(COMMAND ${CC} -std=c99 -O2 -Wall -Wextra -Werror ${vdefs} ${common_incs}
            ${common_srcs} ${common_libs} -o ${exe}
        ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "dx12present (${variant}) build failed: ${err}")
    endif()
    execute_process(COMMAND ${CMAKE_COMMAND} -E env KIT_DX12_DEBUG=1 ${exe}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    message("${out}${err}")
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "dx12present (${variant}) failed (${rc})")
    endif()
endforeach()
