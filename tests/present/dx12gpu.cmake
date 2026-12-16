# SPDX-License-Identifier: GPL-3.0-or-later
# Lower Lisp with ctil --emit ... -R win32,dx12, compile as C99 against dx12.c
# and present.c, run live on the RTX 4090 with D3D12 Debug Layer active, and
# compare stdout (plus optional golden file).
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY "${OUT}")
include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/rsp.cmake)
set(ctil_cache_args)
if(RUN_CACHE AND NOT RUN_CACHE STREQUAL "OFF")
    set(ctil_cache_args --cache ${RUN_CACHE} --cache-max ${RUN_CACHE_MAX})
endif()
xspe_write_rsp("${OUT}/dx12_gpu.rsp" ${INPUT})

execute_process(COMMAND ${CTIL} --emit "${OUT}/dx12_gpu.c" ${ctil_cache_args} -R win32,dx12 ${ctil_prefix} "@${OUT}/dx12_gpu.rsp"
    ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE "${OUT}/dx12_gpu.rsp")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed (${rc}): ${err}")
endif()

set(dx12_flags -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror
    -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable
    ${cc_prefix})
set(dx12_incs -I${RT}/common -I${RT}/win32 -I${RT}/unix -I${RT}/dx12 -I${OUT})
set(dx12_objs)
foreach(src IN ITEMS "${OUT}/dx12_gpu.c" "${RT}/win32/win32.c" "${RT}/dx12/dx12.c" "${RT}/dx12/present.c")
    get_filename_component(dir "${src}" DIRECTORY)
    get_filename_component(dir_name "${dir}" NAME)
    get_filename_component(stem "${src}" NAME_WE)
    set(obj "${OUT}/${dir_name}_${stem}.o")
    execute_process(COMMAND ${CC_LAUNCHER} ${CC} ${dx12_flags} ${dx12_incs} -c "${src}" -o "${obj}"
        ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "dx12 C99 compile failed (${rc}) for ${src}: ${err}")
    endif()
    list(APPEND dx12_objs "${obj}")
endforeach()

execute_process(COMMAND ${CC} ${dx12_objs} -ld3d12 -ldxgi -ldxguid -o "${OUT}/dx12_gpu.exe"
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "dx12 C99 link failed (${rc}): ${err}")
endif()

execute_process(COMMAND ${CMAKE_COMMAND} -E env ${prefix_env}_DX12_DEBUG=1 "${OUT}/dx12_gpu.exe"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "dx12_gpu.exe failed (${rc}): ${out}\n${err}")
endif()
if(out MATCHES "FAIL:")
    message(FATAL_ERROR "dx12_gpu.exe reported failure: ${out}\n${err}")
endif()
if(EXPECTED)
    if(ACCEPT)
        file(WRITE "${EXPECTED}" "${out}")
    else()
        file(READ "${EXPECTED}" exp)
        string(REPLACE "\r\n" "\n" out_n "${out}")
        string(REPLACE "\r\n" "\n" exp_n "${exp}")
        if(NOT out_n STREQUAL exp_n)
            message(FATAL_ERROR "output differs from ${EXPECTED}:\ngot:\n${out_n}\nexpected:\n${exp_n}")
        endif()
    endif()
endif()
message(STATUS "${out}")
