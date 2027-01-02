# SPDX-License-Identifier: GPL-3.0-or-later
# Lower Lisp with ctil --emit ... -R win32,dx12, compile as C99 against dx12.c
# and present.c, run live on the RTX 4090 with D3D12 Debug Layer active, and
# compare stdout (plus optional golden file).
# With -DEMIT_ONLY=ON the C is written and nothing more: that needs no Windows, so every machine sees
# what ctil refuses in a program for DX12.
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY "${OUT}")
include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/rsp.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
if(INPUT_RSP)
    set(rsp "${INPUT_RSP}")
    set(rsp_tmp FALSE)
else()
    set(rsp "${OUT}/dx12_gpu.rsp")
    xspe_write_rsp("${rsp}" ${INPUT})
    set(rsp_tmp TRUE)
endif()

execute_process(COMMAND ${CTIL} --emit "${OUT}/dx12_gpu.c" ${ctil_cache_args} -R win32,dx12 ${ctil_prefix} "@${rsp}"
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(rsp_tmp)
    file(REMOVE "${rsp}")
endif()
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed (${rc}): ${err}")
endif()
if(EMIT_ONLY)
    file(REMOVE "${OUT}/dx12_gpu.c")
    return()
endif()

xspe_cc_build("${OUT}/dx12_gpu.exe"
    FLAGS -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror -Wno-unused-variable -Wno-unused-label
        -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable ${cc_prefix}
        -I${RT}/common -I${RT}/win32 -I${RT}/unix -I${RT}/dx12 -I${OUT}
    SOURCES "${OUT}/dx12_gpu.c" "${RT}/win32/win32.c" "${RT}/dx12/dx12.c" "${RT}/dx12/present.c"
    LINK -ld3d12 -ldxgi -ldxguid)

# no shader or pipeline kept by an earlier run: the translator under test makes them
execute_process(COMMAND "${OUT}/dx12_gpu.exe" --dx12-debug 1 --shader-cache off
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
