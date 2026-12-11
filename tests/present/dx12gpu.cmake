# SPDX-License-Identifier: GPL-3.0-or-later
# Lower Lisp with ctil --emit ... -R win32,dx12, compile as C99 against dx12.c
# and present.c, run live on the RTX 4090 with D3D12 Debug Layer active, and
# compare stdout (plus optional golden file).
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY "${OUT}")
include(${CMAKE_CURRENT_LIST_DIR}/../../cmake/rsp.cmake)
xspe_write_rsp("${OUT}/dx12_gpu.rsp" ${INPUT})

execute_process(COMMAND ${CTIL} --emit "${OUT}/dx12_gpu.c" -R win32,dx12 ${ctil_prefix} "@${OUT}/dx12_gpu.rsp"
    ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE "${OUT}/dx12_gpu.rsp")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed (${rc}): ${err}")
endif()

execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror
        -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable
        ${cc_prefix}
        ${OUT}/dx12_gpu.c ${RT}/win32/win32.c ${RT}/dx12/dx12.c ${RT}/dx12/present.c
        -I${RT}/common -I${RT}/win32 -I${RT}/unix -I${RT}/dx12 -I${OUT}
        -ld3d12 -ldxgi -ldxguid
        -o ${OUT}/dx12_gpu.exe
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "dx12 C99 compile/link failed (${rc}): ${err}")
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
