# SPDX-License-Identifier: GPL-3.0-or-later
# Compiles dx12.c and dxbc_md5_test.c as pure C99 (-Wall -Wextra -Werror),
# compiles a minimal SM6.0 DXIL container with dxc when available, and verifies
# byte-for-byte DXBC MD5 parity against dxil.dll IDxcValidator::Validate across
# all mod-64 boundaries (plus d3dcompiler_47.dll SM5.0 parity).
cmake_minimum_required(VERSION 3.28)
include(${CMAKE_CURRENT_LIST_DIR}/../../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})

if(NOT DXC)
    file(GLOB _winkit_bins "C:/Program Files (x86)/Windows Kits/10/bin/*/x64")
    list(SORT _winkit_bins ORDER DESCENDING)
    find_program(DXC dxc HINTS "$ENV{VULKAN_SDK}/Bin" ${_winkit_bins})
endif()

set(_base_dxil "")
if(DXC)
    file(WRITE ${OUT}/base.hlsl
        "float4 main() : SV_Position { return float4(0.0, 0.0, 0.0, 1.0); }\n")
    execute_process(COMMAND ${DXC} -T vs_6_0 -E main -Vd -validator-version 1.6 -Fo ${OUT}/base.dxil ${OUT}/base.hlsl
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "dxc compile failed (${rc}): ${out}\n${err}")
    endif()
    set(_base_dxil "${OUT}/base.dxil")
else()
    message(STATUS "dx12_dxbc_md5: dxc not found, running d3dcompiler_47.dll parity only")
endif()

if(NOT DXIL_DLL)
    file(GLOB _dxil_dlls "C:/Program Files (x86)/Windows Kits/10/bin/*/x64/dxil.dll")
    list(SORT _dxil_dlls ORDER DESCENDING)
    if(_dxil_dlls)
        list(GET _dxil_dlls 0 DXIL_DLL)
    endif()
endif()

execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror ${cc_prefix}
        -c ${RT}/dx12/dx12.c -I${RT}/common -I${RT}/dx12 -o ${OUT}/dx12.o
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "dx12.c C99 compile failed: ${err}")
endif()

execute_process(COMMAND ${CC} -std=c99 -O2 -ffp-contract=off -Wall -Wextra -Werror ${cc_prefix}
        ${T}/dxbc_md5_test.c ${OUT}/dx12.o
        -I${RT}/common -I${RT}/dx12
        -ld3d12 -ldxgi -ldxguid
        -o ${OUT}/dxbc_md5_test.exe
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "dxbc_md5_test link failed: ${err}")
endif()

execute_process(COMMAND ${OUT}/dxbc_md5_test.exe "${_base_dxil}" "${DXIL_DLL}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("${out}${err}")
if(NOT rc EQUAL 0 OR NOT out MATCHES "dx12_dxbc_md5 ok")
    message(FATAL_ERROR "dxbc_md5_test failed (${rc}): ${out}\n${err}")
endif()
