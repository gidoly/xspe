# SPDX-License-Identifier: GPL-3.0-or-later
# dx12gen: Microsoft DirectX-Headers IDLs -> src/isa/dx12/gen/*.lisp.
# Built only with -DXSPE_REGEN=ON, where cmake/deps.cmake fetches directx-headers.
add_executable(dx12gen dx12gen.c)
target_compile_options(dx12gen PRIVATE -Wall -Wextra -Werror)

file(READ ${PROJECT_SOURCE_DIR}/cpmfile.json xspe_cpm_json)
string(JSON XSPE_DIRECTX_HEADERS_VERSION GET "${xspe_cpm_json}" directx-headers version)
set(XSPE_DX12GEN_ARGS -v ${XSPE_DIRECTX_HEADERS_VERSION} CACHE INTERNAL "")

add_custom_target(dx12_gen
    COMMAND dx12gen ${XSPE_DX12GEN_ARGS} -o ${PROJECT_SOURCE_DIR}/src/isa/dx12/gen ${XSPE_DX12_HEADERS_DIR}
    COMMENT "Regenerating src/isa/dx12/gen from DirectX-Headers ${XSPE_DIRECTX_HEADERS_VERSION}")
