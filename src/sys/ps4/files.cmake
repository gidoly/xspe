# SPDX-License-Identifier: GPL-3.0-or-later
# The PlayStation 4 machine (README.md), after the Orbis family's shared
# area (src/os/orbis): the package, the display, the GPU's submissions.
# The entry (main.lisp) is XSPE_MACHINE_MAIN.
# On non-Vulkan grv GPU hosts (DX12, Metal), load the host-neutral GCN -> core:grv front end
# before gpu.lisp so shaders lower through core:grv into DXIL or AIR without per-host pairs.
if(XSPE_GPU_HAS_DX12 OR XSPE_PRESENT_CLEARS_ONLY)
    foreach(_f ${XSPE_ISEL_GCNGRV})
        if(NOT "${_f}" IN_LIST XSPE_LISP)
            list(APPEND XSPE_LISP ${_f})
        endif()
    endforeach()
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/display.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpucore.lisp)
if(XSPE_GPU_HAS_VK)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/gpu.lisp)
else()
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/presentgen.lisp)
endif()
