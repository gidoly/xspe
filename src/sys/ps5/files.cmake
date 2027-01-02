# SPDX-License-Identifier: GPL-3.0-or-later
# The PlayStation 5 machine (README.md): what differs from the PS4 on top of
# the shared Orbis loader, CPU, display and kernel (src/os/orbis, before it;
# its parameters are params.lisp, XSPE_ORBIS_PARAMS): the package, the
# display's tiling and formats. The entry (main.lisp) is XSPE_MACHINE_MAIN.
# Ensure the host-neutral RDNA -> core:grv translator (amdgrv.lisp) is loaded on every GPU host
if(NOT "${PROJECT_SOURCE_DIR}/src/isel/amdgrv.lisp" IN_LIST XSPE_LISP)
    if(NOT "${PROJECT_SOURCE_DIR}/src/core/grv.lisp" IN_LIST XSPE_LISP)
        list(APPEND XSPE_LISP ${XSPE_CORE_GRV})
    endif()
    if(NOT "${PROJECT_SOURCE_DIR}/src/isel/grvop.lisp" IN_LIST XSPE_LISP)
        list(APPEND XSPE_LISP ${PROJECT_SOURCE_DIR}/src/isel/grvop.lisp)
    endif()
    if(NOT "${PROJECT_SOURCE_DIR}/src/isel/guest-rdna.lisp" IN_LIST XSPE_LISP)
        list(APPEND XSPE_LISP ${PROJECT_SOURCE_DIR}/src/isel/guest-rdna.lisp)
    endif()
    list(APPEND XSPE_LISP ${PROJECT_SOURCE_DIR}/src/isel/amdgrv.lisp)
endif()
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/display.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpu.lisp)
