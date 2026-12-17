# SPDX-License-Identifier: GPL-3.0-or-later
# The Switch 2 machine (README.md), after Horizon's shared area
# (src/os/horizon, with this machine's params.lisp: XSPE_HORIZON_PARAMS).
# The entry (main.lisp) is XSPE_MACHINE_MAIN.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/../nx/gpucomp.lisp)
if(XSPE_NVSASS_MODEL STREQUAL "sm53")
    list(APPEND XSPE_LISP ${XSPE_NVSASS_SM53_SURF} ${CMAKE_CURRENT_LIST_DIR}/../nx/gpucomp-sm53.lisp)
endif()
if(XSPE_GPU STREQUAL "dx12")
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/../nx/gpudx12.lisp)
else()
    if(XSPE_NVSASS_MODEL STREQUAL "sm53")
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/../nx/gpuvk-sm53.lisp)
    endif()
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/../nx/gpuvk.lisp)
endif()
