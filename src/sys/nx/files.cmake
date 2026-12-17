# SPDX-License-Identifier: GPL-3.0-or-later
# The Switch machine (README.md), after Horizon's shared area
# (src/os/horizon). The entry (main.lisp) is XSPE_MACHINE_MAIN.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_NVSASS_SM53_SURF}
    ${CMAKE_CURRENT_LIST_DIR}/gpucomp.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpucomp-sm53.lisp)
if(XSPE_GPU STREQUAL "dx12")
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/gpudx12.lisp)
else()
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/gpuvk-sm53.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gpuvk.lisp)
endif()
