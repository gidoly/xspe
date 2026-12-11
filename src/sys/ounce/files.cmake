# SPDX-License-Identifier: GPL-3.0-or-later
# The Switch 2 machine (README.md), after Horizon's shared area
# (src/sys/horizon, with this machine's params.lisp: XSPE_HORIZON_PARAMS).
# The entry (main.lisp) is XSPE_MACHINE_MAIN.
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp)
if(XSPE_GPU STREQUAL "dx12")
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/../nx/gpudx12.lisp)
else()
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/../nx/gpuvk.lisp)
    if("sm86" IN_LIST XSPE_GUESTS)
        list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/sm86vk.lisp)
    endif()
endif()
