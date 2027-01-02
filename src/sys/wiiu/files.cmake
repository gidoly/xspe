# SPDX-License-Identifier: GPL-3.0-or-later
# The Wii U's hardware and Cafe OS HLE around its tri-core Espresso CPU (src/sys/wiiu/README.md):
# clocks and cores (sched.lisp), Latte/Hollywood MMIO and display controller (latte.lisp),
# memory map behind BATs (bus.lisp), TV picture hashing (present.lisp), Cafe OS's hooks on this
# machine (cafehw.lisp, src/os/cafe), RPX/RPL and ELF32 loader (loader.lisp), and reset / run loop (loop.lisp).
set(XSPE_WIIU_BASE
    ${CMAKE_CURRENT_LIST_DIR}/start.lisp
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/latte.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/present.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cafehw.lisp
    ${CMAKE_CURRENT_LIST_DIR}/wud.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loader.lisp
    ${CMAKE_CURRENT_LIST_DIR}/loop.lisp)
list(APPEND XSPE_LISP ${XSPE_WIIU_BASE})
if(XSPE_GPU_HAS_VK)
    list(APPEND XSPE_LISP
        ${PROJECT_SOURCE_DIR}/src/core/gfx/flatwatch.lisp
        ${PROJECT_SOURCE_DIR}/src/core/gfx/kept.lisp
        ${PROJECT_SOURCE_DIR}/src/isel/grvop.lisp
        ${CMAKE_CURRENT_LIST_DIR}/r700grv.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gpu.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gpupresent.lisp)
elseif(XSPE_GPU_HAS_DX12)
    list(APPEND XSPE_LISP
        ${CMAKE_CURRENT_LIST_DIR}/r700grv.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gpu.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gpugen.lisp)
elseif(XSPE_PRESENT_CLEARS_ONLY)
    list(APPEND XSPE_LISP
        ${PROJECT_SOURCE_DIR}/src/isel/grvop.lisp
        ${CMAKE_CURRENT_LIST_DIR}/r700grv.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gpu.lisp
        ${CMAKE_CURRENT_LIST_DIR}/gpugen.lisp)
endif()
