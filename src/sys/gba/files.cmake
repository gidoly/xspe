# SPDX-License-Identifier: GPL-3.0-or-later
# The Nintendo Game Boy Advance machine (README.md), in load order: the board's constants, its clock and interrupts,
# the save memory, the GPIO port and its clock, the display (gpu.lisp), the memory map, the cartridge, the DMA channels, the sound, the timers, the LCD's timing, the registers, the CPU and its run
# loop, the BIOS's boot state. The HLE BIOS (bios/) is its own area; the entry (main.lisp) is XSPE_MACHINE_MAIN.
include(${CMAKE_CURRENT_LIST_DIR}/../../core/sched/files.cmake)
list(APPEND XSPE_LISP
    ${CMAKE_CURRENT_LIST_DIR}/../../lib/savefile.lisp
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_CORE_UNIT}
    ${XSPE_CORE_UNIT_WINDOWS}
    ${CMAKE_CURRENT_LIST_DIR}/params.lisp
    ${CMAKE_CURRENT_LIST_DIR}/sched.lisp
    ${CMAKE_CURRENT_LIST_DIR}/save.lisp
    ${XSPE_CORE_DEVREG}
    ${CMAKE_CURRENT_LIST_DIR}/gpio.lisp
    ${CMAKE_CURRENT_LIST_DIR}/gpu.lisp
    ${XSPE_CORE_BUSMAP}
    ${CMAKE_CURRENT_LIST_DIR}/bus.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cart.lisp
    ${CMAKE_CURRENT_LIST_DIR}/dma.lisp
    ${CMAKE_CURRENT_LIST_DIR}/apu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/lcd.lisp
    ${CMAKE_CURRENT_LIST_DIR}/io.lisp
    ${CMAKE_CURRENT_LIST_DIR}/cpu.lisp
    ${CMAKE_CURRENT_LIST_DIR}/boot.lisp)
